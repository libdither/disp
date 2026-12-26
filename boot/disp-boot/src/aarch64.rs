//! Minimal W^X `mmap` + `mprotect` + I-cache-flushing AArch64 machine-code runner,
//! locked `X86TreeCtx` (`NativeTreeCtx`) ABI bridge, in-process `sigsetjmp`/`siglongjmp`
//! fault/timeout sandbox, and `cntvct_el0` microbenchmark harness for `lib/aarch64/*.disp`.
//!
//! Zero external crate dependencies: uses POSIX `mmap` / `mprotect` / `munmap` / `sigaction` /
//! `pthread_sigmask` / `pthread_kill` / `__sigsetjmp` / `siglongjmp` / `sched_setaffinity`,
//! ARMv8/ARMv9 `ctr_el0` + `dc cvau` + `dsb ish` + `ic ivau` + `dsb ish` + `isb` cache
//! maintenance, and EL0-accessible `cntvct_el0` timing directly on `aarch64` Unix hosts.
//!
//! Two calling conventions (AAPCS64):
//! 1. Word/memory runner (`exec_aarch64_word`, `MappedAarch64::call_word`):
//!    `extern "C" fn(x0: u64, x1: u64, x2: u64, x3: u64, x4_mem_ptr: *mut u64, x5_mem_len: u64) -> u64`
//! 2. Tree-arena runner (`exec_aarch64_tree`, `bench_aarch64_tree_cycles`, `MappedAarch64::call_tree`):
//!    `extern "C" fn(x0_ctx: *mut X86TreeCtx, x1_args: *const u64) -> u64`

#[cfg(all(target_arch = "aarch64", unix))]
use std::time::Instant;

use crate::arena::Arena;
#[cfg(all(target_arch = "aarch64", unix))]
use crate::arena::LEAF_ID;
#[cfg(all(target_arch = "aarch64", unix))]
use crate::tree_ctx::CallMemo;
pub use crate::tree_ctx::{NativeTreeCtx, X86TreeCtx};

/// Outcome of executing emitted AArch64 bytes on hardware (word ABI).
#[derive(Debug, Clone, PartialEq)]
pub struct Aarch64ExecResult {
    pub value: u64,
    pub mem_out: Vec<u64>,
    pub exec_ns: f64,
}

/// Outcome of executing emitted AArch64 bytes against a live Disp `Arena` (`X86TreeCtx` ABI).
#[derive(Debug, Clone, PartialEq)]
pub struct Aarch64TreeExecResult {
    /// `0 = Done`, `1 = Trap/Stuck`.
    pub status: u64,
    pub value_handle: u32,
    pub exec_ns: f64,
}

/// Virtual-timer (`cntvct_el0`) benchmark result for tree-domain AArch64 machine code (`X86TreeCtx` ABI).
#[derive(Debug, Clone)]
pub struct Aarch64TreeBenchResult {
    pub status: u64,
    pub value_handle: u32,
    pub median_ticks: f64,
    pub min_ticks: f64,
    pub iqr_ticks: f64,
    pub median_ns: f64,
    pub counter_freq_hz: u64,
    pub counter_kind: String,
    pub samples_collected: u32,
}

/// True when this host can execute emitted AArch64 machine code natively.
pub const fn aarch64_supported() -> bool {
    cfg!(all(target_arch = "aarch64", unix))
}

const MAX_CODE_BYTES: usize = 16 * 1024 * 1024;
const MAX_BENCH_SAMPLES: usize = 256;

fn validate_code_bytes(code: &[u8], label: &str) -> Result<(), String> {
    if code.is_empty() {
        return Err(format!("{label}: empty machine-code buffer"));
    }
    if code.len() > MAX_CODE_BYTES {
        return Err(format!(
            "{label}: code size {} exceeds {} byte limit",
            code.len(),
            MAX_CODE_BYTES
        ));
    }
    if code.len() % 4 != 0 {
        return Err(format!(
            "{label}: code size {} is not 4-byte instruction-aligned",
            code.len()
        ));
    }
    Ok(())
}

#[cfg(all(target_arch = "aarch64", unix))]
mod posix {
    use super::X86TreeCtx;
    use std::ffi::c_void;
    use std::sync::atomic::{AtomicPtr, AtomicU32, AtomicUsize, Ordering};
    use std::sync::{Condvar, Mutex, MutexGuard, OnceLock};
    use std::time::{Duration, Instant};

    const PROT_READ: i32 = 0x1;
    const PROT_WRITE: i32 = 0x2;
    const PROT_EXEC: i32 = 0x4;
    const MAP_PRIVATE: i32 = 0x02;
    #[cfg(target_os = "macos")]
    const MAP_ANON: i32 = 0x1000;
    #[cfg(not(target_os = "macos"))]
    const MAP_ANON: i32 = 0x20;

    #[cfg(target_os = "macos")]
    const SC_PAGESIZE: i32 = 29;
    #[cfg(not(target_os = "macos"))]
    const SC_PAGESIZE: i32 = 30;

    pub const SIGILL: i32 = 4;
    #[cfg(target_os = "macos")]
    pub const SIGBUS: i32 = 10;
    #[cfg(not(target_os = "macos"))]
    pub const SIGBUS: i32 = 7;
    pub const SIGSEGV: i32 = 11;
    pub const SIGALRM: i32 = 14;

    #[cfg(target_os = "macos")]
    const SIG_BLOCK: i32 = 1;
    #[cfg(not(target_os = "macos"))]
    const SIG_BLOCK: i32 = 0;

    #[cfg(target_os = "macos")]
    const SIG_UNBLOCK: i32 = 2;
    #[cfg(not(target_os = "macos"))]
    const SIG_UNBLOCK: i32 = 1;

    #[cfg(target_os = "macos")]
    const SIG_SETMASK: i32 = 3;
    #[cfg(not(target_os = "macos"))]
    const SIG_SETMASK: i32 = 2;

    const SANDBOX_SIGS: [i32; 4] = [SIGALRM, SIGSEGV, SIGILL, SIGBUS];

    #[cfg(target_os = "macos")]
    #[repr(C)]
    #[derive(Clone, Copy)]
    struct SigSet {
        val: u32,
    }

    #[cfg(not(target_os = "macos"))]
    #[repr(C)]
    #[derive(Clone, Copy)]
    struct SigSet {
        val: [u64; 16],
    }

    #[cfg(target_os = "macos")]
    #[repr(C)]
    #[derive(Clone, Copy)]
    struct SigAction {
        sa_handler: usize,
        sa_mask: SigSet,
        sa_flags: i32,
    }

    #[cfg(not(target_os = "macos"))]
    #[repr(C)]
    #[derive(Clone, Copy)]
    struct SigAction {
        sa_handler: usize,
        sa_mask: SigSet,
        sa_flags: i32,
        _pad: i32,
        sa_restorer: usize,
    }

    #[cfg(target_os = "linux")]
    #[repr(C)]
    struct Timespec {
        tv_sec: isize,
        tv_nsec: isize,
    }

    /// Oversized 16-byte-aligned buffer covering `sigjmp_buf` on Linux glibc (312B), musl, and macOS (196B).
    #[repr(C, align(16))]
    pub struct SigJmpBuf {
        _buf: [u64; 48],
    }

    impl SigJmpBuf {
        pub const fn zeroed() -> Self {
            Self { _buf: [0u64; 48] }
        }
    }

    /// Fixed C-ABI call packet consumed by `disp_aarch64_invoke_guarded`.
    #[repr(C)]
    pub struct GuardedCallArgs {
        pub f: usize,
        pub a0: u64,
        pub a1: u64,
        pub a2: u64,
        pub a3: u64,
        pub a4: u64,
        pub a5: u64,
        pub ret: u64,
        pub ticks: u64,
    }

    extern "C" {
        fn mmap(
            addr: *mut c_void,
            length: usize,
            prot: i32,
            flags: i32,
            fd: i32,
            offset: isize,
        ) -> *mut c_void;
        fn mprotect(addr: *mut c_void, len: usize, prot: i32) -> i32;
        fn munmap(addr: *mut c_void, length: usize) -> i32;
        fn sysconf(name: i32) -> isize;
        fn sigemptyset(set: *mut SigSet) -> i32;
        fn sigaddset(set: *mut SigSet, signum: i32) -> i32;
        fn sigaction(signum: i32, act: *const SigAction, oldact: *mut SigAction) -> i32;
        fn pthread_sigmask(how: i32, set: *const SigSet, oldset: *mut SigSet) -> i32;
        fn pthread_self() -> usize;
        fn pthread_kill(thread: usize, sig: i32) -> i32;
        fn raise(sig: i32) -> i32;
        fn siglongjmp(env: *mut SigJmpBuf, val: i32) -> !;
        fn disp_aarch64_invoke_guarded(
            call_args: *mut GuardedCallArgs,
            jmp_buf: *mut SigJmpBuf,
            armed_ptr: *const AtomicU32,
        ) -> i32;
        #[cfg(target_os = "linux")]
        fn sigtimedwait(set: *const SigSet, info: *mut c_void, timeout: *const Timespec) -> i32;
        #[cfg(target_os = "linux")]
        fn sched_getaffinity(pid: i32, cpusetsize: usize, mask: *mut u8) -> i32;
        #[cfg(target_os = "linux")]
        fn sched_setaffinity(pid: i32, cpusetsize: usize, mask: *const u8) -> i32;
        #[cfg(target_os = "linux")]
        fn sched_getcpu() -> i32;
        #[cfg(target_os = "macos")]
        fn sys_icache_invalidate(start: *mut c_void, len: usize);
    }

    // Small assembly trampoline calling `sigsetjmp`/`__sigsetjmp` directly so Rust/LLVM
    // never needs `returns_twice` annotations across LTO/opt-level=3, and zero `Drop`
    // frames exist between `sigsetjmp` and the JIT call. Also measures raw `cntvct_el0`
    // ticks exclusively around `blr x16` (excluding `sigsetjmp` overhead).
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    core::arch::global_asm!(
        ".text",
        ".globl disp_aarch64_invoke_guarded",
        ".type disp_aarch64_invoke_guarded, %function",
        ".p2align 2",
        "disp_aarch64_invoke_guarded:",
        "hint #34",
        "stp x29, x30, [sp, #-128]!",
        "mov x29, sp",
        "stp x19, x20, [sp, #16]",
        "stp x21, x22, [sp, #32]",
        "stp x23, x24, [sp, #48]",
        "stp x25, x26, [sp, #64]",
        "stp x27, x28, [sp, #80]",
        "stp x0, x2, [sp, #96]",
        "mov x19, x0",
        "mov x20, x2",
        "mov x0, x1",
        "mov w1, #1",
        "bl __sigsetjmp",
        "cbnz w0, 1f",
        "mov w9, #1",
        "stlr w9, [x20]",
        "isb",
        "mrs x21, cntvct_el0",
        "str x21, [sp, #112]",
        "ldr x16, [x19, #0]",
        "ldp x0, x1, [x19, #8]",
        "ldp x2, x3, [x19, #24]",
        "ldp x4, x5, [x19, #40]",
        "blr x16",
        "isb",
        "mrs x10, cntvct_el0",
        "ldp x11, x12, [sp, #96]",
        "stlr wzr, [x12]",
        "ldr x21, [sp, #112]",
        "sub x10, x10, x21",
        "stp x0, x10, [x11, #56]",
        "mov w0, #0",
        "1:",
        "ldp x27, x28, [sp, #80]",
        "ldp x25, x26, [sp, #64]",
        "ldp x23, x24, [sp, #48]",
        "ldp x21, x22, [sp, #32]",
        "ldp x19, x20, [sp, #16]",
        "ldp x29, x30, [sp], #128",
        "ret",
        ".size disp_aarch64_invoke_guarded, .-disp_aarch64_invoke_guarded",
    );

    #[cfg(all(unix, not(target_os = "macos"), not(all(target_os = "linux", target_env = "gnu"))))]
    core::arch::global_asm!(
        ".text",
        ".globl disp_aarch64_invoke_guarded",
        ".type disp_aarch64_invoke_guarded, %function",
        ".p2align 2",
        "disp_aarch64_invoke_guarded:",
        "hint #34",
        "stp x29, x30, [sp, #-128]!",
        "mov x29, sp",
        "stp x19, x20, [sp, #16]",
        "stp x21, x22, [sp, #32]",
        "stp x23, x24, [sp, #48]",
        "stp x25, x26, [sp, #64]",
        "stp x27, x28, [sp, #80]",
        "stp x0, x2, [sp, #96]",
        "mov x19, x0",
        "mov x20, x2",
        "mov x0, x1",
        "mov w1, #1",
        "bl sigsetjmp",
        "cbnz w0, 1f",
        "mov w9, #1",
        "stlr w9, [x20]",
        "isb",
        "mrs x21, cntvct_el0",
        "str x21, [sp, #112]",
        "ldr x16, [x19, #0]",
        "ldp x0, x1, [x19, #8]",
        "ldp x2, x3, [x19, #24]",
        "ldp x4, x5, [x19, #40]",
        "blr x16",
        "isb",
        "mrs x10, cntvct_el0",
        "ldp x11, x12, [sp, #96]",
        "stlr wzr, [x12]",
        "ldr x21, [sp, #112]",
        "sub x10, x10, x21",
        "stp x0, x10, [x11, #56]",
        "mov w0, #0",
        "1:",
        "ldp x27, x28, [sp, #80]",
        "ldp x25, x26, [sp, #64]",
        "ldp x23, x24, [sp, #48]",
        "ldp x21, x22, [sp, #32]",
        "ldp x19, x20, [sp, #16]",
        "ldp x29, x30, [sp], #128",
        "ret",
        ".size disp_aarch64_invoke_guarded, .-disp_aarch64_invoke_guarded",
    );

    #[cfg(target_os = "macos")]
    core::arch::global_asm!(
        ".text",
        ".globl _disp_aarch64_invoke_guarded",
        ".p2align 2",
        "_disp_aarch64_invoke_guarded:",
        "hint #34",
        "stp x29, x30, [sp, #-128]!",
        "mov x29, sp",
        "stp x19, x20, [sp, #16]",
        "stp x21, x22, [sp, #32]",
        "stp x23, x24, [sp, #48]",
        "stp x25, x26, [sp, #64]",
        "stp x27, x28, [sp, #80]",
        "stp x0, x2, [sp, #96]",
        "mov x19, x0",
        "mov x20, x2",
        "mov x0, x1",
        "mov w1, #1",
        "bl _sigsetjmp",
        "cbnz w0, 1f",
        "mov w9, #1",
        "stlr w9, [x20]",
        "isb",
        "mrs x21, cntvct_el0",
        "str x21, [sp, #112]",
        "ldr x16, [x19, #0]",
        "ldp x0, x1, [x19, #8]",
        "ldp x2, x3, [x19, #24]",
        "ldp x4, x5, [x19, #40]",
        "blr x16",
        "isb",
        "mrs x10, cntvct_el0",
        "ldp x11, x12, [sp, #96]",
        "stlr wzr, [x12]",
        "ldr x21, [sp, #112]",
        "sub x10, x10, x21",
        "stp x0, x10, [x11, #56]",
        "mov w0, #0",
        "1:",
        "ldp x27, x28, [sp, #80]",
        "ldp x25, x26, [sp, #64]",
        "ldp x23, x24, [sp, #48]",
        "ldp x21, x22, [sp, #32]",
        "ldp x19, x20, [sp, #16]",
        "ldp x29, x30, [sp], #128",
        "ret",
    );

    fn host_page_size() -> usize {
        let ps = unsafe { sysconf(SC_PAGESIZE) };
        if ps > 0 && (ps as usize).is_power_of_two() {
            ps as usize
        } else {
            4096
        }
    }

    /// ARMv8/ARMv9 architectural instruction cache synchronization for `[start, start + len)`.
    /// Steps by D-cache and I-cache minimum line sizes read from `CTR_EL0` (`dc cvau` + `dsb ish`
    /// + `ic ivau` + `dsb ish` + `isb`), honoring `CTR_EL0.IDC` and `CTR_EL0.DIC`.
    #[cfg(not(target_os = "macos"))]
    unsafe fn flush_icache(start: *const u8, len: usize) {
        if len == 0 {
            return;
        }
        let ctr: u64;
        core::arch::asm!(
            "mrs {0}, ctr_el0",
            out(reg) ctr,
            options(nomem, nostack, preserves_flags),
        );
        let dline = 4usize << (ctr & 0xf);
        let iline = 4usize << ((ctr >> 16) & 0xf);
        let idc = ((ctr >> 28) & 1) != 0;
        let dic = ((ctr >> 29) & 1) != 0;

        let begin = start as usize;
        let end = begin.saturating_add(len);

        if !idc {
            let mut addr = begin & !(dline - 1);
            while addr < end {
                core::arch::asm!("dc cvau, {0}", in(reg) addr, options(nostack, preserves_flags));
                let Some(next) = addr.checked_add(dline) else { break };
                addr = next;
            }
        }
        core::arch::asm!("dsb ish", options(nostack, preserves_flags));

        if !dic {
            let mut addr = begin & !(iline - 1);
            while addr < end {
                core::arch::asm!("ic ivau, {0}", in(reg) addr, options(nostack, preserves_flags));
                let Some(next) = addr.checked_add(iline) else { break };
                addr = next;
            }
            core::arch::asm!("dsb ish", options(nostack, preserves_flags));
        }
        core::arch::asm!("isb", options(nostack, preserves_flags));
    }

    #[cfg(target_os = "macos")]
    unsafe fn flush_icache(start: *const u8, len: usize) {
        if len > 0 {
            sys_icache_invalidate(start as *mut c_void, len);
        }
    }

    /// Read EL0 virtual timer counter frequency (`cntfrq_el0`) in Hz.
    #[inline]
    pub fn read_cntfrq_hz() -> u64 {
        let freq: u64;
        unsafe {
            core::arch::asm!(
                "mrs {0}, cntfrq_el0",
                out(reg) freq,
                options(nomem, nostack, preserves_flags),
            );
        }
        freq
    }

    pub struct MappedExec {
        ptr: *mut c_void,
        len: usize,
        entry_off: usize,
    }

    impl MappedExec {
        /// Map `code` RW at `entry_off` (4-byte aligned, ARM64 `NOP`-filled prefix), copy bytes,
        /// transition strictly to RX (W^X), and flush instruction caches.
        pub fn new_aligned(code: &[u8], entry_off: usize) -> Result<Self, String> {
            if entry_off % 4 != 0 {
                return Err(format!(
                    "aarch64 runner: entry offset {entry_off} is not 4-byte aligned"
                ));
            }
            let total = entry_off
                .checked_add(code.len())
                .ok_or_else(|| "aarch64 runner: size overflow".to_string())?;
            let ps = host_page_size();
            let map_len = total
                .checked_add(ps - 1)
                .ok_or_else(|| "aarch64 runner: page-alignment overflow".to_string())?
                & !(ps - 1);
            let ptr = unsafe {
                mmap(
                    std::ptr::null_mut(),
                    map_len,
                    PROT_READ | PROT_WRITE,
                    MAP_PRIVATE | MAP_ANON,
                    -1,
                    0,
                )
            };
            if ptr.is_null() || (ptr as isize) == -1 {
                return Err("aarch64 runner: mmap failed".into());
            }
            let guard = MappedExec {
                ptr,
                len: map_len,
                entry_off,
            };
            unsafe {
                if entry_off > 0 {
                    let nop = 0xd503_201fu32.to_le_bytes();
                    let mut off = 0usize;
                    while off < entry_off {
                        std::ptr::copy_nonoverlapping(nop.as_ptr(), (ptr as *mut u8).add(off), 4);
                        off += 4;
                    }
                }
                std::ptr::copy_nonoverlapping(
                    code.as_ptr(),
                    (ptr as *mut u8).add(entry_off),
                    code.len(),
                );
                if mprotect(ptr, map_len, PROT_READ | PROT_EXEC) != 0 {
                    return Err("aarch64 runner: mprotect(PROT_READ|PROT_EXEC) failed".into());
                }
                flush_icache(ptr as *const u8, total);
            }
            Ok(guard)
        }

        pub fn new(code: &[u8]) -> Result<Self, String> {
            Self::new_aligned(code, 0)
        }

        #[inline]
        pub fn entry_addr(&self) -> usize {
            unsafe { (self.ptr as *const u8).add(self.entry_off) as usize }
        }

        #[inline]
        pub fn as_word_fn(&self) -> extern "C" fn(u64, u64, u64, u64, *mut u64, u64) -> u64 {
            unsafe { std::mem::transmute((self.ptr as *const u8).add(self.entry_off)) }
        }

        #[inline]
        pub fn as_tree_fn(&self) -> extern "C" fn(*mut X86TreeCtx, *const u64) -> u64 {
            unsafe { std::mem::transmute((self.ptr as *const u8).add(self.entry_off)) }
        }
    }

    impl Drop for MappedExec {
        fn drop(&mut self) {
            unsafe {
                let _ = munmap(self.ptr, self.len);
            }
        }
    }

    // ─── Process-safe Signal + Watchdog Sandbox ─────────────────────────────

    static SANDBOX_LOCK: Mutex<()> = Mutex::new(());
    static SANDBOX_TID: AtomicUsize = AtomicUsize::new(0);
    static SANDBOX_ARMED: AtomicU32 = AtomicU32::new(0);
    static SANDBOX_JMP_BUF: AtomicPtr<SigJmpBuf> = AtomicPtr::new(std::ptr::null_mut());

    struct WatchdogState {
        active: bool,
        tid: usize,
        deadline: Instant,
    }

    fn watchdog() -> &'static (Mutex<WatchdogState>, Condvar) {
        static WD: OnceLock<&'static (Mutex<WatchdogState>, Condvar)> = OnceLock::new();
        WD.get_or_init(|| {
            let state: &'static (Mutex<WatchdogState>, Condvar) = Box::leak(Box::new((
                Mutex::new(WatchdogState {
                    active: false,
                    tid: 0,
                    deadline: Instant::now(),
                }),
                Condvar::new(),
            )));
            let _ = std::thread::Builder::new()
                .name("disp-aarch64-watchdog".into())
                .spawn(move || {
                    let (mu, cv) = state;
                    let mut g = mu.lock().unwrap_or_else(|e| e.into_inner());
                    loop {
                        while !g.active {
                            g = cv.wait(g).unwrap_or_else(|e| e.into_inner());
                        }
                        let now = Instant::now();
                        if now < g.deadline {
                            let rem = g.deadline.saturating_duration_since(now);
                            let (ng, _) =
                                cv.wait_timeout(g, rem).unwrap_or_else(|e| e.into_inner());
                            g = ng;
                        } else {
                            // Send SIGALRM while holding `mu` so cancellation synchronizes
                            // strictly after `pthread_kill` completes.
                            unsafe {
                                pthread_kill(g.tid, SIGALRM);
                            }
                            let (ng, _) = cv
                                .wait_timeout(g, Duration::from_millis(5))
                                .unwrap_or_else(|e| e.into_inner());
                            g = ng;
                        }
                    }
                });
            state
        })
    }

    extern "C" fn sandbox_signal_handler(sig: i32) {
        let me = unsafe { pthread_self() };
        if me == SANDBOX_TID.load(Ordering::Acquire)
            && SANDBOX_ARMED.swap(0, Ordering::AcqRel) == 1
        {
            let buf = SANDBOX_JMP_BUF.load(Ordering::Acquire);
            if !buf.is_null() {
                unsafe { siglongjmp(buf, sig) };
            }
        }
        // Stray/late SIGALRM is harmless; re-raise genuine synchronous crashes outside our sandbox.
        if sig != SIGALRM {
            unsafe {
                let mut dfl: SigAction = std::mem::zeroed();
                dfl.sa_handler = 0; // SIG_DFL
                sigemptyset(&mut dfl.sa_mask);
                sigaction(sig, &dfl, std::ptr::null_mut());
                raise(sig);
            }
        }
    }

    pub fn signal_name(sig: i32) -> &'static str {
        match sig {
            SIGALRM => "SIGALRM",
            SIGSEGV => "SIGSEGV",
            SIGILL => "SIGILL",
            SIGBUS => "SIGBUS",
            _ => "SIGNAL",
        }
    }

    /// RAII guard installing `SIGALRM`/`SIGSEGV`/`SIGILL`/`SIGBUS` handlers, unblocking them,
    /// arming an optional thread-targeted timeout watchdog, and cleanly restoring everything on drop.
    pub struct SandboxGuard {
        _lock: MutexGuard<'static, ()>,
        old_acts: [SigAction; 4],
        prev_mask: SigSet,
        has_timeout: bool,
        timeout_ms: u32,
        jmp_buf: Box<SigJmpBuf>,
    }

    impl SandboxGuard {
        pub fn enter(timeout_ms: Option<u32>) -> Result<Self, String> {
            let lock = SANDBOX_LOCK.lock().unwrap_or_else(|e| e.into_inner());
            let mut jmp_buf = Box::new(SigJmpBuf::zeroed());
            let mut old_acts = [unsafe { std::mem::zeroed::<SigAction>() }; 4];
            let mut prev_mask = unsafe { std::mem::zeroed::<SigSet>() };
            let mut unblock = unsafe { std::mem::zeroed::<SigSet>() };

            unsafe {
                sigemptyset(&mut unblock);
                for &s in &SANDBOX_SIGS {
                    sigaddset(&mut unblock, s);
                }
                if pthread_sigmask(SIG_UNBLOCK, &unblock, &mut prev_mask) != 0 {
                    return Err("aarch64 sandbox: pthread_sigmask failed".into());
                }

                let mut act: SigAction = std::mem::zeroed();
                act.sa_handler = sandbox_signal_handler as *const () as usize;
                sigemptyset(&mut act.sa_mask);
                act.sa_flags = 0;

                for (i, &s) in SANDBOX_SIGS.iter().enumerate() {
                    if sigaction(s, &act, &mut old_acts[i]) != 0 {
                        for j in 0..i {
                            sigaction(SANDBOX_SIGS[j], &old_acts[j], std::ptr::null_mut());
                        }
                        pthread_sigmask(SIG_SETMASK, &prev_mask, std::ptr::null_mut());
                        return Err(format!(
                            "aarch64 sandbox: sigaction({}) failed",
                            signal_name(s)
                        ));
                    }
                }
            }

            let tid = unsafe { pthread_self() };
            SANDBOX_ARMED.store(0, Ordering::Release);
            SANDBOX_TID.store(tid, Ordering::Release);
            SANDBOX_JMP_BUF.store(jmp_buf.as_mut() as *mut SigJmpBuf, Ordering::Release);

            let effective_ms = timeout_ms.unwrap_or(0);
            let has_timeout = effective_ms > 0;
            if has_timeout {
                let (mu, cv) = watchdog();
                let mut g = mu.lock().unwrap_or_else(|e| e.into_inner());
                g.active = true;
                g.tid = tid;
                g.deadline = Instant::now() + Duration::from_millis(effective_ms as u64);
                cv.notify_one();
            }

            Ok(SandboxGuard {
                _lock: lock,
                old_acts,
                prev_mask,
                has_timeout,
                timeout_ms: effective_ms,
                jmp_buf,
            })
        }

        /// Invoke `call_args.f(a0..a5)` inside the `sigsetjmp`/`siglongjmp` sandbox, measuring
        /// raw `cntvct_el0` ticks exclusively around `blr`.
        pub fn invoke(&mut self, call_args: &mut GuardedCallArgs) -> Result<(u64, u64), String> {
            let sig = unsafe {
                disp_aarch64_invoke_guarded(
                    call_args as *mut GuardedCallArgs,
                    self.jmp_buf.as_mut() as *mut SigJmpBuf,
                    &SANDBOX_ARMED as *const AtomicU32,
                )
            };
            if sig == 0 {
                Ok((call_args.ret, call_args.ticks))
            } else if sig == SIGALRM && self.has_timeout {
                Err(format!(
                    "aarch64 sandbox: timeout after {}ms (SIGALRM)",
                    self.timeout_ms
                ))
            } else {
                Err(format!(
                    "aarch64 sandbox: caught {} (signal {sig})",
                    signal_name(sig)
                ))
            }
        }
    }

    impl Drop for SandboxGuard {
        fn drop(&mut self) {
            SANDBOX_ARMED.store(0, Ordering::Release);
            if self.has_timeout {
                let (mu, cv) = watchdog();
                let mut g = mu.lock().unwrap_or_else(|e| e.into_inner());
                g.active = false;
                cv.notify_one();
                drop(g);

                // Drain any pending SIGALRM synchronously before restoring the prior handler.
                #[cfg(target_os = "linux")]
                unsafe {
                    let mut alrm_set: SigSet = std::mem::zeroed();
                    sigemptyset(&mut alrm_set);
                    sigaddset(&mut alrm_set, SIGALRM);
                    let _ = pthread_sigmask(SIG_BLOCK, &alrm_set, std::ptr::null_mut());
                    let zero = Timespec {
                        tv_sec: 0,
                        tv_nsec: 0,
                    };
                    let _ = sigtimedwait(&alrm_set, std::ptr::null_mut(), &zero);
                }
            }
            SANDBOX_JMP_BUF.store(std::ptr::null_mut(), Ordering::Release);
            SANDBOX_TID.store(0, Ordering::Release);
            unsafe {
                for (i, &s) in SANDBOX_SIGS.iter().enumerate() {
                    let _ = sigaction(s, &self.old_acts[i], std::ptr::null_mut());
                }
                let _ = pthread_sigmask(SIG_SETMASK, &self.prev_mask, std::ptr::null_mut());
            }
        }
    }

    /// Best-effort Linux CPU affinity guard that restores the prior mask on drop.
    pub struct AffinityGuard {
        #[cfg(target_os = "linux")]
        prev: Option<[u8; 128]>,
    }

    impl AffinityGuard {
        pub fn pin(core_opt: Option<i32>) -> Self {
            #[cfg(target_os = "linux")]
            {
                if matches!(core_opt, Some(c) if c < 0) {
                    return AffinityGuard { prev: None };
                }
                let mut prev = [0u8; 128];
                if unsafe { sched_getaffinity(0, prev.len(), prev.as_mut_ptr()) } != 0 {
                    return AffinityGuard { prev: None };
                }
                let target_core = match core_opt {
                    Some(c) => c as usize,
                    None => {
                        let cur = unsafe { sched_getcpu() };
                        if cur < 0 {
                            return AffinityGuard { prev: None };
                        }
                        cur as usize
                    }
                };
                if target_core >= prev.len() * 8 {
                    return AffinityGuard { prev: None };
                }
                let mut mask = [0u8; 128];
                mask[target_core / 8] |= 1u8 << (target_core % 8);
                if unsafe { sched_setaffinity(0, mask.len(), mask.as_ptr()) } == 0 {
                    AffinityGuard { prev: Some(prev) }
                } else {
                    AffinityGuard { prev: None }
                }
            }
            #[cfg(not(target_os = "linux"))]
            {
                let _ = core_opt;
                AffinityGuard {}
            }
        }
    }

    impl Drop for AffinityGuard {
        fn drop(&mut self) {
            #[cfg(target_os = "linux")]
            if let Some(prev) = &self.prev {
                unsafe {
                    let _ = sched_setaffinity(0, prev.len(), prev.as_ptr());
                }
            }
        }
    }
}

/// Persistent W^X-mapped AArch64 machine-code handle reused across native morphism invocations
/// (zero `mmap`/`mprotect`/`munmap` overhead per call).
pub(crate) struct MappedAarch64 {
    #[cfg(all(target_arch = "aarch64", unix))]
    inner: posix::MappedExec,
}

impl MappedAarch64 {
    pub(crate) fn new(code: &[u8]) -> Result<Self, String> {
        validate_code_bytes(code, "aarch64 runner")?;
        #[cfg(all(target_arch = "aarch64", unix))]
        {
            Ok(MappedAarch64 {
                inner: posix::MappedExec::new(code)?,
            })
        }
        #[cfg(not(all(target_arch = "aarch64", unix)))]
        {
            Err("aarch64 runner: native execution requires an aarch64 Unix host".into())
        }
    }

    /// Invoke mapped word-ABI function (`X0..X3 = args[0..4]`, `X4 = mem`, `X5 = len`) -> `X0`.
    #[inline]
    pub(crate) fn call_word(&self, args: &[u64], mem: &mut [u64]) -> Result<u64, String> {
        #[cfg(all(target_arch = "aarch64", unix))]
        {
            let f = self.inner.as_word_fn();
            let a0 = args.first().copied().unwrap_or(0);
            let a1 = args.get(1).copied().unwrap_or(0);
            let a2 = args.get(2).copied().unwrap_or(0);
            let a3 = args.get(3).copied().unwrap_or(0);
            let ptr = if mem.is_empty() {
                std::ptr::null_mut()
            } else {
                mem.as_mut_ptr()
            };
            Ok(f(a0, a1, a2, a3, ptr, mem.len() as u64))
        }
        #[cfg(not(all(target_arch = "aarch64", unix)))]
        {
            let _ = (args, mem);
            Err("aarch64 runner: native execution requires an aarch64 Unix host".into())
        }
    }

    /// Invoke mapped word-ABI function inside the `sigsetjmp`/`siglongjmp` sandbox -> `(value, ticks)`.
    pub(crate) fn call_word_sandboxed(
        &self,
        args: &[u64],
        mem: &mut [u64],
        timeout_ms: Option<u32>,
    ) -> Result<(u64, u64), String> {
        #[cfg(all(target_arch = "aarch64", unix))]
        {
            let mut guard = posix::SandboxGuard::enter(timeout_ms)?;
            let ptr = if mem.is_empty() {
                0u64
            } else {
                mem.as_mut_ptr() as usize as u64
            };
            let mut call = posix::GuardedCallArgs {
                f: self.inner.entry_addr(),
                a0: args.first().copied().unwrap_or(0),
                a1: args.get(1).copied().unwrap_or(0),
                a2: args.get(2).copied().unwrap_or(0),
                a3: args.get(3).copied().unwrap_or(0),
                a4: ptr,
                a5: mem.len() as u64,
                ret: 0,
                ticks: 0,
            };
            guard.invoke(&mut call)
        }
        #[cfg(not(all(target_arch = "aarch64", unix)))]
        {
            let _ = (args, mem, timeout_ms);
            Err("aarch64 runner: native execution requires an aarch64 Unix host".into())
        }
    }

    /// Zero-alloc fast-path tree-arena invocation (`X0 = *mut X86TreeCtx`, `X1 = *const u64 args`)
    /// matching `MappedX86::call_tree`. Returns `(0, handle)` on success or `(status != 0, LEAF_ID)`
    /// on trap / `STUCK` (`u64::MAX`).
    #[inline]
    pub(crate) fn call_tree(
        &self,
        arena: &mut Arena,
        tconsts: &[u64],
        args: &[u64],
        mem: &mut [u64],
        use_memo: bool,
    ) -> Result<(u64, u32), String> {
        X86TreeCtx::validate_handles(arena, tconsts, args, "aarch64 tree runner")?;
        #[cfg(all(target_arch = "aarch64", unix))]
        {
            let f = self.inner.as_tree_fn();
            let false_id = arena.stem(LEAF_ID) as u64;
            let mut memo_map = CallMemo::default();
            let dummy_arg = LEAF_ID as u64;
            let args_ptr = if args.is_empty() {
                &dummy_arg as *const u64
            } else {
                args.as_ptr()
            };
            let tconsts_ptr = if tconsts.is_empty() {
                &dummy_arg as *const u64
            } else {
                tconsts.as_ptr()
            };
            let (mem_ptr, mem_len) = if mem.is_empty() {
                (std::ptr::null_mut(), 0u64)
            } else {
                (mem.as_mut_ptr(), mem.len() as u64)
            };
            let memo_ptr = if use_memo {
                &mut memo_map as *mut CallMemo
            } else {
                std::ptr::null_mut()
            };
            let mut ctx = unsafe {
                X86TreeCtx::new_for_call(
                    arena as *mut Arena,
                    memo_ptr,
                    tconsts_ptr,
                    mem_ptr,
                    mem_len,
                    false_id,
                )
            };
            let ret = f(&mut ctx as *mut X86TreeCtx, args_ptr);
            X86TreeCtx::check_return(arena, ctx.status_out, ret, "aarch64 tree runner")
        }
        #[cfg(not(all(target_arch = "aarch64", unix)))]
        {
            let _ = (mem, use_memo);
            Err("aarch64 tree runner: native execution requires an aarch64 Unix host".into())
        }
    }

    /// Sandboxed tree-arena invocation with `SIGALRM`/`SIGSEGV`/`SIGILL`/`SIGBUS` recovery and
    /// `cntvct_el0` tick timing -> `(status, handle, ticks)`.
    pub(crate) fn call_tree_sandboxed(
        &self,
        arena: &mut Arena,
        tconsts: &[u64],
        args: &[u64],
        mem: &mut [u64],
        use_memo: bool,
        timeout_ms: Option<u32>,
    ) -> Result<(u64, u32, u64), String> {
        X86TreeCtx::validate_handles(arena, tconsts, args, "aarch64 tree runner")?;
        #[cfg(all(target_arch = "aarch64", unix))]
        {
            let mut guard = posix::SandboxGuard::enter(timeout_ms)?;
            let false_id = arena.stem(LEAF_ID) as u64;
            let mut memo_map = CallMemo::default();
            let dummy_arg = LEAF_ID as u64;
            let args_ptr = if args.is_empty() {
                &dummy_arg as *const u64
            } else {
                args.as_ptr()
            };
            let tconsts_ptr = if tconsts.is_empty() {
                &dummy_arg as *const u64
            } else {
                tconsts.as_ptr()
            };
            let (mem_ptr, mem_len) = if mem.is_empty() {
                (std::ptr::null_mut(), 0u64)
            } else {
                (mem.as_mut_ptr(), mem.len() as u64)
            };
            let memo_ptr = if use_memo {
                &mut memo_map as *mut CallMemo
            } else {
                std::ptr::null_mut()
            };
            let mut ctx = unsafe {
                X86TreeCtx::new_for_call(
                    arena as *mut Arena,
                    memo_ptr,
                    tconsts_ptr,
                    mem_ptr,
                    mem_len,
                    false_id,
                )
            };
            let mut call = posix::GuardedCallArgs {
                f: self.inner.entry_addr(),
                a0: &mut ctx as *mut X86TreeCtx as usize as u64,
                a1: args_ptr as usize as u64,
                a2: 0,
                a3: 0,
                a4: 0,
                a5: 0,
                ret: 0,
                ticks: 0,
            };
            let (ret, ticks) = guard.invoke(&mut call)?;
            let (st, h) =
                X86TreeCtx::check_return(arena, ctx.status_out, ret, "aarch64 tree runner")?;
            Ok((st, h, ticks))
        }
        #[cfg(not(all(target_arch = "aarch64", unix)))]
        {
            let _ = (mem, use_memo, timeout_ms);
            Err("aarch64 tree runner: native execution requires an aarch64 Unix host".into())
        }
    }
}

/// Execute raw AArch64 machine code under AAPCS64 (`X0..X3 = args`, `X4 = mem`, `X5 = len`)
/// inside the `sigsetjmp`/`siglongjmp` sandbox.
pub fn exec_aarch64_word(
    code: &[u8],
    args: &[u64],
    mem: &[u64],
    reps: u32,
    timeout_ms: Option<u32>,
) -> Result<Aarch64ExecResult, String> {
    let mapped = MappedAarch64::new(code)?;
    #[cfg(all(target_arch = "aarch64", unix))]
    {
        let mut guard = posix::SandboxGuard::enter(timeout_ms)?;
        let runs = reps.max(1);
        let mut last_val = 0u64;
        let mut last_mem = Vec::new();
        let a0 = args.first().copied().unwrap_or(0);
        let a1 = args.get(1).copied().unwrap_or(0);
        let a2 = args.get(2).copied().unwrap_or(0);
        let a3 = args.get(3).copied().unwrap_or(0);

        let t0 = Instant::now();
        for _ in 0..runs {
            let mut buf = mem.to_vec();
            let ptr = if buf.is_empty() {
                0u64
            } else {
                buf.as_mut_ptr() as usize as u64
            };
            let mut call = posix::GuardedCallArgs {
                f: mapped.inner.entry_addr(),
                a0,
                a1,
                a2,
                a3,
                a4: ptr,
                a5: buf.len() as u64,
                ret: 0,
                ticks: 0,
            };
            let (v, _) = guard.invoke(&mut call)?;
            last_val = v;
            last_mem = buf;
        }
        let elapsed_ns = t0.elapsed().as_secs_f64() * 1e9 / (runs as f64);
        Ok(Aarch64ExecResult {
            value: last_val,
            mem_out: last_mem,
            exec_ns: elapsed_ns,
        })
    }
    #[cfg(not(all(target_arch = "aarch64", unix)))]
    {
        let _ = (mapped, args, mem, reps, timeout_ms);
        Err("aarch64 runner: native execution requires an aarch64 Unix host".into())
    }
}

/// Execute emitted AArch64 machine code against a live Disp `Arena` (`X86TreeCtx` ABI)
/// with `sigsetjmp`/`siglongjmp` timeout & fault recovery.
pub(crate) fn exec_aarch64_tree(
    arena: &mut Arena,
    code: &[u8],
    tconsts: &[u64],
    args: &[u64],
    mem: &mut [u64],
    reps: u32,
    use_memo: bool,
    timeout_ms: Option<u32>,
) -> Result<Aarch64TreeExecResult, String> {
    let mapped = MappedAarch64::new(code)?;
    X86TreeCtx::validate_handles(arena, tconsts, args, "aarch64 tree runner")?;
    #[cfg(all(target_arch = "aarch64", unix))]
    {
        let mut guard = posix::SandboxGuard::enter(timeout_ms)?;
        let runs = reps.max(1);
        let false_id = arena.stem(LEAF_ID) as u64;
        let mut memo_map = CallMemo::default();
        let dummy_arg = LEAF_ID as u64;
        let args_ptr = if args.is_empty() {
            &dummy_arg as *const u64
        } else {
            args.as_ptr()
        };
        let tconsts_ptr = if tconsts.is_empty() {
            &dummy_arg as *const u64
        } else {
            tconsts.as_ptr()
        };
        let (mem_ptr, mem_len) = if mem.is_empty() {
            (std::ptr::null_mut(), 0u64)
        } else {
            (mem.as_mut_ptr(), mem.len() as u64)
        };
        let mut last_status = 0u64;
        let mut last_handle = LEAF_ID;

        let t0 = Instant::now();
        for _ in 0..runs {
            memo_map.clear();
            let memo_ptr = if use_memo {
                &mut memo_map as *mut CallMemo
            } else {
                std::ptr::null_mut()
            };
            let mut ctx = unsafe {
                X86TreeCtx::new_for_call(
                    arena as *mut Arena,
                    memo_ptr,
                    tconsts_ptr,
                    mem_ptr,
                    mem_len,
                    false_id,
                )
            };
            let mut call = posix::GuardedCallArgs {
                f: mapped.inner.entry_addr(),
                a0: &mut ctx as *mut X86TreeCtx as usize as u64,
                a1: args_ptr as usize as u64,
                a2: 0,
                a3: 0,
                a4: 0,
                a5: 0,
                ret: 0,
                ticks: 0,
            };
            let (ret, _) = guard.invoke(&mut call)?;
            let (st, h) =
                X86TreeCtx::check_return(arena, ctx.status_out, ret, "aarch64 tree runner")?;
            last_status = st;
            last_handle = h;
        }
        let elapsed_ns = t0.elapsed().as_secs_f64() * 1e9 / (runs as f64);
        Ok(Aarch64TreeExecResult {
            status: last_status,
            value_handle: last_handle,
            exec_ns: elapsed_ns,
        })
    }
    #[cfg(not(all(target_arch = "aarch64", unix)))]
    {
        let _ = (mapped, mem, reps, use_memo, timeout_ms);
        Err("aarch64 tree runner: native execution requires an aarch64 Unix host".into())
    }
}

/// Measure tree-domain AArch64 machine code (`X86TreeCtx` ABI) on a live `Arena` using EL0
/// `cntvct_el0` virtual timer ticks (with `isb` serialization), CPU pinning, single persistent
/// `MappedAarch64`, and `sigsetjmp`/`siglongjmp` timeout/fault sandboxing.
pub(crate) fn bench_aarch64_tree_cycles(
    arena: &mut Arena,
    code: &[u8],
    tconsts: &[u64],
    args: &[u64],
    mem_words: u32,
    use_memo: bool,
    warmup: u32,
    samples: u32,
    timeout_ms: Option<u32>,
) -> Result<Aarch64TreeBenchResult, String> {
    let mapped = MappedAarch64::new(code)?;
    X86TreeCtx::validate_handles(arena, tconsts, args, "aarch64 tree bench")?;
    let n_samples = (samples.max(1) as usize).min(MAX_BENCH_SAMPLES);

    #[cfg(all(target_arch = "aarch64", unix))]
    {
        let mut mem = vec![0u64; mem_words as usize];
        let freq_hz = posix::read_cntfrq_hz();
        let _pin = posix::AffinityGuard::pin(None);
        let mut guard = posix::SandboxGuard::enter(timeout_ms)?;

        let false_id = arena.stem(LEAF_ID) as u64;
        let mut memo_map = CallMemo::default();
        let dummy_arg = LEAF_ID as u64;
        let args_ptr = if args.is_empty() {
            &dummy_arg as *const u64
        } else {
            args.as_ptr()
        };
        let tconsts_ptr = if tconsts.is_empty() {
            &dummy_arg as *const u64
        } else {
            tconsts.as_ptr()
        };
        let (mem_ptr, mem_len) = if mem.is_empty() {
            (std::ptr::null_mut(), 0u64)
        } else {
            (mem.as_mut_ptr(), mem.len() as u64)
        };
        let entry_addr = mapped.inner.entry_addr();

        let mut last_status = 0u64;
        let mut last_handle = LEAF_ID;

        for _ in 0..warmup {
            mem.fill(0);
            memo_map.clear();
            let memo_ptr = if use_memo {
                &mut memo_map as *mut CallMemo
            } else {
                std::ptr::null_mut()
            };
            let mut ctx = unsafe {
                X86TreeCtx::new_for_call(
                    arena as *mut Arena,
                    memo_ptr,
                    tconsts_ptr,
                    mem_ptr,
                    mem_len,
                    false_id,
                )
            };
            let mut call = posix::GuardedCallArgs {
                f: entry_addr,
                a0: &mut ctx as *mut X86TreeCtx as usize as u64,
                a1: args_ptr as usize as u64,
                a2: 0,
                a3: 0,
                a4: 0,
                a5: 0,
                ret: 0,
                ticks: 0,
            };
            let (ret, _) = guard.invoke(&mut call)?;
            let (st, h) =
                X86TreeCtx::check_return(arena, ctx.status_out, ret, "aarch64 tree bench")?;
            last_status = st;
            last_handle = h;
            if st != 0 {
                return Ok(Aarch64TreeBenchResult {
                    status: st,
                    value_handle: h,
                    median_ticks: 0.0,
                    min_ticks: 0.0,
                    iqr_ticks: 0.0,
                    median_ns: 0.0,
                    counter_freq_hz: freq_hz,
                    counter_kind: "cntvct_el0".into(),
                    samples_collected: 0,
                });
            }
        }

        let mut tick_samples = Vec::with_capacity(n_samples);
        let mut ns_samples = Vec::with_capacity(n_samples);
        for _ in 0..n_samples {
            mem.fill(0);
            memo_map.clear();
            let memo_ptr = if use_memo {
                &mut memo_map as *mut CallMemo
            } else {
                std::ptr::null_mut()
            };
            let mut ctx = unsafe {
                X86TreeCtx::new_for_call(
                    arena as *mut Arena,
                    memo_ptr,
                    tconsts_ptr,
                    mem_ptr,
                    mem_len,
                    false_id,
                )
            };
            let mut call = posix::GuardedCallArgs {
                f: entry_addr,
                a0: &mut ctx as *mut X86TreeCtx as usize as u64,
                a1: args_ptr as usize as u64,
                a2: 0,
                a3: 0,
                a4: 0,
                a5: 0,
                ret: 0,
                ticks: 0,
            };
            let wall0 = Instant::now();
            let (ret, ticks) = guard.invoke(&mut call)?;
            let ns = wall0.elapsed().as_secs_f64() * 1e9;
            let (st, h) =
                X86TreeCtx::check_return(arena, ctx.status_out, ret, "aarch64 tree bench")?;
            last_status = st;
            last_handle = h;
            if st != 0 {
                return Ok(Aarch64TreeBenchResult {
                    status: st,
                    value_handle: h,
                    median_ticks: 0.0,
                    min_ticks: 0.0,
                    iqr_ticks: 0.0,
                    median_ns: 0.0,
                    counter_freq_hz: freq_hz,
                    counter_kind: "cntvct_el0".into(),
                    samples_collected: tick_samples.len() as u32,
                });
            }
            tick_samples.push(ticks as f64);
            ns_samples.push(ns);
        }

        tick_samples.sort_by(|a, b| a.total_cmp(b));
        ns_samples.sort_by(|a, b| a.total_cmp(b));
        let n = tick_samples.len();
        let median_ticks = tick_samples[n / 2];
        let min_ticks = tick_samples[0];
        let q1 = tick_samples[n / 4];
        let q3 = tick_samples[(3 * n) / 4];
        let iqr_ticks = (q3 - q1).max(0.0);
        let median_ns = ns_samples[n / 2];

        Ok(Aarch64TreeBenchResult {
            status: last_status,
            value_handle: last_handle,
            median_ticks,
            min_ticks,
            iqr_ticks,
            median_ns,
            counter_freq_hz: freq_hz,
            counter_kind: "cntvct_el0".into(),
            samples_collected: n as u32,
        })
    }

    #[cfg(not(all(target_arch = "aarch64", unix)))]
    {
        let _ = (mapped, mem_words, use_memo, warmup, n_samples, timeout_ms);
        Err("aarch64 tree bench: native execution requires an aarch64 Unix host".into())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rejects_empty_unaligned_and_oversized_code() {
        assert!(MappedAarch64::new(&[]).is_err());
        assert!(MappedAarch64::new(&[0xc0]).is_err());
        assert!(MappedAarch64::new(&[0xc0, 0x03]).is_err());
        assert!(MappedAarch64::new(&[0xc0, 0x03, 0x5f]).is_err());
        assert!(MappedAarch64::new(&[0u8; 5]).is_err());
        let oversized = vec![0u8; MAX_CODE_BYTES + 4];
        assert!(MappedAarch64::new(&oversized).is_err());

        let mut arena = Arena::new();
        assert!(exec_aarch64_tree(&mut arena, &[], &[], &[], &mut [], 1, false, None).is_err());
        assert!(exec_aarch64_tree(&mut arena, &[1, 2, 3], &[], &[], &mut [], 1, false, None).is_err());
    }

    #[test]
    fn native_tree_ctx_offsets_match_locked_abi() {
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, tree), 0);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, fn_whnf_word), 40);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, fn_mk_stem), 48);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, fn_mk_fork), 56);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, fn_equal), 64);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, fn_tapply), 72);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, fn_memo_get), 80);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, fn_memo_put), 88);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, tconsts_ptr), 96);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, status_out), 104);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, mem_ptr), 112);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, mem_len), 120);
        assert_eq!(std::mem::offset_of!(NativeTreeCtx, false_id), 128);
    }

    #[cfg(all(target_arch = "aarch64", unix))]
    mod silicon {
        use super::*;
        use crate::arena::Node;

        fn words_to_bytes(insns: &[u32]) -> Vec<u8> {
            let mut out = Vec::with_capacity(insns.len() * 4);
            for &w in insns {
                out.extend_from_slice(&w.to_le_bytes());
            }
            out
        }

        // Minimal ARM64 instruction encoders for self-contained real-silicon unit tests.
        const RET: u32 = 0xd65f_03c0;
        const B_SELF: u32 = 0x1400_0000;
        const UDF_0: u32 = 0x0000_0000;

        const fn add_x(rd: u32, rn: u32, rm: u32) -> u32 {
            0x8b00_0000 | (rm << 16) | (rn << 5) | rd
        }
        const fn sub_x(rd: u32, rn: u32, rm: u32) -> u32 {
            0xcb00_0000 | (rm << 16) | (rn << 5) | rd
        }
        const fn mul_x(rd: u32, rn: u32, rm: u32) -> u32 {
            0x9b00_7c00 | (rm << 16) | (rn << 5) | rd
        }
        const fn mov_x(rd: u32, rm: u32) -> u32 {
            0xaa00_03e0 | (rm << 16) | rd
        }
        const fn movz_x(rd: u32, imm16: u32) -> u32 {
            0xd280_0000 | (imm16 << 5) | rd
        }
        const fn movn_x(rd: u32, imm16: u32) -> u32 {
            0x9280_0000 | (imm16 << 5) | rd
        }
        const fn ldr_x(rt: u32, rn: u32, byte_off: u32) -> u32 {
            0xf940_0000 | ((byte_off / 8) << 10) | (rn << 5) | rt
        }
        const fn str_x(rt: u32, rn: u32, byte_off: u32) -> u32 {
            0xf900_0000 | ((byte_off / 8) << 10) | (rn << 5) | rt
        }
        const fn stp_pre(rt1: u32, rt2: u32, rn: u32, simm_bytes: i32) -> u32 {
            let imm7 = ((simm_bytes / 8) & 0x7f) as u32;
            0xa980_0000 | (imm7 << 15) | (rt2 << 10) | (rn << 5) | rt1
        }
        const fn ldp_post(rt1: u32, rt2: u32, rn: u32, simm_bytes: i32) -> u32 {
            let imm7 = ((simm_bytes / 8) & 0x7f) as u32;
            0xa8c0_0000 | (imm7 << 15) | (rt2 << 10) | (rn << 5) | rt1
        }
        const fn stp_off(rt1: u32, rt2: u32, rn: u32, off_bytes: i32) -> u32 {
            let imm7 = ((off_bytes / 8) & 0x7f) as u32;
            0xa900_0000 | (imm7 << 15) | (rt2 << 10) | (rn << 5) | rt1
        }
        const fn ldp_off(rt1: u32, rt2: u32, rn: u32, off_bytes: i32) -> u32 {
            let imm7 = ((off_bytes / 8) & 0x7f) as u32;
            0xa940_0000 | (imm7 << 15) | (rt2 << 10) | (rn << 5) | rt1
        }
        const fn blr(rn: u32) -> u32 {
            0xd63f_0000 | (rn << 5)
        }
        const fn cmp_imm(rn: u32, imm12: u32) -> u32 {
            0xf100_001f | (imm12 << 10) | (rn << 5)
        }
        const fn csel_eq(rd: u32, rn: u32, rm: u32) -> u32 {
            0x9a80_0000 | (rm << 16) | (rn << 5) | rd
        }
        const fn ubfx_x(rd: u32, rn: u32, lsb: u32, width: u32) -> u32 {
            let imms = lsb + width - 1;
            0xd340_0000 | (lsb << 16) | (imms << 10) | (rn << 5) | rd
        }

        #[test]
        fn guarded_call_args_offsets_match_asm() {
            assert_eq!(std::mem::offset_of!(posix::GuardedCallArgs, f), 0);
            assert_eq!(std::mem::offset_of!(posix::GuardedCallArgs, a0), 8);
            assert_eq!(std::mem::offset_of!(posix::GuardedCallArgs, a1), 16);
            assert_eq!(std::mem::offset_of!(posix::GuardedCallArgs, a2), 24);
            assert_eq!(std::mem::offset_of!(posix::GuardedCallArgs, a3), 32);
            assert_eq!(std::mem::offset_of!(posix::GuardedCallArgs, a4), 40);
            assert_eq!(std::mem::offset_of!(posix::GuardedCallArgs, a5), 48);
            assert_eq!(std::mem::offset_of!(posix::GuardedCallArgs, ret), 56);
            assert_eq!(std::mem::offset_of!(posix::GuardedCallArgs, ticks), 64);
        }

        #[test]
        fn runs_add_sub_mul_and_mem_on_aarch64_silicon() {
            let add_code = words_to_bytes(&[add_x(0, 0, 1), RET]);
            let sub_code = words_to_bytes(&[sub_x(0, 0, 1), RET]);
            let mul_code = words_to_bytes(&[mul_x(0, 0, 1), RET]);

            assert_eq!(MappedAarch64::new(&add_code).unwrap().call_word(&[19, 23], &mut []).unwrap(), 42);
            assert_eq!(MappedAarch64::new(&sub_code).unwrap().call_word(&[100, 58], &mut []).unwrap(), 42);
            assert_eq!(MappedAarch64::new(&mul_code).unwrap().call_word(&[6, 7], &mut []).unwrap(), 42);

            // Load `mem[1]` via X4, add X0, store to `mem[0]`, return result.
            let mem_code = words_to_bytes(&[
                ldr_x(9, 4, 8),
                add_x(0, 9, 0),
                str_x(0, 4, 0),
                RET,
            ]);
            let res = exec_aarch64_word(&mem_code, &[5], &[100, 37], 2, Some(1000)).unwrap();
            assert_eq!(res.value, 42);
            assert_eq!(res.mem_out, vec![42, 37]);
        }

        #[test]
        fn runs_all_tree_ctx_vtable_helpers_on_silicon() {
            let mut arena = Arena::new();
            let s = arena.stem(LEAF_ID);
            let f_ls = arena.fork(LEAF_ID, s);

            // 1. rt_mk_stem (+48): stem(a0)
            let mk_stem_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 48),   // x9 = ctx.fn_mk_stem
                ldr_x(1, 1, 0),    // x1 = args[0]
                blr(9),            // rt_mk_stem(ctx, a0)
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let r_stem = exec_aarch64_tree(&mut arena, &mk_stem_code, &[], &[s as u64], &mut [], 1, false, Some(1000)).unwrap();
            assert_eq!(r_stem.status, 0);
            assert_eq!(arena.node(r_stem.value_handle), Node::Stem(s));

            // 2. rt_mk_fork (+56): fork(a0, a1)
            let mk_fork_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 56),   // x9 = ctx.fn_mk_fork
                ldr_x(2, 1, 8),    // x2 = args[1]
                ldr_x(1, 1, 0),    // x1 = args[0]
                blr(9),            // rt_mk_fork(ctx, a0, a1)
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let r_fork = exec_aarch64_tree(
                &mut arena,
                &mk_fork_code,
                &[],
                &[LEAF_ID as u64, s as u64],
                &mut [],
                1,
                false,
                Some(1000),
            )
            .unwrap();
            assert_eq!(r_fork.status, 0);
            assert_eq!(r_fork.value_handle, f_ls);

            // 3. rt_whnf_word (+40): force Fork(Leaf, s) and extract right child `(word >> 33)`
            let whnf_right_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 40),   // x9 = ctx.fn_whnf_word
                ldr_x(1, 1, 0),    // x1 = args[0]
                blr(9),            // x0 = packed node word
                ubfx_x(0, 0, 33, 31),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let r_whnf = exec_aarch64_tree(
                &mut arena,
                &whnf_right_code,
                &[],
                &[f_ls as u64],
                &mut [],
                1,
                false,
                Some(1000),
            )
            .unwrap();
            assert_eq!(r_whnf.status, 0);
            assert_eq!(r_whnf.value_handle, s);

            // 4. rt_equal (+64) + false_id (+128): return LEAF_ID if equal else ctx.false_id
            let eq_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -32),
                stp_off(19, 20, 31, 16),
                mov_x(19, 0),      // x19 = ctx
                ldr_x(9, 0, 64),   // x9 = ctx.fn_equal
                ldr_x(2, 1, 8),    // x2 = args[1]
                ldr_x(1, 1, 0),    // x1 = args[0]
                blr(9),            // x0 = 1 (eq) or 0 (ne)
                movz_x(10, LEAF_ID),
                ldr_x(11, 19, 128), // x11 = ctx.false_id
                cmp_imm(0, 1),
                csel_eq(0, 10, 11),
                ldp_off(19, 20, 31, 16),
                ldp_post(29, 30, 31, 32),
                RET,
            ]);
            let r_eq1 = exec_aarch64_tree(&mut arena, &eq_code, &[], &[s as u64, s as u64], &mut [], 1, false, Some(1000)).unwrap();
            assert_eq!(r_eq1.value_handle, LEAF_ID);
            let r_eq0 = exec_aarch64_tree(&mut arena, &eq_code, &[], &[LEAF_ID as u64, s as u64], &mut [], 1, false, Some(1000)).unwrap();
            assert_eq!(r_eq0.value_handle, s);

            // 5. rt_tapply (+72): apply `K s = Fork(Leaf, s)` to `LEAF_ID` -> `s`
            let tapply_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 72),   // x9 = ctx.fn_tapply
                ldr_x(2, 1, 8),    // x2 = args[1]
                ldr_x(1, 1, 0),    // x1 = args[0]
                blr(9),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let r_app = exec_aarch64_tree(
                &mut arena,
                &tapply_code,
                &[],
                &[f_ls as u64, LEAF_ID as u64],
                &mut [],
                1,
                false,
                Some(1000),
            )
            .unwrap();
            assert_eq!(r_app.status, 0);
            assert_eq!(r_app.value_handle, s);

            // 6. rt_memo_get (+80) + rt_memo_put (+88) + tconsts_ptr (+96):
            //    Put `(func=7, a0, a1, 0) -> tconsts[0]`, then fetch it back via rt_memo_get!
            let memo_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -48),
                stp_off(19, 20, 31, 16),
                stp_off(21, 22, 31, 32),
                mov_x(19, 0),       // x19 = ctx
                ldr_x(20, 1, 0),    // x20 = a0
                ldr_x(21, 1, 8),    // x21 = a1
                ldr_x(9, 19, 96),   // x9 = ctx.tconsts_ptr
                ldr_x(22, 9, 0),    // x22 = tconsts[0]
                // rt_memo_put(ctx, 7, a0, a1, 0, tconsts[0])
                mov_x(0, 19),
                movz_x(1, 7),
                mov_x(2, 20),
                mov_x(3, 21),
                movz_x(4, 0),
                mov_x(5, 22),
                ldr_x(9, 19, 88),
                blr(9),
                // rt_memo_get(ctx, 7, a0, a1, 0) -> should return tconsts[0]
                mov_x(0, 19),
                movz_x(1, 7),
                mov_x(2, 20),
                mov_x(3, 21),
                movz_x(4, 0),
                ldr_x(9, 19, 80),
                blr(9),
                ldp_off(21, 22, 31, 32),
                ldp_off(19, 20, 31, 16),
                ldp_post(29, 30, 31, 48),
                RET,
            ]);
            let r_memo = exec_aarch64_tree(
                &mut arena,
                &memo_code,
                &[f_ls as u64],
                &[LEAF_ID as u64, s as u64],
                &mut [],
                1,
                true,
                Some(1000),
            )
            .unwrap();
            assert_eq!(r_memo.status, 0);
            assert_eq!(r_memo.value_handle, f_ls);
        }

        #[test]
        fn aarch64_morphism_dispatches_natively_and_falls_back_on_trap_or_stuck() {
            // 2-arg tree morphism calling `ctx.fn_mk_fork(ctx, a0, a1)`
            let mk_fork_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 56),
                ldr_x(2, 1, 8),
                ldr_x(1, 1, 0),
                blr(9),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            // Trapping 1-arg morphism: sets `ctx.status_out = 1` at `[x0 + 104]`
            let trap_code = words_to_bytes(&[
                movz_x(9, 1),
                str_x(9, 0, 104),
                movz_x(0, 1),
                RET,
            ]);
            // Returning `STUCK` (`u64::MAX`) without setting `status_out`
            let stuck_code = words_to_bytes(&[movn_x(0, 0), RET]);

            let mut arena = Arena::new();
            let s = arena.stem(LEAF_ID);
            let spec = arena.fork(LEAF_ID, s);
            assert!(arena.register_aarch64_morphism_bytes(spec, &mk_fork_code, &[], 2, true, 0, false));
            // Reflection untouched
            assert!(matches!(arena.node(spec), Node::Fork(l, r) if l == LEAF_ID && r == s));

            let mut budget = 1000i64;
            let partial = arena.reduce(spec, LEAF_ID, &mut budget).ok().unwrap();
            assert!(matches!(arena.node(partial), Node::Susp(_, _)));
            let hits0 = arena.morphisms.hits;
            let res = arena.reduce(partial, s, &mut budget).ok().unwrap();
            assert!(matches!(arena.node(res), Node::Fork(l, r) if l == LEAF_ID && r == s));
            assert_eq!(arena.morphisms.hits, hits0 + 1);

            // Trap fallback via status_out = 1: `K s2 arg -> s2`
            let s2 = arena.stem(s);
            let spec2 = arena.fork(LEAF_ID, s2);
            assert!(arena.register_aarch64_morphism_bytes(spec2, &trap_code, &[], 1, true, 0, false));
            let fb0 = arena.morphisms.fallbacks;
            assert_eq!(arena.reduce(spec2, LEAF_ID, &mut budget).ok().unwrap(), s2);
            assert_eq!(arena.morphisms.fallbacks, fb0 + 1);

            // STUCK (u64::MAX) fallback: `K s3 arg -> s3`
            let s3 = arena.stem(s2);
            let spec3 = arena.fork(LEAF_ID, s3);
            assert!(arena.register_aarch64_morphism_bytes(spec3, &stuck_code, &[], 1, true, 0, false));
            let fb1 = arena.morphisms.fallbacks;
            assert_eq!(arena.reduce(spec3, LEAF_ID, &mut budget).ok().unwrap(), s3);
            assert_eq!(arena.morphisms.fallbacks, fb1 + 1);

            // Strict-kernel disable clears & rejects future registrations
            arena.disable_morphisms();
            assert!(arena.morphisms.is_empty());
            assert!(!arena.register_aarch64_morphism_bytes(spec, &mk_fork_code, &[], 2, true, 0, false));
        }

        #[test]
        fn gc_compact_preserves_aarch64_morphism_spec_and_tconsts() {
            // 1-arg tree morphism: returns `rt_mk_fork(ctx, tconsts[0], args[0])`
            let code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 96),   // x9 = ctx.tconsts_ptr
                ldr_x(2, 1, 0),    // x2 = args[0]
                ldr_x(1, 9, 0),    // x1 = tconsts[0]
                ldr_x(10, 0, 56),  // x10 = ctx.fn_mk_fork
                blr(10),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);

            let mut arena = Arena::new();
            let s = arena.stem(LEAF_ID);
            let wm = arena.node_count();

            // Allocate 2000+ unreachable junk nodes above watermark so live nodes MUST slide down.
            let mut junk = LEAF_ID;
            for _ in 0..2048 {
                junk = arena.fork(junk, s);
            }
            assert_ne!(junk, 0);

            // Allocate `tconst` and `spec` strictly above the junk!
            let tconst_inner = arena.stem(s);
            let tconst = arena.fork(tconst_inner, LEAF_ID);
            let spec_inner = arena.fork(s, tconst_inner);
            let spec = arena.fork(LEAF_ID, spec_inner);
            assert!(arena.register_aarch64_morphism_bytes(
                spec,
                &code,
                &[tconst as u64],
                1,
                true,
                0,
                false,
            ));

            // Compact with ONLY `spec` in caller roots (`tconst` is rooted solely by `arena.morphisms`!).
            let mut roots = [spec];
            let reclaimed = arena.gc_compact(wm, &mut roots);
            let spec_after = roots[0];
            assert!(reclaimed >= 2000, "expected >=2000 reclaimed, got {reclaimed}");
            assert!(spec_after < spec, "spec handle should have slid down after compaction");

            // Invoke the remapped AArch64 morphism natively!
            let hits0 = arena.morphisms.hits;
            let mut budget = 1000i64;
            let out = arena.reduce(spec_after, s, &mut budget).ok().unwrap();
            assert_eq!(arena.morphisms.hits, hits0 + 1);

            // Rebuild expected `Fork(Fork(Stem(s), Leaf), s)` and check exact hash-cons equality!
            let exp_inner = arena.stem(s);
            let exp_tc = arena.fork(exp_inner, LEAF_ID);
            let exp_out = arena.fork(exp_tc, s);
            assert_eq!(out, exp_out);
        }

        #[test]
        fn sandbox_catches_infinite_loop_sigill_and_sigsegv_and_recovers() {
            let mut arena = Arena::new();
            let s = arena.stem(LEAF_ID);

            // 1. Infinite loop (`b .`) caught by SIGALRM timeout
            let loop_code = words_to_bytes(&[B_SELF]);
            let err_loop = exec_aarch64_tree(
                &mut arena,
                &loop_code,
                &[],
                &[],
                &mut [],
                1,
                false,
                Some(60),
            )
            .unwrap_err();
            assert!(
                err_loop.contains("timeout") && err_loop.contains("SIGALRM"),
                "expected timeout/SIGALRM error, got: {err_loop}"
            );

            // 2. Illegal instruction (`udf #0`) caught by SIGILL
            let ill_code = words_to_bytes(&[UDF_0]);
            let err_ill = exec_aarch64_tree(
                &mut arena,
                &ill_code,
                &[],
                &[],
                &mut [],
                1,
                false,
                Some(1000),
            )
            .unwrap_err();
            assert!(
                err_ill.contains("SIGILL"),
                "expected SIGILL error, got: {err_ill}"
            );

            // 3. Bad memory read (`mov x9, #0; ldr x0, [x9]; ret`) caught by SIGSEGV
            let segv_code = words_to_bytes(&[movz_x(9, 0), ldr_x(0, 9, 0), RET]);
            let err_segv = exec_aarch64_tree(
                &mut arena,
                &segv_code,
                &[],
                &[],
                &mut [],
                1,
                false,
                Some(1000),
            )
            .unwrap_err();
            assert!(
                err_segv.contains("SIGSEGV"),
                "expected SIGSEGV error, got: {err_segv}"
            );

            // 4. Process & signal mask are intact: valid AArch64 execution still succeeds!
            let mk_fork_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 56),
                ldr_x(2, 1, 8),
                ldr_x(1, 1, 0),
                blr(9),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let ok = exec_aarch64_tree(
                &mut arena,
                &mk_fork_code,
                &[],
                &[LEAF_ID as u64, s as u64],
                &mut [],
                1,
                false,
                Some(1000),
            )
            .unwrap();
            assert_eq!(ok.status, 0);
            assert!(matches!(arena.node(ok.value_handle), Node::Fork(l, r) if l == LEAF_ID && r == s));
        }

        #[test]
        fn bench_aarch64_tree_cycles_measures_cntvct_ticks() {
            let mk_fork_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 56),
                ldr_x(2, 1, 8),
                ldr_x(1, 1, 0),
                blr(9),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let mut arena = Arena::new();
            let s = arena.stem(LEAF_ID);
            let res = bench_aarch64_tree_cycles(
                &mut arena,
                &mk_fork_code,
                &[],
                &[LEAF_ID as u64, s as u64],
                0,
                false,
                3,
                9,
                Some(2000),
            )
            .expect("bench_aarch64_tree_cycles should succeed");
            assert_eq!(res.status, 0);
            assert_eq!(res.samples_collected, 9);
            assert_eq!(res.counter_kind, "cntvct_el0");
            assert!(res.counter_freq_hz > 0);
            assert!(res.median_ticks > 0.0);
            assert!(res.median_ns > 0.0);
            assert!(matches!(arena.node(res.value_handle), Node::Fork(l, r) if l == LEAF_ID && r == s));
        }
    }
}
