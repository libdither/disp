//! Minimal W^X `mmap` + `mprotect` + I-cache-flushing AArch64 machine-code runner,
//! locked `X86TreeCtx` (`NativeTreeCtx`) ABI bridge, in-process `sigsetjmp`/`siglongjmp`
//! fault/timeout sandbox, and `cntvct_el0` microbenchmark harness for `lib/aarch64/*.disp`.
//!
//! Zero external crate dependencies: uses POSIX `mmap` / `mprotect` / `munmap` / `sigaction` /
//! `sigaltstack` / `pthread_sigmask` / `pthread_kill` / `__sigsetjmp` / `siglongjmp`,
//! ARMv8/ARMv9 `ctr_el0` + `dc cvau` + `dsb ish` + `ic ivau` + `dsb ish` + `isb` cache
//! maintenance, and EL0-accessible `cntvct_el0` timing directly on `aarch64` Linux/macOS hosts.
//!
//! Two calling conventions (AAPCS64):
//! 1. Word/memory runner (`exec_aarch64_word`, `MappedAarch64::call_word`):
//!    `extern "C" fn(x0: u64, x1: u64, x2: u64, x3: u64, x4_mem_ptr: *mut u64, x5_mem_len: u64) -> u64`
//! 2. Tree-arena runner (`exec_aarch64_tree`, `bench_aarch64_tree_cycles`, `MappedAarch64::call_tree`):
//!    `extern "C" fn(x0_ctx: *mut X86TreeCtx, x1_args: *const u64) -> u64`

#[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
use std::time::Instant;

use crate::arena::Arena;
#[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
use crate::arena::LEAF_ID;
#[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
use crate::tree_ctx::{AffinityGuard, CallMemo};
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
    cfg!(all(
        target_arch = "aarch64",
        any(target_os = "linux", target_os = "macos")
    ))
}

const MAX_CODE_BYTES: usize = 16 * 1024 * 1024;
const MAX_BENCH_SAMPLES: usize = 256;

/// Decoded ARMv8/v9 `CTR_EL0` cache-maintenance parameters.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct CtrEl0Info {
    /// Minimum instruction cache line size in bytes (`4 << CTR_EL0[3:0]`).
    iline: usize,
    /// Minimum data/unified cache line size in bytes (`4 << CTR_EL0[19:16]`).
    dline: usize,
    /// `CTR_EL0[28]`: D-cache clean to PoU not required for I-to-D coherence.
    idc: bool,
    /// `CTR_EL0[29]`: I-cache invalidation to PoU not required for I-to-D coherence.
    dic: bool,
}

#[inline]
const fn decode_ctr_el0(ctr: u64) -> CtrEl0Info {
    CtrEl0Info {
        iline: 4usize << (ctr & 0xf),
        dline: 4usize << ((ctr >> 16) & 0xf),
        idc: ((ctr >> 28) & 1) != 0,
        dic: ((ctr >> 29) & 1) != 0,
    }
}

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

#[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
mod posix {
    #[cfg(target_os = "linux")]
    use super::decode_ctr_el0;
    use super::X86TreeCtx;
    use crate::tree_ctx::{TreeCtx, STUCK};
    use std::ffi::c_void;
    use std::sync::atomic::{compiler_fence, fence, AtomicPtr, AtomicU32, AtomicUsize, Ordering};
    use std::sync::{Condvar, Mutex, MutexGuard};
    use std::time::{Duration, Instant};

    const PROT_READ: i32 = 0x1;
    const PROT_WRITE: i32 = 0x2;
    const PROT_EXEC: i32 = 0x4;
    const MAP_PRIVATE: i32 = 0x02;

    #[cfg(target_os = "macos")]
    const MAP_ANON: i32 = 0x1000;
    #[cfg(target_os = "linux")]
    const MAP_ANON: i32 = 0x20;

    #[cfg(target_os = "macos")]
    const SC_PAGESIZE: i32 = 29;
    #[cfg(target_os = "linux")]
    const SC_PAGESIZE: i32 = 30;

    pub const SIGILL: i32 = 4;
    #[cfg(target_os = "macos")]
    pub const SIGBUS: i32 = 10;
    #[cfg(target_os = "linux")]
    pub const SIGBUS: i32 = 7;
    pub const SIGSEGV: i32 = 11;
    pub const SIGALRM: i32 = 14;

    #[cfg(target_os = "macos")]
    const SIG_BLOCK: i32 = 1;
    #[cfg(target_os = "linux")]
    const SIG_BLOCK: i32 = 0;

    #[cfg(target_os = "macos")]
    const SIG_UNBLOCK: i32 = 2;
    #[cfg(target_os = "linux")]
    const SIG_UNBLOCK: i32 = 1;

    #[cfg(target_os = "macos")]
    const SIG_SETMASK: i32 = 3;
    #[cfg(target_os = "linux")]
    const SIG_SETMASK: i32 = 2;

    #[cfg(target_os = "macos")]
    const SA_ONSTACK: i32 = 0x0001;
    #[cfg(target_os = "linux")]
    const SA_ONSTACK: i32 = 0x0800_0000;

    const ALT_STACK_BYTES: usize = 128 * 1024;
    const SANDBOX_RT_BUDGET: i64 = 1_000_000;
    const SANDBOX_SIGS: [i32; 4] = [SIGALRM, SIGSEGV, SIGILL, SIGBUS];

    #[cfg(target_os = "macos")]
    #[repr(C)]
    #[derive(Clone, Copy)]
    struct SigSet {
        val: u32,
    }

    #[cfg(target_os = "linux")]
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

    #[cfg(target_os = "linux")]
    #[repr(C)]
    #[derive(Clone, Copy)]
    struct SigAction {
        sa_handler: usize,
        sa_mask: SigSet,
        sa_flags: i32,
        _pad: i32,
        sa_restorer: usize,
    }

    #[cfg(target_os = "macos")]
    #[repr(C)]
    #[derive(Clone, Copy)]
    struct StackT {
        ss_sp: *mut c_void,
        ss_size: usize,
        ss_flags: i32,
    }

    #[cfg(target_os = "linux")]
    #[repr(C)]
    #[derive(Clone, Copy)]
    struct StackT {
        ss_sp: *mut c_void,
        ss_flags: i32,
        _pad: i32,
        ss_size: usize,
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
        fn sigaltstack(ss: *const StackT, old_ss: *mut StackT) -> i32;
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
        #[cfg(target_os = "macos")]
        fn sigpending(set: *mut SigSet) -> i32;
        #[cfg(target_os = "macos")]
        fn sigismember(set: *const SigSet, signum: i32) -> i32;
        #[cfg(target_os = "macos")]
        fn sigwait(set: *const SigSet, sig: *mut i32) -> i32;
        #[cfg(target_os = "macos")]
        fn sys_icache_invalidate(start: *mut c_void, len: usize);
    }

    // Small assembly trampoline calling `sigsetjmp`/`__sigsetjmp` directly so Rust/LLVM
    // never needs `returns_twice` annotations across LTO/opt-level=3, zero `Drop` frames
    // exist between `sigsetjmp` and the JIT call, and all AAPCS64 callee-saved registers
    // (`x19..x28`, `d8..d15`, `x29`, `x30`) are preserved even against buggy JIT code.
    // Measures serialized `cntvct_el0` ticks exclusively around `blr x16`.
    macro_rules! define_guarded_invoke {
        ($sym:literal, $setjmp:literal, $elf_meta:literal, $elf_size:literal) => {
            core::arch::global_asm!(
                ".text",
                concat!(".globl ", $sym),
                $elf_meta,
                ".p2align 2",
                concat!($sym, ":"),
                "hint #34",
                "stp x29, x30, [sp, #-192]!",
                "mov x29, sp",
                "stp x19, x20, [sp, #16]",
                "stp x21, x22, [sp, #32]",
                "stp x23, x24, [sp, #48]",
                "stp x25, x26, [sp, #64]",
                "stp x27, x28, [sp, #80]",
                "stp x0, x2, [sp, #96]",
                "stp d8, d9, [sp, #128]",
                "stp d10, d11, [sp, #144]",
                "stp d12, d13, [sp, #160]",
                "stp d14, d15, [sp, #176]",
                "mov x19, x0",
                "mov x20, x2",
                "mov x0, x1",
                "mov w1, #1",
                concat!("bl ", $setjmp),
                "cbnz w0, 1f",
                "mov w9, #1",
                "stlr w9, [x20]",
                "isb",
                "mrs x21, cntvct_el0",
                "isb",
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
                "ldp d14, d15, [sp, #176]",
                "ldp d12, d13, [sp, #160]",
                "ldp d10, d11, [sp, #144]",
                "ldp d8, d9, [sp, #128]",
                "ldp x27, x28, [sp, #80]",
                "ldp x25, x26, [sp, #64]",
                "ldp x23, x24, [sp, #48]",
                "ldp x21, x22, [sp, #32]",
                "ldp x19, x20, [sp, #16]",
                "ldp x29, x30, [sp], #192",
                "ret",
                $elf_size,
            );
        };
    }

    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    define_guarded_invoke!(
        "disp_aarch64_invoke_guarded",
        "__sigsetjmp",
        ".type disp_aarch64_invoke_guarded, %function",
        ".size disp_aarch64_invoke_guarded, .-disp_aarch64_invoke_guarded"
    );

    #[cfg(all(target_os = "linux", not(target_env = "gnu")))]
    define_guarded_invoke!(
        "disp_aarch64_invoke_guarded",
        "sigsetjmp",
        ".type disp_aarch64_invoke_guarded, %function",
        ".size disp_aarch64_invoke_guarded, .-disp_aarch64_invoke_guarded"
    );

    #[cfg(target_os = "macos")]
    define_guarded_invoke!("_disp_aarch64_invoke_guarded", "_sigsetjmp", "", "");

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
    #[cfg(target_os = "linux")]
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
        let info = decode_ctr_el0(ctr);
        let begin = start as usize;
        let end = begin.saturating_add(len);

        if !info.idc {
            let mut addr = begin & !(info.dline - 1);
            while addr < end {
                core::arch::asm!("dc cvau, {0}", in(reg) addr, options(nostack, preserves_flags));
                let Some(next) = addr.checked_add(info.dline) else { break };
                addr = next;
            }
        }
        core::arch::asm!("dsb ish", options(nostack, preserves_flags));

        if !info.dic {
            let mut addr = begin & !(info.iline - 1);
            while addr < end {
                core::arch::asm!("ic ivau, {0}", in(reg) addr, options(nostack, preserves_flags));
                let Some(next) = addr.checked_add(info.iline) else { break };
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
            if total == 0 {
                return Err("aarch64 runner: empty mapping".into());
            }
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
    static SANDBOX_TIMED_OUT: AtomicU32 = AtomicU32::new(0);
    static SANDBOX_JMP_BUF: AtomicPtr<SigJmpBuf> = AtomicPtr::new(std::ptr::null_mut());
    static SANDBOX_CTX: AtomicPtr<TreeCtx> = AtomicPtr::new(std::ptr::null_mut());
    // Queried and written strictly under `SANDBOX_LOCK` with a `Release` fence BEFORE installing
    // our signal handlers, and read after an `Acquire` fence if a non-sandbox thread faults.
    static mut SANDBOX_OLD_ACTS: [SigAction; 4] = unsafe { std::mem::zeroed() };

    struct WatchdogState {
        active: bool,
        tid: usize,
        deadline: Instant,
    }

    fn watchdog() -> Result<&'static (Mutex<WatchdogState>, Condvar), String> {
        static WD: Mutex<Option<&'static (Mutex<WatchdogState>, Condvar)>> = Mutex::new(None);
        let mut slot = WD.lock().unwrap_or_else(|e| e.into_inner());
        if let Some(state) = *slot {
            return Ok(state);
        }
        let boxed = Box::new((
            Mutex::new(WatchdogState {
                active: false,
                tid: 0,
                deadline: Instant::now(),
            }),
            Condvar::new(),
        ));
        let raw_ptr = Box::into_raw(boxed);
        let state_ref: &'static (Mutex<WatchdogState>, Condvar) = unsafe { &*raw_ptr };
        match std::thread::Builder::new()
            .name("disp-aarch64-watchdog".into())
            .spawn(move || {
                let (mu, cv) = state_ref;
                let mut g = mu.lock().unwrap_or_else(|e| e.into_inner());
                loop {
                    while !g.active {
                        g = cv.wait(g).unwrap_or_else(|e| e.into_inner());
                    }
                    let now = Instant::now();
                    if now < g.deadline {
                        let rem = g.deadline.saturating_duration_since(now);
                        let (ng, _) = cv.wait_timeout(g, rem).unwrap_or_else(|e| e.into_inner());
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
            }) {
            Ok(_) => {
                *slot = Some(state_ref);
                Ok(state_ref)
            }
            Err(e) => {
                // Reclaim allocation on transient spawn failure so subsequent calls can retry.
                unsafe { drop(Box::from_raw(raw_ptr)) };
                Err(format!("aarch64 sandbox: watchdog thread spawn failed: {e}"))
            }
        }
    }

    extern "C" fn sandbox_signal_handler(sig: i32) {
        let me = unsafe { pthread_self() };
        if me == SANDBOX_TID.load(Ordering::Acquire) {
            if SANDBOX_ARMED.swap(0, Ordering::AcqRel) == 1 {
                let buf = SANDBOX_JMP_BUF.load(Ordering::Acquire);
                if !buf.is_null() {
                    unsafe { siglongjmp(buf, sig) };
                }
            } else if sig == SIGALRM {
                // Arrived while disarmed inside a Rust `rt_*` callback: never `siglongjmp`
                // across live Rust frames/allocator locks; let the wrapper abort cleanly on return.
                SANDBOX_TIMED_OUT.store(1, Ordering::Release);
                return;
            }
        }
        // Stray/late SIGALRM is harmless; restore prior handler and re-raise genuine faults.
        if sig != SIGALRM {
            fence(Ordering::Acquire);
            unsafe {
                let mut restore: SigAction = std::mem::zeroed();
                restore.sa_handler = 0; // SIG_DFL fallback
                sigemptyset(&mut restore.sa_mask);
                for (i, &s) in SANDBOX_SIGS.iter().enumerate() {
                    if s == sig {
                        let prev = SANDBOX_OLD_ACTS[i];
                        if prev.sa_handler != sandbox_signal_handler as *const () as usize {
                            restore = prev;
                        }
                        break;
                    }
                }
                sigaction(sig, &restore, std::ptr::null_mut());
                raise(sig);
            }
        }
    }

    // ─── Sandbox-Safe `rt_*` Wrappers (Zero `siglongjmp` Across Rust Frames) ──

    pub struct SandboxCtxGuard;

    impl SandboxCtxGuard {
        pub fn bind(ctx: *mut TreeCtx) -> Self {
            SANDBOX_CTX.store(ctx, Ordering::Release);
            SandboxCtxGuard
        }
    }

    impl Drop for SandboxCtxGuard {
        fn drop(&mut self) {
            SANDBOX_CTX.store(std::ptr::null_mut(), Ordering::Release);
        }
    }

    /// Validate that JIT passed the active `TreeCtx` pointer before disarming the sandbox.
    /// If mismatched (e.g. buggy JIT clobbered `x0`), abort cleanly via `siglongjmp(SIGSEGV)`
    /// from this zero-`Drop` wrapper rather than dereferencing an invalid pointer while disarmed.
    #[inline(always)]
    unsafe fn sandbox_enter_rt(ctx: *mut TreeCtx) {
        let expected = SANDBOX_CTX.load(Ordering::Acquire);
        if ctx.is_null() || ctx != expected {
            SANDBOX_ARMED.store(0, Ordering::SeqCst);
            let buf = SANDBOX_JMP_BUF.load(Ordering::Acquire);
            if !buf.is_null() {
                siglongjmp(buf, SIGSEGV);
            }
        }
        SANDBOX_ARMED.store(0, Ordering::SeqCst);
        compiler_fence(Ordering::SeqCst);
    }

    #[inline(always)]
    unsafe fn sandbox_rearm_or_abort() {
        compiler_fence(Ordering::SeqCst);
        SANDBOX_ARMED.store(1, Ordering::SeqCst);
        if SANDBOX_TIMED_OUT.load(Ordering::SeqCst) != 0
            && SANDBOX_ARMED.swap(0, Ordering::AcqRel) == 1
        {
            let buf = SANDBOX_JMP_BUF.load(Ordering::Acquire);
            if !buf.is_null() {
                siglongjmp(buf, SIGALRM);
            }
        }
    }

    #[inline(never)]
    unsafe fn sb_inner_whnf_word(ctx: *mut TreeCtx, h: u64) -> u64 {
        if SANDBOX_TIMED_OUT.load(Ordering::Acquire) != 0 {
            return STUCK;
        }
        let a = &mut *(*ctx).arena;
        let n = a.node_count() as u64;
        if h == 0 || h >= n {
            return STUCK;
        }
        let mut budget = SANDBOX_RT_BUDGET;
        let w = match a.whnf(h as u32, &mut budget) {
            Ok(w) => a.raw_word(w),
            Err(_) => STUCK,
        };
        (*ctx).refresh();
        w
    }

    #[inline(never)]
    unsafe fn sb_inner_mk_stem(ctx: *mut TreeCtx, c: u64) -> u64 {
        if SANDBOX_TIMED_OUT.load(Ordering::Acquire) != 0 {
            return STUCK;
        }
        let a = &mut *(*ctx).arena;
        let n = a.node_count() as u64;
        if c == 0 || c >= n {
            return STUCK;
        }
        let h = a.stem(c as u32);
        (*ctx).refresh();
        h as u64
    }

    #[inline(never)]
    unsafe fn sb_inner_mk_fork(ctx: *mut TreeCtx, l: u64, r: u64) -> u64 {
        if SANDBOX_TIMED_OUT.load(Ordering::Acquire) != 0 {
            return STUCK;
        }
        let a = &mut *(*ctx).arena;
        let n = a.node_count() as u64;
        if l == 0 || l >= n || r == 0 || r >= n {
            return STUCK;
        }
        let h = a.fork(l as u32, r as u32);
        (*ctx).refresh();
        h as u64
    }

    #[inline(never)]
    unsafe fn sb_inner_equal(ctx: *mut TreeCtx, a_h: u64, b_h: u64) -> u64 {
        if SANDBOX_TIMED_OUT.load(Ordering::Acquire) != 0 {
            return 2;
        }
        let a = &mut *(*ctx).arena;
        let n = a.node_count() as u64;
        if a_h == 0 || a_h >= n || b_h == 0 || b_h >= n {
            return 2;
        }
        let mut budget = SANDBOX_RT_BUDGET;
        let r = match a.equal(a_h as u32, b_h as u32, &mut budget) {
            Ok(e) => e as u64,
            Err(_) => 2,
        };
        (*ctx).refresh();
        r
    }

    #[inline(never)]
    unsafe fn sb_inner_tapply(ctx: *mut TreeCtx, f: u64, x: u64) -> u64 {
        if SANDBOX_TIMED_OUT.load(Ordering::Acquire) != 0 {
            return STUCK;
        }
        let a = &mut *(*ctx).arena;
        let n = a.node_count() as u64;
        if f == 0 || f >= n || x == 0 || x >= n {
            return STUCK;
        }
        let mut budget = SANDBOX_RT_BUDGET;
        let r = match a.reduce(f as u32, x as u32, &mut budget) {
            Ok(h) => h as u64,
            Err(_) => STUCK,
        };
        (*ctx).refresh();
        r
    }

    #[inline(never)]
    unsafe fn sb_inner_memo_get(ctx: *mut TreeCtx, func_idx: u64, a0: u64, a1: u64, a2: u64) -> u64 {
        if SANDBOX_TIMED_OUT.load(Ordering::Acquire) != 0 {
            return STUCK;
        }
        crate::tree_ctx::rt_memo_get(ctx, func_idx, a0, a1, a2)
    }

    #[inline(never)]
    unsafe fn sb_inner_memo_put(
        ctx: *mut TreeCtx,
        func_idx: u64,
        a0: u64,
        a1: u64,
        a2: u64,
        val: u64,
    ) -> u64 {
        if SANDBOX_TIMED_OUT.load(Ordering::Acquire) != 0 {
            return val;
        }
        crate::tree_ctx::rt_memo_put(ctx, func_idx, a0, a1, a2, val)
    }

    // Outer `extern "C"` wrappers hold ONLY `Copy` scalars/pointers so calling `siglongjmp`
    // in `sandbox_enter_rt()` / `sandbox_rearm_or_abort()` never unwinds any `Drop` frame.
    extern "C" fn sb_rt_whnf_word(ctx: *mut TreeCtx, h: u64) -> u64 {
        unsafe { sandbox_enter_rt(ctx) };
        let out = unsafe { sb_inner_whnf_word(ctx, h) };
        unsafe { sandbox_rearm_or_abort() };
        out
    }

    extern "C" fn sb_rt_mk_stem(ctx: *mut TreeCtx, c: u64) -> u64 {
        unsafe { sandbox_enter_rt(ctx) };
        let out = unsafe { sb_inner_mk_stem(ctx, c) };
        unsafe { sandbox_rearm_or_abort() };
        out
    }

    extern "C" fn sb_rt_mk_fork(ctx: *mut TreeCtx, l: u64, r: u64) -> u64 {
        unsafe { sandbox_enter_rt(ctx) };
        let out = unsafe { sb_inner_mk_fork(ctx, l, r) };
        unsafe { sandbox_rearm_or_abort() };
        out
    }

    extern "C" fn sb_rt_equal(ctx: *mut TreeCtx, a: u64, b: u64) -> u64 {
        unsafe { sandbox_enter_rt(ctx) };
        let out = unsafe { sb_inner_equal(ctx, a, b) };
        unsafe { sandbox_rearm_or_abort() };
        out
    }

    extern "C" fn sb_rt_tapply(ctx: *mut TreeCtx, f: u64, x: u64) -> u64 {
        unsafe { sandbox_enter_rt(ctx) };
        let out = unsafe { sb_inner_tapply(ctx, f, x) };
        unsafe { sandbox_rearm_or_abort() };
        out
    }

    extern "C" fn sb_rt_memo_get(ctx: *mut TreeCtx, func_idx: u64, a0: u64, a1: u64, a2: u64) -> u64 {
        unsafe { sandbox_enter_rt(ctx) };
        let out = unsafe { sb_inner_memo_get(ctx, func_idx, a0, a1, a2) };
        unsafe { sandbox_rearm_or_abort() };
        out
    }

    extern "C" fn sb_rt_memo_put(
        ctx: *mut TreeCtx,
        func_idx: u64,
        a0: u64,
        a1: u64,
        a2: u64,
        val: u64,
    ) -> u64 {
        unsafe { sandbox_enter_rt(ctx) };
        let out = unsafe { sb_inner_memo_put(ctx, func_idx, a0, a1, a2, val) };
        unsafe { sandbox_rearm_or_abort() };
        out
    }

    pub fn install_sandbox_vtable(ctx: &mut X86TreeCtx) {
        ctx.set_vtable(
            sb_rt_whnf_word as *const () as usize,
            sb_rt_mk_stem as *const () as usize,
            sb_rt_mk_fork as *const () as usize,
            sb_rt_equal as *const () as usize,
            sb_rt_tapply as *const () as usize,
            sb_rt_memo_get as *const () as usize,
            sb_rt_memo_put as *const () as usize,
        );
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

    /// RAII guard installing an alternate signal stack (`SA_ONSTACK`), `SIGALRM`/`SIGSEGV`/
    /// `SIGILL`/`SIGBUS` handlers, and an optional thread-targeted timeout watchdog.
    pub struct SandboxGuard {
        _lock: MutexGuard<'static, ()>,
        old_acts: [SigAction; 4],
        prev_mask: SigSet,
        old_altstack: Option<StackT>,
        _alt_stack_mem: Box<[u8]>,
        watchdog_ref: Option<&'static (Mutex<WatchdogState>, Condvar)>,
        timeout_ms: u32,
        jmp_buf: Box<SigJmpBuf>,
    }

    impl SandboxGuard {
        pub fn enter(timeout_ms: Option<u32>) -> Result<Self, String> {
            let effective_ms = timeout_ms.unwrap_or(0);
            let watchdog_ref = if effective_ms > 0 {
                Some(watchdog()?)
            } else {
                None
            };

            let lock = SANDBOX_LOCK.lock().unwrap_or_else(|e| e.into_inner());
            let mut jmp_buf = Box::new(SigJmpBuf::zeroed());
            let mut alt_stack_mem = vec![0u8; ALT_STACK_BYTES].into_boxed_slice();
            let mut old_acts = [unsafe { std::mem::zeroed::<SigAction>() }; 4];
            let mut prev_mask = unsafe { std::mem::zeroed::<SigSet>() };
            let mut unblock = unsafe { std::mem::zeroed::<SigSet>() };
            let mut old_altstack = None;

            unsafe {
                let new_ss = StackT {
                    ss_sp: alt_stack_mem.as_mut_ptr() as *mut c_void,
                    ss_size: alt_stack_mem.len(),
                    ss_flags: 0,
                    #[cfg(target_os = "linux")]
                    _pad: 0,
                };
                let mut prev_ss: StackT = std::mem::zeroed();
                if sigaltstack(&new_ss, &mut prev_ss) == 0 {
                    old_altstack = Some(prev_ss);
                }

                sigemptyset(&mut unblock);
                for &s in &SANDBOX_SIGS {
                    sigaddset(&mut unblock, s);
                }
                if pthread_sigmask(SIG_UNBLOCK, &unblock, &mut prev_mask) != 0 {
                    if let Some(prev) = old_altstack {
                        let _ = sigaltstack(&prev, std::ptr::null_mut());
                    }
                    return Err("aarch64 sandbox: pthread_sigmask failed".into());
                }

                // Query and publish prior handlers BEFORE installing `sandbox_signal_handler`
                // so any concurrent non-sandbox thread faulting sees an initialized `SANDBOX_OLD_ACTS`.
                for (i, &s) in SANDBOX_SIGS.iter().enumerate() {
                    if sigaction(s, std::ptr::null(), &mut old_acts[i]) != 0 {
                        pthread_sigmask(SIG_SETMASK, &prev_mask, std::ptr::null_mut());
                        if let Some(prev) = old_altstack {
                            let _ = sigaltstack(&prev, std::ptr::null_mut());
                        }
                        return Err(format!(
                            "aarch64 sandbox: sigaction query({}) failed",
                            signal_name(s)
                        ));
                    }
                }
                SANDBOX_OLD_ACTS = old_acts;
                fence(Ordering::Release);

                let mut act: SigAction = std::mem::zeroed();
                act.sa_handler = sandbox_signal_handler as *const () as usize;
                sigemptyset(&mut act.sa_mask);
                act.sa_flags = if old_altstack.is_some() { SA_ONSTACK } else { 0 };

                for (i, &s) in SANDBOX_SIGS.iter().enumerate() {
                    if sigaction(s, &act, std::ptr::null_mut()) != 0 {
                        for j in 0..i {
                            sigaction(SANDBOX_SIGS[j], &old_acts[j], std::ptr::null_mut());
                        }
                        pthread_sigmask(SIG_SETMASK, &prev_mask, std::ptr::null_mut());
                        if let Some(prev) = old_altstack {
                            let _ = sigaltstack(&prev, std::ptr::null_mut());
                        }
                        return Err(format!(
                            "aarch64 sandbox: sigaction({}) failed",
                            signal_name(s)
                        ));
                    }
                }
            }

            let tid = unsafe { pthread_self() };
            SANDBOX_ARMED.store(0, Ordering::Release);
            SANDBOX_TIMED_OUT.store(0, Ordering::Release);
            SANDBOX_TID.store(tid, Ordering::Release);
            SANDBOX_JMP_BUF.store(jmp_buf.as_mut() as *mut SigJmpBuf, Ordering::Release);

            if let Some((mu, cv)) = watchdog_ref {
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
                old_altstack,
                _alt_stack_mem: alt_stack_mem,
                watchdog_ref,
                timeout_ms: effective_ms,
                jmp_buf,
            })
        }

        /// Invoke `call_args.f(a0..a5)` inside the `sigsetjmp`/`siglongjmp` sandbox, measuring
        /// raw `cntvct_el0` ticks exclusively around `blr`.
        pub fn invoke(&mut self, call_args: &mut GuardedCallArgs) -> Result<(u64, u64), String> {
            SANDBOX_TIMED_OUT.store(0, Ordering::Release);
            let sig = unsafe {
                disp_aarch64_invoke_guarded(
                    call_args as *mut GuardedCallArgs,
                    self.jmp_buf.as_mut() as *mut SigJmpBuf,
                    &SANDBOX_ARMED as *const AtomicU32,
                )
            };
            if sig == 0 {
                Ok((call_args.ret, call_args.ticks))
            } else if sig == SIGALRM && self.watchdog_ref.is_some() {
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
            if let Some((mu, cv)) = self.watchdog_ref {
                let mut g = mu.lock().unwrap_or_else(|e| e.into_inner());
                g.active = false;
                cv.notify_one();
                drop(g);

                // Drain any pending SIGALRM synchronously before restoring the prior handler.
                unsafe {
                    let mut alrm_set: SigSet = std::mem::zeroed();
                    sigemptyset(&mut alrm_set);
                    sigaddset(&mut alrm_set, SIGALRM);
                    let _ = pthread_sigmask(SIG_BLOCK, &alrm_set, std::ptr::null_mut());
                    #[cfg(target_os = "linux")]
                    {
                        let zero = Timespec {
                            tv_sec: 0,
                            tv_nsec: 0,
                        };
                        let _ = sigtimedwait(&alrm_set, std::ptr::null_mut(), &zero);
                    }
                    #[cfg(target_os = "macos")]
                    {
                        let mut pending: SigSet = std::mem::zeroed();
                        if sigpending(&mut pending) == 0 && sigismember(&pending, SIGALRM) == 1 {
                            let mut got: i32 = 0;
                            let _ = sigwait(&alrm_set, &mut got);
                        }
                    }
                }
            }
            SANDBOX_TIMED_OUT.store(0, Ordering::Release);
            SANDBOX_CTX.store(std::ptr::null_mut(), Ordering::Release);
            SANDBOX_JMP_BUF.store(std::ptr::null_mut(), Ordering::Release);
            SANDBOX_TID.store(0, Ordering::Release);
            unsafe {
                for (i, &s) in SANDBOX_SIGS.iter().enumerate() {
                    let _ = sigaction(s, &self.old_acts[i], std::ptr::null_mut());
                }
                let _ = pthread_sigmask(SIG_SETMASK, &self.prev_mask, std::ptr::null_mut());
                if let Some(prev) = self.old_altstack {
                    let _ = sigaltstack(&prev, std::ptr::null_mut());
                }
            }
        }
    }
}

/// Persistent W^X-mapped AArch64 machine-code handle reused across native morphism invocations
/// (zero `mmap`/`mprotect`/`munmap` overhead per call).
pub(crate) struct MappedAarch64 {
    #[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
    inner: posix::MappedExec,
}

impl MappedAarch64 {
    pub(crate) fn new(code: &[u8]) -> Result<Self, String> {
        validate_code_bytes(code, "aarch64 runner")?;
        #[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
        {
            Ok(MappedAarch64 {
                inner: posix::MappedExec::new(code)?,
            })
        }
        #[cfg(not(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos"))))]
        {
            Err("aarch64 runner: native execution requires an aarch64 Linux or macOS host".into())
        }
    }

    /// Invoke mapped word-ABI function (`X0..X3 = args[0..4]`, `X4 = mem`, `X5 = len`) -> `X0`.
    #[inline]
    pub(crate) fn call_word(&self, args: &[u64], mem: &mut [u64]) -> Result<u64, String> {
        #[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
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
        #[cfg(not(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos"))))]
        {
            let _ = (args, mem);
            Err("aarch64 runner: native execution requires an aarch64 Linux or macOS host".into())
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
        #[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
        {
            let f = self.inner.as_tree_fn();
            let false_id = arena.stem(LEAF_ID) as u64;
            let mut memo_map = CallMemo::default();
            let dummy_arg = LEAF_ID as u64;
            let (mut ctx, args_ptr) = unsafe {
                X86TreeCtx::from_slices(
                    arena as *mut Arena,
                    if use_memo { Some(&mut memo_map) } else { None },
                    tconsts,
                    args,
                    mem,
                    false_id,
                    &dummy_arg,
                )
            };
            let ret = f(&mut ctx as *mut X86TreeCtx, args_ptr);
            X86TreeCtx::check_return(arena, ctx.status_out, ret, "aarch64 tree runner")
        }
        #[cfg(not(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos"))))]
        {
            let _ = (mem, use_memo);
            Err("aarch64 tree runner: native execution requires an aarch64 Linux or macOS host".into())
        }
    }
}

#[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
fn invoke_tree_guarded(
    guard: &mut posix::SandboxGuard,
    entry_addr: usize,
    arena: &mut Arena,
    memo_map: &mut CallMemo,
    use_memo: bool,
    tconsts: &[u64],
    args: &[u64],
    mem: &mut [u64],
    false_id: u64,
    label: &str,
) -> Result<(u64, u32, u64), String> {
    let dummy_arg = LEAF_ID as u64;
    let (mut ctx, args_ptr) = unsafe {
        X86TreeCtx::from_slices(
            arena as *mut Arena,
            if use_memo { Some(memo_map) } else { None },
            tconsts,
            args,
            mem,
            false_id,
            &dummy_arg,
        )
    };
    posix::install_sandbox_vtable(&mut ctx);
    let _ctx_guard = posix::SandboxCtxGuard::bind(&mut ctx.tree as *mut crate::tree_ctx::TreeCtx);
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
    let (ret, ticks) = guard.invoke(&mut call)?;
    let (st, h) = X86TreeCtx::check_return(arena, ctx.status_out, ret, label)?;
    Ok((st, h, ticks))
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
    #[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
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
    #[cfg(not(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos"))))]
    {
        let _ = (mapped, args, mem, reps, timeout_ms);
        Err("aarch64 runner: native execution requires an aarch64 Linux or macOS host".into())
    }
}

/// Execute emitted AArch64 machine code against a live Disp `Arena` (`X86TreeCtx` ABI)
/// with sandbox-safe `rt_*` callbacks and `sigsetjmp`/`siglongjmp` timeout & fault recovery.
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
    #[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
    {
        let mut guard = posix::SandboxGuard::enter(timeout_ms)?;
        let runs = reps.max(1);
        let false_id = arena.stem(LEAF_ID) as u64;
        let mut memo_map = CallMemo::default();
        let entry_addr = mapped.inner.entry_addr();
        let mut last_status = 0u64;
        let mut last_handle = LEAF_ID;

        let t0 = Instant::now();
        for _ in 0..runs {
            memo_map.clear();
            let (st, h, _) = invoke_tree_guarded(
                &mut guard,
                entry_addr,
                arena,
                &mut memo_map,
                use_memo,
                tconsts,
                args,
                mem,
                false_id,
                "aarch64 tree runner",
            )?;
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
    #[cfg(not(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos"))))]
    {
        let _ = (mapped, mem, reps, use_memo, timeout_ms);
        Err("aarch64 tree runner: native execution requires an aarch64 Linux or macOS host".into())
    }
}

/// Measure tree-domain AArch64 machine code (`X86TreeCtx` ABI) on a live `Arena` using EL0
/// `cntvct_el0` virtual timer ticks (with `isb` serialization), CPU pinning, single persistent
/// `MappedAarch64`, and sandbox-safe `rt_*` callbacks with timeout/fault recovery.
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

    #[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
    {
        let mut mem = vec![0u64; mem_words as usize];
        let freq_hz = posix::read_cntfrq_hz();
        let _pin = AffinityGuard::pin(None);
        let mut guard = posix::SandboxGuard::enter(timeout_ms)?;
        let false_id = arena.stem(LEAF_ID) as u64;
        let mut memo_map = CallMemo::default();
        let entry_addr = mapped.inner.entry_addr();

        let mut last_status = 0u64;
        let mut last_handle = LEAF_ID;

        for _ in 0..warmup {
            mem.fill(0);
            memo_map.clear();
            let (st, h, _) = invoke_tree_guarded(
                &mut guard,
                entry_addr,
                arena,
                &mut memo_map,
                use_memo,
                tconsts,
                args,
                &mut mem,
                false_id,
                "aarch64 tree bench",
            )?;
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
        let mut wall_ns_samples = Vec::with_capacity(n_samples);
        for _ in 0..n_samples {
            mem.fill(0);
            memo_map.clear();
            let wall0 = Instant::now();
            let (st, h, ticks) = invoke_tree_guarded(
                &mut guard,
                entry_addr,
                arena,
                &mut memo_map,
                use_memo,
                tconsts,
                args,
                &mut mem,
                false_id,
                "aarch64 tree bench",
            )?;
            let ns = wall0.elapsed().as_secs_f64() * 1e9;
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
            wall_ns_samples.push(ns);
        }

        tick_samples.sort_by(|a, b| a.total_cmp(b));
        wall_ns_samples.sort_by(|a, b| a.total_cmp(b));
        let n = tick_samples.len();
        let median_ticks = tick_samples[n / 2];
        let min_ticks = tick_samples[0];
        let q1 = tick_samples[n / 4];
        let q3 = tick_samples[(3 * n) / 4];
        let iqr_ticks = (q3 - q1).max(0.0);
        // Derive `median_ns` directly from `median_ticks` (excluding `sigsetjmp` overhead) when
        // `cntfrq_el0` is nonzero, falling back to wall-clock samples otherwise.
        let median_ns = if freq_hz > 0 {
            median_ticks * 1e9 / (freq_hz as f64)
        } else {
            wall_ns_samples[n / 2]
        };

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

    #[cfg(not(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos"))))]
    {
        let _ = (mapped, mem_words, use_memo, warmup, n_samples, timeout_ms);
        Err("aarch64 tree bench: native execution requires an aarch64 Linux or macOS host".into())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decode_ctr_el0_extracts_asymmetric_lines_and_flags() {
        // Symmetric GB10 hardware reading: IminLine=4 (64B), DminLine=4 (64B), IDC=1, DIC=0.
        let gb10 = decode_ctr_el0(0x9444_c004);
        assert_eq!(gb10.iline, 64);
        assert_eq!(gb10.dline, 64);
        assert!(gb10.idc);
        assert!(!gb10.dic);

        // Asymmetric host (e.g. Apple Silicon / big.LITTLE): IminLine=4 (64B), DminLine=5 (128B), IDC=0, DIC=1.
        let asym = decode_ctr_el0((1u64 << 29) | (5u64 << 16) | 4u64);
        assert_eq!(asym.iline, 64);
        assert_eq!(asym.dline, 128);
        assert!(!asym.idc);
        assert!(asym.dic);

        // Minimal 16B I-line vs 32B D-line, both flags clear.
        let small = decode_ctr_el0((3u64 << 16) | 2u64);
        assert_eq!(small.iline, 16);
        assert_eq!(small.dline, 32);
        assert!(!small.idc);
        assert!(!small.dic);
    }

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

    #[cfg(all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos")))]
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
        const fn subs_imm(rd: u32, rn: u32, imm12: u32) -> u32 {
            0xf100_0000 | (imm12 << 10) | (rn << 5) | rd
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
        const fn b_rel(insns: i32) -> u32 {
            0x1400_0000 | ((insns as u32) & 0x03ff_ffff)
        }
        const fn b_ne(insns: i32) -> u32 {
            0x5400_0001 | (((insns as u32) & 0x7ffff) << 5)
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
                ldr_x(9, 0, 48),
                ldr_x(1, 1, 0),
                blr(9),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let r_stem = exec_aarch64_tree(&mut arena, &mk_stem_code, &[], &[s as u64], &mut [], 1, false, Some(1000)).unwrap();
            assert_eq!(r_stem.status, 0);
            assert_eq!(arena.node(r_stem.value_handle), Node::Stem(s));

            // 2. rt_mk_fork (+56): fork(a0, a1)
            let mk_fork_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 56),
                ldr_x(2, 1, 8),
                ldr_x(1, 1, 0),
                blr(9),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let r_fork = exec_aarch64_tree(&mut arena, &mk_fork_code, &[], &[LEAF_ID as u64, s as u64], &mut [], 1, false, Some(1000)).unwrap();
            assert_eq!(r_fork.status, 0);
            assert_eq!(r_fork.value_handle, f_ls);

            // 3. rt_whnf_word (+40): force Fork(Leaf, s) and extract right child `(word >> 33)`
            let whnf_right_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 40),
                ldr_x(1, 1, 0),
                blr(9),
                ubfx_x(0, 0, 33, 31),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let r_whnf = exec_aarch64_tree(&mut arena, &whnf_right_code, &[], &[f_ls as u64], &mut [], 1, false, Some(1000)).unwrap();
            assert_eq!(r_whnf.status, 0);
            assert_eq!(r_whnf.value_handle, s);

            // 4. rt_equal (+64) + false_id (+128): return LEAF_ID if equal else ctx.false_id
            let eq_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -32),
                stp_off(19, 20, 31, 16),
                mov_x(19, 0),
                ldr_x(9, 0, 64),
                ldr_x(2, 1, 8),
                ldr_x(1, 1, 0),
                blr(9),
                movz_x(10, LEAF_ID),
                ldr_x(11, 19, 128),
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
                ldr_x(9, 0, 72),
                ldr_x(2, 1, 8),
                ldr_x(1, 1, 0),
                blr(9),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let r_app = exec_aarch64_tree(&mut arena, &tapply_code, &[], &[f_ls as u64, LEAF_ID as u64], &mut [], 1, false, Some(1000)).unwrap();
            assert_eq!(r_app.status, 0);
            assert_eq!(r_app.value_handle, s);

            // 6. rt_memo_get (+80) + rt_memo_put (+88) + tconsts_ptr (+96)
            let memo_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -48),
                stp_off(19, 20, 31, 16),
                stp_off(21, 22, 31, 32),
                mov_x(19, 0),
                ldr_x(20, 1, 0),
                ldr_x(21, 1, 8),
                ldr_x(9, 19, 96),
                ldr_x(22, 9, 0),
                mov_x(0, 19),
                movz_x(1, 7),
                mov_x(2, 20),
                mov_x(3, 21),
                movz_x(4, 0),
                mov_x(5, 22),
                ldr_x(9, 19, 88),
                blr(9),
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
            let r_memo = exec_aarch64_tree(&mut arena, &memo_code, &[f_ls as u64], &[LEAF_ID as u64, s as u64], &mut [], 1, true, Some(1000)).unwrap();
            assert_eq!(r_memo.status, 0);
            assert_eq!(r_memo.value_handle, f_ls);
        }

        #[test]
        fn aarch64_morphism_dispatches_natively_and_falls_back_on_trap_or_stuck() {
            let mk_fork_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 56),
                ldr_x(2, 1, 8),
                ldr_x(1, 1, 0),
                blr(9),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let trap_code = words_to_bytes(&[
                movz_x(9, 1),
                str_x(9, 0, 104),
                movz_x(0, 1),
                RET,
            ]);
            let stuck_code = words_to_bytes(&[movn_x(0, 0), RET]);

            let mut arena = Arena::new();
            let s = arena.stem(LEAF_ID);
            let spec = arena.fork(LEAF_ID, s);
            assert!(arena.register_aarch64_morphism_bytes(spec, &mk_fork_code, &[], 2, true, 0, false));
            assert!(matches!(arena.node(spec), Node::Fork(l, r) if l == LEAF_ID && r == s));

            let mut budget = 1000i64;
            let partial = arena.reduce(spec, LEAF_ID, &mut budget).ok().unwrap();
            assert!(matches!(arena.node(partial), Node::Susp(_, _)));
            let hits0 = arena.morphisms.hits;
            let res = arena.reduce(partial, s, &mut budget).ok().unwrap();
            assert!(matches!(arena.node(res), Node::Fork(l, r) if l == LEAF_ID && r == s));
            assert_eq!(arena.morphisms.hits, hits0 + 1);

            let s2 = arena.stem(s);
            let spec2 = arena.fork(LEAF_ID, s2);
            assert!(arena.register_aarch64_morphism_bytes(spec2, &trap_code, &[], 1, true, 0, false));
            let fb0 = arena.morphisms.fallbacks;
            assert_eq!(arena.reduce(spec2, LEAF_ID, &mut budget).ok().unwrap(), s2);
            assert_eq!(arena.morphisms.fallbacks, fb0 + 1);

            let s3 = arena.stem(s2);
            let spec3 = arena.fork(LEAF_ID, s3);
            assert!(arena.register_aarch64_morphism_bytes(spec3, &stuck_code, &[], 1, true, 0, false));
            let fb1 = arena.morphisms.fallbacks;
            assert_eq!(arena.reduce(spec3, LEAF_ID, &mut budget).ok().unwrap(), s3);
            assert_eq!(arena.morphisms.fallbacks, fb1 + 1);

            arena.disable_morphisms();
            assert!(arena.morphisms.is_empty());
            assert!(!arena.register_aarch64_morphism_bytes(spec, &mk_fork_code, &[], 2, true, 0, false));
        }

        #[test]
        fn gc_compact_preserves_aarch64_morphism_spec_and_tconsts() {
            let code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 96),
                ldr_x(2, 1, 0),
                ldr_x(1, 9, 0),
                ldr_x(10, 0, 56),
                blr(10),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);

            let mut arena = Arena::new();
            let s = arena.stem(LEAF_ID);
            let wm = arena.node_count();

            let mut junk = LEAF_ID;
            for _ in 0..2048 {
                junk = arena.fork(junk, s);
            }
            assert_ne!(junk, 0);

            let tconst_inner = arena.stem(s);
            let tconst = arena.fork(tconst_inner, LEAF_ID);
            let spec_inner = arena.fork(s, tconst_inner);
            let spec = arena.fork(LEAF_ID, spec_inner);
            assert!(arena.register_aarch64_morphism_bytes(spec, &code, &[tconst as u64], 1, true, 0, false));

            let mut roots = [spec];
            let reclaimed = arena.gc_compact(wm, &mut roots);
            let spec_after = roots[0];
            assert!(reclaimed >= 2000, "expected >=2000 reclaimed, got {reclaimed}");
            assert!(spec_after < spec, "spec handle should have slid down after compaction");

            let hits0 = arena.morphisms.hits;
            let mut budget = 1000i64;
            let out = arena.reduce(spec_after, s, &mut budget).ok().unwrap();
            assert_eq!(arena.morphisms.hits, hits0 + 1);

            let exp_inner = arena.stem(s);
            let exp_tc = arena.fork(exp_inner, LEAF_ID);
            let exp_out = arena.fork(exp_tc, s);
            assert_eq!(out, exp_out);
        }

        #[test]
        fn sandbox_catches_infinite_loop_rt_loop_sigill_sigsegv_and_recovers() {
            let mut arena = Arena::new();
            let s = arena.stem(LEAF_ID);

            // 1. Tight infinite loop (`b .`) caught by SIGALRM timeout
            let loop_code = words_to_bytes(&[B_SELF]);
            let err_loop = exec_aarch64_tree(&mut arena, &loop_code, &[], &[], &mut [], 1, false, Some(60)).unwrap_err();
            assert!(err_loop.contains("timeout") && err_loop.contains("SIGALRM"), "got: {err_loop}");

            // 2. Infinite loop repeatedly allocating inside Rust `rt_mk_fork` (tests safe
            //    disarm/rearm boundary: SIGALRM during `rt_mk_fork` must NOT corrupt Arena or
            //    deadlock glibc malloc!).
            //    x19 = ctx, x20 = running handle (starts at LEAF_ID)
            //    loop: x20 = ctx.fn_mk_fork(x19, LEAF_ID, x20); b loop
            let rt_loop_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -32),
                stp_off(19, 20, 31, 16),
                mov_x(19, 0),
                movz_x(20, LEAF_ID),
                // loop body (pc = 4):
                mov_x(0, 19),
                movz_x(1, LEAF_ID),
                mov_x(2, 20),
                ldr_x(9, 19, 56),
                blr(9),
                mov_x(20, 0),
                b_rel(-6),
            ]);
            let err_rt = exec_aarch64_tree(&mut arena, &rt_loop_code, &[], &[], &mut [], 1, false, Some(50)).unwrap_err();
            assert!(err_rt.contains("timeout") && err_rt.contains("SIGALRM"), "got: {err_rt}");
            // Verify allocator & Arena are 100% healthy immediately after timeout inside `rt_mk_fork`!
            let post_stem = arena.stem(s);
            let post_fork = arena.fork(LEAF_ID, post_stem);
            assert!(matches!(arena.node(post_fork), Node::Fork(l, r) if l == LEAF_ID && r == post_stem));

            // 3. Illegal instruction (`udf #0`) caught by SIGILL
            let ill_code = words_to_bytes(&[UDF_0]);
            let err_ill = exec_aarch64_tree(&mut arena, &ill_code, &[], &[], &mut [], 1, false, Some(1000)).unwrap_err();
            assert!(err_ill.contains("SIGILL"), "got: {err_ill}");

            // 4. Bad memory read (`mov x9, #0; ldr x0, [x9]; ret`) caught by SIGSEGV
            let segv_code = words_to_bytes(&[movz_x(9, 0), ldr_x(0, 9, 0), RET]);
            let err_segv = exec_aarch64_tree(&mut arena, &segv_code, &[], &[], &mut [], 1, false, Some(1000)).unwrap_err();
            assert!(err_segv.contains("SIGSEGV"), "got: {err_segv}");

            // 5. Stack overflow (unbounded `stp x29, x30, [sp, #-16]!; b -4`) caught via SA_ONSTACK!
            let stack_ovf = words_to_bytes(&[stp_pre(29, 30, 31, -16), b_rel(-1)]);
            let err_ovf = exec_aarch64_tree(&mut arena, &stack_ovf, &[], &[], &mut [], 1, false, Some(1000)).unwrap_err();
            assert!(err_ovf.contains("SIGSEGV") || err_ovf.contains("SIGBUS"), "got: {err_ovf}");

            // 6. Buggy JIT clobbering `x0` (null or bogus `ctx`) before `rt_mk_fork` is caught
            //    by `SANDBOX_CTX` validation as SIGSEGV without killing the host process!
            let bad_ctx_null = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 56),
                movz_x(0, 0), // clobber ctx = null
                movz_x(1, LEAF_ID),
                movz_x(2, LEAF_ID),
                blr(9),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let err_bad_null = exec_aarch64_tree(&mut arena, &bad_ctx_null, &[], &[], &mut [], 1, false, Some(1000)).unwrap_err();
            assert!(err_bad_null.contains("SIGSEGV"), "got: {err_bad_null}");

            let bad_ctx_handle = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 56),
                movz_x(0, 1), // clobber ctx = LEAF_ID
                movz_x(1, LEAF_ID),
                movz_x(2, LEAF_ID),
                blr(9),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let err_bad_handle = exec_aarch64_tree(&mut arena, &bad_ctx_handle, &[], &[], &mut [], 1, false, Some(1000)).unwrap_err();
            assert!(err_bad_handle.contains("SIGSEGV"), "got: {err_bad_handle}");

            // 7. Process, signal mask, altstack, and Arena remain intact after all 7 faults!
            let mk_fork_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                ldr_x(9, 0, 56),
                ldr_x(2, 1, 8),
                ldr_x(1, 1, 0),
                blr(9),
                ldp_post(29, 30, 31, 16),
                RET,
            ]);
            let ok = exec_aarch64_tree(&mut arena, &mk_fork_code, &[], &[LEAF_ID as u64, s as u64], &mut [], 1, false, Some(1000)).unwrap();
            assert_eq!(ok.status, 0);
            assert!(matches!(arena.node(ok.value_handle), Node::Fork(l, r) if l == LEAF_ID && r == s));
        }

        #[test]
        fn bench_aarch64_tree_cycles_measures_cntvct_ticks() {
            // Short 2,000-iteration spin before `rt_mk_fork` guarantees strictly positive
            // `cntvct_el0` ticks even on 10-24 MHz ARM64 virtual timers.
            let looped_fork_code = words_to_bytes(&[
                stp_pre(29, 30, 31, -16),
                movz_x(10, 2000),
                subs_imm(10, 10, 1),
                b_ne(-1),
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
                &looped_fork_code,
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
