//! Minimal W^X `mmap` + `mprotect` x86-64 machine-code runner, tree-arena ABI bridge,
//! and cycle-accurate hardware microbenchmark harness for `lib/x86/*.disp`.
//!
//! Zero external crate dependencies: uses POSIX `mmap` / `mprotect` / `munmap` / `fork` /
//! `pipe` / `sched_setaffinity` and inline `RDPRU` / `RDTSCP` directly on `x86_64` Unix hosts.
//!
//! Two calling conventions (System V AMD64 ABI):
//! 1. Word/memory runner (`exec_x86_64`, `bench_x86_cycles`, matching `lib/x86/eval.disp`):
//!    `extern "C" fn(rdi: u64, rsi: u64, rdx: u64, rcx: u64, r8_mem_ptr: *mut u64, r9_mem_len: u64) -> u64`
//! 2. Tree-arena runner (`exec_x86_tree_fn`, matching `lib/x86/fo_x86.disp`):
//!    `extern "C" fn(rdi_ctx: *mut X86TreeCtx, rsi_args: *const u64) -> u64`

#[cfg(all(target_arch = "x86_64", unix))]
use std::time::Duration;
use std::time::Instant;

use crate::arena::{Arena, Node, LEAF_ID};
#[cfg(all(target_arch = "x86_64", unix))]
use crate::tree_ctx::{
    rt_equal, rt_memo_get, rt_memo_put, rt_mk_fork, rt_mk_stem, rt_tapply, rt_whnf_word,
    CallMemo,
};
use crate::tree_ctx::TreeCtx;

/// Outcome of executing emitted x86-64 bytes on hardware (word ABI).
#[derive(Debug, Clone, PartialEq)]
pub struct X86ExecResult {
    pub value: u64,
    pub mem_out: Vec<u64>,
    pub exec_ns: f64,
}

/// Outcome of executing emitted x86-64 bytes against a live Disp `Arena` (`X86TreeCtx` ABI).
#[derive(Debug, Clone, PartialEq)]
pub struct X86TreeExecResult {
    /// `0 = Done`, `1 = Trap/Stuck`.
    pub status: u64,
    pub value_handle: u32,
    pub exec_ns: f64,
}

/// Host x86-64 CPU microarchitecture identity & ISA features (from `CPUID`).
#[derive(Debug, Clone, PartialEq)]
pub struct X86CpuInfo {
    pub supported: bool,
    pub vendor: String,
    pub brand: String,
    pub family: u32,
    pub model: u32,
    pub stepping: u32,
    /// Stable key `<vendor>:f<family>:m<model>:s<stepping>` for keying per-CPU cost models.
    pub cpu_id: String,
    pub has_rdpru: bool,
    pub has_rdtscp: bool,
    pub has_avx2: bool,
    pub has_bmi1: bool,
    pub has_bmi2: bool,
    pub is_hypervisor: bool,
    /// Counter selected on this host (`"rdpru_aperf"`, `"rdtscp"`, `"rdtsc"`, or `"none"`).
    pub counter_kind: String,
}

/// Configuration for cycle-accurate hardware microbenchmarking (`bench_x86_cycles`).
#[derive(Debug, Clone)]
pub struct X86BenchOpts {
    pub warmup: u32,
    pub samples: u32,
    pub inner_reps: u32,
    /// Byte alignments (`0..=31`) to sweep by placing code at `page_base + pad`.
    pub align_offsets: Vec<u8>,
    /// Pin to a specific core on Linux (`None` pins to the current core; `Some(-1)` disables pinning).
    pub pin_core: Option<i32>,
    /// When `Some(ms)` with `ms > 0`, execute inside a forked child with a hard wall-clock timeout.
    pub sandbox_timeout_ms: Option<u32>,
}

impl Default for X86BenchOpts {
    fn default() -> Self {
        X86BenchOpts {
            warmup: 32,
            samples: 21,
            inner_reps: 1,
            align_offsets: vec![0, 8, 16, 24],
            pin_core: None,
            sandbox_timeout_ms: None,
        }
    }
}

/// Cycle-accurate microbenchmark report across alignment offsets.
#[derive(Debug, Clone, PartialEq)]
pub struct X86BenchResult {
    pub value: u64,
    pub mem_out: Vec<u64>,
    /// Raw median cycles per call (across all alignment offsets).
    pub median_cycles: f64,
    /// Median overhead of an empty `ret` call under the same `inner_reps`.
    pub overhead_cycles: f64,
    /// Net median cycles per call (`(median_cycles - overhead_cycles).max(0.0)`).
    pub net_cycles: f64,
    /// Interquartile range (`Q3 - Q1`) of cycles per call.
    pub iqr_cycles: f64,
    /// Minimum observed cycles per call.
    pub min_cycles: f64,
    /// Median cycles at each tested alignment offset.
    pub align_medians: Vec<f64>,
    /// `max(align_medians) - min(align_medians)`: alignment sensitivity.
    pub align_spread_cycles: f64,
    pub counter_kind: String,
    pub cpu_id: String,
    pub samples_collected: u32,
}

/// Fixed `#[repr(C)]` context passed in `RDI` to `lib/x86/fo_x86.disp` compiled tree functions.
///
/// Layout MUST match `lib/x86/fo_x86.disp` byte offsets (`+0` through `+128`):
/// - `+0..+40`: embedded `TreeCtx` (`arena`, `base_ptr`, `nodes_adj`, `base_len`, `call_memo`)
/// - `+40..+96`: vtable pointers to `jit.rs` `rt_*` helpers
/// - `+96`: `tconsts_ptr` (`*const u64` of arena handles)
/// - `+104`: `status_out` (`0 = Done`, `1 = Trap/Stuck`)
/// - `+112`: `mem_ptr`
/// - `+120`: `mem_len`
/// - `+128`: `false_id` (`arena.stem(LEAF_ID) as u64`)
#[repr(C)]
pub struct X86TreeCtx {
    pub tree: TreeCtx,
    pub fn_whnf_word: usize,
    pub fn_mk_stem: usize,
    pub fn_mk_fork: usize,
    pub fn_equal: usize,
    pub fn_tapply: usize,
    pub fn_memo_get: usize,
    pub fn_memo_put: usize,
    pub tconsts_ptr: *const u64,
    pub status_out: u64,
    pub mem_ptr: *mut u64,
    pub mem_len: u64,
    pub false_id: u64,
}

/// True when this host can execute emitted x86-64 machine code natively.
pub const fn x86_supported() -> bool {
    cfg!(all(target_arch = "x86_64", unix))
}

const MAX_CODE_BYTES: usize = 16 * 1024 * 1024;
const MAX_BENCH_SAMPLES: usize = 256;
const MAX_BENCH_ALIGNS: usize = 32;

/// Query host CPUID vendor/family/model/stepping and cycle-counter features.
#[allow(unused_unsafe)]
pub fn cpu_info() -> X86CpuInfo {
    #[cfg(target_arch = "x86_64")]
    {
        use std::arch::x86_64::{__cpuid, __cpuid_count};
        let leaf0 = unsafe { __cpuid(0) };
        let mut vendor_bytes = [0u8; 12];
        vendor_bytes[0..4].copy_from_slice(&leaf0.ebx.to_le_bytes());
        vendor_bytes[4..8].copy_from_slice(&leaf0.edx.to_le_bytes());
        vendor_bytes[8..12].copy_from_slice(&leaf0.ecx.to_le_bytes());
        let vendor = String::from_utf8_lossy(&vendor_bytes).trim().to_string();

        let leaf1 = unsafe { __cpuid(1) };
        let stepping = leaf1.eax & 0xf;
        let base_model = (leaf1.eax >> 4) & 0xf;
        let base_family = (leaf1.eax >> 8) & 0xf;
        let ext_model = (leaf1.eax >> 16) & 0xf;
        let ext_family = (leaf1.eax >> 20) & 0xff;
        let family = if base_family == 0xf {
            base_family + ext_family
        } else {
            base_family
        };
        let model = if base_family == 0x6 || base_family == 0xf {
            (ext_model << 4) + base_model
        } else {
            base_model
        };
        let is_hypervisor = ((leaf1.ecx >> 31) & 1) != 0;

        let (has_avx2, has_bmi1, has_bmi2) = if leaf0.eax >= 7 {
            let leaf7 = unsafe { __cpuid_count(7, 0) };
            (
                ((leaf7.ebx >> 5) & 1) != 0,
                ((leaf7.ebx >> 3) & 1) != 0,
                ((leaf7.ebx >> 8) & 1) != 0,
            )
        } else {
            (false, false, false)
        };

        let ext0 = unsafe { __cpuid(0x8000_0000) };
        let max_ext = ext0.eax;
        let has_rdtscp = if max_ext >= 0x8000_0001 {
            let ext1 = unsafe { __cpuid(0x8000_0001) };
            ((ext1.edx >> 27) & 1) != 0
        } else {
            false
        };

        let brand = if max_ext >= 0x8000_0004 {
            let mut b = [0u8; 48];
            for (i, leaf) in [0x8000_0002u32, 0x8000_0003, 0x8000_0004].iter().enumerate() {
                let r = unsafe { __cpuid(*leaf) };
                let o = i * 16;
                b[o..o + 4].copy_from_slice(&r.eax.to_le_bytes());
                b[o + 4..o + 8].copy_from_slice(&r.ebx.to_le_bytes());
                b[o + 8..o + 12].copy_from_slice(&r.ecx.to_le_bytes());
                b[o + 12..o + 16].copy_from_slice(&r.edx.to_le_bytes());
            }
            String::from_utf8_lossy(&b)
                .trim_end_matches('\0')
                .trim()
                .to_string()
        } else {
            String::new()
        };

        let has_rdpru = if max_ext >= 0x8000_0008 {
            let ext8 = unsafe { __cpuid(0x8000_0008) };
            ((ext8.ebx >> 4) & 1) != 0
        } else {
            false
        };

        let counter_kind = if has_rdpru && !is_hypervisor {
            "rdpru_aperf"
        } else if has_rdtscp {
            "rdtscp"
        } else {
            "rdtsc"
        }
        .to_string();

        let cpu_id = format!("{vendor}:f{family}:m{model}:s{stepping}");
        X86CpuInfo {
            supported: x86_supported(),
            vendor,
            brand,
            family,
            model,
            stepping,
            cpu_id,
            has_rdpru,
            has_rdtscp,
            has_avx2,
            has_bmi1,
            has_bmi2,
            is_hypervisor,
            counter_kind,
        }
    }

    #[cfg(not(target_arch = "x86_64"))]
    {
        X86CpuInfo {
            supported: false,
            vendor: "unknown".into(),
            brand: String::new(),
            family: 0,
            model: 0,
            stepping: 0,
            cpu_id: "unknown:f0:m0:s0".into(),
            has_rdpru: false,
            has_rdtscp: false,
            has_avx2: false,
            has_bmi1: false,
            has_bmi2: false,
            is_hypervisor: false,
            counter_kind: "none".into(),
        }
    }
}

#[cfg(all(target_arch = "x86_64", unix))]
mod posix {
    use super::X86TreeCtx;
    use std::ffi::c_void;

    const PROT_READ: i32 = 0x1;
    const PROT_WRITE: i32 = 0x2;
    const PROT_EXEC: i32 = 0x4;
    const MAP_PRIVATE: i32 = 0x02;
    #[cfg(target_os = "macos")]
    const MAP_ANON: i32 = 0x1000;
    #[cfg(not(target_os = "macos"))]
    const MAP_ANON: i32 = 0x20;
    const PAGE_SIZE: usize = 4096;

    pub const WNOHANG: i32 = 1;
    pub const SIGKILL: i32 = 9;
    pub const POLLIN: i16 = 0x0001;

    #[repr(C)]
    pub struct PollFd {
        pub fd: i32,
        pub events: i16,
        pub revents: i16,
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
        pub fn pipe(fds: *mut i32) -> i32;
        pub fn fork() -> i32;
        pub fn read(fd: i32, buf: *mut c_void, count: usize) -> isize;
        pub fn write(fd: i32, buf: *const c_void, count: usize) -> isize;
        pub fn poll(fds: *mut PollFd, nfds: usize, timeout: i32) -> i32;
        pub fn close(fd: i32) -> i32;
        pub fn _exit(status: i32) -> !;
        pub fn kill(pid: i32, sig: i32) -> i32;
        pub fn waitpid(pid: i32, status: *mut i32, options: i32) -> i32;
        pub fn alarm(seconds: u32) -> u32;
        #[cfg(target_os = "linux")]
        fn sched_getaffinity(pid: i32, cpusetsize: usize, mask: *mut u8) -> i32;
        #[cfg(target_os = "linux")]
        fn sched_setaffinity(pid: i32, cpusetsize: usize, mask: *const u8) -> i32;
        #[cfg(target_os = "linux")]
        fn sched_getcpu() -> i32;
    }

    pub struct MappedExec {
        ptr: *mut c_void,
        len: usize,
        entry_off: usize,
    }

    impl MappedExec {
        /// Map `code` RW at `entry_off` (page-aligned base + `entry_off`, NOP-filled prefix),
        /// copy bytes, then flip strictly to RX (W^X).
        pub fn new_aligned(code: &[u8], entry_off: usize) -> Result<Self, String> {
            let total = entry_off
                .checked_add(code.len())
                .ok_or_else(|| "x86_64 runner: size overflow".to_string())?;
            let map_len = (total + PAGE_SIZE - 1) & !(PAGE_SIZE - 1);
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
            // POSIX MAP_FAILED is `(void*)-1`.
            if ptr.is_null() || (ptr as isize) == -1 {
                return Err("x86_64 runner: mmap failed".into());
            }
            let guard = MappedExec {
                ptr,
                len: map_len,
                entry_off,
            };
            unsafe {
                if entry_off > 0 {
                    std::ptr::write_bytes(ptr as *mut u8, 0x90, entry_off);
                }
                std::ptr::copy_nonoverlapping(
                    code.as_ptr(),
                    (ptr as *mut u8).add(entry_off),
                    code.len(),
                );
                if mprotect(ptr, map_len, PROT_READ | PROT_EXEC) != 0 {
                    return Err("x86_64 runner: mprotect(PROT_READ|PROT_EXEC) failed".into());
                }
            }
            Ok(guard)
        }

        pub fn new(code: &[u8]) -> Result<Self, String> {
            Self::new_aligned(code, 0)
        }

        pub fn as_fn(&self) -> extern "C" fn(u64, u64, u64, u64, *mut u64, u64) -> u64 {
            unsafe { std::mem::transmute((self.ptr as *const u8).add(self.entry_off)) }
        }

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

    #[derive(Clone, Copy, PartialEq, Eq)]
    pub enum CounterKind {
        RdpruAperf,
        Rdtscp,
        Rdtsc,
    }

    impl CounterKind {
        pub fn from_name(name: &str) -> Self {
            match name {
                "rdpru_aperf" => Self::RdpruAperf,
                "rdtscp" => Self::Rdtscp,
                _ => Self::Rdtsc,
            }
        }

        #[inline(always)]
        pub unsafe fn read(self) -> u64 {
            let lo: u32;
            let hi: u32;
            match self {
                CounterKind::RdpruAperf => {
                    core::arch::asm!(
                        "lfence",
                        "rdpru",
                        "lfence",
                        in("ecx") 1u32,
                        out("eax") lo,
                        out("edx") hi,
                        options(nomem, nostack, preserves_flags),
                    );
                }
                CounterKind::Rdtscp => {
                    core::arch::asm!(
                        "lfence",
                        "rdtscp",
                        "lfence",
                        out("eax") lo,
                        out("edx") hi,
                        out("ecx") _,
                        options(nomem, nostack, preserves_flags),
                    );
                }
                CounterKind::Rdtsc => {
                    core::arch::asm!(
                        "lfence",
                        "rdtsc",
                        "lfence",
                        out("eax") lo,
                        out("edx") hi,
                        options(nomem, nostack, preserves_flags),
                    );
                }
            }
            ((hi as u64) << 32) | (lo as u64)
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

    pub fn write_all_fd(fd: i32, mut data: &[u8]) -> bool {
        while !data.is_empty() {
            let n = unsafe { write(fd, data.as_ptr() as *const c_void, data.len()) };
            if n <= 0 {
                return false;
            }
            data = &data[n as usize..];
        }
        true
    }

    pub fn read_exact_fd(fd: i32, mut buf: &mut [u8]) -> bool {
        while !buf.is_empty() {
            let n = unsafe { read(fd, buf.as_mut_ptr() as *mut c_void, buf.len()) };
            if n <= 0 {
                return false;
            }
            buf = &mut buf[n as usize..];
        }
        true
    }
}

/// Execute raw x86-64 machine code under the System V AMD64 ABI (`RDI..RCX`, `R8=mem`, `R9=len`).
/// `reps` controls how many times the mapped function is invoked for mean timing (`>= 1`).
pub fn exec_x86_64(
    code: &[u8],
    args: &[u64],
    mem: &[u64],
    reps: u32,
) -> Result<X86ExecResult, String> {
    if code.is_empty() {
        return Err("x86_64 runner: empty machine-code buffer".into());
    }
    if code.len() > MAX_CODE_BYTES {
        return Err(format!(
            "x86_64 runner: code size {} exceeds {} byte limit",
            code.len(),
            MAX_CODE_BYTES
        ));
    }

    #[cfg(all(target_arch = "x86_64", unix))]
    {
        let mapped = posix::MappedExec::new(code)?;
        let f = mapped.as_fn();
        let a0 = args.first().copied().unwrap_or(0);
        let a1 = args.get(1).copied().unwrap_or(0);
        let a2 = args.get(2).copied().unwrap_or(0);
        let a3 = args.get(3).copied().unwrap_or(0);
        let runs = reps.max(1);
        let mut last_val = 0u64;
        let mut last_mem = Vec::new();

        let t0 = Instant::now();
        for _ in 0..runs {
            let mut buf = mem.to_vec();
            let ptr = if buf.is_empty() {
                std::ptr::null_mut()
            } else {
                buf.as_mut_ptr()
            };
            last_val = f(a0, a1, a2, a3, ptr, buf.len() as u64);
            last_mem = buf;
        }
        let elapsed_ns = t0.elapsed().as_secs_f64() * 1e9 / (runs as f64);

        Ok(X86ExecResult {
            value: last_val,
            mem_out: last_mem,
            exec_ns: elapsed_ns,
        })
    }

    #[cfg(not(all(target_arch = "x86_64", unix)))]
    {
        let _ = (args, mem, reps);
        Err("x86_64 runner: native execution requires an x86_64 Unix host".into())
    }
}

/// Persistent W^X-mapped x86-64 machine-code handle reused across native morphism invocations
/// (zero `mmap`/`mprotect`/`munmap` overhead per call).
pub(crate) struct MappedX86 {
    #[cfg(all(target_arch = "x86_64", unix))]
    inner: posix::MappedExec,
}

impl MappedX86 {
    pub(crate) fn new(code: &[u8]) -> Result<Self, String> {
        if code.is_empty() {
            return Err("x86_64 runner: empty machine-code buffer".into());
        }
        if code.len() > MAX_CODE_BYTES {
            return Err(format!(
                "x86_64 runner: code size {} exceeds {} byte limit",
                code.len(),
                MAX_CODE_BYTES
            ));
        }
        #[cfg(all(target_arch = "x86_64", unix))]
        {
            Ok(MappedX86 {
                inner: posix::MappedExec::new(code)?,
            })
        }
        #[cfg(not(all(target_arch = "x86_64", unix)))]
        {
            Err("x86_64 runner: native execution requires an x86_64 Unix host".into())
        }
    }

    /// Invoke mapped word-ABI function (`RDI..RCX = args[0..4]`, `R8 = mem`, `R9 = len`) -> `RAX`.
    #[inline]
    pub(crate) fn call_word(&self, args: &[u64], mem: &mut [u64]) -> Result<u64, String> {
        #[cfg(all(target_arch = "x86_64", unix))]
        {
            let f = self.inner.as_fn();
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
        #[cfg(not(all(target_arch = "x86_64", unix)))]
        {
            let _ = (args, mem);
            Err("x86_64 runner: native execution requires an x86_64 Unix host".into())
        }
    }

    /// Invoke mapped tree-arena function (`RDI = *mut X86TreeCtx`, `RSI = *const u64 args`) -> `(status, handle)`.
    #[inline]
    pub(crate) fn call_tree(
        &self,
        arena: &mut Arena,
        tconsts: &[u64],
        args: &[u64],
        mem: &mut [u64],
        use_memo: bool,
    ) -> Result<(u64, u32), String> {
        let live_count = arena.node_count() as u64;
        for &h in args.iter().chain(tconsts.iter()) {
            if h == 0 || h >= live_count {
                return Err(format!(
                    "x86_64 tree runner: invalid arena handle {h} (node_count={live_count})"
                ));
            }
        }
        #[cfg(all(target_arch = "x86_64", unix))]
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
            let tree = unsafe {
                if use_memo {
                    TreeCtx::new_with_memo(arena as *mut Arena, &mut memo_map as *mut CallMemo)
                } else {
                    TreeCtx::new(arena as *mut Arena)
                }
            };
            let mut ctx = X86TreeCtx {
                tree,
                fn_whnf_word: rt_whnf_word as *const () as usize,
                fn_mk_stem: rt_mk_stem as *const () as usize,
                fn_mk_fork: rt_mk_fork as *const () as usize,
                fn_equal: rt_equal as *const () as usize,
                fn_tapply: rt_tapply as *const () as usize,
                fn_memo_get: rt_memo_get as *const () as usize,
                fn_memo_put: rt_memo_put as *const () as usize,
                tconsts_ptr,
                status_out: 0,
                mem_ptr,
                mem_len,
                false_id,
            };
            let ret = f(&mut ctx as *mut X86TreeCtx, args_ptr);
            let status = ctx.status_out;
            if status == 0 {
                let after_count = arena.node_count() as u64;
                if ret == 0 || ret >= after_count {
                    return Err(format!(
                        "x86_64 tree runner: returned invalid arena handle {ret} (node_count={after_count})"
                    ));
                }
                Ok((0, ret as u32))
            } else {
                Ok((status, LEAF_ID))
            }
        }
        #[cfg(not(all(target_arch = "x86_64", unix)))]
        {
            let _ = (mem, use_memo);
            Err("x86_64 tree runner: native execution requires an x86_64 Unix host".into())
        }
    }
}

/// Execute emitted x86-64 machine code against a live Disp `Arena` (`lib/x86/fo_x86.disp` ABI).
///
/// Entry convention: `extern "C" fn(ctx: *mut X86TreeCtx, args_ptr: *const u64) -> u64`.
/// Returns `(status, value_handle, exec_ns)` after verifying the returned handle is live in `arena`.
pub(crate) fn exec_x86_tree_fn(
    arena: &mut Arena,
    code: &[u8],
    tconsts: &[u64],
    args: &[u64],
    mem: &mut [u64],
    reps: u32,
    use_memo: bool,
) -> Result<X86TreeExecResult, String> {
    let mapped = MappedX86::new(code)?;
    let runs = reps.max(1);
    let mut last_status = 0u64;
    let mut last_handle = LEAF_ID;
    let t0 = Instant::now();
    for _ in 0..runs {
        let (st, h) = mapped.call_tree(arena, tconsts, args, mem, use_memo)?;
        last_status = st;
        last_handle = h;
    }
    let elapsed_ns = t0.elapsed().as_secs_f64() * 1e9 / (runs as f64);
    Ok(X86TreeExecResult {
        status: last_status,
        value_handle: last_handle,
        exec_ns: elapsed_ns,
    })
}

fn median_sorted(xs: &[f64]) -> f64 {
    if xs.is_empty() {
        return 0.0;
    }
    let n = xs.len();
    if n % 2 == 1 {
        xs[n / 2]
    } else {
        0.5 * (xs[n / 2 - 1] + xs[n / 2])
    }
}

fn summarize_samples(
    per_align_raw: &[Vec<u64>],
    overhead_raw: &[u64],
    inner_reps: u32,
    value: u64,
    mem_out: Vec<u64>,
    counter_kind: String,
    cpu_id: String,
) -> X86BenchResult {
    let inv = 1.0 / (inner_reps.max(1) as f64);
    let mut ov: Vec<f64> = overhead_raw.iter().map(|&c| (c as f64) * inv).collect();
    ov.sort_by(|a, b| a.total_cmp(b));
    let overhead_cycles = median_sorted(&ov);

    let mut all: Vec<f64> = Vec::new();
    let mut align_medians: Vec<f64> = Vec::with_capacity(per_align_raw.len());
    for group in per_align_raw {
        let mut g: Vec<f64> = group.iter().map(|&c| (c as f64) * inv).collect();
        g.sort_by(|a, b| a.total_cmp(b));
        align_medians.push(median_sorted(&g));
        all.extend(g);
    }
    all.sort_by(|a, b| a.total_cmp(b));
    let n = all.len();
    let median_cycles = median_sorted(&all);
    let q1 = if n >= 4 { all[n / 4] } else { all.first().copied().unwrap_or(0.0) };
    let q3 = if n >= 4 { all[(3 * n) / 4] } else { all.last().copied().unwrap_or(0.0) };
    let iqr_cycles = (q3 - q1).max(0.0);
    let min_cycles = all.first().copied().unwrap_or(0.0);
    let align_min = align_medians
        .iter()
        .copied()
        .fold(f64::INFINITY, f64::min);
    let align_max = align_medians
        .iter()
        .copied()
        .fold(f64::NEG_INFINITY, f64::max);
    let align_spread_cycles = if align_medians.is_empty() {
        0.0
    } else {
        (align_max - align_min).max(0.0)
    };
    let net_cycles = (median_cycles - overhead_cycles).max(0.0);

    X86BenchResult {
        value,
        mem_out,
        median_cycles,
        overhead_cycles,
        net_cycles,
        iqr_cycles,
        min_cycles,
        align_medians,
        align_spread_cycles,
        counter_kind,
        cpu_id,
        samples_collected: n as u32,
    }
}

/// Measure x86-64 machine code using hardware core cycles (`RDPRU` APERF / `RDTSCP`),
/// core pinning, 0..31B alignment sweep, and optional forked-child timeout sandboxing.
pub fn bench_x86_cycles(
    code: &[u8],
    args: &[u64],
    mem: &[u64],
    opts: &X86BenchOpts,
) -> Result<X86BenchResult, String> {
    if code.is_empty() {
        return Err("x86_64 bench: empty machine-code buffer".into());
    }
    if code.len() > MAX_CODE_BYTES {
        return Err(format!(
            "x86_64 bench: code size {} exceeds {} byte limit",
            code.len(),
            MAX_CODE_BYTES
        ));
    }

    #[cfg(all(target_arch = "x86_64", unix))]
    {
        let info = cpu_info();
        let counter = posix::CounterKind::from_name(&info.counter_kind);
        let warmup = opts.warmup;
        let samples = (opts.samples.max(1) as usize).min(MAX_BENCH_SAMPLES);
        let inner_reps = opts.inner_reps.max(1);
        let aligns: Vec<usize> = if opts.align_offsets.is_empty() {
            vec![0]
        } else {
            opts.align_offsets
                .iter()
                .take(MAX_BENCH_ALIGNS)
                .map(|&p| (p & 31) as usize)
                .collect()
        };

        let a0 = args.first().copied().unwrap_or(0);
        let a1 = args.get(1).copied().unwrap_or(0);
        let a2 = args.get(2).copied().unwrap_or(0);
        let a3 = args.get(3).copied().unwrap_or(0);

        let ret_exec = posix::MappedExec::new(&[0xC3])?;
        let mut align_execs = Vec::with_capacity(aligns.len());
        for &pad in &aligns {
            align_execs.push(posix::MappedExec::new_aligned(code, pad)?);
        }

        // Pre-allocate buffers before optional fork() so the child performs ZERO heap allocations.
        let mut work_mem = mem.to_vec();
        let mut out_mem = mem.to_vec();

        if let Some(timeout_ms) = opts.sandbox_timeout_ms.filter(|&ms| ms > 0) {
            let mut fds = [-1i32; 2];
            if unsafe { posix::pipe(fds.as_mut_ptr()) } != 0 {
                return Err("x86_64 sandbox: pipe failed".into());
            }
            let (rfd, wfd) = (fds[0], fds[1]);
            let pid = unsafe { posix::fork() };
            if pid < 0 {
                unsafe {
                    posix::close(rfd);
                    posix::close(wfd);
                }
                return Err("x86_64 sandbox: fork failed".into());
            }
            if pid == 0 {
                // Child process: strictly async-signal-safe (zero heap allocations!).
                unsafe {
                    posix::close(rfd);
                    posix::alarm(((timeout_ms as u64 + 999) / 1000).max(1) as u32);
                }
                let _pin = posix::AffinityGuard::pin(opts.pin_core);
                let ret_fn = ret_exec.as_fn();

                let mut ov_buf = [0u64; MAX_BENCH_SAMPLES];
                for _ in 0..warmup {
                    std::hint::black_box(ret_fn(0, 0, 0, 0, std::ptr::null_mut(), 0));
                }
                for slot in ov_buf.iter_mut().take(samples) {
                    let t0 = unsafe { counter.read() };
                    for _ in 0..inner_reps {
                        std::hint::black_box(ret_fn(0, 0, 0, 0, std::ptr::null_mut(), 0));
                    }
                    let t1 = unsafe { counter.read() };
                    *slot = t1.wrapping_sub(t0);
                }

                let mut raw_buf = [0u64; MAX_BENCH_ALIGNS * MAX_BENCH_SAMPLES];
                let mut idx = 0usize;
                let mem_len = work_mem.len() as u64;
                for m in &align_execs {
                    let f = m.as_fn();
                    for _ in 0..warmup {
                        if !mem.is_empty() {
                            work_mem.copy_from_slice(mem);
                        }
                        let ptr = if work_mem.is_empty() {
                            std::ptr::null_mut()
                        } else {
                            work_mem.as_mut_ptr()
                        };
                        std::hint::black_box(f(a0, a1, a2, a3, ptr, mem_len));
                    }
                    for _ in 0..samples {
                        if !mem.is_empty() {
                            work_mem.copy_from_slice(mem);
                        }
                        let ptr = if work_mem.is_empty() {
                            std::ptr::null_mut()
                        } else {
                            work_mem.as_mut_ptr()
                        };
                        let t0 = unsafe { counter.read() };
                        for _ in 0..inner_reps {
                            std::hint::black_box(f(a0, a1, a2, a3, ptr, mem_len));
                        }
                        let t1 = unsafe { counter.read() };
                        raw_buf[idx] = t1.wrapping_sub(t0);
                        idx += 1;
                    }
                }

                // One clean single execution for exact `(value, out_mem)`.
                if !mem.is_empty() {
                    out_mem.copy_from_slice(mem);
                }
                let out_ptr = if out_mem.is_empty() {
                    std::ptr::null_mut()
                } else {
                    out_mem.as_mut_ptr()
                };
                let value = align_execs[0].as_fn()(a0, a1, a2, a3, out_ptr, out_mem.len() as u64);

                let ok = posix::write_all_fd(wfd, &value.to_le_bytes())
                    && posix::write_all_fd(wfd, unsafe {
                        std::slice::from_raw_parts(
                            ov_buf.as_ptr() as *const u8,
                            samples * std::mem::size_of::<u64>(),
                        )
                    })
                    && posix::write_all_fd(wfd, unsafe {
                        std::slice::from_raw_parts(
                            raw_buf.as_ptr() as *const u8,
                            idx * std::mem::size_of::<u64>(),
                        )
                    })
                    && (out_mem.is_empty()
                        || posix::write_all_fd(wfd, unsafe {
                            std::slice::from_raw_parts(
                                out_mem.as_ptr() as *const u8,
                                out_mem.len() * std::mem::size_of::<u64>(),
                            )
                        }));
                unsafe {
                    posix::close(wfd);
                    posix::_exit(if ok { 0 } else { 2 });
                }
            }

            // Parent process: drain pipe incrementally under millisecond deadline to avoid pipe-full deadlock.
            unsafe {
                posix::close(wfd);
            }
            let expected_bytes = 8
                + samples * 8
                + aligns.len() * samples * 8
                + mem.len() * 8;
            let mut payload = Vec::with_capacity(expected_bytes);
            let mut tmp = [0u8; 4096];
            let deadline = Instant::now() + Duration::from_millis(timeout_ms as u64);
            let mut timed_out = false;
            loop {
                let now = Instant::now();
                if now >= deadline {
                    timed_out = true;
                    break;
                }
                let rem_ms = deadline.duration_since(now).as_millis().min(20) as i32;
                let mut pfd = posix::PollFd {
                    fd: rfd,
                    events: posix::POLLIN,
                    revents: 0,
                };
                let pr = unsafe { posix::poll(&mut pfd as *mut posix::PollFd, 1, rem_ms.max(1)) };
                if pr > 0 {
                    let n = unsafe {
                        posix::read(rfd, tmp.as_mut_ptr() as *mut std::ffi::c_void, tmp.len())
                    };
                    if n > 0 {
                        payload.extend_from_slice(&tmp[..n as usize]);
                    } else {
                        break; // EOF or read error
                    }
                }
            }
            unsafe {
                posix::close(rfd);
            }
            let mut status = 0i32;
            if timed_out {
                unsafe {
                    posix::kill(pid, posix::SIGKILL);
                    posix::waitpid(pid, &mut status, 0);
                }
                return Err(format!("x86_64 sandbox: timeout after {timeout_ms}ms"));
            }
            let exited = loop {
                let r = unsafe { posix::waitpid(pid, &mut status, posix::WNOHANG) };
                if r == pid {
                    break true;
                }
                if r < 0 {
                    break false;
                }
                if Instant::now() >= deadline {
                    unsafe {
                        posix::kill(pid, posix::SIGKILL);
                        posix::waitpid(pid, &mut status, 0);
                    }
                    return Err(format!("x86_64 sandbox: timeout after {timeout_ms}ms"));
                }
                std::thread::sleep(Duration::from_millis(1));
            };
            if !exited {
                return Err("x86_64 sandbox: waitpid failed".into());
            }
            let sig = status & 0x7f;
            if sig != 0 {
                return Err(format!("x86_64 sandbox: child killed by signal {sig}"));
            }
            let code_exit = (status >> 8) & 0xff;
            if code_exit != 0 {
                return Err(format!("x86_64 sandbox: child exited with status {code_exit}"));
            }
            if payload.len() != expected_bytes {
                return Err(format!(
                    "x86_64 sandbox: truncated pipe output ({} vs expected {} bytes)",
                    payload.len(),
                    expected_bytes
                ));
            }
            let read_u64 = |off: usize| -> u64 {
                u64::from_le_bytes(payload[off..off + 8].try_into().unwrap())
            };
            let mut pos = 0usize;
            let value = read_u64(pos);
            pos += 8;
            let mut ov_raw = Vec::with_capacity(samples);
            for _ in 0..samples {
                ov_raw.push(read_u64(pos));
                pos += 8;
            }
            let mut per_align = Vec::with_capacity(aligns.len());
            for _ in 0..aligns.len() {
                let mut g = Vec::with_capacity(samples);
                for _ in 0..samples {
                    g.push(read_u64(pos));
                    pos += 8;
                }
                per_align.push(g);
            }
            let mut mem_out = Vec::with_capacity(mem.len());
            for _ in 0..mem.len() {
                mem_out.push(read_u64(pos));
                pos += 8;
            }
            return Ok(summarize_samples(
                &per_align,
                &ov_raw,
                inner_reps,
                value,
                mem_out,
                info.counter_kind,
                info.cpu_id,
            ));
        }

        // In-process measurement path (no fork overhead).
        let _pin = posix::AffinityGuard::pin(opts.pin_core);
        let ret_fn = ret_exec.as_fn();
        for _ in 0..warmup {
            std::hint::black_box(ret_fn(0, 0, 0, 0, std::ptr::null_mut(), 0));
        }
        let mut ov_raw = Vec::with_capacity(samples);
        for _ in 0..samples {
            let t0 = unsafe { counter.read() };
            for _ in 0..inner_reps {
                std::hint::black_box(ret_fn(0, 0, 0, 0, std::ptr::null_mut(), 0));
            }
            let t1 = unsafe { counter.read() };
            ov_raw.push(t1.wrapping_sub(t0));
        }

        let mut per_align = Vec::with_capacity(align_execs.len());
        let mem_len = work_mem.len() as u64;
        for m in &align_execs {
            let f = m.as_fn();
            for _ in 0..warmup {
                if !mem.is_empty() {
                    work_mem.copy_from_slice(mem);
                }
                let ptr = if work_mem.is_empty() {
                    std::ptr::null_mut()
                } else {
                    work_mem.as_mut_ptr()
                };
                std::hint::black_box(f(a0, a1, a2, a3, ptr, mem_len));
            }
            let mut group = Vec::with_capacity(samples);
            for _ in 0..samples {
                if !mem.is_empty() {
                    work_mem.copy_from_slice(mem);
                }
                let ptr = if work_mem.is_empty() {
                    std::ptr::null_mut()
                } else {
                    work_mem.as_mut_ptr()
                };
                let t0 = unsafe { counter.read() };
                for _ in 0..inner_reps {
                    std::hint::black_box(f(a0, a1, a2, a3, ptr, mem_len));
                }
                let t1 = unsafe { counter.read() };
                group.push(t1.wrapping_sub(t0));
            }
            per_align.push(group);
        }

        if !mem.is_empty() {
            out_mem.copy_from_slice(mem);
        }
        let out_ptr = if out_mem.is_empty() {
            std::ptr::null_mut()
        } else {
            out_mem.as_mut_ptr()
        };
        let value = align_execs[0].as_fn()(a0, a1, a2, a3, out_ptr, out_mem.len() as u64);

        Ok(summarize_samples(
            &per_align,
            &ov_raw,
            inner_reps,
            value,
            out_mem,
            info.counter_kind,
            info.cpu_id,
        ))
    }

    #[cfg(not(all(target_arch = "x86_64", unix)))]
    {
        let _ = (args, mem, opts);
        Err("x86_64 bench: native execution requires an x86_64 Unix host".into())
    }
}

/// Hardware cycle-accurate benchmark result for tree-domain x86-64 machine code (`X86TreeCtx` ABI).
#[derive(Debug, Clone)]
pub struct X86TreeBenchResult {
    pub status: u64,
    pub value_handle: u32,
    pub median_cycles: f64,
    pub min_cycles: f64,
    pub iqr_cycles: f64,
    pub median_ns: f64,
    pub counter_kind: String,
    pub cpu_id: String,
    pub samples_collected: u32,
}

/// Measure tree-domain x86-64 machine code (`X86TreeCtx` ABI) on a live `Arena` using hardware
/// cycle counters (`RDPRU` APERF / `RDTSCP`), core pinning, and a single persistent `MappedX86`.
pub(crate) fn bench_x86_tree_cycles(
    arena: &mut Arena,
    code: &[u8],
    tconsts: &[u64],
    args: &[u64],
    mem_words: u32,
    use_memo: bool,
    warmup: u32,
    samples: u32,
) -> Result<X86TreeBenchResult, String> {
    let mapped = MappedX86::new(code)?;
    let n_samples = (samples.max(1) as usize).min(MAX_BENCH_SAMPLES);

    #[cfg(all(target_arch = "x86_64", unix))]
    {
        let mut mem = vec![0u64; mem_words as usize];
        let info = cpu_info();
        let counter = posix::CounterKind::from_name(&info.counter_kind);
        let _pin = posix::AffinityGuard::pin(None);

        let mut last_status = 0u64;
        let mut last_handle = LEAF_ID;
        for _ in 0..warmup {
            mem.fill(0);
            let (st, h) = mapped.call_tree(arena, tconsts, args, &mut mem, use_memo)?;
            last_status = st;
            last_handle = h;
            if st != 0 {
                return Ok(X86TreeBenchResult {
                    status: st,
                    value_handle: h,
                    median_cycles: 0.0,
                    min_cycles: 0.0,
                    iqr_cycles: 0.0,
                    median_ns: 0.0,
                    counter_kind: info.counter_kind,
                    cpu_id: info.cpu_id,
                    samples_collected: 0,
                });
            }
        }

        let mut cyc_samples = Vec::with_capacity(n_samples);
        let mut ns_samples = Vec::with_capacity(n_samples);
        for _ in 0..n_samples {
            mem.fill(0);
            let wall0 = Instant::now();
            let c0 = unsafe { counter.read() };
            let (st, h) = mapped.call_tree(arena, tconsts, args, &mut mem, use_memo)?;
            let c1 = unsafe { counter.read() };
            let ns = wall0.elapsed().as_secs_f64() * 1e9;
            last_status = st;
            last_handle = h;
            if st != 0 {
                return Ok(X86TreeBenchResult {
                    status: st,
                    value_handle: h,
                    median_cycles: 0.0,
                    min_cycles: 0.0,
                    iqr_cycles: 0.0,
                    median_ns: 0.0,
                    counter_kind: info.counter_kind,
                    cpu_id: info.cpu_id,
                    samples_collected: cyc_samples.len() as u32,
                });
            }
            cyc_samples.push(c1.wrapping_sub(c0) as f64);
            ns_samples.push(ns);
        }

        cyc_samples.sort_by(|a, b| a.total_cmp(b));
        ns_samples.sort_by(|a, b| a.total_cmp(b));
        let n = cyc_samples.len();
        let median_cycles = cyc_samples[n / 2];
        let min_cycles = cyc_samples[0];
        let q1 = cyc_samples[n / 4];
        let q3 = cyc_samples[(3 * n) / 4];
        let iqr_cycles = (q3 - q1).max(0.0);
        let median_ns = ns_samples[n / 2];

        Ok(X86TreeBenchResult {
            status: last_status,
            value_handle: last_handle,
            median_cycles,
            min_cycles,
            iqr_cycles,
            median_ns,
            counter_kind: info.counter_kind,
            cpu_id: info.cpu_id,
            samples_collected: n as u32,
        })
    }

    #[cfg(not(all(target_arch = "x86_64", unix)))]
    {
        let _ = (arena, tconsts, args, mem_words, use_memo, warmup, n_samples, mapped);
        Err("x86_64 tree bench: native execution requires an x86_64 Unix host".into())
    }
}

impl Arena {
    /// Decode a Disp `List(Nat)` (with each `Nat` in `0..=255`) emitted by `lib/x86/emit.disp`.
    pub(crate) fn decode_x86_byte_list(&mut self, mut h: u32) -> Option<Vec<u8>> {
        let mut out = Vec::new();
        let mut budget = i64::MAX;
        loop {
            let w = self.whnf(h, &mut budget).ok()?;
            match self.node(w) {
                Node::Leaf => return Some(out),
                Node::Fork(head, tail) => {
                    let b = self.decode_nat_byte(head, &mut budget)?;
                    out.push(b);
                    if out.len() > MAX_CODE_BYTES {
                        return None;
                    }
                    h = tail;
                }
                _ => return None,
            }
        }
    }

    /// Decode a Disp `List(Tree)` (`Leaf` = nil, `Fork(head, tail)` = cons) into arena handles.
    pub(crate) fn decode_x86_handle_list(&mut self, mut h: u32) -> Option<Vec<u64>> {
        let mut out = Vec::new();
        let mut budget = i64::MAX;
        loop {
            let w = self.whnf(h, &mut budget).ok()?;
            match self.node(w) {
                Node::Leaf => return Some(out),
                Node::Fork(head, tail) => {
                    out.push(head as u64);
                    if out.len() > MAX_CODE_BYTES {
                        return None;
                    }
                    h = tail;
                }
                _ => return None,
            }
        }
    }

    fn decode_nat_byte(&mut self, mut h: u32, budget: &mut i64) -> Option<u8> {
        let mut n: u16 = 0;
        loop {
            let w = self.whnf(h, budget).ok()?;
            match self.node(w) {
                Node::Leaf => return Some(n as u8),
                Node::Fork(l, inner) if l == LEAF_ID => {
                    n += 1;
                    if n > 255 {
                        return None;
                    }
                    h = inner;
                }
                _ => return None,
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rejects_empty_code() {
        assert!(exec_x86_64(&[], &[], &[], 1).is_err());
    }

    #[test]
    fn x86_tree_ctx_offsets_match_abi() {
        assert_eq!(std::mem::offset_of!(X86TreeCtx, tree), 0);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, fn_whnf_word), 40);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, fn_mk_stem), 48);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, fn_mk_fork), 56);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, fn_equal), 64);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, fn_tapply), 72);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, fn_memo_get), 80);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, fn_memo_put), 88);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, tconsts_ptr), 96);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, status_out), 104);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, mem_ptr), 112);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, mem_len), 120);
        assert_eq!(std::mem::offset_of!(X86TreeCtx, false_id), 128);
    }

    #[test]
    #[cfg(all(target_arch = "x86_64", unix))]
    fn runs_add_bytes_from_emit() {
        // `mov rax, rdi; add rax, rsi; ret` (exact bytes emitted by lib/x86/emit.disp)
        let code = [72u8, 137, 248, 72, 1, 240, 195];
        let res = exec_x86_64(&code, &[19, 23], &[], 1).unwrap();
        assert_eq!(res.value, 42);
        assert!(res.mem_out.is_empty());
    }

    #[test]
    #[cfg(all(target_arch = "x86_64", unix))]
    fn runs_subroutine_call_and_ret() {
        let code = [
            0x48, 0x89, 0xf8,
            0xe8, 0x01, 0x00, 0x00, 0x00,
            0xc3,
            0x48, 0x01, 0xc0,
            0xc3,
        ];
        let res = exec_x86_64(&code, &[21], &[], 1).unwrap();
        assert_eq!(res.value, 42);
    }

    #[test]
    #[cfg(all(target_arch = "x86_64", unix))]
    fn runs_memory_load_and_store_via_r8() {
        let code = [
            73u8, 139, 128, 8, 0, 0, 0, // mov rax, [r8 + 8]
            72, 1, 248,                  // add rax, rdi
            73, 137, 128, 0, 0, 0, 0,   // mov [r8 + 0], rax
            195,                         // ret
        ];
        let res = exec_x86_64(&code, &[5], &[100, 37], 1).unwrap();
        assert_eq!(res.value, 42);
        assert_eq!(res.mem_out, vec![42, 37]);
    }

    #[test]
    #[cfg(all(target_arch = "x86_64", unix))]
    fn runs_tree_fn_mk_fork_via_vtable() {
        // Entry: rdi = ctx, rsi = args_ptr (`[a0, a1]`)
        // Calls `ctx.fn_mk_fork(ctx, a0, a1)` via `call [rdi + 56]`, returns new Fork handle!
        //   sub rsp, 8              (48 83 ec 08)       -- align stack to 16B for SysV call
        //   mov rdx, [rsi + 8]      (48 8b 56 08)       -- a1 -> rdx
        //   mov rsi, [rsi + 0]      (48 8b 36)          -- a0 -> rsi
        //   call [rdi + 56]         (ff 97 38 00 00 00) -- rt_mk_fork(ctx, a0, a1)
        //   add rsp, 8              (48 83 c4 08)
        //   ret                     (c3)
        let code = [
            0x48, 0x83, 0xec, 0x08,
            0x48, 0x8b, 0x56, 0x08,
            0x48, 0x8b, 0x36,
            0xff, 0x97, 0x38, 0x00, 0x00, 0x00,
            0x48, 0x83, 0xc4, 0x08,
            0xc3,
        ];
        let mut arena = Arena::new();
        let s = arena.stem(LEAF_ID);
        let res = exec_x86_tree_fn(
            &mut arena,
            &code,
            &[],
            &[LEAF_ID as u64, s as u64],
            &mut [],
            1,
            false,
        )
        .unwrap();
        assert_eq!(res.status, 0);
        assert!(matches!(arena.node(res.value_handle), Node::Fork(l, r) if l == LEAF_ID && r == s));
    }

    #[test]
    #[cfg(all(target_arch = "x86_64", unix))]
    fn cpu_info_and_cycle_bench_work() {
        let info = cpu_info();
        assert!(info.supported);
        assert!(!info.vendor.is_empty());
        assert!(info.cpu_id.contains(':'));

        // Tight 200-iter add chain loop vs 400-iter add chain loop:
        //   xor eax, eax; mov rcx, rdi; loop: add rax, 1; sub rcx, 1; jnz loop; ret
        let code = [
            0x48, 0x31, 0xc0,                   // xor rax, rax
            0x48, 0x89, 0xf9,                   // mov rcx, rdi
            0x48, 0x83, 0xc0, 0x01,             // add rax, 1
            0x48, 0x83, 0xe9, 0x01,             // sub rcx, 1
            0x75, 0xf6,                         // jnz -10
            0xc3,                               // ret
        ];
        let opts = X86BenchOpts {
            warmup: 16,
            samples: 15,
            inner_reps: 4,
            align_offsets: vec![0, 16],
            pin_core: None,
            sandbox_timeout_ms: None,
        };
        // Pre-warm the core out of idle P-state before timing under constant-rate RDTSCP,
        // and use a 10x iteration ratio (400 vs 4000) so DVFS transitions cannot invert scaling.
        let _ = bench_x86_cycles(&code, &[4000], &[], &X86BenchOpts {
            warmup: 32,
            samples: 4,
            inner_reps: 4,
            align_offsets: vec![0],
            pin_core: None,
            sandbox_timeout_ms: None,
        });
        let r400 = bench_x86_cycles(&code, &[400], &[], &opts).unwrap();
        let r4000 = bench_x86_cycles(&code, &[4000], &[], &opts).unwrap();
        assert_eq!(r400.value, 400);
        assert_eq!(r4000.value, 4000);
        assert!(r400.median_cycles > 50.0);
        assert!(r4000.net_cycles > r400.net_cycles * 3.0);
    }

    #[test]
    #[cfg(all(target_arch = "x86_64", unix))]
    fn sandbox_kills_infinite_loop_on_timeout() {
        // `jmp $` (0xeb 0xfe)
        let loop_code = [0xeb, 0xfe];
        let opts = X86BenchOpts {
            warmup: 1,
            samples: 1,
            inner_reps: 1,
            align_offsets: vec![0],
            pin_core: Some(-1),
            sandbox_timeout_ms: Some(80),
        };
        let err = bench_x86_cycles(&loop_code, &[], &[], &opts).unwrap_err();
        assert!(err.contains("timeout"), "expected timeout error, got: {err}");
    }

    #[test]
    #[cfg(all(target_arch = "x86_64", unix))]
    fn x86_morphism_dispatches_natively_and_falls_back_on_trap() {
        // 2-arg tree morphism: calls `ctx.fn_mk_fork(ctx, a0, a1)` (reversing args vs K)
        let mk_fork_code = [
            0x48, 0x83, 0xec, 0x08,             // sub rsp, 8
            0x48, 0x8b, 0x56, 0x08,             // mov rdx, [rsi + 8]
            0x48, 0x8b, 0x36,                   // mov rsi, [rsi + 0]
            0xff, 0x97, 0x38, 0x00, 0x00, 0x00, // call [rdi + 56] (rt_mk_fork)
            0x48, 0x83, 0xc4, 0x08,             // add rsp, 8
            0xc3,                               // ret
        ];
        // Trapping 1-arg morphism: sets `ctx.status_out = 1` at `[rdi + 104]` and returns 1
        let trap_code = [
            0x48, 0xc7, 0x47, 0x68, 0x01, 0x00, 0x00, 0x00, // mov qword ptr [rdi + 104], 1
            0x48, 0xc7, 0xc0, 0x01, 0x00, 0x00, 0x00,       // mov rax, 1
            0xc3,                                           // ret
        ];

        let mut arena = Arena::new();
        let s = arena.stem(LEAF_ID);
        let spec = arena.fork(LEAF_ID, s); // K s (normally ignores 2nd arg, returns s)
        let orig_node_is_fork = matches!(arena.node(spec), Node::Fork(l, r) if l == LEAF_ID && r == s);
        assert!(orig_node_is_fork);

        assert!(arena.register_x86_morphism_bytes(spec, &mk_fork_code, &[], 2, true, 0, false));
        // Reflection untouched!
        assert!(matches!(arena.node(spec), Node::Fork(l, r) if l == LEAF_ID && r == s));

        let mut budget = 1000i64;
        let partial = arena.reduce(spec, LEAF_ID, &mut budget).ok().unwrap();
        assert!(matches!(arena.node(partial), Node::Susp(_, _)));
        let hits0 = arena.morphisms.hits;
        let res = arena.reduce(partial, s, &mut budget).ok().unwrap();
        assert!(matches!(arena.node(res), Node::Fork(l, r) if l == LEAF_ID && r == s));
        assert_eq!(arena.morphisms.hits, hits0 + 1);

        // Trap fallback: `spec2 = Fork(Leaf, s2)` (K s2) — x86 morphism traps, reducer falls back to `K s2 arg = s2`
        let s2 = arena.stem(s);
        let spec2 = arena.fork(LEAF_ID, s2);
        assert!(arena.register_x86_morphism_bytes(spec2, &trap_code, &[], 1, true, 0, false));
        let fb0 = arena.morphisms.fallbacks;
        let fb_res = arena.reduce(spec2, LEAF_ID, &mut budget).ok().unwrap();
        assert_eq!(fb_res, s2);
        assert_eq!(arena.morphisms.fallbacks, fb0 + 1);
    }

    #[test]
    #[cfg(all(target_arch = "x86_64", unix))]
    fn bench_x86_tree_cycles_measures_cycles() {
        let mk_fork_code = [
            0x48, 0x83, 0xec, 0x08,             // sub rsp, 8
            0x48, 0x8b, 0x56, 0x08,             // mov rdx, [rsi + 8]
            0x48, 0x8b, 0x36,                   // mov rsi, [rsi + 0]
            0xff, 0x97, 0x38, 0x00, 0x00, 0x00, // call [rdi + 56] (rt_mk_fork)
            0x48, 0x83, 0xc4, 0x08,             // add rsp, 8
            0xc3,                               // ret
        ];
        let mut arena = Arena::new();
        let s = arena.stem(LEAF_ID);
        let res = bench_x86_tree_cycles(
            &mut arena,
            &mk_fork_code,
            &[],
            &[LEAF_ID as u64, s as u64],
            0,
            false,
            3,
            9,
        )
        .expect("bench_x86_tree_cycles should succeed");
        assert_eq!(res.status, 0);
        assert_eq!(res.samples_collected, 9);
        assert!(res.median_cycles > 0.0);
        assert!(res.median_ns > 0.0);
        assert!(matches!(arena.node(res.value_handle), Node::Fork(l, r) if l == LEAF_ID && r == s));
    }
}
