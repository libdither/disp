//! Minimal C-ABI bridge (`TreeCtx`, `X86TreeCtx`/`NativeTreeCtx`, `CallMemo`, `rt_*`) letting
//! native x86-64 (`lib/legacy_compiler/fo_x86.disp`) and AArch64 (`lib/legacy_compiler/fo_aarch64.disp`) code
//! read & allocate in the hash-consed `Arena`.

use crate::arena::{Arena, LEAF_ID};
use rustc_hash::FxHashMap;

/// Per-call memo table for pure recursive tree-walking native functions (`(func_idx, a0, a1, a2) -> res`).
pub(crate) type CallMemo = FxHashMap<(u32, u64, u64, u64), u64>;

/// Packed node word sentinel with tag 3: reduction got stuck / exceeded budget.
pub(crate) const STUCK: u64 = u64::MAX;

/// Context passed in `RDI` (x86-64) or `X0` (AArch64) to native tree functions
/// (`#[repr(C)]` layout pinned by `lib/legacy_compiler/fo_x86.disp` and `lib/legacy_compiler/fo_aarch64.disp`).
#[repr(C)]
pub struct TreeCtx {
    pub(crate) arena: *mut Arena,
    /// Frozen base tier: ids `0..base_len`.
    pub(crate) base_ptr: *const u64,
    /// `nodes` shifted down by `base_len`, so id `h >= base_len` is word `nodes_adj[h]`.
    pub(crate) nodes_adj: *const u64,
    pub(crate) base_len: u64,
    /// Optional per-call memo map for recursive x86 functions (null when disabled).
    pub(crate) call_memo: *mut CallMemo,
}

impl TreeCtx {
    pub(crate) unsafe fn new(arena: *mut Arena) -> Self {
        let mut c = TreeCtx {
            arena,
            base_ptr: std::ptr::null(),
            nodes_adj: std::ptr::null(),
            base_len: 0,
            call_memo: std::ptr::null_mut(),
        };
        c.refresh();
        c
    }

    pub(crate) unsafe fn new_with_memo(arena: *mut Arena, call_memo: *mut CallMemo) -> Self {
        let mut c = Self::new(arena);
        c.call_memo = call_memo;
        c
    }

    #[inline]
    pub(crate) unsafe fn refresh(&mut self) {
        let (bp, na, bl) = (*self.arena).raw_tiers();
        self.base_ptr = bp;
        self.nodes_adj = na;
        self.base_len = bl;
    }
}

/// Fixed `#[repr(C)]` context passed in `RDI` (x86-64) or `X0` (AArch64) to compiled tree functions.
///
/// Layout MUST match `lib/legacy_compiler/fo_x86.disp` and `lib/legacy_compiler/fo_aarch64.disp` byte offsets (`+0` through `+128`):
/// - `+0..+40`: embedded `TreeCtx` (`arena`, `base_ptr`, `nodes_adj`, `base_len`, `call_memo`)
/// - `+40..+96`: vtable pointers to `rt_*` helpers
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

/// Architecture-neutral alias for the locked `+0..+128` native tree-ABI context.
pub type NativeTreeCtx = X86TreeCtx;

impl X86TreeCtx {
    /// Validate that all incoming `args` and `tconsts` handles are live in `arena`.
    #[inline]
    pub(crate) fn validate_handles(
        arena: &Arena,
        tconsts: &[u64],
        args: &[u64],
        label: &str,
    ) -> Result<(), String> {
        let live_count = arena.node_count() as u64;
        for &h in args.iter().chain(tconsts.iter()) {
            if h == 0 || h >= live_count {
                return Err(format!(
                    "{label}: invalid arena handle {h} (node_count={live_count})"
                ));
            }
        }
        Ok(())
    }

    /// Populate a locked `X86TreeCtx` with live arena tiers and `rt_*` vtable entries.
    #[inline]
    pub(crate) unsafe fn new_for_call(
        arena: *mut Arena,
        call_memo: *mut CallMemo,
        tconsts_ptr: *const u64,
        mem_ptr: *mut u64,
        mem_len: u64,
        false_id: u64,
    ) -> Self {
        let tree = if call_memo.is_null() {
            TreeCtx::new(arena)
        } else {
            TreeCtx::new_with_memo(arena, call_memo)
        };
        X86TreeCtx {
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
        }
    }

    /// Build a locked `X86TreeCtx` directly from Rust slices plus `args_ptr` (using `dummy_arg` when empty).
    #[inline]
    pub(crate) unsafe fn from_slices(
        arena: *mut Arena,
        memo: Option<&mut CallMemo>,
        tconsts: &[u64],
        args: &[u64],
        mem: &mut [u64],
        false_id: u64,
        dummy_arg: &u64,
    ) -> (Self, *const u64) {
        let args_ptr = if args.is_empty() {
            dummy_arg as *const u64
        } else {
            args.as_ptr()
        };
        let tconsts_ptr = if tconsts.is_empty() {
            dummy_arg as *const u64
        } else {
            tconsts.as_ptr()
        };
        let (mem_ptr, mem_len) = if mem.is_empty() {
            (std::ptr::null_mut(), 0u64)
        } else {
            (mem.as_mut_ptr(), mem.len() as u64)
        };
        let memo_ptr = match memo {
            Some(m) => m as *mut CallMemo,
            None => std::ptr::null_mut(),
        };
        (
            Self::new_for_call(arena, memo_ptr, tconsts_ptr, mem_ptr, mem_len, false_id),
            args_ptr,
        )
    }

    /// Install a custom `rt_*` vtable (e.g. sandbox-disarming wrappers for guarded JIT calls).
    #[inline]
    pub(crate) fn set_vtable(
        &mut self,
        whnf_word: usize,
        mk_stem: usize,
        mk_fork: usize,
        equal: usize,
        tapply: usize,
        memo_get: usize,
        memo_put: usize,
    ) {
        self.fn_whnf_word = whnf_word;
        self.fn_mk_stem = mk_stem;
        self.fn_mk_fork = mk_fork;
        self.fn_equal = equal;
        self.fn_tapply = tapply;
        self.fn_memo_get = memo_get;
        self.fn_memo_put = memo_put;
    }

    /// Classify a native tree return `(status_out, ret_word)` into `(status, handle)`.
    /// Both non-zero `status_out` and `ret == STUCK` (`u64::MAX`) map to trap/fallback status `!= 0`.
    #[inline]
    pub(crate) fn check_return(
        arena: &Arena,
        status: u64,
        ret: u64,
        label: &str,
    ) -> Result<(u64, u32), String> {
        if status != 0 {
            return Ok((status, LEAF_ID));
        }
        if ret == STUCK {
            return Ok((1, LEAF_ID));
        }
        let after_count = arena.node_count() as u64;
        if ret == 0 || ret >= after_count {
            return Err(format!(
                "{label}: returned invalid arena handle {ret} (node_count={after_count})"
            ));
        }
        Ok((0, ret as u32))
    }
}

pub(crate) extern "C" fn rt_whnf_word(ctx: *mut TreeCtx, h: u64) -> u64 {
    unsafe {
        let a = &mut *(*ctx).arena;
        let mut budget = 1i64 << 32;
        let w = match a.whnf(h as u32, &mut budget) {
            Ok(w) => a.raw_word(w),
            Err(_) => STUCK,
        };
        (*ctx).refresh();
        w
    }
}

pub(crate) extern "C" fn rt_mk_stem(ctx: *mut TreeCtx, c: u64) -> u64 {
    unsafe {
        let h = (*(*ctx).arena).stem(c as u32);
        (*ctx).refresh();
        h as u64
    }
}

pub(crate) extern "C" fn rt_mk_fork(ctx: *mut TreeCtx, l: u64, r: u64) -> u64 {
    unsafe {
        let h = (*(*ctx).arena).fork(l as u32, r as u32);
        (*ctx).refresh();
        h as u64
    }
}

pub(crate) extern "C" fn rt_equal(ctx: *mut TreeCtx, a: u64, b: u64) -> u64 {
    unsafe {
        let mut budget = 1i64 << 32;
        let r = match (*(*ctx).arena).equal(a as u32, b as u32, &mut budget) {
            Ok(e) => e as u64,
            Err(_) => 2,
        };
        (*ctx).refresh();
        r
    }
}

pub(crate) extern "C" fn rt_tapply(ctx: *mut TreeCtx, f: u64, x: u64) -> u64 {
    unsafe {
        let mut budget = 1i64 << 32;
        let r = match (*(*ctx).arena).reduce(f as u32, x as u32, &mut budget) {
            Ok(h) => h as u64,
            Err(_) => STUCK,
        };
        (*ctx).refresh();
        r
    }
}

pub(crate) extern "C" fn rt_memo_get(ctx: *mut TreeCtx, func_idx: u64, a0: u64, a1: u64, a2: u64) -> u64 {
    unsafe {
        let m = (*ctx).call_memo;
        if m.is_null() {
            return STUCK;
        }
        (*m).get(&(func_idx as u32, a0, a1, a2)).copied().unwrap_or(STUCK)
    }
}

pub(crate) extern "C" fn rt_memo_put(
    ctx: *mut TreeCtx,
    func_idx: u64,
    a0: u64,
    a1: u64,
    a2: u64,
    val: u64,
) -> u64 {
    unsafe {
        let m = (*ctx).call_memo;
        if !m.is_null() && val != STUCK {
            (*m).insert((func_idx as u32, a0, a1, a2), val);
        }
        val
    }
}

/// Best-effort Linux CPU affinity guard shared by x86-64 and AArch64 benchmark runners.
#[cfg(any(
    all(target_arch = "x86_64", unix),
    all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos"))
))]
pub(crate) struct AffinityGuard {
    #[cfg(target_os = "linux")]
    prev: Option<[u8; 128]>,
}

#[cfg(any(
    all(target_arch = "x86_64", unix),
    all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos"))
))]
impl AffinityGuard {
    #[cfg(target_os = "linux")]
    pub(crate) fn pin(core_opt: Option<i32>) -> Self {
        extern "C" {
            fn sched_getaffinity(pid: i32, cpusetsize: usize, mask: *mut u8) -> i32;
            fn sched_setaffinity(pid: i32, cpusetsize: usize, mask: *const u8) -> i32;
            fn sched_getcpu() -> i32;
        }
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
    pub(crate) fn pin(_core_opt: Option<i32>) -> Self {
        AffinityGuard {}
    }
}

#[cfg(any(
    all(target_arch = "x86_64", unix),
    all(target_arch = "aarch64", any(target_os = "linux", target_os = "macos"))
))]
impl Drop for AffinityGuard {
    fn drop(&mut self) {
        #[cfg(target_os = "linux")]
        if let Some(prev) = &self.prev {
            extern "C" {
                fn sched_setaffinity(pid: i32, cpusetsize: usize, mask: *const u8) -> i32;
            }
            unsafe {
                let _ = sched_setaffinity(0, prev.len(), prev.as_ptr());
            }
        }
    }
}
