//! Minimal C-ABI bridge (`TreeCtx`, `CallMemo`, `rt_*`) letting native x86-64 code
//! emitted by `lib/x86/fo_x86.disp` read & allocate in the hash-consed `Arena`.

use crate::arena::Arena;
use rustc_hash::FxHashMap;

/// Per-call memo table for pure recursive tree-walking x86 functions (`(func_idx, a0, a1, a2) -> res`).
pub(crate) type CallMemo = FxHashMap<(u32, u64, u64, u64), u64>;

/// Packed node word sentinel with tag 3: reduction got stuck / exceeded budget.
const STUCK: u64 = u64::MAX;

/// Context passed in `RDI` to native x86-64 tree functions (`#[repr(C)]` layout pinned by `lib/x86/fo_x86.disp`).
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
    unsafe fn refresh(&mut self) {
        let (bp, na, bl) = (*self.arena).raw_tiers();
        self.base_ptr = bp;
        self.nodes_adj = na;
        self.base_len = bl;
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
