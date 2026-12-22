//! Browser WebAssembly Session C-ABI (`tc_*` exports).
//!
//! Handles are `u32` arena indices, opaque to the JS host; budget exhaustion
//! returns a sentinel (`u32::MAX` / `u32::MAX - 1`), never traps (`panic = "abort"`).

use crate::arena::{Arena, Halt, Node, LEAF_ID};
use crate::with;

#[inline]
fn pack(ptr: u32, len: u32) -> u64 {
    ((ptr as u64) << 32) | (len as u64)
}

#[inline]
fn with_budget<T>(budget: u32, f: impl FnOnce(&mut Arena, &mut i64) -> T) -> T {
    with(|a| {
        let mut b = budget as i64;
        f(a, &mut b)
    })
}

#[inline]
fn whnf_node(a: &mut Arena, h: u32) -> Node {
    let mut b = i64::MAX;
    let w = a.whnf(h, &mut b).unwrap_or(LEAF_ID);
    a.node(w)
}

// ── term algebra ────────────────────────────────────────────────────────────
#[no_mangle]
pub extern "C" fn tc_leaf() -> u32 {
    LEAF_ID
}
#[no_mangle]
pub extern "C" fn tc_stem(child: u32) -> u32 {
    with(|a| a.stem(child))
}
#[no_mangle]
pub extern "C" fn tc_fork(left: u32, right: u32) -> u32 {
    with(|a| a.fork(left, right))
}

// ── computation ─────────────────────────────────────────────────────────────
#[no_mangle]
pub extern "C" fn tc_apply(f: u32, x: u32, budget: u32) -> u32 {
    with_budget(budget, |a, b| match a.reduce(f, x, b) {
        Ok(h) => h,
        Err(Halt::Budget) => u32::MAX,
        Err(Halt::Loop) => u32::MAX - 1,
    })
}

#[no_mangle]
pub extern "C" fn tc_apply_lazy(f: u32, x: u32, _budget: u32) -> u32 {
    with(|a| a.susp(f, x))
}

#[no_mangle]
pub extern "C" fn tc_recognize_tree_eq(handle: u32) {
    with(|a| a.tree_eq_id = handle);
}

#[no_mangle]
pub extern "C" fn tc_recognize_machine(handle: u32) {
    with(|a| a.recognize_machine(handle));
}

// ── memory knobs ────────────────────────────────────────────────────────────
#[no_mangle]
pub extern "C" fn tc_set_memo_limit(n: u32) {
    with(|a| a.memo.set_limit(n as usize));
}

#[no_mangle]
pub extern "C" fn tc_clear_caches() {
    with(|a| {
        let node_hw = a.node_count();
        a.memo.clear(node_hw);
        a.forced.clear();
        a.forced.shrink_to_fit();
    });
}

// ── bulk / interchange ──────────────────────────────────────────────────────
#[no_mangle]
pub extern "C" fn tc_alloc(len: u32) -> u32 {
    let mut buf = vec![0u8; len as usize];
    let ptr = buf.as_mut_ptr() as u32;
    std::mem::forget(buf);
    ptr
}

#[no_mangle]
pub unsafe extern "C" fn tc_free(ptr: u32, len: u32) {
    if ptr != 0 {
        drop(Vec::from_raw_parts(ptr as *mut u8, len as usize, len as usize));
    }
}

#[no_mangle]
pub unsafe extern "C" fn tc_load_ternary(ptr: u32, len: u32) -> u32 {
    let bytes = std::slice::from_raw_parts(ptr as *const u8, len as usize);
    with(|a| {
        let mut i = 0usize;
        a.parse(bytes, &mut i)
    })
}

#[no_mangle]
pub extern "C" fn tc_dump_ternary(h: u32, budget: u32) -> u64 {
    with_budget(budget, |a, b| {
        let mut out: Vec<u8> = Vec::new();
        if a.dump_emit(h, &mut out, b).is_err() {
            return pack(u32::MAX, 0);
        }
        let len = out.len() as u32;
        let ptr = out.as_ptr() as u32;
        std::mem::forget(out);
        pack(ptr, len)
    })
}

// ── observations ────────────────────────────────────────────────────────────
#[no_mangle]
pub extern "C" fn tc_classify(h: u32, budget: u32) -> u32 {
    with_budget(budget, |a, b| match a.whnf(h, b) {
        Ok(w) => match a.node(w) {
            Node::Leaf => 0,
            Node::Stem(_) => 1,
            Node::Fork(..) => 2,
            Node::Susp(..) => u32::MAX,
        },
        Err(_) => u32::MAX,
    })
}

#[no_mangle]
pub extern "C" fn tc_child0(h: u32) -> u32 {
    with(|a| match whnf_node(a, h) {
        Node::Stem(c) => c,
        Node::Fork(l, _) => l,
        _ => LEAF_ID,
    })
}

#[no_mangle]
pub extern "C" fn tc_child1(h: u32) -> u32 {
    with(|a| match whnf_node(a, h) {
        Node::Fork(_, r) => r,
        _ => LEAF_ID,
    })
}

#[no_mangle]
pub extern "C" fn tc_equal(a_h: u32, b_h: u32, budget: u32) -> u32 {
    with_budget(budget, |a, b| match a.equal(a_h, b_h, b) {
        Ok(true) => 1,
        Ok(false) => 0,
        Err(_) => 2,
    })
}

#[no_mangle]
pub extern "C" fn tc_interactions() -> u64 {
    with(|a| a.interactions)
}
