//! Recognizing `fix F` (lib/prelude.disp: `fix f = wait(omega, {x} => f(wait(omega, x)))`).
//! Compiled, `fix F` is always the tree
//!
//! ```text
//! Fork(Stem(W_ω), Fork(Leaf, G))      G = Fork(Stem(Fork(Leaf, F)), H)  = {x} => F(H x)
//! ```
//!
//! with the two fixed trees below, and `fix F x` reduces to `F (fix F) x`. So the lifter
//! reduces `F (fix F)` once at compile time and lifts that body instead, which turns the
//! recursion's self-reference into a constant it can call or loop on.

use crate::arena::{Arena, Node};

/// `W_ω`: the `wait omega` prefix.
pub(crate) const W_OMEGA: &[u8] = b"21201121220002200010";
/// `H = {x} => wait(omega, x)`.
pub(crate) const H_WAIT: &[u8] = b"2120112120112122000220001010";
/// Budget for unfolding the body at compile time.
pub(crate) const COMPILE_BUDGET: i64 = 20_000;

/// Whether `id`'s tree is exactly the preorder ternary `s`, read without interning anything.
fn matches_ternary(arena: &Arena, id: u32, s: &[u8]) -> bool {
    let mut stack = vec![id];
    let mut i = 0;
    while let Some(n) = stack.pop() {
        let Some(&c) = s.get(i) else { return false };
        i += 1;
        match (arena.node(n), c) {
            (Node::Leaf, b'0') => {}
            (Node::Stem(k), b'1') => stack.push(k),
            (Node::Fork(l, r), b'2') => {
                stack.push(r);
                stack.push(l);
            }
            _ => return false,
        }
    }
    i == s.len()
}

/// Whether `w` and `h` are the two fixed parts of a `fix` tree (`W_ω`, `H`).
pub(crate) fn is_fix_parts(arena: &Arena, w: u32, h: u32) -> bool {
    matches_ternary(arena, w, W_OMEGA) && matches_ternary(arena, h, H_WAIT)
}

/// `(F, G, H)` when `h` is `fix F` (structurally, no allocation).
pub(crate) fn match_fix(arena: &Arena, h: u32) -> Option<(u32, u32, u32)> {
    let Node::Fork(sw, rest) = arena.node(h) else { return None };
    let Node::Stem(w) = arena.node(sw) else { return None };
    let Node::Fork(leaf, g) = arena.node(rest) else { return None };
    if !matches!(arena.node(leaf), Node::Leaf) {
        return None;
    }
    let Node::Fork(sk, hh) = arena.node(g) else { return None };
    let Node::Stem(kf) = arena.node(sk) else { return None };
    let Node::Fork(leaf2, f) = arena.node(kf) else { return None };
    if !matches!(arena.node(leaf2), Node::Leaf) || !is_fix_parts(arena, w, hh) {
        return None;
    }
    Some((f, g, hh))
}

/// The body `F (fix F)` of a `fix` handle, reduced at compile time; `None` when `h` is not
/// a fix, the self-reference does not rebuild `h` exactly, or the body does not finish
/// within `COMPILE_BUDGET`.
pub(crate) fn fix_body(arena: &mut Arena, h: u32) -> Option<u32> {
    let (f, g, h_tree) = match_fix(arena, h)?;
    arena.detached(|a| {
        let mut budget = COMPILE_BUDGET;
        // `H G` is the value the recursion passes as `F`'s self argument; it must be `h`.
        if a.reduce(h_tree, g, &mut budget).ok()? != h {
            return None;
        }
        a.reduce(f, h, &mut budget).ok()
    })
}
