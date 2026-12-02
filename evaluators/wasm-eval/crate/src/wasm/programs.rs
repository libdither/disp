//! The example programs of lib/wasm/morphism.disp, built in Rust (tests, `wasm-cli`): the same
//! instructions, so `encode_func` gives the same trees. The `wt_*` ones are `WTFunc`s over
//! disp's own data: `Nat` 0 = leaf, succ n = fork(leaf, n); `List` nil = leaf, cons = fork;
//! `Bool` true = leaf, false = stem(leaf). Each traps on a tree outside its encoding, which a
//! registered morphism answers by reducing its definition instead.

use super::BinOp::*;
use super::WInstr::{self, *};
use super::WFunc;

fn func(arity: u32, num_locals: u32, mem_words: u32, body: Vec<WInstr>) -> WFunc {
    WFunc { arity, num_locals, mem_words, body, is_tree: false }
}

pub(crate) fn tfunc(arity: u32, num_locals: u32, mem_words: u32, body: Vec<WInstr>) -> WFunc {
    WFunc { arity, num_locals, mem_words, body, is_tree: true }
}

/// Trap unless the word on the stack is nonzero.
fn assert_top() -> WInstr {
    If(vec![], vec![Trap])
}

/// `local` ← `local + step` (a word local).
fn bump(local: u64, op: super::BinOp) -> Vec<WInstr> {
    vec![LGet(local), Const(1), Bin(op), LSet(local)]
}

/// Strip `local`'s succs into word local `count` (trapping on a non-Nat), leaving it the leaf.
pub(crate) fn count_succs(local: u64, count: u64) -> WInstr {
    let mut body = vec![
        LGet(local), TTag, Const(0), Bin(Eq), BrIf(1),
        LGet(local), TTag, Const(2), Bin(Eq), assert_top(),
        LGet(local), TChild0, TLeaf, TEq, assert_top(),
        LGet(local), TChild1, LSet(local),
    ];
    body.extend(bump(count, Add));
    body.push(Br(0));
    Block(vec![Loop(body)])
}

/// Wrap `local` in `count` succs, counting `count` down to 0.
pub(crate) fn add_succs(local: u64, count: u64) -> WInstr {
    let mut body = vec![LGet(count), Const(0), Bin(Eq), BrIf(1), TLeaf, LGet(local), TMkFork, LSet(local)];
    body.extend(bump(count, Sub));
    body.push(Br(0));
    Block(vec![Loop(body)])
}

/// `Nat.add(m, n)`: count `m`'s succs, then put that many on `n` (locals: m, n, k).
pub fn wt_nat_add() -> WFunc {
    tfunc(2, 1, 0, vec![Const(0), LSet(2), count_succs(0, 2), add_succs(1, 2), LGet(1)])
}

/// `Nat.dbl(n)` = `n + n` (locals: n, scratch, k).
pub fn wt_nat_dbl() -> WFunc {
    tfunc(1, 2, 0, vec![LGet(0), LSet(1), Const(0), LSet(2), count_succs(1, 2), add_succs(0, 2), LGet(0)])
}

/// `m - n`, or 0 when `n > m` (locals: m, n): strip a succ from each until one runs out.
pub fn wt_nat_sat_sub() -> WFunc {
    tfunc(
        2,
        0,
        0,
        vec![Loop(vec![
            LGet(1), TTag, Const(0), Bin(Eq), If(vec![LGet(0), Ret], vec![]),
            LGet(0), TTag, Const(0), Bin(Eq), If(vec![TLeaf, Ret], vec![]),
            LGet(0), TTag, Const(2), Bin(Eq), assert_top(),
            LGet(1), TTag, Const(2), Bin(Eq), assert_top(),
            LGet(0), TChild1, LSet(0),
            LGet(1), TChild1, LSet(1),
            Br(0),
        ])],
    )
}

/// The length of a list, as a Nat (locals: xs, n).
pub fn wt_list_len() -> WFunc {
    tfunc(
        1,
        1,
        0,
        vec![
            Block(vec![Loop(vec![
                LGet(0), TTag, Const(0), Bin(Eq), BrIf(1),
                LGet(0), TTag, Const(2), Bin(Eq), assert_top(),
                TLeaf, LGet(1), TMkFork, LSet(1),
                LGet(0), TChild1, LSet(0),
                Br(0),
            ])]),
            LGet(1),
        ],
    )
}

/// A list reversed (locals: xs, acc).
pub fn wt_list_rev() -> WFunc {
    tfunc(
        1,
        1,
        0,
        vec![
            Block(vec![Loop(vec![
                LGet(0), TTag, Const(0), Bin(Eq), BrIf(1),
                LGet(0), TTag, Const(2), Bin(Eq), assert_top(),
                LGet(0), TChild0, LGet(1), TMkFork, LSet(1),
                LGet(0), TChild1, LSet(0),
                Br(0),
            ])]),
            LGet(1),
        ],
    )
}

/// Words of `wt_has_tok`'s work stack.
pub const HAS_TOK_STACK: u32 = 256;

/// Does `tok` occur as a subtree of `t`? A depth-first walk with its work stack in linear
/// memory (a stack overflow is `OOB`). Locals: t, tok, sp, node.
pub fn wt_has_tok() -> WFunc {
    let push = |child: WInstr| vec![LGet(2), LGet(3), child, Store(0), LGet(2), Const(1), Bin(Add), LSet(2)];
    let mut body = vec![
        LGet(2), Const(0), Bin(Eq), If(vec![TLeaf, TMkStem, Ret], vec![]),
        LGet(2), Const(1), Bin(Sub), LTee(2), Load(0), LSet(3),
        LGet(3), LGet(1), TEq, If(vec![TLeaf, Ret], vec![]),
        LGet(3), TTag, Const(0), Bin(Eq), BrIf(0),
    ];
    body.extend(push(TChild0));
    let mut right = vec![LGet(3), TTag, Const(2), Bin(Eq)];
    right.push(If(push(TChild1), vec![]));
    body.extend(right);
    body.push(Br(0));
    tfunc(2, 2, HAS_TOK_STACK, vec![Const(0), LGet(0), Store(0), Const(1), LSet(2), Loop(body)])
}

/// `a + b` (wrapping).
pub fn add_u64() -> WFunc {
    func(2, 0, 0, vec![LGet(0), LGet(1), Bin(Add)])
}

/// `a + b`, trapping on unsigned overflow.
pub fn add_checked() -> WFunc {
    func(2, 1, 0, vec![LGet(0), LGet(1), Bin(Add), LTee(2), LGet(0), Bin(LtU), If(vec![Trap], vec![]), LGet(2)])
}

/// `2 a`.
pub fn dbl_u64() -> WFunc {
    func(1, 0, 0, vec![LGet(0), LGet(0), Bin(Add)])
}

/// `a - b`, or 0 when `b > a`.
pub fn sat_sub_u64() -> WFunc {
    func(2, 0, 0, vec![LGet(0), LGet(1), Bin(LtU), If(vec![Const(0)], vec![LGet(0), LGet(1), Bin(Sub)])])
}

/// `a b` (wrapping).
pub fn mul_u64() -> WFunc {
    func(2, 0, 0, vec![LGet(0), LGet(1), Bin(Mul)])
}

/// `0 + 1 + … + n` by a loop counting `n` down (locals: n, acc).
pub fn sum_to_n() -> WFunc {
    func(
        1,
        1,
        0,
        vec![
            Block(vec![Loop(vec![
                LGet(0), Const(0), Bin(Eq), BrIf(1),
                LGet(1), LGet(0), Bin(Add), LSet(1),
                LGet(0), Const(1), Bin(Sub), LSet(0),
                Br(0),
            ])]),
            LGet(1),
        ],
    )
}

/// `n (n + 1) / 2`.
pub fn sum_to_n_closed() -> WFunc {
    func(1, 0, 0, vec![LGet(0), LGet(0), Const(1), Bin(Add), Bin(Mul), Const(2), Bin(DivU)])
}

/// `fib n` in `O(n)` (locals: n, a = fib i, b = fib (i + 1); the stack carries `a + b`).
pub fn fib_iter() -> WFunc {
    func(
        1,
        2,
        0,
        vec![
            Const(1), LSet(2),
            Block(vec![Loop(vec![
                LGet(0), Const(0), Bin(Eq), BrIf(1),
                LGet(1), LGet(2), Bin(Add),
                LGet(2), LSet(1),
                LSet(2),
                LGet(0), Const(1), Bin(Sub), LSet(0),
                Br(0),
            ])]),
            LGet(1),
        ],
    )
}

/// Sum of `count` words at 0, `stride`, 2 `stride`, … of a `mem_words` memory
/// (locals: address, i, acc).
fn sum_mem(stride: u64, count: u64, mem_words: u32) -> WFunc {
    func(
        0,
        3,
        mem_words,
        vec![
            Block(vec![Loop(vec![
                LGet(1), Const(count), Bin(Eq), BrIf(1),
                LGet(2), LGet(0), Load(0), Bin(Add), LSet(2),
                LGet(0), Const(stride), Bin(Add), LSet(0),
                LGet(1), Const(1), Bin(Add), LSet(1),
                Br(0),
            ])]),
            LGet(2),
        ],
    )
}

/// Words 0..16 of 16: two cache lines, two misses.
pub fn sum_mem_seq() -> WFunc {
    sum_mem(1, 16, 16)
}

/// Words 0, 8, …, 120 of 128: sixteen lines in sixteen slots, sixteen misses.
pub fn sum_mem_strided() -> WFunc {
    sum_mem(8, 16, 128)
}

/// Every named word program, for `wasm-cli`.
pub const ALL: [(&str, fn() -> WFunc); 10] = [
    ("add_u64", add_u64),
    ("add_checked", add_checked),
    ("dbl_u64", dbl_u64),
    ("sat_sub_u64", sat_sub_u64),
    ("mul_u64", mul_u64),
    ("sum_to_n", sum_to_n),
    ("sum_to_n_closed", sum_to_n_closed),
    ("fib_iter", fib_iter),
    ("sum_mem_seq", sum_mem_seq),
    ("sum_mem_strided", sum_mem_strided),
];

/// Every named tree program.
pub const TREE: [(&str, fn() -> WFunc); 6] = [
    ("wt_nat_add", wt_nat_add),
    ("wt_nat_dbl", wt_nat_dbl),
    ("wt_nat_sat_sub", wt_nat_sat_sub),
    ("wt_list_len", wt_list_len),
    ("wt_list_rev", wt_list_rev),
    ("wt_has_tok", wt_has_tok),
];

pub fn by_name(name: &str) -> Option<WFunc> {
    ALL.iter().chain(TREE.iter()).find(|(n, _)| *n == name).map(|(_, f)| f())
}
