#![forbid(unsafe_code)]

use std::io::{self, BufWriter, Write};
use vstd::prelude::*;

verus! {

enum Tree {
    Leaf,
    Node { left: Box<Tree>, right: Box<Tree> },
}

pub open spec fn pow2(k: nat) -> nat
    decreases k,
{
    if k == 0 {
        1nat
    } else {
        2nat * pow2((k - 1) as nat)
    }
}

proof fn lemma_pow2_pos(k: nat)
    ensures pow2(k) >= 1,
    decreases k,
{
    if k > 0 {
        lemma_pow2_pos((k - 1) as nat);
    }
}

proof fn lemma_pow2_mono(a: nat, b: nat)
    requires a <= b,
    ensures pow2(a) <= pow2(b),
    decreases b - a,
{
    if a < b {
        lemma_pow2_mono(a, (b - 1) as nat);
        lemma_pow2_pos((b - 1) as nat);
    }
}

proof fn lemma_pow2_31_bound()
    ensures pow2(31) == 2_147_483_648nat,
{
    assert_by_compute(pow2(31) == 2_147_483_648nat);
}

spec fn perfect_tree(t: Tree, d: nat) -> bool
    decreases d,
{
    if d == 0 {
        t is Leaf
    } else {
        match t {
            Tree::Leaf => false,
            Tree::Node { left, right } =>
                perfect_tree(*left, (d - 1) as nat) && perfect_tree(*right, (d - 1) as nat),
        }
    }
}

spec fn tree_size(t: Tree) -> nat
    decreases t,
{
    match t {
        Tree::Leaf => 1nat,
        Tree::Node { left, right } => 1nat + tree_size(*left) + tree_size(*right),
    }
}

proof fn lemma_tree_size_pos(t: Tree)
    ensures tree_size(t) >= 1,
    decreases t,
{
    match t {
        Tree::Leaf => {}
        Tree::Node { left, right } => {
            lemma_tree_size_pos(*left);
            lemma_tree_size_pos(*right);
        }
    }
}

proof fn lemma_perfect_size(t: Tree, d: nat)
    requires perfect_tree(t, d),
    ensures tree_size(t) == pow2(d + 1) - 1,
    decreases d,
{
    if d == 0 {
        assert(pow2(0) == 1);
        assert(pow2(1) == 2);
    } else {
        match t {
            Tree::Leaf => {}
            Tree::Node { left, right } => {
                lemma_perfect_size(*left, (d - 1) as nat);
                lemma_perfect_size(*right, (d - 1) as nat);
                lemma_pow2_pos(d);
            }
        }
    }
}

fn make_tree(depth: u32) -> (t: Box<Tree>)
    requires depth <= 30,
    ensures
        perfect_tree(*t, depth as nat),
        tree_size(*t) == pow2((depth as nat) + 1) - 1,
        tree_size(*t) < 2_147_483_648nat,
    decreases depth,
{
    let t = if depth == 0 {
        Box::new(Tree::Leaf)
    } else {
        let left = make_tree(depth - 1);
        let right = make_tree(depth - 1);
        Box::new(Tree::Node { left, right })
    };
    proof {
        lemma_perfect_size(*t, depth as nat);
        lemma_pow2_31_bound();
        lemma_pow2_mono((depth as nat) + 1, 31);
    }
    t
}

fn check_tree(node: &Tree) -> (cnt: u64)
    requires tree_size(*node) <= u64::MAX,
    ensures
        cnt as nat == tree_size(*node),
        cnt >= 1,
    decreases node,
{
    match node {
        Tree::Leaf => 1u64,
        Tree::Node { left, right } => {
            let l = check_tree(left);
            let r = check_tree(right);
            1u64 + l + r
        }
    }
}

fn compute_pow2(k: u32) -> (res: u64)
    requires k <= 30,
    ensures
        res as nat == pow2(k as nat),
        res >= 1,
        res <= 1_073_741_824u64,
{
    let mut res: u64 = 1;
    let mut i: u32 = 0;
    while i < k
        invariant
            i <= k,
            k <= 30,
            res as nat == pow2(i as nat),
            res >= 1,
            res <= 1_073_741_824u64,
        decreases k - i,
    {
        proof {
            lemma_pow2_31_bound();
            lemma_pow2_mono((i as nat) + 1, 30);
            assert(pow2(31) == 2 * pow2(30));
        }
        res = res * 2;
        i += 1;
    }
    proof {
        lemma_pow2_pos(k as nat);
    }
    res
}

fn sum_trees_at_depth(depth: u32, iterations: u64) -> (total: u64)
    requires
        depth <= 30,
        iterations <= 1_073_741_824u64,
    ensures
        total as nat == (iterations as nat) * (pow2((depth as nat) + 1) - 1),
{
    let mut total: u64 = 0;
    let mut it: u64 = 0;
    while it < iterations
        invariant
            it <= iterations,
            iterations <= 1_073_741_824u64,
            depth <= 30,
            total as nat == (it as nat) * (pow2((depth as nat) + 1) - 1),
        decreases iterations - it,
    {
        let tree = make_tree(depth);
        let c = check_tree(&tree);
        proof {
            lemma_pow2_31_bound();
            lemma_pow2_mono((depth as nat) + 1, 31);
            assert((it as nat) * (pow2((depth as nat) + 1) - 1) + (pow2((depth as nat) + 1) - 1)
                == ((it + 1) as nat) * (pow2((depth as nat) + 1) - 1)) by(nonlinear_arith);
            assert(((it + 1) as nat) * (pow2((depth as nat) + 1) - 1) <= 1_073_741_824nat * 2_147_483_648nat) by(nonlinear_arith)
                requires
                    it + 1 <= 1_073_741_824nat,
                    pow2((depth as nat) + 1) - 1 < 2_147_483_648nat;
        }
        total = total + c;
        it += 1;
    }
    total
}

fn run_binarytrees(n: u32) -> (results: (u32, u64, Vec<(u64, u32, u64)>, u32, u64))
    requires n <= 29,
    ensures
        results.0 == (if n < 6 { 6u32 } else { n }) + 1,
        results.1 as nat == pow2((results.0 as nat) + 1) - 1,
        results.3 == (if n < 6 { 6u32 } else { n }),
        results.4 as nat == pow2((results.3 as nat) + 1) - 1,
{
    let min_depth: u32 = 4;
    let max_depth: u32 = if n < min_depth + 2 { min_depth + 2 } else { n };
    let stretch_depth: u32 = max_depth + 1;

    let stretch_tree = make_tree(stretch_depth);
    let stretch_chk = check_tree(&stretch_tree);

    let long_lived_tree = make_tree(max_depth);

    let mut rows: Vec<(u64, u32, u64)> = Vec::new();
    let mut depth: u32 = min_depth;
    while depth <= max_depth
        invariant
            min_depth <= depth,
            max_depth <= 29,
            depth <= max_depth + 2,
        decreases max_depth + 2 - depth,
    {
        let exp: u32 = max_depth - depth + min_depth;
        let iterations = compute_pow2(exp);
        let total = sum_trees_at_depth(depth, iterations);
        rows.push((iterations, depth, total));
        depth += 2;
    }

    let long_chk = check_tree(&long_lived_tree);
    (stretch_depth, stretch_chk, rows, max_depth, long_chk)
}

} // verus!

fn main() {
    let n: u32 = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<u32>().ok())
        .unwrap_or(10);

    let (stretch_depth, stretch_chk, rows, max_depth, long_chk) = run_binarytrees(n);

    let stdout = io::stdout();
    let mut out = BufWriter::new(stdout.lock());
    writeln!(
        out,
        "stretch tree of depth {}\t check: {}",
        stretch_depth, stretch_chk
    )
    .unwrap();
    for (iterations, depth, total) in rows {
        writeln!(out, "{}\t trees of depth {}\t check: {}", iterations, depth, total).unwrap();
    }
    writeln!(
        out,
        "long lived tree of depth {}\t check: {}",
        max_depth, long_chk
    )
    .unwrap();
    out.flush().unwrap();
}
