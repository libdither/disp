#![forbid(unsafe_code)]

use std::io::{self, BufWriter, Write};
use vstd::prelude::*;

verus! {

enum Tree {
    Leaf,
    Node { left: Box<Tree>, right: Box<Tree> },
}

fn make_tree(depth: u32) -> (t: Box<Tree>)
    decreases depth,
{
    if depth == 0 {
        Box::new(Tree::Leaf)
    } else {
        let left = make_tree(depth - 1);
        let right = make_tree(depth - 1);
        Box::new(Tree::Node { left, right })
    }
}

} // verus!

fn check_tree_exact(node: &Tree) -> u64 {
    match node {
        Tree::Leaf => 1,
        Tree::Node { left, right } => 1 + check_tree_exact(left) + check_tree_exact(right),
    }
}

fn main() {
    let n: u32 = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<u32>().ok())
        .unwrap_or(10);

    let min_depth: u32 = 4;
    let max_depth = (min_depth + 2).max(n);
    let stretch_depth = max_depth + 1;

    let stdout = io::stdout();
    let mut out = BufWriter::new(stdout.lock());

    {
        let stretch_tree = make_tree(stretch_depth);
        writeln!(
            out,
            "stretch tree of depth {}\t check: {}",
            stretch_depth,
            check_tree_exact(&stretch_tree)
        )
        .unwrap();
    }

    let long_lived_tree = make_tree(max_depth);

    let mut depth = min_depth;
    while depth <= max_depth {
        let iterations: u64 = 1u64 << (max_depth - depth + min_depth);
        let mut total: u64 = 0;
        for _ in 0..iterations {
            let tree = make_tree(depth);
            total += check_tree_exact(&tree);
        }
        writeln!(out, "{}\t trees of depth {}\t check: {}", iterations, depth, total).unwrap();
        depth += 2;
    }

    writeln!(
        out,
        "long lived tree of depth {}\t check: {}",
        max_depth,
        check_tree_exact(&long_lived_tree)
    )
    .unwrap();
    out.flush().unwrap();
}
