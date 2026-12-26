#![forbid(unsafe_code)]

use std::io::{self, BufWriter, Write};

struct Node {
    left: Option<Box<Node>>,
    right: Option<Box<Node>>,
}

fn make_tree(depth: usize) -> Box<Node> {
    if depth == 0 {
        Box::new(Node {
            left: None,
            right: None,
        })
    } else {
        Box::new(Node {
            left: Some(make_tree(depth - 1)),
            right: Some(make_tree(depth - 1)),
        })
    }
}

fn check_tree(node: &Node) -> usize {
    let mut sum = 1;
    if let Some(ref l) = node.left {
        sum += check_tree(l);
    }
    if let Some(ref r) = node.right {
        sum += check_tree(r);
    }
    sum
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(10);

    let min_depth: usize = 4;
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
            check_tree(&stretch_tree)
        )
        .unwrap();
    }

    let long_lived_tree = make_tree(max_depth);

    let mut depth = min_depth;
    while depth <= max_depth {
        let iterations = 1usize << (max_depth - depth + min_depth);
        let mut total: usize = 0;
        for _ in 0..iterations {
            let tree = make_tree(depth);
            total += check_tree(&tree);
        }
        writeln!(out, "{}\t trees of depth {}\t check: {}", iterations, depth, total).unwrap();
        depth += 2;
    }

    writeln!(
        out,
        "long lived tree of depth {}\t check: {}",
        max_depth,
        check_tree(&long_lived_tree)
    )
    .unwrap();
    out.flush().unwrap();
}
