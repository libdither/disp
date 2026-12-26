#![forbid(unsafe_code)]

use std::io::{self, BufWriter, Write};

const NONE: u32 = u32::MAX;

#[derive(Clone, Copy)]
struct Node {
    left: u32,
    right: u32,
}

struct Arena {
    nodes: Vec<Node>,
}

impl Arena {
    fn with_capacity(cap: usize) -> Self {
        Self {
            nodes: Vec::with_capacity(cap),
        }
    }

    fn clear(&mut self) {
        self.nodes.clear();
    }

    fn build(&mut self, depth: usize) -> u32 {
        let idx = self.nodes.len() as u32;
        self.nodes.push(Node {
            left: NONE,
            right: NONE,
        });
        if depth > 0 {
            let left = self.build(depth - 1);
            let right = self.build(depth - 1);
            self.nodes[idx as usize] = Node { left, right };
        }
        idx
    }

    fn check(&self, idx: u32) -> usize {
        let node = self.nodes[idx as usize];
        if node.left == NONE {
            1
        } else {
            1 + self.check(node.left) + self.check(node.right)
        }
    }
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
        let mut stretch = Arena::with_capacity((1usize << (stretch_depth + 1)) - 1);
        let root = stretch.build(stretch_depth);
        writeln!(
            out,
            "stretch tree of depth {stretch_depth}\t check: {}",
            stretch.check(root)
        )
        .unwrap();
    }

    let mut long_lived = Arena::with_capacity((1usize << (max_depth + 1)) - 1);
    let long_lived_root = long_lived.build(max_depth);

    for depth in (min_depth..=max_depth).step_by(2) {
        let iterations = 1usize << (max_depth - depth + min_depth);
        let mut arena = Arena::with_capacity((1usize << (depth + 1)) - 1);
        let mut total: usize = 0;
        for _ in 0..iterations {
            arena.clear();
            let root = arena.build(depth);
            total += arena.check(root);
        }
        writeln!(out, "{iterations}\t trees of depth {depth}\t check: {total}").unwrap();
    }

    writeln!(
        out,
        "long lived tree of depth {max_depth}\t check: {}",
        long_lived.check(long_lived_root)
    )
    .unwrap();
    out.flush().unwrap();
}
