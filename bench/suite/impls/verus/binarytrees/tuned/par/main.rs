#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;

use std::io::{self, BufWriter, Write};
use std::thread;

const LEAF: u32 = u32::MAX;

struct Arena {
    nodes: Vec<(u32, u32)>,
}

impl Arena {
    fn with_depth(depth: u32) -> Self {
        let cap = (1usize << (depth + 1)) - 1;
        Self {
            nodes: Vec::with_capacity(cap),
        }
    }

    fn build(&mut self, depth: u32) -> u32 {
        if depth == 0 {
            let id = self.nodes.len() as u32;
            self.nodes.push((LEAF, LEAF));
            id
        } else {
            let l = self.build(depth - 1);
            let r = self.build(depth - 1);
            let id = self.nodes.len() as u32;
            self.nodes.push((l, r));
            id
        }
    }

    fn check(&self, id: u32) -> u64 {
        let (l, r) = self.nodes[id as usize];
        if l == LEAF {
            1
        } else {
            1 + self.check(l) + self.check(r)
        }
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

    let stretch_chk = {
        let mut arena = Arena::with_depth(stretch_depth);
        let root = arena.build(stretch_depth);
        arena.check(root)
    };

    let mut long_arena = Arena::with_depth(max_depth);
    let long_root = long_arena.build(max_depth);

    let depths: Vec<u32> = (min_depth..=max_depth).step_by(2).collect();
    let n_threads = thread::available_parallelism()
        .map(|p| p.get())
        .unwrap_or(1)
        .min(8)
        .max(1);

    let mut results = vec![(0u64, 0u32, 0u64); depths.len()];
    thread::scope(|s| {
        let mut handles = Vec::new();
        for (slot_idx, &depth) in depths.iter().enumerate() {
            let iterations = 1u64 << (max_depth - depth + min_depth);
            let chunks = n_threads.min(iterations as usize).max(1);
            let h = s.spawn(move || {
                let mut total = 0u64;
                if chunks == 1 {
                    let mut arena = Arena::with_depth(depth);
                    for _ in 0..iterations {
                        arena.nodes.clear();
                        let root = arena.build(depth);
                        total += arena.check(root);
                    }
                } else {
                    total = thread::scope(|inner| {
                        let mut subs = Vec::with_capacity(chunks);
                        let base = iterations / (chunks as u64);
                        let rem = iterations % (chunks as u64);
                        for t in 0..chunks {
                            let cnt = base + u64::from((t as u64) < rem);
                            subs.push(inner.spawn(move || {
                                let mut arena = Arena::with_depth(depth);
                                let mut acc = 0u64;
                                for _ in 0..cnt {
                                    arena.nodes.clear();
                                    let root = arena.build(depth);
                                    acc += arena.check(root);
                                }
                                acc
                            }));
                        }
                        subs.into_iter().map(|sh| sh.join().unwrap()).sum()
                    });
                }
                (slot_idx, iterations, depth, total)
            });
            handles.push(h);
        }
        for h in handles {
            let (idx, it, d, tot) = h.join().unwrap();
            results[idx] = (it, d, tot);
        }
    });

    let long_chk = long_arena.check(long_root);
    let stdout = io::stdout();
    let mut out = BufWriter::new(stdout.lock());
    writeln!(out, "stretch tree of depth {}\t check: {}", stretch_depth, stretch_chk).unwrap();
    for (it, d, tot) in results {
        writeln!(out, "{}\t trees of depth {}\t check: {}", it, d, tot).unwrap();
    }
    writeln!(out, "long lived tree of depth {}\t check: {}", max_depth, long_chk).unwrap();
    out.flush().unwrap();
}
