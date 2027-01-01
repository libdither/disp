#![forbid(unsafe_code)]

use std::io::{self, BufWriter, Write};
use vstd::prelude::*;

verus! {

fn is_divisible(cand: u64, prime: u64) -> (res: bool)
    requires prime > 0,
    ensures res == (cand % prime == 0),
{
    cand % prime == 0
}

} // verus!

struct Stage {
    prime: u64,
    next: usize,
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse().ok())
        .unwrap_or(100);
    if n == 0 {
        return;
    }

    let mut stages: Vec<Stage> = Vec::with_capacity(n + 1);
    stages.push(Stage { prime: 0, next: 0 });
    let mut head: usize = 0;
    let mut tail: usize = 0;
    let mut found: usize = 0;
    let mut cand: u64 = 2;

    let stdout = io::stdout();
    let mut out = BufWriter::new(stdout.lock());

    while found < n {
        let mut passed = true;
        let mut cur = head;
        while cur != 0 {
            let s = &stages[cur];
            if is_divisible(cand, s.prime) {
                passed = false;
                break;
            }
            cur = s.next;
        }
        if passed {
            writeln!(out, "{}", cand).unwrap();
            let id = stages.len();
            stages.push(Stage { prime: cand, next: 0 });
            if tail != 0 {
                stages[tail].next = id;
            } else {
                head = id;
            }
            tail = id;
            found += 1;
        }
        cand += 1;
    }
    out.flush().unwrap();
}
