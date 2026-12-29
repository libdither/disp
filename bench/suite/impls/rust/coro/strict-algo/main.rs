use std::io::{self, BufWriter, Write};

struct Stage {
    prime: u32,
    next: usize,
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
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
    let mut cand: u32 = 2;

    let stdout = io::stdout();
    let mut out = BufWriter::new(stdout.lock());

    while found < n {
        let mut passed = true;
        let mut cur = head;
        while cur != 0 {
            let s = &stages[cur];
            if cand % s.prime == 0 {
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
