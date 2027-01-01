#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;

use std::thread;

fn run_chunk(n: usize, start: u64, end: u64, fact: &[u64; 21]) -> (i64, i64) {
    let mut perm1 = [0usize; 20];
    let mut perm = [0usize; 20];
    let mut count = [0usize; 20];
    let mut tmp = [0usize; 20];

    for i in 0..n {
        perm1[i] = i;
    }
    let mut idx = start;
    for i in (1..n).rev() {
        let d = (idx / fact[i]) as usize;
        count[i] = i + 1 - d;
        idx %= fact[i];
        for j in 0..=i {
            tmp[j] = perm1[j];
        }
        for j in 0..=i {
            perm1[j] = if j + d <= i { tmp[j + d] } else { tmp[j + d - (i + 1)] };
        }
    }
    count[0] = 1;

    let mut max_flips: i64 = 0;
    let mut checksum: i64 = 0;
    let mut p_idx = start;

    loop {
        let mut k = perm1[0];
        if k != 0 {
            let mut flips: i64 = 1;
            let first = perm1[k];
            if first != 0 {
                for i in 0..n {
                    perm[i] = perm1[i];
                }
                loop {
                    let mut lo = 1usize;
                    let mut hi = k - 1;
                    while lo < hi {
                        let t = perm[lo];
                        perm[lo] = perm[hi];
                        perm[hi] = t;
                        lo += 1;
                        hi -= 1;
                    }
                    let next_k = perm[k];
                    perm[k] = k;
                    k = next_k;
                    if k == 0 {
                        break;
                    }
                    flips += 1;
                }
            }
            if flips > max_flips {
                max_flips = flips;
            }
            if (p_idx & 1) == 0 {
                checksum += flips;
            } else {
                checksum -= flips;
            }
        }
        p_idx += 1;
        if p_idx >= end {
            return (checksum, max_flips);
        }

        let mut r = 1usize;
        loop {
            let p0 = perm1[0];
            let mut i = 0usize;
            while i < r {
                perm1[i] = perm1[i + 1];
                i += 1;
            }
            perm1[r] = p0;
            count[r] -= 1;
            if count[r] > 0 {
                break;
            }
            count[r] = r + 1;
            r += 1;
        }
    }
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(7);

    if n <= 1 {
        println!("0\nPfannkuchen({}) = 0", n);
        return;
    }

    let mut fact = [1u64; 21];
    for i in 1..=n {
        fact[i] = fact[i - 1] * (i as u64);
    }
    let total = fact[n];
    let n_threads = if n < 7 {
        1
    } else {
        thread::available_parallelism()
            .map(|p| p.get())
            .unwrap_or(1)
            .min(4)
            .max(1)
    };

    let (checksum, max_flips) = if n_threads == 1 {
        run_chunk(n, 0, total, &fact)
    } else {
        let chunk = (total + (n_threads as u64) - 1) / (n_threads as u64);
        thread::scope(|s| {
            let mut handles = Vec::with_capacity(n_threads);
            let mut start = 0u64;
            while start < total {
                let end = (start + chunk).min(total);
                let fact_ref = &fact;
                handles.push(s.spawn(move || run_chunk(n, start, end, fact_ref)));
                start = end;
            }
            let mut cs = 0i64;
            let mut mf = 0i64;
            for h in handles {
                let (c, m) = h.join().unwrap();
                cs += c;
                if m > mf {
                    mf = m;
                }
            }
            (cs, mf)
        })
    };

    println!("{}\nPfannkuchen({}) = {}", checksum, n, max_flips);
}
