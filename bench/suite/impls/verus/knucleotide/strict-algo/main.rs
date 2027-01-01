#![forbid(unsafe_code)]

use std::io::{self, BufWriter, Read, Write};
use vstd::prelude::*;

const EMPTY_KEY: u64 = u64::MAX;
const BASES: [u8; 4] = [b'A', b'C', b'G', b'T'];
const QUERIES: [&str; 5] = [
    "GGT",
    "GGTA",
    "GGTATT",
    "GGTATTTTAATT",
    "GGTATTTTAATTTATAGT",
];

verus! {

#[inline]
fn encode_base(b: u8) -> (code: u8)
    ensures code < 4 || code == 255,
{
    match b {
        b'A' | b'a' => 0,
        b'C' | b'c' => 1,
        b'G' | b'g' => 2,
        b'T' | b't' => 3,
        _ => 255,
    }
}

fn fmt_pct_half_up(cnt: u64, total: u64) -> (res: (u64, u64))
    requires
        total > 0,
        cnt <= total,
    ensures res.1 < 1000,
{
    let num: u128 = 200_000u128 * (cnt as u128) + (total as u128);
    let den: u128 = 2u128 * (total as u128);
    let val: u64 = (num / den) as u64;
    (val / 1000u64, val % 1000u64)
}

} // verus!

struct KmerTable {
    keys: Vec<u64>,
    vals: Vec<u64>,
    mask: usize,
    shift: u32,
    len: usize,
    grow_at: usize,
}

impl KmerTable {
    fn with_capacity(cap_pow2: usize) -> Self {
        let cap = cap_pow2.max(16).next_power_of_two();
        Self {
            keys: vec![EMPTY_KEY; cap],
            vals: vec![0u64; cap],
            mask: cap - 1,
            shift: 64 - cap.trailing_zeros(),
            len: 0,
            grow_at: (cap * 6) / 10,
        }
    }

    #[inline]
    fn slot(&self, key: u64) -> usize {
        (key.wrapping_mul(0x9E37_79B9_7F4A_7C15) >> self.shift) as usize
    }

    fn grow(&mut self) {
        let new_cap = self.keys.len() * 2;
        let new_mask = new_cap - 1;
        let new_shift = 64 - new_cap.trailing_zeros();
        let mut new_keys = vec![EMPTY_KEY; new_cap];
        let mut new_vals = vec![0u64; new_cap];

        for (&k, &v) in self.keys.iter().zip(self.vals.iter()) {
            if k != EMPTY_KEY {
                let mut idx = (k.wrapping_mul(0x9E37_79B9_7F4A_7C15) >> new_shift) as usize;
                while new_keys[idx] != EMPTY_KEY {
                    idx = (idx + 1) & new_mask;
                }
                new_keys[idx] = k;
                new_vals[idx] = v;
            }
        }
        self.keys = new_keys;
        self.vals = new_vals;
        self.mask = new_mask;
        self.shift = new_shift;
        self.grow_at = (new_cap * 6) / 10;
    }

    #[inline]
    fn inc(&mut self, key: u64) {
        if self.len >= self.grow_at {
            self.grow();
        }
        let mut idx = self.slot(key);
        loop {
            let k = self.keys[idx];
            if k == key {
                self.vals[idx] += 1;
                return;
            }
            if k == EMPTY_KEY {
                self.keys[idx] = key;
                self.vals[idx] = 1;
                self.len += 1;
                return;
            }
            idx = (idx + 1) & self.mask;
        }
    }

    fn get(&self, key: u64) -> u64 {
        let mut idx = self.slot(key);
        loop {
            let k = self.keys[idx];
            if k == key {
                return self.vals[idx];
            }
            if k == EMPTY_KEY {
                return 0;
            }
            idx = (idx + 1) & self.mask;
        }
    }
}

fn next_line_span(input: &[u8], pos: usize) -> (usize, usize) {
    let len = input.len();
    let mut i = pos;
    while i < len {
        let b = input[i];
        if b == b'\n' {
            return (i, i + 1);
        }
        if b == b'\r' {
            if i + 1 < len && input[i + 1] == b'\n' {
                return (i, i + 2);
            }
            return (i, i + 1);
        }
        i += 1;
    }
    (len, len)
}

fn extract_three(input: &[u8]) -> Vec<u8> {
    let mut seq = Vec::new();
    let mut collecting = false;
    let mut pos = 0usize;
    let len = input.len();
    while pos < len {
        let (end, next_pos) = next_line_span(input, pos);
        let line = &input[pos..end];
        if line.starts_with(b">") {
            if collecting {
                break;
            }
            if line.starts_with(b">THREE") {
                collecting = true;
            }
        } else if collecting {
            for &b in line {
                let code = encode_base(b);
                if code != 255 {
                    seq.push(code);
                }
            }
        }
        pos = next_pos;
    }
    seq
}

fn count_kmers(seq: &[u8], k: usize, target: &str) -> u64 {
    let n = seq.len();
    if n < k {
        return 0;
    }
    let max_possible = if k <= 10 { 1usize << (2 * k) } else { n };
    let est = max_possible.min(n - k + 1).saturating_mul(2).max(16);
    let mut table = KmerTable::with_capacity(est.min(1 << 21));

    let mask: u64 = (1u64 << (2 * k)) - 1;
    let mut key: u64 = 0;
    for &b in &seq[..k - 1] {
        key = (key << 2) | (b as u64);
    }
    for &b in &seq[k - 1..] {
        key = ((key << 2) | (b as u64)) & mask;
        table.inc(key);
    }

    let mut q_key: u64 = 0;
    for &b in target.as_bytes() {
        q_key = (q_key << 2) | (encode_base(b) as u64);
    }
    table.get(q_key)
}

fn main() {
    let mut input = Vec::new();
    io::stdin().lock().read_to_end(&mut input).unwrap();
    let seq = extract_three(&input);
    let n = seq.len();

    let stdout = io::stdout();
    let mut out = BufWriter::new(stdout.lock());

    let mut c1 = [0u64; 4];
    for &b in &seq {
        c1[b as usize] += 1;
    }
    let mut e1: [(usize, u64); 4] = [(0, c1[0]), (1, c1[1]), (2, c1[2]), (3, c1[3])];
    e1.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(&b.0)));
    let denom1 = n.max(1) as u64;
    for (idx, cnt) in e1 {
        let (w, f) = fmt_pct_half_up(cnt, denom1);
        writeln!(out, "{} {}.{:03}", BASES[idx] as char, w, f).unwrap();
    }
    writeln!(out).unwrap();

    let mut c2 = [0u64; 16];
    if n >= 2 {
        for i in 0..n - 1 {
            let idx = ((seq[i] as usize) << 2) | (seq[i + 1] as usize);
            c2[idx] += 1;
        }
    }
    let mut e2: [(usize, u64); 16] = [(0, 0); 16];
    for i in 0..16 {
        e2[i] = (i, c2[i]);
    }
    e2.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(&b.0)));
    let denom2 = n.saturating_sub(1).max(1) as u64;
    for (idx, cnt) in e2 {
        let (w, f) = fmt_pct_half_up(cnt, denom2);
        let b0 = BASES[idx >> 2] as char;
        let b1 = BASES[idx & 3] as char;
        writeln!(out, "{}{} {}.{:03}", b0, b1, w, f).unwrap();
    }
    writeln!(out).unwrap();

    for &q in &QUERIES {
        let cnt = count_kmers(&seq, q.len(), q);
        writeln!(out, "{}\t{}", cnt, q).unwrap();
    }
    out.flush().unwrap();
}
