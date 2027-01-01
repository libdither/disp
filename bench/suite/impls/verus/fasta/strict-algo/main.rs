#![forbid(unsafe_code)]

use std::io::{self, BufWriter, Write};
use vstd::prelude::*;

const LINE_LEN: usize = 60;
const IM: u32 = 139_968;
const IA: u32 = 3_877;
const IC: u32 = 29_573;

verus! {

#[inline]
fn next_lcg(seed: u32) -> (next: u32)
    requires seed < 139_968u32,
    ensures next < 139_968u32,
{
    (((seed as u64) * 3_877u64 + 29_573u64) % 139_968u64) as u32
}

} // verus!

const ALU: &[u8] = concat!(
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG",
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT",
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG",
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
)
.as_bytes();

const IUB: &[(u8, f64)] = &[
    (b'a', 0.27),
    (b'c', 0.12),
    (b'g', 0.12),
    (b't', 0.27),
    (b'B', 0.02),
    (b'D', 0.02),
    (b'H', 0.02),
    (b'K', 0.02),
    (b'M', 0.02),
    (b'N', 0.02),
    (b'R', 0.02),
    (b'S', 0.02),
    (b'V', 0.02),
    (b'W', 0.02),
    (b'Y', 0.02),
];

const HOMOSAPIENS: &[(u8, f64)] = &[
    (b'a', 0.3029549426680),
    (b'c', 0.1979883004921),
    (b'g', 0.1975473066391),
    (b't', 0.3015094502008),
];

struct CumTable {
    chars: Vec<u8>,
    cum: Vec<f64>,
}

impl CumTable {
    fn from_probs(probs: &[(u8, f64)]) -> Self {
        let mut chars = Vec::with_capacity(probs.len());
        let mut cum = Vec::with_capacity(probs.len());
        let mut acc = 0.0_f64;
        for &(ch, p) in probs {
            acc += p;
            chars.push(ch);
            cum.push(acc);
        }
        Self { chars, cum }
    }

    #[inline]
    fn select(&self, r: f64) -> u8 {
        let last = self.chars.len() - 1;
        for i in 0..last {
            if r < self.cum[i] {
                return self.chars[i];
            }
        }
        self.chars[last]
    }
}

fn repeat_fasta<W: Write>(out: &mut W, header: &[u8], seq: &[u8], n: usize) -> io::Result<()> {
    out.write_all(header)?;
    let k = seq.len();
    let mut ext = Vec::with_capacity(k + LINE_LEN);
    ext.extend_from_slice(seq);
    ext.extend_from_slice(&seq[..LINE_LEN]);

    let mut pos = 0usize;
    let mut rem = n;
    while rem > 0 {
        let m = rem.min(LINE_LEN);
        out.write_all(&ext[pos..pos + m])?;
        out.write_all(b"\n")?;
        pos += m;
        if pos >= k {
            pos -= k;
        }
        rem -= m;
    }
    Ok(())
}

fn random_fasta<W: Write>(
    out: &mut W,
    header: &[u8],
    table: &CumTable,
    n: usize,
    seed: &mut u32,
) -> io::Result<()> {
    out.write_all(header)?;
    let mut line = [0u8; LINE_LEN + 1];
    let mut rem = n;
    let mut s = *seed;
    let im_f = IM as f64;
    while rem > 0 {
        let m = rem.min(LINE_LEN);
        for slot in &mut line[..m] {
            s = next_lcg(s);
            let r = (s as f64) / im_f;
            *slot = table.select(r);
        }
        line[m] = b'\n';
        out.write_all(&line[..m + 1])?;
        rem -= m;
    }
    *seed = s;
    Ok(())
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(1000);

    let iub_table = CumTable::from_probs(IUB);
    let hs_table = CumTable::from_probs(HOMOSAPIENS);

    let stdout = io::stdout();
    let mut out = BufWriter::with_capacity(65_536, stdout.lock());
    let mut seed: u32 = 42;

    repeat_fasta(&mut out, b">ONE Homo sapiens alu\n", ALU, 2 * n).unwrap();
    random_fasta(&mut out, b">TWO IUB ambiguity codes\n", &iub_table, 3 * n, &mut seed).unwrap();
    random_fasta(
        &mut out,
        b">THREE Homo sapiens frequency\n",
        &hs_table,
        5 * n,
        &mut seed,
    )
    .unwrap();
    out.flush().unwrap();
}
