#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;

use std::io::{self, BufWriter, Write};

const LINE_LEN: usize = 60;
const IM: usize = 139_968;
const IA: u32 = 3_877;
const IC: u32 = 29_573;

const ALU: &[u8] = concat!(
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG",
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT",
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG",
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
)
.as_bytes();

fn build_lut(chars: &[u8], thresh: &[usize]) -> Vec<u8> {
    let mut lut = vec![0u8; IM];
    let mut start = 0usize;
    for (&ch, &end) in chars.iter().zip(thresh.iter()) {
        for slot in &mut lut[start..end] {
            *slot = ch;
        }
        start = end;
    }
    lut
}

fn repeat_fasta<W: Write>(out: &mut W, header: &[u8], seq: &[u8], n: usize) -> io::Result<()> {
    out.write_all(header)?;
    let k = seq.len();
    let mut ext = Vec::with_capacity(k + LINE_LEN);
    ext.extend_from_slice(seq);
    ext.extend_from_slice(&seq[..LINE_LEN]);

    let mut buf = Vec::with_capacity(65_536);
    let mut pos = 0usize;
    let mut rem = n;
    while rem > 0 {
        let m = rem.min(LINE_LEN);
        buf.extend_from_slice(&ext[pos..pos + m]);
        buf.push(b'\n');
        if buf.len() >= 61_440 {
            out.write_all(&buf)?;
            buf.clear();
        }
        pos += m;
        if pos >= k {
            pos -= k;
        }
        rem -= m;
    }
    if !buf.is_empty() {
        out.write_all(&buf)?;
    }
    Ok(())
}

fn random_fasta<W: Write>(
    out: &mut W,
    header: &[u8],
    lut: &[u8],
    n: usize,
    seed: &mut u32,
) -> io::Result<()> {
    out.write_all(header)?;
    let mut buf = Vec::with_capacity(65_536);
    let mut rem = n;
    let mut s = *seed;
    let im = IM as u32;
    while rem > 0 {
        let m = rem.min(LINE_LEN);
        let base = buf.len();
        buf.resize(base + m + 1, 0);
        for slot in &mut buf[base..base + m] {
            s = (s * IA + IC) % im;
            *slot = lut[s as usize];
        }
        buf[base + m] = b'\n';
        if buf.len() >= 61_440 {
            out.write_all(&buf)?;
            buf.clear();
        }
        rem -= m;
    }
    if !buf.is_empty() {
        out.write_all(&buf)?;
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

    let iub_lut = build_lut(
        b"acgtBDHKMNRSVWY",
        &[
            37_792, 54_588, 71_384, 109_176, 111_975, 114_774, 117_574, 120_373,
            123_172, 125_972, 128_771, 131_570, 134_370, 137_169, 139_968,
        ],
    );
    let hs_lut = build_lut(b"acgt", &[42_404, 70_117, 97_767, 139_968]);

    let stdout = io::stdout();
    let mut out = BufWriter::with_capacity(262_144, stdout.lock());
    let mut seed: u32 = 42;

    repeat_fasta(&mut out, b">ONE Homo sapiens alu\n", ALU, 2 * n).unwrap();
    random_fasta(&mut out, b">TWO IUB ambiguity codes\n", &iub_lut, 3 * n, &mut seed).unwrap();
    random_fasta(&mut out, b">THREE Homo sapiens frequency\n", &hs_lut, 5 * n, &mut seed).unwrap();
    out.flush().unwrap();
}
