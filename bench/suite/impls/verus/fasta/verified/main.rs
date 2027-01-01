#![forbid(unsafe_code)]

use std::io::{self, BufWriter, Write};
use vstd::prelude::*;

verus! {

const LINE_LEN: usize = 60;
const IM: u32 = 139_968;
const IA: u32 = 3_877;
const IC: u32 = 29_573;

spec fn lcg_spec(seed: u32) -> u32 {
    (((seed as int) * 3_877 + 29_573) % 139_968) as u32
}

#[inline]
fn next_lcg(seed: u32) -> (next: u32)
    requires seed < IM,
    ensures
        next == lcg_spec(seed),
        next < IM,
{
    let s64: u64 = seed as u64;
    assert(s64 * 3_877u64 + 29_573u64 < 600_000_000u64) by(nonlinear_arith)
        requires s64 < 139_968u64;
    ((s64 * (IA as u64) + (IC as u64)) % (IM as u64)) as u32
}

spec fn is_monotone_cdf(thresh: Seq<u32>) -> bool {
    thresh.len() >= 1
    && thresh[thresh.len() - 1] == IM
    && (forall|i: int, j: int| 0 <= i < j < thresh.len() ==> thresh[i] <= thresh[j])
}

pub open spec fn cdf_lookup(s: u32, chars: Seq<u8>, thresh: Seq<u32>, idx: int) -> u8
    recommends
        chars.len() == thresh.len(),
        chars.len() >= 1,
        0 <= idx < chars.len(),
    decreases chars.len() - idx,
{
    if idx + 1 >= chars.len() || s < thresh[idx] {
        chars[idx]
    } else {
        cdf_lookup(s, chars, thresh, idx + 1)
    }
}

pub open spec fn byte_in_table(ch: u8, chars: Seq<u8>) -> bool {
    exists|k: int| 0 <= k < chars.len() && chars[k] == ch
}

#[inline]
fn select_base(s: u32, chars: &Vec<u8>, thresh: &Vec<u32>) -> (ch: u8)
    requires
        s < IM,
        chars.len() == thresh.len(),
        is_monotone_cdf(thresh@),
    ensures
        ch == cdf_lookup(s, chars@, thresh@, 0),
        byte_in_table(ch, chars@),
{
    let last = chars.len() - 1;
    let mut i: usize = 0;
    while i < last
        invariant
            chars.len() == thresh.len(),
            last == chars.len() - 1,
            i <= last,
            s < IM,
            is_monotone_cdf(thresh@),
            cdf_lookup(s, chars@, thresh@, i as int) == cdf_lookup(s, chars@, thresh@, 0),
        decreases last - i,
    {
        if s < thresh[i] {
            assert(chars@[i as int] == chars[i as int]);
            return chars[i];
        }
        i += 1;
    }
    assert(chars@[last as int] == chars[last as int]);
    chars[last]
}

fn build_iub_table() -> (tbl: (Vec<u8>, Vec<u32>))
    ensures
        tbl.0.len() == 15,
        tbl.1.len() == 15,
        is_monotone_cdf(tbl.1@),
{
    let mut chars: Vec<u8> = Vec::with_capacity(15);
    let mut thresh: Vec<u32> = Vec::with_capacity(15);
    chars.push(b'a'); thresh.push(37_792);
    chars.push(b'c'); thresh.push(54_588);
    chars.push(b'g'); thresh.push(71_384);
    chars.push(b't'); thresh.push(109_176);
    chars.push(b'B'); thresh.push(111_975);
    chars.push(b'D'); thresh.push(114_774);
    chars.push(b'H'); thresh.push(117_574);
    chars.push(b'K'); thresh.push(120_373);
    chars.push(b'M'); thresh.push(123_172);
    chars.push(b'N'); thresh.push(125_972);
    chars.push(b'R'); thresh.push(128_771);
    chars.push(b'S'); thresh.push(131_570);
    chars.push(b'V'); thresh.push(134_370);
    chars.push(b'W'); thresh.push(137_169);
    chars.push(b'Y'); thresh.push(139_968);
    (chars, thresh)
}

fn build_hs_table() -> (tbl: (Vec<u8>, Vec<u32>))
    ensures
        tbl.0.len() == 4,
        tbl.1.len() == 4,
        is_monotone_cdf(tbl.1@),
{
    let mut chars: Vec<u8> = Vec::with_capacity(4);
    let mut thresh: Vec<u32> = Vec::with_capacity(4);
    chars.push(b'a'); thresh.push(42_404);
    chars.push(b'c'); thresh.push(70_117);
    chars.push(b'g'); thresh.push(97_767);
    chars.push(b't'); thresh.push(139_968);
    (chars, thresh)
}

fn fill_random_line(
    seed: u32,
    m: usize,
    chars: &Vec<u8>,
    thresh: &Vec<u32>,
    line: &mut Vec<u8>,
) -> (next_seed: u32)
    requires
        seed < IM,
        1 <= m <= LINE_LEN,
        chars.len() == thresh.len(),
        is_monotone_cdf(thresh@),
    ensures
        next_seed < IM,
        final(line).len() == m + 1,
        final(line)[m as int] == b'\n',
        forall|j: int| 0 <= j < m ==> byte_in_table(final(line)[j], chars@),
{
    line.clear();
    let mut s = seed;
    let mut i: usize = 0;
    while i < m
        invariant
            i <= m,
            m <= LINE_LEN,
            s < IM,
            chars.len() == thresh.len(),
            is_monotone_cdf(thresh@),
            line.len() == i,
            forall|j: int| 0 <= j < i ==> byte_in_table(line[j], chars@),
        decreases m - i,
    {
        s = next_lcg(s);
        let ch = select_base(s, chars, thresh);
        line.push(ch);
        i += 1;
    }
    line.push(b'\n');
    s
}

fn fill_repeat_line(
    ext: &Vec<u8>,
    k: usize,
    pos: usize,
    m: usize,
    line: &mut Vec<u8>,
) -> (next_pos: usize)
    requires
        k >= LINE_LEN,
        ext.len() == k + LINE_LEN,
        pos < k,
        1 <= m <= LINE_LEN,
    ensures
        next_pos < k,
        final(line).len() == m + 1,
        final(line)[m as int] == b'\n',
        forall|j: int| 0 <= j < m ==> final(line)[j] == ext[pos + j],
{
    line.clear();
    let mut i: usize = 0;
    while i < m
        invariant
            i <= m,
            m <= LINE_LEN,
            pos < k,
            ext.len() == k + LINE_LEN,
            line.len() == i,
            forall|j: int| 0 <= j < i ==> line[j] == ext[pos + j],
        decreases m - i,
    {
        line.push(ext[pos + i]);
        i += 1;
    }
    line.push(b'\n');
    let np = pos + m;
    if np >= k { np - k } else { np }
}

fn line_chunk_len(rem: usize) -> (m: usize)
    requires rem > 0,
    ensures
        1 <= m <= LINE_LEN,
        m <= rem,
{
    if rem < LINE_LEN { rem } else { LINE_LEN }
}

} // verus!

const ALU: &[u8] = concat!(
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG",
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT",
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG",
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
)
.as_bytes();

fn repeat_fasta<W: Write>(out: &mut W, header: &[u8], seq: &[u8], n: usize) -> io::Result<()> {
    out.write_all(header)?;
    let k = seq.len();
    let mut ext = Vec::with_capacity(k + LINE_LEN);
    ext.extend_from_slice(seq);
    ext.extend_from_slice(&seq[..LINE_LEN]);

    let mut line = Vec::with_capacity(LINE_LEN + 1);
    let mut pos = 0usize;
    let mut rem = n;
    while rem > 0 {
        let m = line_chunk_len(rem);
        pos = fill_repeat_line(&ext, k, pos, m, &mut line);
        out.write_all(&line)?;
        rem -= m;
    }
    Ok(())
}

fn random_fasta<W: Write>(
    out: &mut W,
    header: &[u8],
    chars: &Vec<u8>,
    thresh: &Vec<u32>,
    n: usize,
    seed: &mut u32,
) -> io::Result<()> {
    out.write_all(header)?;
    let mut line = Vec::with_capacity(LINE_LEN + 1);
    let mut rem = n;
    let mut s = *seed;
    while rem > 0 {
        let m = line_chunk_len(rem);
        s = fill_random_line(s, m, chars, thresh, &mut line);
        out.write_all(&line)?;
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

    let (iub_chars, iub_thresh) = build_iub_table();
    let (hs_chars, hs_thresh) = build_hs_table();

    let stdout = io::stdout();
    let mut out = BufWriter::with_capacity(65_536, stdout.lock());
    let mut seed: u32 = 42;

    repeat_fasta(&mut out, b">ONE Homo sapiens alu\n", ALU, 2 * n).unwrap();
    random_fasta(
        &mut out,
        b">TWO IUB ambiguity codes\n",
        &iub_chars,
        &iub_thresh,
        3 * n,
        &mut seed,
    )
    .unwrap();
    random_fasta(
        &mut out,
        b">THREE Homo sapiens frequency\n",
        &hs_chars,
        &hs_thresh,
        5 * n,
        &mut seed,
    )
    .unwrap();
    out.flush().unwrap();
}
