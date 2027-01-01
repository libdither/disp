#![forbid(unsafe_code)]

use std::io::{self, BufWriter, Read, Write};
use vstd::prelude::*;

verus! {

const LINE_LEN: usize = 60;

pub open spec fn comp_spec(b: u8) -> u8 {
    if b == b'A' || b == b'a' { b'T' }
    else if b == b'B' || b == b'b' { b'V' }
    else if b == b'C' || b == b'c' { b'G' }
    else if b == b'D' || b == b'd' { b'H' }
    else if b == b'G' || b == b'g' { b'C' }
    else if b == b'H' || b == b'h' { b'D' }
    else if b == b'K' || b == b'k' { b'M' }
    else if b == b'M' || b == b'm' { b'K' }
    else if b == b'N' || b == b'n' { b'N' }
    else if b == b'R' || b == b'r' { b'Y' }
    else if b == b'S' || b == b's' { b'S' }
    else if b == b'T' || b == b't' || b == b'U' || b == b'u' { b'A' }
    else if b == b'V' || b == b'v' { b'B' }
    else if b == b'W' || b == b'w' { b'W' }
    else if b == b'Y' || b == b'y' { b'R' }
    else { b }
}

pub open spec fn is_canonical_iupac(b: u8) -> bool {
    b == b'A' || b == b'B' || b == b'C' || b == b'D' || b == b'G'
    || b == b'H' || b == b'K' || b == b'M' || b == b'N' || b == b'R'
    || b == b'S' || b == b'T' || b == b'V' || b == b'W' || b == b'Y'
}

pub proof fn lemma_comp_involution(b: u8)
    ensures
        is_canonical_iupac(b) ==> comp_spec(comp_spec(b)) == b,
        is_canonical_iupac(b) ==> is_canonical_iupac(comp_spec(b)),
        comp_spec(comp_spec(comp_spec(b))) == comp_spec(b),
{}

#[inline]
fn comp_byte(b: u8) -> (c: u8)
    ensures
        c == comp_spec(b),
        is_canonical_iupac(b) ==> comp_spec(c) == b,
{
    match b {
        b'A' | b'a' => b'T',
        b'B' | b'b' => b'V',
        b'C' | b'c' => b'G',
        b'D' | b'd' => b'H',
        b'G' | b'g' => b'C',
        b'H' | b'h' => b'D',
        b'K' | b'k' => b'M',
        b'M' | b'm' => b'K',
        b'N' | b'n' => b'N',
        b'R' | b'r' => b'Y',
        b'S' | b's' => b'S',
        b'T' | b't' | b'U' | b'u' => b'A',
        b'V' | b'v' => b'B',
        b'W' | b'w' => b'W',
        b'Y' | b'y' => b'R',
        _ => b,
    }
}

fn revcomp_in_place(seq: &mut Vec<u8>)
    ensures
        final(seq).len() == old(seq).len(),
        forall|i: int| 0 <= i < final(seq).len() ==> final(seq)[i] == comp_spec(old(seq)[final(seq).len() - 1 - i]),
{
    let n = seq.len();
    let mut lo: usize = 0;
    let mut hi: usize = n;
    while lo < hi
        invariant
            seq.len() == n,
            n == old(seq).len(),
            lo <= n,
            hi <= n,
            lo + hi == n,
            forall|i: int| 0 <= i < lo ==> seq[i] == comp_spec(old(seq)[n - 1 - i]),
            forall|i: int| hi <= i < n ==> seq[i] == comp_spec(old(seq)[n - 1 - i]),
            forall|i: int| lo <= i < hi ==> seq[i] == old(seq)[i],
        decreases hi,
    {
        hi -= 1;
        let a = comp_byte(seq[lo]);
        let b = comp_byte(seq[hi]);
        seq.set(lo, b);
        seq.set(hi, a);
        lo += 1;
    }
}

pub proof fn lemma_revcomp_involution(s: Seq<u8>, s1: Seq<u8>, s2: Seq<u8>)
    requires
        s1.len() == s.len(),
        s2.len() == s.len(),
        forall|i: int| 0 <= i < s.len() ==> is_canonical_iupac(s[i]),
        forall|i: int| 0 <= i < s.len() ==> s1[i] == comp_spec(s[s.len() - 1 - i]),
        forall|i: int| 0 <= i < s.len() ==> s2[i] == comp_spec(s1[s.len() - 1 - i]),
    ensures
        s2 =~= s,
{
    assert forall|i: int| 0 <= i < s.len() implies s2[i] == s[i] by {
        let j = s.len() - 1 - i;
        assert(0 <= j < s.len());
        assert(s1[j] == comp_spec(s[i]));
        lemma_comp_involution(s[i]);
    }
}

fn next_chunk_len(rem: usize) -> (m: usize)
    requires rem > 0,
    ensures
        1 <= m <= LINE_LEN,
        m <= rem,
        m == (if rem < LINE_LEN { rem } else { LINE_LEN }),
{
    if rem < LINE_LEN { rem } else { LINE_LEN }
}

fn next_line_end(input: &[u8], pos: usize) -> (end: usize)
    requires pos < input.len(),
    ensures
        pos < end <= input.len(),
{
    let len = input.len();
    let mut i = pos;
    while i < len
        invariant
            len == input.len(),
            pos <= i <= len,
        decreases len - i,
    {
        let b = input[i];
        if b == b'\n' {
            return i + 1;
        }
        if b == b'\r' {
            if i + 1 < len && input[i + 1] == b'\n' {
                return i + 2;
            }
            return i + 1;
        }
        i += 1;
    }
    len
}

} // verus!

fn flush_section<W: Write>(
    out: &mut W,
    header: Option<&[u8]>,
    seq: &mut Vec<u8>,
) -> io::Result<()> {
    if header.is_none() && seq.is_empty() {
        return Ok(());
    }
    if let Some(hdr) = header {
        out.write_all(hdr)?;
    }
    revcomp_in_place(seq);
    let mut pos = 0usize;
    let total = seq.len();
    while pos < total {
        let m = next_chunk_len(total - pos);
        out.write_all(&seq[pos..pos + m])?;
        out.write_all(b"\n")?;
        pos += m;
    }
    seq.clear();
    Ok(())
}

fn main() {
    let mut input = Vec::new();
    io::stdin().lock().read_to_end(&mut input).unwrap();

    let stdout = io::stdout();
    let mut out = BufWriter::with_capacity(65_536, stdout.lock());

    let mut header: Option<&[u8]> = None;
    let mut seq: Vec<u8> = Vec::with_capacity(input.len() / 2);

    let mut pos = 0usize;
    let len = input.len();
    while pos < len {
        let line_end = next_line_end(&input, pos);
        let line = &input[pos..line_end];
        if !line.is_empty() && line[0] == b'>' {
            flush_section(&mut out, header, &mut seq).unwrap();
            header = Some(line);
        } else {
            let mut trim_end = line.len();
            while trim_end > 0 && (line[trim_end - 1] == b'\r' || line[trim_end - 1] == b'\n') {
                trim_end -= 1;
            }
            seq.extend_from_slice(&line[..trim_end]);
        }
        pos = line_end;
    }
    flush_section(&mut out, header, &mut seq).unwrap();
    out.flush().unwrap();
}
