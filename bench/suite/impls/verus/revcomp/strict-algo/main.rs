#![forbid(unsafe_code)]

use std::io::{self, BufWriter, Read, Write};
use vstd::prelude::*;

const LINE_LEN: usize = 60;

verus! {

#[inline]
fn comp_byte(b: u8) -> (c: u8) {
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
    ensures final(seq).len() == old(seq).len(),
{
    let mut lo: usize = 0;
    let mut hi: usize = seq.len();
    while lo < hi
        invariant
            seq.len() == old(seq).len(),
            lo <= seq.len(),
            hi <= seq.len(),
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
    for chunk in seq.chunks(LINE_LEN) {
        out.write_all(chunk)?;
        out.write_all(b"\n")?;
    }
    seq.clear();
    Ok(())
}

fn next_line_end(input: &[u8], pos: usize) -> usize {
    let len = input.len();
    let mut i = pos;
    while i < len {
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
