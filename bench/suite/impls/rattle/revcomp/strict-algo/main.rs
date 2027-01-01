use std::io::{self, BufWriter, Read, Write};

const LINE_LEN: usize = 60;

const fn build_comp_table() -> [u8; 256] {
    let mut table = [0u8; 256];
    let mut i = 0usize;
    while i < 256 {
        table[i] = i as u8;
        i += 1;
    }
    let from = b"ABCDGHKMNRSTUVWYabcdghkmnrstuvwy";
    let to = b"TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR";
    let mut j = 0usize;
    while j < from.len() {
        table[from[j] as usize] = to[j];
        j += 1;
    }
    table
}

const COMP: [u8; 256] = build_comp_table();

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
    let mut lo = 0usize;
    let mut hi = seq.len();
    while lo < hi {
        hi -= 1;
        let a = COMP[seq[lo] as usize];
        let b = COMP[seq[hi] as usize];
        seq[lo] = b;
        seq[hi] = a;
        lo += 1;
    }
    for chunk in seq.chunks(LINE_LEN) {
        out.write_all(chunk)?;
        out.write_all(b"\n")?;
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
        let mut end = pos;
        while end < len && input[end] != b'\n' && input[end] != b'\r' {
            end += 1;
        }
        let mut line_end = (end + 1).min(len);
        if line_end < len && input[end] == b'\r' && input[line_end] == b'\n' {
            line_end += 1;
        }
        let line = &input[pos..line_end];
        if !line.is_empty() && line[0] == b'>' {
            flush_section(&mut out, header, &mut seq).unwrap();
            header = Some(line);
        } else {
            seq.extend_from_slice(&input[pos..end]);
        }
        pos = line_end;
    }
    flush_section(&mut out, header, &mut seq).unwrap();
    out.flush().unwrap();
}
