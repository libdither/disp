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

fn write_sequence<W: Write>(out: &mut W, seq: &[u8]) {
    let mut line = [b'\n'; LINE_LEN + 1];
    for part in seq.rchunks(LINE_LEN) {
        let n = part.len();
        for i in 0..n {
            line[i] = COMP[part[n - 1 - i] as usize];
        }
        line[n] = b'\n';
        out.write_all(&line[..n + 1]).unwrap();
    }
}

fn line_end(input: &[u8], mut i: usize) -> usize {
    // Eight bytes at a time. A possible byte below 14 needs a scalar check for CR or LF.
    while i + 8 <= input.len() {
        let word = u64::from_le_bytes(input[i..i + 8].try_into().unwrap());
        if word.wrapping_sub(0x0e0e0e0e0e0e0e0e) & !word & 0x8080808080808080 != 0 {
            break;
        }
        i += 8;
    }
    while i < input.len() && input[i] != 10 && input[i] != 13 {
        i += 1;
    }
    i
}

fn main() {
    let mut input = Vec::new();
    io::stdin().lock().read_to_end(&mut input).unwrap();
    let mut out = BufWriter::with_capacity(65536, io::stdout().lock());
    let mut seq = Vec::with_capacity(input.len() / 2);
    let mut pos = 0;
    while pos < input.len() {
        let end = line_end(&input, pos);
        let mut next = (end + 1).min(input.len());
        if next < input.len() && input[end] == 13 && input[next] == 10 {
            next += 1;
        }
        if input[pos] == b'>' {
            write_sequence(&mut out, &seq);
            seq.clear();
            out.write_all(&input[pos..next]).unwrap();
        } else {
            seq.extend_from_slice(&input[pos..end]);
        }
        pos = next;
    }
    write_sequence(&mut out, &seq);
    out.flush().unwrap();
}
