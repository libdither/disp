use std::io::{self, BufWriter, Read, Write};

const LINE_LEN: usize = 60;

fn build_comp_table() -> [u8; 256] {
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

fn main() {
    let mut data = Vec::new();
    io::stdin().read_to_end(&mut data).unwrap();
    let map = build_comp_table();
    let mut seq = Vec::new();
    let mut out = BufWriter::new(io::stdout());
    let mut i = 0;
    loop {
        if i == data.len() || data[i] == b'>' {
            seq.reverse();
            for part in seq.chunks(LINE_LEN) {
                out.write_all(part).unwrap();
                out.write_all(b"\n").unwrap();
            }
            seq.clear();
            if i == data.len() {
                break;
            }
        }
        let start = i;
        while i < data.len() && data[i] != 10 && data[i] != 13 {
            if data[start] != b'>' {
                seq.push(map[data[i] as usize]);
            }
            i += 1;
        }
        if i < data.len() {
            i += 1;
            if data[i - 1] == 13 && i < data.len() && data[i] == 10 {
                i += 1;
            }
        }
        if data[start] == b'>' {
            out.write_all(&data[start..i]).unwrap();
        }
    }
    out.flush().unwrap();
}
