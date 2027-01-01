#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;

use std::io::{self, Read, Write};

const LINE_LEN: usize = 60;

const fn build_comp() -> [u8; 256] {
    let mut t = [0u8; 256];
    let mut i = 0usize;
    while i < 256 {
        t[i] = i as u8;
        i += 1;
    }
    let from = b"ABCDGHKMNRSTUVWYabcdghkmnrstuvwy";
    let to = b"TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR";
    let mut j = 0usize;
    while j < from.len() {
        t[from[j] as usize] = to[j];
        j += 1;
    }
    t
}

const COMP: [u8; 256] = build_comp();

fn flush_section(out: &mut Vec<u8>, header: Option<&[u8]>, seq: &mut Vec<u8>) {
    if header.is_none() && seq.is_empty() {
        return;
    }
    if let Some(hdr) = header {
        out.extend_from_slice(hdr);
    }
    let n = seq.len();
    let mut rem = n;
    while rem > 0 {
        let m = rem.min(LINE_LEN);
        let start = rem - m;
        let base = out.len();
        out.resize(base + m + 1, 0);
        for k in 0..m {
            out[base + k] = COMP[seq[rem - 1 - k] as usize];
        }
        out[base + m] = b'\n';
        rem = start;
    }
    seq.clear();
}

fn main() {
    let mut input = Vec::new();
    io::stdin().lock().read_to_end(&mut input).unwrap();

    let mut out = Vec::with_capacity(input.len() + 256);
    let mut seq = Vec::with_capacity(input.len() / 2);
    let mut header: Option<&[u8]> = None;

    let mut pos = 0usize;
    let len = input.len();
    while pos < len {
        let mut end = pos;
        while end < len && input[end] != b'\n' && input[end] != b'\r' {
            end += 1;
        }
        let next = if end < len {
            if input[end] == b'\r' && end + 1 < len && input[end + 1] == b'\n' {
                end + 2
            } else {
                end + 1
            }
        } else {
            len
        };
        if input[pos] == b'>' {
            flush_section(&mut out, header, &mut seq);
            header = Some(&input[pos..next]);
        } else {
            seq.extend_from_slice(&input[pos..end]);
        }
        pos = next;
    }
    flush_section(&mut out, header, &mut seq);
    io::stdout().lock().write_all(&out).unwrap();
}
