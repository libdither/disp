use std::io::{self, BufWriter, Read, Write};

const VARIANTS: [&str; 9] = [
    "agggtaaa|tttaccct",
    "[cgt]gggtaaa|tttaccc[acg]",
    "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct",
    "agg[act]taaa|ttta[agt]cct",
    "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct",
    "agggta[cgt]a|t[acg]taccct",
    "agggtaa[cgt]|[acg]ttaccct",
];

const fn pack3(bases: [u32; 8]) -> u32 {
    let mut acc = 0u32;
    let mut i = 0usize;
    while i < 8 {
        acc = (acc << 3) | bases[i];
        i += 1;
    }
    acc
}

const WIN_MASK: u32 = (1u32 << 24) - 1;
const LO12_MASK: u32 = (1u32 << 12) - 1;
const FWD_STEM: u32 = pack3([1, 3, 3, 3, 4, 1, 1, 1]);
const REV_STEM: u32 = pack3([4, 4, 4, 1, 2, 2, 2, 4]);

const M_P0: u32 = WIN_MASK & !(7u32 << 21);
const M_P1: u32 = WIN_MASK & !(7u32 << 18);
const M_P2: u32 = WIN_MASK & !(7u32 << 15);
const M_P3: u32 = WIN_MASK & !(7u32 << 12);
const M_P4: u32 = WIN_MASK & !(7u32 << 9);
const M_P5: u32 = WIN_MASK & !(7u32 << 6);
const M_P6: u32 = WIN_MASK & !(7u32 << 3);
const M_P7: u32 = WIN_MASK & !7u32;

const fn build_base_lut() -> [u8; 256] {
    let mut lut = [0u8; 256];
    lut[b'a' as usize] = 1;
    lut[b'A' as usize] = 1;
    lut[b'c' as usize] = 2;
    lut[b'C' as usize] = 2;
    lut[b'g' as usize] = 3;
    lut[b'G' as usize] = 3;
    lut[b't' as usize] = 4;
    lut[b'T' as usize] = 4;
    lut
}

const BASE_LUT: [u8; 256] = build_base_lut();

fn strip_headers_and_newlines(input: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(input.len());
    let mut i = 0usize;
    let n = input.len();
    while i < n {
        let b = input[i];
        if b == b'>' {
            let mut j = i + 1;
            while j < n && input[j] != b'\n' {
                j += 1;
            }
            if j < n {
                i = j + 1;
                continue;
            }
            out.push(b);
            i += 1;
        } else if b == b'\n' {
            i += 1;
        } else {
            out.push(b);
            i += 1;
        }
    }
    out
}

#[inline]
fn record_hit(counts: &mut [u64; 9], last_end: &mut [usize; 9], variant: usize, end: usize) {
    if end - 8 >= last_end[variant] {
        counts[variant] += 1;
        last_end[variant] = end;
    }
}

fn count_variants(seq: &[u8]) -> [u64; 9] {
    let mut counts = [0u64; 9];
    let mut last_end = [0usize; 9];
    let mut win: u32 = 0;
    let mut ok: usize = 0;

    for (i, &b) in seq.iter().enumerate() {
        let bid = BASE_LUT[b as usize] as u32;
        if bid == 0 {
            win = 0;
            ok = 0;
            continue;
        }
        win = ((win << 3) | bid) & WIN_MASK;
        ok += 1;
        if ok < 8 {
            continue;
        }
        let end = i + 1;
        let df = win ^ FWD_STEM;
        if (df & LO12_MASK) == 0 || (df >> 12) == 0 {
            let v = if df == 0 {
                Some(0)
            } else if (df & M_P0) == 0 {
                Some(1)
            } else if (df & M_P1) == 0 {
                Some(2)
            } else if (df & M_P2) == 0 {
                Some(3)
            } else if (df & M_P3) == 0 {
                Some(4)
            } else if (df & M_P4) == 0 {
                Some(5)
            } else if (df & M_P5) == 0 {
                Some(6)
            } else if (df & M_P6) == 0 {
                Some(7)
            } else if (df & M_P7) == 0 {
                Some(8)
            } else {
                None
            };
            if let Some(idx) = v {
                record_hit(&mut counts, &mut last_end, idx, end);
            }
        }
        let dr = win ^ REV_STEM;
        if (dr & LO12_MASK) == 0 || (dr >> 12) == 0 {
            let v = if dr == 0 {
                Some(0)
            } else if (dr & M_P7) == 0 {
                Some(1)
            } else if (dr & M_P6) == 0 {
                Some(2)
            } else if (dr & M_P5) == 0 {
                Some(3)
            } else if (dr & M_P4) == 0 {
                Some(4)
            } else if (dr & M_P3) == 0 {
                Some(5)
            } else if (dr & M_P2) == 0 {
                Some(6)
            } else if (dr & M_P1) == 0 {
                Some(7)
            } else if (dr & M_P0) == 0 {
                Some(8)
            } else {
                None
            };
            if let Some(idx) = v {
                record_hit(&mut counts, &mut last_end, idx, end);
            }
        }
    }
    counts
}

fn sub1(src: &[u8], dst: &mut Vec<u8>) {
    dst.clear();
    let n = src.len();
    let mut i = 0usize;
    while i < n {
        if src[i] == b't'
            && i + 4 <= n
            && src[i + 1] == b'H'
            && src[i + 2] == b'a'
            && (src[i + 3] == b'N' || src[i + 3] == b't')
        {
            dst.extend_from_slice(b"<4>");
            i += 4;
        } else {
            dst.push(src[i]);
            i += 1;
        }
    }
}

fn sub2(src: &[u8], dst: &mut Vec<u8>) {
    dst.clear();
    let n = src.len();
    let mut i = 0usize;
    while i < n {
        let c0 = src[i];
        let matched = i + 3 <= n
            && match c0 {
                b'a' => src[i + 1] == b'N' && src[i + 2] == b'D',
                b'c' => src[i + 1] == b'a' && src[i + 2] == b'N',
                b'H' => src[i + 1] == b'a' && (src[i + 2] == b'D' || src[i + 2] == b'S'),
                b'W' => src[i + 1] == b'a' && src[i + 2] == b'S',
                _ => false,
            };
        if matched {
            dst.extend_from_slice(b"<3>");
            i += 3;
        } else {
            dst.push(c0);
            i += 1;
        }
    }
}

fn sub3(src: &[u8], dst: &mut Vec<u8>) {
    dst.clear();
    let n = src.len();
    let mut i = 0usize;
    while i < n {
        let c0 = src[i];
        let matched = i + 2 <= n
            && ((c0 == b'a' && (src[i + 1] == b'N' || src[i + 1] == b'S' || src[i + 1] == b't'))
                || (c0 == b'B' && src[i + 1] == b'Y'));
        if matched {
            dst.extend_from_slice(b"<2>");
            i += 2;
        } else {
            dst.push(c0);
            i += 1;
        }
    }
}

fn sub4(src: &[u8], dst: &mut Vec<u8>) {
    dst.clear();
    let n = src.len();
    let mut i = 0usize;
    while i < n {
        if src[i] == b'<' {
            let mut j = i + 1;
            while j < n && src[j] != b'>' {
                j += 1;
            }
            if j < n {
                dst.push(b'|');
                i = j + 1;
            } else {
                dst.extend_from_slice(&src[i..]);
                break;
            }
        } else {
            dst.push(src[i]);
            i += 1;
        }
    }
}

fn sub5(src: &[u8], dst: &mut Vec<u8>) {
    dst.clear();
    let n = src.len();
    let mut i = 0usize;
    while i < n {
        if src[i] == b'|' && i + 1 < n && src[i + 1] != b'|' {
            let mut j = i + 2;
            while j < n && src[j] != b'|' {
                j += 1;
            }
            if j < n {
                dst.push(b'-');
                i = j + 1;
            } else {
                dst.extend_from_slice(&src[i..]);
                break;
            }
        } else {
            dst.push(src[i]);
            i += 1;
        }
    }
}

fn main() {
    let mut input = Vec::new();
    io::stdin().lock().read_to_end(&mut input).unwrap();
    let ilen = input.len();

    let mut buf_a = strip_headers_and_newlines(&input);
    let clen = buf_a.len();
    drop(input);

    let counts = count_variants(&buf_a);

    let mut buf_b = Vec::with_capacity(clen + clen / 4 + 64);
    sub1(&buf_a, &mut buf_b);
    sub2(&buf_b, &mut buf_a);
    sub3(&buf_a, &mut buf_b);
    sub4(&buf_b, &mut buf_a);
    sub5(&buf_a, &mut buf_b);
    let flen = buf_b.len();

    let stdout = io::stdout();
    let mut out = BufWriter::new(stdout.lock());
    for i in 0..9 {
        writeln!(out, "{} {}", VARIANTS[i], counts[i]).unwrap();
    }
    writeln!(out, "\n{}\n{}\n{}", ilen, clen, flen).unwrap();
    out.flush().unwrap();
}
