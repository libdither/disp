use std::io::{self, BufWriter, Write};

const LINE_LEN: usize = 60;
const IM: u32 = 139_968;
const IA: u32 = 3_877;
const IC: u32 = 29_573;

const ALU: &[u8] = concat!(
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG",
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT",
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG",
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
)
.as_bytes();

fn main() {
    let n = std::env::args()
        .nth(1)
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(1000);
    let mut out = BufWriter::new(io::stdout());
    let mut seed = 42u32;
    let mut section = |title: &str, size: usize, chars: &[u8], probs: &[f64]| {
        writeln!(out, ">{}", title).unwrap();
        for i in 0..size {
            let mut j = i % chars.len();
            if !probs.is_empty() {
                seed = (seed * IA + IC) % IM;
                let r = seed as f64 / IM as f64;
                j = 0;
                let mut p = probs[0];
                while p <= r && j + 1 < probs.len() {
                    j += 1;
                    p += probs[j];
                }
            }
            out.write_all(&[chars[j]]).unwrap();
            if (i + 1) % LINE_LEN == 0 || i + 1 == size {
                out.write_all(b"\n").unwrap();
            }
        }
    };
    section("ONE Homo sapiens alu", 2 * n, ALU, &[]);
    section(
        "TWO IUB ambiguity codes",
        3 * n,
        b"acgtBDHKMNRSVWY",
        &[
            0.27, 0.12, 0.12, 0.27, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02,
            0.02,
        ],
    );
    section(
        "THREE Homo sapiens frequency",
        5 * n,
        b"acgt",
        &[
            0.3029549426680,
            0.1979883004921,
            0.1975473066391,
            0.3015094502008,
        ],
    );
    out.flush().unwrap();
}
