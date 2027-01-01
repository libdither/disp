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

const IUB: &[(u8, f64)] = &[
    (b'a', 0.27),
    (b'c', 0.12),
    (b'g', 0.12),
    (b't', 0.27),
    (b'B', 0.02),
    (b'D', 0.02),
    (b'H', 0.02),
    (b'K', 0.02),
    (b'M', 0.02),
    (b'N', 0.02),
    (b'R', 0.02),
    (b'S', 0.02),
    (b'V', 0.02),
    (b'W', 0.02),
    (b'Y', 0.02),
];

const HOMOSAPIENS: &[(u8, f64)] = &[
    (b'a', 0.3029549426680),
    (b'c', 0.1979883004921),
    (b'g', 0.1975473066391),
    (b't', 0.3015094502008),
];

fn lookup(probs: &[(u8, f64)]) -> Vec<u8> {
    let mut table = vec![probs[probs.len() - 1].0; IM as usize];
    let mut start = 0;
    let mut sum = 0.0;
    for &(ch, prob) in probs {
        sum += prob;
        let end = (sum * IM as f64).ceil() as usize;
        table[start..end.min(IM as usize)].fill(ch);
        start = end;
    }
    table
}
fn repeat_fasta<W: Write>(out: &mut W, header: &[u8], seq: &[u8], n: usize) -> io::Result<()> {
    out.write_all(header)?;
    let k = seq.len();
    let mut ext = Vec::with_capacity(k + LINE_LEN);
    ext.extend_from_slice(seq);
    ext.extend_from_slice(&seq[..LINE_LEN]);

    let mut pos = 0usize;
    let mut rem = n;
    while rem > 0 {
        let m = rem.min(LINE_LEN);
        out.write_all(&ext[pos..pos + m])?;
        out.write_all(b"\n")?;
        pos += m;
        if pos >= k {
            pos -= k;
        }
        rem -= m;
    }
    Ok(())
}

fn random_fasta<W: Write>(
    out: &mut W,
    header: &[u8],
    table: &[u8],
    n: usize,
    seed: &mut u32,
) -> io::Result<()> {
    out.write_all(header)?;
    let mut line = [0u8; LINE_LEN + 1];
    let mut rem = n;
    let mut s = *seed;

    while rem > 0 {
        let m = rem.min(LINE_LEN);
        for slot in &mut line[..m] {
            s = (s * IA + IC) % IM;

            *slot = table[s as usize];
        }
        line[m] = b'\n';
        out.write_all(&line[..m + 1])?;
        rem -= m;
    }
    *seed = s;
    Ok(())
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(1000);

    let iub_table = lookup(IUB);
    let hs_table = lookup(HOMOSAPIENS);

    let stdout = io::stdout();
    let mut out = BufWriter::with_capacity(65_536, stdout.lock());
    let mut seed: u32 = 42;

    repeat_fasta(&mut out, b">ONE Homo sapiens alu\n", ALU, 2 * n).unwrap();
    random_fasta(
        &mut out,
        b">TWO IUB ambiguity codes\n",
        &iub_table,
        3 * n,
        &mut seed,
    )
    .unwrap();
    random_fasta(
        &mut out,
        b">THREE Homo sapiens frequency\n",
        &hs_table,
        5 * n,
        &mut seed,
    )
    .unwrap();
    out.flush().unwrap();
}
