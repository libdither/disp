use std::io::{self, BufWriter, Write};

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(200);

    let step = 2.0 / n as f64;
    let mut out = BufWriter::new(io::stdout());
    writeln!(out, "P4\n{} {}", n, n).unwrap();
    for y in 0..n {
        let mut row = vec![0u8; (n + 7) / 8];
        let b = y as f64 * step - 1.0;
        for x in 0..n {
            let a = x as f64 * step - 1.5;
            let (mut r, mut i) = (a, b);
            let mut bit = 128u8 >> (x % 8);
            for _ in 0..50 {
                if r * r + i * i > 4.0 {
                    bit = 0;
                    break;
                }
                let next = r * r - i * i + a;
                i = (r + r) * i + b;
                r = next;
            }
            row[x / 8] |= bit;
        }
        out.write_all(&row).unwrap();
    }
    out.flush().unwrap();
}
