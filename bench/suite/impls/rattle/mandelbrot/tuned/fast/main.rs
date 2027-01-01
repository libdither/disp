use std::io::{self, BufWriter, Write};

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(200);

    let inv_n = 2.0_f64 / (n as f64);
    let row_bytes = (n + 7) / 8;
    let mut row = vec![0u8; row_bytes];

    let stdout = io::stdout();
    let mut out = BufWriter::new(stdout.lock());
    writeln!(out, "P4\n{} {}", n, n).unwrap();

    for y in 0..n {
        let ci = (y as f64) * inv_n - 1.0;
        let mut byte: u8 = 0;
        let mut bit_num: u32 = 0;
        let mut col_idx: usize = 0;

        for x in 0..n {
            let cr = (x as f64) * inv_n - 1.5;
            let mut zr = 0.0_f64;
            let mut zi = 0.0_f64;
            let mut tr = 0.0_f64;
            let mut ti = 0.0_f64;

            // Points strictly inside the main cardioid or the period-two bulb cannot escape.
            let q = (cr - 0.25) * (cr - 0.25) + ci * ci;
            let inside = q * (q + cr - 0.25) < 0.25 * ci * ci - 1e-14
                || (cr + 1.0) * (cr + 1.0) + ci * ci < 0.0625 - 1e-14;
            if !inside {
                for _ in 0..50 {
                    zi = (zr + zr) * zi + ci;
                    zr = tr - ti + cr;
                    tr = zr * zr;
                    ti = zi * zi;
                    if tr + ti > 4.0 {
                        break;
                    }
                }
            }
            byte <<= 1;
            if tr + ti <= 4.0 {
                byte |= 1;
            }
            bit_num += 1;

            if bit_num == 8 {
                row[col_idx] = byte;
                col_idx += 1;
                byte = 0;
                bit_num = 0;
            }
        }

        if bit_num > 0 {
            row[col_idx] = byte << (8 - bit_num);
        }
        out.write_all(&row).unwrap();
    }

    out.flush().unwrap();
}
