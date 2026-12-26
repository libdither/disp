#![forbid(unsafe_code)]

use std::io::{self, Write};

fn mandelbrot_pixel(cr: f64, ci: f64) -> bool {
    let mut zr = 0.0_f64;
    let mut zi = 0.0_f64;
    let mut tr = 0.0_f64;
    let mut ti = 0.0_f64;
    for _ in 0..50 {
        zi = (zr + zr) * zi + ci;
        zr = tr - ti + cr;
        tr = zr * zr;
        ti = zi * zi;
        if tr + ti > 4.0 {
            return false;
        }
    }
    tr + ti <= 4.0
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(200);

    let inv_n = 2.0_f64 / (n as f64);
    let cr_table: Vec<f64> = (0..n).map(|x| (x as f64) * inv_n - 1.5).collect();
    let row_bytes = (n + 7) / 8;

    let header = format!("P4\n{n} {n}\n");
    let mut buf = Vec::with_capacity(header.len() + n * row_bytes);
    buf.extend_from_slice(header.as_bytes());

    for y in 0..n {
        let ci = (y as f64) * inv_n - 1.0;
        for chunk in cr_table.chunks(8) {
            let mut byte = 0u8;
            for &cr in chunk {
                byte = (byte << 1) | u8::from(mandelbrot_pixel(cr, ci));
            }
            if chunk.len() < 8 {
                byte <<= 8 - chunk.len();
            }
            buf.push(byte);
        }
    }

    let mut out = io::stdout().lock();
    out.write_all(&buf).unwrap();
}
