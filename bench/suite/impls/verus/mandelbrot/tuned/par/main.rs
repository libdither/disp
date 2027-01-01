#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;

use std::io::{self, BufWriter, Write};
use std::thread;

fn render_row(y: usize, n: usize, inv_n: f64, cr_vals: &[f64], row: &mut [u8]) {
    let ci = (y as f64) * inv_n - 1.0;
    let full_bytes = n / 8;

    for col in 0..full_bytes {
        let base = col * 8;
        let mut zr = [0.0_f64; 8];
        let mut zi = [0.0_f64; 8];
        let mut tr = [0.0_f64; 8];
        let mut ti = [0.0_f64; 8];
        let cr = [
            cr_vals[base],
            cr_vals[base + 1],
            cr_vals[base + 2],
            cr_vals[base + 3],
            cr_vals[base + 4],
            cr_vals[base + 5],
            cr_vals[base + 6],
            cr_vals[base + 7],
        ];
        for _ in 0..10 {
            for _ in 0..5 {
                for k in 0..8 {
                    zi[k] = (zr[k] + zr[k]) * zi[k] + ci;
                    zr[k] = tr[k] - ti[k] + cr[k];
                    tr[k] = zr[k] * zr[k];
                    ti[k] = zi[k] * zi[k];
                }
            }
            if tr[0] + ti[0] > 4.0
                && tr[1] + ti[1] > 4.0
                && tr[2] + ti[2] > 4.0
                && tr[3] + ti[3] > 4.0
                && tr[4] + ti[4] > 4.0
                && tr[5] + ti[5] > 4.0
                && tr[6] + ti[6] > 4.0
                && tr[7] + ti[7] > 4.0
            {
                break;
            }
        }
        let mut byte = 0u8;
        for k in 0..8 {
            byte <<= 1;
            if tr[k] + ti[k] <= 4.0 {
                byte |= 1;
            }
        }
        row[col] = byte;
    }

    let rem = n - full_bytes * 8;
    if rem > 0 {
        let base = full_bytes * 8;
        let mut byte = 0u8;
        for k in 0..rem {
            let cr = cr_vals[base + k];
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
                    break;
                }
            }
            byte <<= 1;
            if tr + ti <= 4.0 {
                byte |= 1;
            }
        }
        row[full_bytes] = byte << (8 - rem);
    }
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(200);

    let inv_n = 2.0_f64 / (n as f64);
    let row_bytes = (n + 7) / 8;
    let cr_vals: Vec<f64> = (0..n).map(|x| (x as f64) * inv_n - 1.5).collect();
    let mut img = vec![0u8; n * row_bytes];

    let n_threads = thread::available_parallelism()
        .map(|p| p.get())
        .unwrap_or(1)
        .min(8)
        .max(1);

    if n > 0 && row_bytes > 0 {
        let rows_per = (n + n_threads - 1) / n_threads;
        thread::scope(|s| {
            let cr_ref = &cr_vals;
            for (chunk_idx, chunk) in img.chunks_mut(rows_per * row_bytes).enumerate() {
                let y_start = chunk_idx * rows_per;
                s.spawn(move || {
                    for (dy, row) in chunk.chunks_mut(row_bytes).enumerate() {
                        render_row(y_start + dy, n, inv_n, cr_ref, row);
                    }
                });
            }
        });
    }

    let stdout = io::stdout();
    let mut out = BufWriter::with_capacity(262_144, stdout.lock());
    writeln!(out, "P4\n{} {}", n, n).unwrap();
    out.write_all(&img).unwrap();
    out.flush().unwrap();
}
