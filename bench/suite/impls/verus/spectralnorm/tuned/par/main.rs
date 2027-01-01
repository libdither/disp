#![forbid(unsafe_code)]
#[allow(unused_imports)]
use vstd::prelude::*;

use std::sync::{Barrier, Mutex, RwLock};
use std::thread;

#[inline(always)]
fn eval_a_4(i: usize, j: usize) -> [f64; 4] {
    let s0 = (i + j) as f64;
    let s1 = s0 + 1.0;
    let s2 = s0 + 2.0;
    let s3 = s0 + 3.0;
    let fi = (i + 1) as f64;
    [
        1.0 / (s0 * (s0 + 1.0) * 0.5 + fi),
        1.0 / (s1 * (s1 + 1.0) * 0.5 + fi),
        1.0 / (s2 * (s2 + 1.0) * 0.5 + fi),
        1.0 / (s3 * (s3 + 1.0) * 0.5 + fi),
    ]
}

#[inline(always)]
fn eval_at_4(i: usize, j: usize) -> [f64; 4] {
    let s0 = (i + j) as f64;
    let s1 = s0 + 1.0;
    let s2 = s0 + 2.0;
    let s3 = s0 + 3.0;
    let fj = (j + 1) as f64;
    [
        1.0 / (s0 * (s0 + 1.0) * 0.5 + fj),
        1.0 / (s1 * (s1 + 1.0) * 0.5 + (fj + 1.0)),
        1.0 / (s2 * (s2 + 1.0) * 0.5 + (fj + 2.0)),
        1.0 / (s3 * (s3 + 1.0) * 0.5 + (fj + 3.0)),
    ]
}

fn mul_av_rows(u: &[f64], out: &mut [f64], row_start: usize) {
    let n = u.len();
    for (dr, slot) in out.iter_mut().enumerate() {
        let i = row_start + dr;
        let mut acc = [0.0_f64; 4];
        let mut j = 0usize;
        while j + 4 <= n {
            let a = eval_a_4(i, j);
            acc[0] += a[0] * u[j];
            acc[1] += a[1] * u[j + 1];
            acc[2] += a[2] * u[j + 2];
            acc[3] += a[3] * u[j + 3];
            j += 4;
        }
        let mut sum = (acc[0] + acc[1]) + (acc[2] + acc[3]);
        while j < n {
            let s = (i + j) as f64;
            sum += (1.0 / (s * (s + 1.0) * 0.5 + (i + 1) as f64)) * u[j];
            j += 1;
        }
        *slot = sum;
    }
}

fn mul_atv_rows(u: &[f64], out: &mut [f64], row_start: usize) {
    let n = u.len();
    for (dr, slot) in out.iter_mut().enumerate() {
        let i = row_start + dr;
        let mut acc = [0.0_f64; 4];
        let mut j = 0usize;
        while j + 4 <= n {
            let a = eval_at_4(i, j);
            acc[0] += a[0] * u[j];
            acc[1] += a[1] * u[j + 1];
            acc[2] += a[2] * u[j + 2];
            acc[3] += a[3] * u[j + 3];
            j += 4;
        }
        let mut sum = (acc[0] + acc[1]) + (acc[2] + acc[3]);
        while j < n {
            let s = (i + j) as f64;
            sum += (1.0 / (s * (s + 1.0) * 0.5 + (j + 1) as f64)) * u[j];
            j += 1;
        }
        *slot = sum;
    }
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(100);

    let n_threads = if n < 512 {
        1
    } else {
        thread::available_parallelism()
            .map(|p| p.get())
            .unwrap_or(1)
            .min(4)
            .max(1)
    };

    if n_threads <= 1 {
        let mut u = vec![1.0_f64; n];
        let mut v = vec![0.0_f64; n];
        let mut tmp = vec![0.0_f64; n];
        for _ in 0..10 {
            mul_av_rows(&u, &mut tmp, 0);
            mul_atv_rows(&tmp, &mut v, 0);
            mul_av_rows(&v, &mut tmp, 0);
            mul_atv_rows(&tmp, &mut u, 0);
        }
        let mut v_bv = 0.0_f64;
        let mut vv = 0.0_f64;
        for i in 0..n {
            v_bv += u[i] * v[i];
            vv += v[i] * v[i];
        }
        println!("{:.9}", (v_bv / vv).sqrt());
        return;
    }

    let u_lock = RwLock::new(vec![1.0_f64; n]);
    let v_lock = RwLock::new(vec![0.0_f64; n]);
    let tmp_lock = RwLock::new(vec![0.0_f64; n]);
    let scratch = Mutex::new(vec![0.0_f64; n]);
    let barrier = Barrier::new(n_threads);
    let chunk = (n + n_threads - 1) / n_threads;

    thread::scope(|s| {
        for tid in 0..n_threads {
            let start = (tid * chunk).min(n);
            let end = (start + chunk).min(n);
            let u_ref = &u_lock;
            let v_ref = &v_lock;
            let tmp_ref = &tmp_lock;
            let scr_ref = &scratch;
            let bar_ref = &barrier;
            s.spawn(move || {
                let mut local = vec![0.0_f64; end - start];
                for _ in 0..10 {
                    {
                        let u_g = u_ref.read().unwrap();
                        mul_av_rows(&u_g, &mut local, start);
                    }
                    scr_ref.lock().unwrap()[start..end].copy_from_slice(&local);
                    bar_ref.wait();
                    if tid == 0 {
                        std::mem::swap(&mut *tmp_ref.write().unwrap(), &mut *scr_ref.lock().unwrap());
                    }
                    bar_ref.wait();

                    {
                        let t_g = tmp_ref.read().unwrap();
                        mul_atv_rows(&t_g, &mut local, start);
                    }
                    scr_ref.lock().unwrap()[start..end].copy_from_slice(&local);
                    bar_ref.wait();
                    if tid == 0 {
                        std::mem::swap(&mut *v_ref.write().unwrap(), &mut *scr_ref.lock().unwrap());
                    }
                    bar_ref.wait();

                    {
                        let v_g = v_ref.read().unwrap();
                        mul_av_rows(&v_g, &mut local, start);
                    }
                    scr_ref.lock().unwrap()[start..end].copy_from_slice(&local);
                    bar_ref.wait();
                    if tid == 0 {
                        std::mem::swap(&mut *tmp_ref.write().unwrap(), &mut *scr_ref.lock().unwrap());
                    }
                    bar_ref.wait();

                    {
                        let t_g = tmp_ref.read().unwrap();
                        mul_atv_rows(&t_g, &mut local, start);
                    }
                    scr_ref.lock().unwrap()[start..end].copy_from_slice(&local);
                    bar_ref.wait();
                    if tid == 0 {
                        std::mem::swap(&mut *u_ref.write().unwrap(), &mut *scr_ref.lock().unwrap());
                    }
                    bar_ref.wait();
                }
            });
        }
    });

    let u = u_lock.into_inner().unwrap();
    let v = v_lock.into_inner().unwrap();
    let mut v_bv = 0.0_f64;
    let mut vv = 0.0_f64;
    for i in 0..n {
        v_bv += u[i] * v[i];
        vv += v[i] * v[i];
    }

    println!("{:.9}", (v_bv / vv).sqrt());
}
