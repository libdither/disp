#![forbid(unsafe_code)]

use vstd::prelude::*;

verus! {

#[inline]
fn eval_a_denom(i: u64, j: u64) -> (d: u64)
    requires
        i < 1_000_000u64,
        j < 1_000_000u64,
    ensures d >= 1,
{
    let s = i + j;
    assert(s * (s + 1) <= 4_000_000_000_000) by(nonlinear_arith)
        requires s < 2_000_000;
    s * (s + 1u64) / 2u64 + i + 1u64
}

} // verus!

#[inline]
fn eval_a(i: usize, j: usize) -> f64 {
    1.0 / (eval_a_denom(i as u64, j as u64) as f64)
}

fn mul_av(u: &[f64], out: &mut [f64]) {
    let n = u.len();
    for i in 0..n {
        let mut sum = 0.0;
        for j in 0..n {
            sum += eval_a(i, j) * u[j];
        }
        out[i] = sum;
    }
}

fn mul_atv(u: &[f64], out: &mut [f64]) {
    let n = u.len();
    for i in 0..n {
        let mut sum = 0.0;
        for j in 0..n {
            sum += eval_a(j, i) * u[j];
        }
        out[i] = sum;
    }
}

fn mul_at_av(u: &[f64], out: &mut [f64], tmp: &mut [f64]) {
    mul_av(u, tmp);
    mul_atv(tmp, out);
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(100);

    let mut u = vec![1.0_f64; n];
    let mut v = vec![0.0_f64; n];
    let mut tmp = vec![0.0_f64; n];

    for _ in 0..10 {
        mul_at_av(&u, &mut v, &mut tmp);
        mul_at_av(&v, &mut u, &mut tmp);
    }

    let mut v_bv = 0.0_f64;
    let mut vv = 0.0_f64;
    for i in 0..n {
        v_bv += u[i] * v[i];
        vv += v[i] * v[i];
    }

    println!("{:.9}", (v_bv / vv).sqrt());
}
