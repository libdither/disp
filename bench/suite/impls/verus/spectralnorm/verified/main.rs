#![forbid(unsafe_code)]

use vstd::prelude::*;

verus! {

pub open spec fn tri(s: nat) -> nat {
    s * (s + 1) / 2
}

pub open spec fn cantor_denom_spec(i: nat, j: nat) -> nat {
    tri(i + j) + i + 1
}

proof fn lemma_tri_mono(s1: nat, s2: nat)
    requires s1 < s2,
    ensures tri(s1) + s1 + 1 <= tri(s2),
{
    assert(s1 * (s1 + 1) + 2 * (s1 + 1) == (s1 + 1) * (s1 + 2)) by(nonlinear_arith);
    assert((s1 + 1) * (s1 + 2) <= s2 * (s2 + 1)) by(nonlinear_arith)
        requires s1 + 1 <= s2;
}

pub proof fn lemma_cantor_injective(i1: nat, j1: nat, i2: nat, j2: nat)
    requires cantor_denom_spec(i1, j1) == cantor_denom_spec(i2, j2),
    ensures i1 == i2 && j1 == j2,
{
    let s1 = i1 + j1;
    let s2 = i2 + j2;
    if s1 < s2 {
        lemma_tri_mono(s1, s2);
        assert(cantor_denom_spec(i1, j1) <= tri(s1) + s1 + 1);
        assert(tri(s2) + i2 + 1 > tri(s2));
        assert(false);
    } else if s2 < s1 {
        lemma_tri_mono(s2, s1);
        assert(cantor_denom_spec(i2, j2) <= tri(s2) + s2 + 1);
        assert(tri(s1) + i1 + 1 > tri(s1));
        assert(false);
    } else {
        assert(tri(s1) == tri(s2));
        assert(i1 == i2);
        assert(j1 == j2);
    }
}

#[inline]
fn eval_a_denom(i: u64, j: u64) -> (d: u64)
    requires
        i < 1_000_000u64,
        j < 1_000_000u64,
    ensures
        d as nat == cantor_denom_spec(i as nat, j as nat),
        d >= 1,
{
    let s: u64 = i + j;
    assert(s * (s + 1) <= 4_000_000_000_000) by(nonlinear_arith)
        requires s < 2_000_000;
    let t: u64 = s * (s + 1u64) / 2u64;
    t + i + 1u64
}

fn build_unit_vec(n: usize) -> (u: Vec<f64>)
    requires n < 1_000_000usize,
    ensures u.len() == n,
{
    let mut u: Vec<f64> = Vec::with_capacity(n);
    let mut i: usize = 0;
    while i < n
        invariant
            i <= n,
            u.len() == i,
        decreases n - i,
    {
        u.push(1.0_f64);
        i += 1;
    }
    u
}

fn build_zero_vec(n: usize) -> (v: Vec<f64>)
    requires n < 1_000_000usize,
    ensures v.len() == n,
{
    let mut v: Vec<f64> = Vec::with_capacity(n);
    let mut i: usize = 0;
    while i < n
        invariant
            i <= n,
            v.len() == i,
        decreases n - i,
    {
        v.push(0.0_f64);
        i += 1;
    }
    v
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

    let mut u = build_unit_vec(n);
    let mut v = build_zero_vec(n);
    let mut tmp = build_zero_vec(n);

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
