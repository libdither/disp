#[inline]
fn eval_a(i: usize, j: usize) -> f64 {
    let s = i + j;
    1.0 / ((s * (s + 1) / 2 + i + 1) as f64)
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
