#[inline]
fn eval_a(i: usize, j: usize) -> f64 {
    let s = i + j;
    1.0 / ((s * (s + 1) / 2 + i + 1) as f64)
}

fn mul(matrix: &[[f64; 4]], u: &[f64], out: &mut [f64]) {
    let n = u.len();
    for (block, rows) in out.chunks_mut(4).enumerate() {
        let mut sums = [0.0; 4];
        for j in 0..n {
            let a = matrix[block * n + j];
            sums[0] += a[0] * u[j];
            sums[1] += a[1] * u[j];
            sums[2] += a[2] * u[j];
            sums[3] += a[3] * u[j];
        }
        rows.copy_from_slice(&sums[..rows.len()]);
    }
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(100);

    let mut u = vec![1.0_f64; n];
    let mut v = vec![0.0_f64; n];
    let mut tmp = vec![0.0_f64; n];

    // Pack four rows together to share each input load across independent sums.
    let blocks = (n + 3) / 4;
    let mut a = Vec::with_capacity(blocks * n);
    let mut at = Vec::with_capacity(blocks * n);
    for block in 0..blocks {
        let i = 4 * block;
        for j in 0..n {
            a.push([
                eval_a(i, j),
                eval_a(i + 1, j),
                eval_a(i + 2, j),
                eval_a(i + 3, j),
            ]);
            at.push([
                eval_a(j, i),
                eval_a(j, i + 1),
                eval_a(j, i + 2),
                eval_a(j, i + 3),
            ]);
        }
    }
    for _ in 0..10 {
        mul(&a, &u, &mut tmp);
        mul(&at, &tmp, &mut v);
        mul(&a, &v, &mut tmp);
        mul(&at, &tmp, &mut u);
    }

    let mut v_bv = 0.0_f64;
    let mut vv = 0.0_f64;
    for i in 0..n {
        v_bv += u[i] * v[i];
        vv += v[i] * v[i];
    }

    println!("{:.9}", (v_bv / vv).sqrt());
}
