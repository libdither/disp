fn mul(u: &[f64], out: &mut [f64], transpose: bool) {
    for i in 0..u.len() {
        let mut sum = 0.0;
        for j in 0..u.len() {
            let s = i + j;
            let row = if transpose { j } else { i };
            sum += (1.0 / ((s * (s + 1) / 2 + row + 1) as f64)) * u[j];
        }
        out[i] = sum;
    }
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(100);

    let mut u = vec![1.0; n];
    let mut v = vec![0.0; n];
    let mut tmp = vec![0.0; n];

    for _ in 0..10 {
        mul(&u, &mut tmp, false);
        mul(&tmp, &mut v, true);
        mul(&v, &mut tmp, false);
        mul(&tmp, &mut u, true);
    }

    let mut uv = 0.0;
    let mut vv = 0.0;
    for i in 0..n {
        uv += u[i] * v[i];
        vv += v[i] * v[i];
    }

    println!("{:.9}", (uv / vv).sqrt());
}
