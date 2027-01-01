fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(7);

    if n <= 1 {
        println!("0\nPfannkuchen({}) = 0", n);
        return;
    }

    let mut p: Vec<usize> = (0..n).collect();
    let mut counts: Vec<usize> = (1..=n).collect();
    let (mut sum, mut best, mut sign) = (0i64, 0i64, 1i64);
    loop {
        let mut q = p.clone();
        let mut flips = 0i64;
        while q[0] != 0 {
            let k = q[0] + 1;
            q[..k].reverse();
            flips += 1;
        }
        best = best.max(flips);
        sum += sign * flips;
        sign = -sign;
        let mut i = 1;
        loop {
            if i == n {
                println!("{}\nPfannkuchen({}) = {}", sum, n, best);
                return;
            }
            p[..=i].rotate_left(1);
            counts[i] -= 1;
            if counts[i] != 0 {
                break;
            }
            counts[i] = i + 1;
            i += 1;
        }
    }
}
