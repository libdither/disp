fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(7);

    if n <= 1 {
        println!("0\nPfannkuchen({}) = 0", n);
        return;
    }
    let mut perm1: Vec<usize> = (0..n).collect();
    let mut perm = vec![0usize; n];
    let mut count = vec![0usize; n];
    let mut max_flips: i64 = 0;
    let mut checksum: i64 = 0;
    let mut perm_count: u64 = 0;
    let mut r = n;

    loop {
        while r != 1 {
            count[r - 1] = r;
            r -= 1;
        }

        let mut k = perm1[0];
        let mut flips = 0i64;
        if k != 0 {
            perm.copy_from_slice(&perm1);
            loop {
                flips += 1;
                let next = perm[k];
                if next == 0 {
                    break;
                }
                perm[k] = k;
                let mut lo = 1;
                let mut hi = k - 1;
                while lo < hi {
                    perm.swap(lo, hi);
                    lo += 1;
                    hi -= 1;
                }
                k = next;
            }
        }
        if flips > max_flips {
            max_flips = flips;
        }
        if (perm_count & 1) == 0 {
            checksum += flips;
        } else {
            checksum -= flips;
        }
        perm_count += 1;

        loop {
            if r == n {
                println!("{}\nPfannkuchen({}) = {}", checksum, n, max_flips);
                return;
            }
            let perm0 = perm1[0];
            let mut i = 0;
            while i < r {
                perm1[i] = perm1[i + 1];
                i += 1;
            }
            perm1[r] = perm0;
            count[r] -= 1;
            if count[r] > 0 {
                break;
            }
            r += 1;
        }
    }
}
