fn sort_by(order: &[usize], out: &mut [usize], rank: &[usize], shift: usize, classes: usize) {
    let mut counts = vec![0; classes + 1];
    for &i in order {
        counts[rank[i + shift]] += 1;
    }
    let mut start = 0;
    for count in &mut counts {
        let size = *count;
        *count = start;
        start += size;
    }
    for &i in order {
        let key = rank[i + shift];
        out[counts[key]] = i;
        counts[key] += 1;
    }
}

fn main() {
    let n: usize = std::env::args().nth(1).map_or(256, |s| s.parse().unwrap());
    let mut text = vec![0; 2 * n + 1];
    let mut state = 42u32;
    for c in &mut text[..n] {
        state = state.wrapping_mul(1664525).wrapping_add(1013904223);
        *c = 1 + (state >> 30) as usize;
    }

    let mut rank = text.clone();
    let mut sa: Vec<_> = (0..n).collect();
    let mut tmp = vec![0; n];
    let (mut span, mut classes) = (1, 4);
    loop {
        sort_by(&sa, &mut tmp, &rank, span, classes);
        sort_by(&tmp, &mut sa, &rank, 0, classes);
        let mut next = vec![0; text.len()];
        classes = 0;
        let mut previous = None;
        for &i in &sa {
            let key = (rank[i], rank[i + span]);
            if previous != Some(key) {
                classes += 1;
                previous = Some(key);
            }
            next[i] = classes;
        }
        rank = next;
        if classes == n {
            break;
        }
        span *= 2;
    }

    let mut lcp = vec![0; n];
    let mut k = 0;
    for i in 0..n {
        let r = rank[i] - 1;
        if r == 0 {
            k = 0;
            continue;
        }
        let j = sa[r - 1];
        while text[i + k] == text[j + k] {
            k += 1;
        }
        lcp[r] = k;
        k = k.saturating_sub(1);
    }

    let (mut hash, mut total, mut longest) = (0u64, 0, 0);
    for (r, &i) in sa.iter().enumerate() {
        let k = lcp[r];
        assert_eq!(rank[i], r + 1);
        if r == 0 {
            assert_eq!(k, 0);
        } else {
            let j = sa[r - 1];
            assert!((text[j], rank[j + 1]) < (text[i], rank[i + 1]));
            assert!(j + k <= n && i + k <= n && text[j + k] < text[i + k]);
        }
        hash = (257 * hash + i as u64 + 1) % 1000000007;
        total += k;
        longest = longest.max(k);
    }
    println!("{} {} {}", hash, total, longest);
}
