#![forbid(unsafe_code)]

use vstd::prelude::*;

verus! {

fn reverse_prefix(perm: &mut Vec<usize>, k: usize)
    requires k < old(perm).len(),
    ensures
        final(perm).len() == old(perm).len(),
        forall|i: int| 0 <= i <= k ==> final(perm)[i] == old(perm)[k - i],
        forall|i: int| k < i < final(perm).len() ==> final(perm)[i] == old(perm)[i],
{
    let mut lo: usize = 0;
    let mut hi: usize = k;
    while lo < hi
        invariant
            perm.len() == old(perm).len(),
            k < perm.len(),
            lo <= k,
            hi <= k,
            lo + hi == k,
            forall|i: int| 0 <= i < lo ==> perm[i] == old(perm)[k - i],
            forall|i: int| hi < i <= k ==> perm[i] == old(perm)[k - i],
            forall|i: int| lo <= i <= hi ==> perm[i] == old(perm)[i],
            forall|i: int| k < i < perm.len() ==> perm[i] == old(perm)[i],
        decreases hi,
    {
        let a = perm[lo];
        let b = perm[hi];
        perm.set(lo, b);
        perm.set(hi, a);
        lo += 1;
        hi -= 1;
    }
}

} // verus!

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(7);

    if n <= 1 {
        println!("0\nPfannkuchen({}) = 0", n);
        return;
    }

    let mut perm1: Vec<usize> = (0..n).collect();
    let mut perm: Vec<usize> = vec![0; n];
    let mut count: Vec<usize> = vec![0; n];

    let mut max_flips: i64 = 0;
    let mut checksum: i64 = 0;
    let mut perm_count: u64 = 0;
    let mut r = n;

    loop {
        while r != 1 {
            count[r - 1] = r;
            r -= 1;
        }

        perm.copy_from_slice(&perm1);

        let mut flips: i64 = 0;
        let mut k = perm[0];
        while k != 0 {
            reverse_prefix(&mut perm, k);
            flips += 1;
            k = perm[0];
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
