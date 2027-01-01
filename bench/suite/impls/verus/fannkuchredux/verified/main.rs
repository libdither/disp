#![forbid(unsafe_code)]

use vstd::prelude::*;

verus! {

pub open spec fn in_range(a: Seq<usize>, n: int) -> bool {
    a.len() == n && forall|i: int| 0 <= i < n ==> a[i] < n
}

pub open spec fn distinct(a: Seq<usize>) -> bool {
    forall|i: int, j: int| 0 <= i < j < a.len() ==> a[i] != a[j]
}

pub open spec fn is_perm(a: Seq<usize>, n: int) -> bool {
    in_range(a, n) && distinct(a)
}

pub open spec fn pow2(k: nat) -> nat
    decreases k,
{
    if k == 0 { 1nat } else { 2nat * pow2((k - 1) as nat) }
}

pub open spec fn fixed_mask_prefix(a: Seq<usize>, len: nat) -> nat
    recommends len <= a.len(),
    decreases len,
{
    if len <= 1 {
        0nat
    } else {
        fixed_mask_prefix(a, (len - 1) as nat)
            + (if a[(len - 1) as int] as int == (len - 1) as int {
                pow2((len - 1) as nat)
            } else {
                0nat
            })
    }
}

proof fn lemma_fixed_mask_bound(a: Seq<usize>, len: nat)
    requires len <= a.len(),
    ensures fixed_mask_prefix(a, len) < pow2(len),
    decreases len,
{
    if len == 0 {
        assert(pow2(0) == 1);
    } else if len == 1 {
        assert(pow2(0) == 1);
        assert(pow2(1) == 2);
    } else {
        lemma_fixed_mask_bound(a, (len - 1) as nat);
    }
}

proof fn lemma_fixed_mask_increases(old_a: Seq<usize>, new_a: Seq<usize>, k: nat, len: nat)
    requires
        1 <= k < len <= old_a.len(),
        new_a.len() == old_a.len(),
        old_a[k as int] as nat != k,
        new_a[k as int] as nat == k,
        forall|j: int| k < j < len ==> new_a[j] == old_a[j],
    ensures
        fixed_mask_prefix(new_a, len) > fixed_mask_prefix(old_a, len),
    decreases len,
{
    if len == k + 1 {
        lemma_fixed_mask_bound(old_a, k);
        assert(fixed_mask_prefix(old_a, k + 1) == fixed_mask_prefix(old_a, k));
        assert(fixed_mask_prefix(new_a, k + 1) == fixed_mask_prefix(new_a, k) + pow2(k));
    } else {
        lemma_fixed_mask_increases(old_a, new_a, k, (len - 1) as nat);
    }
}

pub open spec fn fact(k: nat) -> nat
    decreases k,
{
    if k == 0 { 1nat } else { k * fact((k - 1) as nat) }
}

proof fn lemma_fact_pos(k: nat)
    ensures fact(k) >= 1,
    decreases k,
{
    if k > 0 {
        lemma_fact_pos((k - 1) as nat);
        assert(k * fact((k - 1) as nat) >= 1) by(nonlinear_arith)
            requires k >= 1, fact((k - 1) as nat) >= 1;
    }
}

pub open spec fn mixed_radix(c: Seq<usize>, len: nat) -> nat
    recommends
        len <= c.len(),
        forall|j: int| 1 <= j < len ==> 1 <= #[trigger] c[j] <= j + 1,
    decreases len,
{
    if len <= 1 {
        0nat
    } else {
        mixed_radix(c, (len - 1) as nat) + ((c[(len - 1) as int] as int - 1) as nat) * fact((len - 1) as nat)
    }
}

proof fn lemma_mixed_radix_all_ones(c: Seq<usize>, r: nat)
    requires
        1 <= r <= c.len(),
        forall|j: int| 1 <= j < r ==> c[j] == 1,
    ensures
        mixed_radix(c, r) == 0,
    decreases r,
{
    if r > 1 {
        lemma_mixed_radix_all_ones(c, (r - 1) as nat);
        assert(c[(r - 1) as int] == 1);
        assert(0nat * fact((r - 1) as nat) == 0nat) by(nonlinear_arith);
    }
}

proof fn lemma_mixed_radix_full_reset(c: Seq<usize>, r: nat)
    requires
        1 <= r <= c.len(),
        forall|j: int| 1 <= j < r ==> c[j] == j + 1,
    ensures
        mixed_radix(c, r) == fact(r) - 1,
    decreases r,
{
    if r == 1 {
        assert(fact(0) == 1);
        assert(fact(1) == 1);
    } else {
        lemma_mixed_radix_full_reset(c, (r - 1) as nat);
        lemma_fact_pos((r - 1) as nat);
        assert(c[(r - 1) as int] == r);
        assert((r - 1) * fact((r - 1) as nat) + fact((r - 1) as nat) == r * fact((r - 1) as nat)) by(nonlinear_arith);
    }
}

proof fn lemma_mixed_radix_tail_same(c1: Seq<usize>, c2: Seq<usize>, r: nat, len: nat)
    requires
        1 <= r < len <= c1.len(),
        c2.len() == c1.len(),
        forall|j: int| 1 <= j < len ==> 1 <= #[trigger] c1[j] <= j + 1,
        forall|j: int| 1 <= j < len ==> 1 <= #[trigger] c2[j] <= j + 1,
        forall|j: int| 1 <= j < r ==> c1[j] == 1 && c2[j] == j + 1,
        c2[r as int] == c1[r as int] - 1,
        forall|j: int| r < j < len ==> c2[j] == c1[j],
    ensures
        mixed_radix(c2, len) + 1 == mixed_radix(c1, len),
    decreases len,
{
    if len == r + 1 {
        lemma_mixed_radix_all_ones(c1, r);
        lemma_mixed_radix_full_reset(c2, r);
        assert(mixed_radix(c1, r + 1) == ((c1[r as int] - 1) as nat) * fact(r));
        assert(mixed_radix(c2, r + 1) == (fact(r) - 1) + ((c1[r as int] - 2) as nat) * fact(r));
        assert(((c1[r as int] - 2) as nat) * fact(r) + fact(r) == ((c1[r as int] - 1) as nat) * fact(r)) by(nonlinear_arith)
            requires c1[r as int] >= 2;
    } else {
        lemma_mixed_radix_tail_same(c1, c2, r, (len - 1) as nat);
    }
}

pub proof fn lemma_reverse_involution(s0: Seq<usize>, s1: Seq<usize>, s2: Seq<usize>, k: int)
    requires
        0 <= k < s0.len(),
        s1.len() == s0.len(),
        s2.len() == s0.len(),
        forall|i: int| 0 <= i <= k ==> s1[i] == s0[k - i],
        forall|i: int| k < i < s0.len() ==> s1[i] == s0[i],
        forall|i: int| 0 <= i <= k ==> s2[i] == s1[k - i],
        forall|i: int| k < i < s0.len() ==> s2[i] == s1[i],
    ensures
        s2 =~= s0,
{}

fn reverse_prefix(a: &mut Vec<usize>, k: usize)
    requires
        k < old(a).len(),
        is_perm(old(a)@, old(a).len() as int),
    ensures
        is_perm(final(a)@, old(a).len() as int),
        forall|i: int| 0 <= i <= k ==> final(a)[i] == old(a)[k - i],
        forall|i: int| k < i < final(a).len() ==> final(a)[i] == old(a)[i],
{
    let n = a.len();
    let mut lo: usize = 0;
    let mut hi: usize = k;
    while lo < hi
        invariant
            a.len() == n,
            n == old(a).len(),
            k < n,
            lo <= k,
            hi <= k,
            lo + hi == k,
            forall|i: int| 0 <= i < lo ==> a[i] == old(a)[k - i],
            forall|i: int| hi < i <= k ==> a[i] == old(a)[k - i],
            forall|i: int| lo <= i <= hi ==> a[i] == old(a)[i],
            forall|i: int| k < i < n ==> a[i] == old(a)[i],
        decreases hi,
    {
        let tmp_lo = a[lo];
        let tmp_hi = a[hi];
        a.set(lo, tmp_hi);
        a.set(hi, tmp_lo);
        lo += 1;
        hi -= 1;
    }
    proof {
        assert(in_range(a@, n as int)) by {
            assert forall|i: int| 0 <= i < n implies a[i] < n by {
                if i <= k {
                    assert(a[i] == old(a)[k - i]);
                }
            }
        };
        assert(distinct(a@)) by {
            assert forall|i: int, j: int| 0 <= i < j < n implies a[i] != a[j] by {
                let oi = if i <= k { k - i } else { i };
                let oj = if j <= k { k - j } else { j };
                assert(oi != oj);
                assert(a[i] == old(a)[oi] && a[j] == old(a)[oj]);
            }
        };
    }
}

fn rotate_prefix(a: &mut Vec<usize>, r: usize)
    requires
        1 <= r < old(a).len(),
        is_perm(old(a)@, old(a).len() as int),
    ensures
        is_perm(final(a)@, old(a).len() as int),
        final(a)[r as int] == old(a)[0],
        forall|i: int| 0 <= i < r ==> final(a)[i] == old(a)[i + 1],
        forall|i: int| r < i < final(a).len() ==> final(a)[i] == old(a)[i],
{
    let n = a.len();
    let p0 = a[0];
    let mut j: usize = 0;
    while j < r
        invariant
            a.len() == n,
            n == old(a).len(),
            1 <= r < n,
            j <= r,
            p0 == old(a)[0],
            forall|i: int| 0 <= i < j ==> a[i] == old(a)[i + 1],
            forall|i: int| j <= i < n ==> a[i] == old(a)[i],
        decreases r - j,
    {
        let nxt = a[j + 1];
        a.set(j, nxt);
        j += 1;
    }
    a.set(r, p0);
    proof {
        assert(in_range(a@, n as int));
        assert(distinct(a@)) by {
            assert forall|i: int, j: int| 0 <= i < j < n implies a[i] != a[j] by {
                let oi = if i < r { i + 1 } else if i == r { 0 } else { i };
                let oj = if j < r { j + 1 } else if j == r { 0 } else { j };
                assert(oi != oj);
                assert(a[i] == old(a)[oi] && a[j] == old(a)[oj]);
            }
        };
    }
}

fn count_flips(perm1: &Vec<usize>, perm: &mut Vec<usize>) -> (flips: i64)
    requires
        perm1.len() >= 2,
        old(perm).len() == perm1.len(),
        is_perm(perm1@, perm1.len() as int),
    ensures
        final(perm).len() == perm1.len(),
        flips >= 0,
        perm1[0] == 0 ==> flips == 0,
        perm1[0] != 0 ==> flips >= 1,
{
    let n = perm1.len();
    let mut k = perm1[0];
    if k == 0 {
        return 0;
    }
    let mut i: usize = 0;
    while i < n
        invariant
            perm.len() == n,
            n == perm1.len(),
            i <= n,
            forall|j: int| 0 <= j < i ==> perm[j] == perm1[j],
        decreases n - i,
    {
        perm.set(i, perm1[i]);
        i += 1;
    }
    assert(perm@ =~= perm1@);

    let mut flips: i64 = 0;
    while k != 0
        invariant
            perm.len() == n,
            n == perm1.len(),
            is_perm(perm@, n as int),
            k == perm[0],
            k < n,
            flips >= 0,
            flips == 0 ==> k != 0,
        decreases pow2(n as nat) - fixed_mask_prefix(perm@, n as nat),
    {
        let ghost before = perm@;
        proof {
            assert(before[0] == k);
            assert(before[k as int] != k);
            lemma_fixed_mask_bound(before, n as nat);
        }
        reverse_prefix(perm, k);
        proof {
            lemma_fixed_mask_increases(before, perm@, k as nat, n as nat);
            lemma_fixed_mask_bound(perm@, n as nat);
        }
        flips = flips.wrapping_add(1);
        if flips < 0 {
            flips = 1;
        }
        k = perm[0];
    }
    flips
}

fn fannkuch(n: usize) -> (res: (i64, i64))
    requires n < usize::MAX,
    ensures n <= 1 ==> res.0 == 0 && res.1 == 0,
{
    if n <= 1 {
        return (0, 0);
    }
    let mut perm: Vec<usize> = Vec::with_capacity(n);
    let mut perm1: Vec<usize> = Vec::with_capacity(n);
    let mut count: Vec<usize> = Vec::with_capacity(n);
    let mut idx: usize = 0;
    while idx < n
        invariant
            idx <= n,
            n < usize::MAX,
            perm.len() == idx,
            perm1.len() == idx,
            count.len() == idx,
            forall|j: int| 0 <= j < idx ==> perm1[j] == j && count[j] == j + 1,
        decreases n - idx,
    {
        perm.push(0);
        perm1.push(idx);
        count.push(idx + 1);
        idx += 1;
    }

    let mut max_flips: i64 = 0;
    let mut checksum: i64 = 0;
    let mut perm_idx: u64 = 0;

    loop
        invariant
            n >= 2,
            n < usize::MAX,
            perm.len() == n,
            perm1.len() == n,
            count.len() == n,
            is_perm(perm1@, n as int),
            forall|j: int| 1 <= j < n ==> 1 <= #[trigger] count[j] <= j + 1,
        decreases mixed_radix(count@, n as nat),
    {
        let flips = count_flips(&perm1, &mut perm);
        if flips > max_flips {
            max_flips = flips;
        }
        if (perm_idx & 1u64) == 0u64 {
            checksum = checksum.wrapping_add(flips);
        } else {
            checksum = checksum.wrapping_sub(flips);
        }
        perm_idx = perm_idx.wrapping_add(1u64);

        let ghost old_count = count@;
        let mut r: usize = 1;
        loop
            invariant_except_break
                1 <= r <= n,
                forall|j: int| 1 <= j < r ==> #[trigger] old_count[j] == 1,
                forall|j: int| 1 <= j < r ==> #[trigger] count[j] == j + 1,
                forall|j: int| r <= j < n ==> #[trigger] count[j] == old_count[j] && 1 <= count[j] <= j + 1,
            invariant
                n >= 2,
                n < usize::MAX,
                perm1.len() == n,
                count.len() == n,
                old_count.len() == n,
                is_perm(perm1@, n as int),
            ensures
                forall|j: int| 1 <= j < n ==> 1 <= #[trigger] count[j] <= j + 1,
                mixed_radix(count@, n as nat) < mixed_radix(old_count, n as nat),
            decreases n - r,
        {
            if r == n {
                return (checksum, max_flips);
            }
            rotate_prefix(&mut perm1, r);
            let ghost pre_count = count@;
            assert(pre_count[r as int] == old_count[r as int] && 1 <= pre_count[r as int] <= r + 1);
            let cr = count[r] - 1;
            count.set(r, cr);
            if cr > 0 {
                proof {
                    assert forall|j: int| 1 <= j < n implies 1 <= #[trigger] old_count[j] <= j + 1 by {
                        if j < r {
                            assert(old_count[j] == 1);
                        } else {
                            assert(pre_count[j] == old_count[j] && 1 <= pre_count[j] <= j + 1);
                        }
                    };
                    assert forall|j: int| 1 <= j < n implies 1 <= #[trigger] count@[j] <= j + 1 by {
                        if j < r {
                            assert(old_count[j] == 1 && pre_count[j] == j + 1);
                            assert(count@[j] == pre_count[j]);
                        } else if j == r {
                            assert(count@[j] == cr && cr + 1 == pre_count[r as int] && pre_count[r as int] <= r + 1);
                        } else {
                            assert(pre_count[j] == old_count[j] && 1 <= pre_count[j] <= j + 1);
                            assert(count@[j] == pre_count[j]);
                        }
                    };
                    lemma_mixed_radix_tail_same(old_count, count@, r as nat, n as nat);
                }
                break;
            }
            count.set(r, r + 1);
            proof {
                assert(old_count[r as int] == 1);
                assert(count@[r as int] == r + 1);
                assert forall|j: int| 1 <= j < r + 1 implies #[trigger] old_count[j] == 1 by {
                    if j < r {
                        assert(old_count[j] == 1);
                    }
                };
                assert forall|j: int| 1 <= j < r + 1 implies #[trigger] count@[j] == j + 1 by {
                    if j < r {
                        assert(pre_count[j] == j + 1);
                        assert(count@[j] == pre_count[j]);
                    }
                };
            }
            r += 1;
        }
    }
}

} // verus!

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(7);

    let (checksum, max_flips) = fannkuch(n);
    println!("{}\nPfannkuchen({}) = {}", checksum, n, max_flips);
}
