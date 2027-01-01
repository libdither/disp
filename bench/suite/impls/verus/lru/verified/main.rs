#![forbid(unsafe_code)]

use vstd::prelude::*;

verus! {

const CAP: usize = 256;
const KEY_SPACE: usize = 512;
const NONE: usize = 512;

const FNV_OFFSET: u64 = 0xCBF2_9CE4_8422_2325;
const FNV_PRIME: u64 = 1_099_511_628_211;
const LCG_A: u64 = 6_364_136_223_846_793_005;
const LCG_C: u64 = 1_442_695_040_888_963_407;

pub open spec fn distinct_seq(s: Seq<usize>) -> bool {
    forall|i: int, j: int| 0 <= i < j < s.len() ==> s[i] != s[j]
}

spec fn valid_state(
    ord: Seq<usize>,
    pres: Seq<bool>,
    pr: Seq<usize>,
    nx: Seq<usize>,
    hd: usize,
    tl: usize,
) -> bool {
    pres.len() == KEY_SPACE
    && pr.len() == KEY_SPACE
    && nx.len() == KEY_SPACE
    && ord.len() <= CAP
    && distinct_seq(ord)
    && (forall|i: int| 0 <= i < ord.len() ==> ord[i] < KEY_SPACE && pres[ord[i] as int])
    && (forall|k: int| 0 <= k < KEY_SPACE && pres[k] ==> ord.contains(k as usize))
    && (forall|k: int| 0 <= k < KEY_SPACE && !pres[k] ==> pr[k] == NONE && nx[k] == NONE)
    && (ord.len() == 0 ==> hd == NONE && tl == NONE)
    && (ord.len() > 0 ==> hd == ord[0] && tl == ord[ord.len() - 1])
    && (forall|i: int| #![trigger pr[ord[i] as int]]
        0 <= i < ord.len() ==> pr[ord[i] as int] == (if i == 0 { NONE } else { ord[i - 1] }))
    && (forall|i: int| #![trigger nx[ord[i] as int]]
        0 <= i < ord.len() ==> nx[ord[i] as int] == (if i + 1 == ord.len() { NONE } else { ord[i + 1] }))
}

proof fn lemma_find_idx(ord: Seq<usize>, k: usize) -> (idx: int)
    requires ord.contains(k),
    ensures
        0 <= idx < ord.len(),
        ord[idx] == k,
{
    choose|i: int| 0 <= i < ord.len() && ord[i] == k
}

proof fn lemma_insert_front_valid(
    old_ord: Seq<usize>,
    old_pres: Seq<bool>,
    old_pr: Seq<usize>,
    old_nx: Seq<usize>,
    old_hd: usize,
    old_tl: usize,
    k: usize,
    new_pres: Seq<bool>,
    new_pr: Seq<usize>,
    new_nx: Seq<usize>,
    new_hd: usize,
    new_tl: usize,
)
    requires
        valid_state(old_ord, old_pres, old_pr, old_nx, old_hd, old_tl),
        k < KEY_SPACE && !old_pres[k as int] && old_ord.len() < CAP,
        new_pres =~= old_pres.update(k as int, true),
        new_nx =~= old_nx.update(k as int, old_hd),
        new_pr =~= (if old_hd != NONE {
            old_pr.update(k as int, NONE).update(old_hd as int, k)
        } else {
            old_pr.update(k as int, NONE)
        }),
        new_hd == k,
        new_tl == (if old_hd != NONE { old_tl } else { k }),
    ensures
        valid_state(seq![k] + old_ord, new_pres, new_pr, new_nx, new_hd, new_tl),
{
    let ord = seq![k] + old_ord;
    assert(!old_ord.contains(k)) by {
        if old_ord.contains(k) {
            let idx = lemma_find_idx(old_ord, k);
            assert(old_pres[old_ord[idx] as int]);
        }
    };
    assert(distinct_seq(ord)) by {
        assert forall|i: int, j: int| 0 <= i < j < ord.len() implies ord[i] != ord[j] by {
            if i == 0 {
                assert(ord[0] == k);
                assert(ord[j] == old_ord[j - 1]);
                assert(old_ord.contains(old_ord[j - 1]));
            } else {
                assert(ord[i] == old_ord[i - 1]);
                assert(ord[j] == old_ord[j - 1]);
            }
        }
    };
    assert forall|x: int| 0 <= x < KEY_SPACE && new_pres[x] implies ord.contains(x as usize) by {
        if x == k as int {
            assert(ord[0] == k);
        } else {
            assert(old_pres[x]);
            let j = lemma_find_idx(old_ord, x as usize);
            assert(ord[j + 1] == x as usize);
        }
    };
    assert forall|i: int| 0 <= i < ord.len() implies
        new_pr[ord[i] as int] == (if i == 0 { NONE } else { ord[i - 1] })
        && new_nx[ord[i] as int] == (if i + 1 == ord.len() { NONE } else { ord[i + 1] })
    by {
        if i == 0 {
            assert(ord[0] == k);
            if old_ord.len() > 0 {
                assert(old_hd == old_ord[0]);
                assert(ord[1] == old_hd);
                assert(old_hd != k);
            }
        } else {
            assert(ord[i] == old_ord[i - 1]);
            assert(ord[i] != k);
            assert(old_nx[old_ord[i - 1] as int] == (if i == old_ord.len() { NONE } else { old_ord[i] }));
            assert(old_pr[old_ord[i - 1] as int] == (if i - 1 == 0 { NONE } else { old_ord[i - 2] }));
            if i == 1 {
                assert(ord[1] == old_hd);
            } else {
                assert(ord[i] != old_hd);
            }
            if i + 1 < ord.len() {
                assert(ord[i + 1] == old_ord[i]);
            }
        }
    };
}

proof fn lemma_remove_prev(
    old_ord: Seq<usize>,
    old_pres: Seq<bool>,
    old_pr: Seq<usize>,
    old_nx: Seq<usize>,
    old_hd: usize,
    old_tl: usize,
    idx: int,
    k: usize,
    p: usize,
    n: usize,
    new_pr: Seq<usize>,
)
    requires
        valid_state(old_ord, old_pres, old_pr, old_nx, old_hd, old_tl),
        0 <= idx < old_ord.len() && old_ord[idx] == k,
        p == (if idx == 0 { NONE } else { old_ord[idx - 1] }),
        n == (if idx + 1 == old_ord.len() { NONE } else { old_ord[idx + 1] }),
        new_pr =~= (if n != NONE {
            old_pr.update(n as int, p).update(k as int, NONE)
        } else {
            old_pr.update(k as int, NONE)
        }),
    ensures
        ({
            let ord = old_ord.subrange(0, idx) + old_ord.subrange(idx + 1, old_ord.len() as int);
            forall|i: int| #![trigger new_pr[ord[i] as int]]
                0 <= i < ord.len() ==> new_pr[ord[i] as int] == (if i == 0 { NONE } else { ord[i - 1] })
        }),
{
    let ord = old_ord.subrange(0, idx) + old_ord.subrange(idx + 1, old_ord.len() as int);
    assert forall|i: int| 0 <= i < ord.len() implies
        new_pr[ord[i] as int] == (if i == 0 { NONE } else { ord[i - 1] })
    by {
        if i < idx {
            assert(ord[i] == old_ord[i] && ord[i] != k && ord[i] != n);
            assert(old_pr[old_ord[i] as int] == (if i == 0 { NONE } else { old_ord[i - 1] }));
            if i > 0 {
                assert(ord[i - 1] == old_ord[i - 1]);
            }
        } else {
            assert(ord[i] == old_ord[i + 1] && ord[i] != k);
            if i == idx {
                assert(ord[i] == n);
                if idx > 0 {
                    assert(ord[i - 1] == old_ord[idx - 1]);
                }
            } else {
                assert(ord[i] != n);
                assert(old_pr[old_ord[i + 1] as int] == old_ord[i]);
                assert(ord[i - 1] == old_ord[i]);
            }
        }
    };
}

proof fn lemma_remove_next(
    old_ord: Seq<usize>,
    old_pres: Seq<bool>,
    old_pr: Seq<usize>,
    old_nx: Seq<usize>,
    old_hd: usize,
    old_tl: usize,
    idx: int,
    k: usize,
    p: usize,
    n: usize,
    new_nx: Seq<usize>,
)
    requires
        valid_state(old_ord, old_pres, old_pr, old_nx, old_hd, old_tl),
        0 <= idx < old_ord.len() && old_ord[idx] == k,
        p == (if idx == 0 { NONE } else { old_ord[idx - 1] }),
        n == (if idx + 1 == old_ord.len() { NONE } else { old_ord[idx + 1] }),
        new_nx =~= (if p != NONE {
            old_nx.update(p as int, n).update(k as int, NONE)
        } else {
            old_nx.update(k as int, NONE)
        }),
    ensures
        ({
            let ord = old_ord.subrange(0, idx) + old_ord.subrange(idx + 1, old_ord.len() as int);
            forall|i: int| #![trigger new_nx[ord[i] as int]]
                0 <= i < ord.len() ==> new_nx[ord[i] as int] == (if i + 1 == ord.len() { NONE } else { ord[i + 1] })
        }),
{
    let ord = old_ord.subrange(0, idx) + old_ord.subrange(idx + 1, old_ord.len() as int);
    assert forall|i: int| 0 <= i < ord.len() implies
        new_nx[ord[i] as int] == (if i + 1 == ord.len() { NONE } else { ord[i + 1] })
    by {
        if i < idx {
            assert(ord[i] == old_ord[i] && ord[i] != k);
            if i + 1 == idx {
                assert(ord[i] == p);
                if idx + 1 < old_ord.len() {
                    assert(ord[i + 1] == old_ord[idx + 1]);
                }
            } else {
                assert(ord[i] != p);
                assert(old_nx[old_ord[i] as int] == old_ord[i + 1]);
                assert(ord[i + 1] == old_ord[i + 1]);
            }
        } else {
            assert(ord[i] == old_ord[i + 1] && ord[i] != k && ord[i] != p);
            assert(old_nx[old_ord[i + 1] as int] == (if i + 2 == old_ord.len() { NONE } else { old_ord[i + 2] }));
            if i + 1 < ord.len() {
                assert(ord[i + 1] == old_ord[i + 2]);
            }
        }
    };
}

proof fn lemma_remove_distinct(old_ord: Seq<usize>, idx: int)
    requires
        distinct_seq(old_ord),
        0 <= idx < old_ord.len(),
    ensures
        distinct_seq(old_ord.subrange(0, idx) + old_ord.subrange(idx + 1, old_ord.len() as int)),
{
    let ord = old_ord.subrange(0, idx) + old_ord.subrange(idx + 1, old_ord.len() as int);
    assert forall|i: int, j: int| 0 <= i < j < ord.len() implies ord[i] != ord[j] by {
        let oi = if i < idx { i } else { i + 1 };
        let oj = if j < idx { j } else { j + 1 };
        assert(0 <= oi < oj < old_ord.len());
        assert(ord[i] == old_ord[oi]);
        assert(ord[j] == old_ord[oj]);
    };
}

proof fn lemma_remove_membership(
    old_ord: Seq<usize>,
    old_pres: Seq<bool>,
    old_pr: Seq<usize>,
    old_nx: Seq<usize>,
    old_hd: usize,
    old_tl: usize,
    idx: int,
    k: usize,
    new_pres: Seq<bool>,
)
    requires
        valid_state(old_ord, old_pres, old_pr, old_nx, old_hd, old_tl),
        0 <= idx < old_ord.len() && old_ord[idx] == k,
        new_pres =~= old_pres.update(k as int, false),
    ensures
        ({
            let ord = old_ord.subrange(0, idx) + old_ord.subrange(idx + 1, old_ord.len() as int);
            (forall|i: int| 0 <= i < ord.len() ==> ord[i] < KEY_SPACE && new_pres[ord[i] as int])
            && (forall|x: int| 0 <= x < KEY_SPACE && new_pres[x] ==> ord.contains(x as usize))
        }),
{
    let ord = old_ord.subrange(0, idx) + old_ord.subrange(idx + 1, old_ord.len() as int);
    assert forall|i: int| 0 <= i < ord.len() implies ord[i] < KEY_SPACE && new_pres[ord[i] as int] by {
        let oi = if i < idx { i } else { i + 1 };
        assert(ord[i] == old_ord[oi]);
        assert(oi != idx);
        assert(ord[i] != k);
    };
    assert forall|x: int| 0 <= x < KEY_SPACE && new_pres[x] implies ord.contains(x as usize) by {
        assert(x != k as int && old_pres[x]);
        let j = lemma_find_idx(old_ord, x as usize);
        assert(j != idx);
        if j < idx {
            assert(ord[j] == x as usize);
        } else {
            assert(ord[j - 1] == x as usize);
        }
    };
}

proof fn lemma_remove_valid(
    old_ord: Seq<usize>,
    old_pres: Seq<bool>,
    old_pr: Seq<usize>,
    old_nx: Seq<usize>,
    old_hd: usize,
    old_tl: usize,
    idx: int,
    k: usize,
    p: usize,
    n: usize,
    new_pres: Seq<bool>,
    new_pr: Seq<usize>,
    new_nx: Seq<usize>,
    new_hd: usize,
    new_tl: usize,
)
    requires
        valid_state(old_ord, old_pres, old_pr, old_nx, old_hd, old_tl),
        0 <= idx < old_ord.len() && old_ord[idx] == k,
        p == (if idx == 0 { NONE } else { old_ord[idx - 1] }),
        n == (if idx + 1 == old_ord.len() { NONE } else { old_ord[idx + 1] }),
        new_pres =~= old_pres.update(k as int, false),
        new_nx =~= (if p != NONE {
            old_nx.update(p as int, n).update(k as int, NONE)
        } else {
            old_nx.update(k as int, NONE)
        }),
        new_pr =~= (if n != NONE {
            old_pr.update(n as int, p).update(k as int, NONE)
        } else {
            old_pr.update(k as int, NONE)
        }),
        new_hd == (if p != NONE { old_hd } else { n }),
        new_tl == (if n != NONE { old_tl } else { p }),
    ensures
        valid_state(
            old_ord.subrange(0, idx) + old_ord.subrange(idx + 1, old_ord.len() as int),
            new_pres,
            new_pr,
            new_nx,
            new_hd,
            new_tl,
        ),
{
    lemma_remove_distinct(old_ord, idx);
    lemma_remove_membership(old_ord, old_pres, old_pr, old_nx, old_hd, old_tl, idx, k, new_pres);
    lemma_remove_prev(old_ord, old_pres, old_pr, old_nx, old_hd, old_tl, idx, k, p, n, new_pr);
    lemma_remove_next(old_ord, old_pres, old_pr, old_nx, old_hd, old_tl, idx, k, p, n, new_nx);
    assert forall|x: int| 0 <= x < KEY_SPACE && !new_pres[x] implies new_pr[x] == NONE && new_nx[x] == NONE by {
        if x != k as int {
            assert(!old_pres[x]);
            if p != NONE {
                assert(old_pres[p as int]);
                assert(x != p as int);
            }
            if n != NONE {
                assert(old_pres[n as int]);
                assert(x != n as int);
            }
        }
    };
}

struct VerifiedLruCache {
    present: Vec<bool>,
    vals: Vec<u64>,
    prev: Vec<usize>,
    next: Vec<usize>,
    head: usize,
    tail: usize,
    size: usize,
    order: Ghost<Seq<usize>>,
}

impl VerifiedLruCache {
    spec fn wf(&self) -> bool {
        self.vals@.len() == KEY_SPACE
        && self.size as int == self.order@.len()
        && valid_state(self.order@, self.present@, self.prev@, self.next@, self.head, self.tail)
    }

    fn new() -> (c: Self)
        ensures
            c.wf(),
            c.size == 0,
            c.order@ == Seq::<usize>::empty(),
    {
        let mut present: Vec<bool> = Vec::with_capacity(KEY_SPACE);
        let mut vals: Vec<u64> = Vec::with_capacity(KEY_SPACE);
        let mut prev: Vec<usize> = Vec::with_capacity(KEY_SPACE);
        let mut next: Vec<usize> = Vec::with_capacity(KEY_SPACE);
        let mut i: usize = 0;
        while i < KEY_SPACE
            invariant
                i <= KEY_SPACE,
                present.len() == i,
                vals.len() == i,
                prev.len() == i,
                next.len() == i,
                forall|j: int| 0 <= j < i ==> !present[j] && prev[j] == NONE && next[j] == NONE,
            decreases KEY_SPACE - i,
        {
            present.push(false);
            vals.push(0);
            prev.push(NONE);
            next.push(NONE);
            i += 1;
        }
        Self {
            present,
            vals,
            prev,
            next,
            head: NONE,
            tail: NONE,
            size: 0,
            order: Ghost(Seq::empty()),
        }
    }

    fn remove_key(&mut self, k: usize)
        requires
            old(self).wf(),
            k < KEY_SPACE && old(self).present[k as int],
        ensures
            final(self).wf(),
            !final(self).present[k as int],
            final(self).size == old(self).size - 1,
            final(self).vals@ == old(self).vals@,
            forall|x: int| 0 <= x < KEY_SPACE && x != k ==> final(self).present[x] == old(self).present[x],
    {
        let ghost old_ord = self.order@;
        let ghost old_pres = self.present@;
        let ghost old_pr = self.prev@;
        let ghost old_nx = self.next@;
        let ghost old_hd = self.head;
        let ghost old_tl = self.tail;
        let ghost idx = lemma_find_idx(old_ord, k);

        let p = self.prev[k];
        let n = self.next[k];
        proof {
            assert(old_pr[old_ord[idx] as int] == p);
            assert(old_nx[old_ord[idx] as int] == n);
            assert(p == (if idx == 0 { NONE } else { old_ord[idx - 1] }));
            assert(n == (if idx + 1 == old_ord.len() { NONE } else { old_ord[idx + 1] }));
        }
        if p != NONE {
            self.next.set(p, n);
        } else {
            self.head = n;
        }
        if n != NONE {
            self.prev.set(n, p);
        } else {
            self.tail = p;
        }
        self.prev.set(k, NONE);
        self.next.set(k, NONE);
        self.present.set(k, false);
        self.size = self.size - 1;
        self.order = Ghost(old_ord.subrange(0, idx) + old_ord.subrange(idx + 1, old_ord.len() as int));
        proof {
            lemma_remove_valid(
                old_ord, old_pres, old_pr, old_nx, old_hd, old_tl,
                idx, k, p, n,
                self.present@, self.prev@, self.next@, self.head, self.tail,
            );
        }
    }

    fn insert_front(&mut self, k: usize, v: u64)
        requires
            old(self).wf(),
            k < KEY_SPACE && !old(self).present[k as int],
            old(self).size < CAP,
        ensures
            final(self).wf(),
            final(self).present[k as int] && final(self).vals[k as int] == v,
            final(self).head == k && final(self).size == old(self).size + 1,
            final(self).order@ =~= seq![k] + old(self).order@,
    {
        let ghost old_ord = self.order@;
        let ghost old_pres = self.present@;
        let ghost old_pr = self.prev@;
        let ghost old_nx = self.next@;
        let ghost old_hd = self.head;
        let ghost old_tl = self.tail;

        self.prev.set(k, NONE);
        self.next.set(k, self.head);
        if self.head != NONE {
            let h = self.head;
            self.prev.set(h, k);
        } else {
            self.tail = k;
        }
        self.head = k;
        self.present.set(k, true);
        self.vals.set(k, v);
        self.size = self.size + 1;
        self.order = Ghost(seq![k] + old_ord);
        proof {
            lemma_insert_front_valid(
                old_ord, old_pres, old_pr, old_nx, old_hd, old_tl,
                k,
                self.present@, self.prev@, self.next@, self.head, self.tail,
            );
        }
    }

    fn get(&mut self, k: usize) -> (res: Option<u64>)
        requires
            old(self).wf(),
            k < KEY_SPACE,
        ensures
            final(self).wf(),
            res.is_some() == old(self).present[k as int],
            res.is_some() ==> res.unwrap() == old(self).vals[k as int] && final(self).head == k,
            final(self).size == old(self).size,
    {
        if self.present[k] {
            let v = self.vals[k];
            if self.head != k {
                self.remove_key(k);
                self.insert_front(k, v);
            }
            Some(v)
        } else {
            None
        }
    }

    fn put(&mut self, k: usize, v: u64) -> (evicted: bool)
        requires
            old(self).wf(),
            k < KEY_SPACE,
        ensures
            final(self).wf(),
            final(self).present[k as int] && final(self).vals[k as int] == v && final(self).head == k,
            evicted <==> (!old(self).present[k as int] && old(self).size == CAP),
            1 <= final(self).size <= CAP,
    {
        if self.present[k] {
            if self.head == k {
                self.vals.set(k, v);
            } else {
                self.remove_key(k);
                self.insert_front(k, v);
            }
            false
        } else {
            let mut evicted = false;
            if self.size == CAP {
                let old_tail = self.tail;
                proof {
                    assert(old_tail == self.order@[self.size - 1]);
                    assert(old_tail < KEY_SPACE && self.present[old_tail as int]);
                }
                self.remove_key(old_tail);
                evicted = true;
            }
            self.insert_front(k, v);
            evicted
        }
    }
}

fn run_lru(n: u64) -> (res: (u64, u64, u64, usize, u64))
    ensures
        res.0 + res.1 <= n,
        res.2 <= n,
        res.3 <= CAP,
{
    let mut cache = VerifiedLruCache::new();
    let mut state: u64 = 0x1234_5678_9ABC_DEF0;
    let mut checksum: u64 = FNV_OFFSET;
    let mut hits: u64 = 0;
    let mut misses: u64 = 0;
    let mut evictions: u64 = 0;

    let mut step: u64 = 0;
    while step < n
        invariant
            step <= n,
            cache.wf(),
            hits + misses <= step,
            evictions <= step,
        decreases n - step,
    {
        state = state.wrapping_mul(LCG_A).wrapping_add(LCG_C);
        let op = (state >> 32u64) % 10u64;
        let key_u64 = (state >> 16u64) & 511u64;
        assert(key_u64 < 512u64) by(bit_vector)
            requires key_u64 == ((state >> 16u64) & 511u64);
        let key = key_u64 as usize;
        if op < 6 {
            match cache.get(key) {
                Some(val) => {
                    hits += 1;
                    checksum = (checksum ^ val).wrapping_mul(FNV_PRIME);
                }
                None => {
                    misses += 1;
                    checksum = (checksum ^ ((key as u64) + 1)).wrapping_mul(FNV_PRIME);
                }
            }
        } else {
            let val = ((state >> 8u64) ^ step) & 0xFFFF_FFFFu64;
            if cache.put(key, val) {
                evictions += 1;
            }
        }
        step += 1;
    }

    let mut cur = cache.head;
    let ghost mut idx: int = 0;
    while cur != NONE
        invariant
            cache.wf(),
            0 <= idx <= cache.size,
            (idx == cache.size) <==> (cur == NONE),
            idx < cache.size ==> cur == cache.order@[idx],
        decreases cache.size - idx,
    {
        proof {
            assert(0 <= idx < cache.size);
            assert(cur == cache.order@[idx]);
            assert(cur < KEY_SPACE);
            assert(cache.next@[cache.order@[idx] as int]
                == (if idx + 1 == cache.size { NONE } else { cache.order@[idx + 1] }));
        }
        let mixed = ((cur as u64) << 32u64) | cache.vals[cur];
        checksum = (checksum ^ mixed).wrapping_mul(FNV_PRIME);
        cur = cache.next[cur];
        proof {
            idx = idx + 1;
            if idx < cache.size {
                assert(cur == cache.order@[idx] && cur < KEY_SPACE);
            } else {
                assert(cur == NONE);
            }
        }
    }

    (hits, misses, evictions, cache.size, checksum)
}

} // verus!

fn main() {
    let n: u64 = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<u64>().ok())
        .unwrap_or(2000);

    let (hits, misses, evictions, size, checksum) = run_lru(n);
    println!("{} {} {} {} {:016x}", hits, misses, evictions, size, checksum);
}
