//! The eager apply memo. `apply(f,x)=r` is a pure function of `(f,x)` (hash-consing makes
//! `(f,x)` a complete key), so the memo is a PURE cache: any contents are
//! correctness-preserving — only hit rate (speed) and footprint differ.
//!
//! By default it is a direct-mapped cache (`Cache`): one slot per hashed key, a new fact
//! overwriting the old. Unlike rust-eager's fixed 2^23-slot table it starts small (2^15
//! slots, 384 KiB, L2-sized) and doubles once its load reaches three quarters, up to 2^23,
//! so a short run never page-faults a 96 MiB table into existence. `set_limit` pins a size.
//!
//! Load counts evictions as well as occupied slots: the slot hash (rust-eager's, kept so a
//! pinned 2^23 table behaves identically) spreads runs of nearby ids poorly — 100k
//! sequential keys fill under half of 2^15 slots — so occupancy alone can stall below
//! three quarters while the table thrashes.
//!
//! A session that will save a snapshot (`record_costs`) instead keeps EVERY fact in a hash
//! map with its cold cost and fresh-forest parent, which persistence and `cold_equiv` need.
//! Its `clear` (called per file by the test harness) RETAINS the kernel-keyed entries —
//! those whose key node ids are both below the node high-water captured at the first clear —
//! and drops the file-local ones.

use rustc_hash::FxHashMap;

type Map<V> = FxHashMap<(u32, u32), V>;
type Costed = (u32, u32, u32, u32);

/// Starting size of the lean cache, in address bits.
const START_BITS: u32 = 15;
/// Largest size growth reaches (a `set_limit` cap overrides it).
#[cfg(not(target_arch = "wasm32"))]
const MAX_BITS: u32 = 23;
#[cfg(target_arch = "wasm32")]
const MAX_BITS: u32 = 20;
const ROOT_BITS: u32 = 12;

/// Direct-mapped cache: `(f, x)` hashes to one slot, and a new fact overwrites whatever
/// sat there. Key `(0, 0)` marks an empty slot (id 0 is the never-interned sentinel).
pub(crate) struct Cache {
    slots: Vec<[u32; 3]>,
    // Keep expensive outer applications (e.g. check_cert(dep)) through the
    // millions of nested writes between importers. This small second table
    // stores only computed facts and follows the same scope liveness rules.
    roots: Box<[[u32; 3]; 1 << ROOT_BITS]>,
    bits: u32,
    /// Growth stops at this many bits.
    max_bits: u32,
    len: usize,
    /// Facts overwritten by a different key since the last growth.
    evictions: usize,
}

impl Cache {
    fn new(bits: u32, max_bits: u32) -> Self {
        Cache { slots: vec![[0; 3]; 1 << bits], roots: Box::new([[0; 3]; 1 << ROOT_BITS]), bits, max_bits, len: 0, evictions: 0 }
    }

    #[inline]
    fn shift(&self) -> u32 {
        64 - self.bits
    }

    /// The slot index of `(f, x)` for a table shifted by `shift`.
    #[inline]
    fn slot_at(f: u32, x: u32, shift: u32) -> usize {
        (((f as u64) << 32 | x as u64).wrapping_mul(0x9E37_79B9_7F4A_7C15) >> shift) as usize
    }

    #[inline]
    fn get(&self, f: u32, x: u32) -> Option<u32> {
        let [sf, sx, r] = self.slots[Self::slot_at(f, x, self.shift())];
        if sf == f && sx == x {
            return Some(r);
        }
        let [rf, rx, result] = self.roots[Self::slot_at(f, x, 64 - ROOT_BITS)];
        (rf == f && rx == x).then_some(result)
    }

    #[inline]
    fn put(&mut self, f: u32, x: u32, r: u32) {
        if self.bits < self.max_bits && (self.len + self.evictions) * 4 >= self.slots.len() * 3 {
            self.grow();
        }
        let i = Self::slot_at(f, x, self.shift());
        let [sf, sx, _] = self.slots[i];
        if sf == 0 {
            self.len += 1;
        } else if (sf, sx) != (f, x) {
            self.evictions += 1;
        }
        self.slots[i] = [f, x, r];
    }

    /// Double the table and re-insert every occupied slot (a colliding pair keeps one).
    fn grow(&mut self) {
        let old = std::mem::replace(&mut self.slots, vec![[0; 3]; 1 << (self.bits + 1)]);
        self.bits += 1;
        self.len = 0;
        self.evictions = 0;
        let shift = self.shift();
        for s in old.into_iter().filter(|s| s[0] != 0) {
            let i = Self::slot_at(s[0], s[1], shift);
            if self.slots[i][0] == 0 {
                self.len += 1;
            }
            self.slots[i] = s;
        }
    }
}

/// Lean (a bounded result cache) or costed (every fact, with cost and parent), chosen once
/// per session — see the module doc.
pub(crate) enum Entries {
    Lean(Cache),
    Costed(Map<Costed>),
}

pub(crate) struct Memo {
    entries: Entries,
    /// Node high-water captured at the first `clear` (after the kernel is interned). Keys
    /// entirely below it are the shared base; `0` = not yet captured.
    baseline: u32,
}

impl Memo {
    pub(crate) fn new() -> Self {
        Memo { entries: Entries::Lean(Cache::new(START_BITS, MAX_BITS)), baseline: 0 }
    }

    /// Keep every fact with its cold cost and parent from now on (needed to save a
    /// snapshot). Entries already cached are dropped: their costs were never recorded.
    pub(crate) fn record_costs(&mut self) {
        if let Entries::Lean(_) = self.entries {
            self.entries = Entries::Costed(Map::default());
        }
    }

    pub(crate) fn records_costs(&self) -> bool {
        matches!(self.entries, Entries::Costed(_))
    }

    #[inline]
    pub(crate) fn get(&mut self, f: u32, x: u32) -> Option<u32> {
        match &self.entries {
            Entries::Lean(c) => c.get(f, x),
            Entries::Costed(m) => m.get(&(f, x)).map(|e| e.0),
        }
    }

    #[inline]
    pub(crate) fn insert(&mut self, f: u32, x: u32, r: u32, cost: u32, pf: u32, px: u32) {
        match &mut self.entries {
            Entries::Lean(c) => {
                if pf == 0 && cost >= 32_768 {
                    c.roots[Cache::slot_at(f, x, 64 - ROOT_BITS)] = [f, x, r];
                }
                c.put(f, x, r)
            }
            Entries::Costed(m) => {
                m.insert((f, x), (r, cost, pf, px));
            }
        }
    }

    /// Shed file-local facts, keep the kernel-keyed base. The first call records the
    /// current node high-water as the baseline (keeping everything interned so far); later
    /// calls retain only keys below it. The lean cache is bounded already, so it keeps all.
    pub(crate) fn clear(&mut self, node_hw: u32) {
        if self.baseline == 0 {
            self.baseline = node_hw;
            return;
        }
        let b = self.baseline;
        if let Entries::Costed(m) = &mut self.entries {
            m.retain(|&(f, x), _| f < b && x < b);
        }
    }

    /// Pin the lean cache to about `n` slots (rounded up to a power of two; growth stops
    /// there). `0` restores the default small-and-growing table. Contents are dropped. A
    /// costed memo keeps every fact regardless.
    pub(crate) fn set_limit(&mut self, n: usize) {
        if let Entries::Lean(_) = self.entries {
            let cache = if n == 0 {
                Cache::new(START_BITS, MAX_BITS)
            } else {
                let bits = n.next_power_of_two().trailing_zeros().clamp(10, 30);
                Cache::new(bits, bits)
            };
            self.entries = Entries::Lean(cache);
        }
    }

    pub(crate) fn len(&self) -> usize {
        match &self.entries {
            Entries::Lean(c) => c.len,
            Entries::Costed(m) => m.len(),
        }
    }

    /// Current lean-table size in address bits (0 for a costed memo).
    pub(crate) fn bits(&self) -> u32 {
        match &self.entries {
            Entries::Lean(c) => c.bits,
            Entries::Costed(_) => 0,
        }
    }

    /// Iterate entries as (f, x, result, cost, parent f, parent x) — snapshot persistence.
    /// Lean entries report cost 0 and no parent.
    pub(crate) fn iter(&self) -> Box<dyn Iterator<Item = (u32, u32, u32, u32, u32, u32)> + '_> {
        match &self.entries {
            Entries::Lean(c) => Box::new(c.slots.iter().filter(|s| s[0] != 0).map(|&[f, x, r]| (f, x, r, 0, 0, 0))),
            Entries::Costed(m) => Box::new(m.iter().map(|(&(f, x), &(r, c, pf, px))| (f, x, r, c, pf, px))),
        }
    }

    /// Keep only entries all of whose ids (`f`, `x`, AND the result `r`) are still live, per
    /// the caller's predicate — for `Arena::end_scope`, which frees nodes a stale memo entry
    /// would otherwise point at.
    pub(crate) fn retain(&mut self, live: impl Fn(u32) -> bool) {
        match &mut self.entries {
            Entries::Lean(c) => {
                for s in c.roots.iter_mut() {
                    if s[0] != 0 && !s.iter().all(|&id| live(id)) {
                        *s = [0; 3];
                    }
                }
                for s in c.slots.iter_mut() {
                    if s[0] != 0 && !(live(s[0]) && live(s[1]) && live(s[2])) {
                        *s = [0; 3];
                        c.len -= 1;
                    }
                }
            }
            Entries::Costed(m) => {
                m.retain(|&(f, x), e| {
                    if !(live(f) && live(x) && live(e.0)) {
                        return false;
                    }
                    // A parent whose node was reclaimed is no longer a persisted fact; demote
                    // the child to a fresh-forest root so its slot-parent never dangles at save.
                    if e.2 != 0 && !(live(e.2) && live(e.3)) {
                        e.2 = 0;
                        e.3 = 0;
                    }
                    true
                });
                m.shrink_to_fit();
            }
        }
    }

    /// Remap surviving entries through `map` after compacting GC, dropping any entry
    /// whose `f`, `x`, or `r` was reclaimed. Preserves both `slots` and `roots`.
    pub(crate) fn remap(&mut self, map: impl Fn(u32) -> Option<u32>) {
        match &mut self.entries {
            Entries::Lean(c) => {
                let mut new_roots = Box::new([[0u32; 3]; 1 << ROOT_BITS]);
                for &[f, x, r] in c.roots.iter() {
                    if f != 0 {
                        if let (Some(nf), Some(nx), Some(nr)) = (map(f), map(x), map(r)) {
                            new_roots[Cache::slot_at(nf, nx, 64 - ROOT_BITS)] = [nf, nx, nr];
                        }
                    }
                }
                c.roots = new_roots;

                let mut kept: Vec<[u32; 3]> = Vec::new();
                for s in c.slots.iter_mut() {
                    let [f, x, r] = *s;
                    if f != 0 {
                        *s = [0; 3];
                        if let (Some(nf), Some(nx), Some(nr)) = (map(f), map(x), map(r)) {
                            kept.push([nf, nx, nr]);
                        }
                    }
                }
                c.len = 0;
                c.evictions = 0;
                let shift = c.shift();
                for [nf, nx, nr] in kept {
                    let i = Cache::slot_at(nf, nx, shift);
                    if c.slots[i][0] == 0 {
                        c.len += 1;
                    }
                    c.slots[i] = [nf, nx, nr];
                }
            }
            Entries::Costed(m) => {
                let old = std::mem::take(m);
                for ((f, x), (r, cost, pf, px)) in old {
                    if let (Some(nf), Some(nx), Some(nr)) = (map(f), map(x), map(r)) {
                        let (npf, npx) = if pf != 0 {
                            match (map(pf), map(px)) {
                                (Some(a), Some(b)) => (a, b),
                                _ => (0, 0),
                            }
                        } else {
                            (0, 0)
                        };
                        m.insert((nf, nx), (nr, cost, npf, npx));
                    }
                }
                m.shrink_to_fit();
            }
        }
    }
}

#[test]
fn expensive_root_survives_collisions_but_never_reclamation() {
    let mut memo = Memo::new();
    memo.set_limit(1024);
    let key_slot = Cache::slot_at(1, 2, 64 - ROOT_BITS);
    let other = (3..).find(|&x| Cache::slot_at(1, x, 64 - ROOT_BITS) == key_slot).unwrap();
    memo.insert(1, 2, 3, 1_000_000, 0, 0);
    memo.insert(1, other, 4, 1_000_000, 1, 2);
    assert_eq!(memo.get(1, 2), Some(3));
    assert_eq!(memo.get(1, other), Some(4));
    memo.retain(|v| v != 3);
    assert_eq!(memo.get(1, 2), None);
    assert_eq!(memo.get(1, other), Some(4));
}
