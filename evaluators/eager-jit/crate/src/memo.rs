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

/// Direct-mapped cache: `(f, x)` hashes to one slot, and a new fact overwrites whatever
/// sat there. Key `(0, 0)` marks an empty slot (id 0 is the never-interned sentinel).
pub(crate) struct Cache {
    slots: Vec<[u32; 3]>,
    bits: u32,
    /// Growth stops at this many bits.
    max_bits: u32,
    len: usize,
    /// Facts overwritten by a different key since the last growth.
    evictions: usize,
}

impl Cache {
    fn new(bits: u32, max_bits: u32) -> Self {
        Cache { slots: vec![[0; 3]; 1 << bits], bits, max_bits, len: 0, evictions: 0 }
    }

    #[inline]
    fn shift(&self) -> u32 {
        64 - self.bits
    }

    /// The slot index of `(f, x)` for a table shifted by `shift` (shared with JIT probes).
    #[inline]
    pub(crate) fn slot_at(f: u32, x: u32, shift: u32) -> usize {
        (((f as u64) << 32 | x as u64).wrapping_mul(0x9E37_79B9_7F4A_7C15) >> shift) as usize
    }

    #[inline]
    fn get(&self, f: u32, x: u32) -> Option<u32> {
        let [sf, sx, r] = self.slots[Self::slot_at(f, x, self.shift())];
        (sf == f && sx == x).then_some(r)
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
            Entries::Lean(c) => c.put(f, x, r),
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

    /// The lean table's slots and its hash shift (`slot = (key·φ) >> shift`, see
    /// `Cache::slot_at`), for inline JIT probes; `(null, 0)` for a costed memo. The pointer
    /// is invalidated by the next `insert` (growth reallocates), `set_limit` or `retain`.
    pub(crate) fn raw_parts(&mut self) -> (*mut [u32; 3], u32) {
        match &mut self.entries {
            Entries::Lean(c) => (c.slots.as_mut_ptr(), c.shift()),
            Entries::Costed(_) => (std::ptr::null_mut(), 0),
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
}

/// Address bits of the two-argument cache: 2^15 slots of 16 bytes (512 KiB, L2-sized).
pub(crate) const CACHE2_BITS: u32 = 15;

/// Direct-mapped cache for saturated two-argument native calls: `[f, a, b, f a b]` per slot,
/// a new fact overwriting the old. The one-argument memo cannot hold these (its key is one
/// argument), so a compiled two-argument function would otherwise lose memoization.
/// Key `f = 0` marks an empty slot. Probed inline by native code (`Cache2::slot_at`).
pub(crate) struct Cache2 {
    pub(crate) slots: Box<[[u32; 4]]>,
}

impl Default for Cache2 {
    fn default() -> Self {
        Cache2 { slots: vec![[0u32; 4]; 1 << CACHE2_BITS].into_boxed_slice() }
    }
}

impl Cache2 {
    /// The slot of `(f, a, b)`: a multiply-xor hash, shared with the inline probe.
    #[inline]
    pub(crate) fn slot_at(f: u32, a: u32, b: u32) -> usize {
        let k = ((a as u64) << 32 | b as u64) ^ (f as u64).wrapping_mul(0xC2B2_AE3D_27D4_EB4F);
        (k.wrapping_mul(0x9E37_79B9_7F4A_7C15) >> (64 - CACHE2_BITS)) as usize
    }

    #[inline]
    pub(crate) fn get(&self, f: u32, a: u32, b: u32) -> Option<u32> {
        let [sf, sa, sb, r] = self.slots[Self::slot_at(f, a, b)];
        (sf == f && sa == a && sb == b && f != 0).then_some(r)
    }

    #[inline]
    pub(crate) fn put(&mut self, f: u32, a: u32, b: u32, r: u32) {
        self.slots[Self::slot_at(f, a, b)] = [f, a, b, r];
    }

    pub(crate) fn clear(&mut self) {
        self.slots.fill([0; 4]);
    }

    /// Drop entries touching a freed id (see `Memo::retain`).
    pub(crate) fn retain(&mut self, live: impl Fn(u32) -> bool) {
        for s in self.slots.iter_mut() {
            if s[0] != 0 && !s.iter().all(|&id| live(id)) {
                *s = [0; 4];
            }
        }
    }
}
