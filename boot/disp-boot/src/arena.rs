//! The session arena: hash-consed `Node`s + the term algebra (`leaf`/`stem`/`fork`/
//! `susp`). A port of rust-eager's arena (same packed layout, ids and scope discipline),
//! plus the Wasm-0/1 side state (`WasmState`: word-tree constants, decoded and compiled
//! programs), rooted and pruned by `end_scope` alongside the memo.
//!
//! With hash-consing the formal net collapses to a tree reducer: producers
//! (`Leaf`/`Stem`/`Fork`/`Susp`=`P`) are interned nodes; the consumers (`A`/`T₁`/`T₂`/
//! `δ`/`ε`) are the control flow of the reducers (see `reduce`), not stored agents.
//! `δˢ` (structural copy) = sharing a hash-cons reference (free); `δⁿ` at-most-once =
//! the `forced` memo cell on a shared `Susp`. (tc-net.typ §Agents / §Implementation Note.)

use hashbrown::HashTable;
use rustc_hash::{FxHashMap, FxHasher};
use crate::memo::Memo;
#[cfg(not(target_arch = "wasm32"))]
use crate::morphism::Morphisms;
use crate::profile::Profile;
use crate::snapshot::{self, FrozenBase};
use std::hash::{Hash, Hasher};

/// A producer node (tc-net.typ §Agents). `Leaf`/`Stem`/`Fork` are constructors;
/// `Susp(f,a)` is the suspended application `P(f,a)` — the call-by-need parking point.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum Node {
    Leaf,
    Stem(u32),
    Fork(u32, u32),
    Susp(u32, u32),
}

/// Handle zero is reserved for absent entries. The first interned node is the leaf.
pub(crate) const LEAF_ID: u32 = 1;

/// Why a reduction stopped early, threaded as `Err` through the reducers so the FFI
/// boundary can return a sentinel instead of trapping: the budget ran out, or an eager
/// application re-entered itself while still open (it can never finish; see `reduce`).
#[derive(Debug)]
pub(crate) enum Halt {
    Budget,
    Loop,
}
pub(crate) type R = Result<u32, Halt>;

// Packed node layout: each node is ONE u64, not a 12-byte enum — `[tag:2][child0:31]
// [child1:31]`. Tree calculus has only 0/1/2-child nodes, so 31-bit child ids (2.1B nodes,
// far above any real workload) leave room for a 2-bit tag in one word: ~33% less memory and
// denser cache lines (8/line vs 5.3). `node()` unpacks to the `Node` enum so every reader
// (reduce/codec/end_scope) is unchanged; only the storage + `mk` touch the raw word. (Same
// kind-in-pointer trick rust-ic-net uses — port.rs.)
const TAG_STEM: u64 = 1;
const TAG_FORK: u64 = 2;
const TAG_SUSP: u64 = 3;
const CHILD_MASK: u64 = (1 << 31) - 1;

#[inline]
fn pack(n: Node) -> u64 {
    match n {
        Node::Leaf => 0, // tag 0, both children 0
        Node::Stem(c) => TAG_STEM | ((c as u64) << 2),
        Node::Fork(l, r) => TAG_FORK | ((l as u64) << 2) | ((r as u64) << 33),
        Node::Susp(f, a) => TAG_SUSP | ((f as u64) << 2) | ((a as u64) << 33),
    }
}
#[inline]
fn unpack(w: u64) -> Node {
    match w & 0b11 {
        0 => Node::Leaf,
        1 => Node::Stem(((w >> 2) & CHILD_MASK) as u32),
        2 => Node::Fork(((w >> 2) & CHILD_MASK) as u32, (w >> 33) as u32),
        _ => Node::Susp(((w >> 2) & CHILD_MASK) as u32, (w >> 33) as u32),
    }
}
/// FxHash of a packed node, for the intern table.
#[inline]
fn word_hash(w: u64) -> u64 {
    let mut h = FxHasher::default();
    w.hash(&mut h);
    h.finish()
}

/// Rule and memo counters.
#[derive(Default, Clone, Copy)]
pub(crate) struct Counters {
    pub(crate) calls: u64,
    pub(crate) max_stack: u64,
    pub(crate) leaf: u64,
    pub(crate) stem: u64,
    pub(crate) k: u64,
    pub(crate) s: u64,
    pub(crate) triage_leaf: u64,
    pub(crate) triage_stem: u64,
    pub(crate) triage_fork: u64,
    pub(crate) tree_eq: u64,
    pub(crate) memo_hits: u64,
    pub(crate) memo_misses: u64,
    pub(crate) memo_writes: u64,
}

/// Intern-table slot: the node's id in the low 32 bits and 32 bits of its hash in the high
/// ones, so growing the table rehashes from the slot instead of re-reading every node.
#[inline]
fn slot_hash(slot: u64) -> u64 {
    (slot >> 32).wrapping_mul(0x9E37_79B9_7F4A_7C15)
}

/// One session's arena. Handles are indices into `nodes`; the intern table makes
/// structurally-identical nodes share one id (so `δˢ` copy is reference sharing and
/// identical `Susp`s share one `forced` memo cell).
pub(crate) struct Arena {
    /// Packed nodes — one u64 each (`[tag:2][child0:31][child1:31]`, see `pack`/`unpack`).
    nodes: Vec<u64>,
    /// Hash-cons table: a SwissTable storing node IDS (not Nodes), hashed and compared
    /// THROUGH `nodes`, so each interned node is stored once (in `nodes`), not twice — a
    /// `HashTable<Node>` would duplicate every Node as its key (~half the arena's
    /// overhead on a heavy file). hashbrown owns the probing/growth/control bytes.
    intern: HashTable<u64>,
    /// `Susp` WHNF memo (`δⁿ` at-most-once): susp id → its forced WHNF. SPARSE — only
    /// forced susps appear, so eager mode (which never forces) keeps it empty and `mk`
    /// does zero per-node bookkeeping. No size cap (unlike `memo`) — the production
    /// Session path is eager so it stays empty; a long-lived *lazy* session bounds it
    /// via `tc_clear_caches`/`dispose`.
    pub(crate) forced: FxHashMap<u32, u32>,
    /// Apply memo keyed by the hash-consed function and argument.
    pub(crate) memo: Memo,
    /// Count fork dispatches. Constructors and the tree equality shortcut are free.
    pub(crate) interactions: u64,
    pub(crate) counters: Counters,
    /// The `tree_eq` definition's handle, registered via `recognizeNative` (0 = unset).
    /// When set, `apply(tree_eq, a) b` is intercepted as the O(1) hash-cons structural
    /// compare (the two-stage susp scheme), so conversion checking is cheap — without
    /// it, in-language `tree_eq` makes kernel verification blow the host's apply budget.
    pub(crate) tree_eq_id: u32,
    /// `m_advance`'s handle (lib/meta/machine.disp), registered via `recognizeNative` (0 = unset):
    /// `apply(m_advance, m) k` is answered by `step_machine` (machine.rs).
    pub(crate) machine_id: u32,
    /// Certified native x86-64 / AArch64 morphisms: definition handle → machine code answering
    /// its saturated applications (`morphism.rs`). The definition's own node is never touched.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) morphisms: Morphisms,
    /// Bool `true`/`false` (the tree_eq fast-path results), built once at session
    /// init: raw shapes `△` / `△ △` per TYPE_THEORY §2.7 (Scott until 2026-07-07).
    pub(crate) tt: u32,
    pub(crate) ff: u32,
    /// Each scope saves the high-water mark and the sorted holes below it.
    /// A slot free on entry can hold a new, scope-local node on exit.
    scopes: Vec<(u32, Vec<u32>)>,
    /// Slots freed by `end_scope` (interior holes below the new high-water), reused by `mk`
    /// before bumping. Hash-consing stays consistent: a freed slot's intern entry is removed,
    /// and a freed id is never live (it survived no `keep`), so reuse can't alias a live node.
    free_list: Vec<u32>,
    /// Frozen base tier from a loaded snapshot (persistent reduction cache): ids
    /// `0..base_len` read from `base`; the live `nodes`/`intern`/`memo` are the overlay
    /// above it. The base behaves like an outermost never-closed scope — `end_scope`
    /// never touches it (scope watermarks are always ≥ `base_len`), so its intern/memo
    /// entries are permanently valid. `base_len` is 0 with no snapshot (identity offsets).
    base: Option<FrozenBase>,
    base_len: u32,
    /// Frozen-memo hits this session (telemetry: the snapshot's realized value).
    pub(crate) frozen_hits: u64,
    /// One bit per frozen memo slot: set on the fact's FIRST hit this session. Read by
    /// `predicted_cold_add` (which frozen facts the run needed) and by the generation-time
    /// fold below (first-hit costs fold into the enclosing fresh fact's stored cost).
    hit: Vec<u64>,
    /// Distinct frozen facts hit this session (telemetry).
    pub(crate) first_hits: u64,
    /// Running sum of first-hit frozen costs. Feeds the generation-time cost fold (a fresh
    /// fact computed warm folds in the cold cost of the frozen facts it hit, so its stored
    /// cost stays inclusive); also the INCLUSIVE cold add-on (every hit fact counted),
    /// whose refinement to the exact figure is `predicted_cold_add`.
    pub(crate) hit_cost: u64,
    /// The fresh-forest spine during a `reduce`: the (f,x) key of each currently-open
    /// memoized computation, innermost last. A fact's parent is `open_memo.last()` at the
    /// moment its own frame is popped (see reduce.rs). Cleared at each top-level `reduce`.
    pub(crate) open_memo: Vec<(u32, u32)>,
    /// Cost centres, on once the host labels a definition (`--stats-defs`; see profile.rs).
    pub(crate) profile: Option<Box<Profile>>,
}

/// `save_snapshot` outcome: written, or skipped because the run added nothing durable.
pub(crate) enum SaveOutcome {
    Saved(u32, u32),
    Unchanged,
}

impl Arena {
    pub(crate) fn new() -> Self {
        let mut a = Arena {
            nodes: Vec::with_capacity(1 << 16),
            intern: HashTable::with_capacity(1 << 16),
            forced: FxHashMap::default(),
            memo: Memo::new(),
            interactions: 0,
            counters: Counters::default(),
            tree_eq_id: 0,
            machine_id: 0,
            #[cfg(not(target_arch = "wasm32"))]
            morphisms: Morphisms::default(),
            tt: 0,
            ff: 0,
            scopes: Vec::new(),
            free_list: Vec::new(),
            base: None,
            base_len: 0,
            frozen_hits: 0,
            hit: Vec::new(),
            first_hits: 0,
            hit_cost: 0,
            open_memo: Vec::new(),
            profile: None,
        };
        // Reserve the null handle before interning the leaf.
        a.nodes.push(pack(Node::Leaf));
        let id = a.mk(Node::Leaf); // real LEAF interned at index 1
        debug_assert_eq!(id, LEAF_ID);
        // The prelude encodes true as the leaf and false as its stem.
        let l = LEAF_ID;
        a.tt = l; // true = △
        a.ff = a.stem(l); // false = △ △ (K's tree)
        a
    }

    /// Intern a node (hash-cons): structurally-identical nodes share one id. The hash is
    /// computed once and reused for find + insert. The table stores only IDS; the eq and
    /// rehash closures look the node up THROUGH `nodes` (the id-only memory win). The
    /// field destructure gives `intern` and `nodes` disjoint borrows so the closures can
    /// read `nodes` while `intern` is borrowed.
    #[inline]
    fn mk(&mut self, n: Node) -> u32 {
        let w = pack(n);
        let h = word_hash(w);
        // The frozen base tier resolves first: a structurally-identical node keeps its
        // snapshot id, which is what makes persisted memo keys re-arise as hits.
        if let Some(b) = &self.base {
            if let Some(id) = b.intern_find(w, h) {
                return id;
            }
        }
        let Arena { nodes, intern, free_list, base, base_len, .. } = self;
        let bl = *base_len;
        let word = |id: u32| -> u64 {
            if id < bl { base.as_ref().unwrap().nodes[id as usize] } else { nodes[(id - bl) as usize] }
        };
        let tag = (h ^ (h >> 32)) << 32; // fold: FxHash's halves aren't each well mixed
        let h = slot_hash(tag);
        if let Some(&slot) = intern.find(h, |&slot| slot & !0xffff_ffff == tag && word(slot as u32) == w) {
            return slot as u32;
        }
        // Reuse a slot freed by `end_scope` before extending the arena (so a scoped
        // workload's peak — not its cumulative allocation — bounds `nodes.len()`).
        let id = if let Some(reused) = free_list.pop() {
            nodes[(reused - bl) as usize] = w;
            reused
        } else {
            let id = bl + nodes.len() as u32;
            debug_assert!(id < (1u32 << 31), "node id exceeds the 31-bit packing limit");
            nodes.push(w);
            id
        };
        intern.insert_unique(h, tag | id as u64, |&slot| slot_hash(slot));
        id
    }

    // ── term algebra (Session.leaf / stem / fork + the lazy susp) ──
    #[inline]
    pub(crate) fn node(&self, id: u32) -> Node {
        unpack(if id < self.base_len {
            self.base.as_ref().unwrap().nodes[id as usize]
        } else {
            self.nodes[(id - self.base_len) as usize]
        })
    }
    /// The packed word of node `id` (native tree ops read the same words; see wasm/jit.rs).
    #[inline]
    pub(crate) fn raw_word(&self, id: u32) -> u64 {
        if id < self.base_len {
            self.base.as_ref().unwrap().nodes[id as usize]
        } else {
            self.nodes[(id - self.base_len) as usize]
        }
    }
    /// `(base tier, overlay shifted down by base_len, base_len)`: id `h` is word `base[h]` when
    /// `h < base_len`, else `overlay[h]`. Valid until the next allocation.
    pub(crate) fn raw_tiers(&self) -> (*const u64, *const u64, u64) {
        let base = self.base.as_ref().map_or(std::ptr::null(), |b| b.nodes.as_ptr());
        (base, self.nodes.as_ptr().wrapping_sub(self.base_len as usize), self.base_len as u64)
    }
    /// Current node high-water (interned count) — the watermark backend's baseline source.
    #[inline]
    pub(crate) fn node_count(&self) -> u32 {
        self.base_len + self.nodes.len() as u32
    }
    /// Reusable holes freed by `end_scope` (live nodes = `node_count - free_count`). A
    /// non-moving collector can't lower `node_count` below a surviving top node, but these
    /// holes absorb future allocations, so cumulative growth is bounded by the live peak.
    #[inline]
    pub(crate) fn free_count(&self) -> u32 {
        self.free_list.len() as u32
    }
    #[inline]
    pub(crate) fn stem(&mut self, c: u32) -> u32 {
        self.mk(Node::Stem(c))
    }
    #[inline]
    pub(crate) fn fork(&mut self, l: u32, r: u32) -> u32 {
        self.mk(Node::Fork(l, r))
    }
    #[inline]
    pub(crate) fn susp(&mut self, f: u32, a: u32) -> u32 {
        self.mk(Node::Susp(f, a))
    }

    // ── scoped reclamation (Session.beginScope / endScope) ──
    /// Open a reclamation scope: remember the current node high-water. Everything allocated
    /// after this is reclaimable by the matching `end_scope` unless reachable from its `keep`.
    pub(crate) fn begin_scope(&mut self) {
        self.scopes.push((self.node_count(), self.free_list.clone()));
    }

    /// Reclaim unreachable allocations, including those made in recycled slots.
    /// Nodes live at entry cannot refer to new nodes, so they stop the trace.
    pub(crate) fn end_scope(&mut self, keep: &[u32]) {
        let Some((base, mut holes)) = self.scopes.pop() else { return };
        let top = self.node_count();
        if top == base && holes.len() == self.free_list.len() {
            return;
        }
        let first = holes.first().copied().unwrap_or(base);
        let mut marked = vec![false; (top - first) as usize];
        marked[..(base - first) as usize].fill(true);
        for &id in &holes {
            marked[(id - first) as usize] = false;
        }
        let mut work: Vec<u32> = Vec::new();
        macro_rules! visit {
            ($id:expr) => {{
                let id = $id;
                if id >= first {
                    let i = (id - first) as usize;
                    if !marked[i] {
                        marked[i] = true;
                        work.push(id);
                    }
                }
            }};
        }
        for &k in keep {
            visit!(k);
        }
        // The arena's own permanent roots (in case any landed in-scope).
        visit!(self.tt);
        visit!(self.ff);
        for native in [self.tree_eq_id, self.machine_id] {
            if native != 0 {
                visit!(native);
            }
        }
        while let Some(id) = work.pop() {
            // Recycled slots and new slots both belong to the overlay.
            match unpack(self.nodes[(id - self.base_len) as usize]) {
                Node::Leaf => {}
                Node::Stem(c) => visit!(c),
                Node::Fork(l, r) => {
                    visit!(l);
                    visit!(r);
                }
                Node::Susp(f, a) => {
                    visit!(f);
                    visit!(a);
                }
            }
        }
        let live = |id: u32| id < first || (id < top && marked[(id - first) as usize]);
        let new_top = (base..top).rev().find(|&id| live(id)).map_or(base, |id| id + 1);
        // Old holes precede the new ones. Discard any inner scope's free list.
        holes.retain(|&id| !live(id));
        holes.extend((base..new_top).filter(|&id| !live(id)));
        self.free_list = holes;
        self.nodes.truncate((new_top - self.base_len) as usize);
        self.intern.retain(|slot| live(*slot as u32));
        self.memo.retain(|id| live(id)); // drop only entries touching freed nodes
        self.forced.retain(|&k, v| live(k) && live(*v));
        #[cfg(not(target_arch = "wasm32"))]
        self.morphisms.retain(live);
        if let Some(p) = self.profile.as_mut() {
            p.retain(live);
        }
    }

    #[inline]
    pub(crate) fn has_open_scopes(&self) -> bool {
        !self.scopes.is_empty()
    }

    pub(crate) fn take_free_list(&mut self) -> Vec<u32> {
        std::mem::take(&mut self.free_list)
    }

    pub(crate) fn restore_free_list(&mut self, mut holes: Vec<u32>) {
        if holes.is_empty() {
            return;
        }
        holes.extend(self.free_list.drain(..));
        self.free_list = holes;
    }

    /// Root-preserving compacting GC above `watermark`: traces all nodes reachable from
    /// `roots` and Arena's permanent/native/morphism roots, slides surviving nodes in
    /// `[watermark..node_count)` densely in ascending order (preserving topological order
    /// and hash-consing uniqueness), rebuilds `intern`, and remaps `roots`, `memo`,
    /// `forced`, `morphisms`, and `profile`. Returns the number of reclaimed node slots.
    pub(crate) fn gc_compact(&mut self, watermark: u32, roots: &mut [u32]) -> u32 {
        if !self.scopes.is_empty() {
            return 0;
        }
        debug_assert!(self.open_memo.is_empty());
        let bl = self.base_len;
        let wm = watermark.max(bl).max(3);
        let top = self.node_count();
        if top <= wm {
            return 0;
        }
        let span = (top - wm) as usize;

        // 1. Mark reachable nodes >= wm using a compact bitset.
        let mut marked = vec![0u64; span.div_ceil(64)];
        let mut work: Vec<u32> = Vec::new();
        macro_rules! mark {
            ($id:expr) => {{
                let id = $id;
                if id >= wm && id < top {
                    let i = (id - wm) as usize;
                    let w = i >> 6;
                    let b = 1u64 << (i & 63);
                    if marked[w] & b == 0 {
                        marked[w] |= b;
                        work.push(id);
                    }
                }
            }};
        }
        for &r in roots.iter() {
            mark!(r);
        }
        mark!(self.tt);
        mark!(self.ff);
        if self.tree_eq_id != 0 {
            mark!(self.tree_eq_id);
        }
        if self.machine_id != 0 {
            mark!(self.machine_id);
        }
        #[cfg(not(target_arch = "wasm32"))]
        self.morphisms.for_each_root(|id| {
            mark!(id);
        });
        while let Some(id) = work.pop() {
            match unpack(self.nodes[(id - bl) as usize]) {
                Node::Leaf => {}
                Node::Stem(c) => mark!(c),
                Node::Fork(l, r) => {
                    mark!(l);
                    mark!(r);
                }
                Node::Susp(f, a) => {
                    mark!(f);
                    mark!(a);
                }
            }
        }
        drop(work);

        // 2. Assign dense ascending compacted IDs to surviving nodes >= wm.
        let mut remap = vec![0u32; span];
        let mut next_id = wm;
        for (wi, &bits0) in marked.iter().enumerate() {
            let mut bits = bits0;
            let base_i = wi << 6;
            while bits != 0 {
                let tz = bits.trailing_zeros() as usize;
                bits &= bits - 1;
                remap[base_i + tz] = next_id;
                next_id += 1;
            }
        }
        let new_top = next_id;
        let reclaimed = top - new_top;
        if reclaimed == 0 {
            self.free_list.retain(|&h| h < wm);
            return 0;
        }

        let map_id = |id: u32| -> Option<u32> {
            if id == 0 {
                None
            } else if id < wm {
                Some(id)
            } else if id < top {
                let nid = remap[(id - wm) as usize];
                if nid != 0 { Some(nid) } else { None }
            } else {
                None
            }
        };

        // 3. Collect permanent intern slots (< wm) and drop the old intern table before
        //    allocating the compacted table so peak RSS never holds both tables at once.
        let new_overlay_len = (new_top - bl) as usize;
        let mut perm_slots: Vec<u64> = Vec::with_capacity((wm - bl) as usize);
        for &slot in self.intern.iter() {
            if (slot as u32) < wm {
                perm_slots.push(slot);
            }
        }
        self.intern = HashTable::new();
        let mut new_intern = HashTable::with_capacity(new_overlay_len.max(1 << 16));
        for slot in perm_slots {
            new_intern.insert_unique(slot_hash(slot), slot, |&s| slot_hash(s));
        }
        for (wi, &bits0) in marked.iter().enumerate() {
            let mut bits = bits0;
            let base_i = wi << 6;
            while bits != 0 {
                let tz = bits.trailing_zeros() as usize;
                bits &= bits - 1;
                let i = base_i + tz;
                let old_id = wm + i as u32;
                let new_id = remap[i];
                debug_assert!(new_id <= old_id);
                let old_w = self.nodes[(old_id - bl) as usize];
                let new_w = pack(match unpack(old_w) {
                    Node::Leaf => Node::Leaf,
                    Node::Stem(c) => Node::Stem(map_id(c).expect("live stem child")),
                    Node::Fork(l, r) => Node::Fork(
                        map_id(l).expect("live fork left"),
                        map_id(r).expect("live fork right"),
                    ),
                    Node::Susp(f, a) => Node::Susp(
                        map_id(f).expect("live susp f"),
                        map_id(a).expect("live susp a"),
                    ),
                });
                self.nodes[(new_id - bl) as usize] = new_w;
                let h = word_hash(new_w);
                let tag = (h ^ (h >> 32)) << 32;
                new_intern.insert_unique(slot_hash(tag), tag | new_id as u64, |&s| slot_hash(s));
            }
        }
        self.nodes.truncate(new_overlay_len);
        let target_cap = new_overlay_len.saturating_add(2_500_000).max(1 << 20);
        if self.nodes.capacity() > target_cap.saturating_mul(2) {
            self.nodes.shrink_to(target_cap);
        }
        self.intern = new_intern;
        self.free_list.retain(|&h| h < wm);

        // 4. Remap caller roots and all internal tables referencing node handles.
        for r in roots.iter_mut() {
            if let Some(nr) = map_id(*r) {
                *r = nr;
            }
        }
        self.tt = map_id(self.tt).unwrap_or(self.tt);
        self.ff = map_id(self.ff).unwrap_or(self.ff);
        if self.tree_eq_id != 0 {
            self.tree_eq_id = map_id(self.tree_eq_id).expect("live tree_eq_id");
        }
        if self.machine_id != 0 {
            self.machine_id = map_id(self.machine_id).expect("live machine_id");
        }
        #[cfg(not(target_arch = "wasm32"))]
        self.morphisms.remap(map_id);
        if !self.forced.is_empty() {
            let mut nf = FxHashMap::default();
            for (&k, &v) in &self.forced {
                if let (Some(nk), Some(nv)) = (map_id(k), map_id(v)) {
                    nf.insert(nk, nv);
                }
            }
            self.forced = nf;
        }
        self.memo.remap(map_id);
        if let Some(p) = self.profile.as_mut() {
            p.remap(map_id);
        }
        reclaimed
    }

    /// Label `handle` as definition `centre` taking `arity` arguments (turns profiling on).
    pub(crate) fn profile_label(&mut self, handle: u32, centre: u32, arity: u32) {
        let now = self.interactions;
        self.profile.get_or_insert_with(|| Box::new(Profile::new(now))).label(handle, centre, arity);
    }

    // ── persistent reduction cache (snapshot load/save) ──
    /// Tiered memo lookup: the frozen tier's facts (charging a first hit's cold cost),
    /// then the live map (never charged: a cold run hits its live memo the same way).
    #[inline]
    pub(crate) fn memo_lookup(&mut self, f: u32, x: u32) -> Option<u32> {
        if let Some(b) = &self.base {
            if let Some((r, c, slot)) = b.memo_get(f, x) {
                self.frozen_hits += 1;
                let (w, bit) = (slot >> 6, 1u64 << (slot & 63));
                if self.hit[w] & bit == 0 {
                    self.hit[w] |= bit;
                    self.first_hits += 1;
                    self.hit_cost += c as u64;
                }
                return Some(r);
            }
        }
        self.memo.get(f, x)
    }

    /// Cold-equivalent add-on: the fork-dispatches a run with NO snapshot would have spent
    /// on the facts this warm run got as frozen hits. EXACT for persisted facts — a hit fact
    /// contributes its (inclusive) cold cost only when NO ancestor is also hit, since an
    /// ancestor hit already accounts for its whole fresh subtree, so nothing double-counts.
    /// `interactions + predicted_cold_add()` is the predicted cold step count. One memoized
    /// up-walk per hit fact over the parent forest; computed on demand, not on the hot path.
    pub(crate) fn predicted_cold_add(&self) -> u64 {
        let b = match &self.base {
            Some(b) => b,
            None => return 0,
        };
        let cap = b.memo_cap();
        // dom[s]: 0 unknown, 1 = no hit strict-ancestor (s is maximal), 2 = has a hit ancestor.
        let mut dom = vec![0u8; cap];
        let hit_at = |s: usize| self.hit[s >> 6] & (1u64 << (s & 63)) != 0;
        let mut add: u64 = 0;
        let mut path: Vec<usize> = Vec::new();
        for word in 0..self.hit.len() {
            let mut bits = self.hit[word];
            while bits != 0 {
                let s = word * 64 + bits.trailing_zeros() as usize;
                bits &= bits - 1;
                path.clear();
                let mut cur = s;
                let verdict = loop {
                    let p = b.memo_parent(cur);
                    if p == snapshot::NO_PARENT {
                        break 1u8;
                    }
                    let pj = p as usize;
                    if hit_at(pj) {
                        break 2u8;
                    }
                    if dom[pj] != 0 {
                        break dom[pj];
                    }
                    path.push(cur);
                    cur = pj;
                };
                dom[cur] = verdict;
                for &n in &path {
                    dom[n] = verdict;
                }
                if verdict == 1 {
                    add += b.memo_cost(s) as u64;
                }
            }
        }
        add
    }

    /// Adopt a snapshot as the frozen base tier. Only legal on a pristine session
    /// (bootstrap nodes only, no scopes/holes); the snapshot's bootstrap prefix is
    /// verified so LEAF/tt/ff ids line up by construction. Returns (nodes, memo entries).
    pub(crate) fn load_snapshot(&mut self, path: &str, stamp: &[u8]) -> Result<(u32, u32), String> {
        if self.base.is_some() || !self.scopes.is_empty() || !self.free_list.is_empty() {
            return Err("session is not pristine".into());
        }
        if self.nodes.len() != 3 || self.tree_eq_id != 0 {
            return Err("session already has interned nodes".into());
        }
        let b = snapshot::load(path, stamp)?;
        if b.nodes.len() < 3
            || b.nodes[LEAF_ID as usize] != pack(Node::Leaf)
            || b.nodes[self.ff as usize] != pack(Node::Stem(LEAF_ID))
        {
            return Err("snapshot bootstrap prefix mismatch".into());
        }
        let memo_n = b.memo_len();
        self.base_len = b.node_len();
        self.hit = vec![0u64; b.memo_cap().div_ceil(64)];
        self.base = Some(b);
        self.nodes.clear();
        self.intern.clear();
        Ok((self.base_len, memo_n))
    }

    /// Persist the arena (frozen base + overlay), COMPACTED: live ids (the interned
    /// set — hash-consing guarantees an interned node's children are interned) remap
    /// densely, dropping every hole, and only memo entries whose recomputation cost
    /// is ≥ `min_cost` fork-dispatches persist (cheap facts are cheaper to recompute
    /// than to store/load; the run's live memo keeps everything regardless). Callers
    /// snapshot at a quiet point (post-endScope). Skips writing when the run added
    /// nothing durable — the converged fixed point.
    pub(crate) fn save_snapshot(&mut self, path: &str, stamp: &[u8], min_cost: u32) -> Result<SaveOutcome, String> {
        if !self.memo.records_costs() {
            return Err("memo costs were not recorded (call record_costs before reducing)".into());
        }
        let overlay_live = self.nodes.len() - self.free_list.len();
        let new_facts = self.memo.iter().filter(|&(_, _, _, c, _, _)| c >= min_cost).count();
        if self.base.is_some() && overlay_live == 0 && new_facts == 0 {
            return Ok(SaveOutcome::Unchanged);
        }
        // Live ids, ascending (keeps the bootstrap prefix 0/1/2 fixed): the reserved
        // sentinel + frozen ∪ live intern. Frozen and overlay id ranges are disjoint.
        let mut interned: Vec<u32> = self.base.as_ref().map(|b| b.intern_iter().collect()).unwrap_or_default();
        interned.extend(self.intern.iter().map(|&slot| slot as u32));
        interned.sort_unstable();
        let mut live: Vec<u32> = Vec::with_capacity(interned.len() + 1);
        live.push(0);
        live.extend_from_slice(&interned);
        let mut remap: Vec<u32> = vec![u32::MAX; self.node_count() as usize];
        for (new_id, &old) in live.iter().enumerate() {
            remap[old as usize] = new_id as u32;
        }
        let words: Vec<u64> = live
            .iter()
            .map(|&old| {
                pack(match self.node(old) {
                    Node::Leaf => Node::Leaf,
                    Node::Stem(c) => Node::Stem(remap[c as usize]),
                    Node::Fork(l, r) => Node::Fork(remap[l as usize], remap[r as usize]),
                    Node::Susp(f, a) => Node::Susp(remap[f as usize], remap[a as usize]),
                })
            })
            .collect();
        let frozen_memo: Vec<(u32, u32, u32, u32, u32, u32)> =
            self.base.as_ref().map(|b| b.memo_iter().collect()).unwrap_or_default();
        let live_memo: Vec<(u32, u32, u32, u32, u32, u32)> = self.memo.iter().collect();
        let m = |id: u32| remap[id as usize];
        // Parent id, remapped; 0 (root) stays 0, and a parent whose node did not survive
        // compaction degrades to a root (its cost is then re-attributed by the walk).
        let mp = |id: u32| {
            if id == 0 || (id as usize) >= remap.len() {
                0
            } else {
                let r = remap[id as usize];
                if r == u32::MAX {
                    0
                } else {
                    r
                }
            }
        };
        snapshot::save(
            path,
            stamp,
            words,
            interned.iter().map(|&id| m(id)),
            frozen_memo
                .into_iter()
                .chain(live_memo)
                .filter(|&(f, x, r, c, _, _)| {
                    c >= min_cost && m(f) != u32::MAX && m(x) != u32::MAX && m(r) != u32::MAX
                })
                .map(|(f, x, r, c, pf, px)| (m(f), m(x), m(r), c, mp(pf), mp(px))),
        )
        .map(|(n, e)| SaveOutcome::Saved(n, e))
    }
}

#[test]
fn scoped_reclamation_tracks_reused_slots() {
    let mut a = Arena::new();
    let k = a.stem(LEAF_ID);
    a.begin_scope();
    let junk = a.stem(k);
    a.fork(junk, junk);
    let root = a.fork(k, LEAF_ID);
    a.end_scope(&[root]);
    let top = a.node_count();
    assert_eq!(a.free_count(), 2);

    // Both allocations fit below the watermark. Only the inner survivor
    // remains live until its parent scope closes.
    a.begin_scope();
    a.begin_scope();
    let child = a.stem(root);
    a.fork(child, child);
    assert_eq!(a.node_count(), top);
    a.end_scope(&[child]);
    assert_eq!(a.free_count(), 1);
    assert_eq!(a.stem(root), child);
    a.end_scope(&[]);
    assert_eq!(a.free_count(), 2);

    // A new high slot can also reach a child in a recycled low slot.
    a.begin_scope();
    let child = a.stem(root);
    a.fork(root, root);
    let parent = a.fork(child, root);
    a.end_scope(&[parent]);
    assert_eq!(a.free_count(), 1);
    assert_eq!(a.stem(root), child);
    assert_eq!(a.fork(child, root), parent);
}
