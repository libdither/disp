//! The session arena: hash-consed `Node`s + the term algebra (`leaf`/`stem`/`fork`/
//! `susp`). A port of rust-eager's arena (same packed layout, ids and scope discipline),
//! plus the side tables the lifted tier reads: the tier-0 `HeatTable` and the `JitState`
//! code table, both pruned by `end_scope` alongside the memo.
//!
//! With hash-consing the formal net collapses to a tree reducer: producers
//! (`Leaf`/`Stem`/`Fork`/`Susp`=`P`) are interned nodes; the consumers (`A`/`T₁`/`T₂`/
//! `δ`/`ε`) are the control flow of the reducers (see `reduce`), not stored agents.
//! `δˢ` (structural copy) = sharing a hash-cons reference (free); `δⁿ` at-most-once =
//! the `forced` memo cell on a shared `Susp`. (tc-net.typ §Agents / §Implementation Note.)

use hashbrown::HashTable;
use rustc_hash::{FxHashMap, FxHasher};
use crate::interp::HeatTable;
use crate::ir::JitState;
use crate::memo::Memo;
use crate::profile::Profile;
use crate::snapshot::{self, FrozenBase};
use std::hash::{Hash, Hasher};

/// A producer node (tc-net.typ §Agents). `Leaf`/`Stem`/`Fork` are constructors;
/// `Susp(f,a)` is the suspended application `P(f,a)` — the call-by-need parking point.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum Node {
    Leaf,
    Stem(u32),
    Fork(u32, u32),
    Susp(u32, u32),
}

/// LEAF is handle 1, not 0: handle 0 is a reserved null sentinel so that NO valid
/// handle is JS-falsy. The host elaborator (`src/compile.ts`) tests handles with
/// truthiness (`entry?.tree ? …`); a `0` LEAF handle would read as "absent" → spurious
/// "unresolved free variable". Reserving 0 makes every real handle ≥ 1 (truthy).
pub(crate) const LEAF_ID: u32 = 1;

/// Why a reduction stopped early, threaded as `Err` through the reducers so the FFI
/// boundary can return a sentinel instead of trapping: the budget ran out, or an eager
/// application re-entered itself while still open (it can never finish; see `reduce`).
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

/// Rule and memo counters for `--stats` (the same fields src/core/tree.ts reports).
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
    /// Eager apply memo (M0): `apply(f,a)` is a pure function of `(f,a)`, and
    /// hash-consing makes `(f,a)` a complete key. Backend-abstracted (see `memo.rs`):
    /// default FxHashMap+clear, or `memo-quickcache`/`memo-clock` bounded self-evicting.
    pub(crate) memo: Memo,
    /// Reduction counter = fork-dispatches (the budget unit; eager-`steps`-equivalent,
    /// reported via stats). Leaf/stem builds and the tree_eq fast-path are O(1) and
    /// uncounted, matching src/core/tree.ts.
    pub(crate) interactions: u64,
    pub(crate) counters: Counters,
    /// The `tree_eq` definition's handle, registered via `recognizeNative` (0 = unset).
    /// When set, `apply(tree_eq, a) b` is intercepted as the O(1) hash-cons structural
    /// compare (the two-stage susp scheme), so conversion checking is cheap — without
    /// it, in-language `tree_eq` makes kernel verification blow the host's apply budget.
    pub(crate) tree_eq_id: u32,
    /// `m_advance`'s handle (lib/machine.disp), registered via `recognizeNative` (0 = unset):
    /// `apply(m_advance, m) k` is answered by `step_machine` (machine.rs).
    pub(crate) machine_id: u32,
    /// Bool `true`/`false` (the tree_eq fast-path results), built once at session
    /// init: raw shapes `△` / `△ △` per TYPE_THEORY §2.7 (Scott until 2026-07-07).
    pub(crate) tt: u32,
    pub(crate) ff: u32,
    /// Scoped-reclamation watermark stack (`begin_scope`/`end_scope`). Each entry is the node
    /// high-water at a scope's start; `end_scope(keep)` reclaims everything allocated in the
    /// scope that is NOT reachable from `keep`. Empty = no active scope.
    scopes: Vec<u32>,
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
    /// Tier-0 per-handle call and memo counts, on once `enable_heat` runs (see interp.rs).
    pub(crate) heat: Option<Box<HeatTable>>,
    /// Lifted code keyed by handle, plus the tier switch (see ir/mod.rs). Never read by
    /// reflection: a handle's tree in `nodes` is the only thing triage and tree_eq see.
    pub(crate) jit: JitState,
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
            heat: None,
            jit: JitState::default(),
        };
        // index 0: reserved null sentinel (never interned, never returned) so no valid
        // handle is JS-falsy — see LEAF_ID.
        a.nodes.push(pack(Node::Leaf));
        let id = a.mk(Node::Leaf); // real LEAF interned at index 1
        debug_assert_eq!(id, LEAF_ID);
        // Bool true/false — the exact trees the prelude's `true := t` and
        // `false := t t` compile to (raw shapes per TYPE_THEORY §2.7). Mirror
        // src/core/tree.ts TREE_TRUE/TREE_FALSE: true = LEAF, false = stem(LEAF).
        // (Scott K K / K (K I) until 2026-07-07 — the §2.7 polarity migration.)
        let l = LEAF_ID;
        a.tt = l; // true = △
        a.ff = a.stem(l); // false = △ △ (K's tree)
        a
    }

    /// A session with the native tier on: heat counting, and tier-up from 1024 calls (see
    /// `jit::compile_at`).
    pub(crate) fn new_jit() -> Self {
        let mut a = Arena::new();
        a.jit.mode = crate::ir::JitMode::Native;
        a.jit.tier_up_calls = crate::ir::TIER_UP_CALLS;
        a.enable_heat();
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
        unpack(self.node_word(id))
    }
    /// The packed word of `id` (`[tag:2][child0:31][child1:31]`), for lifted code that
    /// decodes nodes itself.
    #[inline]
    pub(crate) fn node_word(&self, id: u32) -> u64 {
        if id < self.base_len {
            self.base.as_ref().unwrap().nodes[id as usize]
        } else {
            self.nodes[(id - self.base_len) as usize]
        }
    }
    /// The overlay node table (ids `base_len..`); valid until the next allocation.
    #[inline]
    pub(crate) fn nodes_ptr(&self) -> *const u64 {
        self.nodes.as_ptr()
    }
    #[inline]
    pub(crate) fn nodes_len(&self) -> usize {
        self.nodes.len()
    }
    /// First overlay id (0 without a snapshot): overlay id `i` lives at `nodes_ptr()[i - base_len]`.
    #[inline]
    pub(crate) fn base_len(&self) -> u32 {
        self.base_len
    }
    /// The frozen base's node table (null without a snapshot): id `i < base_len` lives at
    /// `base_ptr()[i]`.
    #[inline]
    pub(crate) fn base_ptr(&self) -> *const u64 {
        self.base.as_ref().map_or(std::ptr::null(), |b| b.nodes.as_ptr())
    }
    /// Ids below this survive every scope that can still close: the outermost open scope's
    /// start, or (with none open) everything allocated so far.
    #[inline]
    pub(crate) fn scope_floor(&self) -> u32 {
        self.scopes.first().copied().unwrap_or(u32::MAX)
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
        self.scopes.push(self.node_count());
    }

    /// Close the innermost scope: reclaim every node allocated in it that is NOT reachable
    /// from `keep` (a mark-sweep over `[base, top)`). Survivors keep their ids (non-moving);
    /// interior dead slots go to the free list, the trailing dead run is truncated, and the
    /// intern/memo/forced caches drop entries touching freed nodes (kept entries stay valid).
    /// Nodes below `base` (older scopes / the permanent base) are never touched — and by
    /// construction-order immutability they can't reference anything in `[base, top)`, so they
    /// need no marking. A no-op if `keep` is complete-but-empty: the scope fully rolls back.
    pub(crate) fn end_scope(&mut self, keep: &[u32]) {
        let base = match self.scopes.pop() {
            Some(b) => b,
            None => return,
        };
        let top = self.node_count();
        if top <= base {
            return; // nothing allocated in the scope
        }
        let span = (top - base) as usize;
        let mut marked = vec![false; span];
        let mut work: Vec<u32> = Vec::new();
        // Mark a node IN-SCOPE (>= base); below-base nodes are permanent and stop the trace.
        macro_rules! visit {
            ($id:expr) => {{
                let id = $id;
                if id >= base {
                    let i = (id - base) as usize;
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
        if self.tree_eq_id != 0 {
            visit!(self.tree_eq_id);
        }
        if self.machine_id != 0 {
            visit!(self.machine_id);
        }
        while let Some(id) = work.pop() {
            // In-scope ids only (>= base >= base_len), so plain overlay reads.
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
        // new_top = one past the highest surviving id (the trailing dead run is truncated).
        let mut new_top = base;
        for i in (0..span).rev() {
            if marked[i] {
                new_top = base + i as u32 + 1;
                break;
            }
        }
        // Interior dead slots (< new_top, unmarked) become reusable holes.
        for id in base..new_top {
            if !marked[(id - base) as usize] {
                self.free_list.push(id);
            }
        }
        self.nodes.truncate((new_top - self.base_len) as usize);
        // A node id survives iff it is below base (permanent) or a marked survivor.
        let live = |id: u32| id < base || (id < new_top && marked[(id - base) as usize]);
        self.intern.retain(|slot| live(*slot as u32));
        self.memo.retain(|id| live(id)); // drop only entries touching freed nodes
        self.forced.retain(|&k, v| live(k) && live(*v));
        if let Some(p) = self.profile.as_mut() {
            p.retain(live);
        }
        if let Some(h) = self.heat.as_mut() {
            h.retain(live);
        }
        self.jit.retain(live);
    }

    /// Run `f` (a compile-time reduction) without leaving a trace in the session: the
    /// open-memo spine, counters, frozen-hit telemetry, cost centres, heat and the JIT tier
    /// are saved and restored, so a lift never perturbs `--stats` or `cold_equiv`. The memo
    /// and intern table do keep what it computed (pure facts and real nodes).
    pub(crate) fn detached<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let open = std::mem::take(&mut self.open_memo);
        let profile = self.profile.take();
        let heat = self.heat.take();
        let mode = std::mem::take(&mut self.jit.mode);
        let (interactions, counters) = (self.interactions, self.counters);
        let (frozen_hits, first_hits, hit_cost) = (self.frozen_hits, self.first_hits, self.hit_cost);
        let hit = self.base.is_some().then(|| self.hit.clone());
        let r = f(self);
        self.open_memo = open;
        self.profile = profile;
        self.heat = heat;
        self.jit.mode = mode;
        (self.interactions, self.counters) = (interactions, counters);
        (self.frozen_hits, self.first_hits, self.hit_cost) = (frozen_hits, first_hits, hit_cost);
        if let Some(h) = hit {
            self.hit = h;
        }
        r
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
