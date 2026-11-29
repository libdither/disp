//! The native N-API Session backend: rust-eager's `EagerSession`, ported as `JitSession`
//! (same methods, same sentinels), plus the lifted tier's switches (`setJitMode`,
//! `enableHeat`, `jitCompile`, `jitStats`). A new session runs native code by default
//! (`Arena::new_jit`: lift after 1024 calls, `EAGER_JIT_TIER_UP` overrides). The point is the ceiling:
//! the wasm Session is capped at the wasm32 4 GiB linear-memory address space (the wall the
//! auto-verify check hits today); native runs in host RAM, with -O3 and no wasm sandbox tax
//! on the reduce hot loop.
//!
//! Why a class, not the wasm `thread_local` arena: a `.node` addon is loaded once per
//! process, so a global arena would alias every Session. The class owns one `Arena` per JS
//! instance; napi's finalizer drops it when the JS object is collected — `dispose()` just
//! releases the reference. That matches the wasm one-instance-per-session model (drop the
//! whole arena; no per-handle free).
//!
//! napi-derive lowercases method names to camelCase (`load_ternary` → `loadTernary`), which
//! is what `src/eval/rust-eager-native.ts` calls. Handles stay `u32` (plain JS numbers);
//! the eager-apply exhaustion sentinel is `u32::MAX` = JS `4294967295` (NOT the wasm path's
//! signed `-1`, since napi returns `u32` unsigned).

use crate::arena::{Arena, Halt, Node, SaveOutcome, LEAF_ID};
use crate::ir::JitMode;
use napi_derive::napi;

/// One session = one owned hash-consed arena (the per-instance analogue of the wasm
/// `thread_local! ARENA`).
#[napi]
pub struct JitSession {
    arena: Arena,
}

#[napi]
impl JitSession {
    #[napi(constructor)]
    #[allow(clippy::new_without_default)]
    pub fn new() -> Self {
        let mut arena = Arena::new_jit();
        if let Some(t) = std::env::var("EAGER_JIT_TIER_UP").ok().and_then(|v| v.parse().ok()) {
            arena.jit.tier_up_calls = t;
        }
        JitSession { arena }
    }

    // ── term algebra (Session.leaf / stem / fork) ──
    #[napi]
    pub fn leaf(&self) -> u32 {
        LEAF_ID
    }
    #[napi]
    pub fn stem(&mut self, child: u32) -> u32 {
        self.arena.stem(child)
    }
    #[napi]
    pub fn fork(&mut self, left: u32, right: u32) -> u32 {
        self.arena.fork(left, right)
    }

    // ── computation (Session.apply) ──
    /// EAGER apply — fully normalize `apply(f, x)`. Returns `u32::MAX` (JS 4294967295) on
    /// budget exhaustion (the host treats it as the sentinel, like the wasm `-1`) and
    /// `u32::MAX - 1` when an application re-entered itself (a certain loop).
    #[napi]
    pub fn apply(&mut self, f: u32, x: u32, budget: u32) -> u32 {
        let mut b = budget as i64;
        match self.arena.reduce(f, x, &mut b) {
            Ok(h) => h,
            Err(Halt::Budget) => u32::MAX,
            Err(Halt::Loop) => u32::MAX - 1,
        }
    }
    /// M1 lazy apply: build `Susp(f, x)` in O(1), forced on demand by the next observation.
    #[napi]
    pub fn apply_lazy(&mut self, f: u32, x: u32) -> u32 {
        self.arena.susp(f, x)
    }
    /// Register the `tree_eq` definition's handle (Session.recognizeNative) for the O(1)
    /// hash-cons fast-path.
    #[napi]
    pub fn recognize_tree_eq(&mut self, handle: u32) {
        self.arena.tree_eq_id = handle;
    }
    /// Register `m_advance`'s handle (lib/machine.disp) for the native stepper (machine.rs).
    #[napi]
    pub fn recognize_machine(&mut self, handle: u32) {
        self.arena.recognize_machine(handle);
    }

    // ── the lifted tier ──
    /// `0` interpreter only, `1` lifted code through the IR evaluator, `2` native (default).
    #[napi]
    pub fn set_jit_mode(&mut self, mode: u32) {
        self.arena.jit.mode = match mode {
            1 => JitMode::Ir,
            2 => JitMode::Native,
            _ => JitMode::Off,
        };
    }
    /// Count per-handle heat; with a mode on, handles past `tier_up_calls` calls get lifted.
    #[napi]
    pub fn enable_heat(&mut self, tier_up_calls: u32) {
        self.arena.enable_heat();
        self.arena.jit.tier_up_calls = tier_up_calls;
    }
    /// Lift `handle` now (and compile it to machine code in native mode). `true` when it
    /// has code afterwards.
    #[napi]
    pub fn jit_compile(&mut self, handle: u32) -> bool {
        if self.arena.jit.mode == JitMode::Native {
            self.arena.jit_compile_native(handle)
        } else {
            self.arena.jit_compile(handle).is_some()
        }
    }
    /// JIT counters: `[compiled, reoptimized, entries, self_loops, direct_calls,
    /// dynamic_calls, pic_hits, memo_hits]` (`compiled` counts native compiles in native
    /// mode, lifts otherwise).
    #[napi]
    pub fn jit_stats(&self) -> Vec<f64> {
        self.arena.jit_stats().iter().map(|&n| n as f64).collect()
    }

    // ── cost centres (run.ts --stats-defs; see profile.rs) ──
    /// Label a definition's handle as centre `centre` (≥ 1) taking `arity` arguments.
    #[napi]
    pub fn profile_label(&mut self, handle: u32, centre: u32, arity: u32) {
        self.arena.profile_label(handle, centre, arity);
    }
    /// `[inclusive, self, memo hits, memo misses]` per centre, flattened; centre 0 is the
    /// steps under no label. Empty when nothing was labelled.
    #[napi]
    pub fn profile_report(&mut self) -> Vec<f64> {
        let now = self.arena.interactions;
        self.arena.profile.as_mut().map_or_else(Vec::new, |p| p.report(now))
    }

    // ── memory knobs ──
    /// Size the eager apply memo's cache to about `n` slots (0 = default; see memo.rs).
    #[napi]
    pub fn set_memo_limit(&mut self, n: u32) {
        self.arena.memo.set_limit(n as usize);
        self.arena.jit.clear_memo2();
    }
    /// Keep each memo entry's cold cost and parent, which `save_snapshot` needs. Call it
    /// before reducing anything; without it the memo stores results only.
    #[napi]
    pub fn record_costs(&mut self) {
        self.arena.memo.record_costs();
    }
    /// Drop the re-derivable caches (apply memo + susp WHNF memo); live trees untouched.
    #[napi]
    pub fn clear_caches(&mut self) {
        let node_hw = self.arena.node_count();
        self.arena.memo.clear(node_hw);
        self.arena.forced.clear();
        self.arena.forced.shrink_to_fit();
        self.arena.jit.clear_memo2();
    }

    // ── persistent reduction cache (Session.loadSnapshot / saveSnapshot) ──
    /// Adopt a snapshot file as the frozen base tier (pristine sessions only; `stamp`
    /// mismatch — a different evaluator build — is a clean refusal). 1 = loaded.
    #[napi]
    pub fn load_snapshot(&mut self, path: String, stamp: String) -> bool {
        self.arena.load_snapshot(&path, stamp.as_bytes()).is_ok()
    }
    /// Persist the arena + memo (frozen ∪ live), compacted, keeping entries costing
    /// ≥ `min_cost` fork-dispatches. 1 = saved, 0 = skipped (nothing durable added
    /// — the converged fixed point), -1 = error.
    #[napi]
    pub fn save_snapshot(&mut self, path: String, stamp: String, min_cost: u32) -> i32 {
        match self.arena.save_snapshot(&path, stamp.as_bytes(), min_cost) {
            Ok(SaveOutcome::Saved(..)) => 1,
            Ok(SaveOutcome::Unchanged) => 0,
            Err(_) => -1,
        }
    }
    /// Frozen-memo hits this session (the snapshot's realized value; f64 for JS).
    #[napi]
    pub fn frozen_hits(&self) -> f64 {
        self.arena.frozen_hits as f64
    }
    /// Distinct frozen facts hit this session (telemetry).
    #[napi]
    pub fn first_hits(&self) -> f64 {
        self.arena.first_hits as f64
    }
    /// INCLUSIVE cold add-on: every hit fact's cost summed (double-counts nested facts).
    /// Kept for telemetry; `predicted_cold_add` is the exact figure.
    #[napi]
    pub fn hit_cost(&self) -> f64 {
        self.arena.hit_cost as f64
    }
    /// EXACT cold add-on: `interactions() + predicted_cold_add()` is what this warm run
    /// would have cost with no snapshot (maximal-hit accounting; see arena.rs).
    #[napi]
    pub fn predicted_cold_add(&self) -> f64 {
        self.arena.predicted_cold_add() as f64
    }

    // ── interchange (Session.loadTernary / dumpTernary) — native strings, no ptr/len
    //    marshalling: napi copies the JS string in and the result String out directly. ──
    #[napi]
    pub fn load_ternary(&mut self, s: String) -> u32 {
        let mut i = 0usize;
        self.arena.parse(s.as_bytes(), &mut i)
    }
    /// Force full NF, serialize to ternary. `null` (None) on budget exhaustion.
    #[napi]
    pub fn dump_ternary(&mut self, h: u32, budget: u32) -> Option<String> {
        let mut b = budget as i64;
        let mut out: Vec<u8> = Vec::new();
        if self.arena.dump_emit(h, &mut out, &mut b).is_err() {
            return None;
        }
        // ternary output is ASCII '0'/'1'/'2' — always valid UTF-8.
        Some(String::from_utf8(out).unwrap_or_default())
    }

    // ── observations ──
    /// WHNF classify: `0`=leaf `1`=stem `2`=fork; `-1` on exhaustion (or a stuck susp).
    #[napi]
    pub fn classify(&mut self, h: u32, budget: u32) -> i32 {
        let mut b = budget as i64;
        match self.arena.whnf(h, &mut b) {
            Ok(w) => match self.arena.node(w) {
                Node::Leaf => 0,
                Node::Stem(_) => 1,
                Node::Fork(..) => 2,
                Node::Susp(..) => -1,
            },
            Err(_) => -1,
        }
    }
    /// Left child of a WHNF node (stem child / fork left); assumes a preceding `classify`.
    #[napi]
    pub fn child0(&mut self, h: u32) -> u32 {
        match self.whnf_node(h) {
            Node::Stem(c) => c,
            Node::Fork(l, _) => l,
            _ => LEAF_ID,
        }
    }
    /// Right child of a WHNF fork (else leaf).
    #[napi]
    pub fn child1(&mut self, h: u32) -> u32 {
        match self.whnf_node(h) {
            Node::Fork(_, r) => r,
            _ => LEAF_ID,
        }
    }
    /// NF equality: `0`=false `1`=true `2`=budget exhausted (host checks `> 1`).
    #[napi]
    pub fn equal(&mut self, a: u32, b: u32, budget: u32) -> u32 {
        let mut bud = budget as i64;
        match self.arena.equal(a, b, &mut bud) {
            Ok(true) => 1,
            Ok(false) => 0,
            Err(_) => 2,
        }
    }
    /// Total interactions this session (the backend budget unit). `f64` ⇒ a plain JS number.
    #[napi]
    pub fn interactions(&self) -> f64 {
        self.arena.interactions as f64
    }
    /// `--stats` counters, in order: calls, maxStack, leaf, stem, K, S, triage leaf/stem/fork,
    /// treeEq, memo hits, memo misses, memo writes, live memo entries.
    #[napi]
    pub fn counters(&self) -> Vec<f64> {
        let c = &self.arena.counters;
        [c.calls, c.max_stack, c.leaf, c.stem, c.k, c.s, c.triage_leaf, c.triage_stem, c.triage_fork,
         c.tree_eq, c.memo_hits, c.memo_misses, c.memo_writes, self.arena.memo.len() as u64]
            .iter()
            .map(|&n| n as f64)
            .collect()
    }
    /// Live node high-water (for observing reclamation / memory pressure).
    #[napi]
    pub fn node_count(&self) -> u32 {
        self.arena.node_count()
    }
    /// Reusable holes freed by `endScope` (live nodes = nodeCount − freeCount).
    #[napi]
    pub fn free_count(&self) -> u32 {
        self.arena.free_count()
    }

    // ── scoped reclamation (Session.beginScope / endScope) ──
    /// Mark a reclamation point: nodes allocated after this are reclaimable by the matching
    /// `endScope` unless reachable from its `keep` set.
    #[napi]
    pub fn begin_scope(&mut self) {
        self.arena.begin_scope();
    }
    /// Close the innermost scope: free every node allocated in it that is NOT reachable from
    /// `keep` (the handles to preserve). Survivors keep their ids; freed slots are reused.
    #[napi]
    pub fn end_scope(&mut self, keep: Vec<u32>) {
        self.arena.end_scope(&keep);
    }
}

impl JitSession {
    /// WHNF `h`, then read its node (the host calls `classify` first, so usually a cache hit).
    fn whnf_node(&mut self, h: u32) -> Node {
        let mut b = i64::MAX;
        let w = self.arena.whnf(h, &mut b).unwrap_or(LEAF_ID);
        self.arena.node(w)
    }
}
