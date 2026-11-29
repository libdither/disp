//! The tier-0 interpreter: rust-eager's reducers, ported unchanged, plus the per-handle
//! `HeatTable` and the one dispatch hook (`jit_hook`) where lifted code takes over a fork
//! application. Two strategies over the hash-consed arena:
//!
//! - **M0 (eager):** `reduce(f,a)` fully normalizes `apply(f,a)` to a value — the
//!   elaboration-conformance mode (disp's elaborator is eager-normative). An iterative
//!   explicit-stack machine (a port of `src/core/tree.ts apply`): native recursion would
//!   overflow on the kernel's deep reduction spines (tens of millions deep).
//! - **M1 (lazy / call-by-need):** `force` drives WHNF on demand, memoizing every
//!   visited `Susp` (`δⁿ` at-most-once, Theorem 6). Off the production Session path
//!   (which wires eager `tc_apply`); kept + validated so M2 inherits a live M1 core.

use crate::arena::{Arena, Halt, Node, R};
use crate::ir::JitMode;

/// Tier-0 counts for one fork handle in head position.
#[derive(Default, Clone, Copy, Debug)]
pub(crate) struct Heat {
    pub(crate) calls: u32,
    pub(crate) memo_hits: u32,
    pub(crate) memo_misses: u32,
}

impl Heat {
    /// Whether an entry probe would pay: at least one call in twenty hits the memo.
    pub(crate) fn memo_pays(&self) -> bool {
        self.calls > 0 && self.memo_hits.saturating_mul(20) >= self.calls
    }
}

/// Address bits of the heat table: 2^14 slots of 16 bytes (256 KiB, L2-resident).
const HEAT_BITS: u32 = 14;
/// Heat samples one fork dispatch in this many (see `Arena::heat_mask`).
const HEAT_STRIDE: u32 = 8;

/// Per-handle heat for S/triage fork heads (K heads are never memoized, so not counted).
/// Direct-mapped: each handle hashes to one `[handle, calls, memo_hits, memo_misses]` slot,
/// and a different handle landing there takes it over from zero. Fixed size, no probing.
pub(crate) struct HeatTable {
    slots: Box<[[u32; 4]]>,
}

impl Default for HeatTable {
    fn default() -> Self {
        HeatTable { slots: vec![[0u32; 4]; 1 << HEAT_BITS].into_boxed_slice() }
    }
}

impl HeatTable {
    #[inline]
    fn slot(h: u32) -> usize {
        (h.wrapping_mul(0x9E37_79B1) >> (32 - HEAT_BITS)) as usize
    }

    #[inline]
    pub(crate) fn record(&mut self, h: u32, hit: bool) {
        let s = &mut self.slots[Self::slot(h)];
        if s[0] != h {
            *s = [h, 0, 0, 0];
        }
        s[1] = s[1].saturating_add(1);
        let i = if hit { 2 } else { 3 };
        s[i] = s[i].saturating_add(1);
    }

    #[inline]
    pub(crate) fn get(&self, h: u32) -> Heat {
        let s = self.slots[Self::slot(h)];
        if s[0] == h && h != 0 {
            Heat { calls: s[1], memo_hits: s[2], memo_misses: s[3] }
        } else {
            Heat::default()
        }
    }

    /// The `n` most-called handles, hottest first.
    pub(crate) fn hottest(&self, n: usize) -> Vec<(u32, Heat)> {
        let mut v: Vec<(u32, Heat)> = self
            .slots
            .iter()
            .filter(|s| s[0] != 0)
            .map(|s| (s[0], Heat { calls: s[1], memo_hits: s[2], memo_misses: s[3] }))
            .collect();
        v.sort_unstable_by(|a, b| b.1.calls.cmp(&a.1.calls).then(a.0.cmp(&b.0)));
        v.truncate(n);
        v
    }

    /// Clear slots whose handle a scoped reclamation freed (their ids get reused).
    pub(crate) fn retain(&mut self, live: impl Fn(u32) -> bool) {
        for s in self.slots.iter_mut() {
            if s[0] != 0 && !live(s[0]) {
                *s = [0; 4];
            }
        }
    }
}

/// Continuation frame for the iterative eager reducer — the reduction spine lives on
/// this explicit `Vec` rather than the native stack.
enum Cont {
    /// result → `apply(result, arg)`
    ApplyTo(u32),
    /// result → `apply(func, result)`
    ApplyResultTo(u32),
    /// memoize `apply(f, x) = result`; carries the interaction counter and the charged
    /// hit-cost counter at frame push so the pop can record the entry's COLD cost: its own
    /// dispatch, everything executed below it, and the cold cost of every frozen fact hit
    /// inside it — what a run with no snapshot would spend on it (cost-weighted persistence
    /// and the warm run's cold-equivalent step count both read it).
    Memo(u32, u32, u64, u64),
    /// S-rule tail: `result` is `c x`; carry `(b, orig_x)` to finish `(c x)(b x)`
    SAfterCx(u32, u32),
}

impl Arena {
    /// Start counting per-handle heat (tier-0 profiling for tier-up and the memo gate).
    pub(crate) fn enable_heat(&mut self) {
        self.heat.get_or_insert_with(Default::default);
    }

    /// Heat records one fork dispatch (of each of memo hit and miss) in `heat_mask() + 1`:
    /// one in 8, or every one when the tier-up point is below 8 calls.
    #[inline]
    pub(crate) fn heat_mask(&self) -> u64 {
        if self.jit.tier_up_calls < HEAT_STRIDE { 0 } else { HEAT_STRIDE as u64 - 1 }
    }

    /// `f`'s calls so far, estimated from its sampled heat.
    pub(crate) fn heat_calls(&self, f: u32) -> u32 {
        let samples = self.heat.as_ref().map_or(0, |h| h.get(f).calls);
        samples.saturating_mul(self.heat_mask() as u32 + 1)
    }

    /// `reduce` from inside another reduction (lifted code's dynamic calls): the outer
    /// spine's open-memo frames are set aside, so the inner run neither clobbers them nor
    /// mistakes them for its own re-entries.
    pub(crate) fn apply_nested(&mut self, f: u32, x: u32, budget: &mut i64) -> R {
        let outer = std::mem::take(&mut self.open_memo);
        let r = self.reduce_spine(f, x, budget);
        self.open_memo = outer;
        r
    }

    // ── M0 — eager: `reduce(f, a)` fully normalizes `apply(f, a)`. In pure tree
    // calculus every Leaf/Stem/Fork is already a value, so this maps (NF, NF) → NF.
    pub(crate) fn reduce(&mut self, f0: u32, x0: u32, budget: &mut i64) -> R {
        let r = self.reduce_spine(f0, x0, budget);
        if r.is_err() {
            if let Some(p) = self.profile.as_mut() {
                p.unwind(self.interactions);
            }
        }
        r
    }

    /// `Some(v)` when `t` is `K v` = `△ △ v`.
    #[inline]
    pub(crate) fn k_value(&self, t: u32) -> Option<u32> {
        match self.node(t) {
            Node::Fork(l, v) if matches!(self.node(l), Node::Leaf) => Some(v),
            _ => None,
        }
    }

    fn reduce_spine(&mut self, f0: u32, x0: u32, budget: &mut i64) -> R {
        self.open_memo.clear();
        self.counters.calls += 1;
        let mut stack: Vec<Cont> = Vec::new();
        let mut cur_f = f0;
        let mut cur_x = x0;
        'outer: loop {
            if *budget <= 0 {
                return Err(Halt::Budget);
            }
            // Produce a `result` value, or `continue 'outer` after re-aiming cur_f/cur_x.
            let result: u32;
            if (self.tree_eq_id != 0 && cur_f == self.tree_eq_id) || (self.machine_id != 0 && cur_f == self.machine_id) {
                // native stage 1 (tree_eq, m_advance): apply(native, x) ⇒ susp(native, x).
                // O(1); not budget- or interaction-charged (matches eager's fast-path).
                result = self.susp(cur_f, cur_x);
            } else {
                result = match self.node(cur_f) {
                // Leaf/Stem are O(1) constructor builds (argument accumulation, NOT
                // reductions) — neither budget- nor interaction-charged, matching
                // src/core/tree.ts (only fork dispatch counts). Charging them burns
                // the host's per-call budget ~3× faster → spurious verify exhaustion.
                Node::Leaf => {
                    self.counters.leaf += 1;
                    self.stem(cur_x) // A ⊗ L: △ x
                }
                Node::Stem(a) => {
                    self.counters.stem += 1;
                    self.fork(a, cur_x) // A ⊗ S: △ a x
                }
                Node::Susp(sf, sa) => {
                    if self.tree_eq_id != 0 && sf == self.tree_eq_id {
                        // tree_eq fast-path stage 2: apply(susp(tree_eq, a), x) ⇒
                        // a == x ? TT : FF (O(1) hash-cons structural compare).
                        self.counters.tree_eq += 1;
                        if self.equal(sa, cur_x, budget)? {
                            self.tt
                        } else {
                            self.ff
                        }
                    } else if self.machine_id != 0 && sf == self.machine_id {
                        // m_advance stage 2: apply(susp(m_advance, m), k) ⇒ the native stepper;
                        // a state the machine did not build runs the definition instead.
                        match self.step_machine(sa, cur_x, budget)? {
                            Some(r) => r,
                            None => {
                                cur_f = self.force(sf, sa, cur_f, budget)?;
                                continue 'outer;
                            }
                        }
                    } else {
                        // Operator suspension: force then re-dispatch (eager never
                        // builds these, but lazy-path nodes may flow in; stay total).
                        cur_f = self.force(sf, sa, cur_f, budget)?;
                        continue 'outer;
                    }
                }
                // K: △ △ b x → b  (x discarded, never reduced). Checked before the memo:
                // K is never memoized (the result is constant in x), so a lookup can't hit.
                Node::Fork(a, b) if matches!(self.node(a), Node::Leaf) => {
                    *budget -= 1;
                    self.interactions += 1;
                    self.counters.k += 1;
                    b
                }
                Node::Fork(a, b) => {
                    if let Some(r) = self.native_hook(cur_f, cur_x, budget, &mut stack) {
                        r?
                    } else if let Some(r) = self.memo_lookup(cur_f, cur_x) {
                        if self.counters.memo_hits & self.heat_mask() == 0 {
                            if let Some(h) = self.heat.as_mut() {
                                h.record(cur_f, true);
                            }
                        }
                        self.counters.memo_hits += 1;
                        if let Some(p) = self.profile.as_mut() {
                            p.hit(cur_f, r);
                        }
                        r
                    } else if let Node::Susp(sf, sa) = self.node(a) {
                        let av = self.force(sf, sa, a, budget)?;
                        cur_f = self.fork(av, b);
                        continue 'outer;
                    } else if let Some(r) = self.jit_hook(cur_f, cur_x, budget) {
                        r?
                    } else {
                        self.counters.memo_misses += 1;
                        *budget -= 1;
                        self.interactions += 1;
                        match self.node(a) {
                            // S: △ (△ c) b x → (c x)(b x).
                            Node::Stem(c) => {
                                self.counters.s += 1;
                                self.open_frame(cur_f, cur_x)?;
                                stack.push(Cont::Memo(cur_f, cur_x, self.interactions - 1, self.hit_cost));
                                // c = K v: c x = v with no application (src/core/tree.ts).
                                if let Some(v) = self.k_value(c) {
                                    if let Some(w) = self.k_value(v) {
                                        w // v = K w: the result is w; b x is never evaluated
                                    } else if let Some(u) = self.k_value(b) {
                                        cur_f = v; // b = K u: v u, no b x application
                                        cur_x = u;
                                        continue 'outer;
                                    } else {
                                        stack.push(Cont::ApplyResultTo(v));
                                        cur_f = b; // cur_x unchanged
                                        continue 'outer;
                                    }
                                } else {
                                    // Compute c x first.
                                    stack.push(Cont::SAfterCx(b, cur_x));
                                    cur_f = c; // cur_x unchanged
                                    continue 'outer;
                                }
                            }
                            // triage: △ (△ w u) b x → dispatch on x (w=a.left, u=a.right)
                            Node::Fork(w, u) => {
                                self.open_frame(cur_f, cur_x)?;
                                stack.push(Cont::Memo(cur_f, cur_x, self.interactions - 1, self.hit_cost));
                                if let Node::Susp(sf, sa) = self.node(cur_x) {
                                    cur_x = self.force(sf, sa, cur_x, budget)?;
                                }
                                match self.node(cur_x) {
                                    Node::Leaf => {
                                        self.counters.triage_leaf += 1;
                                        w // T₂ ⊗ L → w
                                    }
                                    Node::Stem(v) => {
                                        self.counters.triage_stem += 1;
                                        cur_f = u; // T₂ ⊗ S → u v
                                        cur_x = v;
                                        continue 'outer;
                                    }
                                    Node::Fork(s, t) => {
                                        // T₂ ⊗ F → (b s) t
                                        self.counters.triage_fork += 1;
                                        stack.push(Cont::ApplyTo(t));
                                        cur_f = b;
                                        cur_x = s;
                                        continue 'outer;
                                    }
                                    Node::Susp(..) => unreachable!("forced above"),
                                }
                            }
                            Node::Leaf | Node::Susp(..) => unreachable!("handled above"),
                        }
                    }
                }
                };
            }
            // deliver(result): pop continuations until one re-aims the reducer.
            if stack.len() as u64 > self.counters.max_stack {
                self.counters.max_stack = stack.len() as u64;
            }
            let mut res = result;
            loop {
                match stack.pop() {
                    None => return Ok(res),
                    Some(Cont::ApplyTo(arg)) => {
                        cur_f = res;
                        cur_x = arg;
                        continue 'outer;
                    }
                    Some(Cont::ApplyResultTo(func)) => {
                        cur_f = func;
                        cur_x = res;
                        continue 'outer;
                    }
                    Some(Cont::Memo(sf, sx, start, charged_at)) => {
                        // cold cost = dispatches at and below this frame + the cold cost
                        // charged for frozen hits inside it (u32-clamped). The fresh-forest
                        // PARENT is the memo frame directly enclosing this one — the fact
                        // whose fresh computation this one ran inside (0/0 = a root).
                        let cost = ((self.interactions - start) + (self.hit_cost - charged_at)).min(u32::MAX as u64) as u32;
                        self.open_memo.pop();
                        if let Some(p) = self.profile.as_mut() {
                            p.leave(self.open_memo.len() as u32, res, self.interactions);
                        }
                        let (pf, px) = self.open_memo.last().copied().unwrap_or((0, 0));
                        self.counters.memo_writes += 1;
                        self.memo.insert(sf, sx, res, cost, pf, px); // capacity/eviction handled by the backend (memo.rs)
                        // keep popping
                    }
                    Some(Cont::SAfterCx(sb, sox)) => {
                        // res = c x. apply(res, b x): if res = K(cr) = △ △ cr, the
                        // result is cr without computing b x (lazy discard).
                        if let Some(cr) = self.k_value(res) {
                            res = cr;
                            continue;
                        }
                        // b = K u: b x = u with no application.
                        if let Some(u) = self.k_value(sb) {
                            cur_f = res;
                            cur_x = u;
                            continue 'outer;
                        }
                        // general: compute b x, then apply res to it.
                        stack.push(Cont::ApplyResultTo(res));
                        cur_f = sb;
                        cur_x = sox;
                        continue 'outer;
                    }
                }
            }
        }
    }

    /// Native dispatch, before the memo: a handle with native code runs it straight away
    /// (its own entry probes the memo when that pays), so the common case is one slot load;
    /// a recorded partial of a native function goes to its saturated code. Arguments
    /// already waiting on the spine (`ApplyTo` frames, all values) are taken along when they
    /// saturate a longer function (`Arena::native_plan`).
    #[inline]
    fn native_hook(&mut self, f: u32, x: u32, budget: &mut i64, stack: &mut Vec<Cont>) -> Option<R> {
        if self.jit.stats.native_compiled == 0 || self.jit.mode != JitMode::Native || (self.jit.slots.is_empty() && !self.has_paps()) {
            return None;
        }
        if !self.native_ok() {
            if self.jit.depth >= crate::ir::MAX_NEST && self.jit.native_entry(f).is_some() {
                self.jit.stats.nest_skips += 1;
            }
            return None;
        }
        let waiting = stack.iter().rev().take(crate::ir::lift::MAX_ARITY - 1).take_while(|c| matches!(c, Cont::ApplyTo(_))).count();
        match self.native_plan(f, x, waiting)? {
            crate::jit::Plan::Value(v) => Some(Ok(v)),
            crate::jit::Plan::Call { fnp, mut args, have, k, pap_of } => {
                for a in &mut args[have..k] {
                    let Some(Cont::ApplyTo(v)) = stack.pop() else { unreachable!("counted above") };
                    *a = v;
                }
                let r = crate::jit::run_code(self, fnp, &args[..k], budget);
                if let (Ok(p), Some(g)) = (&r, pap_of) {
                    self.pap_record(*p, g, &[x]);
                }
                Some(r)
            }
        }
    }

    /// Native code may run: no cost recording or cost centres (it keeps neither), and the
    /// native stack and interpreter nesting are within their bounds.
    #[inline]
    pub(crate) fn native_ok(&self) -> bool {
        !self.memo.records_costs()
            && self.profile.is_none()
            && self.jit.depth < crate::ir::MAX_NEST
            && self.jit.native_depth < crate::jit::MAX_NATIVE_DEPTH
    }

    /// The tier-up point: a memo miss on fork head `f`. Counts heat, then hands the
    /// application to lifted code when the tier is on and `f` has (or earns) an entry.
    /// `None` = the interpreter carries on as rust-eager would. Native code already took
    /// every handle that has some (`native_hook`), so in native mode only a sampled miss,
    /// the one that can push `f` over its threshold, needs looking at.
    #[inline]
    fn jit_hook(&mut self, f: u32, x: u32, budget: &mut i64) -> Option<R> {
        let sampled = self.counters.memo_misses & self.heat_mask() == 0;
        if sampled {
            if let Some(h) = self.heat.as_mut() {
                h.record(f, false);
            }
        }
        if !self.jit.on() || (!sampled && self.jit.mode == JitMode::Native) {
            return None;
        }
        let r = self.jit_enter(f, x, budget)?;
        self.counters.memo_misses += 1;
        Some(r)
    }

    /// Open the memo frame for `apply(f, x)`, or stop with `Halt::Loop` when `(f, x)` is
    /// already open on the spine. Sound because this machine is deterministic and each open
    /// frame's result feeds the one beneath it, while memo hits only skip FINISHED work: a
    /// re-entry means `apply(f, x)` contains itself and can never return. The lazy `force`
    /// path, the native `tree_eq`/`m_advance` intercepts and the K/S discards open no frames,
    /// so they stay outside the check. A looping spine repeats with some period p past some
    /// depth μ, so comparing against one checkpoint, the frame at the largest power of two
    /// below (Brent's cycle finding), catches it by depth ~2·max(μ, p) + p at O(1) per frame.
    #[inline]
    fn open_frame(&mut self, f: u32, x: u32) -> Result<(), Halt> {
        let i = self.open_memo.len();
        if i > 0 && self.open_memo[(1usize << i.ilog2()) - 1] == (f, x) {
            return Err(Halt::Loop);
        }
        self.open_memo.push((f, x));
        if let Some(p) = self.profile.as_mut() {
            p.enter(f, i as u32, self.interactions - 1);
        }
        Ok(())
    }

    // ── M1 — lazy call-by-need. `tc_apply` returns `Susp(f,a)`; `force` drives WHNF
    // on demand and memoizes every visited Susp (δⁿ at-most-once, Theorem 6).

    /// Force `Susp(f0, a0)` (whose own id is `self_id`) to WHNF — a Leaf/Stem/Fork whose
    /// children may still be suspended. Memoizes the whole demand chain.
    pub(crate) fn force(&mut self, f0: u32, a0: u32, self_id: u32, budget: &mut i64) -> R {
        if let Some(&fc) = self.forced.get(&self_id) {
            return Ok(fc); // already forced
        }
        let mut chain: Vec<u32> = Vec::new();
        let mut h = self_id;
        let mut f = f0;
        let mut a = a0;
        let result = loop {
            // `h` is a not-yet-forced Susp(f, a). Take one WHNF step of apply(f,a).
            chain.push(h);
            if *budget <= 0 {
                return Err(Halt::Budget);
            }
            *budget -= 1;
            self.interactions += 1;
            let next = self.step_lazy(f, a, budget)?;
            match self.node(next) {
                Node::Susp(nf, na) => {
                    if let Some(&nfc) = self.forced.get(&next) {
                        break nfc; // already-forced Susp: its WHNF ends the chain
                    }
                    h = next;
                    f = nf;
                    a = na;
                }
                _ => break next, // constructor: WHNF reached
            }
        };
        for &s in &chain {
            self.forced.insert(s, result);
        }
        Ok(result)
    }

    /// One head-reduction step of `apply(f, a)` in the lazy world: force the operator to
    /// WHNF, then build the result with suspended (lazy) children.
    fn step_lazy(&mut self, f: u32, a: u32, budget: &mut i64) -> R {
        // tree_eq fast-path (mirror the eager `reduce` stage 2): when the operator is the
        // partial application `susp(tree_eq, sa)`, the saturated call `tree_eq sa a` is
        // the O(1) hash-cons compare — WITHOUT this the lazy path forces the in-language
        // tree_eq (O(size)) and blows kernel-verify budget. (Stage 1, `apply(tree_eq, x)
        // = susp(tree_eq, x)`, is what lazy apply already builds, so only stage 2 here.)
        if let Node::Susp(sf, sa) = self.node(f) {
            if self.tree_eq_id != 0 && sf == self.tree_eq_id {
                return Ok(if self.equal(sa, a, budget)? { self.tt } else { self.ff });
            }
            if self.machine_id != 0 && sf == self.machine_id {
                if let Some(r) = self.step_machine(sa, a, budget)? {
                    return Ok(r);
                }
            }
        }
        let wf = self.whnf(f, budget)?;
        match self.node(wf) {
            Node::Leaf => Ok(self.stem(a)),    // A ⊗ L: △ a  (a stays lazy)
            Node::Stem(c) => Ok(self.fork(c, a)), // A ⊗ S: △ c a
            Node::Fork(p, b) => self.dispatch_lazy(p, b, a, budget), // A ⊗ F: T₁
            Node::Susp(..) => unreachable!("whnf returns a constructor"),
        }
    }

    /// T₁/T₂ dispatch on `△ p b x` (lazy): force the operator (and, for triage, the
    /// discriminant) to WHNF; emit suspensions for sub-applications.
    fn dispatch_lazy(&mut self, p: u32, b: u32, x: u32, budget: &mut i64) -> R {
        let wp = self.whnf(p, budget)?;
        match self.node(wp) {
            // K: → b  (b not forced — pure call-by-need discard)
            Node::Leaf => Ok(b),
            // S: → (c x)(b x), every application suspended
            Node::Stem(c) => {
                let cx = self.susp(c, x);
                let bx = self.susp(b, x);
                Ok(self.susp(cx, bx))
            }
            // triage on x  (w = p.left, u = p.right)
            Node::Fork(w, u) => {
                let wx = self.whnf(x, budget)?;
                match self.node(wx) {
                    Node::Leaf => Ok(w),
                    Node::Stem(v) => Ok(self.susp(u, v)),
                    Node::Fork(s, t) => {
                        let bs = self.susp(b, s);
                        Ok(self.susp(bs, t))
                    }
                    Node::Susp(..) => unreachable!("whnf returns a constructor"),
                }
            }
            Node::Susp(..) => unreachable!("whnf returns a constructor"),
        }
    }

    /// Force `h` to WHNF (a Leaf/Stem/Fork). Non-Susp passes through; the only place
    /// demand-driven reduction runs under M1.
    pub(crate) fn whnf(&mut self, h: u32, budget: &mut i64) -> R {
        match self.node(h) {
            Node::Susp(f, a) => self.force(f, a, h, budget),
            _ => Ok(h),
        }
    }

    /// Full normal form: WHNF, then recursively normalize children. (`dump`/`equal` need
    /// full NF; the core is weak-head — tc-net.typ §Full Normalization.)
    pub(crate) fn nf(&mut self, h: u32, budget: &mut i64) -> R {
        let w = self.whnf(h, budget)?;
        match self.node(w) {
            Node::Leaf => Ok(w),
            Node::Stem(c) => {
                let c2 = self.nf(c, budget)?;
                Ok(self.stem(c2))
            }
            Node::Fork(l, r) => {
                let l2 = self.nf(l, budget)?;
                let r2 = self.nf(r, budget)?;
                Ok(self.fork(l2, r2))
            }
            Node::Susp(..) => unreachable!("whnf returns a constructor"),
        }
    }

    /// Decidable structural equality of normal forms — demand-then-compare, with the
    /// hash-cons id shortcut and short-circuit on first difference (decision 1).
    /// Iterative (work-stack of pairs) so it costs O(1) native stack regardless of tree
    /// depth — lets the wasm shadow stack stay small (see .cargo/config.toml).
    pub(crate) fn equal(&mut self, a0: u32, b0: u32, budget: &mut i64) -> Result<bool, Halt> {
        let mut stack: Vec<(u32, u32)> = vec![(a0, b0)];
        while let Some((a, b)) = stack.pop() {
            if a == b {
                continue; // hash-cons identity (incl. shared susps)
            }
            let wa = self.whnf(a, budget)?;
            let wb = self.whnf(b, budget)?;
            if wa == wb {
                continue;
            }
            match (self.node(wa), self.node(wb)) {
                (Node::Leaf, Node::Leaf) => {}
                (Node::Stem(x), Node::Stem(y)) => stack.push((x, y)),
                (Node::Fork(x1, x2), Node::Fork(y1, y2)) => {
                    stack.push((x1, y1));
                    stack.push((x2, y2));
                }
                _ => return Ok(false), // short-circuit on first difference
            }
        }
        Ok(true)
    }
}
