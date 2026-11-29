//! The tree-calculus micro-IR: what a fork handle `f` does to its arguments, lifted out
//! of its tree by symbolic partial evaluation (`lift`), and run either by the reference
//! evaluator (`eval`) or, in Phase 2, by Cranelift (`crate::jit`).
//!
//! A function is a DAG of blocks over SSA registers holding arena handles. Blocks end in a
//! structured terminator; branches either run to their own ends or `Jump` to a join block
//! (whose one parameter receives the branch's value), and the only back edge is
//! `TailSelfLoop` (to the entry block).
//! Compiled code lives in a side table keyed by handle (`JitState::code`): the tree in the
//! arena is untouched, so triage, `tree_eq` and `dumpTernary` see exactly what they always
//! did. Every handle baked into code is listed in its `deps`, and `end_scope` drops code
//! whose deps it frees (a freed id gets reused for a different tree).

pub(crate) mod eval;
pub(crate) mod fixpoint;
pub(crate) mod lift;

use rustc_hash::{FxHashMap, FxHashSet};
use std::fmt;
use std::rc::Rc;

pub(crate) use lift::SymVal;

/// A virtual register: one arena handle (or, for `Tag`, a 0/1/2 tag).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub(crate) struct VReg(pub(crate) u32);

/// Index into `IrFunc::blocks`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct BlockId(pub(crate) u32);

#[derive(Clone, Debug)]
pub(crate) enum IrOp {
    Const(u32),
    /// WHNF tag of a handle: 0 leaf, 1 stem, 2 fork.
    Tag(VReg),
    /// Stem child / fork left of the handle's WHNF.
    Child0(VReg),
    /// Fork right of the handle's WHNF.
    Child1(VReg),
    /// The handle's WHNF: `I x` (a susp forced; anything else is itself).
    Whnf(VReg),
    MkStem(VReg),
    MkFork(VReg, VReg),
    /// `tree_eq a b`: the hash-cons compare, `tt` or `ff`.
    Eq(VReg, VReg),
    /// `target args…`, curried, on a known function (its saturated entry when it has one).
    CallDirect { target: u32, args: Vec<VReg> },
    /// `func arg` on an unknown function: compiled code if the table has `func`, else the
    /// interpreter. `pic_slot` numbers the call site for Phase 2's inline caches.
    CallDynamic { func: VReg, arg: VReg, pic_slot: u16 },
    /// The S rule's tail with its K-discard: `cx` is `c x`; yields `w` if `cx = K w`, else
    /// `cx u` if `b = K u`, else `cx (b x)`. Emitted where branching would cost too much.
    SApply { cx: VReg, b: VReg, x: VReg },
}

impl IrOp {
    /// Pure and total: dead code elimination may drop it when its result is unused.
    fn removable(&self) -> bool {
        matches!(
            self,
            IrOp::Const(_) | IrOp::Tag(_) | IrOp::Child0(_) | IrOp::Child1(_) | IrOp::MkStem(_) | IrOp::MkFork(..) | IrOp::Eq(..)
        )
    }

    fn uses(&self, out: &mut Vec<VReg>) {
        match self {
            IrOp::Const(_) => {}
            IrOp::Tag(v) | IrOp::Child0(v) | IrOp::Child1(v) | IrOp::Whnf(v) | IrOp::MkStem(v) => out.push(*v),
            IrOp::MkFork(a, b) | IrOp::Eq(a, b) => out.extend([*a, *b]),
            IrOp::CallDirect { args, .. } => out.extend(args.iter().copied()),
            IrOp::CallDynamic { func, arg, .. } => out.extend([*func, *arg]),
            IrOp::SApply { cx, b, x } => out.extend([*cx, *b, *x]),
        }
    }
}

#[derive(Clone, Debug)]
pub(crate) struct IrStmt {
    pub(crate) dst: VReg,
    pub(crate) op: IrOp,
}

#[derive(Clone, Debug)]
pub(crate) enum IrTerm {
    Return(VReg),
    /// Rebind the parameters and jump back to the entry block (a tail self-call).
    TailSelfLoop(Vec<VReg>),
    TailCallDirect { target: u32, args: Vec<VReg> },
    TailCallDynamic { func: VReg, arg: VReg, pic_slot: u16 },
    /// Triage: branch on the WHNF tag of `val`.
    SwitchTag { val: VReg, leaf: BlockId, stem: BlockId, fork: BlockId },
    /// Branch on whether `val` itself (unforced, as the S rule reads it) is `K w`.
    IfK { val: VReg, on_k: BlockId, on_other: BlockId },
    /// Branch on `tree_eq val expect` (a fused `Eq` + triage of its result).
    GuardConst { val: VReg, expect: u32, on_match: BlockId, on_fail: BlockId },
    /// Branch on `val` being the handle `expect` itself (an inline cache's guard: identity,
    /// not `tree_eq`, so the matched path applies exactly the tree the cache saw).
    GuardId { val: VReg, expect: u32, on_match: BlockId, on_fail: BlockId },
    /// Continue in join block `target`, its parameter set to `arg`.
    Jump { target: BlockId, arg: VReg },
}

impl IrTerm {
    fn uses(&self, out: &mut Vec<VReg>) {
        match self {
            IrTerm::Return(v)
            | IrTerm::SwitchTag { val: v, .. }
            | IrTerm::IfK { val: v, .. }
            | IrTerm::GuardConst { val: v, .. }
            | IrTerm::GuardId { val: v, .. }
            | IrTerm::Jump { arg: v, .. } => out.push(*v),
            IrTerm::TailSelfLoop(args) | IrTerm::TailCallDirect { args, .. } => out.extend(args.iter().copied()),
            IrTerm::TailCallDynamic { func, arg, .. } => out.extend([*func, *arg]),
        }
    }
}

#[derive(Clone, Debug)]
pub(crate) struct IrBlock {
    /// A join block's parameter (set by each `Jump` to it).
    pub(crate) param: Option<VReg>,
    pub(crate) stmts: Vec<IrStmt>,
    pub(crate) term: IrTerm,
}

/// What the lifter did, for tests and tuning.
#[derive(Clone, Copy, Default, Debug)]
pub(crate) struct LiftStats {
    /// Symbolic dispatch steps (S/K/triage folded at compile time).
    pub(crate) steps: u32,
    /// Stems/forks built virtually (never interned unless they escape).
    pub(crate) virtual_built: u32,
    pub(crate) mk_stem: u32,
    pub(crate) mk_fork: u32,
    pub(crate) switch_tags: u32,
    pub(crate) if_ks: u32,
    pub(crate) guards: u32,
    pub(crate) call_direct: u32,
    pub(crate) tail_call_direct: u32,
    pub(crate) tail_self_loops: u32,
    pub(crate) call_dynamic: u32,
    pub(crate) s_applies: u32,
    pub(crate) eqs: u32,
    /// Branches whose arms meet again in a join block.
    pub(crate) joins: u32,
    /// Ran out of steps or statements somewhere (the rest went through dynamic calls).
    pub(crate) exhausted: bool,
}

#[derive(Clone, Debug)]
pub(crate) struct IrFunc {
    /// Parameters are registers `0..arity`.
    pub(crate) arity: usize,
    pub(crate) entry: BlockId,
    pub(crate) blocks: Vec<IrBlock>,
    pub(crate) num_regs: u32,
    /// Every handle the code bakes in (constants, direct-call targets, guard values).
    pub(crate) deps: Vec<u32>,
    pub(crate) num_pic_slots: u16,
    /// Probe a memo keyed by all the arguments on entry: the apply memo for one argument,
    /// the two-argument cache (`memo::Cache2`) for two.
    pub(crate) use_memo: bool,
    pub(crate) stats: LiftStats,
}

impl IrFunc {
    /// Whether entering block `i` spends a budget unit: the entry (once per call and per
    /// loop iteration) and every block that branches, roughly one per fork dispatch it
    /// stands for. Blocks that only compute and jump to a join are free.
    pub(crate) fn charges(&self, i: usize) -> bool {
        i == self.entry.0 as usize
            || matches!(self.blocks[i].term, IrTerm::SwitchTag { .. } | IrTerm::IfK { .. } | IrTerm::GuardConst { .. } | IrTerm::GuardId { .. })
    }

    pub(crate) fn stmt_count(&self) -> usize {
        self.blocks.iter().map(|b| b.stmts.len()).sum()
    }

    /// Drop unused pure statements until none are left, then recount the stats and deps
    /// they fed.
    pub(crate) fn eliminate_dead(&mut self) {
        loop {
            let mut used = FxHashSet::default();
            let mut buf = Vec::new();
            for b in &self.blocks {
                for s in &b.stmts {
                    s.op.uses(&mut buf);
                }
                b.term.uses(&mut buf);
            }
            used.extend(buf.drain(..));
            let before = self.stmt_count();
            for b in &mut self.blocks {
                b.stmts.retain(|s| !s.op.removable() || used.contains(&s.dst));
            }
            if self.stmt_count() == before {
                break;
            }
        }
        let mut deps = FxHashSet::default();
        let (mut mk_stem, mut mk_fork, mut eqs) = (0, 0, 0);
        for b in &self.blocks {
            for s in &b.stmts {
                match &s.op {
                    IrOp::Const(h) | IrOp::CallDirect { target: h, .. } => {
                        deps.insert(*h);
                    }
                    IrOp::MkStem(_) => mk_stem += 1,
                    IrOp::MkFork(..) => mk_fork += 1,
                    IrOp::Eq(..) => eqs += 1,
                    _ => {}
                }
            }
            match &b.term {
                IrTerm::TailCallDirect { target: h, .. }
                | IrTerm::GuardConst { expect: h, .. }
                | IrTerm::GuardId { expect: h, .. } => {
                    deps.insert(*h);
                }
                _ => {}
            }
        }
        (self.stats.mk_stem, self.stats.mk_fork, self.stats.eqs) = (mk_stem, mk_fork, eqs);
        let mut deps: Vec<u32> = deps.into_iter().collect();
        deps.sort_unstable();
        self.deps = deps;
    }
}

/// How a known recursive function is called: its saturated arity and, for each shorter
/// prefix of arguments, the (pure, virtual) partial application it builds, over parameter
/// registers.
#[derive(Clone, Debug)]
pub(crate) struct FnSig {
    /// The pure arity: every shorter prefix of arguments builds a pure partial (`templates`).
    pub(crate) arity: usize,
    /// A longer arity (`0` = none) with its own function: `f x0 … x(arity-1)` does work
    /// before returning a closure, and the closure's argument is absorbed into that work
    /// (a continuation). Called only where all `ext` arguments are already values.
    pub(crate) ext: usize,
    /// A `fix`: callers call it (non-recursive functions are inlined instead).
    pub(crate) recursive: bool,
    /// `templates[i]` is `f P0 … Pi`, for `i < arity - 1`.
    pub(crate) templates: Vec<SymVal>,
}

/// The signatures a lift sees: every compiled handle's (shared, not copied per lift), with
/// the function being lifted overridden by `own`.
#[derive(Clone)]
pub(crate) struct Sigs {
    table: Rc<FxHashMap<u32, Rc<FnSig>>>,
    pub(crate) own: Option<(u32, FnSig)>,
}

impl Sigs {
    #[inline]
    pub(crate) fn get(&self, h: &u32) -> Option<&FnSig> {
        match &self.own {
            Some((o, s)) if o == h => Some(s),
            _ => self.table.get(h).map(|s| &**s),
        }
    }

    pub(crate) fn contains_key(&self, h: &u32) -> bool {
        self.get(h).is_some()
    }

    /// These signatures with `h`'s replaced.
    pub(crate) fn with(&self, h: u32, sig: FnSig) -> Sigs {
        Sigs { table: self.table.clone(), own: Some((h, sig)) }
    }
}

impl std::ops::Index<&u32> for Sigs {
    type Output = FnSig;
    fn index(&self, h: &u32) -> &FnSig {
        self.get(h).expect("a known function")
    }
}

/// One handle's lifted code.
#[derive(Debug)]
pub(crate) struct Compiled {
    pub(crate) handle: u32,
    /// `f x`, exact for one argument (a partial is built and returned when arity > 1).
    pub(crate) entry: Rc<IrFunc>,
    /// `f x0 … x(k-1)` for the recovered arity `k > 1`.
    pub(crate) sat: Option<Rc<IrFunc>>,
    /// `f x0 … x(e-1)` for the extended arity `e = sig.ext`.
    pub(crate) ext: Option<Rc<IrFunc>>,
    pub(crate) sig: FnSig,
    /// The unfolded body `F (fix F)` when `f` is a `fix`.
    pub(crate) fix_body: Option<u32>,
    /// Union of both functions' deps, the templates' constants, the handle and the body.
    pub(crate) deps: Vec<u32>,
}

impl Compiled {
    pub(crate) fn arity(&self) -> usize {
        self.sig.arity
    }

    /// The function taking exactly `n` arguments, if there is one.
    pub(crate) fn with_arity(&self, n: usize) -> Option<&Rc<IrFunc>> {
        if n == 1 {
            Some(&self.entry)
        } else if n == self.sig.arity {
            self.sat.as_ref()
        } else if n == self.sig.ext {
            self.ext.as_ref()
        } else {
            None
        }
    }

    /// Statements over all its functions (what native compilation will cost).
    pub(crate) fn stmt_count(&self) -> usize {
        [Some(&self.entry), self.sat.as_ref(), self.ext.as_ref()].into_iter().flatten().map(|f| f.stmt_count()).sum()
    }

    /// One argument, and nothing folded: every path just hands its value to the runtime.
    /// Native code for it would only add a call.
    pub(crate) fn trivial(&self) -> bool {
        let s = &self.entry.stats;
        self.sig.arity == 1
            && self.sig.ext == 0
            && s.switch_tags + s.if_ks + s.guards + s.tail_self_loops + s.call_direct + s.tail_call_direct == 0
            && s.call_dynamic + s.s_applies > 0
    }
}

/// Which tier runs fork applications that have code.
#[derive(Clone, Copy, PartialEq, Eq, Default, Debug)]
pub(crate) enum JitMode {
    /// The interpreter only (rust-eager behaviour).
    #[default]
    Off,
    /// Lifted code through the reference IR evaluator.
    Ir,
    /// Phase 2: Cranelift-compiled code (see `crate::jit`).
    Native,
}

/// Counters for the lifted tier.
#[derive(Clone, Copy, Default, Debug)]
pub(crate) struct JitStats {
    pub(crate) compiled: u32,
    pub(crate) entries: u64,
    pub(crate) blocks_run: u64,
    pub(crate) self_loops: u64,
    pub(crate) direct_calls: u64,
    pub(crate) dynamic_calls: u64,
    pub(crate) dynamic_compiled: u64,
    pub(crate) memo_hits: u64,
    /// Handles given native code (tier 1).
    pub(crate) native_compiled: u32,
    /// Tier-1 native functions recompiled against their inline caches (tier 2).
    pub(crate) reoptimized: u32,
    /// Dynamic call sites that saw the same callee as last time.
    pub(crate) pic_hits: u64,
    /// Time spent lifting and compiling to machine code (tier 1 and 2).
    pub(crate) compile_ns: u64,
    /// Native entries refused because interpreter/native nesting reached `MAX_NEST`.
    pub(crate) nest_skips: u64,
}

/// The lifted tier's state on the arena.
pub(crate) struct JitState {
    pub(crate) mode: JitMode,
    pub(crate) code: FxHashMap<u32, Rc<Compiled>>,
    /// `code`'s signatures, shared with lifts in progress (`sigs`).
    sig_table: Rc<FxHashMap<u32, Rc<FnSig>>>,
    /// Handles a lift was already tried on (success or not), so tier-up asks once.
    pub(crate) tried: FxHashSet<u32>,
    /// Calls (tier-0 heat) after which a handle is lifted; 0 = only on request.
    pub(crate) tier_up_calls: u32,
    /// Nesting of lifted runs inside interpreter runs inside lifted runs (bounded, so the
    /// native stack stays small).
    pub(crate) depth: u32,
    /// Native frames live on the machine stack (shared across interpreter re-entries).
    pub(crate) native_depth: u32,
    /// The native dispatch table, indexed by handle (grown only to the highest compiled one).
    pub(crate) slots: Vec<crate::jit::NativeSlot>,
    /// Cranelift modules, per-handle native records and trampolines (see crate::jit).
    pub(crate) native: crate::jit::NativeJit,
    /// Saturated two-argument results (allocated with the first function that probes it).
    pub(crate) memo2: Option<Box<crate::memo::Cache2>>,
    pub(crate) stats: JitStats,
}

impl Default for JitState {
    fn default() -> Self {
        JitState {
            mode: JitMode::Off,
            code: FxHashMap::default(),
            sig_table: Rc::default(),
            tried: FxHashSet::default(),
            tier_up_calls: 64,
            depth: 0,
            native_depth: 0,
            slots: Vec::new(),
            native: crate::jit::NativeJit::default(),
            memo2: None,
            stats: JitStats::default(),
        }
    }
}

/// Calls after which a native session lifts a handle (`EAGER_JIT_TIER_UP` overrides): few
/// enough handles get there that each compile pays for itself.
pub(crate) const TIER_UP_CALLS: u32 = 1024;

/// Lifted runs nested deeper than this fall back to the interpreter. Each level is one
/// interpreter spine plus one native entry on the machine stack (about a kilobyte); native
/// frames themselves are bounded separately (`jit::MAX_NATIVE_DEPTH`).
pub(crate) const MAX_NEST: u32 = 128;

impl JitState {
    #[inline]
    pub(crate) fn on(&self) -> bool {
        self.mode != JitMode::Off
    }

    /// Drop code for freed handles and code that bakes in a freed handle; native code
    /// too, freeing the scoped module once nothing in it is reachable.
    pub(crate) fn retain(&mut self, live: impl Fn(u32) -> bool) {
        self.code.retain(|&h, c| live(h) && c.deps.iter().all(|&d| live(d)));
        let code = &self.code;
        Rc::make_mut(&mut self.sig_table).retain(|h, _| code.contains_key(h));
        self.tried.retain(|&h| live(h));
        self.native.retain(&mut self.slots, &live);
        if let Some(m) = self.memo2.as_mut() {
            m.retain(&live);
        }
    }

    /// Drop the two-argument cache's contents (`clear_caches`, `set_memo_limit`).
    pub(crate) fn clear_memo2(&mut self) {
        if let Some(m) = self.memo2.as_mut() {
            m.clear();
        }
    }

    /// `f`'s native one-argument entry, if it has one (its slot is `f & mask`, tagged `f`).
    #[inline]
    pub(crate) fn native_entry(&self, f: u32) -> Option<*const u8> {
        let mask = self.slots.len().checked_sub(1)?;
        let s = &self.slots[f as usize & mask];
        (s.handle == f && !s.entry_1.is_null()).then_some(s.entry_1)
    }

    pub(crate) fn sigs(&self) -> Sigs {
        Sigs { table: self.sig_table.clone(), own: None }
    }
}

impl crate::arena::Arena {
    /// `[compiled, reoptimized, entries, self_loops, direct_calls, dynamic_calls, pic_hits,
    /// memo_hits, compile_us, max_nest_skips]`; `compiled` counts native compiles in native
    /// mode, lifts otherwise.
    pub(crate) fn jit_stats(&self) -> [u64; 10] {
        let s = &self.jit.stats;
        let compiled = if self.jit.mode == JitMode::Native { s.native_compiled } else { s.compiled };
        [
            compiled as u64,
            s.reoptimized as u64,
            s.entries,
            s.self_loops,
            s.direct_calls,
            s.dynamic_calls,
            s.pic_hits,
            s.memo_hits,
            s.compile_ns / 1000,
            s.nest_skips,
        ]
    }

    /// Lift `h` (once) and add it to the code table. `None` when `h` is not a fork
    /// function worth lifting (a leaf, stem, K, or a native-intercepted handle).
    pub(crate) fn jit_compile(&mut self, h: u32) -> Option<Rc<Compiled>> {
        if let Some(c) = self.jit.code.get(&h) {
            return Some(c.clone());
        }
        self.jit.tried.insert(h);
        let c = Rc::new(lift::compile(self, h)?);
        self.jit.code.insert(h, c.clone());
        Rc::make_mut(&mut self.jit.sig_table).insert(h, Rc::new(c.sig.clone()));
        self.jit.stats.compiled += 1;
        Some(c)
    }
}

impl fmt::Display for IrFunc {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let regs = |v: &[VReg]| v.iter().map(|r| format!("v{}", r.0)).collect::<Vec<_>>().join(", ");
        writeln!(f, "fn({}) entry b{} memo={}", regs(&(0..self.arity as u32).map(VReg).collect::<Vec<_>>()), self.entry.0, self.use_memo)?;
        for (i, b) in self.blocks.iter().enumerate() {
            match b.param {
                Some(p) => writeln!(f, "b{i}(v{}):", p.0)?,
                None => writeln!(f, "b{i}:")?,
            }
            for s in &b.stmts {
                writeln!(f, "  v{} = {:?}", s.dst.0, s.op)?;
            }
            writeln!(f, "  {:?}", b.term)?;
        }
        Ok(())
    }
}
