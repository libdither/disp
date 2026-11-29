//! The static combinator lifter. It runs the interpreter's machine (interp.rs
//! `reduce_spine`: the same rules, frames and K-discard order) over symbolic values, with
//! the arguments as registers. Whatever does not depend on a register folds away at
//! compile time: K drops, S routing, triage on a known shape, stems and forks built only
//! to be taken apart again (virtual, never interned). What does depend on one becomes IR:
//! a `SwitchTag` where triage meets an unknown argument, an `IfK` where the S rule must
//! know whether `c x` is `K w` before it may touch `b x`, and calls where the head is
//! unknown or a known function. A branch whose value only flows on as an argument ends in
//! a join block, so what follows is lifted once; a branch whose value is applied next (an
//! `if` choosing between closures) keeps one copy of the rest per arm, so each copy can
//! inline the closure it chose. Budgets on steps, statements and branch depth keep every
//! lift fast and total; past them the rest of a path goes through `CallDynamic`.
//!
//! Arity recovery: when `f x0` folds to a pure closure (no IR at all, and not `K`-shaped),
//! nothing about `x0` was looked at, so the partial is the same tree for every `x0`. The
//! lifter keeps applying parameters while that holds, and compiles a second, saturated
//! function over all of them, where calls back into `f` with that many arguments become
//! `CallDirect`, or `TailSelfLoop` in tail position. Other compiled recursive functions
//! (fixes) are called the same way; non-recursive ones are simply inlined (until the
//! function is large, then they are called too).
//!
//! Continuations: a recursive function whose saturated call does work and then returns a
//! closure (`{e, m0} => let m = settle(e, m0) in {k} => …`) gets a third, extended function
//! taking the closure's argument too, kept when that argument is really used (looped on,
//! passed, triaged) rather than just handed the returned closure. Calls use it only where
//! the extra arguments are already values (`ApplyTo` frames), so no evaluation moves past
//! a K-discard.

use super::fixpoint;
use super::{BlockId, Compiled, FnSig, IrBlock, IrFunc, IrOp, IrStmt, IrTerm, LiftStats, Sigs, VReg};
use crate::arena::{Arena, Node, LEAF_ID};
use rustc_hash::{FxHashMap, FxHashSet};
use std::rc::Rc;

/// Hard cap on statements per function: a lift that needs more fails (no code at that arity).
pub(crate) const MAX_STMTS: usize = 512;
/// Statements after which the rest of each path goes dynamic (room is left below the hard
/// cap for the paths still open to finish their calls).
pub(crate) const SOFT_STMTS: usize = 256;
/// Statements after which known non-recursive functions of `BIG_CALLEE` statements or more
/// are called instead of inlined (small helpers, `if`'s among them, always inline).
pub(crate) const INLINE_STMTS: usize = 192;
const BIG_CALLEE: usize = 24;
/// Symbolic dispatch steps per function.
pub(crate) const MAX_STEPS: u32 = 8192;
/// Nested branches (`SwitchTag`/`IfK`/`GuardConst`) along one path.
pub(crate) const MAX_BRANCH_DEPTH: u32 = 24;
/// Highest saturated arity recovered.
pub(crate) const MAX_ARITY: usize = 8;
/// Interpreter steps spent constant-folding closed applications, per function.
const FOLD_BUDGET: i64 = 20_000;
/// Interpreter steps for one closed application.
const FOLD_STEP_BUDGET: i64 = 2_000;

/// A value during lifting.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum SymVal {
    /// A runtime handle.
    Reg(VReg),
    Const(u32),
    /// `△ a`, not yet interned.
    VStem(Box<SymVal>),
    /// `△ a b`, not yet interned.
    VFork(Box<SymVal>, Box<SymVal>),
    /// A known function applied to fewer arguments than its arity (its tree is the
    /// function's template); `Partial(tree_eq, [a])` is `tree_eq`'s stage-1 suspension.
    Partial(u32, Vec<SymVal>),
    /// The WHNF of a value that may be a suspension: what `I x` is. Free until it escapes,
    /// then one `Whnf`. (Eager sessions only meet suspensions as `tree_eq`/`m_advance`
    /// stage-1 partials, whose forcing always finishes, so forcing late is unobservable.)
    Forced(Box<SymVal>),
}

fn vstem(a: SymVal) -> SymVal {
    SymVal::VStem(Box::new(a))
}
fn vfork(a: SymVal, b: SymVal) -> SymVal {
    SymVal::VFork(Box::new(a), Box::new(b))
}

impl SymVal {
    /// Whether register `r` appears anywhere in this value.
    fn mentions(&self, r: VReg) -> bool {
        match self {
            SymVal::Reg(v) => *v == r,
            SymVal::Const(_) => false,
            SymVal::VStem(c) | SymVal::Forced(c) => c.mentions(r),
            SymVal::VFork(a, b) => a.mentions(r) || b.mentions(r),
            SymVal::Partial(_, a) => a.iter().any(|v| v.mentions(r)),
        }
    }

    fn consts(&self, out: &mut Vec<u32>) {
        match self {
            SymVal::Reg(_) => {}
            SymVal::Const(h) => out.push(*h),
            SymVal::VStem(c) => c.consts(out),
            SymVal::VFork(l, r) => {
                l.consts(out);
                r.consts(out);
            }
            SymVal::Partial(t, a) => {
                out.push(*t);
                a.iter().for_each(|v| v.consts(out));
            }
            SymVal::Forced(v) => v.consts(out),
        }
    }
}

/// A value's WHNF constructor.
#[derive(Clone, Debug)]
enum Shape {
    Leaf,
    Stem(SymVal),
    Fork(SymVal, SymVal),
}

/// What a path knows about a register. `exact`: the node itself has this shape; otherwise
/// only its WHNF does (it was triaged, and may be a suspension).
#[derive(Clone, Debug)]
struct Fact {
    shape: Shape,
    exact: bool,
}

impl Fact {
    fn mentions(&self, r: VReg) -> bool {
        match &self.shape {
            Shape::Leaf => false,
            Shape::Stem(c) => c.mentions(r),
            Shape::Fork(a, b) => a.mentions(r) || b.mentions(r),
        }
    }
}

/// Whether a value is `K w`, read the way the S rule reads it (unforced).
enum KTest {
    Yes(SymVal),
    No,
    Unknown,
}

/// The interpreter's continuation frames (interp.rs `Cont`), minus the memo frame.
#[derive(Clone, Debug)]
enum Cont {
    ApplyTo(SymVal),
    ApplyResultTo(SymVal),
    SAfterCx(SymVal, SymVal),
}

#[derive(Clone, Default)]
struct Path {
    stack: Vec<Cont>,
    facts: FxHashMap<VReg, Fact>,
    depth: u32,
    /// Registers known not to be these handles (a failed `GuardId`).
    ne: Vec<(VReg, u32)>,
}

enum Step {
    Apply(SymVal, SymVal),
    /// Dispatch on `h`'s own node: a function's first step, where its own handle must
    /// unfold rather than call itself.
    Unfold(u32, SymVal),
    Deliver(SymVal),
    /// `KOr(v, b, x)`: `w` if `v = K w`, else `BxThen(v, b, x)`. The tail of the S rule,
    /// both for `c = K v` and for a computed `v = c x`.
    KOr(SymVal, SymVal, SymVal),
    /// `BxThen(r, b, x)`: `r u` if `b = K u`, else `r (b x)`.
    BxThen(SymVal, SymVal, SymVal),
    /// `f x` handed to the runtime.
    Residual(SymVal, SymVal),
}

/// What the `K w` arm of an `IfK` does with `w`.
enum OnK {
    Deliver,
    ApplyTo(SymVal),
    KOr(SymVal, SymVal),
}

impl OnK {
    fn step(self, w: SymVal) -> Step {
        match self {
            OnK::Deliver => Step::Deliver(w),
            OnK::ApplyTo(r) => Step::Apply(r, w),
            OnK::KOr(b, x) => Step::KOr(w, b, x),
        }
    }
}

/// What to emit instead of a branch that is too deep or over budget.
enum Fallback {
    SApply(SymVal, SymVal, SymVal),
    Residual(SymVal, SymVal),
}

struct Arm {
    path: Path,
    prelude: Vec<IrStmt>,
    step: Step,
}

enum Flow {
    Next(Step),
    /// Delivered with no frame left: the function's result.
    Done(SymVal),
    Term(IrTerm),
    Switch { val: VReg, leaf: Arm, stem: Arm, fork: Arm },
    IfK { val: VReg, on_k: Arm, on_other: Arm },
    Guard { val: VReg, expect: u32, on_match: Arm, on_fail: Arm },
    /// Branch on `val` being the handle `expect`; both arms deliver the same application's
    /// value, so they always meet in a join.
    GuardId { val: VReg, expect: u32, on_match: Arm, on_fail: Arm },
}

/// Where an arm stops: on delivering its branch's value (stack back at `depth`), it jumps
/// to join block `target`, whose parameter is `phi`.
#[derive(Clone, Copy)]
struct Exit {
    depth: usize,
    target: BlockId,
    phi: VReg,
    /// Index of this join's late join (`Lifter::lates`), for arms that bypass it.
    late: Option<usize>,
}

/// A join one frame below another, made on demand: an arm reaching the upper join with a
/// known function (an `if` choosing between closures) carries on instead, so it applies its
/// own closure, and meets the other arms here once that application has returned.
struct Late {
    depth: usize,
    /// The exit enclosing the upper join.
    outer: Option<Exit>,
    exit: Option<Exit>,
}

/// Why a lift stopped: a probe needed IR (so the stage is not a pure partial), or the
/// function outgrew `MAX_STMTS`.
enum Stop {
    NotPure,
    TooBig,
}
use Stop::NotPure;
type Lr<T> = Result<T, Stop>;

struct Lifter<'a> {
    arena: &'a mut Arena,
    sigs: &'a Sigs,
    self_h: u32,
    /// Parameters of the function being lifted: the arity a `TailSelfLoop` rebinds.
    loop_arity: usize,
    /// Stack depth at which the current arm jumps to its join (frames below belong to it).
    floor: usize,
    /// Probe mode: any IR at all is `NotPure`.
    pure: bool,
    next_reg: u32,
    stmt_count: usize,
    fold_budget: i64,
    blocks: Vec<IrBlock>,
    pic_slots: u16,
    /// `Eq` results with one constant side: (other side, constant), for `GuardConst`.
    eq_defs: FxHashMap<VReg, (VReg, u32)>,
    fix_cache: FxHashMap<u32, bool>,
    /// Registers that hold a constructor, never a suspension (built, forced or compared).
    forced: FxHashSet<VReg>,
    lates: Vec<Late>,
    /// Join blocks some arm jumps to (the others are never lifted past their stub).
    entered: FxHashSet<u32>,
    /// Arms delivering a known function carry on past their join (see `Late`).
    bypass: bool,
    stats: LiftStats,
}

impl<'a> Lifter<'a> {
    fn new(arena: &'a mut Arena, sigs: &'a Sigs, self_h: u32, params: usize, pure: bool) -> Self {
        Lifter {
            arena,
            sigs,
            self_h,
            loop_arity: params,
            floor: 0,
            pure,
            next_reg: params as u32,
            stmt_count: 0,
            fold_budget: FOLD_BUDGET,
            blocks: Vec::new(),
            pic_slots: 0,
            eq_defs: FxHashMap::default(),
            fix_cache: FxHashMap::default(),
            forced: FxHashSet::default(),
            lates: Vec::new(),
            entered: FxHashSet::default(),
            bypass: true,
            stats: LiftStats::default(),
        }
    }

    fn exhausted(&self) -> bool {
        self.stats.steps >= MAX_STEPS || self.stmt_count >= SOFT_STMTS
    }

    fn emit(&mut self, out: &mut Vec<IrStmt>, op: IrOp) -> Lr<VReg> {
        if self.pure {
            return Err(NotPure);
        }
        if self.stmt_count >= MAX_STMTS {
            return Err(Stop::TooBig);
        }
        let dst = VReg(self.next_reg);
        match op {
            IrOp::CallDirect { .. } => self.stats.call_direct += 1,
            IrOp::CallDynamic { .. } => self.stats.call_dynamic += 1,
            IrOp::SApply { .. } => self.stats.s_applies += 1,
            IrOp::Const(h) if !matches!(self.arena.node(h), Node::Susp(..)) => {
                self.forced.insert(dst);
            }
            IrOp::Whnf(_) | IrOp::MkStem(_) | IrOp::MkFork(..) | IrOp::Eq(..) => {
                self.forced.insert(dst);
            }
            _ => {}
        }
        self.next_reg += 1;
        self.stmt_count += 1;
        out.push(IrStmt { dst, op });
        Ok(dst)
    }

    fn pic(&mut self) -> u16 {
        self.pic_slots += 1;
        self.pic_slots - 1
    }

    // ── static knowledge ──

    fn is_native(&self, h: u32) -> bool {
        h != 0 && (h == self.arena.tree_eq_id || h == self.arena.machine_id)
    }

    fn natives(&self) -> impl Iterator<Item = u32> {
        [self.arena.tree_eq_id, self.arena.machine_id].into_iter().filter(|&h| h != 0)
    }

    fn is_fix(&mut self, h: u32) -> bool {
        if let Some(&b) = self.fix_cache.get(&h) {
            return b;
        }
        let b = fixpoint::match_fix(self.arena, h).is_some();
        self.fix_cache.insert(h, b);
        b
    }

    /// `fix F` with `F` known only at runtime (`fix` applied to a closure): like a constant
    /// fix it is handed to the runtime rather than unrolled.
    fn is_virtual_fix(&mut self, path: &Path, v: &SymVal) -> bool {
        let fork = |l: &Self, v: &SymVal| match l.shape(path, v) {
            Some(Shape::Fork(a, b)) => Some((a, b)),
            _ => None,
        };
        let stem = |l: &Self, v: &SymVal| match l.shape(path, v) {
            Some(Shape::Stem(c)) => Some(c),
            _ => None,
        };
        let leaf = |l: &Self, v: &SymVal| matches!(l.shape(path, v), Some(Shape::Leaf));
        let parts = (|| {
            let (sw, rest) = fork(self, v)?;
            let w = stem(self, &sw)?;
            let (l1, g) = fork(self, &rest)?;
            let (sk, h) = fork(self, &g)?;
            let (l2, _f) = fork(self, &stem(self, &sk)?)?;
            (leaf(self, &l1) && leaf(self, &l2) && self.is_static(&w) && self.is_static(&h)).then_some((w, h))
        })();
        let Some((w, h)) = parts else { return false };
        let (w, h) = (self.static_handle(&w), self.static_handle(&h));
        fixpoint::is_fix_parts(self.arena, w, h)
    }

    fn instantiate(&self, t: u32, args: &[SymVal]) -> SymVal {
        self.subst(&self.sigs[&t].templates[args.len() - 1], args)
    }

    /// Replace parameter register `i` with `args[i]` (templates are over parameters only).
    fn subst(&self, v: &SymVal, args: &[SymVal]) -> SymVal {
        match v {
            SymVal::Reg(r) => args[r.0 as usize].clone(),
            SymVal::Const(_) => v.clone(),
            SymVal::VStem(c) => vstem(self.subst(c, args)),
            SymVal::VFork(l, r) => vfork(self.subst(l, args), self.subst(r, args)),
            SymVal::Partial(t, a) => SymVal::Partial(*t, a.iter().map(|v| self.subst(v, args)).collect()),
            SymVal::Forced(inner) => self.forced_val(self.subst(inner, args), None),
        }
    }

    /// Never a suspension: a constructor already.
    fn known_forced(&self, path: Option<&Path>, v: &SymVal) -> bool {
        match v {
            SymVal::Const(h) => !matches!(self.arena.node(*h), Node::Susp(..)),
            SymVal::VStem(_) | SymVal::VFork(..) | SymVal::Forced(_) => true,
            SymVal::Partial(t, _) => !self.is_native(*t),
            SymVal::Reg(r) => self.forced.contains(r) || path.is_some_and(|p| p.facts.get(r).is_some_and(|f| f.exact)),
        }
    }

    /// `I v`: `v` when it cannot be a suspension, else its (virtual) WHNF.
    fn forced_val(&self, v: SymVal, path: Option<&Path>) -> SymVal {
        if self.known_forced(path, &v) {
            v
        } else {
            SymVal::Forced(Box::new(v))
        }
    }

    /// The WHNF constructor of `v`, if known now.
    fn shape(&self, path: &Path, v: &SymVal) -> Option<Shape> {
        match v {
            SymVal::Const(h) => match self.arena.node(*h) {
                Node::Leaf => Some(Shape::Leaf),
                Node::Stem(c) => Some(Shape::Stem(SymVal::Const(c))),
                Node::Fork(l, r) => Some(Shape::Fork(SymVal::Const(l), SymVal::Const(r))),
                Node::Susp(..) => None,
            },
            SymVal::VStem(c) => Some(Shape::Stem((**c).clone())),
            SymVal::VFork(l, r) => Some(Shape::Fork((**l).clone(), (**r).clone())),
            SymVal::Reg(r) => path.facts.get(r).map(|f| f.shape.clone()),
            SymVal::Partial(t, _) if self.is_native(*t) => None,
            SymVal::Partial(t, args) => self.shape(path, &self.instantiate(*t, args)),
            SymVal::Forced(v) => self.shape(path, v),
        }
    }

    /// Whether `v`'s own node is a leaf (unforced), if known now.
    fn is_leaf_node(&self, path: &Path, v: &SymVal) -> Option<bool> {
        match v {
            SymVal::Const(h) => Some(matches!(self.arena.node(*h), Node::Leaf)),
            SymVal::VStem(_) | SymVal::VFork(..) | SymVal::Partial(..) => Some(false),
            SymVal::Forced(v) => self.shape(path, v).map(|s| matches!(s, Shape::Leaf)),
            SymVal::Reg(r) => match path.facts.get(r) {
                Some(Fact { shape: Shape::Leaf, exact: true }) => Some(true),
                Some(Fact { shape: Shape::Stem(_) | Shape::Fork(..), .. }) => Some(false),
                _ => None,
            },
        }
    }

    fn k_test(&self, path: &Path, v: &SymVal) -> KTest {
        match v {
            SymVal::Const(h) => self.arena.k_value(*h).map_or(KTest::No, |w| KTest::Yes(SymVal::Const(w))),
            SymVal::VStem(_) | SymVal::Partial(..) => KTest::No,
            SymVal::Forced(v) => match self.shape(path, v) {
                Some(Shape::Leaf | Shape::Stem(_)) => KTest::No,
                Some(Shape::Fork(l, w)) => match self.is_leaf_node(path, &l) {
                    Some(true) => KTest::Yes(w),
                    Some(false) => KTest::No,
                    None => KTest::Unknown,
                },
                None => KTest::Unknown,
            },
            SymVal::VFork(a, w) => match self.is_leaf_node(path, a) {
                Some(true) => KTest::Yes((**w).clone()),
                Some(false) => KTest::No,
                None => KTest::Unknown,
            },
            SymVal::Reg(r) => match path.facts.get(r) {
                Some(Fact { shape: Shape::Leaf | Shape::Stem(_), .. }) => KTest::No,
                Some(Fact { shape: Shape::Fork(l, w), exact }) => match (self.is_leaf_node(path, l), exact) {
                    (Some(false), _) => KTest::No,
                    (Some(true), true) => KTest::Yes(w.clone()),
                    _ => KTest::Unknown,
                },
                None => KTest::Unknown,
            },
        }
    }

    /// Could `v`, materialized, be the handle `h`? (A cheap structural over-approximation.)
    fn may_equal(&self, path: &Path, v: &SymVal, h: u32) -> bool {
        self.may_equal_in(path, v, &[], h)
    }

    /// `may_equal` of `v` with its registers standing for `env` (a template's parameters;
    /// empty: `v` is over this function's registers), so a known partial is matched
    /// without being instantiated.
    fn may_equal_in(&self, path: &Path, v: &SymVal, env: &[SymVal], h: u32) -> bool {
        let node = self.arena.node(h);
        match v {
            SymVal::Reg(r) if !env.is_empty() => self.may_equal_in(path, &env[r.0 as usize], &[], h),
            SymVal::Const(c) => *c == h,
            SymVal::Reg(r) => {
                !path.ne.contains(&(*r, h))
                    && path.facts.get(r).is_none_or(|f| match (&f.shape, node) {
                        (Shape::Leaf, Node::Leaf) => true,
                        (Shape::Stem(c), Node::Stem(hc)) => self.may_equal(path, c, hc),
                        (Shape::Fork(l, r), Node::Fork(hl, hr)) => self.may_equal(path, l, hl) && self.may_equal(path, r, hr),
                        _ => false,
                    })
            }
            SymVal::VStem(c) => matches!(node, Node::Stem(hc) if self.may_equal_in(path, c, env, hc)),
            SymVal::VFork(l, r) => matches!(node, Node::Fork(hl, hr) if self.may_equal_in(path, l, env, hl) && self.may_equal_in(path, r, env, hr)),
            SymVal::Partial(t, _) if self.is_native(*t) => false,
            SymVal::Partial(t, args) if env.is_empty() => self.may_equal_in(path, &self.sigs[t].templates[args.len() - 1], args, h),
            SymVal::Partial(..) | SymVal::Forced(_) if !env.is_empty() => self.may_equal(path, &self.subst(v, env), h),
            SymVal::Forced(v) => self.shape(path, v).is_none_or(|s| match (s, node) {
                (Shape::Leaf, Node::Leaf) => true,
                (Shape::Stem(c), Node::Stem(hc)) => self.may_equal(path, &c, hc),
                (Shape::Fork(l, r), Node::Fork(hl, hr)) => self.may_equal(path, &l, hl) && self.may_equal(path, &r, hr),
                _ => false,
            }),
            SymVal::Partial(..) => unreachable!("handled above"),
        }
    }

    /// The interpreter intercepts `tree_eq`/`m_advance` by handle; a head that might be one
    /// at runtime must go through the interpreter.
    fn native_risk(&self, path: &Path, v: &SymVal) -> bool {
        self.natives().any(|n| self.may_equal(path, v, n))
    }

    /// A register whose identity with a constant is necessary for `v` to be the first native
    /// handle it may equal: a failed runtime guard on it rules that native out (the next one,
    /// if any, gets its own guard). `None` when some native has no such register (one behind
    /// a suspension, say), so the guards could never rule them all out.
    fn native_guard(&self, path: &Path, v: &SymVal) -> Option<(VReg, u32)> {
        let pairs: Option<Vec<(VReg, u32)>> = self.natives().filter(|&n| self.may_equal(path, v, n)).map(|n| self.id_pair(path, v, n)).collect();
        pairs?.first().copied()
    }

    fn id_pair(&self, path: &Path, v: &SymVal, h: u32) -> Option<(VReg, u32)> {
        match (v, self.arena.node(h)) {
            (SymVal::Reg(r), _) => Some((*r, h)),
            (SymVal::VStem(c), Node::Stem(hc)) => self.id_pair(path, c, hc),
            (SymVal::VFork(l, r), Node::Fork(hl, hr)) => self.id_pair(path, l, hl).or_else(|| self.id_pair(path, r, hr)),
            (SymVal::Partial(t, args), _) if !self.is_native(*t) => self.id_pair(path, &self.instantiate(*t, args), h),
            _ => None,
        }
    }

    /// Built from constants only (so foldable at compile time).
    fn is_static(&self, v: &SymVal) -> bool {
        match v {
            SymVal::Const(_) => true,
            SymVal::Reg(_) => false,
            SymVal::VStem(c) => self.is_static(c),
            SymVal::VFork(l, r) => self.is_static(l) && self.is_static(r),
            SymVal::Partial(t, args) => !self.is_native(*t) && args.iter().all(|a| self.is_static(a)),
            SymVal::Forced(_) => false,
        }
    }

    /// Intern a static value.
    fn static_handle(&mut self, v: &SymVal) -> u32 {
        match v {
            SymVal::Const(h) => *h,
            SymVal::VStem(c) => {
                let c = self.static_handle(c);
                self.arena.stem(c)
            }
            SymVal::VFork(l, r) => {
                let l = self.static_handle(l);
                let r = self.static_handle(r);
                self.arena.fork(l, r)
            }
            SymVal::Partial(t, args) => {
                let v = self.instantiate(*t, args);
                self.static_handle(&v)
            }
            SymVal::Reg(_) | SymVal::Forced(_) => unreachable!("static_handle on a runtime value"),
        }
    }

    // ── materialization: a virtual value escaping into IR becomes a real handle ──

    fn materialize(&mut self, out: &mut Vec<IrStmt>, v: &SymVal) -> Lr<VReg> {
        if self.pure {
            return Err(NotPure);
        }
        match v {
            SymVal::Reg(r) => Ok(*r),
            SymVal::Const(h) => self.emit(out, IrOp::Const(*h)),
            SymVal::Partial(t, args) if self.is_native(*t) => {
                let func = self.emit(out, IrOp::Const(*t))?;
                let arg = self.materialize(out, &args[0])?;
                let pic_slot = self.pic();
                self.emit(out, IrOp::CallDynamic { func, arg, pic_slot })
            }
            _ if self.is_static(v) => {
                let h = self.static_handle(v);
                self.emit(out, IrOp::Const(h))
            }
            SymVal::Partial(t, args) => {
                let v = self.instantiate(*t, args);
                self.materialize(out, &v)
            }
            SymVal::Forced(v) => {
                let r = self.materialize(out, v)?;
                if self.forced.contains(&r) {
                    Ok(r)
                } else {
                    self.emit(out, IrOp::Whnf(r))
                }
            }
            SymVal::VStem(c) => {
                let c = self.materialize(out, c)?;
                self.emit(out, IrOp::MkStem(c))
            }
            SymVal::VFork(l, r) => {
                let l = self.materialize(out, l)?;
                let r = self.materialize(out, r)?;
                self.emit(out, IrOp::MkFork(l, r))
            }
        }
    }

    // ── the symbolic machine ──

    fn step(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, step: Step) -> Lr<Flow> {
        match step {
            Step::Apply(f, x) => self.apply(path, out, f, x),
            Step::Residual(f, x) => self.residual(path, out, f, x),
            Step::Unfold(h, x) => {
                self.stats.steps += 1;
                self.dispatch_node(path, out, h, x)
            }
            Step::Deliver(v) => Ok(match path.stack.pop() {
                None => Flow::Done(v),
                Some(Cont::ApplyTo(a)) => Flow::Next(Step::Apply(v, a)),
                Some(Cont::ApplyResultTo(g)) => Flow::Next(Step::Apply(g, v)),
                Some(Cont::SAfterCx(b, x)) => Flow::Next(Step::KOr(v, b, x)),
            }),
            Step::KOr(v, b, x) => {
                if let Some(flow) = self.fuse_extra_arg(path, out, &v, &b, &x)? {
                    return Ok(flow);
                }
                self.k_or(path, out, v, b, x)
            }
            Step::BxThen(r, b, x) => match self.k_test(path, &b) {
                KTest::Yes(u) => Ok(Flow::Next(Step::Apply(r, u))),
                KTest::No => {
                    path.stack.push(Cont::ApplyResultTo(r));
                    Ok(Flow::Next(Step::Apply(b, x)))
                }
                KTest::Unknown => {
                    let fallback = Fallback::SApply(r.clone(), b.clone(), x.clone());
                    let push = Some(Cont::ApplyResultTo(r.clone()));
                    self.branch_k(path, out, b.clone(), OnK::ApplyTo(r), push, Step::Apply(b, x), fallback)
                }
            },
        }
    }

    /// The S rule's tail on `v`: `w` if `v = K w`, else `BxThen`.
    fn k_or(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, v: SymVal, b: SymVal, x: SymVal) -> Lr<Flow> {
        match self.k_test(path, &v) {
            KTest::Yes(w) => Ok(Flow::Next(Step::Deliver(w))),
            KTest::No => Ok(Flow::Next(Step::BxThen(v, b, x))),
            KTest::Unknown => {
                let fallback = Fallback::SApply(v.clone(), b.clone(), x.clone());
                self.branch_k(path, out, v.clone(), OnK::Deliver, None, Step::BxThen(v, b, x), fallback)
            }
        }
    }

    /// `(c x)(b x)` where `c x` was just computed by a call to a function with a longer
    /// extended arity, and `b x` folds to a value with no IR (so computing it first is
    /// unobservable): one call with that value as an extra argument. `(K w) u = w` is the
    /// discard either way, decided at runtime by the callee. A call left short of any arity
    /// the callee has code for is split again afterwards (`legalize`).
    fn fuse_extra_arg(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, v: &SymVal, b: &SymVal, x: &SymVal) -> Lr<Option<Flow>> {
        let Some(d) = self.extendable_call(path, out, v, &[b, x]) else { return Ok(None) };
        let bv = match self.k_test(path, b) {
            KTest::Yes(u) => u,
            _ => match self.pure_value(path, Step::Apply(b.clone(), x.clone())) {
                Some(u) => u,
                None => return Ok(None),
            },
        };
        let (target, mut args) = self.take_call(out, d);
        args.push(bv);
        self.call_or_partial(path, out, target, args).map(Some)
    }

    /// The S rule `(c x)(b x)` where `c` was just returned by a call to a function with a
    /// longer extended arity: `c x` is that call with `x` (a value) appended, so the closure
    /// is never built, and the rule's tail may then fuse the next argument the same way.
    fn fuse_s_arg(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, c: &SymVal, b: &SymVal, x: &SymVal) -> Lr<Option<Flow>> {
        let Some(d) = self.extendable_call(path, out, c, &[b, x]) else { return Ok(None) };
        let (target, mut args) = self.take_call(out, d);
        args.push(x.clone());
        path.stack.push(Cont::SAfterCx(b.clone(), x.clone()));
        self.call_or_partial(path, out, target, args).map(Some)
    }

    /// `v` is the result of the last statement, a direct call that could take more arguments,
    /// used nowhere else (not on the stack, in `others`, or in a fact): its register.
    fn extendable_call(&self, path: &Path, out: &[IrStmt], v: &SymVal, others: &[&SymVal]) -> Option<VReg> {
        let SymVal::Reg(d) = *v else { return None };
        let Some(IrStmt { dst, op: IrOp::CallDirect { target, args } }) = out.last() else { return None };
        if *dst != d || self.sigs.get(target).is_none_or(|s| s.ext <= args.len()) {
            return None;
        }
        let mentions = |v: &SymVal| v.mentions(d);
        let in_stack = path.stack.iter().any(|c| match c {
            Cont::ApplyTo(a) | Cont::ApplyResultTo(a) => mentions(a),
            Cont::SAfterCx(a, b) => mentions(a) || mentions(b),
        });
        let in_facts = path.facts.contains_key(&d) || path.facts.values().any(|f| f.mentions(d));
        (!in_stack && !in_facts && !others.iter().any(|v| mentions(v))).then_some(d)
    }

    /// Remove the last statement, the direct call defining `d`: its target and arguments.
    fn take_call(&mut self, out: &mut Vec<IrStmt>, d: VReg) -> (u32, Vec<SymVal>) {
        let Some(IrStmt { dst, op: IrOp::CallDirect { target, args } }) = out.pop() else { unreachable!("checked by extendable_call") };
        debug_assert_eq!(dst, d);
        self.stmt_count -= 1;
        self.stats.call_direct -= 1;
        (target, args.into_iter().map(SymVal::Reg).collect())
    }

    /// `step` run to a value with no IR, on this path's facts, or `None`.
    fn pure_value(&mut self, path: &Path, mut step: Step) -> Option<SymVal> {
        let was = std::mem::replace(&mut self.pure, true);
        let mut p = Path { stack: Vec::new(), facts: path.facts.clone(), depth: path.depth, ne: path.ne.clone() };
        let mut scratch = Vec::new();
        let r = loop {
            match self.step(&mut p, &mut scratch, step) {
                Ok(Flow::Next(s)) => step = s,
                Ok(Flow::Done(v)) => break Some(v),
                _ => break None,
            }
        };
        self.pure = was;
        r
    }

    fn apply(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, f: SymVal, x: SymVal) -> Lr<Flow> {
        self.stats.steps += 1;
        if self.exhausted() {
            return self.residual(path, out, f, x);
        }
        let native_head = matches!(&f, SymVal::Const(h) if self.is_native(*h));
        if !native_head && self.fold_budget > 0 && self.is_static(&f) && self.is_static(&x) {
            return self.fold(path, out, f, x);
        }
        match f {
            SymVal::Const(h) => self.apply_const(path, out, h, x),
            SymVal::Partial(t, args) if self.is_native(t) => self.saturate_tree_eq(out, args, x),
            _ if self.native_risk(path, &f) => match self.native_guard(path, &f) {
                Some((val, expect)) if !self.pure && path.depth < MAX_BRANCH_DEPTH && !self.exhausted() && self.dispatchable(path, &f) => {
                    self.stats.guards += 1;
                    let arm = |p: &Path| Path { depth: p.depth + 1, ..p.clone() };
                    let on_match = Arm { path: arm(path), prelude: Vec::new(), step: Step::Residual(f.clone(), x.clone()) };
                    let mut fail = arm(path);
                    fail.ne.push((val, expect));
                    let on_fail = Arm { path: fail, prelude: Vec::new(), step: Step::Apply(f, x) };
                    Ok(Flow::GuardId { val, expect, on_match, on_fail })
                }
                _ => self.residual(path, out, f, x),
            },
            SymVal::Partial(t, mut args) => {
                args.push(x);
                self.call_or_partial(path, out, t, args)
            }
            SymVal::Reg(r) => match path.facts.get(&r).cloned() {
                Some(fact) if fact.exact || self.natives().next().is_none() => self.dispatch_shape(path, out, f, fact.shape, x),
                _ => self.residual(path, out, f, x),
            },
            SymVal::VFork(..) if self.is_virtual_fix(path, &f) => self.residual(path, out, f, x),
            SymVal::VStem(_) | SymVal::VFork(..) => {
                let shape = self.shape(path, &f).expect("virtual values have a shape");
                self.dispatch_shape(path, out, f, shape, x)
            }
            SymVal::Forced(ref v) => match self.shape(path, v) {
                Some(shape) => self.dispatch_shape(path, out, f, shape, x),
                None => self.residual(path, out, f, x),
            },
        }
    }

    /// Whether `apply` can do better than a dynamic call on `f` once natives are ruled out:
    /// `f`'s shape is known. Otherwise a native guard would only duplicate the same call.
    fn dispatchable(&self, path: &Path, f: &SymVal) -> bool {
        match f {
            SymVal::Reg(r) => path.facts.get(r).is_some_and(|fact| fact.exact),
            SymVal::Forced(v) => self.shape(path, v).is_some(),
            _ => true,
        }
    }

    /// A closed application: run it now with the interpreter. A failure (loop or budget)
    /// stays a runtime call, which fails the same way.
    fn fold(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, f: SymVal, x: SymVal) -> Lr<Flow> {
        let (fh, xh) = (self.static_handle(&f), self.static_handle(&x));
        let mut budget = FOLD_STEP_BUDGET.min(self.fold_budget);
        let start = budget;
        let r = self.arena.detached(|a| a.reduce(fh, xh, &mut budget));
        self.fold_budget -= start - budget;
        match r {
            Ok(v) => Ok(Flow::Next(Step::Deliver(SymVal::Const(v)))),
            Err(_) => self.residual(path, out, SymVal::Const(fh), SymVal::Const(xh)),
        }
    }

    fn apply_const(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, h: u32, x: SymVal) -> Lr<Flow> {
        if h != 0 && h == self.arena.tree_eq_id {
            return Ok(Flow::Next(Step::Deliver(SymVal::Partial(h, vec![x]))));
        }
        if self.is_native(h) {
            return self.residual(path, out, SymVal::Const(h), x);
        }
        let big = || self.stmt_count >= INLINE_STMTS && self.arena.jit.code.get(&h).is_some_and(|c| c.stmt_count() >= BIG_CALLEE);
        if self.sigs.get(&h).is_some_and(|s| s.recursive || h == self.self_h) || (self.sigs.contains_key(&h) && big()) {
            return self.call_or_partial(path, out, h, vec![x]);
        }
        if self.is_fix(h) {
            // An unknown recursion: unrolling it would only run out of budget.
            return self.residual(path, out, SymVal::Const(h), x);
        }
        self.dispatch_node(path, out, h, x)
    }

    fn dispatch_node(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, h: u32, x: SymVal) -> Lr<Flow> {
        match self.arena.node(h) {
            Node::Susp(..) => self.residual(path, out, SymVal::Const(h), x),
            Node::Leaf => self.dispatch_shape(path, out, SymVal::Const(h), Shape::Leaf, x),
            Node::Stem(a) => self.dispatch_shape(path, out, SymVal::Const(h), Shape::Stem(SymVal::Const(a)), x),
            Node::Fork(a, b) => self.dispatch_fork(path, out, SymVal::Const(h), SymVal::Const(a), SymVal::Const(b), x),
        }
    }

    fn dispatch_shape(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, head: SymVal, shape: Shape, x: SymVal) -> Lr<Flow> {
        match shape {
            Shape::Leaf => {
                self.stats.virtual_built += 1;
                Ok(Flow::Next(Step::Deliver(vstem(x))))
            }
            Shape::Stem(a) => {
                self.stats.virtual_built += 1;
                Ok(Flow::Next(Step::Deliver(vfork(a, x))))
            }
            Shape::Fork(a, b) => self.dispatch_fork(path, out, head, a, b, x),
        }
    }

    /// `△ a b x`: K, S or triage by `a`'s shape.
    fn dispatch_fork(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, head: SymVal, a: SymVal, b: SymVal, x: SymVal) -> Lr<Flow> {
        match self.shape(path, &a) {
            None => self.residual(path, out, head, x),
            Some(Shape::Leaf) => Ok(Flow::Next(Step::Deliver(b))),
            Some(Shape::Stem(c)) => self.s_rule(path, out, head, c, b, x),
            Some(Shape::Fork(w, u)) => self.triage(path, out, head, (w, u, b), x),
        }
    }

    /// `△ (△ c) b x → (c x)(b x)`, with interp.rs's two discards: `c = K v` reads `v`
    /// without applying `c`, and `c x = K w` returns `w` without ever applying `b`.
    fn s_rule(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, head: SymVal, c: SymVal, b: SymVal, x: SymVal) -> Lr<Flow> {
        if let Some(flow) = self.fuse_s_arg(path, out, &c, &b, &x)? {
            return Ok(flow);
        }
        match self.k_test(path, &c) {
            KTest::Yes(v) => Ok(Flow::Next(Step::KOr(v, b, x))),
            KTest::No => {
                path.stack.push(Cont::SAfterCx(b, x.clone()));
                Ok(Flow::Next(Step::Apply(c, x)))
            }
            KTest::Unknown => {
                let push = Some(Cont::SAfterCx(b.clone(), x.clone()));
                let on_k = OnK::KOr(b, x.clone());
                self.branch_k(path, out, c.clone(), on_k, push, Step::Apply(c, x.clone()), Fallback::Residual(head, x))
            }
        }
    }

    /// `△ (△ w u) b x`: `w` on a leaf, `u v` on `△ v`, `b s t` on `△ s t`.
    fn triage(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, head: SymVal, (w, u, b): (SymVal, SymVal, SymVal), x: SymVal) -> Lr<Flow> {
        let shape = self.shape(path, &x);
        let leaf = SymVal::Const(LEAF_ID);
        if shape.is_none() && w == leaf && u == leaf && b == leaf {
            // I = triage(△, △, △) rebuilds its argument's WHNF.
            return Ok(Flow::Next(Step::Deliver(self.forced_val(x, Some(path)))));
        }
        match shape {
            Some(Shape::Leaf) => Ok(Flow::Next(Step::Deliver(w))),
            Some(Shape::Stem(v)) => Ok(Flow::Next(Step::Apply(u, v))),
            Some(Shape::Fork(s, t)) => {
                path.stack.push(Cont::ApplyTo(t));
                Ok(Flow::Next(Step::Apply(b, s)))
            }
            None => {
                if self.pure {
                    return Err(NotPure);
                }
                if path.depth >= MAX_BRANCH_DEPTH || self.exhausted() {
                    return self.residual(path, out, head, x);
                }
                let r = self.materialize(out, &x)?;
                let arm_path = || Path { depth: path.depth + 1, ..path.clone() };
                if let Some(&(val, expect)) = self.eq_defs.get(&r) {
                    // triage of `tree_eq a c`: tt is △ (→ w), ff is △ △ (→ u △).
                    self.stats.guards += 1;
                    let on_match = Arm { path: arm_path(), prelude: Vec::new(), step: Step::Deliver(w) };
                    let on_fail = Arm { path: arm_path(), prelude: Vec::new(), step: Step::Apply(u, leaf) };
                    return Ok(Flow::Guard { val, expect, on_match, on_fail });
                }
                self.stats.switch_tags += 1;
                let exact = self.forced.contains(&r);
                let fact = |shape| Fact { shape, exact };
                let mut lp = arm_path();
                lp.facts.insert(r, fact(Shape::Leaf));
                let mut sp = arm_path();
                let mut s_pre = Vec::new();
                let c = SymVal::Reg(self.emit(&mut s_pre, IrOp::Child0(r))?);
                sp.facts.insert(r, fact(Shape::Stem(c.clone())));
                let mut fp = arm_path();
                let mut f_pre = Vec::new();
                let s = SymVal::Reg(self.emit(&mut f_pre, IrOp::Child0(r))?);
                let t = SymVal::Reg(self.emit(&mut f_pre, IrOp::Child1(r))?);
                fp.facts.insert(r, fact(Shape::Fork(s.clone(), t.clone())));
                fp.stack.push(Cont::ApplyTo(t));
                Ok(Flow::Switch {
                    val: r,
                    leaf: Arm { path: lp, prelude: Vec::new(), step: Step::Deliver(w) },
                    stem: Arm { path: sp, prelude: s_pre, step: Step::Apply(u, c) },
                    fork: Arm { path: fp, prelude: f_pre, step: Step::Apply(b, s) },
                })
            }
        }
    }

    /// Branch on whether `val` is `K w`: `on_k` gets `w`; the other arm pushes `push` and
    /// runs `other` (where alone the S rule's `b x` may appear).
    #[allow(clippy::too_many_arguments)]
    fn branch_k(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, val: SymVal, on_k: OnK, push: Option<Cont>, other: Step, fallback: Fallback) -> Lr<Flow> {
        if self.pure {
            return Err(NotPure);
        }
        if path.depth >= MAX_BRANCH_DEPTH || self.exhausted() {
            return match fallback {
                Fallback::SApply(cx, b, x) => {
                    let cx = self.materialize(out, &cx)?;
                    let b = self.materialize(out, &b)?;
                    let x = self.materialize(out, &x)?;
                    let r = self.emit(out, IrOp::SApply { cx, b, x })?;
                    Ok(Flow::Next(Step::Deliver(SymVal::Reg(r))))
                }
                Fallback::Residual(f, x) => self.residual(path, out, f, x),
            };
        }
        self.stats.if_ks += 1;
        let r = self.materialize(out, &val)?;
        let mut k_path = Path { depth: path.depth + 1, ..path.clone() };
        let mut prelude = Vec::new();
        let w = match &val {
            SymVal::VFork(a, w) => {
                if let SymVal::Reg(ar) = **a {
                    k_path.facts.insert(ar, Fact { shape: Shape::Leaf, exact: true });
                }
                (**w).clone()
            }
            _ => SymVal::Reg(self.emit(&mut prelude, IrOp::Child1(r))?),
        };
        k_path.facts.insert(r, Fact { shape: Shape::Fork(SymVal::Const(LEAF_ID), w.clone()), exact: true });
        let mut o_path = Path { depth: path.depth + 1, ..path.clone() };
        o_path.stack.extend(push);
        Ok(Flow::IfK {
            val: r,
            on_k: Arm { path: k_path, prelude, step: on_k.step(w) },
            on_other: Arm { path: o_path, prelude: Vec::new(), step: other },
        })
    }

    /// `tree_eq a x`: the hash-cons compare, folded when both sides are one value.
    fn saturate_tree_eq(&mut self, out: &mut Vec<IrStmt>, args: Vec<SymVal>, x: SymVal) -> Lr<Flow> {
        let a = &args[0];
        if *a == x {
            return Ok(Flow::Next(Step::Deliver(SymVal::Const(self.arena.tt))));
        }
        let ra = self.materialize(out, a)?;
        let rx = self.materialize(out, &x)?;
        let d = self.emit(out, IrOp::Eq(ra, rx))?;
        match (a, &x) {
            (_, SymVal::Const(c)) => {
                self.eq_defs.insert(d, (ra, *c));
            }
            (SymVal::Const(c), _) => {
                self.eq_defs.insert(d, (rx, *c));
            }
            _ => {}
        }
        Ok(Flow::Next(Step::Deliver(SymVal::Reg(d))))
    }

    /// A known function with `args`: a partial until saturated, then a call (a loop when it
    /// is this function, in tail position, with this function's arity). A function with an
    /// extended arity takes its extra arguments from `ApplyTo` frames on top of the stack
    /// (values already, so nothing is evaluated early), when there are enough of them.
    fn call_or_partial(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, t: u32, mut args: Vec<SymVal>) -> Lr<Flow> {
        let sig = &self.sigs[&t];
        if args.len() < sig.arity {
            return Ok(Flow::Next(Step::Deliver(SymVal::Partial(t, args))));
        }
        if sig.ext > args.len() {
            let need = sig.ext - args.len();
            let n = path.stack.len();
            if n >= need + self.floor && path.stack[n - need..].iter().all(|c| matches!(c, Cont::ApplyTo(_))) {
                for _ in 0..need {
                    if let Some(Cont::ApplyTo(a)) = path.stack.pop() {
                        args.push(a);
                    }
                }
            }
        }
        let regs = args.iter().map(|a| self.materialize(out, a)).collect::<Lr<Vec<_>>>()?;
        if path.stack.is_empty() {
            if t == self.self_h && regs.len() == self.loop_arity {
                self.stats.tail_self_loops += 1;
                return Ok(Flow::Term(IrTerm::TailSelfLoop(regs)));
            }
            self.stats.tail_call_direct += 1;
            return Ok(Flow::Term(IrTerm::TailCallDirect { target: t, args: regs }));
        }
        let d = self.emit(out, IrOp::CallDirect { target: t, args: regs })?;
        Ok(Flow::Next(Step::Deliver(SymVal::Reg(d))))
    }

    /// Hand `f x` to the runtime (compiled code if `f` has some, else the interpreter).
    fn residual(&mut self, path: &mut Path, out: &mut Vec<IrStmt>, f: SymVal, x: SymVal) -> Lr<Flow> {
        let func = self.materialize(out, &f)?;
        let arg = self.materialize(out, &x)?;
        let pic_slot = self.pic();
        if path.stack.is_empty() {
            self.stats.call_dynamic += 1;
            return Ok(Flow::Term(IrTerm::TailCallDynamic { func, arg, pic_slot }));
        }
        let d = self.emit(out, IrOp::CallDynamic { func, arg, pic_slot })?;
        Ok(Flow::Next(Step::Deliver(SymVal::Reg(d))))
    }

    /// Split every call to a known function at an arity it has no code for (a fused chain
    /// that stopped short of the extended arity) into its saturated call and dynamic calls
    /// for the rest.
    fn legalize(&mut self) {
        let sigs = self.sigs;
        let has_code = |t: u32, n: usize| sigs.get(&t).is_none_or(|s| n == 1 || n == s.arity || n == s.ext);
        for bi in 0..self.blocks.len() {
            let mut stmts = Vec::with_capacity(self.blocks[bi].stmts.len());
            for st in std::mem::take(&mut self.blocks[bi].stmts) {
                match st.op {
                    IrOp::CallDirect { target, ref args } if !has_code(target, args.len()) => {
                        let (head, rest) = args.split_at(sigs[&target].arity);
                        let mut f = self.new_reg();
                        stmts.push(IrStmt { dst: f, op: IrOp::CallDirect { target, args: head.to_vec() } });
                        for (i, &x) in rest.iter().enumerate() {
                            let pic_slot = self.pic();
                            let dst = if i + 1 == rest.len() { st.dst } else { self.new_reg() };
                            stmts.push(IrStmt { dst, op: IrOp::CallDynamic { func: f, arg: x, pic_slot } });
                            f = dst;
                        }
                    }
                    _ => stmts.push(st),
                }
            }
            if let IrTerm::TailCallDirect { target, args } = self.blocks[bi].term.clone() {
                if !has_code(target, args.len()) {
                    let (head, rest) = args.split_at(sigs[&target].arity);
                    let (last, mid) = rest.split_last().expect("longer than the saturated arity");
                    let mut f = self.new_reg();
                    stmts.push(IrStmt { dst: f, op: IrOp::CallDirect { target, args: head.to_vec() } });
                    for &x in mid {
                        let pic_slot = self.pic();
                        let dst = self.new_reg();
                        stmts.push(IrStmt { dst, op: IrOp::CallDynamic { func: f, arg: x, pic_slot } });
                        f = dst;
                    }
                    let pic_slot = self.pic();
                    self.blocks[bi].term = IrTerm::TailCallDynamic { func: f, arg: *last, pic_slot };
                }
            }
            self.blocks[bi].stmts = stmts;
        }
    }

    // ── drivers ──

    fn new_reg(&mut self) -> VReg {
        self.next_reg += 1;
        VReg(self.next_reg - 1)
    }

    /// Lift one path into a block (and its arms into theirs), stored at `at` when given.
    fn run(&mut self, at: Option<BlockId>, param: Option<VReg>, mut path: Path, mut out: Vec<IrStmt>, mut step: Step, mut exit: Option<Exit>) -> Lr<BlockId> {
        let term = loop {
            if let (Step::Deliver(v), Some(e)) = (&step, exit) {
                if path.stack.len() == e.depth {
                    match e.late.filter(|_| self.bypass && self.is_function(v)) {
                        Some(i) => exit = self.late_exit(i),
                        None => {
                            let arg = self.materialize(&mut out, v)?;
                            self.entered.insert(e.target.0);
                            break IrTerm::Jump { target: e.target, arg };
                        }
                    }
                }
            }
            self.floor = exit.map_or(0, |e| e.depth);
            let branch = match self.step(&mut path, &mut out, step)? {
                Flow::Next(s) => {
                    step = s;
                    continue;
                }
                Flow::Done(v) => break IrTerm::Return(self.materialize(&mut out, &v)?),
                Flow::Term(t) => break t,
                branch => branch,
            };
            let join = self.join_depth(&branch, &path, exit).map(|depth| self.new_exit(depth, exit));
            let arm_exit = join.or(exit);
            let term = match branch {
                Flow::Switch { val, leaf, stem, fork } => {
                    let (leaf, stem, fork) = (self.run_arm(leaf, arm_exit)?, self.run_arm(stem, arm_exit)?, self.run_arm(fork, arm_exit)?);
                    IrTerm::SwitchTag { val, leaf, stem, fork }
                }
                Flow::IfK { val, on_k, on_other } => {
                    let (on_k, on_other) = (self.run_arm(on_k, arm_exit)?, self.run_arm(on_other, arm_exit)?);
                    IrTerm::IfK { val, on_k, on_other }
                }
                Flow::Guard { val, expect, on_match, on_fail } => {
                    let (on_match, on_fail) = (self.run_arm(on_match, arm_exit)?, self.run_arm(on_fail, arm_exit)?);
                    IrTerm::GuardConst { val, expect, on_match, on_fail }
                }
                Flow::GuardId { val, expect, on_match, on_fail } => {
                    let (on_match, on_fail) = (self.run_arm(on_match, arm_exit)?, self.run_arm(on_fail, arm_exit)?);
                    IrTerm::GuardId { val, expect, on_match, on_fail }
                }
                Flow::Next(_) | Flow::Done(_) | Flow::Term(_) => unreachable!("handled above"),
            };
            // the join, then each late join below it that an arm made
            let mut next = join;
            while let Some(j) = next {
                next = j.late.and_then(|i| self.lates[i].exit);
                if self.entered.contains(&j.target.0) {
                    self.stats.joins += 1;
                    path.stack.truncate(j.depth);
                    self.run(Some(j.target), Some(j.phi), path.clone(), Vec::new(), Step::Deliver(SymVal::Reg(j.phi)), next.or(exit))?;
                }
            }
            break term;
        };
        let block = IrBlock { param, stmts: out, term };
        Ok(match at {
            Some(id) => {
                self.blocks[id.0 as usize] = block;
                id
            }
            None => {
                self.blocks.push(block);
                BlockId(self.blocks.len() as u32 - 1)
            }
        })
    }

    /// Where a branch's arms meet again, if they do: at the branch's depth when its value
    /// flows on as an argument (or it guards a native), unless that is the enclosing exit's
    /// depth already, where they simply take that exit.
    fn join_depth(&self, branch: &Flow, path: &Path, exit: Option<Exit>) -> Option<usize> {
        let n = path.stack.len();
        let joins = matches!(branch, Flow::GuardId { .. }) && n > 0 || matches!(path.stack.last(), Some(Cont::ApplyResultTo(_)));
        (joins && exit.is_none_or(|e| e.depth < n)).then_some(n)
    }

    /// A value worth carrying on with rather than joining: a function whose rule (K, S or
    /// triage) is known now, so applying it folds — a constant other than `tt` (a leaf) and
    /// `ff` (a stem of a leaf), or a closure not yet built over a known head. Data built from
    /// registers (`pair(a, b)`) joins: applying it could not fold anyway.
    fn is_function(&self, v: &SymVal) -> bool {
        let known = |v: &SymVal| !matches!(v, SymVal::Reg(_) | SymVal::Forced(_));
        match v {
            SymVal::Const(h) => match self.arena.node(*h) {
                Node::Fork(..) => true,
                Node::Stem(c) => c != LEAF_ID,
                _ => false,
            },
            SymVal::VStem(c) => known(c) && **c != SymVal::Const(LEAF_ID),
            SymVal::VFork(a, _) => known(a),
            SymVal::Partial(..) => true,
            _ => false,
        }
    }

    /// An empty join block at `depth` inside `outer`, to be filled once its arms are lifted.
    fn new_exit(&mut self, depth: usize, outer: Option<Exit>) -> Exit {
        self.blocks.push(IrBlock { param: None, stmts: Vec::new(), term: IrTerm::Return(VReg(0)) });
        let late = (depth >= 1).then(|| {
            self.lates.push(Late { depth: depth - 1, outer, exit: None });
            self.lates.len() - 1
        });
        Exit { depth, target: BlockId(self.blocks.len() as u32 - 1), phi: self.new_reg(), late }
    }

    /// The exit an arm bypassing a join continues with: its late join (made now if needed),
    /// or the enclosing exit when that sits at the late depth already (none at depth 0).
    fn late_exit(&mut self, i: usize) -> Option<Exit> {
        let Late { depth, outer, exit } = self.lates[i];
        if let Some(o) = outer.filter(|o| o.depth == depth) {
            return Some(o);
        }
        if depth == 0 && outer.is_none() {
            return None;
        }
        if exit.is_none() {
            let e = self.new_exit(depth, outer);
            self.lates[i].exit = Some(e);
        }
        self.lates[i].exit
    }

    fn run_arm(&mut self, arm: Arm, exit: Option<Exit>) -> Lr<BlockId> {
        self.run(None, None, arm.path, arm.prelude, arm.step, exit)
    }

    /// Fold `step` to a value with no IR at all.
    fn probe(&mut self, mut step: Step) -> Lr<SymVal> {
        let mut path = Path::default();
        let mut out = Vec::new();
        loop {
            match self.step(&mut path, &mut out, step)? {
                Flow::Next(s) => step = s,
                Flow::Done(v) => return Ok(v),
                _ => return Err(NotPure),
            }
        }
    }

    /// A partial that is the same tree whatever its arguments, and not `K`-shaped.
    fn is_closure(&self, v: &SymVal) -> bool {
        let shaped = match v {
            SymVal::VStem(_) | SymVal::VFork(..) => true,
            SymVal::Partial(t, _) => !self.is_native(*t),
            _ => false,
        };
        shaped && matches!(self.k_test(&Path::default(), v), KTest::No)
    }
}

fn param(i: usize) -> SymVal {
    SymVal::Reg(VReg(i as u32))
}

/// Lift one function of `params` parameters, starting from `start` applied to parameter 0
/// with `stack` pending (the remaining parameters, for a saturated entry).
/// Arms that choose a closure first carry on with it (`Late`); when that copies too much
/// (the function outgrows its budget), they join like any other value instead.
fn lift_fn(arena: &mut Arena, sigs: &Sigs, h: u32, params: usize, start: u32, stack: Vec<Cont>) -> Option<IrFunc> {
    match lift_fn_with(arena, sigs, h, params, start, stack.clone(), true) {
        Some(f) if !f.stats.exhausted => Some(f),
        carried => lift_fn_with(arena, sigs, h, params, start, stack, false).or(carried),
    }
}

fn lift_fn_with(arena: &mut Arena, sigs: &Sigs, h: u32, params: usize, start: u32, stack: Vec<Cont>, bypass: bool) -> Option<IrFunc> {
    let mut l = Lifter::new(arena, sigs, h, params, false);
    l.bypass = bypass;
    let path = Path { stack, ..Path::default() };
    let entry = l.run(None, None, path, Vec::new(), Step::Unfold(start, param(0)), None).ok()?;
    l.legalize();
    let mut stats = l.stats;
    stats.exhausted = l.exhausted();
    let mut f = IrFunc {
        arity: params,
        entry,
        num_regs: l.next_reg,
        blocks: l.blocks,
        deps: Vec::new(),
        num_pic_slots: l.pic_slots,
        use_memo: false,
        stats,
    };
    f.eliminate_dead();
    Some(f)
}

/// `f`'s parameters 1.. as the frames a saturated lift starts with.
fn param_stack(params: usize) -> Vec<Cont> {
    (1..params).rev().map(|i| Cont::ApplyTo(param(i))).collect()
}

/// Whether parameter `p` is really used: applied, inspected, passed to a known function,
/// moved to another parameter, or returned; not only handed to an unknown function,
/// captured in a closure, or carried through a loop in its own place.
fn absorbs(f: &IrFunc, p: VReg) -> bool {
    let used = |uses: &mut dyn FnMut(&mut Vec<VReg>)| {
        let mut u = Vec::new();
        uses(&mut u);
        u.contains(&p)
    };
    f.blocks.iter().any(|b| {
        let in_op = b.stmts.iter().any(|s| match &s.op {
            IrOp::CallDynamic { func, .. } => *func == p,
            IrOp::MkStem(_) | IrOp::MkFork(..) | IrOp::SApply { .. } | IrOp::Const(_) => false,
            op => used(&mut |u| op.uses(u)),
        });
        in_op
            || match &b.term {
                IrTerm::TailCallDynamic { func, .. } => *func == p,
                IrTerm::TailSelfLoop(args) => args.iter().enumerate().any(|(i, &a)| a == p && i != p.0 as usize),
                t => used(&mut |u| t.uses(u)),
            }
    })
}

/// Whether a function makes calls that return to it (the work a memo probe can skip).
fn has_inner_calls(f: &IrFunc) -> bool {
    f.blocks.iter().flat_map(|b| &b.stmts).any(|s| matches!(s.op, IrOp::CallDirect { .. } | IrOp::CallDynamic { .. } | IrOp::SApply { .. }))
}

/// Whether a two-argument function should probe the two-argument cache: its curried calls
/// hit the memo at tier 0, or it is a recursion doing real work per call (not a tail loop
/// accumulating a result, whose arguments never repeat).
fn memo2_pays(f: &IrFunc, memo_pays: bool, recursive: bool) -> bool {
    let inner = has_inner_calls(f);
    let tail_loop = f.stats.tail_self_loops > 0 && !inner;
    f.arity == 2 && !tail_loop && (memo_pays || (recursive && inner))
}

/// Lift handle `h`: the exact one-argument entry, plus a saturated entry when the arity
/// probe finds more parameters (and an extended one for a continuation, see the module
/// doc). `None` for handles that are not S/triage forks, natives, or a lift that fails.
pub(crate) fn compile(arena: &mut Arena, h: u32) -> Option<Compiled> {
    match arena.node(h) {
        Node::Fork(a, _) if !matches!(arena.node(a), Node::Leaf) => {}
        _ => return None,
    }
    let is_native = |a: &Arena, x: u32| x != 0 && (x == a.tree_eq_id || x == a.machine_id);
    if is_native(arena, h) {
        return None;
    }
    let fix_body = fixpoint::fix_body(arena, h).filter(|&b| !is_native(arena, b));
    let recursive = fix_body.is_some();
    let start = fix_body.unwrap_or(h);
    let mut sigs = arena.jit.sigs();
    let mut templates: Vec<SymVal> = Vec::new();
    while templates.len() + 1 < MAX_ARITY {
        let i = templates.len();
        let step = match templates.last() {
            None => Step::Unfold(start, param(0)),
            Some(t) => Step::Apply(t.clone(), param(i)),
        };
        let mut probe = Lifter::new(arena, &sigs, h, i + 1, true);
        match probe.probe(step) {
            Ok(v) if probe.is_closure(&v) => templates.push(v),
            _ => break,
        }
    }
    let arity = templates.len() + 1;
    let mut sig = FnSig { arity, ext: 0, recursive, templates };
    sigs = sigs.with(h, sig.clone());
    let memo_pays = arena.heat.as_ref().is_some_and(|t| t.get(h).memo_pays());
    let mut sat = None;
    if arity > 1 {
        match lift_fn(arena, &sigs, h, arity, start, param_stack(arity)) {
            Some(mut f) => {
                f.use_memo = memo2_pays(&f, memo_pays, recursive);
                sat = Some(Rc::new(f));
            }
            None => {
                // too big at this arity: callers go through the one-argument entry
                sig = FnSig { arity: 1, ext: 0, recursive, templates: Vec::new() };
                sigs = sigs.with(h, sig.clone());
            }
        }
    }
    // the longest extension whose last argument is absorbed (shorter ones may only capture
    // theirs in the closure they return, as a curried definition hoisting its tests does)
    let mut ext = None;
    if recursive && (arity == 1 || sat.is_some()) {
        let mut best = None;
        let mut misses = 0;
        for k in sig.arity + 1..=MAX_ARITY {
            let try_sigs = sigs.with(h, FnSig { ext: k, ..sig.clone() });
            let Some(f) = lift_fn(arena, &try_sigs, h, k, start, param_stack(k)) else { break };
            if !f.stats.exhausted && absorbs(&f, VReg(k as u32 - 1)) {
                best = Some((k, f, try_sigs));
                misses = 0;
            } else {
                misses += 1;
                if misses == 3 {
                    break;
                }
            }
        }
        if let Some((k, mut f, try_sigs)) = best {
            f.use_memo = memo2_pays(&f, memo_pays, recursive);
            sig.ext = k;
            sigs = try_sigs;
            ext = Some(Rc::new(f));
        }
    }
    let mut entry = lift_fn(arena, &sigs, h, 1, start, Vec::new())?;
    entry.use_memo = memo_pays;
    let mut deps: Vec<u32> = vec![h];
    deps.extend(fix_body);
    deps.extend(&entry.deps);
    for f in [&sat, &ext].into_iter().flatten() {
        deps.extend(&f.deps);
    }
    sig.templates.iter().for_each(|t| t.consts(&mut deps));
    let deps: Vec<u32> = deps.into_iter().collect::<FxHashSet<u32>>().into_iter().collect();
    Some(Compiled { handle: h, entry: Rc::new(entry), sat, ext, sig, fix_body, deps })
}

// ── tier 2: specializing on what the inline caches saw ──

/// One block's dynamic call chain `func a0 a1 …` (each call's result the next one's head).
struct Chain {
    /// Statement index of each call, `None` for the block's terminator.
    calls: Vec<Option<usize>>,
    args: Vec<VReg>,
    /// Pure statements between the calls (hoisted above the guard).
    hoist: Vec<usize>,
}

fn use_counts(f: &IrFunc) -> FxHashMap<VReg, u32> {
    let mut n = FxHashMap::default();
    let mut buf = Vec::new();
    for b in &f.blocks {
        for s in &b.stmts {
            s.op.uses(&mut buf);
        }
        b.term.uses(&mut buf);
    }
    for v in buf {
        *n.entry(v).or_insert(0) += 1;
    }
    n
}

/// The chain starting at statement `i` (or at the terminator, `i == stmts.len()`), at most
/// `max` calls long.
fn chain_at(block: &IrBlock, i: usize, max: usize, uses: &FxHashMap<VReg, u32>) -> Chain {
    let mut chain = Chain { calls: Vec::new(), args: Vec::new(), hoist: Vec::new() };
    let mut cur = match block.stmts.get(i) {
        Some(IrStmt { dst, op: IrOp::CallDynamic { arg, .. } }) => {
            chain.calls.push(Some(i));
            chain.args.push(*arg);
            *dst
        }
        _ => {
            if let IrTerm::TailCallDynamic { arg, .. } = block.term {
                chain.calls.push(None);
                chain.args.push(arg);
            }
            return chain;
        }
    };
    let single = |v: VReg| uses.get(&v).copied() == Some(1);
    let mut pending = Vec::new();
    let mut j = i + 1;
    let mut buf = Vec::new();
    while chain.calls.len() < max {
        match block.stmts.get(j) {
            Some(IrStmt { dst, op: IrOp::CallDynamic { func, arg, .. } }) if *func == cur && single(cur) => {
                chain.calls.push(Some(j));
                chain.args.push(*arg);
                chain.hoist.append(&mut pending);
                cur = *dst;
            }
            Some(s) if s.op.removable() => {
                buf.clear();
                s.op.uses(&mut buf);
                if buf.contains(&cur) {
                    break;
                }
                pending.push(j);
            }
            Some(_) => break,
            None => {
                if let IrTerm::TailCallDynamic { func, arg, .. } = block.term {
                    if func == cur && single(cur) {
                        chain.calls.push(None);
                        chain.args.push(arg);
                        chain.hoist.append(&mut pending);
                    }
                }
                break;
            }
        }
        j += 1;
    }
    chain
}

/// Guard each hinted dynamic call site on its usual callee and call that one directly,
/// saturated when the site heads a chain as long as the callee's arity. `hints`: PIC slot →
/// (callee, its saturated arity). The miss path is the original code, unchanged.
fn specialize(f: &IrFunc, hints: &FxHashMap<u16, (u32, usize)>) -> IrFunc {
    let mut out = f.clone();
    if hints.is_empty() {
        return out;
    }
    let uses = use_counts(f);
    let mut work: Vec<usize> = (0..out.blocks.len()).collect();
    while let Some(bi) = work.pop() {
        let block = &out.blocks[bi];
        let site = (0..=block.stmts.len()).find_map(|i| {
            let (func, pic) = match block.stmts.get(i) {
                Some(IrStmt { op: IrOp::CallDynamic { func, pic_slot, .. }, .. }) => (*func, *pic_slot),
                Some(_) => return None,
                None => match block.term {
                    IrTerm::TailCallDynamic { func, pic_slot, .. } => (func, pic_slot),
                    _ => return None,
                },
            };
            hints.get(&pic).map(|&(h, k)| (i, func, h, k))
        });
        let Some((i, func, hot, k)) = site else { continue };
        let max = k.max(1);
        let chain = chain_at(block, i, max, &uses);
        let m = if k > 1 && chain.calls.len() >= k { k } else { 1 };
        let calls = &chain.calls[..m];
        let args = chain.args[..m].to_vec();
        let block = out.blocks[bi].clone();
        let hoisted: Vec<IrStmt> = chain.hoist.iter().filter(|&&j| calls.iter().flatten().any(|&c| c > j)).map(|&j| block.stmts[j].clone()).collect();
        let hoist_idx: Vec<usize> = chain.hoist.iter().copied().filter(|&j| calls.iter().flatten().any(|&c| c > j)).collect();
        let chain_stmts: Vec<IrStmt> = calls.iter().flatten().map(|&c| block.stmts[c].clone()).collect();
        let mut before: Vec<IrStmt> = block.stmts[..i].to_vec();
        before.extend(hoisted);
        let match_id = BlockId(out.blocks.len() as u32);
        let fail_id = BlockId(match_id.0 + 1);
        match calls.last().copied().flatten() {
            None => {
                // the chain ends in the terminator: both arms are tail calls
                let hit = IrBlock { param: None, stmts: Vec::new(), term: IrTerm::TailCallDirect { target: hot, args } };
                let miss = IrBlock { param: None, stmts: chain_stmts, term: block.term.clone() };
                out.blocks.push(hit);
                out.blocks.push(miss);
            }
            Some(last) => {
                let dst = block.stmts[last].dst;
                let join_id = BlockId(match_id.0 + 2);
                let rest: Vec<IrStmt> =
                    block.stmts[last + 1..].iter().enumerate().filter(|(o, _)| !hoist_idx.contains(&(last + 1 + o))).map(|(_, s)| s.clone()).collect();
                let hit = IrBlock {
                    param: None,
                    stmts: vec![IrStmt { dst, op: IrOp::CallDirect { target: hot, args } }],
                    term: IrTerm::Jump { target: join_id, arg: dst },
                };
                let miss = IrBlock { param: None, stmts: chain_stmts, term: IrTerm::Jump { target: join_id, arg: dst } };
                let join = IrBlock { param: Some(dst), stmts: rest, term: block.term.clone() };
                out.blocks.push(hit);
                out.blocks.push(miss);
                out.blocks.push(join);
                work.push(join_id.0 as usize);
            }
        }
        out.blocks[bi] = IrBlock { param: block.param, stmts: before, term: IrTerm::GuardId { val: func, expect: hot, on_match: match_id, on_fail: fail_id } };
        out.stats.guards += 1;
        out.stats.call_direct += 1;
    }
    out.eliminate_dead();
    out
}

/// Tier 2: `base` (handle `h`'s tier-1 code) with each hinted call site guarded on its usual
/// callee and called directly. `hints[0]` are the entry's PIC slots, `hints[1]` the
/// saturated function's, `hints[2]` the extended one's, each slot → callee handle. Callees
/// must have code (their arity comes from it); every callee joins `deps`, so freeing one
/// drops this code.
pub(crate) fn compile_with_hints(arena: &Arena, base: &Compiled, hints: &[FxHashMap<u16, u32>; 3]) -> Compiled {
    let with_arity = |m: &FxHashMap<u16, u32>| -> FxHashMap<u16, (u32, usize)> {
        m.iter().filter_map(|(&p, &h)| arena.jit.code.get(&h).map(|c| (p, (h, c.arity())))).collect()
    };
    let (he, hs, hx) = (with_arity(&hints[0]), with_arity(&hints[1]), with_arity(&hints[2]));
    let entry = Rc::new(specialize(&base.entry, &he));
    let sat = base.sat.as_ref().map(|s| Rc::new(specialize(s, &hs)));
    let ext = base.ext.as_ref().map(|s| Rc::new(specialize(s, &hx)));
    let mut deps = base.deps.clone();
    deps.extend(he.values().chain(hs.values()).chain(hx.values()).map(|&(h, _)| h));
    deps.sort_unstable();
    deps.dedup();
    Compiled { handle: base.handle, entry, sat, ext, sig: base.sig.clone(), fix_body: base.fix_body, deps }
}
