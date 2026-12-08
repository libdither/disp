//! Equality saturation optimizer for Wasm-0/1 programs, powered by `egg 0.11`.
//!
//! Operates in three passes over any `WFunc` or `WTFunc`:
//! 1. **Expression-level equality saturation (`egg`)**: lifts every maximal pure expression tree
//!    (across straight-line code, `If` conditions/branches, `LSet`/`LTee` RHS, `Store` addr/val,
//!    and `Loop`/`Block` bodies) into a `RecExpr<WExpr>`, saturates with `WAnalysis` (exact
//!    constant/tag folding + purity tracking so `DivZero` traps are never erased), extracts the
//!    lowest graded-cost equivalent term, and records `egg`'s `explain_equivalence` rewrite trace.
//! 2. **Two-tier rule banks**: ~38 core certified rules (word arithmetic, bitwise, shift, branch
//!    algebra, and all 7 tree ops) plus optional dynamic rules (`ExtraRule`) tagged `certified` vs
//!    `speculative`. Setting `certified_only = true` strictly excludes speculative rules so
//!    unverified rules can never poison proof-carrying runs.
//! 3. **Semantics-preserving stack peepholes**: `LSet k; LGet k -> LTee k`, dead pure `Drop`,
//!    branch-free `Block` unwrapping, and trailing `Ret` elimination.

use super::{BinOp, WFunc, WInstr, WModule};
use egg::{
    define_language, rewrite, Analysis, AstSize, CostFunction, DidMerge, EGraph, Extractor, Id,
    Language, Pattern, RecExpr, Rewrite, Runner, Subst, Symbol, Var,
};
use std::str::FromStr;

define_language! {
    pub enum WExpr {
        // Constants (u64 words, and also local indices inside `lget`)
        Num(u64),
        // Locals: `(lget 0)`, `(lget 1)`, ...
        "lget" = LGet(Id),
        // 13 Wasm-0 binary word ops
        "add" = Add([Id; 2]),
        "sub" = Sub([Id; 2]),
        "mul" = Mul([Id; 2]),
        "div_u" = DivU([Id; 2]),
        "rem_u" = RemU([Id; 2]),
        "and" = And([Id; 2]),
        "or" = Or([Id; 2]),
        "xor" = Xor([Id; 2]),
        "shl" = Shl([Id; 2]),
        "shr_u" = ShrU([Id; 2]),
        "eq" = Eq([Id; 2]),
        "lt_u" = LtU([Id; 2]),
        "le_u" = LeU([Id; 2]),
        // Pure value-producing branch: `(if cond then else)`
        "if" = If([Id; 3]),
        // Tree ops (structural + constant handle + TApply for higher-order tree-calculus calls)
        "tleaf" = TLeaf,
        "tconst" = TConst(Id),
        "ttag" = TTag(Id),
        "tchild0" = TChild0(Id),
        "tchild1" = TChild1(Id),
        "tmkstem" = TMkStem(Id),
        "tmkfork" = TMkFork([Id; 2]),
        "teq" = TEq([Id; 2]),
        "tapply" = TApply([Id; 2]),
        // Fallback symbol (opaque placeholders / pattern vars)
        Sym(Symbol),
    }
}

/// E-class analysis tracking exact constants, known tree tags (`0` leaf, `1` stem, `2` fork),
/// and trap-freedom (`pure`: true iff no subexpression can raise `DivZero`).
#[derive(Default, Clone, Debug, PartialEq, Eq)]
pub struct WData {
    pub constant: Option<u64>,
    pub known_tag: Option<u64>,
    pub is_leaf: bool,
    pub pure: bool,
}

#[derive(Default, Clone)]
pub struct WAnalysis;

impl Analysis<WExpr> for WAnalysis {
    type Data = WData;

    fn make(egraph: &mut EGraph<WExpr, Self>, enode: &WExpr, _id: Id) -> Self::Data {
        let d = |i: &Id| &egraph[*i].data;
        let bin = |op: BinOp, a: &Id, b: &Id| -> WData {
            let (da, db) = (d(a), d(b));
            let constant = match (da.constant, db.constant) {
                (Some(va), Some(vb)) => op.eval(va, vb),
                _ => None,
            };
            let trap_free_op = !matches!(op, BinOp::DivU | BinOp::RemU)
                || matches!(db.constant, Some(vb) if vb != 0);
            WData {
                constant,
                known_tag: None,
                is_leaf: false,
                pure: da.pure && db.pure && trap_free_op,
            }
        };
        match enode {
            WExpr::Num(n) => WData { constant: Some(*n), known_tag: None, is_leaf: false, pure: true },
            WExpr::LGet(_) => WData { constant: None, known_tag: None, is_leaf: false, pure: true },
            WExpr::Add([a, b]) => bin(BinOp::Add, a, b),
            WExpr::Sub([a, b]) => bin(BinOp::Sub, a, b),
            WExpr::Mul([a, b]) => bin(BinOp::Mul, a, b),
            WExpr::DivU([a, b]) => bin(BinOp::DivU, a, b),
            WExpr::RemU([a, b]) => bin(BinOp::RemU, a, b),
            WExpr::And([a, b]) => bin(BinOp::And, a, b),
            WExpr::Or([a, b]) => bin(BinOp::Or, a, b),
            WExpr::Xor([a, b]) => bin(BinOp::Xor, a, b),
            WExpr::Shl([a, b]) => bin(BinOp::Shl, a, b),
            WExpr::ShrU([a, b]) => bin(BinOp::ShrU, a, b),
            WExpr::Eq([a, b]) => bin(BinOp::Eq, a, b),
            WExpr::LtU([a, b]) => bin(BinOp::LtU, a, b),
            WExpr::LeU([a, b]) => bin(BinOp::LeU, a, b),
            WExpr::If([c, t, e]) => {
                let (dc, dt, de) = (d(c), d(t), d(e));
                match dc.constant {
                    Some(0) => WData {
                        constant: de.constant,
                        known_tag: de.known_tag,
                        is_leaf: de.is_leaf,
                        pure: dc.pure && de.pure,
                    },
                    Some(_) => WData {
                        constant: dt.constant,
                        known_tag: dt.known_tag,
                        is_leaf: dt.is_leaf,
                        pure: dc.pure && dt.pure,
                    },
                    None => WData {
                        constant: if dt.constant == de.constant { dt.constant } else { None },
                        known_tag: if dt.known_tag == de.known_tag { dt.known_tag } else { None },
                        is_leaf: dt.is_leaf && de.is_leaf,
                        pure: dc.pure && dt.pure && de.pure,
                    },
                }
            }
            WExpr::TLeaf => WData { constant: None, known_tag: Some(0), is_leaf: true, pure: true },
            WExpr::TConst(_) => WData { constant: None, known_tag: None, is_leaf: false, pure: true },
            WExpr::TMkStem(c) => WData { constant: None, known_tag: Some(1), is_leaf: false, pure: d(c).pure },
            WExpr::TMkFork([l, r]) => {
                WData { constant: None, known_tag: Some(2), is_leaf: false, pure: d(l).pure && d(r).pure }
            }
            WExpr::TTag(x) => {
                let dx = d(x);
                WData { constant: dx.known_tag, known_tag: None, is_leaf: false, pure: dx.pure }
            }
            WExpr::TChild0(x) => {
                let dx = d(x);
                if dx.is_leaf {
                    WData { constant: None, known_tag: Some(0), is_leaf: true, pure: dx.pure }
                } else {
                    WData { constant: None, known_tag: None, is_leaf: false, pure: dx.pure }
                }
            }
            WExpr::TChild1(x) => {
                let dx = d(x);
                if dx.is_leaf || dx.known_tag == Some(1) {
                    WData { constant: None, known_tag: Some(0), is_leaf: true, pure: dx.pure }
                } else {
                    WData { constant: None, known_tag: None, is_leaf: false, pure: dx.pure }
                }
            }
            WExpr::TEq([a, b]) => {
                let (da, db) = (d(a), d(b));
                let constant = match (da.known_tag, db.known_tag) {
                    (Some(0), Some(0)) => Some(1),
                    (Some(ta), Some(tb)) if ta != tb => Some(0),
                    _ => None,
                };
                WData { constant, known_tag: None, is_leaf: false, pure: da.pure && db.pure }
            }
            WExpr::TApply(_) => WData { constant: None, known_tag: None, is_leaf: false, pure: false },
            WExpr::Sym(_) => WData { constant: None, known_tag: None, is_leaf: false, pure: false },
        }
    }

    fn merge(&mut self, a: &mut Self::Data, b: Self::Data) -> DidMerge {
        let orig = a.clone();
        if a.constant.is_none() {
            a.constant = b.constant;
        }
        if a.known_tag.is_none() {
            a.known_tag = b.known_tag;
        }
        a.is_leaf |= b.is_leaf;
        a.pure |= b.pure;
        DidMerge(*a != orig, *a != b)
    }

    fn modify(egraph: &mut EGraph<WExpr, Self>, id: Id) {
        let data = egraph[id].data.clone();
        if data.pure {
            if let Some(c) = data.constant {
                let c_id = egraph.add(WExpr::Num(c));
                egraph.union_trusted(id, c_id, "const_fold");
            } else if data.is_leaf {
                let leaf_id = egraph.add(WExpr::TLeaf);
                egraph.union_trusted(id, leaf_id, "leaf_fold");
            }
        }
    }
}

/// Condition: pattern variable `v` is trap-free (`pure`).
fn is_pure(v: &'static str) -> impl Fn(&mut EGraph<WExpr, WAnalysis>, Id, &Subst) -> bool {
    let var: Var = v.parse().unwrap();
    move |egraph, _, subst| egraph[subst[var]].data.pure
}

/// Condition: pattern variable `v` is a known non-zero constant.
fn is_nonzero_const(v: &'static str) -> impl Fn(&mut EGraph<WExpr, WAnalysis>, Id, &Subst) -> bool {
    let var: Var = v.parse().unwrap();
    move |egraph, _, subst| matches!(egraph[subst[var]].data.constant, Some(n) if n != 0)
}

/// Condition: pattern variable `v` is a known boolean (0 or 1, or comparison result — here we check
/// that `v` is never mutated; for `if` branch flips, comparisons always yield 0 or 1).
fn is_pure2(v1: &'static str, v2: &'static str) -> impl Fn(&mut EGraph<WExpr, WAnalysis>, Id, &Subst) -> bool {
    let a: Var = v1.parse().unwrap();
    let b: Var = v2.parse().unwrap();
    move |egraph, _, subst| egraph[subst[a]].data.pure && egraph[subst[b]].data.pure
}

/// Core certified rewrite rules for Wasm-0/1 words and tree ops.
/// Every rule that drops a subexpression guards it with `is_pure` so `DivZero` traps are preserved.
pub fn core_rules() -> Vec<Rewrite<WExpr, WAnalysis>> {
    vec![
        // ---- Word arithmetic identities
        rewrite!("add_zero_r"; "(add ?x 0)" => "?x"),
        rewrite!("add_zero_l"; "(add 0 ?x)" => "?x"),
        rewrite!("add_comm"; "(add ?x ?y)" => "(add ?y ?x)"),
        rewrite!("add_assoc"; "(add (add ?x ?y) ?z)" => "(add ?x (add ?y ?z))"),
        rewrite!("sub_zero"; "(sub ?x 0)" => "?x"),
        rewrite!("sub_self"; "(sub ?x ?x)" => "0" if is_pure("?x")),
        rewrite!("add_sub_cancel"; "(sub (add ?x ?y) ?y)" => "?x" if is_pure("?y")),
        rewrite!("sub_add_cancel"; "(add (sub ?x ?y) ?y)" => "?x" if is_pure("?y")),
        rewrite!("mul_one_r"; "(mul ?x 1)" => "?x"),
        rewrite!("mul_one_l"; "(mul 1 ?x)" => "?x"),
        rewrite!("mul_zero_r"; "(mul ?x 0)" => "0" if is_pure("?x")),
        rewrite!("mul_zero_l"; "(mul 0 ?x)" => "0" if is_pure("?x")),
        rewrite!("mul_comm"; "(mul ?x ?y)" => "(mul ?y ?x)"),
        rewrite!("mul_assoc"; "(mul (mul ?x ?y) ?z)" => "(mul ?x (mul ?y ?z))"),
        // Strength reductions (exact mod 2^64 unsigned!)
        rewrite!("mul_two_shl"; "(mul ?x 2)" => "(shl ?x 1)"),
        rewrite!("mul_four_shl"; "(mul ?x 4)" => "(shl ?x 2)"),
        rewrite!("mul_eight_shl"; "(mul ?x 8)" => "(shl ?x 3)"),
        rewrite!("add_self_shl"; "(add ?x ?x)" => "(shl ?x 1)"),
        rewrite!("div_one"; "(div_u ?x 1)" => "?x"),
        rewrite!("div_two_shr"; "(div_u ?x 2)" => "(shr_u ?x 1)"),
        rewrite!("div_four_shr"; "(div_u ?x 4)" => "(shr_u ?x 2)"),
        rewrite!("div_eight_shr"; "(div_u ?x 8)" => "(shr_u ?x 3)"),
        rewrite!("rem_one"; "(rem_u ?x 1)" => "0" if is_pure("?x")),
        rewrite!("rem_two_and"; "(rem_u ?x 2)" => "(and ?x 1)"),
        rewrite!("rem_eight_and"; "(rem_u ?x 8)" => "(and ?x 7)"),
        // ---- Bitwise & shift identities
        rewrite!("and_zero"; "(and ?x 0)" => "0" if is_pure("?x")),
        rewrite!("and_self"; "(and ?x ?x)" => "?x"),
        rewrite!("and_comm"; "(and ?x ?y)" => "(and ?y ?x)"),
        rewrite!("or_zero"; "(or ?x 0)" => "?x"),
        rewrite!("or_self"; "(or ?x ?x)" => "?x"),
        rewrite!("or_comm"; "(or ?x ?y)" => "(or ?y ?x)"),
        rewrite!("xor_zero"; "(xor ?x 0)" => "?x"),
        rewrite!("xor_self"; "(xor ?x ?x)" => "0" if is_pure("?x")),
        rewrite!("xor_comm"; "(xor ?x ?y)" => "(xor ?y ?x)"),
        rewrite!("shl_zero"; "(shl ?x 0)" => "?x"),
        rewrite!("shr_zero"; "(shr_u ?x 0)" => "?x"),
        // ---- Comparison & branch algebra
        rewrite!("eq_self"; "(eq ?x ?x)" => "1" if is_pure("?x")),
        rewrite!("eq_comm"; "(eq ?x ?y)" => "(eq ?y ?x)"),
        rewrite!("lt_self"; "(lt_u ?x ?x)" => "0" if is_pure("?x")),
        rewrite!("le_self"; "(le_u ?x ?x)" => "1" if is_pure("?x")),
        rewrite!("if_zero"; "(if 0 ?t ?e)" => "?e" if is_pure("?t")),
        rewrite!("if_nonzero"; "(if ?c ?t ?e)" => "?t" if is_nonzero_const("?c")),
        rewrite!("if_same"; "(if ?c ?x ?x)" => "?x" if is_pure("?c")),
        rewrite!("if_flip_lt_le"; "(if (lt_u ?a ?b) ?x ?y)" => "(if (le_u ?b ?a) ?y ?x)"),
        rewrite!("if_flip_le_lt"; "(if (le_u ?a ?b) ?x ?y)" => "(if (lt_u ?b ?a) ?y ?x)"),
        // ---- Tree-op beta/eta identities (100% sound over disp's tree algebra)
        rewrite!("tchild0_leaf"; "(tchild0 tleaf)" => "tleaf"),
        rewrite!("tchild1_leaf"; "(tchild1 tleaf)" => "tleaf"),
        rewrite!("tchild0_stem"; "(tchild0 (tmkstem ?c))" => "?c"),
        rewrite!("tchild1_stem"; "(tchild1 (tmkstem ?c))" => "tleaf" if is_pure("?c")),
        rewrite!("tchild0_fork"; "(tchild0 (tmkfork ?l ?r))" => "?l" if is_pure("?r")),
        rewrite!("tchild1_fork"; "(tchild1 (tmkfork ?l ?r))" => "?r" if is_pure("?l")),
        rewrite!("ttag_leaf"; "(ttag tleaf)" => "0"),
        rewrite!("ttag_stem"; "(ttag (tmkstem ?c))" => "1" if is_pure("?c")),
        rewrite!("ttag_fork"; "(ttag (tmkfork ?l ?r))" => "2" if is_pure2("?l", "?r")),
        rewrite!("teq_self"; "(teq ?x ?x)" => "1" if is_pure("?x")),
        rewrite!("teq_comm"; "(teq ?x ?y)" => "(teq ?y ?x)"),
        rewrite!("teq_leaf_stem"; "(teq tleaf (tmkstem ?c))" => "0" if is_pure("?c")),
        rewrite!("teq_leaf_fork"; "(teq tleaf (tmkfork ?l ?r))" => "0" if is_pure2("?l", "?r")),
        rewrite!("teq_stem_fork"; "(teq (tmkstem ?c) (tmkfork ?l ?r))" => "0" if is_pure("?c")),
    ]
}

/// A dynamic rewrite rule supplied at runtime (from `rules.json`).
#[derive(Clone, Debug)]
pub struct ExtraRule {
    pub name: String,
    pub lhs: String,
    pub rhs: String,
    pub certified: bool,
}

/// Configurable graded cost weights for `egg` extraction (`C_0` surrogate).
#[derive(Clone, Copy, Debug)]
pub struct CostWeights {
    pub op: usize,
    pub mul: usize,
    pub div: usize,
    pub if_op: usize,
    pub tree_alloc: usize,
    pub tree_eq: usize,
}

impl Default for CostWeights {
    fn default() -> Self {
        CostWeights { op: 1, mul: 2, div: 4, if_op: 2, tree_alloc: 2, tree_eq: 2 }
    }
}

/// Options controlling `optimize_func`.
#[derive(Clone, Debug)]
pub struct EgraphOpts {
    /// When `true`, only core + `certified: true` extra rules run (safe for proof traces).
    pub certified_only: bool,
    pub iter_limit: usize,
    pub node_limit: usize,
    pub extra_rules: Vec<ExtraRule>,
    pub weights: CostWeights,
}

impl Default for EgraphOpts {
    fn default() -> Self {
        EgraphOpts {
            certified_only: true,
            iter_limit: 20,
            node_limit: 4_000,
            extra_rules: Vec::new(),
            weights: CostWeights::default(),
        }
    }
}

/// Report returned by `optimize_func`.
#[derive(Clone, Debug)]
pub struct EgraphReport {
    pub func: WFunc,
    pub changed: bool,
    pub ops_before: usize,
    pub ops_after: usize,
    pub eclasses: usize,
    pub enodes: usize,
    pub iterations: usize,
    pub saturated: bool,
    /// Step-by-step explanations from `egg` (plus peephole notes) for each rewritten expression.
    pub explanations: Vec<String>,
    /// Names of rules that fired to produce the extracted improvements.
    pub rules_used: Vec<String>,
    /// Extra rules skipped due to syntax error or `certified_only` filter.
    pub skipped_rules: Vec<String>,
}

struct GradedCost {
    w: CostWeights,
}

impl CostFunction<WExpr> for GradedCost {
    type Cost = usize;

    fn cost<C>(&mut self, enode: &WExpr, mut costs: C) -> Self::Cost
    where
        C: FnMut(Id) -> Self::Cost,
    {
        let base = match enode {
            // `LGet` / `TConst` wrap `Num(...)` which already costs `w.op`, so they total 1 op!
            WExpr::LGet(_) | WExpr::TConst(_) => 0,
            WExpr::Num(_) | WExpr::TLeaf => self.w.op,
            WExpr::Mul(_) => self.w.mul,
            WExpr::DivU(_) | WExpr::RemU(_) => self.w.div,
            WExpr::If(_) => self.w.if_op,
            WExpr::TMkStem(_) | WExpr::TMkFork(_) => self.w.tree_alloc,
            WExpr::TEq(_) | WExpr::TApply(_) => self.w.tree_eq,
            WExpr::Sym(_) => 10_000,
            _ => self.w.op,
        };
        enode.fold(base, |acc, id| acc.saturating_add(costs(id)))
    }
}

/// Build the full ruleset (core certified rules + parsed dynamic rules).
fn build_rules(opts: &EgraphOpts) -> (Vec<Rewrite<WExpr, WAnalysis>>, Vec<String>) {
    let mut rules = core_rules();
    let mut skipped = Vec::new();
    for er in &opts.extra_rules {
        if opts.certified_only && !er.certified {
            skipped.push(format!("{}: uncertified", er.name));
            continue;
        }
        let lhs = match Pattern::<WExpr>::from_str(&er.lhs) {
            Ok(p) => p,
            Err(e) => {
                skipped.push(format!("{}: bad lhs ({e})", er.name));
                continue;
            }
        };
        let rhs = match Pattern::<WExpr>::from_str(&er.rhs) {
            Ok(p) => p,
            Err(e) => {
                skipped.push(format!("{}: bad rhs ({e})", er.name));
                continue;
            }
        };
        // Guard any pattern variable dropped on RHS with `pure` so dynamic rules can't erase DivZero.
        let rhs_vars: Vec<Var> = rhs.vars();
        let dropped: Vec<Var> = lhs.vars().into_iter().filter(|v| !rhs_vars.contains(v)).collect();
        let rw = if dropped.is_empty() {
            Rewrite::new(er.name.clone(), lhs, rhs)
        } else {
            let cond = move |egraph: &mut EGraph<WExpr, WAnalysis>, _id: Id, subst: &Subst| {
                dropped.iter().all(|v| egraph[subst[*v]].data.pure)
            };
            Rewrite::new(er.name.clone(), lhs, egg::ConditionalApplier { condition: cond, applier: rhs })
        };
        match rw {
            Ok(r) => rules.push(r),
            Err(e) => skipped.push(format!("{}: {e}", er.name)),
        }
    }
    (rules, skipped)
}

/// Static instruction count across nested bodies.
pub fn instr_count(body: &[WInstr]) -> usize {
    body.iter()
        .map(|i| match i {
            WInstr::Block(b) | WInstr::Loop(b) => 1 + instr_count(b),
            WInstr::If(t, e) => 1 + instr_count(t) + instr_count(e),
            _ => 1,
        })
        .sum()
}

// ---- Lifting maximal pure expressions from WInstr[] into RecExpr<WExpr>

#[derive(Clone)]
struct PendingExpr {
    expr: RecExpr<WExpr>,
    orig: Vec<WInstr>,
}

fn push_node(mut expr: RecExpr<WExpr>, node: WExpr) -> RecExpr<WExpr> {
    expr.add(node);
    expr
}

fn merge_expr(dst: &mut RecExpr<WExpr>, src: &RecExpr<WExpr>) -> Id {
    let base = dst.as_ref().len();
    for node in src.as_ref() {
        let shifted = node.clone().map_children(|id| Id::from(usize::from(id) + base));
        dst.add(shifted);
    }
    Id::from(dst.as_ref().len() - 1)
}

fn lift_unary(a: PendingExpr, mk: fn(Id) -> WExpr, instr: WInstr) -> PendingExpr {
    let mut expr = a.expr;
    let aid = Id::from(expr.as_ref().len() - 1);
    expr.add(mk(aid));
    let mut orig = a.orig;
    orig.push(instr);
    PendingExpr { expr, orig }
}

fn lift_binary(a: PendingExpr, b: PendingExpr, mk: fn([Id; 2]) -> WExpr, instr: WInstr) -> PendingExpr {
    let mut expr = a.expr;
    let aid = Id::from(expr.as_ref().len() - 1);
    let bid = merge_expr(&mut expr, &b.expr);
    expr.add(mk([aid, bid]));
    let mut orig = a.orig;
    orig.extend(b.orig);
    orig.push(instr);
    PendingExpr { expr, orig }
}

fn lift_if(c: PendingExpr, t: PendingExpr, e: PendingExpr, orig_if: WInstr) -> PendingExpr {
    let mut expr = c.expr;
    let cid = Id::from(expr.as_ref().len() - 1);
    let tid = merge_expr(&mut expr, &t.expr);
    let eid = merge_expr(&mut expr, &e.expr);
    expr.add(WExpr::If([cid, tid, eid]));
    let mut orig = c.orig;
    orig.push(orig_if);
    PendingExpr { expr, orig }
}

/// Try to lift an entire `WInstr` slice as a single pure expression pushing 1 value.
fn try_lift_single(body: &[WInstr]) -> Option<PendingExpr> {
    let mut stack: Vec<PendingExpr> = Vec::new();
    for i in body {
        match i {
            WInstr::Const(v) => {
                let expr = push_node(RecExpr::default(), WExpr::Num(*v));
                stack.push(PendingExpr { expr, orig: vec![i.clone()] });
            }
            WInstr::LGet(idx) => {
                let mut expr = RecExpr::default();
                let nid = expr.add(WExpr::Num(*idx));
                expr.add(WExpr::LGet(nid));
                stack.push(PendingExpr { expr, orig: vec![i.clone()] });
            }
            WInstr::TLeaf => {
                let expr = push_node(RecExpr::default(), WExpr::TLeaf);
                stack.push(PendingExpr { expr, orig: vec![WInstr::TLeaf] });
            }
            WInstr::TConst(h) => {
                let mut expr = RecExpr::default();
                let nid = expr.add(WExpr::Num(*h as u64));
                expr.add(WExpr::TConst(nid));
                stack.push(PendingExpr { expr, orig: vec![i.clone()] });
            }
            WInstr::TTag => {
                let a = stack.pop()?;
                stack.push(lift_unary(a, WExpr::TTag, WInstr::TTag));
            }
            WInstr::TChild0 => {
                let a = stack.pop()?;
                stack.push(lift_unary(a, WExpr::TChild0, WInstr::TChild0));
            }
            WInstr::TChild1 => {
                let a = stack.pop()?;
                stack.push(lift_unary(a, WExpr::TChild1, WInstr::TChild1));
            }
            WInstr::TMkStem => {
                let a = stack.pop()?;
                stack.push(lift_unary(a, WExpr::TMkStem, WInstr::TMkStem));
            }
            WInstr::TMkFork => {
                let b = stack.pop()?;
                let a = stack.pop()?;
                stack.push(lift_binary(a, b, WExpr::TMkFork, WInstr::TMkFork));
            }
            WInstr::TEq => {
                let b = stack.pop()?;
                let a = stack.pop()?;
                stack.push(lift_binary(a, b, WExpr::TEq, WInstr::TEq));
            }
            WInstr::TApply => {
                let b = stack.pop()?;
                let a = stack.pop()?;
                stack.push(lift_binary(a, b, WExpr::TApply, WInstr::TApply));
            }
            WInstr::Bin(op) => {
                let b = stack.pop()?;
                let a = stack.pop()?;
                let mk: fn([Id; 2]) -> WExpr = match op {
                    BinOp::Add => WExpr::Add,
                    BinOp::Sub => WExpr::Sub,
                    BinOp::Mul => WExpr::Mul,
                    BinOp::DivU => WExpr::DivU,
                    BinOp::RemU => WExpr::RemU,
                    BinOp::And => WExpr::And,
                    BinOp::Or => WExpr::Or,
                    BinOp::Xor => WExpr::Xor,
                    BinOp::Shl => WExpr::Shl,
                    BinOp::ShrU => WExpr::ShrU,
                    BinOp::Eq => WExpr::Eq,
                    BinOp::LtU => WExpr::LtU,
                    BinOp::LeU => WExpr::LeU,
                    _ => return None,
                };
                stack.push(lift_binary(a, b, mk, WInstr::Bin(*op)));
            }
            WInstr::If(t, e) => {
                let c = stack.pop()?;
                let tl = try_lift_single(t)?;
                let el = try_lift_single(e)?;
                stack.push(lift_if(c, tl, el, i.clone()));
            }
            _ => return None,
        }
    }
    if stack.len() == 1 { stack.pop() } else { None }
}

/// Lower a `RecExpr<WExpr>` back to postfix `WInstr`s.
fn lower_expr(expr: &RecExpr<WExpr>, id: Id, out: &mut Vec<WInstr>) -> Option<()> {
    let nodes = expr.as_ref();
    match &nodes[usize::from(id)] {
        WExpr::Num(v) => out.push(WInstr::Const(*v)),
        WExpr::LGet(idx_id) => match &nodes[usize::from(*idx_id)] {
            WExpr::Num(idx) => out.push(WInstr::LGet(*idx)),
            _ => return None,
        },
        WExpr::Add([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::Add)); }
        WExpr::Sub([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::Sub)); }
        WExpr::Mul([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::Mul)); }
        WExpr::DivU([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::DivU)); }
        WExpr::RemU([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::RemU)); }
        WExpr::And([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::And)); }
        WExpr::Or([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::Or)); }
        WExpr::Xor([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::Xor)); }
        WExpr::Shl([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::Shl)); }
        WExpr::ShrU([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::ShrU)); }
        WExpr::Eq([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::Eq)); }
        WExpr::LtU([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::LtU)); }
        WExpr::LeU([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::Bin(BinOp::LeU)); }
        WExpr::If([c, t, e]) => {
            lower_expr(expr, *c, out)?;
            let mut tb = Vec::new();
            let mut eb = Vec::new();
            lower_expr(expr, *t, &mut tb)?;
            lower_expr(expr, *e, &mut eb)?;
            out.push(WInstr::If(tb, eb));
        }
        WExpr::TLeaf => out.push(WInstr::TLeaf),
        WExpr::TConst(hid) => match &nodes[usize::from(*hid)] {
            WExpr::Num(h) => out.push(WInstr::TConst(*h as u32)),
            _ => return None,
        },
        WExpr::TTag(x) => { lower_expr(expr, *x, out)?; out.push(WInstr::TTag); }
        WExpr::TChild0(x) => { lower_expr(expr, *x, out)?; out.push(WInstr::TChild0); }
        WExpr::TChild1(x) => { lower_expr(expr, *x, out)?; out.push(WInstr::TChild1); }
        WExpr::TMkStem(x) => { lower_expr(expr, *x, out)?; out.push(WInstr::TMkStem); }
        WExpr::TMkFork([l, r]) => { lower_expr(expr, *l, out)?; lower_expr(expr, *r, out)?; out.push(WInstr::TMkFork); }
        WExpr::TEq([a, b]) => { lower_expr(expr, *a, out)?; lower_expr(expr, *b, out)?; out.push(WInstr::TEq); }
        WExpr::TApply([f, x]) => { lower_expr(expr, *f, out)?; lower_expr(expr, *x, out)?; out.push(WInstr::TApply); }
        WExpr::Sym(_) => return None,
    }
    Some(())
}

/// Extract rule names from an `egg` flat explanation string (`(Rewrite=> rule ...)` / `(Rewrite<= rule ...)`).
fn parse_explanation_rules(flat: &str, out: &mut Vec<String>) {
    for tag in ["(Rewrite=> ", "(Rewrite<= "] {
        let mut rest = flat;
        while let Some(pos) = rest.find(tag) {
            let after = &rest[pos + tag.len()..];
            let name: String = after.chars().take_while(|c| !c.is_whitespace() && *c != ')').collect();
            if !name.is_empty() && !out.contains(&name) {
                out.push(name);
            }
            rest = after;
        }
    }
}

struct SatStats {
    eclasses: usize,
    enodes: usize,
    iterations: usize,
    saturated: bool,
    explanations: Vec<String>,
    rules_used: Vec<String>,
}

fn saturate_expr(
    pending: PendingExpr,
    rules: &[Rewrite<WExpr, WAnalysis>],
    opts: &EgraphOpts,
    stats: &mut SatStats,
) -> Vec<WInstr> {
    // Skip trivial 1-node leaves (just `Const` / `LGet` / `TLeaf`): nothing to rewrite.
    if pending.orig.len() <= 1 {
        return pending.orig;
    }
    let mut runner = Runner::<WExpr, WAnalysis>::default()
        .with_explanations_enabled()
        .with_iter_limit(opts.iter_limit)
        .with_node_limit(opts.node_limit)
        .with_expr(&pending.expr)
        .run(rules);

    stats.eclasses += runner.egraph.number_of_classes();
    stats.enodes += runner.egraph.total_size();
    stats.iterations += runner.iterations.len();
    if !matches!(runner.stop_reason, Some(egg::StopReason::Saturated)) {
        stats.saturated = false;
    }

    let root = runner.roots[0];
    let cost_fn = GradedCost { w: opts.weights };
    let orig_cost = GradedCost { w: opts.weights }.cost_rec(&pending.expr);
    let extractor = Extractor::new(&runner.egraph, cost_fn);
    let (best_cost, best_expr) = extractor.find_best(root);

    // Accept only strictly cheaper (or equal-cost smaller AST) expressions that lower cleanly.
    let better = best_cost < orig_cost
        || (best_cost == orig_cost && AstSize.cost_rec(&best_expr) < AstSize.cost_rec(&pending.expr));
    if better && best_expr != pending.expr {
        let mut lowered = Vec::new();
        let top = Id::from(best_expr.as_ref().len() - 1);
        if lower_expr(&best_expr, top, &mut lowered).is_some() {
            let mut exp = runner.explain_equivalence(&pending.expr, &best_expr);
            let flat = exp.get_flat_string();
            parse_explanation_rules(&flat, &mut stats.rules_used);
            stats.explanations.push(format!("{} => {} :: {}", pending.expr, best_expr, flat));
            return lowered;
        }
    }
    pending.orig
}

fn optimize_body(
    body: &[WInstr],
    rules: &[Rewrite<WExpr, WAnalysis>],
    opts: &EgraphOpts,
    stats: &mut SatStats,
) -> Vec<WInstr> {
    let mut out = Vec::new();
    let mut pending: Vec<PendingExpr> = Vec::new();
    let flush = |pending: &mut Vec<PendingExpr>, out: &mut Vec<WInstr>, stats: &mut SatStats| {
        for p in pending.drain(..) {
            out.extend(saturate_expr(p, rules, opts, stats));
        }
    };

    for i in body {
        match i {
            WInstr::Const(v) => {
                let expr = push_node(RecExpr::default(), WExpr::Num(*v));
                pending.push(PendingExpr { expr, orig: vec![i.clone()] });
            }
            WInstr::LGet(idx) => {
                let mut expr = RecExpr::default();
                let nid = expr.add(WExpr::Num(*idx));
                expr.add(WExpr::LGet(nid));
                pending.push(PendingExpr { expr, orig: vec![i.clone()] });
            }
            WInstr::TLeaf => {
                let expr = push_node(RecExpr::default(), WExpr::TLeaf);
                pending.push(PendingExpr { expr, orig: vec![WInstr::TLeaf] });
            }
            WInstr::TConst(h) => {
                let mut expr = RecExpr::default();
                let nid = expr.add(WExpr::Num(*h as u64));
                expr.add(WExpr::TConst(nid));
                pending.push(PendingExpr { expr, orig: vec![i.clone()] });
            }
            WInstr::TTag if !pending.is_empty() => {
                let a = pending.pop().unwrap();
                pending.push(lift_unary(a, WExpr::TTag, WInstr::TTag));
            }
            WInstr::TChild0 if !pending.is_empty() => {
                let a = pending.pop().unwrap();
                pending.push(lift_unary(a, WExpr::TChild0, WInstr::TChild0));
            }
            WInstr::TChild1 if !pending.is_empty() => {
                let a = pending.pop().unwrap();
                pending.push(lift_unary(a, WExpr::TChild1, WInstr::TChild1));
            }
            WInstr::TMkStem if !pending.is_empty() => {
                let a = pending.pop().unwrap();
                pending.push(lift_unary(a, WExpr::TMkStem, WInstr::TMkStem));
            }
            WInstr::TMkFork if pending.len() >= 2 => {
                let b = pending.pop().unwrap();
                let a = pending.pop().unwrap();
                pending.push(lift_binary(a, b, WExpr::TMkFork, WInstr::TMkFork));
            }
            WInstr::TEq if pending.len() >= 2 => {
                let b = pending.pop().unwrap();
                let a = pending.pop().unwrap();
                pending.push(lift_binary(a, b, WExpr::TEq, WInstr::TEq));
            }
            WInstr::TApply if pending.len() >= 2 => {
                let b = pending.pop().unwrap();
                let a = pending.pop().unwrap();
                pending.push(lift_binary(a, b, WExpr::TApply, WInstr::TApply));
            }
            WInstr::Bin(op) if pending.len() >= 2 => {
                let mk: Option<fn([Id; 2]) -> WExpr> = Some(match op {
                    BinOp::Add => WExpr::Add,
                    BinOp::Sub => WExpr::Sub,
                    BinOp::Mul => WExpr::Mul,
                    BinOp::DivU => WExpr::DivU,
                    BinOp::RemU => WExpr::RemU,
                    BinOp::And => WExpr::And,
                    BinOp::Or => WExpr::Or,
                    BinOp::Xor => WExpr::Xor,
                    BinOp::Shl => WExpr::Shl,
                    BinOp::ShrU => WExpr::ShrU,
                    BinOp::Eq => WExpr::Eq,
                    BinOp::LtU => WExpr::LtU,
                    BinOp::LeU => WExpr::LeU,
                    _ => {
                        flush(&mut pending, &mut out, stats);
                        out.push(WInstr::Bin(*op));
                        continue;
                    }
                });
                let b = pending.pop().unwrap();
                let a = pending.pop().unwrap();
                pending.push(lift_binary(a, b, mk.unwrap(), WInstr::Bin(*op)));
            }
            WInstr::If(t, e) => {
                if !pending.is_empty() {
                    if let (Some(tl), Some(el)) = (try_lift_single(t), try_lift_single(e)) {
                        let c = pending.pop().unwrap();
                        pending.push(lift_if(c, tl, el, i.clone()));
                        continue;
                    }
                }
                flush(&mut pending, &mut out, stats);
                let ot = optimize_body(t, rules, opts, stats);
                let oe = optimize_body(e, rules, opts, stats);
                out.push(WInstr::If(ot, oe));
            }
            WInstr::Block(b) => {
                flush(&mut pending, &mut out, stats);
                out.push(WInstr::Block(optimize_body(b, rules, opts, stats)));
            }
            WInstr::Loop(b) => {
                flush(&mut pending, &mut out, stats);
                out.push(WInstr::Loop(optimize_body(b, rules, opts, stats)));
            }
            _ => {
                flush(&mut pending, &mut out, stats);
                out.push(i.clone());
            }
        }
    }
    flush(&mut pending, &mut out, stats);
    out
}

// ---- Pass 3: Semantics-preserving stack & control peepholes

fn has_branch(body: &[WInstr]) -> bool {
    body.iter().any(|i| match i {
        WInstr::Br(_) | WInstr::BrIf(_) => true,
        WInstr::Block(b) | WInstr::Loop(b) => has_branch(b),
        WInstr::If(t, e) => has_branch(t) || has_branch(e),
        _ => false,
    })
}

fn is_pure_push(i: &WInstr) -> bool {
    matches!(i, WInstr::Const(_) | WInstr::LGet(_) | WInstr::TLeaf | WInstr::TConst(_))
}

fn peephole_body(body: &[WInstr], top_level: bool, notes: &mut Vec<String>) -> Vec<WInstr> {
    let mut rec: Vec<WInstr> = body
        .iter()
        .map(|i| match i {
            WInstr::Block(b) => WInstr::Block(peephole_body(b, false, notes)),
            WInstr::Loop(b) => WInstr::Loop(peephole_body(b, false, notes)),
            WInstr::If(t, e) => WInstr::If(peephole_body(t, false, notes), peephole_body(e, false, notes)),
            other => other.clone(),
        })
        .collect();

    let mut changed = true;
    while changed {
        changed = false;
        let mut out = Vec::with_capacity(rec.len());
        let mut idx = 0;
        while idx < rec.len() {
            // LSet(k), LGet(k) -> LTee(k)
            if idx + 1 < rec.len() {
                if let (WInstr::LSet(k1), WInstr::LGet(k2)) = (&rec[idx], &rec[idx + 1]) {
                    if k1 == k2 {
                        out.push(WInstr::LTee(*k1));
                        if !notes.iter().any(|n| n == "peephole:lset_lget_to_ltee") {
                            notes.push("peephole:lset_lget_to_ltee".into());
                        }
                        idx += 2;
                        changed = true;
                        continue;
                    }
                }
                // Pure push followed immediately by Drop -> nothing
                if is_pure_push(&rec[idx]) && matches!(rec[idx + 1], WInstr::Drop) {
                    if !notes.iter().any(|n| n == "peephole:dead_push_drop") {
                        notes.push("peephole:dead_push_drop".into());
                    }
                    idx += 2;
                    changed = true;
                    continue;
                }
            }
            // Branch-free Block(inner) -> inner
            if let WInstr::Block(inner) = &rec[idx] {
                if !has_branch(inner) {
                    out.extend(inner.iter().cloned());
                    if !notes.iter().any(|n| n == "peephole:unwrap_empty_block") {
                        notes.push("peephole:unwrap_empty_block".into());
                    }
                    idx += 1;
                    changed = true;
                    continue;
                }
            }
            // Empty If([], []) -> Drop (condition still evaluated for side effects/traps)
            if let WInstr::If(t, e) = &rec[idx] {
                if t.is_empty() && e.is_empty() {
                    out.push(WInstr::Drop);
                    if !notes.iter().any(|n| n == "peephole:empty_if_to_drop") {
                        notes.push("peephole:empty_if_to_drop".into());
                    }
                    idx += 1;
                    changed = true;
                    continue;
                }
            }
            out.push(rec[idx].clone());
            idx += 1;
        }
        // Trailing Ret at top level is redundant (implicit return of top-of-stack)
        if top_level && matches!(out.last(), Some(WInstr::Ret)) {
            out.pop();
            if !notes.iter().any(|n| n == "peephole:trailing_ret") {
                notes.push("peephole:trailing_ret".into());
            }
            changed = true;
        }
        rec = out;
    }
    rec
}

/// Optimize a `WFunc` / `WTFunc` via `egg 0.11` equality saturation + stack peepholes.
pub fn optimize_func(f: &WFunc, opts: &EgraphOpts) -> EgraphReport {
    let ops_before = instr_count(&f.body);
    let (rules, skipped_rules) = build_rules(opts);
    let mut stats = SatStats {
        eclasses: 0,
        enodes: 0,
        iterations: 0,
        saturated: true,
        explanations: Vec::new(),
        rules_used: Vec::new(),
    };
    let sat_body = optimize_body(&f.body, &rules, opts, &mut stats);
    let mut peep_notes = Vec::new();
    let final_body = peephole_body(&sat_body, true, &mut peep_notes);
    for n in peep_notes {
        if !stats.rules_used.contains(&n) {
            stats.rules_used.push(n.clone());
        }
        stats.explanations.push(n);
    }
    let ops_after = instr_count(&final_body);
    let changed = final_body != f.body;
    let mut func = f.clone();
    func.body = final_body;
    EgraphReport {
        func,
        changed,
        ops_before,
        ops_after,
        eclasses: stats.eclasses,
        enodes: stats.enodes,
        iterations: stats.iterations,
        saturated: stats.saturated,
        explanations: stats.explanations,
        rules_used: stats.rules_used,
        skipped_rules,
    }
}

/// Optimize every function in a `WModule` / `WTModule` via `egg 0.11` equality saturation +
/// stack peepholes, aggregating the report across all functions.
pub fn optimize_module(m: &WModule, opts: &EgraphOpts) -> (WModule, EgraphReport) {
    let mut out_fns = Vec::with_capacity(m.fns.len());
    let mut changed = false;
    let mut ops_before = 0usize;
    let mut ops_after = 0usize;
    let mut eclasses = 0usize;
    let mut enodes = 0usize;
    let mut iterations = 0usize;
    let mut saturated = true;
    let mut explanations = Vec::new();
    let mut rules_used = Vec::new();
    let mut skipped_rules = Vec::new();

    for (i, f) in m.fns.iter().enumerate() {
        let r = optimize_func(f, opts);
        changed |= r.changed;
        ops_before += r.ops_before;
        ops_after += r.ops_after;
        eclasses += r.eclasses;
        enodes += r.enodes;
        iterations += r.iterations;
        saturated &= r.saturated;
        explanations.extend(r.explanations);
        for ru in r.rules_used {
            if !rules_used.contains(&ru) {
                rules_used.push(ru);
            }
        }
        if i == 0 {
            skipped_rules = r.skipped_rules;
        }
        out_fns.push(r.func);
    }

    let entry_func = out_fns[m.entry as usize].clone();
    let opt_mod = WModule { fns: out_fns, entry: m.entry, is_tree: m.is_tree };
    let report = EgraphReport {
        func: entry_func,
        changed,
        ops_before,
        ops_after,
        eclasses,
        enodes,
        iterations,
        saturated,
        explanations,
        rules_used,
        skipped_rules,
    };
    (opt_mod, report)
}
