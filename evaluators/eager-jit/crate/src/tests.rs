//! Tests. Part 1: the interpreter is rust-eager's, step for step (ported worked examples,
//! plus a differential against the rust-eager crate itself). Part 2: the memo, heat and
//! scopes. Part 3: the lifter and IR evaluator against the interpreter, on real compiled
//! disp definitions (emitted by `src/run.ts --emit`) and on random trees.

use crate::arena::{Arena, Halt, LEAF_ID, R};
use crate::ir::{IrFunc, JitMode, LiftStats};
use crate::memo::Memo;

/// Trees as disp compiles them (lib/prelude.disp definitions, or small files over it).
mod trees {
    pub const I: &str = "22000";
    pub const S: &str = "212000";
    pub const B: &str = "212021200010";
    pub const OMEGA: &str = "212200022000";
    pub const SELECT: &str = "212120212000212120212000212010212011200020102021201010";
    pub const COND: &str = "212011212021200021212021200021212021200021201021201120002010202120101021201010";
    pub const IS_ZERO: &str = "2202010202010";
    pub const PRED: &str = "220220002022000";
    pub const FST: &str = "2202200010";
    pub const SND: &str = "220220002022000";
    /// `{a, b} => fix({go, x} => triage(b, {_} => b, {_l, k} => succ(go(k)), x))(a)`
    pub const ADD_FAST: &str = "21201121202120212011212011212200022000101021212021200010202120112120112122000220001010212120212000212010212120112000102021201011201010";
    /// lib/nat.opt.disp `nat_sat_sub_fast`
    pub const SAT_SUB: &str = "21212011212200022000102021202120112121201120001021201120102121202120002120102120212000212011201202002120112010212120212000212010212000201020102120112120112122000220001010";
    /// `fix({fib, n} => if (nat_lt(n, 2)) { n } else { add_fast(fib(nat_pred(n)), fib(nat_pred(nat_pred(n)))) })`
    pub const FIB: &str = "2121201121220002200010202120212011212121212021201121202120002121202120002121202120002120102120112000201020212010102120101021212021212011212200022000102021202120112120212000212121212021201121202120002121202120002121202120002120102120112000201020212010102120101022020102020102020202002021212021200021201120212000212120212000212011202120002121202120002121202120002120112021201121202120002121202120002121202120002120102120112000201020212010102120101021212021200021201021202120112121212021200021212021200021201021201120002010202120101020101022102010202002022102010202002020212120212000212011202120002120112010212120212000102022022000202200020202202200020220002020202020102120101020102200021201010212011212011212200022000101010202020020102021212021200021201120212011212021202120112120112122000220001010212120212000102021201121201121220002200010102121202120002120102121201120001020212010112010102120112200021201022022000202200021201122000212010212022022000202200022022000202200022000102120112120112122000220001010";
    /// `fix({go, fuel, a, b, c, d} => triage(pair(a, pair(b, pair(c, d))), {_} => pair(a, …), {_l, k} => go(k, b, c, d, succ(a)), fuel))`
    pub const RUN5: &str = "2121201121220002200010202120212120212000212010212021200021201120212000212011201120212000212011201120112021200021201121202120002120112021200021201120112021200021212021200021201120212000212011201120212000212011201120112021201120002121202120002120102120212000212010212021200021201002021212021200021201021202120002120100200212011201120112010212120212000212010212021200021201021202120002120100202121202120002120102120212000212010020021201120112011201120102121202120002120102120212000212011202120002120112011202120002120112011201120212000212120212000212011202120002120112011202120002120112011201021201120112021200021212021200021201120212000212011201021201120212000212120212000212010212000201020201020202010202120102120102120102120101020212010212010212010102120112120112122000220001010";
    /// `{s, fuel, next, f, x, stack, k} => triage(pair(s, pair(fuel, next)), {c} => pair(f, pair(c, stack)), {l, r} => k(pair(x, pair(l, pair(r, pair(fuel, s))))), f)` (7 binders: an argument collector)
    pub const STEP7: &str = "2120112011201120112011201120212121212021201120002121200212022001022001021212002120220010212022002022000220010212022002022000212022002022000220010212120212000212010212002120220010212022001022002022000212011021201021202200102120220020220002200202200021212021200021201021202120002120102120220020220002120220020220002200202200021212021200021201021202120002120102120021202200202200021202200102200202200021201121202120002120100212010212011021201021212002120220010212022002022000220010212022001022001021202200102120220010220020220002121202120002120112021200021201120112021200021201120112010212011201120212000212011201120102120112011202120002120112011201021201120112021200021201120112010212011201120021212021200021201021202120002120100200202020212120212000212011202120002120112010212011202120002120112010212011200020200";
    pub const SWAP_LOOP: &str = "212120112122000220001020212021212021200021201021200020102120112120112122000220001010";
    pub const GROW_LOOP: &str = "21212011212200022000102021202121202120001020102120112120112122000220001010";
    /// lib/nat.opt.disp `nat_dbl_fast`
    pub const DBL: &str = "2121201121220002200010202120212012020021201021201120101120102120112120112122000220001010";
    /// `{x} => if (tree_eq(x, t(t, t))) { pair(x, x) } else { x }`
    pub const EQ_TEST: &str = "212121212021201121202120002121202120002121202120002120102120112000201020212010102120101021212120112122000220001020212021212021200021201021202120002121202120002120112120212011200022020102020102121202120002120102120212000212120212000112021200110202020201020102121202120002120102120212000212011202120002120112011201210201021212021200021201120212000212011201021201120212000212011201120212000212011201120101120112021201121212120212000212120212000212010212011200020102021201010201010212010112010202120101020102120112120112122000220001010202002021022000202200022000";
    /// `rec cont_go :: {s, fuel, next, m0, k} :=> { let m := if (is_leaf(m0)) { pair(s, next) } else { pair(m0, next) }; if (is_zero(fuel)) { k(m) } else { cont_go(s, nat_pred(fuel), next, m, k) } }`: `run_ev`'s shape, work on `m0` before `k` arrives
    pub const CONT_GO: &str = "2121201121220002200010202120212120212000212011202120002120112011202120002120112011201120212000212011201120112010212011201120112021200021212021200021201120212000212011201120212000212011201120102120112011202120002120112011201120212000212120212000212011202120002120112011202120002120112011201120212000212120212000212010212021200021201120212000212011201120212000212011212021200021201120212000212121202120112120212000212120212000212120212000212010212011200020102021201010212010102202010202010202120112010212011201021201120101120102021201121202120002120112021200021201120112021200021201120112011202120002120112120212000212011202120002120112011202120002121202120002120112021200011201020202202200020220002120102120102120101021201021201021201021201010212010212010102021201021201010202021201010202020212010102021201021201120112010212120212000212011202120002121202120002120102120212000212011212121202120112120212000212120212000212120212000212010212011200020102021201010212010102202010202010202120112010020202120110101020102020220002120112120112122000220001010";
    /// `rec cont_k :: {s, fuel, next, m0} :=> { let m := pair(m0, next); if (is_leaf(s)) { t(t, m) } else if (is_zero(fuel)) { {k} => k(m) } else { {k} => cont_k(s, nat_pred(fuel), next, m)(k) } }`: a continuation that is `K m` on a leaf `s`
    pub const CONT_K: &str = "212120112122000220001020212021212021200021201120212000212011201120212000212011201120112021200021201120112011201021212021200021201120212000212011201120212000212011201120102120112011202120002121202120002120112021200021201120112021200021201121202120002120112021200021212021200021201021202120002121212021201121202120002121202120002121202120002120102120112000201020212010102120101022020102020102021201021201021201021201010202121202120002120112021200021201120112021200021201121212120212011212021200021212021200021212021200021201021201120002010202120101021201010220201020201020212010212010212010212010212011220001020212011212021200021201120212000212011201120212000212120212000212011202120001120102020220220002022000212010212010212010101020212010102010212010212010102021201010202020102020202120110102120112120112122000220001010";
    /// `{x} => cont_k(x, x, x, x)(spin(x))` with `spin := fix({self, y} => self(y))`: diverges unless `cont_k`'s partial is `K`
    pub const KCALL: &str = "212121212121201121220002200010202120212120212000212011202120002120112011202120002120112011201120212000212011201120112010212120212000212011202120002120112011202120002120112011201021201120112021200021212021200021201120212000212011201120212000212011212021200021201120212000212120212000212010212021200021212120212011212021200021212021200021212021200021201021201120002010202120101021201010220201020201020212010212010212010212010102021212021200021201120212000212011201120212000212011212121202120112120212000212120212000212120212000212010212011200020102021201010212010102202010202010202120102120102120102120102120112200010202120112120212000212011202120002120112011202120002121202120002120112021200011201020202202200020220002120102120102120101010202120101020102120102120101020212010102020201020202021201101021201121201121220002200010102200022000220002121201121220002200010202120220002120112120112122000220001010";
    /// lib/prelude.disp `tree_eq`
    pub const TREE_EQ: &str = "212120112122000220001020212021212021200021201021202120002121202120002120112120212011200022020102020102121202120002120102120212000212120212000112021200110202020201020102121202120002120102120212000212011202120002120112011201210201021212021200021201120212000212011201021201120212000212011201120212000212011201120101120112021201121212120212000212120212000212010212011200020102021201010201010212010112010202120101020102120112120112122000220001010";
}
use trees::*;

const BUDGET: i64 = 50_000_000;

fn parse(a: &mut Arena, s: &str) -> u32 {
    let mut i = 0usize;
    a.parse(s.as_bytes(), &mut i)
}

fn show(a: &Arena, h: u32) -> String {
    let mut out = Vec::new();
    a.encode(h, &mut out);
    String::from_utf8(out).unwrap()
}

/// Unary Nat: zero = △, succ n = △ △ n.
fn nat(a: &mut Arena, n: u32) -> u32 {
    let mut r = LEAF_ID;
    for _ in 0..n {
        r = a.fork(LEAF_ID, r);
    }
    r
}

fn interp_with(a: &mut Arena, f: u32, args: &[u32], mut budget: i64) -> R {
    let mut v = f;
    for &x in args {
        v = a.reduce(v, x, &mut budget)?;
    }
    Ok(v)
}

fn interp(a: &mut Arena, f: u32, args: &[u32]) -> R {
    interp_with(a, f, args, BUDGET)
}

/// `f args…` with `f`'s lifted code: the saturated entry when enough arguments are given,
/// else the one-argument entry; the rest by the interpreter.
fn lifted_with(a: &mut Arena, f: u32, args: &[u32], saturated: bool, mut budget: i64) -> R {
    let c = a.jit_compile(f).expect("compiles");
    let k = if saturated && c.sat.is_some() && args.len() >= c.arity() { c.arity() } else { 1 };
    let func = c.with_arity(k).unwrap().clone();
    let mut v = a.eval_ir(func, f, &args[..k], &mut budget)?;
    for &x in &args[k..] {
        v = a.reduce(v, x, &mut budget)?;
    }
    Ok(v)
}

fn same(x: &R, y: &R) -> bool {
    match (x, y) {
        (Ok(a), Ok(b)) => a == b,
        (Err(_), Err(_)) => true,
        _ => false,
    }
}

fn fmt_r(a: &Arena, r: &R) -> String {
    match r {
        Ok(h) => show(a, *h),
        Err(Halt::Budget) => "<budget>".into(),
        Err(Halt::Loop) => "<loop>".into(),
    }
}

/// Lifted (both entries) and interpreted `f args…` agree. Lifted runs first, so the
/// interpreter's memo cannot hand it answers.
fn check(a: &mut Arena, f: u32, args: &[u32]) -> R {
    let sat = lifted_with(a, f, args, true, BUDGET);
    let one = lifted_with(a, f, args, false, BUDGET);
    let want = interp(a, f, args);
    assert!(same(&sat, &want), "saturated: {} vs interp {}", fmt_r(a, &sat), fmt_r(a, &want));
    assert!(same(&one, &want), "curried: {} vs interp {}", fmt_r(a, &one), fmt_r(a, &want));
    want
}

fn stats(a: &mut Arena, f: u32) -> (usize, LiftStats, Option<LiftStats>) {
    let c = a.jit_compile(f).unwrap();
    (c.arity(), c.entry.stats, c.sat.as_ref().map(|s| s.stats))
}

fn sat_func(a: &mut Arena, f: u32) -> std::rc::Rc<IrFunc> {
    a.jit_compile(f).unwrap().sat.clone().expect("a saturated entry")
}

// ═══ Part 1: the interpreter (ported from rust-eager's tests) ═══

// false = △ = L;  true = △△ = S(L)
// not = △ (△ (△△) (△△△)) △ = F(F(S(L), F(L,L)), L)
fn build_not(a: &mut Arena) -> u32 {
    let l = LEAF_ID;
    let sl = a.stem(l);
    let fll = a.fork(l, l);
    let inner = a.fork(sl, fll);
    a.fork(inner, l)
}

#[test]
fn eager_not_false_is_true() {
    let mut a = Arena::new();
    let not = build_not(&mut a);
    let mut budget = 1_000_000i64;
    let r = a.reduce(not, LEAF_ID, &mut budget).ok().unwrap();
    let expect_true = a.stem(LEAF_ID);
    assert_eq!(r, expect_true, "not false = true");
}

#[test]
fn eager_not_true_is_false() {
    let mut a = Arena::new();
    let not = build_not(&mut a);
    let t = a.stem(LEAF_ID);
    let mut budget = 1_000_000i64;
    let r = a.reduce(not, t, &mut budget).ok().unwrap();
    assert_eq!(r, LEAF_ID, "not true = false");
}

#[test]
fn lazy_not_agrees_with_eager() {
    let mut a = Arena::new();
    let not = build_not(&mut a);
    let t = a.stem(LEAF_ID);
    for x in [LEAF_ID, t] {
        let mut b1 = 1_000_000i64;
        let eager = a.reduce(not, x, &mut b1).ok().unwrap();
        let app = a.susp(not, x);
        let mut b2 = 1_000_000i64;
        let lazy = a.nf(app, &mut b2).ok().unwrap();
        assert_eq!(eager, lazy, "eager vs lazy NF disagree");
    }
}

// K x y = x ;  K = △△ = S(L)
#[test]
fn k_discards_second_lazily_and_eagerly() {
    let mut a = Arena::new();
    let kk = a.stem(LEAF_ID);
    let x = a.fork(LEAF_ID, LEAF_ID);
    let y = a.stem(LEAF_ID);
    let kx = a.susp(kk, x);
    let kxy = a.susp(kx, y);
    let mut budget = 1_000_000i64;
    assert_eq!(a.nf(kxy, &mut budget).ok().unwrap(), x, "K x y = x (lazy)");
    let omega = parse(&mut a, OMEGA);
    let kx = a.fork(LEAF_ID, x); // K x, applied to ω: ω is never touched
    assert_eq!(interp(&mut a, kx, &[omega]).ok(), Some(x), "K x ω = x (eager)");
}

#[test]
fn s_rule_and_triage() {
    let mut a = Arena::new();
    let s = parse(&mut a, S);
    let fst = parse(&mut a, FST);
    let snd = parse(&mut a, SND);
    let (p, q) = (nat(&mut a, 2), nat(&mut a, 5));
    let pair = a.fork(p, q);
    // S fst snd (pair) = fst(pair)(snd(pair)) = p q = △ △ … applied: p = △ △ n, so p q = n.
    let r = interp(&mut a, s, &[fst, snd, pair]).ok().unwrap();
    let pq = interp(&mut a, p, &[q]).ok().unwrap();
    assert_eq!(r, pq);
    assert_eq!(interp(&mut a, fst, &[pair]).ok(), Some(p));
    assert_eq!(interp(&mut a, snd, &[pair]).ok(), Some(q));
}

#[test]
fn ternary_roundtrip() {
    let mut a = Arena::new();
    let s = b"210200";
    let mut i = 0usize;
    let h = a.parse(s, &mut i);
    assert_eq!(i, s.len());
    let mut out = Vec::new();
    a.encode(h, &mut out);
    assert_eq!(&out, s);
    let mut b = 1i64;
    let mut out2 = Vec::new();
    a.dump_emit(h, &mut out2, &mut b).ok().unwrap();
    assert_eq!(&out2, s);
}

// Scoped reclamation: keep-nothing rolls back; a kept survivor and its subtree keep their
// ids; interior and trailing garbage are reclaimed; freed slots are reused.
#[test]
fn scoped_reclamation() {
    let mut a = Arena::new();
    let k = a.stem(LEAF_ID);
    let base = a.node_count();
    a.begin_scope();
    let t1 = a.stem(k);
    let t2 = a.fork(t1, k);
    let _ = a.fork(t2, t1);
    assert!(a.node_count() > base);
    a.end_scope(&[]);
    assert_eq!(a.node_count(), base, "keep-nothing rolls fully back to base");

    a.begin_scope();
    let g1 = a.stem(k);
    let _g2 = a.fork(g1, g1);
    let s0 = a.fork(k, LEAF_ID);
    let s = a.stem(s0);
    let mut junk = a.fork(s, g1);
    for _ in 0..10 {
        junk = a.fork(junk, k);
    }
    let top_before = a.node_count();
    a.end_scope(&[s]);
    assert!(a.node_count() < top_before, "trailing garbage truncated");
    assert_eq!(a.fork(k, LEAF_ID), s0, "survivor dep re-mints to its id");
    assert_eq!(a.stem(s0), s, "survivor re-mints to its id");
    assert_eq!(a.stem(LEAF_ID), k, "permanent base intact");
    let nc = a.node_count();
    let _fresh = a.fork(s, s);
    assert_eq!(a.node_count(), nc, "novel alloc reused a freed slot (no growth)");
    let ll = a.fork(LEAF_ID, LEAF_ID);
    let i = a.fork(ll, LEAF_ID);
    let mut b = 1_000_000i64;
    assert_eq!(a.reduce(i, s, &mut b).ok().unwrap(), s, "I s = s over a survivor");
}

// The native handles registered by the host are roots: a scope never frees them.
#[test]
fn end_scope_keeps_native_roots() {
    let mut a = Arena::new();
    a.begin_scope();
    let teq = parse(&mut a, TREE_EQ);
    let m = parse(&mut a, B);
    a.tree_eq_id = teq;
    a.recognize_machine(m);
    a.end_scope(&[]);
    assert_eq!(show(&a, teq), TREE_EQ);
    assert_eq!(show(&a, m), B);
}

#[test]
fn snapshot_cold_equivalent_steps() {
    let path = std::env::temp_dir().join(format!("eager-jit-cold-equiv-{}.bin", std::process::id()));
    let path = path.to_str().unwrap().to_string();
    let stamp = b"test";
    let mut a = Arena::new();
    a.memo.record_costs();
    let not = build_not(&mut a);
    let s_not_not = {
        let sn = a.stem(not);
        a.fork(sn, not)
    };
    let mut budget = 1_000_000i64;
    let r_cold = a.reduce(s_not_not, LEAF_ID, &mut budget).ok().unwrap();
    let cold = a.interactions;
    let mut a2 = Arena::new();
    let not2 = build_not(&mut a2);
    let mut budget2 = 1_000_000i64;
    a2.reduce(not2, LEAF_ID, &mut budget2).ok().unwrap();
    let cold_not_false = a2.interactions;
    assert!(cold > cold_not_false && cold_not_false > 0);
    a.save_snapshot(&path, stamp, 0).expect("save");
    let mut b = Arena::new();
    b.load_snapshot(&path, stamp).expect("load");
    let not_b = build_not(&mut b);
    let s_b = {
        let sn = b.stem(not_b);
        b.fork(sn, not_b)
    };
    assert_eq!(s_b, s_not_not, "hash-consing resolves to the frozen ids");
    let mut budget3 = 1_000_000i64;
    let r_warm = b.reduce(s_b, LEAF_ID, &mut budget3).ok().unwrap();
    assert_eq!(r_warm, r_cold);
    assert_eq!(b.interactions, 0, "no fresh dispatch: the top-level fact is frozen");
    assert_eq!(b.first_hits, 1);
    assert_eq!(b.interactions + b.predicted_cold_add(), cold, "cold-equivalent = cold steps");
    let mut budget5 = 1_000_000i64;
    b.reduce(not_b, LEAF_ID, &mut budget5).ok().unwrap();
    assert_eq!(b.interactions + b.predicted_cold_add(), cold, "nested fact dominated by its hit ancestor");
    let mut c = Arena::new();
    c.load_snapshot(&path, stamp).expect("load");
    let not_c = build_not(&mut c);
    let mut budget6 = 1_000_000i64;
    c.reduce(not_c, LEAF_ID, &mut budget6).ok().unwrap();
    assert_eq!(c.interactions + c.predicted_cold_add(), cold_not_false);
    let _ = std::fs::remove_file(&path);
}

#[test]
fn machine_not_false_is_done_true() {
    let mut a = Arena::new();
    let not = build_not(&mut a);
    let run = a.string_tree("Run");
    let done = a.string_tree("Done");
    let app = a.fork(not, LEAF_ID);
    let inner = a.fork(app, LEAF_ID);
    let state = a.fork(run, inner);
    let mut budget = 1_000_000i64;
    let k0 = nat(&mut a, 0);
    assert_eq!(a.step_machine(state, k0, &mut budget).ok().unwrap(), Some(state));
    let k10 = nat(&mut a, 10);
    let r = a.step_machine(state, k10, &mut budget).ok().unwrap().unwrap();
    let expect_true = a.stem(LEAF_ID);
    let expected = a.fork(done, expect_true);
    assert_eq!(r, expected, "not false = true, as a Done state");
    assert_eq!(a.step_machine(r, k10, &mut budget).ok().unwrap(), Some(r));
    assert_eq!(a.step_machine(LEAF_ID, k10, &mut budget).ok().unwrap(), None);
    // through apply: m_advance(state)(k) is intercepted at stage 2, free of interactions
    let m = parse(&mut a, B);
    a.recognize_machine(m);
    let before = a.interactions;
    assert_eq!(interp(&mut a, m, &[state, k10]).ok(), Some(expected));
    assert_eq!(a.interactions, before);
}

// ω ω re-enters itself: Brent's check reports a loop within a few steps.
#[test]
fn eager_self_application_reports_loop() {
    let mut a = Arena::new();
    let w = parse(&mut a, OMEGA);
    let mut budget = 1_000_000i64;
    assert!(matches!(a.reduce(w, w, &mut budget), Err(Halt::Loop)));
    assert!(budget > 999_000, "caught within a few steps");
}

#[test]
fn tree_eq_intercept() {
    let mut a = Arena::new();
    let teq = parse(&mut a, TREE_EQ);
    let (x, y) = (nat(&mut a, 3), nat(&mut a, 4));
    // without the intercept the in-language definition answers, with interactions
    let slow = interp(&mut a, teq, &[x, y]).ok().unwrap();
    assert_eq!(slow, a.ff);
    a.tree_eq_id = teq;
    let before = a.interactions;
    assert_eq!(interp(&mut a, teq, &[x, x]).ok(), Some(a.tt));
    assert_eq!(interp(&mut a, teq, &[x, y]).ok(), Some(a.ff));
    assert_eq!(a.interactions, before, "the intercept costs no interactions");
}

/// Our interpreter's fold, with the memo pinned to rust-eager's 2^23-slot table.
fn ours_fold(terms: &[Vec<u8>], budget: i64) -> Option<(String, u64)> {
    let mut a = Arena::new();
    a.memo.set_limit(1 << 23);
    let mut b = budget;
    let mut acc: Option<u32> = None;
    for t in terms {
        let mut i = 0usize;
        let term = a.parse(t, &mut i);
        acc = Some(match acc {
            None => term,
            Some(f) => a.reduce(f, term, &mut b).ok()?,
        });
    }
    let mut out = Vec::new();
    a.dump_emit(acc?, &mut out, &mut b).ok()?;
    Some((String::from_utf8(out).ok()?, a.interactions))
}

fn nat_ternary(n: u32) -> Vec<u8> {
    let mut s = Vec::new();
    for _ in 0..n {
        s.extend_from_slice(b"20");
    }
    s.push(b'0');
    s
}

/// Deterministic xorshift for random trees.
struct Rng(u64);
impl Rng {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }
    fn below(&mut self, n: u64) -> u64 {
        self.next() % n
    }
    /// A random tree with `n` internal nodes, as ternary.
    fn tree(&mut self, n: u32, out: &mut Vec<u8>) {
        if n == 0 {
            out.push(b'0');
        } else if self.below(3) == 0 {
            out.push(b'1');
            self.tree(n - 1, out);
        } else {
            out.push(b'2');
            let l = self.below(n as u64) as u32;
            self.tree(l, out);
            self.tree(n - 1 - l, out);
        }
    }
    fn tree_vec(&mut self, max: u32) -> Vec<u8> {
        let mut v = Vec::new();
        let n = self.below(max as u64 + 1) as u32;
        self.tree(n, &mut v);
        v
    }
}

#[test]
fn interp_matches_rust_eager_step_for_step() {
    let mut cases: Vec<Vec<Vec<u8>>> = Vec::new();
    let t = |s: &str| s.as_bytes().to_vec();
    for n in 0..11 {
        cases.push(vec![t(FIB), nat_ternary(n)]);
        cases.push(vec![t(DBL), nat_ternary(n)]);
    }
    for (x, y) in [(0, 0), (3, 7), (7, 3), (9, 9), (12, 5)] {
        cases.push(vec![t(SAT_SUB), nat_ternary(x), nat_ternary(y)]);
        cases.push(vec![t(ADD_FAST), nat_ternary(x), nat_ternary(y)]);
    }
    cases.push(vec![t(RUN5), nat_ternary(6), nat_ternary(1), nat_ternary(2), nat_ternary(3), nat_ternary(4)]);
    cases.push(vec![t(STEP7), t("0"), t("10"), t("200"), t("21000"), t("0"), t("10"), t(FST)]);
    cases.push(vec![t(OMEGA), t(OMEGA)]);
    let mut rng = Rng(0x2545_F491_4F6C_DD1D);
    for _ in 0..400 {
        cases.push(vec![rng.tree_vec(14), rng.tree_vec(6), rng.tree_vec(6)]);
    }
    for terms in &cases {
        let want = rust_eager::reduce_fold_timed(terms, 2_000_000).map(|(s, _, n)| (s, n));
        assert_eq!(ours_fold(terms, 2_000_000), want, "diverged from rust-eager on {:?}", terms);
    }
}

// ═══ Part 2: memo, heat, scopes ═══

#[test]
fn memo_starts_small_and_grows() {
    let mut m = Memo::new();
    assert_eq!(m.bits(), 15);
    for i in 1..100_000u32 {
        m.insert(i, i + 1, i + 2, 0, 0, 0);
    }
    assert!(m.bits() >= 17, "grew to {} bits", m.bits());
    assert!(m.bits() <= 22);
    // the most recent fact always survives in a direct-mapped table
    assert_eq!(m.get(99_999, 100_000), Some(100_001));
    let (p, shift) = m.raw_parts();
    assert!(!p.is_null() && shift == 64 - m.bits());
    m.set_limit(1 << 12);
    for i in 1..100_000u32 {
        m.insert(i, i, i, 0, 0, 0);
    }
    assert_eq!(m.bits(), 12, "a set limit pins the size");
    m.record_costs();
    assert!(m.raw_parts().0.is_null(), "a costed memo has no raw table");
}

#[test]
fn heat_counts_and_scopes_prune() {
    let mut a = Arena::new();
    a.enable_heat();
    a.jit.tier_up_calls = 1; // a tier-up point below 8 samples every dispatch
    let dbl = parse(&mut a, DBL);
    let n = nat(&mut a, 6);
    interp(&mut a, dbl, &[n]).ok().unwrap();
    let hot = a.heat.as_ref().unwrap().hottest(3);
    assert!(!hot.is_empty() && hot[0].1.calls > 0);
    let total: u32 = a.heat.as_ref().unwrap().hottest(usize::MAX).iter().map(|e| e.1.memo_misses).sum();
    assert!(total > 0);
    // handles built in a scope lose their heat (and code) when it closes
    a.begin_scope();
    let sat = parse(&mut a, SAT_SUB);
    let (x, y) = (nat(&mut a, 9), nat(&mut a, 4));
    interp(&mut a, sat, &[x, y]).ok().unwrap();
    assert!(a.heat.as_ref().unwrap().get(sat).calls > 0);
    assert!(a.jit_compile(sat).is_some());
    a.jit_compile(dbl).unwrap();
    a.end_scope(&[]);
    assert_eq!(a.heat.as_ref().unwrap().get(sat).calls, 0);
    assert!(!a.jit.code.contains_key(&sat), "code for a freed handle is dropped");
    assert!(a.jit.code.contains_key(&dbl), "code whose deps all survive stays");
}

#[test]
fn end_scope_drops_code_that_bakes_in_a_freed_constant() {
    let mut a = Arena::new();
    a.begin_scope();
    // f = S (K (△ q)) (K b): `f x` folds at lift time to the fresh node `△ q b`, which the
    // code bakes in but `f` does not reach.
    let q = nat(&mut a, 7);
    let b = nat(&mut a, 9);
    let sq = a.stem(q);
    let ksq = a.fork(LEAF_ID, sq);
    let c = a.stem(ksq);
    let kb = a.fork(LEAF_ID, b);
    let f = a.fork(c, kb);
    let compiled = a.jit_compile(f).unwrap();
    let qb = a.fork(q, b);
    assert!(compiled.deps.contains(&qb), "the folded result is a dependency");
    let mut budget = 100i64;
    assert_eq!(a.eval_ir(compiled.entry.clone(), f, &[LEAF_ID], &mut budget).ok(), Some(qb));
    a.end_scope(&[f]);
    assert!(!a.jit.code.contains_key(&f), "f survives but a constant its code needs does not");
}

// ═══ Part 3: lifter + IR evaluator ═══

#[test]
fn cranelift_toolchain_smoke() {
    let mut be = crate::jit::NativeBackend::new("speed").expect("host ISA");
    let add5 = be.compile_add(5).expect("compiles");
    assert_eq!(add5(10), 15);
}

#[test]
fn lift_basic_combinators() {
    let mut a = Arena::new();
    let i = parse(&mut a, I);
    let s = parse(&mut a, S);
    let b = parse(&mut a, B);
    let fst = parse(&mut a, FST);
    let snd = parse(&mut a, SND);
    let pred = parse(&mut a, PRED);
    let is_zero = parse(&mut a, IS_ZERO);
    let select = parse(&mut a, SELECT);
    let cond = parse(&mut a, COND);
    let not = build_not(&mut a);
    assert!(a.jit_compile(LEAF_ID).is_none() && a.jit_compile(a.ff).is_none(), "leaf and stem have nothing to lift");
    let k3 = a.fork(LEAF_ID, LEAF_ID);
    assert!(a.jit_compile(k3).is_none(), "K is not lifted");
    let mut rng = Rng(7);
    let mut vals: Vec<u32> = (0..5).map(|n| nat(&mut a, n)).collect();
    for _ in 0..12 {
        let t = rng.tree_vec(7);
        vals.push(parse(&mut a, std::str::from_utf8(&t).unwrap()));
    }
    let pairs: Vec<u32> = vals.iter().zip(vals.iter().rev()).map(|(&x, &y)| a.fork(x, y)).collect();
    for &x in vals.iter().chain(&pairs) {
        for f in [i, fst, snd, pred, is_zero, not] {
            let _ = check(&mut a, f, &[x]);
        }
        let _ = check(&mut a, b, &[not, not, x]);
        let _ = check(&mut a, s, &[fst, snd, x]);
        let _ = check(&mut a, select, &[vals[2], vals[3], x]);
        let _ = check(&mut a, cond, &[x, vals[1], vals[4]]);
    }
    // I = triage(△,△,△) on an unknown argument is one Whnf, no branch
    let (_, st, _) = stats(&mut a, i);
    assert_eq!((st.switch_tags, st.call_dynamic), (0, 0));
    // pair projections fold triage on a register into one SwitchTag and no allocation
    let (_, st, _) = stats(&mut a, fst);
    assert_eq!((st.switch_tags, st.mk_fork, st.call_dynamic), (1, 0, 0));
    // S and B are pure partials until their last argument
    assert_eq!(stats(&mut a, s).0, 3);
    assert_eq!(stats(&mut a, b).0, 3);
    assert_eq!(stats(&mut a, select).0, 3);
}

#[test]
fn fix_sat_sub_recovers_arity_2_and_loops() {
    let mut a = Arena::new();
    let f = parse(&mut a, SAT_SUB);
    let c = a.jit_compile(f).unwrap();
    assert!(c.fix_body.is_some(), "recognized as fix");
    assert_eq!(c.arity(), 2);
    let sat = c.sat.clone().unwrap();
    assert!(sat.stats.tail_self_loops >= 1, "the recursion is a loop: {sat}");
    assert_eq!(sat.stats.call_dynamic, 0, "nothing left to the interpreter: {sat}");
    for x in 0..9 {
        for y in 0..9 {
            let (nx, ny) = (nat(&mut a, x), nat(&mut a, y));
            let r = check(&mut a, f, &[nx, ny]).ok().unwrap();
            assert_eq!(r, nat(&mut a, x.saturating_sub(y)));
        }
    }
}

#[test]
fn fix_dbl_and_add() {
    let mut a = Arena::new();
    let dbl = parse(&mut a, DBL);
    let add = parse(&mut a, ADD_FAST);
    let c = a.jit_compile(dbl).unwrap();
    assert!(c.fix_body.is_some() && c.arity() == 1);
    assert!(c.entry.stats.call_direct >= 1, "the non-tail self call is direct: {}", c.entry);
    assert_eq!(stats(&mut a, add).0, 2);
    for x in 0..12 {
        let nx = nat(&mut a, x);
        assert_eq!(check(&mut a, dbl, &[nx]).ok(), Some(nat(&mut a, 2 * x)));
        for y in [0, 1, 5] {
            let ny = nat(&mut a, y);
            assert_eq!(check(&mut a, add, &[nx, ny]).ok(), Some(nat(&mut a, x + y)));
        }
    }
}

#[test]
fn fix_fib() {
    let mut a = Arena::new();
    let fib = parse(&mut a, FIB);
    let c = a.jit_compile(fib).unwrap();
    assert!(c.fix_body.is_some());
    assert_eq!(c.arity(), 1);
    assert!(c.entry.stats.call_direct >= 2, "both recursive calls are direct: {:?}", c.entry.stats);
    assert!(!c.entry.stats.exhausted && c.entry.stats.joins > 0, "branches rejoin instead of duplicating: {:?}", c.entry.stats);
    let want = [0, 1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89];
    for (n, &f) in want.iter().enumerate() {
        let nn = nat(&mut a, n as u32);
        assert_eq!(check(&mut a, fib, &[nn]).ok(), Some(nat(&mut a, f)), "fib {n}");
    }
}

#[test]
fn five_arg_tail_loop() {
    let mut a = Arena::new();
    let run5 = parse(&mut a, RUN5);
    let c = a.jit_compile(run5).unwrap();
    assert_eq!(c.arity(), 5);
    let sat = c.sat.clone().unwrap();
    assert!(sat.stats.tail_self_loops >= 1, "{sat}");
    let args: Vec<u32> = [7, 1, 2, 3, 4].iter().map(|&n| nat(&mut a, n)).collect();
    check(&mut a, run5, &args).ok().unwrap();
    let args: Vec<u32> = [0, 3, 0, 9, 1].iter().map(|&n| nat(&mut a, n)).collect();
    check(&mut a, run5, &args).ok().unwrap();
}

#[test]
fn seven_arg_collector_folds_its_tuple() {
    let mut a = Arena::new();
    let step7 = parse(&mut a, STEP7);
    let fst = parse(&mut a, FST);
    let i = parse(&mut a, I);
    let c = a.jit_compile(step7).unwrap();
    assert_eq!(c.arity(), 7);
    let sat = sat_func(&mut a, step7);
    // the 7-argument tuple and the projections reading it fold away: only the result
    // pairs are built (2 on the leaf/stem arms, 4 on the fork arm)
    assert!(sat.stats.mk_fork <= 8, "tuple forks survived: {sat}");
    assert_eq!(sat.stats.call_dynamic, 1, "only `k(…)` is dynamic: {sat}");
    let fs = [LEAF_ID, nat(&mut a, 0), a.ff, nat(&mut a, 2), a.fork(a.ff, LEAF_ID)];
    for &f in &fs {
        for k in [fst, i] {
            let args = [nat(&mut a, 1), nat(&mut a, 2), nat(&mut a, 3), f, nat(&mut a, 4), LEAF_ID, k];
            check(&mut a, step7, &args).ok().unwrap();
        }
    }
}

// S I (S (K ω) (K ω)) x = (I x)(ω ω): K-shaped x discards the diverging ω ω; otherwise the
// lifted code must diverge exactly as the interpreter does.
#[test]
fn k_discard_skips_diverging_branch() {
    let mut a = Arena::new();
    let omega = parse(&mut a, OMEGA);
    let i = parse(&mut a, I);
    let k_omega = a.fork(LEAF_ID, omega);
    let s_ko = a.stem(k_omega);
    let s_ko_ko = a.fork(s_ko, k_omega);
    let si = a.stem(i);
    let f = a.fork(si, s_ko_ko);
    let c = a.jit_compile(f).unwrap();
    assert!(c.entry.stats.if_ks >= 1, "the K test is a runtime branch: {}", c.entry);
    for w in 0..4 {
        let nw = nat(&mut a, w);
        let kw = a.fork(LEAF_ID, nw);
        assert_eq!(check(&mut a, f, &[kw]).ok(), Some(nw));
    }
    for x in [LEAF_ID, a.ff, nat(&mut a, 0)] {
        let r = lifted_with(&mut a, f, &[x], false, 100_000);
        assert!(r.is_err(), "ω ω must not terminate");
        assert!(interp_with(&mut a, f, &[x], 100_000).is_err());
    }
}

#[test]
fn tail_loops_detect_repeats_and_spend_budget() {
    let mut a = Arena::new();
    let swap = parse(&mut a, SWAP_LOOP);
    let grow = parse(&mut a, GROW_LOOP);
    let (x, y) = (nat(&mut a, 1), nat(&mut a, 2));
    assert_eq!(stats(&mut a, swap).0, 2);
    assert!(matches!(lifted_with(&mut a, swap, &[x, y], true, 1_000_000), Err(Halt::Loop)));
    assert!(interp_with(&mut a, swap, &[x, y], 1_000_000).is_err());
    assert!(matches!(lifted_with(&mut a, grow, &[x], true, 10_000), Err(Halt::Budget)));
}

#[test]
fn tree_eq_inlines_to_a_guard() {
    let mut a = Arena::new();
    let teq = parse(&mut a, TREE_EQ);
    a.tree_eq_id = teq;
    let f = parse(&mut a, EQ_TEST);
    let c = a.jit_compile(f).unwrap();
    let st = c.entry.stats;
    assert!(st.guards + st.eqs >= 1, "tree_eq became an inline compare: {}", c.entry);
    assert_eq!(st.call_dynamic, 0, "{}", c.entry);
    let one = nat(&mut a, 1);
    for x in [LEAF_ID, one, nat(&mut a, 2), a.ff] {
        let r = check(&mut a, f, &[x]).ok().unwrap();
        assert_eq!(r, if x == one { a.fork(one, one) } else { x });
    }
    // a native head is never inlined: `{x} => m x` goes through the interpreter
    let m = parse(&mut a, B);
    a.recognize_machine(m);
    let km = a.fork(LEAF_ID, m);
    let skm = a.stem(km);
    let i = parse(&mut a, I);
    let g = a.fork(skm, i);
    let c = a.jit_compile(g).unwrap();
    assert_eq!(c.entry.stats.call_dynamic, 1);
    let _ = check(&mut a, g, &[one]);
}

#[test]
fn lifting_never_touches_reflection() {
    let mut a = Arena::new();
    let teq = parse(&mut a, TREE_EQ);
    a.tree_eq_id = teq;
    let fst = parse(&mut a, FST);
    let snd = parse(&mut a, SND);
    let fs: Vec<u32> = [SAT_SUB, FIB, STEP7, DBL].iter().map(|s| parse(&mut a, s)).collect();
    let before: Vec<(u64, String, u32, u32)> = fs
        .iter()
        .map(|&f| {
            let l = interp(&mut a, fst, &[f]).ok().unwrap();
            let r = interp(&mut a, snd, &[f]).ok().unwrap();
            (a.node_word(f), show(&a, f), l, r)
        })
        .collect();
    a.jit.mode = JitMode::Ir;
    for &f in &fs {
        a.jit_compile(f).unwrap();
    }
    a.jit_compile(fst).unwrap();
    a.jit_compile(snd).unwrap();
    for (k, &f) in fs.iter().enumerate() {
        assert_eq!(a.node_word(f), before[k].0);
        assert_eq!(show(&a, f), before[k].1);
        assert_eq!(interp(&mut a, fst, &[f]).ok(), Some(before[k].2), "triage sees the same tree");
        assert_eq!(interp(&mut a, snd, &[f]).ok(), Some(before[k].3));
        assert_eq!(interp(&mut a, teq, &[f, f]).ok(), Some(a.tt));
    }
    assert_eq!(show(&a, fs[0]), SAT_SUB);
}

#[test]
fn ir_tier_inside_the_interpreter() {
    let fib_n = |jit: bool, n: u32| -> (String, u64) {
        let mut a = Arena::new();
        let fib = parse(&mut a, FIB);
        let sat = parse(&mut a, SAT_SUB);
        if jit {
            a.jit.mode = JitMode::Ir;
            a.jit_compile(fib).unwrap();
            a.jit_compile(sat).unwrap();
        }
        let nn = nat(&mut a, n);
        let r = interp(&mut a, fib, &[nn]).ok().unwrap();
        let (x, y) = (nat(&mut a, n + 3), nat(&mut a, n));
        let d = interp(&mut a, sat, &[x, y]).ok().unwrap();
        (format!("{}|{}", show(&a, r), show(&a, d)), a.jit.stats.entries)
    };
    for n in [0, 3, 9] {
        let (want, _) = fib_n(false, n);
        let (got, entries) = fib_n(true, n);
        assert_eq!(got, want);
        assert!(entries > 0, "lifted code ran");
    }
    // tier-up by heat: handles called often enough get lifted on their own
    let mut a = Arena::new();
    a.enable_heat();
    a.jit.mode = JitMode::Ir;
    a.jit.tier_up_calls = 8;
    let dbl = parse(&mut a, DBL);
    let mut oracle = Arena::new();
    let dbl_o = parse(&mut oracle, DBL);
    for n in 0..30 {
        let nn = nat(&mut a, n);
        let r = interp(&mut a, dbl, &[nn]).ok().unwrap();
        let no = nat(&mut oracle, n);
        let ro = interp(&mut oracle, dbl_o, &[no]).ok().unwrap();
        assert_eq!(show(&a, r), show(&oracle, ro));
    }
    assert!(a.jit.stats.compiled > 0 && a.jit.stats.entries > 0);
}

#[test]
fn random_trees_lift_like_they_reduce() {
    let mut rng = Rng(0x9E37_79B9_7F4A_7C15);
    let mut a = Arena::new();
    let (mut compared, mut lifted) = (0, 0);
    for _ in 0..3000 {
        let f = {
            let t = rng.tree_vec(16);
            parse(&mut a, std::str::from_utf8(&t).unwrap())
        };
        let xs: Vec<u32> = (0..1 + rng.below(3))
            .map(|_| {
                let t = rng.tree_vec(8);
                parse(&mut a, std::str::from_utf8(&t).unwrap())
            })
            .collect();
        if a.jit_compile(f).is_none() {
            continue;
        }
        lifted += 1;
        let want = interp_with(&mut a, f, &xs, 200_000);
        if matches!(want, Err(Halt::Budget)) {
            continue; // inconclusive
        }
        for saturated in [true, false] {
            let got = lifted_with(&mut a, f, &xs, saturated, 5_000_000);
            assert!(
                same(&got, &want),
                "f={} xs={:?}: lifted {} vs interp {}",
                show(&a, f),
                xs.iter().map(|&x| show(&a, x)).collect::<Vec<_>>(),
                fmt_r(&a, &got),
                fmt_r(&a, &want)
            );
        }
        compared += 1;
    }
    assert!(lifted > 500 && compared > 300, "lifted {lifted}, compared {compared}");
    println!("random trees: lifted {lifted}, compared {compared}");
}

/// `cargo test report -- --nocapture` prints what the lifter made of each definition.
#[test]
fn report_lift_stats() {
    let mut a = Arena::new();
    let teq = parse(&mut a, TREE_EQ);
    a.tree_eq_id = teq;
    let defs = [
        ("I", I),
        ("S", S),
        ("B", B),
        ("select", SELECT),
        ("cond", COND),
        ("is_zero", IS_ZERO),
        ("nat_pred", PRED),
        ("pair_fst", FST),
        ("nat_add_fast", ADD_FAST),
        ("nat_sat_sub_fast", SAT_SUB),
        ("nat_dbl_fast", DBL),
        ("fib", FIB),
        ("run5", RUN5),
        ("step7", STEP7),
        ("eq_test", EQ_TEST),
    ];
    println!("{:<17} {:>5} {:>4} | {:>5} {:>6} {:>5} {:>6} {:>4} {:>4} {:>5} {:>5} {:>5} {:>4} {:>4}", "def", "arity", "fix", "fn", "stmts", "steps", "virt", "mkF", "mkS", "sw/k", "loops", "cdir", "cdyn", "join");
    for (name, src) in defs {
        let h = parse(&mut a, src);
        let c = a.jit_compile(h).unwrap();
        let row = |tag: &str, f: &IrFunc| {
            let s = f.stats;
            format!(
                "{:>5} {:>6} {:>5} {:>6} {:>4} {:>4} {:>2}/{:<2} {:>5} {:>5} {:>4} {:>4}{}",
                tag,
                f.stmt_count(),
                s.steps,
                s.virtual_built,
                s.mk_fork,
                s.mk_stem,
                s.switch_tags + s.guards,
                s.if_ks,
                s.tail_self_loops,
                s.call_direct + s.tail_call_direct,
                s.call_dynamic,
                s.joins,
                if s.exhausted { " (budget)" } else { "" }
            )
        };
        println!("{:<17} {:>5} {:>4} | {}", name, c.arity(), if c.fix_body.is_some() { "yes" } else { "" }, row("ent1", &c.entry));
        if let Some(s) = &c.sat {
            println!("{:<17} {:>5} {:>4} | {}", "", "", "", row("sat", s));
        }
    }
}

// ═══ Part 4: the Cranelift tier against the interpreter and the IR evaluator ═══

/// `not` as ternary (see `build_not`).
const NOT: &str = "22102000";

fn nat_str(n: u32) -> String {
    String::from_utf8(nat_ternary(n)).unwrap()
}

/// How `f args…` ended, comparable across arenas: the result's ternary, or `<err>`.
fn outcome(a: &Arena, r: &R) -> String {
    match r {
        Ok(h) => show(a, *h),
        Err(_) => "<err>".into(),
    }
}

/// How `f args…` runs in a fresh arena per tier.
#[derive(Clone, Copy, Debug)]
enum Tier {
    Interp,
    Ir,
    /// `f` compiled to machine code up front, run through the interpreter's dispatch.
    Native,
    /// Native with heat tier-up after 2 calls (callees compile on demand).
    NativeTierUp,
    /// `f`'s native saturated function called directly.
    NativeDirect,
}

fn run_tier(tier: Tier, f: &str, args: &[String], budget: i64, teq: bool) -> String {
    let mut a = Arena::new();
    if teq {
        let t = parse(&mut a, TREE_EQ);
        a.tree_eq_id = t;
    }
    let fh = parse(&mut a, f);
    let xs: Vec<u32> = args.iter().map(|s| parse(&mut a, s)).collect();
    let r = match tier {
        Tier::Interp => interp_with(&mut a, fh, &xs, budget),
        Tier::Ir => {
            a.jit.mode = JitMode::Ir;
            a.jit_compile(fh);
            interp_with(&mut a, fh, &xs, budget)
        }
        Tier::Native => {
            a.jit.mode = JitMode::Native;
            a.jit_compile_native(fh);
            interp_with(&mut a, fh, &xs, budget)
        }
        Tier::NativeTierUp => {
            a = {
                let mut b = Arena::new_jit();
                b.jit.tier_up_calls = 2;
                if teq {
                    let t = parse(&mut b, TREE_EQ);
                    b.tree_eq_id = t;
                }
                b
            };
            let fh = parse(&mut a, f);
            let xs: Vec<u32> = args.iter().map(|s| parse(&mut a, s)).collect();
            for _ in 0..3 {
                let _ = interp_with(&mut a, fh, &xs, budget);
            }
            interp_with(&mut a, fh, &xs, budget)
        }
        Tier::NativeDirect => {
            a.jit.mode = JitMode::Native;
            let mut b = budget;
            match a.native_call(fh, &xs, &mut b) {
                Some(r) => r,
                None => interp_with(&mut a, fh, &xs, budget),
            }
        }
    };
    outcome(&a, &r)
}

/// One long-lived arena per tier (`tree_eq` registered in each), so a sweep compiles each
/// definition once per tier instead of building a fresh JIT module per case.
struct Tiers {
    arenas: Vec<(Tier, Arena)>,
}

impl Tiers {
    fn new(tiers: &[Tier]) -> Tiers {
        let arenas = tiers
            .iter()
            .map(|&t| {
                let mut a = match t {
                    Tier::NativeTierUp => {
                        let mut a = Arena::new_jit();
                        a.jit.tier_up_calls = 2;
                        a
                    }
                    _ => Arena::new(),
                };
                a.jit.mode = match t {
                    Tier::Interp => JitMode::Off,
                    Tier::Ir => JitMode::Ir,
                    _ => JitMode::Native,
                };
                let teq = parse(&mut a, TREE_EQ);
                a.tree_eq_id = teq;
                (t, a)
            })
            .collect();
        Tiers { arenas }
    }

    fn run(&mut self, k: usize, f: &str, args: &[String], budget: i64) -> String {
        let (tier, a) = &mut self.arenas[k];
        let fh = parse(a, f);
        let xs: Vec<u32> = args.iter().map(|s| parse(a, s)).collect();
        let r = match tier {
            Tier::Interp => interp_with(a, fh, &xs, budget),
            Tier::Ir => {
                a.jit_compile(fh);
                interp_with(a, fh, &xs, budget)
            }
            Tier::Native => {
                a.jit_compile_native(fh);
                interp_with(a, fh, &xs, budget)
            }
            Tier::NativeTierUp => {
                let _ = interp_with(a, fh, &xs, budget);
                interp_with(a, fh, &xs, budget)
            }
            Tier::NativeDirect => {
                let mut b = budget;
                match a.native_call(fh, &xs, &mut b) {
                    Some(r) => r,
                    None => interp_with(a, fh, &xs, budget),
                }
            }
        };
        outcome(a, &r)
    }

    /// Every tier agrees with the first (the interpreter); returns its outcome.
    fn check(&mut self, f: &str, args: &[String], budget: i64) -> String {
        let want = self.run(0, f, args, budget);
        for k in 1..self.arenas.len() {
            let got = self.run(k, f, args, budget);
            assert_eq!(got, want, "{:?} on f={f} args={args:?}", self.arenas[k].0);
        }
        want
    }
}

const ALL_TIERS: [Tier; 5] = [Tier::Interp, Tier::Ir, Tier::Native, Tier::NativeTierUp, Tier::NativeDirect];

/// Every tier agrees with the interpreter on `f args…` (fresh arenas); returns its outcome.
fn check_tiers(f: &str, args: &[String], teq: bool) -> String {
    let want = run_tier(Tier::Interp, f, args, BUDGET, teq);
    for tier in [Tier::Ir, Tier::Native, Tier::NativeTierUp, Tier::NativeDirect] {
        let got = run_tier(tier, f, args, BUDGET, teq);
        assert_eq!(got, want, "{tier:?} on f={f} args={args:?}");
    }
    want
}

#[test]
fn native_matches_interp_on_fixtures() {
    let mut t = Tiers::new(&ALL_TIERS);
    let mut check_tiers = |f: &str, args: &[String], _teq: bool| t.check(f, args, BUDGET);
    let n = |k: u32| nat_str(k);
    let pair = |x: &str, y: &str| format!("2{x}{y}");
    let mut vals: Vec<String> = (0..5).map(n).collect();
    let mut rng = Rng(11);
    for _ in 0..6 {
        vals.push(String::from_utf8(rng.tree_vec(7)).unwrap());
    }
    for x in &vals {
        for f in [I, FST, SND, PRED, IS_ZERO, NOT] {
            check_tiers(f, std::slice::from_ref(x), false);
        }
        check_tiers(B, &[NOT.into(), NOT.into(), x.clone()], false);
        check_tiers(S, &[FST.into(), SND.into(), pair(x, &n(3))], false);
        check_tiers(SELECT, &[n(2), n(3), x.clone()], false);
        check_tiers(COND, &[x.clone(), n(1), n(4)], false);
        check_tiers(EQ_TEST, std::slice::from_ref(x), true);
    }
    for x in 0..7 {
        assert_eq!(check_tiers(DBL, &[n(x)], false), n(2 * x));
        for y in [0, 2, 5] {
            assert_eq!(check_tiers(ADD_FAST, &[n(x), n(y)], false), n(x + y));
            assert_eq!(check_tiers(SAT_SUB, &[n(x), n(y)], false), n(x.saturating_sub(y)));
        }
    }
    let fib = [0, 1, 1, 2, 3, 5, 8, 13, 21, 34];
    for (k, &want) in fib.iter().enumerate() {
        assert_eq!(check_tiers(FIB, &[n(k as u32)], false), n(want));
    }
    check_tiers(RUN5, &[n(7), n(1), n(2), n(3), n(4)], false);
    check_tiers(RUN5, &[n(0), n(3), n(0), n(9), n(1)], false);
    for f in ["0", "100", "10", "2100"] {
        for k in [FST, I] {
            check_tiers(STEP7, &[n(1), n(2), n(3), f.into(), n(4), "0".into(), k.into()], false);
        }
    }
}

#[test]
fn native_k_discard_skips_diverging_branch() {
    let mut a = Arena::new();
    let omega = parse(&mut a, OMEGA);
    let i = parse(&mut a, I);
    let k_omega = a.fork(LEAF_ID, omega);
    let s_ko = a.stem(k_omega);
    let s_ko_ko = a.fork(s_ko, k_omega);
    let si = a.stem(i);
    let fh = a.fork(si, s_ko_ko);
    let f = show(&a, fh);
    for w in 0..4 {
        let kw = format!("20{}", nat_str(w));
        assert_eq!(check_tiers(&f, &[kw], false), nat_str(w));
    }
    for x in ["0", "10", "110"] {
        assert_eq!(run_tier(Tier::Native, &f, &[x.into()], 200_000, false), "<err>");
        assert_eq!(run_tier(Tier::NativeDirect, &f, &[x.into()], 200_000, false), "<err>");
    }
}

/// `fix({self, x} => self(x))`, built from fixpoint.rs's shape with `F = I`.
fn spin(a: &mut Arena) -> u32 {
    let w = parse(a, std::str::from_utf8(crate::ir::fixpoint::W_OMEGA).unwrap());
    let h = parse(a, std::str::from_utf8(crate::ir::fixpoint::H_WAIT).unwrap());
    let i = parse(a, I);
    let kf = a.fork(LEAF_ID, i);
    let skf = a.stem(kf);
    let g = a.fork(skf, h);
    let lg = a.fork(LEAF_ID, g);
    let sw = a.stem(w);
    a.fork(sw, lg)
}

#[test]
fn native_loops_halt_with_loop() {
    // ω ω: a tail call to itself, caught by the tail-fuel probe
    let mut a = Arena::new();
    a.jit.mode = JitMode::Native;
    let w = parse(&mut a, OMEGA);
    assert!(a.jit_compile_native(w));
    let mut b = 50_000_000i64;
    assert!(matches!(a.reduce(w, w, &mut b), Err(Halt::Loop)), "ω ω loops");
    // spin x: a TailSelfLoop on identical arguments, caught by Brent's checkpoint
    let s = spin(&mut a);
    assert!(a.jit_compile_native(s));
    let c = a.jit.code.get(&s).unwrap().clone();
    let one = nat(&mut a, 1);
    let mut b = 1_000_000i64;
    let r = a.native_call(s, &[one], &mut b).unwrap();
    assert!(matches!(r, Err(Halt::Loop)), "spin loops natively: {}", c.entry);
    assert!(b > 900_000, "caught within a few iterations ({} left)", b);
    let mut b = 1_000_000i64;
    assert!(matches!(a.reduce(s, one, &mut b), Err(Halt::Loop)));
    let mut o = Arena::new();
    let so = spin(&mut o);
    let one_o = nat(&mut o, 1);
    let mut b = 1_000_000i64;
    assert!(matches!(o.reduce(so, one_o, &mut b), Err(Halt::Loop)), "the interpreter agrees");
    // two-argument swap loop and a growing loop through the saturated function
    let swap = parse(&mut a, SWAP_LOOP);
    let grow = parse(&mut a, GROW_LOOP);
    let (x, y) = (nat(&mut a, 1), nat(&mut a, 2));
    let mut b = 1_000_000i64;
    assert!(matches!(a.native_call(swap, &[x, y], &mut b), Some(Err(Halt::Loop))));
    let mut b = 10_000i64;
    assert!(matches!(a.native_call(grow, &[x], &mut b), Some(Err(Halt::Budget))));
}

#[test]
fn native_deep_recursion_spills_to_the_interpreter() {
    let n = 2000;
    for tier in [Tier::Native, Tier::NativeDirect, Tier::NativeTierUp] {
        assert_eq!(run_tier(tier, DBL, &[nat_str(n)], BUDGET, false), nat_str(2 * n), "{tier:?}");
    }
    let mut a = Arena::new();
    a.jit.mode = JitMode::Native;
    let dbl = parse(&mut a, DBL);
    let x = nat(&mut a, n);
    assert!(a.jit_compile_native(dbl));
    let r = interp(&mut a, dbl, &[x]).ok().unwrap();
    assert_eq!(show(&a, r), nat_str(2 * n));
    assert_eq!((a.jit.native_depth, a.jit.depth), (0, 0), "depth counters unwind");
}

#[test]
fn native_pic_reoptimizes_and_deopts() {
    let n = |a: &mut Arena, k: u32| nat(a, k);
    let mut a = Arena::new();
    a.jit.mode = JitMode::Native;
    let mut o = Arena::new();
    let build = |a: &mut Arena| {
        let fst = parse(a, FST);
        let snd = parse(a, SND);
        let sf = a.stem(fst);
        let h = a.fork(sf, snd); // h p = (fst p)(snd p)
        (h, parse(a, DBL), parse(a, PRED))
    };
    let (h, dbl, pred) = build(&mut a);
    let (ho, dblo, predo) = build(&mut o);
    assert!(a.jit_compile_native(h));
    let call = |cb: u32, cbo: u32, k: u32, a: &mut Arena, o: &mut Arena| {
        let (x, xo) = (n(a, k), n(o, k));
        let (p, po) = (a.fork(cb, x), o.fork(cbo, xo));
        let got = interp(a, h, &[p]).ok().unwrap();
        let want = interp(o, ho, &[po]).ok().unwrap();
        assert_eq!(show(a, got), show(o, want), "callback result for {k}");
    };
    for k in 0..crate::jit::REOPT_AT + 50 {
        call(dbl, dblo, k % 23, &mut a, &mut o);
    }
    let c = a.jit.code.get(&h).unwrap().clone();
    assert!(a.jit.stats.reoptimized >= 1, "monomorphic callback re-optimizes: {} stats {:?}", c.entry, a.jit.stats);
    assert!(a.jit.stats.pic_hits > 0);
    let slot = a.jit.slots[h as usize & (a.jit.slots.len() - 1)];
    assert_eq!((slot.handle, slot.tier), (h, 2), "the slot runs tier-2 code");
    // a different callback misses the guard and takes the generic path
    for k in 0..50 {
        call(pred, predo, k % 9, &mut a, &mut o);
        call(dbl, dblo, k % 9, &mut a, &mut o);
    }
}

#[test]
fn native_code_never_changes_reflection() {
    let mut a = Arena::new();
    a.jit.mode = JitMode::Native;
    let teq = parse(&mut a, TREE_EQ);
    a.tree_eq_id = teq;
    let fst = parse(&mut a, FST);
    let snd = parse(&mut a, SND);
    let fib = parse(&mut a, FIB);
    let mut o = Arena::new();
    let teq_o = parse(&mut o, TREE_EQ);
    o.tree_eq_id = teq_o;
    let (fst_o, snd_o, fib_o) = (parse(&mut o, FST), parse(&mut o, SND), parse(&mut o, FIB));
    assert!(a.jit_compile_native(fib));
    for k in 0..10 {
        let x = nat(&mut a, k);
        interp(&mut a, fib, &[x]).ok().unwrap();
    }
    assert!(a.jit.stats.entries > 0, "native code ran");
    for (g, go) in [(fst, fst_o), (snd, snd_o)] {
        let r = interp(&mut a, g, &[fib]).ok().unwrap();
        let ro = interp(&mut o, go, &[fib_o]).ok().unwrap();
        assert_eq!(show(&a, r), show(&o, ro), "triage sees the same tree");
    }
    assert_eq!(interp(&mut a, teq, &[fib, fib]).ok(), Some(a.tt));
    let other = parse(&mut a, SAT_SUB);
    assert_eq!(interp(&mut a, teq, &[fib, other]).ok(), Some(a.ff));
    let mut b = 1_000_000i64;
    let mut out = Vec::new();
    a.dump_emit(fib, &mut out, &mut b).ok().unwrap();
    assert_eq!(out, FIB.as_bytes(), "dump_emit is the original tree");
}

#[test]
fn native_end_scope_drops_code_and_handles_are_reused() {
    let mut a = Arena::new();
    a.jit.mode = JitMode::Native;
    // scope 1: f1 = dbl, compiled into the scoped module
    a.begin_scope();
    let f1 = parse(&mut a, DBL);
    assert!(a.jit_compile_native(f1));
    let x = nat(&mut a, 5);
    let r = interp(&mut a, f1, &[x]).ok().unwrap();
    assert_eq!(show(&a, r), nat_str(10));
    assert!(a.jit.native.has_scoped_module() && a.jit.native.live_scoped() > 0);
    a.end_scope(&[]);
    assert!(!a.jit.native.has_scoped_module(), "the scoped module is freed");
    assert!(a.jit.native_entry(f1).is_none(), "no slot points at freed code");
    // scope 2: f2 = S (K I) fst = fst, built so that it lands on f1's id
    a.begin_scope();
    let i = parse(&mut a, I);
    let fst = parse(&mut a, FST);
    let ki = a.fork(LEAF_ID, i);
    let c = a.stem(ki);
    let mut pad = LEAF_ID;
    while a.node_count() < f1 {
        pad = a.stem(pad);
    }
    assert_eq!(a.node_count(), f1, "the next node takes f1's id");
    let f2 = a.fork(c, fst);
    assert_eq!(f2, f1, "f2 reuses the freed id");
    let (p, q) = (nat(&mut a, 3), nat(&mut a, 5));
    let pair = a.fork(p, q);
    assert!(a.jit_compile_native(f2));
    for _ in 0..3 {
        assert_eq!(interp(&mut a, f2, &[pair]).ok(), Some(p), "f2's own code runs, not f1's");
    }
    a.end_scope(&[]);
}

#[test]
fn random_trees_native_like_interp() {
    let mut rng = Rng(0xD1B5_4A32_D192_ED03);
    let mut t = Tiers::new(&[Tier::Interp, Tier::Native, Tier::NativeDirect]);
    let mut compared = 0;
    for _ in 0..1500 {
        let f = String::from_utf8(rng.tree_vec(16)).unwrap();
        let xs: Vec<String> = (0..1 + rng.below(3)).map(|_| String::from_utf8(rng.tree_vec(8)).unwrap()).collect();
        if t.run(0, &f, &xs, 200_000) == "<err>" {
            continue;
        }
        t.check(&f, &xs, 5_000_000);
        compared += 1;
    }
    let compiled = t.arenas[1].1.jit.stats.native_compiled;
    assert!(compared >= 500 && compiled >= 300, "compared {compared}, compiled {compiled}");
    println!("native random trees: compiled {compiled}, compared {compared}");
}

// Two compiled handles 1024 apart share a slot in the starting table: it doubles, and each
// handle's dispatch (from the interpreter and from compiled callers) reaches its own code.
#[test]
fn native_slot_collisions_grow_the_table() {
    let mut a = Arena::new();
    a.jit.mode = JitMode::Native;
    let dbl = parse(&mut a, DBL);
    assert!(a.jit_compile_native(dbl));
    let before = a.jit.slots.len();
    let (fst, i) = (parse(&mut a, FST), parse(&mut a, I));
    let ki = a.fork(LEAF_ID, i);
    let c = a.stem(ki);
    let mut pad = LEAF_ID;
    while a.node_count() % before as u32 != dbl % before as u32 {
        pad = a.stem(pad);
    }
    let g = a.fork(c, fst); // g = S (K I) fst = fst, on dbl's slot
    assert_eq!(g as usize % before, dbl as usize % before);
    assert!(a.jit_compile_native(g));
    assert!(a.jit.slots.len() > before, "the table grew");
    assert!(a.jit.native_entry(dbl).is_some() && a.jit.native_entry(g).is_some());
    let (p, q) = (nat(&mut a, 4), nat(&mut a, 6));
    let pair = a.fork(p, q);
    assert_eq!(interp(&mut a, g, &[pair]).ok(), Some(p));
    let r = interp(&mut a, dbl, &[q]).ok().unwrap();
    assert_eq!(show(&a, r), nat_str(12));
}

// The interpreter applies one argument at a time; the partial each native entry returns is
// remembered, so the last argument runs the saturated function (and its loop) natively.
#[test]
fn native_curried_calls_reach_the_saturated_loop() {
    let mut a = Arena::new();
    a.jit.mode = JitMode::Native;
    let sat = parse(&mut a, SAT_SUB);
    let run5 = parse(&mut a, RUN5);
    assert!(a.jit_compile_native(sat) && a.jit_compile_native(run5));
    let (x, y) = (nat(&mut a, 40), nat(&mut a, 15));
    let r = interp(&mut a, sat, &[x, y]).ok().unwrap();
    assert_eq!(show(&a, r), nat_str(25));
    assert!(a.jit.stats.self_loops >= 15, "the subtraction looped natively: {:?}", a.jit.stats);
    let loops = a.jit.stats.self_loops;
    let args: Vec<u32> = [30, 1, 2, 3, 4].iter().map(|&n| nat(&mut a, n)).collect();
    let got = interp(&mut a, run5, &args).ok().unwrap();
    let mut o = Arena::new();
    let run5o = parse(&mut o, RUN5);
    let argso: Vec<u32> = [30, 1, 2, 3, 4].iter().map(|&n| nat(&mut o, n)).collect();
    let want = interp(&mut o, run5o, &argso).ok().unwrap();
    assert_eq!(show(&a, got), show(&o, want));
    assert!(a.jit.stats.self_loops >= loops + 30, "five curried arguments reach the loop: {:?}", a.jit.stats);
}

#[test]
fn continuation_gets_an_extended_arity() {
    // `cont_go` hoists its tests, so its pure partial stops at two arguments; the arguments
    // after that are absorbed by an extended entry
    let mut a = Arena::new();
    let h = parse(&mut a, CONT_GO);
    let c = a.jit_compile(h).unwrap();
    assert!(c.sig.ext > c.arity(), "arity {} ext {}", c.arity(), c.sig.ext);
    assert_eq!(c.ext.as_ref().expect("an extended entry").arity, c.sig.ext);
    let mut t = Tiers::new(&ALL_TIERS);
    for fuel in [0, 1, 4] {
        for m0 in ["0".to_string(), nat_str(2)] {
            for k in [I, FST] {
                t.check(CONT_GO, &[nat_str(1), nat_str(fuel), nat_str(3), m0.clone(), k.into()], BUDGET);
            }
        }
    }
}

#[test]
fn k_discard_fuses_only_values() {
    // `cont_k(s, …)` is `K m` on a leaf `s`: an extension would take the continuation it
    // discards, so there is none, and `kcall` only runs `spin(x)` when `s` is not a leaf
    let mut a = Arena::new();
    let ck = parse(&mut a, CONT_K);
    assert_eq!(a.jit_compile(ck).unwrap().sig.ext, 0);
    let mut t = Tiers::new(&ALL_TIERS);
    assert_ne!(t.check(KCALL, &["0".into()], BUDGET), "<err>", "a leaf s discards spin(x)");
    assert_eq!(t.check(KCALL, &[nat_str(2)], 1_000_000), "<err>", "otherwise spin(x) runs");
}

#[test]
fn cache2_serves_two_argument_calls_and_scopes_prune_it() {
    use crate::memo::Cache2;
    let mut m = Cache2::default();
    m.put(5, 6, 7, 8);
    assert_eq!(m.get(5, 6, 7), Some(8));
    assert_eq!(m.get(5, 7, 6), None);
    m.retain(|id| id != 6);
    assert_eq!(m.get(5, 6, 7), None, "a fact about a freed id goes");
    m.put(5, 6, 7, 8);
    m.clear();
    assert_eq!(m.get(5, 6, 7), None);
    // native code probes it inline on entry and writes it on return
    let mut a = Arena::new();
    a.jit.mode = JitMode::Native;
    let f = parse(&mut a, SAT_SUB);
    let c = a.jit_compile(f).unwrap();
    let mut sat = (**c.sat.as_ref().expect("a saturated entry")).clone();
    sat.use_memo = true;
    let c = crate::ir::Compiled { sat: Some(std::rc::Rc::new(sat)), entry: c.entry.clone(), ext: c.ext.clone(), sig: c.sig.clone(), deps: c.deps.clone(), ..*c };
    a.native_install(&c, 1).unwrap();
    let call = |a: &mut Arena, x: u32, y: u32| a.native_call(f, &[x, y], &mut BUDGET.clone()).and_then(|r| r.ok());
    let (x, y, three, nine) = (nat(&mut a, 5), nat(&mut a, 2), nat(&mut a, 3), nat(&mut a, 9));
    assert_eq!(call(&mut a, x, y), Some(three));
    assert_eq!(a.jit.memo2.as_ref().expect("allocated").get(f, x, y), Some(three), "the loop's return wrote it under the original arguments");
    a.jit.memo2.as_mut().unwrap().put(f, x, y, nine);
    assert_eq!(call(&mut a, x, y), Some(nine), "a planted fact is served without running the body");
    a.begin_scope();
    let (p, q) = (nat(&mut a, 12), nat(&mut a, 11));
    let r = call(&mut a, p, q);
    assert_eq!(r, Some(nat(&mut a, 1)));
    assert!(a.jit.memo2.as_ref().unwrap().get(f, p, q).is_some());
    a.end_scope(&[f]);
    assert_eq!(a.jit.memo2.as_ref().unwrap().get(f, p, q), None, "end_scope drops facts about freed ids");
    assert_eq!(a.jit.memo2.as_ref().unwrap().get(f, x, y), Some(nine), "and keeps the rest");
}

#[test]
fn dynamic_calls_on_every_head_shape() {
    // `B I g x = g x` with `g` unknown to the code: a leaf, stem, K, `tree_eq`, a compiled
    // function and a partial application, each through the fast path and the fallback
    let mut a = Arena::new();
    let sat_sub = parse(&mut a, SAT_SUB);
    let three = nat(&mut a, 3);
    let partial = a.reduce(sat_sub, three, &mut BUDGET.clone()).ok().unwrap();
    let partial = show(&a, partial);
    let mut t = Tiers::new(&ALL_TIERS);
    for g in ["0", "10", "200", TREE_EQ, NOT, PRED, SAT_SUB, &partial] {
        for x in ["0".to_string(), nat_str(2), nat_str(5)] {
            for _ in 0..3 {
                t.check(B, &[I.into(), g.into(), x.clone()], BUDGET);
            }
        }
    }
}

#[test]
fn lifts_stay_under_the_statement_cap() {
    use crate::ir::lift::MAX_STMTS;
    // `not` composed 300 times: unrolled, far more statements than the cap
    let mut a = Arena::new();
    let (b, not, i) = (parse(&mut a, B), parse(&mut a, NOT), parse(&mut a, I));
    let bn = a.reduce(b, not, &mut BUDGET.clone()).ok().unwrap();
    let mut chain = i;
    for _ in 0..300 {
        chain = a.reduce(bn, chain, &mut BUDGET.clone()).ok().unwrap();
    }
    let chain_s = show(&a, chain);
    let mut fixtures = vec![chain_s.as_str(), CONT_GO, CONT_K, KCALL, FIB, STEP7, RUN5, SAT_SUB];
    fixtures.extend([ADD_FAST, DBL, EQ_TEST]);
    for f in fixtures {
        let mut a = Arena::new();
        let h = parse(&mut a, f);
        if let Some(c) = a.jit_compile(h) {
            for g in [Some(&c.entry), c.sat.as_ref(), c.ext.as_ref()].into_iter().flatten() {
                assert!(g.stmt_count() <= MAX_STMTS, "{} statements", g.stmt_count());
            }
        }
    }
    let mut t = Tiers::new(&ALL_TIERS);
    assert_eq!(t.check(&chain_s, &["0".into()], BUDGET), "0");
    assert_eq!(t.check(&chain_s, &["10".into()], BUDGET), "10");
}

#[test]
fn closure_returning_if_loops() {
    // `cont_go`'s `if` picks one of two continuation closures and applies it to the rest:
    // the arms carry on with their closure instead of joining on it, so the self-call
    // stays a tail position and becomes a loop
    let mut a = Arena::new();
    let h = parse(&mut a, CONT_GO);
    let c = a.jit_compile(h).unwrap();
    assert_eq!(c.sig.ext, 5);
    let ext = c.ext.as_ref().unwrap();
    assert!(ext.stats.tail_self_loops >= 1, "{ext}");
    let mut t = Tiers::new(&ALL_TIERS);
    for fuel in [0, 3, 50] {
        t.check(CONT_GO, &[nat_str(1), nat_str(fuel), nat_str(3), nat_str(2), I.into()], BUDGET);
    }
}
