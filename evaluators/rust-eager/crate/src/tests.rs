//! Worked-example reduction tests (tc-net.typ §Worked Example) — exercise the eager
//! reducer, the M1 lazy core, the ternary codec, and eager↔lazy confluence.

use crate::arena::{Arena, Halt, LEAF_ID};

// false = △ = L;  true = △△ = S(L)
// not = △ (△ (△△) (△△△)) △ = F(F(S(L), F(L,L)), L)
fn build_not(a: &mut Arena) -> u32 {
    let l = LEAF_ID;
    let sl = a.stem(l); // S(L) = true
    let fll = a.fork(l, l); // F(L,L)
    let inner = a.fork(sl, fll); // F(S(L), F(L,L))
    a.fork(inner, l) // F(.., L) = not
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
    let t = a.stem(LEAF_ID); // true
    let mut budget = 1_000_000i64;
    let r = a.reduce(not, t, &mut budget).ok().unwrap();
    assert_eq!(r, LEAF_ID, "not true = false");
}

// Same examples through the LAZY core (susp, then nf forces).
#[test]
fn lazy_not_false_is_true() {
    let mut a = Arena::new();
    let not = build_not(&mut a);
    let app = a.susp(not, LEAF_ID); // apply(not, false), suspended
    let mut budget = 1_000_000i64;
    let r = a.nf(app, &mut budget).ok().unwrap();
    let expect_true = a.stem(LEAF_ID);
    assert_eq!(r, expect_true);
}

#[test]
fn lazy_not_true_is_false() {
    let mut a = Arena::new();
    let not = build_not(&mut a);
    let t = a.stem(LEAF_ID);
    let app = a.susp(not, t);
    let mut budget = 1_000_000i64;
    let r = a.nf(app, &mut budget).ok().unwrap();
    assert_eq!(r, LEAF_ID);
}

// K x y = x ;  K = △△ = S(L)
#[test]
fn lazy_k_discards_second() {
    let mut a = Arena::new();
    let kk = a.stem(LEAF_ID); // K = △△
    let x = a.fork(LEAF_ID, LEAF_ID); // some value
    let y = a.stem(LEAF_ID);
    let kx = a.susp(kk, x); // K x
    let kxy = a.susp(kx, y); // (K x) y → x
    let mut budget = 1_000_000i64;
    let r = a.nf(kxy, &mut budget).ok().unwrap();
    let xnf = a.nf(x, &mut budget).ok().unwrap();
    assert_eq!(r, xnf, "K x y = x");
}

#[test]
fn ternary_roundtrip() {
    let mut a = Arena::new();
    let s = b"210200"; // F(S(L), F(L,L))
    let mut i = 0usize;
    let h = a.parse(s, &mut i);
    assert_eq!(i, s.len());
    let mut out = Vec::new();
    a.encode(h, &mut out);
    assert_eq!(&out, s);
}

// Scoped reclamation (Session.beginScope/endScope): keep-nothing fully rolls back; a kept
// survivor and its reachable subtree are preserved (ids stable) while interior+trailing
// garbage is reclaimed; hash-consing stays consistent (re-mint hits the survivor); freed
// slots are reused; and reduction over a survivor still works.
#[test]
fn scoped_reclamation() {
    let mut a = Arena::new();
    let k = a.stem(LEAF_ID); // K = S(L) — permanent base
    let base = a.node_count();

    // (1) keep-nothing → full rollback to the scope base.
    a.begin_scope();
    let t1 = a.stem(k);
    let t2 = a.fork(t1, k);
    let _ = a.fork(t2, t1);
    assert!(a.node_count() > base);
    a.end_scope(&[]);
    assert_eq!(a.node_count(), base, "keep-nothing rolls fully back to base");

    // (2) keep a survivor with a subtree; disconnected interior garbage + trailing garbage.
    a.begin_scope();
    let g1 = a.stem(k); // interior garbage (disconnected from the survivor)
    let _g2 = a.fork(g1, g1); // interior garbage
    let s0 = a.fork(k, LEAF_ID); // survivor's dep
    let s = a.stem(s0); // SURVIVOR root (reaches only s0, k, leaf — not g1/g2)
    let mut junk = a.fork(s, g1);
    for _ in 0..10 {
        junk = a.fork(junk, k); // trailing garbage (highest ids)
    }
    let top_before = a.node_count();
    assert!(top_before > base);
    a.end_scope(&[s]);

    // trailing garbage truncated; survivor + base intact via hash-cons re-mint.
    assert!(a.node_count() < top_before, "trailing garbage truncated");
    assert_eq!(a.fork(k, LEAF_ID), s0, "survivor dep re-mints to its id");
    assert_eq!(a.stem(s0), s, "survivor re-mints to its id");
    assert_eq!(a.stem(LEAF_ID), k, "permanent base intact");

    // freed interior slots are reused: a novel node does not grow the arena.
    let nc = a.node_count();
    let _fresh = a.fork(s, s); // novel — must reuse a freed hole (g1/g2's slot)
    assert_eq!(a.node_count(), nc, "novel alloc reused a freed slot (no growth)");

    // reduction over a survivor still works: I s = s (I rebuilt from base nodes).
    let ll = a.fork(LEAF_ID, LEAF_ID);
    let i = a.fork(ll, LEAF_ID); // I = F(F(L,L), L) — re-mints to the base I
    let mut b = 1_000_000i64;
    assert_eq!(a.reduce(i, s, &mut b).ok().unwrap(), s, "I s = s over a survivor");
}

// Reused interior holes allocated during a LATER scope must also be reclaimed when that
// scope closes (previously `top <= base` returned early, leaking every reused node).
#[test]
fn scoped_reclamation_reclaims_reused_holes() {
    let mut a = Arena::new();
    let k = a.stem(LEAF_ID);

    // Scope 1: allocate interior garbage + a high-id survivor so interior holes populate `free_list`.
    a.begin_scope();
    let mut g = k;
    for _ in 0..8 {
        g = a.stem(g);
    }
    let survivor = a.fork(k, LEAF_ID);
    let _ = g;
    a.end_scope(&[survivor]);
    let holes_after_1 = a.free_count();
    let nodes_after_1 = a.node_count();
    assert!(holes_after_1 >= 8, "scope 1 produced reusable interior holes");

    // Scope 2: allocate inside those reused holes (no new push), then drop all of them.
    a.begin_scope();
    let r1 = a.fork(survivor, k);
    let r2 = a.fork(r1, survivor);
    let _r3 = a.stem(r2);
    assert_eq!(a.node_count(), nodes_after_1, "scope 2 reused existing holes");
    assert!(a.free_count() < holes_after_1);
    a.end_scope(&[survivor]);
    assert_eq!(a.free_count(), holes_after_1, "all dead reused holes returned to free_list");

    // Scope 3 (nested): outer keeps a reused node, inner drops another reused node.
    a.begin_scope();
    let kept_outer = a.fork(survivor, survivor);
    a.begin_scope();
    let _drop_inner = a.stem(kept_outer);
    a.end_scope(&[survivor, kept_outer]);
    assert_eq!(a.free_count(), holes_after_1 - 1, "inner dead hole reclaimed; outer kept");
    a.end_scope(&[survivor, kept_outer]);
    assert_eq!(a.free_count(), holes_after_1 - 1, "outer kept reused survivor intact");
    assert_eq!(a.fork(survivor, survivor), kept_outer, "re-mint hits surviving reused id");
}

#[test]
fn costed_memo_filters_below_min_cost() {
    let mut a = Arena::new();
    a.memo.record_costs(100);
    let not = build_not(&mut a);
    let mut budget = 1_000_000i64;
    let r = a.reduce(not, LEAF_ID, &mut budget).ok().unwrap();
    assert!(a.interactions > 0 && a.interactions < 100);
    assert_eq!(a.memo.iter().count(), 0, "cheap fact omitted from durable map");
    let before = a.interactions;
    assert_eq!(a.reduce(not, LEAF_ID, &mut budget).ok().unwrap(), r);
    assert_eq!(a.interactions, before, "cheap fact still hits bounded fast cache");
}

// Eager and lazy must agree on NF (confluence).
#[test]
fn eager_lazy_agree() {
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

// Cold-equivalent accounting is EXACT for persisted facts: a warm run charges a hit
// fact's cold cost only when no ANCESTOR is also hit (the ancestor's inclusive cost
// already covers its fresh subtree), so `interactions + predicted_cold_add` equals the
// cold `interactions` with no double-count — including for a nested fact later applied
// on its own (the residual the parentless scheme over-counted).
#[test]
fn snapshot_cold_equivalent_steps() {
    let path = std::env::temp_dir().join(format!("rust-eager-cold-equiv-{}.bin", std::process::id()));
    let path = path.to_str().unwrap().to_string();
    let stamp = b"test";
    // cold: `S not not false` = (not false)(not false); `not false` is a nested fact,
    // computed fresh once inside the outer S fact, then live-hit.
    let mut a = Arena::new();
    a.memo.record_costs(0);
    let not = build_not(&mut a);
    let s_not_not = {
        let sn = a.stem(not);
        a.fork(sn, not)
    };
    let mut budget = 1_000_000i64;
    let r_cold = a.reduce(s_not_not, LEAF_ID, &mut budget).ok().unwrap();
    let cold = a.interactions;
    // the cold cost of `not false` on its own (strictly less than the whole)
    let mut a2 = Arena::new();
    let not2 = build_not(&mut a2);
    let mut budget2 = 1_000_000i64;
    a2.reduce(not2, LEAF_ID, &mut budget2).ok().unwrap();
    let cold_not_false = a2.interactions;
    assert!(cold > cold_not_false && cold_not_false > 0);
    a.save_snapshot(&path, stamp, 0).expect("save"); // min_cost 0: persist even the tiny facts
    // warm: the whole apply is one frozen hit.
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
    assert_eq!(b.first_hits, 1, "one distinct frozen fact hit (the outer fact short-circuits)");
    assert_eq!(b.interactions + b.predicted_cold_add(), cold, "cold-equivalent = cold steps");
    // a repeat hit adds nothing
    let mut budget4 = 1_000_000i64;
    b.reduce(s_b, LEAF_ID, &mut budget4).ok().unwrap();
    assert_eq!(b.interactions + b.predicted_cold_add(), cold);
    // the former residual: applying the NESTED fact on its own now hits it, but it is
    // dominated by the already-hit outer fact (its ancestor), so it is NOT re-charged.
    let mut budget5 = 1_000_000i64;
    b.reduce(not_b, LEAF_ID, &mut budget5).ok().unwrap();
    assert_eq!(
        b.interactions + b.predicted_cold_add(),
        cold,
        "nested fact dominated by its hit ancestor -> no double-count"
    );
    // and if instead ONLY the nested fact is hit (fresh session), it is charged its own cost.
    let mut c = Arena::new();
    c.load_snapshot(&path, stamp).expect("load");
    let not_c = build_not(&mut c);
    let mut budget6 = 1_000_000i64;
    c.reduce(not_c, LEAF_ID, &mut budget6).ok().unwrap();
    assert_eq!(c.interactions + c.predicted_cold_add(), cold_not_false, "lone nested hit charges its own cold cost");
    let _ = std::fs::remove_file(&path);
}

// The native stepper (machine.rs) on a hand-built machine state: `m_start not false`
// advanced ten steps is Done true; a zero count and a Done state return the same handle.
fn nat(a: &mut Arena, n: u32) -> u32 {
    let mut r = LEAF_ID;
    for _ in 0..n {
        r = a.fork(LEAF_ID, r);
    }
    r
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
    assert_eq!(a.step_machine(state, k0, &mut budget).ok().unwrap(), Some(state), "zero steps: the same state");
    let k10 = nat(&mut a, 10);
    let r = a.step_machine(state, k10, &mut budget).ok().unwrap().unwrap();
    let expect_true = a.stem(LEAF_ID);
    let expected = a.fork(done, expect_true);
    assert_eq!(r, expected, "not false = true, as a Done state");
    assert_eq!(a.step_machine(r, k10, &mut budget).ok().unwrap(), Some(r), "a Done state is returned as is");
    assert_eq!(a.step_machine(LEAF_ID, k10, &mut budget).ok().unwrap(), None, "not a machine state: declined");
}

// ω ω = (S I I)(S I I) → (S I I)(S I I): the application re-enters itself, so eager reduce
// reports a loop at once instead of running the budget (or memory) out.
#[test]
fn eager_self_application_reports_loop() {
    let mut a = Arena::new();
    let l = LEAF_ID;
    let kl = a.fork(l, l);
    let i = a.fork(kl, l); // I = △ (△ △ △) △
    let si = a.stem(i);
    let w = a.fork(si, i); // S I I
    let mut budget = 1_000_000i64;
    assert!(matches!(a.reduce(w, w, &mut budget), Err(Halt::Loop)));
    assert!(budget > 999_000, "caught within a few steps");
}
