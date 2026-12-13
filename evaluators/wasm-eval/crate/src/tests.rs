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
    a.memo.record_costs();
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

// ── Wasm-0/1: word trees, the graded interpreter, the JIT and the .wasm emitter ──

use crate::wasm::jit::WasmJit;
use crate::wasm::lower::lower;
use crate::wasm::{emit, grade, initial_memory, programs, BinOp, WFunc, WInstr, WInstr::*, WResult, WStatus};

/// Deterministic xorshift64 words for the randomized checks.
fn words(seed: u64, n: usize) -> Vec<u64> {
    let mut x = seed;
    (0..n)
        .map(|_| {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            x
        })
        .collect()
}

const EDGE: [u64; 13] = [0, 1, 2, 3, 7, 42, 63, 64, 65, u32::MAX as u64, 1 << 63, u64::MAX - 1, u64::MAX];

fn func(arity: u32, num_locals: u32, mem_words: u32, body: Vec<WInstr>) -> WFunc {
    WFunc { arity, num_locals, mem_words, body, is_tree: false }
}

/// Run `f` graded and natively; assert they agree on status, value and memory. Returns the
/// graded result.
fn both(jit: &mut WasmJit, f: &WFunc, args: &[u64], mem: &[u64]) -> WResult {
    let g = grade::run_graded(f, args, mem, u64::MAX);
    let id = jit.compile(f).unwrap_or_else(|e| panic!("compile {f:?}: {e}"));
    let mut m = initial_memory(f, mem);
    let (s, v) = jit.run(id, args, &mut m);
    assert_eq!(s, g.status, "status of {f:?} on {args:?}");
    if s == WStatus::Done {
        assert_eq!(v, g.value, "value of {f:?} on {args:?}");
    }
    assert_eq!(m, g.mem, "memory of {f:?} on {args:?}");
    g
}

fn jit() -> WasmJit {
    WasmJit::new().expect("host JIT")
}

#[test]
fn u64_tree_roundtrip() {
    let mut a = Arena::new();
    let mut vals = vec![0, 1, 2, 42, u32::MAX as u64, u64::MAX];
    vals.extend(words(0x9e37_79b9_7f4a_7c15, 500));
    for v in vals {
        let h = a.encode_u64(v);
        assert_eq!(a.decode_u64(h), Some(v), "round trip of {v}");
    }
}

#[test]
fn u64_tree_shape() {
    let mut a = Arena::new();
    let before = a.node_count();
    let z = a.encode_u64(0);
    assert!(a.node_count() - before <= 7, "u64(0) built {} nodes", a.node_count() - before);
    assert_eq!(a.encode_u64(0), z);
    // bit 0 is the leftmost leaf, bit 63 the rightmost; true = leaf, false = stem(leaf)
    let one = a.encode_u64(1);
    let mut h = one;
    for _ in 0..6 {
        h = match a.node(h) {
            crate::arena::Node::Fork(l, _) => l,
            _ => panic!("not a fork"),
        };
    }
    assert_eq!(h, LEAF_ID);
    let top = a.encode_u64(1 << 63);
    let mut h = top;
    for _ in 0..6 {
        h = match a.node(h) {
            crate::arena::Node::Fork(_, r) => r,
            _ => panic!("not a fork"),
        };
    }
    assert_eq!(h, LEAF_ID);
    // a tree that is not a word
    let bad = a.fork(LEAF_ID, LEAF_ID);
    assert_eq!(a.decode_u64(bad), None);
}

#[test]
fn func_tree_roundtrip() {
    let mut a = Arena::new();
    for (name, f) in programs::ALL {
        let f = f();
        let h = a.encode_func(&f);
        assert_eq!(a.decode_func(h).as_ref(), Some(&f), "{name}");
    }
    let f = programs::fib_iter();
    assert_eq!(crate::decode_ternary_func(crate::encode_ternary_func(&f).as_bytes()), Some(f));
}

#[test]
fn bin_ops_match_reference_and_jit() {
    let mut j = jit();
    let mut pairs: Vec<(u64, u64)> = EDGE.iter().flat_map(|&a| EDGE.iter().map(move |&b| (a, b))).collect();
    let r = words(7, 40);
    pairs.extend(r.chunks(2).map(|c| (c[0], c[1])));
    for op in BinOp::ALL {
        let from_args = func(2, 0, 0, vec![LGet(0), LGet(1), Bin(op)]);
        for &(x, y) in &pairs {
            if matches!(op, BinOp::FAdd | BinOp::FSub | BinOp::FMul | BinOp::FDiv | BinOp::FMin | BinOp::FMax)
                && (f64::from_bits(x).is_nan() || f64::from_bits(y).is_nan())
            {
                continue;
            }
            let g = both(&mut j, &from_args, &[x, y], &[]);
            match op.eval_checked(x, y) {
                Ok(v) => assert_eq!((g.status, g.value), (WStatus::Done, v), "{op:?} {x} {y}"),
                Err(st) => assert_eq!(g.status, st, "{op:?} {x} {y}"),
            }
            assert_eq!(g.ops, 3);
        }
        // constant operands (Cranelift may fold them)
        for &(x, y) in pairs.iter().take(20) {
            if matches!(op, BinOp::FAdd | BinOp::FSub | BinOp::FMul | BinOp::FDiv | BinOp::FMin | BinOp::FMax)
                && (f64::from_bits(x).is_nan() || f64::from_bits(y).is_nan())
            {
                continue;
            }
            let consts = func(0, 0, 0, vec![Const(x), Const(y), Bin(op)]);
            both(&mut j, &consts, &[], &[]);
        }
    }
}

#[test]
fn stack_and_local_faults() {
    let mut j = jit();
    let cases: Vec<(WFunc, WStatus)> = vec![
        (func(0, 0, 0, vec![]), WStatus::Underflow),
        (func(0, 0, 0, vec![Const(1), Bin(BinOp::Add)]), WStatus::Underflow),
        (func(0, 0, 0, vec![Drop]), WStatus::Underflow),
        (func(0, 0, 0, vec![Const(1), Drop]), WStatus::Underflow),
        (func(1, 0, 0, vec![LGet(1)]), WStatus::BadLocal),
        (func(1, 0, 0, vec![Const(4), LSet(9)]), WStatus::BadLocal),
        (func(1, 0, 0, vec![LSet(0)]), WStatus::Underflow),
        (func(0, 1, 0, vec![Const(4), LTee(0), LGet(0), Bin(BinOp::Mul)]), WStatus::Done),
        (func(0, 0, 0, vec![Ret]), WStatus::Underflow),
        (func(0, 0, 0, vec![Trap]), WStatus::Trap),
        (func(0, 0, 0, vec![Const(1), If(vec![], vec![])]), WStatus::Underflow),
        (func(0, 0, 0, vec![BrIf(0)]), WStatus::Underflow),
    ];
    for (f, want) in cases {
        let g = both(&mut j, &f, &[], &[]);
        assert_eq!(g.status, want, "{f:?}");
        if want != WStatus::Done {
            assert_eq!(g.value, 0);
        }
    }
}

#[test]
fn control_flow() {
    let mut j = jit();
    let run = |j: &mut WasmJit, body: Vec<WInstr>| both(j, &func(1, 1, 0, body), &[5], &[]);
    // Br leaves the block; the rest of the block is dead
    let g = run(&mut j, vec![Block(vec![Const(7), Br(0), Const(9)])]);
    assert_eq!((g.status, g.value, g.ops), (WStatus::Done, 7, 3));
    // Br past every label returns the top of the stack, however far past
    let g = run(&mut j, vec![Block(vec![Const(5), Br(1)]), Const(1)]);
    assert_eq!((g.status, g.value), (WStatus::Done, 5));
    let g = run(&mut j, vec![Block(vec![Const(5), Br(7)]), Const(1)]);
    assert_eq!((g.status, g.value, g.ops), (WStatus::Done, 5, 3));
    assert_eq!(run(&mut j, vec![Br(0)]).status, WStatus::Underflow);
    // BrIf to the function exit, taken and not
    let g = run(&mut j, vec![Const(8), LGet(0), BrIf(0), Drop, Const(3)]);
    assert_eq!((g.status, g.value), (WStatus::Done, 8));
    let g = run(&mut j, vec![Const(8), Const(0), BrIf(0), Drop, Const(3)]);
    assert_eq!((g.status, g.value), (WStatus::Done, 3));
    assert_eq!(run(&mut j, vec![Const(9), Const(1), BrIf(4), Const(2)]).value, 9);
    assert_eq!(run(&mut j, vec![Const(1), BrIf(4), Const(2)]).status, WStatus::Underflow);
    assert_eq!(run(&mut j, vec![Const(0), BrIf(4), Const(2)]).value, 2);
    // If picks an arm; Br 0 leaves the If
    for (c, want) in [(1, 10), (0, 20)] {
        let g = run(&mut j, vec![Const(c), If(vec![Const(10), Br(0), Const(11)], vec![Const(20)])]);
        assert_eq!(g.value, want);
    }
    // Br 1 from inside an If inside a Block
    let g = run(&mut j, vec![Block(vec![Const(1), If(vec![Const(6), Br(1)], vec![Const(0)]), Drop, Const(9)])]);
    assert_eq!(g.value, 6);
    // Ret mid-body
    let g = run(&mut j, vec![Const(3), Ret, Const(4)]);
    assert_eq!((g.value, g.ops), (3, 2));
    // a loop counting the argument down
    let g = run(&mut j, vec![Loop(vec![LGet(0), Const(1), Bin(BinOp::Sub), LTee(0), BrIf(0)]), LGet(0), Const(100), Bin(BinOp::Add)]);
    assert_eq!(g.value, 100);
    assert_eq!(g.ops, 1 + 5 * 5 + 3);
}

#[test]
fn memory_and_oob() {
    let mut j = jit();
    let mem: Vec<u64> = (0..16).map(|i| i * 11).collect();
    // Store pops the value (top) then the address
    let f = func(0, 0, 16, vec![Const(2), Const(99), Store(1), Const(3), Load(0)]);
    let g = both(&mut j, &f, &[], &mem);
    assert_eq!((g.status, g.value, g.mem[3]), (WStatus::Done, 99, 99));
    // in bounds at the last word, out of bounds one past it, and on address overflow
    let load = |addr: u64, off: u64| func(0, 0, 16, vec![Const(addr), Load(off)]);
    assert_eq!(both(&mut j, &load(15, 0), &[], &mem).value, 165);
    assert_eq!(both(&mut j, &load(10, 5), &[], &mem).value, 165);
    for (addr, off) in [(16, 0), (10, 6), (0, 16), (0, 1 << 40), (u64::MAX, 1), (u64::MAX, 0)] {
        assert_eq!(both(&mut j, &load(addr, off), &[], &mem).status, WStatus::Oob, "Load {addr}+{off}");
        let store = func(0, 0, 16, vec![Const(addr), Const(1), Store(off)]);
        assert_eq!(both(&mut j, &store, &[], &mem).status, WStatus::Oob, "Store {addr}+{off}");
    }
    // no memory at all
    assert_eq!(both(&mut j, &func(0, 0, 0, vec![Const(0), Load(0)]), &[], &[]).status, WStatus::Oob);
    // memory written before a trap is kept, by both
    let f = func(0, 0, 4, vec![Const(1), Const(5), Store(0), Const(0), Const(0), Bin(BinOp::DivU)]);
    let g = both(&mut j, &f, &[], &[]);
    assert_eq!((g.status, g.mem.clone()), (WStatus::DivZero, vec![0, 5, 0, 0]));
}

#[test]
fn fuel_and_ops() {
    let f = programs::sum_to_n();
    let full = grade::run_graded(&f, &[100], &[], u64::MAX);
    assert_eq!((full.status, full.value), (WStatus::Done, 5050));
    let exact = grade::run_graded(&f, &[100], &[], full.ops);
    assert_eq!(exact.status, WStatus::Done);
    let short = grade::run_graded(&f, &[100], &[], full.ops - 1);
    assert_eq!((short.status, short.value, short.ops), (WStatus::Fuel, 0, full.ops - 1));
    assert_eq!(grade::run_graded(&f, &[100], &[], 0).ops, 0);
    assert_eq!(grade::run_graded(&programs::add_u64(), &[2, 3], &[], 10).ops, 3);
}

#[test]
fn example_programs() {
    let mut j = jit();
    for n in [0u64, 1, 2, 10, 1000, 65535] {
        let loop_sum = both(&mut j, &programs::sum_to_n(), &[n], &[]);
        let closed = both(&mut j, &programs::sum_to_n_closed(), &[n], &[]);
        assert_eq!(loop_sum.value, n * (n + 1) / 2);
        assert_eq!(closed.value, loop_sum.value);
        assert!(closed.ops <= loop_sum.ops || n == 0);
    }
    let fib = |n: u64| (0..n).fold((0u64, 1u64), |(a, b), _| (b, a.wrapping_add(b))).0;
    for n in [0u64, 1, 2, 10, 50, 93, 200] {
        let g = both(&mut j, &programs::fib_iter(), &[n], &[]);
        assert_eq!(g.value, fib(n), "fib {n}");
    }
    assert_eq!(both(&mut j, &programs::fib_iter(), &[10], &[]).value, 55);
    let g = both(&mut j, &programs::add_checked(), &[40, 2], &[]);
    assert_eq!((g.status, g.value), (WStatus::Done, 42));
    let g = both(&mut j, &programs::add_checked(), &[u64::MAX, 1], &[]);
    assert_eq!((g.status, g.value), (WStatus::Trap, 0));
    assert_eq!(both(&mut j, &programs::sat_sub_u64(), &[3, 5], &[]).value, 0);
    assert_eq!(both(&mut j, &programs::sat_sub_u64(), &[5, 3], &[]).value, 2);
    assert_eq!(both(&mut j, &programs::dbl_u64(), &[21], &[]).value, 42);
    assert_eq!(both(&mut j, &programs::mul_u64(), &[1 << 32, 1 << 32], &[]).value, 0);
    assert_eq!(both(&mut j, &programs::add_u64(), &[u64::MAX, 2], &[]).value, 1);
}

#[test]
fn locality_grade() {
    let mut j = jit();
    let mem: Vec<u64> = (0..128).collect();
    let seq = both(&mut j, &programs::sum_mem_seq(), &[], &mem);
    let strided = both(&mut j, &programs::sum_mem_strided(), &[], &mem);
    assert_eq!((seq.value, seq.misses), ((0..16).sum::<u64>(), 2));
    assert_eq!((strided.value, strided.misses), ((0..16).map(|i| i * 8).sum::<u64>(), 16));
    assert_eq!(seq.ops, strided.ops);
    // a line evicted by another mapping to its slot misses again: lines 0 and 16 share slot 0
    let f = func(0, 0, 256, vec![Const(0), Load(0), Const(128), Load(0), Const(0), Load(0), Bin(BinOp::Add), Bin(BinOp::Add)]);
    assert_eq!(both(&mut j, &f, &[], &[]).misses, 3);
}

#[test]
fn unbalanced_heights_stay_graded() {
    // the Br leaves the block at height 2, the fallthrough at height 1
    let f = func(1, 0, 0, vec![Block(vec![Const(1), LGet(0), BrIf(0), Drop]), Drop, Const(7)]);
    assert!(lower(&f).is_err());
    assert!(jit().compile(&f).is_err());
    assert!(emit::emit_wasm_bytes(&f).is_err());
    assert_eq!(grade::run_graded(&f, &[1], &[], 100).status, WStatus::Done);
    assert_eq!(grade::run_graded(&f, &[0], &[], 100).status, WStatus::Underflow);
}

/// Section ids and lengths of a module, checking they tile it exactly.
fn sections(bytes: &[u8]) -> Vec<u8> {
    assert_eq!(&bytes[..8], b"\0asm\x01\0\0\0");
    let mut i = 8;
    let mut ids = Vec::new();
    while i < bytes.len() {
        ids.push(bytes[i]);
        i += 1;
        let (mut len, mut shift) = (0usize, 0);
        loop {
            let b = bytes[i];
            i += 1;
            len |= ((b & 0x7f) as usize) << shift;
            shift += 7;
            if b & 0x80 == 0 {
                break;
            }
        }
        i += len;
    }
    assert_eq!(i, bytes.len(), "sections overrun the module");
    ids
}

#[test]
fn wasm_emitter_structure() {
    for (name, f) in programs::ALL {
        let f = f();
        let bytes = emit::emit_wasm_bytes(&f).unwrap_or_else(|e| panic!("{name}: {e}"));
        let want: &[u8] = if f.mem_words > 0 { &[1, 3, 5, 6, 7, 10] } else { &[1, 3, 6, 7, 10] };
        assert_eq!(sections(&bytes), want, "{name}");
    }
}

/// Every emitted program run by V8 must agree with the graded interpreter. Needs `node` on
/// PATH (the repo's toolchain); without it there is nothing to run the module in.
#[test]
fn wasm_emitter_runs_in_v8() {
    let Ok(out) = std::process::Command::new("node").arg("--version").output() else {
        eprintln!("node not found; skipping the V8 check");
        return;
    };
    assert!(out.status.success());
    let dir = std::env::temp_dir().join(format!("wasm-eval-test-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let mut cases: Vec<(WFunc, Vec<u64>, Vec<u64>)> = Vec::new();
    let mem: Vec<u64> = (0..128).map(|i| i * 3).collect();
    for n in [0u64, 7, 90] {
        cases.push((programs::fib_iter(), vec![n], vec![]));
        cases.push((programs::sum_to_n(), vec![n], vec![]));
    }
    cases.push((programs::add_checked(), vec![u64::MAX, 1], vec![]));
    cases.push((programs::add_checked(), vec![1 << 63, 5], vec![]));
    cases.push((programs::sat_sub_u64(), vec![3, 9], vec![]));
    cases.push((programs::sum_mem_seq(), vec![], mem.clone()));
    cases.push((programs::sum_mem_strided(), vec![], mem.clone()));
    cases.push((func(0, 0, 16, vec![Const(2), Const(99), Store(1), Const(16), Load(0)]), vec![], vec![]));
    cases.push((func(0, 0, 0, vec![Const(1), Const(0), Bin(BinOp::RemU)]), vec![], vec![]));
    cases.push((func(0, 0, 0, vec![Block(vec![Const(5), Br(2)])]), vec![], vec![]));
    cases.push((func(0, 0, 0, vec![Trap]), vec![], vec![]));
    for op in BinOp::ALL {
        cases.push((func(2, 0, 0, vec![LGet(0), LGet(1), Bin(op)]), vec![u64::MAX - 6, 67], vec![]));
    }
    let mut spec = String::from("[");
    for (i, (f, args, mem)) in cases.iter().enumerate() {
        let path = dir.join(format!("{i}.wasm"));
        std::fs::write(&path, emit::emit_wasm_bytes(f).unwrap()).unwrap();
        let strs = |v: &[u64]| v.iter().map(|w| format!("\"{w}\"")).collect::<Vec<_>>().join(",");
        spec += &format!("{}{{\"file\":{:?},\"args\":[{}],\"mem\":[{}],\"words\":{}}}", if i > 0 { "," } else { "" }, path.to_str().unwrap(), strs(args), strs(mem), f.mem_words);
    }
    spec += "]";
    let script = r#"
const fs = require('fs');
for (const c of JSON.parse(fs.readFileSync(process.argv[2], 'utf8'))) {
  const inst = new WebAssembly.Instance(new WebAssembly.Module(fs.readFileSync(c.file)), {});
  const view = inst.exports.memory ? new BigUint64Array(inst.exports.memory.buffer) : null;
  c.mem.forEach((w, i) => { if (i < c.words) view[i] = BigInt(w); });
  const v = BigInt.asUintN(64, inst.exports.run(...c.args.map(BigInt)));
  const mem = view ? Array.from(view.slice(0, c.words), String).join(',') : '';
  console.log(`${inst.exports.status()} ${v} ${mem}`);
}"#;
    std::fs::write(dir.join("cases.json"), spec).unwrap();
    std::fs::write(dir.join("run.js"), script).unwrap();
    let out = std::process::Command::new("node").arg(dir.join("run.js")).arg(dir.join("cases.json")).output().unwrap();
    std::fs::remove_dir_all(&dir).unwrap();
    assert!(out.status.success(), "node: {}", String::from_utf8_lossy(&out.stderr));
    let lines: Vec<String> = String::from_utf8(out.stdout).unwrap().lines().map(String::from).collect();
    assert_eq!(lines.len(), cases.len());
    for ((f, args, mem), line) in cases.iter().zip(lines) {
        let g = grade::run_graded(f, args, mem, u64::MAX);
        let m = g.mem.iter().map(u64::to_string).collect::<Vec<_>>().join(",");
        let want = format!("{} {} {m}", g.status.code(), g.value);
        if line != want && g.status == WStatus::Done && f64::from_bits(g.value).is_nan() {
            // Wasm permits any canonical/arithmetic NaN payload/sign bit.
            let mut parts = line.splitn(3, ' ');
            let st_ok = parts.next() == Some("0");
            let v_nan = parts.next().and_then(|s| s.parse::<u64>().ok()).is_some_and(|w| f64::from_bits(w).is_nan());
            let m_ok = parts.next().unwrap_or("") == m;
            assert!(st_ok && v_nan && m_ok, "NaN mismatch: got `{line}`, want `{want}` for {f:?} on {args:?}");
        } else {
            assert_eq!(line, want, "{f:?} on {args:?}");
        }
    }
}

/// `wasm_exec` registered as `K (K c)`: the intercept answers for a well-formed program, and
/// anything else runs the definition (which returns `c`).
fn intercept_arena() -> (Arena, u32, u32) {
    let mut a = Arena::new();
    let c = a.fork(LEAF_ID, a.ff);
    let kc = a.fork(LEAF_ID, c);
    let w = a.fork(LEAF_ID, kc);
    a.recognize_wasm_exec(w);
    (a, w, c)
}

#[test]
fn wasm_exec_intercept() {
    let (mut a, w, c) = intercept_arena();
    let mut budget = 1_000_000i64;
    let f = programs::sum_mem_strided();
    let prog = a.encode_func(&f);
    let mem: Vec<u64> = (0..128).collect();
    let input = a.encode_input(&[], &mem, 1_000);
    let partial = a.reduce(w, prog, &mut budget).ok().unwrap();
    let out = a.reduce(partial, input, &mut budget).ok().unwrap();
    let got = a.decode_result(out).expect("a result tree");
    assert_eq!(got, grade::run_graded(&f, &[], &mem, 1_000));
    assert_eq!((got.status, got.misses), (WStatus::Done, 16));
    assert_eq!(budget, 1_000_000, "the intercept charges nothing");
    // out of fuel: still answered, with the Fuel status and result 0
    let input = a.encode_input(&[], &mem, 5);
    let out = a.reduce(partial, input, &mut budget).ok().unwrap();
    let got = a.decode_result(out).unwrap();
    assert_eq!((got.status, got.value, got.ops), (WStatus::Fuel, 0, 5));
    // an instruction with any other tag runs as Trap, as in lib/wasm/eval.disp
    let nop = a.string_tree("Nop");
    let ins = a.fork(nop, LEAF_ID);
    let body = a.encode_list(&[ins]);
    let sizes = a.fork(LEAF_ID, LEAF_ID);
    let rest = a.fork(LEAF_ID, body);
    let inner = a.fork(sizes, rest);
    let wtag = a.string_tree("WFunc");
    let nop_prog = a.fork(wtag, inner);
    assert_eq!(a.decode_func(nop_prog).map(|f| f.body), Some(vec![Trap]));
    // malformed program and malformed input both run the definition
    let bad_prog = a.fork(LEAF_ID, LEAF_ID);
    let p = a.reduce(w, bad_prog, &mut budget).ok().unwrap();
    assert_eq!(a.reduce(p, input, &mut budget).ok(), Some(c));
    assert_eq!(a.reduce(partial, LEAF_ID, &mut budget).ok(), Some(c));
    assert_eq!((a.wasm.execs, a.wasm.fallbacks), (2, 2));
}

#[test]
fn end_scope_sweeps_wasm_caches() {
    let (mut a, _w, _c) = intercept_arena();
    a.encode_u64(0);
    a.begin_scope();
    let prog = a.encode_func(&programs::fib_iter());
    assert!(a.wasm_compiled(prog).is_ok());
    assert_eq!(a.wasm_run_jit(prog, &[10], &[]).unwrap().1, 55);
    assert_eq!(a.wasm.cached_programs(), 2);
    a.end_scope(&[]);
    assert_eq!(a.wasm.cached_programs(), 0, "freed program handles leave the caches");
    // the rooted word trees survive, so encoding and decoding still agree
    let h = a.encode_u64(12345);
    assert_eq!(a.decode_u64(h), Some(12345));
    // a kept program keeps its cache entries and still runs
    a.begin_scope();
    let prog = a.encode_func(&programs::fib_iter());
    a.wasm_compiled(prog).unwrap();
    a.end_scope(&[prog]);
    assert_eq!(a.wasm.cached_programs(), 2);
    assert_eq!(a.wasm_run_jit(prog, &[20], &[]).unwrap().1, 6765);
    // and a reused handle never sees a stale program
    a.begin_scope();
    let other = a.encode_func(&programs::sum_to_n());
    a.end_scope(&[]);
    a.begin_scope();
    let again = a.encode_func(&programs::dbl_u64());
    assert_eq!(a.wasm_run_jit(again, &[21], &[]).unwrap().1, 42);
    let _ = other;
    a.end_scope(&[]);
}

#[test]
fn jit_run_over_trees() {
    let (mut a, _w, _c) = intercept_arena();
    let prog = a.encode_func(&programs::fib_iter());
    let args = a.encode_u64_list(&[12]);
    let out = a.wasm_jit_run_trees(prog, args, LEAF_ID).expect("runs");
    let (st, rest) = match a.node(out) {
        crate::arena::Node::Fork(s, r) => (s, r),
        _ => panic!(),
    };
    assert_eq!(a.decode_str(st).as_deref(), Some("Done"));
    let v = match a.node(rest) {
        crate::arena::Node::Fork(v, _) => v,
        _ => panic!(),
    };
    assert_eq!(a.decode_u64(v), Some(144));
    let m = a.wasm_measure(prog, &[30], &[], u64::MAX, 3).unwrap();
    let n = m.jit.expect("native run");
    assert!(n.agree);
    assert_eq!(m.graded.value, 832040);
}

// ── tree ops, WTFunc programs, and verified morphisms ──

use crate::arena::Node;
use crate::wasm::programs::{add_succs, tfunc};
use crate::wasm::WVal;

/// A Nat as disp builds it: 0 = leaf, succ n = fork(leaf, n).
fn tnat(a: &mut Arena, n: u64) -> u32 {
    a.encode_nat(n)
}

fn ternary(a: &mut Arena, h: u32) -> String {
    let mut out = Vec::new();
    let mut b = i64::MAX;
    a.dump_emit(h, &mut out, &mut b).ok().expect("dump");
    String::from_utf8(out).unwrap()
}

/// Run `f` graded over `a` and natively; assert they agree (status, result handle, memory)
/// and return `(status, result handle)`.
fn both_tree(a: &mut Arena, f: &WFunc, args: &[u32]) -> (WStatus, u32) {
    let prog = a.encode_func(f);
    let vals: Vec<WVal> = args.iter().map(|&h| WVal::Tree(h)).collect();
    let g = grade::run_in_arena(a, f, &vals, &[], u64::MAX);
    let gv = a.val_tree(g.value);
    let gm: Vec<u32> = g.mem.iter().map(|&v| a.val_tree(v)).collect();
    let (_, id) = a.wasm_compiled(prog).unwrap_or_else(|e| panic!("compile {f:?}: {e}"));
    let info = a.jit_info(id);
    let words: Vec<u64> = args.iter().map(|&h| h as u64).collect();
    let mut mem = Arena::initial_words(f, &[]);
    let (s, v) = a.jit_call(info, &words, &mut mem);
    assert_eq!(s, g.status, "status of {f:?}");
    if s == WStatus::Done {
        assert_eq!(v as u32, gv, "result of {f:?}");
    }
    assert_eq!(mem.iter().map(|&w| w as u32).collect::<Vec<_>>(), gm, "memory of {f:?}");
    (g.status, gv)
}

/// Sample trees: leaf, stem, fork, a Nat, a list, a U64 word, and a suspension (K leaf, unforced).
fn sample_trees(a: &mut Arena) -> Vec<u32> {
    let l = LEAF_ID;
    let s = a.stem(l);
    let f = a.fork(l, s);
    let n = tnat(a, 5);
    let xs = a.encode_list(&[s, f, n]);
    let w = a.encode_u64(0xdead_beef);
    let k = a.stem(l);
    let sp = a.susp(k, f); // forces to fork(leaf, f)
    vec![l, s, f, n, xs, w, sp]
}

#[test]
fn tree_ops_grade_and_jit_agree() {
    let mut a = Arena::new();
    let trees = sample_trees(&mut a);
    // a word result w as the Nat w (locals: x, y, acc, w)
    let as_nat = |mut body: Vec<WInstr>| {
        body.extend([LSet(3), TLeaf, LSet(2), add_succs(2, 3), LGet(2)]);
        tfunc(2, 2, 0, body)
    };
    let mut bb = i64::MAX;
    for &x in &trees {
        let wx = a.whnf(x, &mut bb).ok().unwrap();
        let (tag, c0, c1) = match a.node(wx) {
            Node::Leaf => (0, LEAF_ID, LEAF_ID),
            Node::Stem(c) => (1, c, LEAF_ID),
            Node::Fork(l, r) => (2, l, r),
            Node::Susp(..) => unreachable!(),
        };
        let want = tnat(&mut a, tag);
        assert_eq!(both_tree(&mut a, &as_nat(vec![LGet(0), TTag]), &[x, LEAF_ID]), (WStatus::Done, want), "TTag");
        assert_eq!(both_tree(&mut a, &tfunc(1, 0, 0, vec![LGet(0), TChild0]), &[x]), (WStatus::Done, c0), "TChild0");
        assert_eq!(both_tree(&mut a, &tfunc(1, 0, 0, vec![LGet(0), TChild1]), &[x]), (WStatus::Done, c1), "TChild1");
        let st = a.stem(x);
        assert_eq!(both_tree(&mut a, &tfunc(1, 0, 0, vec![LGet(0), TMkStem]), &[x]), (WStatus::Done, st), "TMkStem");
        for &y in &trees {
            let fk = a.fork(x, y);
            assert_eq!(both_tree(&mut a, &tfunc(2, 0, 0, vec![LGet(0), LGet(1), TMkFork]), &[x, y]), (WStatus::Done, fk), "TMkFork");
            let mut b = i64::MAX;
            let eq = a.equal(x, y, &mut b).ok().unwrap() as u64;
            let want = tnat(&mut a, eq);
            assert_eq!(both_tree(&mut a, &as_nat(vec![LGet(0), LGet(1), TEq]), &[x, y]), (WStatus::Done, want), "TEq");
        }
    }
    // the suspension and its value are equal; a WTFunc's missing argument is the leaf
    let (sp, f) = (trees[6], trees[2]);
    let kf = a.fork(LEAF_ID, f);
    let one = tnat(&mut a, 1);
    assert_eq!(both_tree(&mut a, &as_nat(vec![LGet(0), LGet(1), TEq]), &[sp, kf]), (WStatus::Done, one));
    assert_eq!(both_tree(&mut a, &tfunc(2, 0, 0, vec![LGet(1)]), &[sp]), (WStatus::Done, LEAF_ID));
    assert_eq!(both_tree(&mut a, &tfunc(0, 0, 0, vec![TLeaf]), &[]), (WStatus::Done, LEAF_ID));
    // faults stay faults
    assert_eq!(both_tree(&mut a, &tfunc(0, 0, 0, vec![TTag]), &[]).0, WStatus::Underflow);
    assert_eq!(both_tree(&mut a, &tfunc(0, 0, 0, vec![TLeaf, TMkFork]), &[]).0, WStatus::Underflow);
}

#[test]
fn tree_programs_type_and_conversions() {
    // a word used as a tree (and a tree as a word) is a conversion: graded only
    let mut a = Arena::new();
    let f = tfunc(0, 0, 0, vec![Const(5), TMkStem]);
    assert!(lower(&f).is_err() && emit::emit_wasm_bytes(&f).is_err());
    let g = grade::run_in_arena(&mut a, &f, &[], &[], 100);
    let w5 = a.encode_u64(5);
    let st = a.stem(w5);
    assert_eq!((g.status, g.value), (WStatus::Done, WVal::Tree(st)));
    // a word-tree argument used as a word; a non-word tree used as a word traps
    let f = tfunc(1, 0, 0, vec![LGet(0), Const(1), Bin(BinOp::Add), Drop, TLeaf]);
    assert!(lower(&f).is_err());
    assert_eq!(grade::run_in_arena(&mut a, &f, &[WVal::Tree(w5)], &[], 100).status, WStatus::Done);
    assert_eq!(grade::run_in_arena(&mut a, &f, &[WVal::Tree(LEAF_ID)], &[], 100).status, WStatus::Trap);
    // returning a word from a WTFunc: the result tree is that word's U64 tree
    let f = tfunc(0, 0, 0, vec![Const(5)]);
    assert!(lower(&f).is_err());
    let g = grade::run_in_arena(&mut a, &f, &[], &[], 100);
    assert_eq!(a.val_tree(g.value), w5);
    // slot types that differ across a join are refused natively
    let f = tfunc(1, 0, 0, vec![LGet(0), TTag, If(vec![TLeaf], vec![Const(0)]), Drop, TLeaf]);
    assert!(lower(&f).unwrap_err().contains("slot types"));
    // a word program with tree ops lowers (and keeps words in its memory and result)
    let f = func(0, 0, 0, vec![TLeaf, TLeaf, TMkFork, TTag]);
    let lf = lower(&f).unwrap();
    assert!(lf.tree_ops && !lf.is_tree);
    let prog = a.encode_func(&f);
    assert_eq!(a.wasm_run_jit(prog, &[], &[]).unwrap().1, 2);
    // and the run-time word API without an arena traps on tree ops instead of guessing
    assert_eq!(grade::run_graded(&f, &[], &[], 100).status, WStatus::Trap);
    // decode/encode round trip of a WTFunc
    for (name, mk) in programs::TREE {
        let f = mk();
        let h = a.encode_func(&f);
        assert_eq!(a.decode_func(h).as_ref(), Some(&f), "{name}");
    }
}

/// `[x₀, …]` as a disp list of Nats.
fn nat_list(a: &mut Arena, xs: &[u64]) -> u32 {
    let items: Vec<u32> = xs.iter().map(|&x| a.encode_nat(x)).collect();
    a.encode_list(&items)
}

#[test]
fn tree_programs() {
    let mut a = Arena::new();
    let n = |a: &mut Arena, k| tnat(a, k);
    let add = programs::wt_nat_add();
    for (x, y) in [(0, 0), (0, 4), (3, 0), (3, 4), (200, 55)] {
        let (hx, hy, hs) = (n(&mut a, x), n(&mut a, y), n(&mut a, x + y));
        assert_eq!(both_tree(&mut a, &add, &[hx, hy]), (WStatus::Done, hs), "add {x} {y}");
    }
    for x in [0, 1, 21] {
        let (hx, hd) = (n(&mut a, x), n(&mut a, 2 * x));
        assert_eq!(both_tree(&mut a, &programs::wt_nat_dbl(), &[hx]), (WStatus::Done, hd), "dbl {x}");
    }
    for (x, y) in [(7, 3), (3, 7), (5, 5), (0, 2), (9, 0)] {
        let (hx, hy, hd) = (n(&mut a, x), n(&mut a, y), n(&mut a, x.saturating_sub(y)));
        assert_eq!(both_tree(&mut a, &programs::wt_nat_sat_sub(), &[hx, hy]), (WStatus::Done, hd), "sat_sub {x} {y}");
    }
    for xs in [vec![], vec![4], vec![1, 2, 3], (0..100).collect()] {
        let l = nat_list(&mut a, &xs);
        let len = n(&mut a, xs.len() as u64);
        assert_eq!(both_tree(&mut a, &programs::wt_list_len(), &[l]), (WStatus::Done, len));
        let rev: Vec<u64> = xs.iter().rev().copied().collect();
        let r = nat_list(&mut a, &rev);
        assert_eq!(both_tree(&mut a, &programs::wt_list_rev(), &[l]), (WStatus::Done, r));
    }
    // non-Nats and improper lists trap
    let bad = a.fork(a.ff, LEAF_ID); // fork(stem(leaf), leaf): a fork whose left is no leaf
    let st = a.stem(LEAF_ID);
    let three = n(&mut a, 3);
    assert_eq!(both_tree(&mut a, &add, &[bad, three]).0, WStatus::Trap);
    assert_eq!(both_tree(&mut a, &add, &[st, three]).0, WStatus::Trap);
    let improper = a.fork(three, st);
    assert_eq!(both_tree(&mut a, &programs::wt_list_len(), &[improper]).0, WStatus::Trap);
    // has_tok: a subtree search with its work stack in memory
    let has = programs::wt_has_tok();
    let (tt, ff) = (a.tt, a.ff);
    let xs = nat_list(&mut a, &[3, 9, 4]);
    let pair = a.fork(xs, three);
    for (tok, want) in [(9u64, tt), (4, tt), (3, tt), (12, ff)] {
        let t = n(&mut a, tok);
        assert_eq!(both_tree(&mut a, &has, &[pair, t]), (WStatus::Done, want), "has_tok {tok}");
    }
    assert_eq!(both_tree(&mut a, &has, &[pair, pair]), (WStatus::Done, tt));
    assert_eq!(both_tree(&mut a, &has, &[LEAF_ID, pair]), (WStatus::Done, ff));
    // a right spine deeper than the stack overflows it
    let mut deep = LEAF_ID;
    for _ in 0..(programs::HAS_TOK_STACK + 10) {
        deep = a.fork(st, deep);
    }
    let missing = n(&mut a, 99);
    assert_eq!(both_tree(&mut a, &has, &[deep, missing]).0, WStatus::Oob);
}

/// The trees of the cases `tree_programs_run_in_v8` sends to node: `(program, args)`.
fn v8_tree_cases(a: &mut Arena) -> Vec<(WFunc, Vec<u32>)> {
    let mut cases: Vec<(WFunc, Vec<u32>)> = Vec::new();
    let trees = sample_trees(a);
    let ops: [Vec<WInstr>; 6] = [
        vec![LGet(0), TTag, If(vec![TLeaf], vec![TLeaf, TMkStem])],
        vec![LGet(0), TChild0],
        vec![LGet(0), TChild1],
        vec![LGet(0), TMkStem],
        vec![LGet(0), LGet(1), TMkFork],
        vec![LGet(0), LGet(1), TEq, If(vec![TLeaf], vec![TLeaf, TMkStem])],
    ];
    for body in ops {
        for &x in &trees[..6] {
            cases.push((tfunc(2, 0, 0, body.clone()), vec![x, trees[3]]));
        }
    }
    let (n3, n4, n9) = (a.encode_nat(3), a.encode_nat(4), a.encode_nat(9));
    cases.push((programs::wt_nat_add(), vec![n3, n4]));
    cases.push((programs::wt_nat_dbl(), vec![n9]));
    cases.push((programs::wt_nat_sat_sub(), vec![n4, n9]));
    cases.push((programs::wt_nat_sat_sub(), vec![n9, n4]));
    let xs = nat_list(a, &[1, 2, 3, 4]);
    cases.push((programs::wt_list_len(), vec![xs]));
    cases.push((programs::wt_list_rev(), vec![xs]));
    let bad = a.fork(a.ff, LEAF_ID);
    cases.push((programs::wt_nat_add(), vec![bad, n3]));
    cases.push((programs::wt_has_tok(), vec![xs, n3]));
    cases.push((programs::wt_has_tok(), vec![xs, n9]));
    cases
}

/// Every tree program, emitted with `env.t_*` imports and run by V8 over a hash-consed arena
/// of node's own, agrees with the graded run (compared as ternary: the two arenas' handles differ).
#[test]
fn tree_programs_run_in_v8() {
    let Ok(out) = std::process::Command::new("node").arg("--version").output() else {
        eprintln!("node not found; skipping the V8 check");
        return;
    };
    assert!(out.status.success());
    let mut a = Arena::new();
    let cases = v8_tree_cases(&mut a);
    let dir = std::env::temp_dir().join(format!("wasm-eval-tree-test-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let mut spec = String::from("[");
    let mut want = Vec::new();
    for (i, (f, args)) in cases.iter().enumerate() {
        let bytes = emit::emit_wasm_bytes(f).unwrap_or_else(|e| panic!("{f:?}: {e}"));
        let path = dir.join(format!("{i}.wasm"));
        std::fs::write(&path, bytes).unwrap();
        let ts: Vec<String> = args.iter().map(|&h| format!("\"{}\"", ternary(&mut a, h))).collect();
        spec += &format!("{}{{\"file\":{:?},\"args\":[{}],\"words\":{}}}", if i > 0 { "," } else { "" }, path.to_str().unwrap(), ts.join(","), f.mem_words);
        let vals: Vec<WVal> = args.iter().map(|&h| WVal::Tree(h)).collect();
        let g = grade::run_in_arena(&mut a, f, &vals, &[], u64::MAX);
        let v = a.val_tree(g.value);
        let v = if g.status == WStatus::Done { ternary(&mut a, v) } else { "-".into() };
        let m: Vec<String> = g.mem.iter().map(|&x| a.val_tree(x)).collect::<Vec<_>>().into_iter().map(|h| ternary(&mut a, h)).collect();
        want.push(format!("{} {v} {}", g.status.code(), m.join(",")));
    }
    spec += "]";
    let script = r#"
const fs = require('fs');
const nodes = [null], ids = new Map();
const mk = (k, a, b) => { const key = k + ',' + a + ',' + b; let id = ids.get(key); if (id === undefined) { id = nodes.length; nodes.push([k, a, b]); ids.set(key, id); } return id; };
const LEAF = mk(0, 0, 0);
const parse = s => { let i = 0; const go = () => { const c = s[i++]; if (c === '0') return LEAF; if (c === '1') return mk(1, go(), 0); const l = go(); return mk(2, l, go()); }; return go(); };
const dump = h => { const n = nodes[h]; return n[0] === 0 ? '0' : n[0] === 1 ? '1' + dump(n[1]) : '2' + dump(n[1]) + dump(n[2]); };
const N = x => Number(x), B = x => BigInt(x);
const env = {
  t_tag: h => B(nodes[N(h)][0]),
  t_child0: h => { const n = nodes[N(h)]; return B(n[0] === 0 ? LEAF : n[1]); },
  t_child1: h => { const n = nodes[N(h)]; return B(n[0] === 2 ? n[2] : LEAF); },
  t_mk_stem: c => B(mk(1, N(c), 0)),
  t_mk_fork: (l, r) => B(mk(2, N(l), N(r))),
  t_eq: (a, b) => (a === b ? 1n : 0n),
  t_apply: () => 0n,
};
for (const c of JSON.parse(fs.readFileSync(process.argv[2], 'utf8'))) {
  const inst = new WebAssembly.Instance(new WebAssembly.Module(fs.readFileSync(c.file)), { env });
  const view = inst.exports.memory ? new BigUint64Array(inst.exports.memory.buffer) : null;
  const v = inst.exports.run(...c.args.map(t => B(parse(t))));
  const st = inst.exports.status();
  const mem = view ? Array.from(view.slice(0, c.words), h => dump(N(h))).join(',') : '';
  console.log(`${st} ${st === 0 ? dump(N(v)) : '-'} ${mem}`);
}"#;
    std::fs::write(dir.join("cases.json"), spec).unwrap();
    std::fs::write(dir.join("run.js"), script).unwrap();
    let out = std::process::Command::new("node").arg(dir.join("run.js")).arg(dir.join("cases.json")).output().unwrap();
    std::fs::remove_dir_all(&dir).unwrap();
    assert!(out.status.success(), "node: {}", String::from_utf8_lossy(&out.stderr));
    let lines: Vec<String> = String::from_utf8(out.stdout).unwrap().lines().map(String::from).collect();
    assert_eq!(lines.len(), cases.len());
    for (i, (line, w)) in lines.iter().zip(&want).enumerate() {
        assert_eq!(line.trim_end(), w.trim_end(), "case {i}: {:?}", cases[i].0);
    }
}

#[test]
fn word_modules_import_nothing() {
    for (name, f) in programs::ALL {
        let bytes = emit::emit_wasm_bytes(&f()).unwrap();
        assert!(!sections(&bytes).contains(&2), "{name} imports");
    }
    for (name, f) in programs::TREE {
        let f = f();
        let want: &[u8] = if f.mem_words > 0 { &[1, 2, 3, 5, 6, 7, 8, 10] } else { &[1, 2, 3, 6, 7, 10] };
        assert_eq!(sections(&emit::emit_wasm_bytes(&f).unwrap()), want, "{name}");
    }
}

// A tiny lambda compiler (bracket abstraction over △ alone: △ x = stem x, △ a b = fork(a, b)),
// so the morphism tests can build disp-shaped definitions without the disp toolchain.

#[derive(Clone)]
enum Tm {
    T(u32),
    V(&'static str),
    A(Box<Tm>, Box<Tm>),
    L(&'static str, Box<Tm>),
}
use Tm::{L as Lam, T as Tr, V as Var};

fn ap(f: Tm, x: Tm) -> Tm {
    Tm::A(Box::new(f), Box::new(x))
}
fn ap2(f: Tm, x: Tm, y: Tm) -> Tm {
    ap(ap(f, x), y)
}
fn lam(x: &'static str, b: Tm) -> Tm {
    Lam(x, Box::new(b))
}
fn free(x: &str, t: &Tm) -> bool {
    match t {
        Tr(_) => false,
        Var(y) => *y == x,
        Tm::A(f, a) => free(x, f) || free(x, a),
        Lam(y, b) => *y != x && free(x, b),
    }
}
/// `[x] t` for a lambda-free `t`.
fn abstract_(a: &mut Arena, x: &'static str, t: Tm) -> Tm {
    // K t only for a value t: K (x x) would run x x as soon as x is bound
    if !free(x, &t) && !matches!(t, Tm::A(..)) {
        let k = a.stem(LEAF_ID);
        return ap(Tr(k), t);
    }
    match t {
        Var(_) => {
            let kl = a.fork(LEAF_ID, LEAF_ID);
            Tr(a.fork(kl, LEAF_ID)) // I
        }
        Tm::A(f, b) => {
            // (no eta rule: `λv. x x v` must stay a value, or Z loops eagerly)
            let (f, b) = (abstract_(a, x, *f), abstract_(a, x, *b));
            ap2(Tr(LEAF_ID), ap(Tr(LEAF_ID), f), b) // S f b = △ (△ f) b
        }
        Tr(_) => unreachable!("a value without x is K-wrapped above"),
        Lam(..) => unreachable!("lambdas are compiled away first"),
    }
}
fn lower_lams(a: &mut Arena, t: Tm) -> Tm {
    match t {
        Lam(x, b) => {
            let b = lower_lams(a, *b);
            abstract_(a, x, b)
        }
        Tm::A(f, x) => ap(lower_lams(a, *f), lower_lams(a, *x)),
        t => t,
    }
}
fn eval(a: &mut Arena, t: Tm) -> u32 {
    match t {
        Tr(h) => h,
        Tm::A(f, x) => {
            let (f, x) = (eval(a, *f), eval(a, *x));
            let mut b = 1i64 << 40;
            a.reduce(f, x, &mut b).ok().expect("closed term reduces")
        }
        _ => panic!("free variable"),
    }
}
fn compile(a: &mut Arena, t: Tm) -> u32 {
    let t = lower_lams(a, t);
    eval(a, t)
}
/// `triage(w, u, b) x`: leaf → w, stem v → u v, fork(l, r) → b l r.
fn triage(w: Tm, u: Tm, b: Tm) -> Tm {
    ap2(Tr(LEAF_ID), ap2(Tr(LEAF_ID), w, u), b)
}
/// Z, the eager fixpoint: `Z f = f (λv. Z f v)`.
fn zfix(f: Tm) -> Tm {
    let half = lam("zx", ap(Var("zf"), lam("zv", ap2(Var("zx"), Var("zx"), Var("zv")))));
    ap(lam("zf", ap(half.clone(), half)), f)
}
/// `Nat.add` as lib/nat.disp's spec reads: zero + n = n, succ(m) + n = succ(m + n); on a stem
/// it answers the stem's child (anything: it is outside the encoding).
fn nat_add_spec(a: &mut Arena) -> u32 {
    let succ = |x| ap2(Tr(LEAF_ID), Tr(LEAF_ID), x); // △ △ x = fork(leaf, x)
    let body = lam(
        "self",
        lam("m", lam("n", ap(triage(Var("n"), lam("v", Var("v")), lam("l", lam("r", succ(ap2(Var("self"), Var("r"), Var("n")))))), Var("m")))),
    );
    compile(a, zfix(body))
}

/// The observations reflection makes of `h`: its ternary, WHNF shape, and what a triage
/// probe returning a fork's left child sees.
fn reflect(a: &mut Arena, h: u32) -> (String, &'static str, String) {
    let mut b = i64::MAX;
    let w = a.whnf(h, &mut b).ok().unwrap();
    let kind = match a.node(w) {
        Node::Leaf => "leaf",
        Node::Stem(_) => "stem",
        _ => "fork",
    };
    let k = a.stem(LEAF_ID);
    let probe = {
        let ll = a.fork(LEAF_ID, LEAF_ID);
        a.fork(ll, k) // triage(leaf, leaf, K): a fork's left child
    };
    let mut b = 1i64 << 40;
    let left = a.reduce(probe, h, &mut b).ok().unwrap();
    (ternary(a, h), kind, ternary(a, left))
}

#[test]
fn morphism_nat_add() {
    // two sessions building the same definition: one with the morphism, one without
    let (mut a, mut plain) = (Arena::new(), Arena::new());
    let (spec, spec_p) = (nat_add_spec(&mut a), nat_add_spec(&mut plain));
    let prog = a.encode_func(&programs::wt_nat_add());
    let before = reflect(&mut a, spec);
    let spec_word = a.raw_word(spec);
    assert!(!a.register_wasm_morphism(spec, prog, 1), "arity must match the program");
    assert!(!a.register_wasm_morphism(spec, LEAF_ID, 2), "not a program");
    assert!(a.register_wasm_morphism(spec, prog, 2));
    // reflection sees the same tree
    assert_eq!(a.raw_word(spec), spec_word, "the definition's node is untouched");
    assert_eq!(reflect(&mut a, spec), before);
    assert_eq!(reflect(&mut plain, spec_p), before);
    let mut b = i64::MAX;
    assert!(a.equal(spec, spec, &mut b).ok().unwrap());

    let run = |a: &mut Arena, f: u32, m: u32, n: u32| -> (u32, u64) {
        let i0 = a.interactions;
        let mut b = 1i64 << 40;
        let p = a.reduce(f, m, &mut b).ok().unwrap();
        let r = a.reduce(p, n, &mut b).ok().unwrap();
        (r, a.interactions - i0)
    };
    for (m, n) in [(0u64, 0u64), (3, 4), (0, 7), (9, 0), (2000, 3000)] {
        let (hm, hn) = (tnat(&mut a, m), tnat(&mut a, n));
        let (pm, pn) = (tnat(&mut plain, m), tnat(&mut plain, n));
        let hits = a.morphisms.hits;
        let t0 = std::time::Instant::now();
        let (r, steps) = run(&mut a, spec, hm, hn);
        let fast = t0.elapsed();
        let t0 = std::time::Instant::now();
        let (rp, steps_p) = run(&mut plain, spec_p, pm, pn);
        let slow = t0.elapsed();
        assert_eq!(steps, 0, "a morphism hit costs no reduction step");
        assert_eq!(a.morphisms.hits, hits + 1);
        assert_eq!(ternary(&mut a, r), ternary(&mut plain, rp), "add {m} {n}");
        assert_eq!(r, tnat(&mut a, m + n));
        if m == 2000 {
            eprintln!("Nat.add(2000, 3000): {steps_p} steps / {slow:?} reduced, 0 steps / {fast:?} native");
        }
    }
    // a partial application reflects as the definition's own partial application
    let (h3, p3) = (tnat(&mut a, 3), tnat(&mut plain, 3));
    let mut b = 1i64 << 40;
    let part = a.reduce(spec, h3, &mut b).ok().unwrap();
    assert!(matches!(a.node(part), Node::Susp(..)), "a partial application is a suspension");
    let part_p = plain.reduce(spec_p, p3, &mut b).ok().unwrap();
    assert_eq!(reflect(&mut a, part), reflect(&mut plain, part_p));

    // outside the encoding: the program traps and the definition answers, exactly
    let fb = a.morphisms.fallbacks;
    for mk in [|a: &mut Arena| a.fork(a.ff, LEAF_ID), |a: &mut Arena| a.stem(a.ff)] {
        let (bad, bad_p) = (mk(&mut a), mk(&mut plain));
        let (h4, p4) = (tnat(&mut a, 4), tnat(&mut plain, 4));
        let (r, steps) = run(&mut a, spec, bad, h4);
        let (rp, _) = run(&mut plain, spec_p, bad_p, p4);
        assert!(steps > 0, "the fallback reduces the definition");
        assert_eq!(ternary(&mut a, r), ternary(&mut plain, rp));
    }
    assert_eq!(a.morphisms.fallbacks, fb + 2);
    a.clear_wasm_morphisms();
    let (h1, h2) = (tnat(&mut a, 1), tnat(&mut a, 2));
    assert!(run(&mut a, spec, h1, h2).1 > 0, "cleared: reduced again");
}

#[test]
fn morphism_word_overflow_falls_back() {
    // `spec = K (K c)` answers c to everything; the morphism is add_checked over U64 trees
    let mut a = Arena::new();
    let c = a.fork(LEAF_ID, a.ff);
    let kc = a.fork(LEAF_ID, c);
    let spec = a.fork(LEAF_ID, kc);
    let prog = a.encode_func(&programs::add_checked());
    assert!(a.register_wasm_morphism(spec, prog, 2));
    let apply2 = |a: &mut Arena, x: u32, y: u32| {
        let mut b = 1i64 << 20;
        let p = a.reduce(spec, x, &mut b).ok().unwrap();
        a.reduce(p, y, &mut b).ok().unwrap()
    };
    let (x, y) = (a.encode_u64(40), a.encode_u64(2));
    let r = apply2(&mut a, x, y);
    assert_eq!(a.decode_u64(r), Some(42), "native answer");
    let (x, y) = (a.encode_u64(u64::MAX), a.encode_u64(2));
    assert_eq!(apply2(&mut a, x, y), c, "overflow traps: the definition answers");
    assert_eq!(apply2(&mut a, LEAF_ID, y), c, "not a U64: the definition answers");
    assert_eq!((a.morphisms.hits, a.morphisms.fallbacks), (1, 2));
}

#[test]
fn morphism_arity_one_and_three() {
    let mut a = Arena::new();
    // dbl n = add n n
    let add = nat_add_spec(&mut a);
    let dbl = compile(&mut a, lam("n", ap2(Tr(add), Var("n"), Var("n"))));
    let prog = a.encode_func(&programs::wt_nat_dbl());
    assert!(a.register_wasm_morphism(dbl, prog, 1));
    let h21 = tnat(&mut a, 21);
    let i0 = a.interactions;
    let mut b = 1i64 << 40;
    let r = a.reduce(dbl, h21, &mut b).ok().unwrap();
    assert_eq!((r, a.interactions - i0), (tnat(&mut a, 42), 0));
    // a three-argument tree builder: λx y z. △ x (△ y z) = fork(x, fork(y, z))
    let spec = compile(&mut a, lam("x", lam("y", lam("z", ap2(Tr(LEAF_ID), Var("x"), ap2(Tr(LEAF_ID), Var("y"), Var("z")))))));
    let prog = a.encode_func(&tfunc(3, 0, 0, vec![LGet(0), LGet(1), LGet(2), TMkFork, TMkFork]));
    assert!(a.register_wasm_morphism(spec, prog, 3));
    let (x, y, z) = (tnat(&mut a, 1), a.ff, tnat(&mut a, 2));
    let hits = a.morphisms.hits;
    let mut b = 1i64 << 40;
    let p1 = a.reduce(spec, x, &mut b).ok().unwrap();
    let p2 = a.reduce(p1, y, &mut b).ok().unwrap();
    let r = a.reduce(p2, z, &mut b).ok().unwrap();
    let yz = a.fork(y, z);
    assert_eq!(r, a.fork(x, yz));
    assert_eq!(a.morphisms.hits, hits + 1);
    // the two-argument partial application forces to the definition's own value
    let mut b = i64::MAX;
    let w = a.whnf(p2, &mut b).ok().unwrap();
    assert!(matches!(a.node(w), Node::Fork(..)));
}

#[test]
fn end_scope_sweeps_morphisms() {
    let mut a = Arena::new();
    let spec = nat_add_spec(&mut a);
    a.begin_scope();
    let prog = a.encode_func(&programs::wt_nat_add());
    assert!(a.register_wasm_morphism(spec, prog, 2));
    assert_eq!(a.morphisms.len(), 1);
    a.end_scope(&[]);
    assert_eq!(a.morphisms.len(), 0, "a freed program leaves the table");
    a.begin_scope();
    let prog = a.encode_func(&programs::wt_nat_add());
    assert!(a.register_wasm_morphism(spec, prog, 2));
    a.end_scope(&[prog]);
    assert_eq!(a.morphisms.len(), 1, "a kept program (and a definition below the scope) stay");
    let (h2, h3) = (tnat(&mut a, 2), tnat(&mut a, 3));
    let mut b = 1i64 << 40;
    let p = a.reduce(spec, h2, &mut b).ok().unwrap();
    let r = a.reduce(p, h3, &mut b).ok().unwrap();
    assert_eq!(r, tnat(&mut a, 5));
    // a definition freed by its scope leaves the table too
    a.begin_scope();
    let spec2 = nat_add_spec(&mut a);
    let k = a.stem(spec2);
    assert!(a.register_wasm_morphism(k, prog, 2));
    a.end_scope(&[prog]);
    assert_eq!(a.morphisms.len(), 1);
}

/// `wasm_measure_tree` on the tree programs: graded and native agree; prints the timings
/// (meaningful under `cargo test --release`).
#[test]
fn measure_tree_programs() {
    let mut a = Arena::new();
    let (n200, n300) = (tnat(&mut a, 200), tnat(&mut a, 300));
    let xs = nat_list(&mut a, &(0..200).collect::<Vec<_>>());
    let n150 = tnat(&mut a, 150);
    // a list of 200 forks of leaves: its walk keeps one pending head per item
    let leaves: Vec<u32> = (0..200).map(|_| a.fork(LEAF_ID, LEAF_ID)).collect();
    let flat = a.encode_list(&leaves[..120]);
    let ff = a.ff;
    let cases: Vec<(&str, WFunc, Vec<u32>)> = vec![
        ("wt_nat_add(200, 300)", programs::wt_nat_add(), vec![n200, n300]),
        ("wt_list_rev(200 items)", programs::wt_list_rev(), vec![xs]),
        ("wt_has_tok(200 items, 150)", programs::wt_has_tok(), vec![xs, n150]),
        ("wt_has_tok(120 forks, absent stem)", programs::wt_has_tok(), vec![flat, ff]),
    ];
    for (name, f, args) in cases {
        let prog = a.encode_func(&f);
        let m = a.wasm_measure_tree(prog, &args, &[], u64::MAX, 200).expect("a program");
        let j = m.jit.expect("native run");
        assert!(j.agree, "{name}");
        assert_eq!(m.status, WStatus::Done, "{name}");
        eprintln!("{name}: {} ops, graded {:.0} ns, native {:.0} ns ({:.1}x)", m.ops, m.grade_ns, j.ns, m.grade_ns / j.ns.max(1e-3));
    }
}

// ── egg 0.11 equality saturation & peephole optimizer ──

#[test]
#[cfg(feature = "legacy-egraph")]
fn egraph_word_algebra_and_explanations() {
    use crate::wasm::egraph::{optimize_func, EgraphOpts};
    // ((a + 0) * 2) + (b - b) => (a << 1), with explanation trace and exact parity
    let messy = WFunc {
        arity: 2,
        num_locals: 0,
        mem_words: 0,
        is_tree: false,
        body: vec![
            LGet(0), Const(0), Bin(BinOp::Add), Const(2), Bin(BinOp::Mul),
            LGet(1), LGet(1), Bin(BinOp::Sub), Bin(BinOp::Add),
        ],
    };
    let r = optimize_func(&messy, &EgraphOpts::default());
    assert!(r.changed);
    assert_eq!(r.ops_before, 9);
    assert!(r.ops_after <= 3, "expected <= 3 ops, got {}: {:?}", r.ops_after, r.func.body);
    assert!(!r.explanations.is_empty(), "expected egg explain trace");
    assert!(!r.rules_used.is_empty(), "expected rule names");
    for (a, b) in [(0u64, 0u64), (1, 9), (42, 13), (u64::MAX, 7), (1 << 63, 1)] {
        let g0 = grade::run_graded(&messy, &[a, b], &[], 1000);
        let g1 = grade::run_graded(&r.func, &[a, b], &[], 1000);
        assert_eq!((g0.status, g0.value), (g1.status, g1.value));
        assert!(g1.ops < g0.ops);
    }
}

#[test]
#[cfg(feature = "legacy-egraph")]
fn egraph_preserves_divzero_traps() {
    use crate::wasm::egraph::{optimize_func, EgraphOpts};
    // (a / b) * 0 MUST NOT fold to 0 because b == 0 must still trap with DivZero!
    let traps = WFunc {
        arity: 2,
        num_locals: 0,
        mem_words: 0,
        is_tree: false,
        body: vec![LGet(0), LGet(1), Bin(BinOp::DivU), Const(0), Bin(BinOp::Mul)],
    };
    let r = optimize_func(&traps, &EgraphOpts::default());
    let g0 = grade::run_graded(&traps, &[10, 0], &[], 1000);
    let g1 = grade::run_graded(&r.func, &[10, 0], &[], 1000);
    assert_eq!(g0.status, WStatus::DivZero);
    assert_eq!(g1.status, WStatus::DivZero, "egraph erased DivZero trap: {:?}", r.func.body);
}

#[test]
#[cfg(feature = "legacy-egraph")]
fn egraph_tree_ops_and_peepholes() {
    use crate::wasm::egraph::{optimize_func, EgraphOpts};
    // TChild0(TMkFork(lget 0, TLeaf)) -> lget 0; plus LSet 1; LGet 1 -> LTee 1; plus trailing Ret
    let messy_tree = tfunc(
        1,
        1,
        0,
        vec![
            LGet(0), TLeaf, TMkFork, TChild0,
            LSet(1), LGet(1),
            TLeaf, Drop,
            Ret,
        ],
    );
    let r = optimize_func(&messy_tree, &EgraphOpts::default());
    assert!(r.changed);
    assert!(r.ops_after < r.ops_before, "expected reduction: {} -> {}", r.ops_before, r.ops_after);
    assert!(r.rules_used.iter().any(|x| x == "tchild0_fork"));
    assert!(r.rules_used.iter().any(|x| x == "peephole:lset_lget_to_ltee"));
    let mut a = Arena::new();
    for x in sample_trees(&mut a) {
        let g0 = grade::run_in_arena(&mut a, &messy_tree, &[WVal::Tree(x)], &[], 1000);
        let g1 = grade::run_in_arena(&mut a, &r.func, &[WVal::Tree(x)], &[], 1000);
        assert_eq!((g0.status, g0.value), (g1.status, g1.value));
    }
}

#[test]
#[cfg(feature = "legacy-egraph")]
fn egraph_two_tier_rules_filter() {
    use crate::wasm::egraph::{optimize_func, EgraphOpts, ExtraRule};
    // Dynamic rule: `(add (mul ?x ?x) ?x)` -> `(mul ?x (add ?x 1))` (for testing dynamic rule gating)
    let fn_sq = WFunc {
        arity: 1,
        num_locals: 0,
        mem_words: 0,
        is_tree: false,
        body: vec![LGet(0), Const(3), Bin(BinOp::Xor), Const(3), Bin(BinOp::Xor)],
    };
    let spec_rule = ExtraRule {
        name: "xor_cancel_const".into(),
        lhs: "(xor (xor ?x ?k) ?k)".into(),
        rhs: "?x".into(),
        certified: false,
    };
    // certified_only = true MUST skip speculative rule
    let opts_cert = EgraphOpts { certified_only: true, extra_rules: vec![spec_rule.clone()], ..Default::default() };
    let r_cert = optimize_func(&fn_sq, &opts_cert);
    assert!(r_cert.skipped_rules.iter().any(|s| s.contains("xor_cancel_const")));
    assert_eq!(r_cert.ops_after, 5);
    // certified_only = false applies it and shrinks 5 ops -> 1 op
    let opts_spec = EgraphOpts { certified_only: false, extra_rules: vec![spec_rule], ..Default::default() };
    let r_spec = optimize_func(&fn_sq, &opts_spec);
    assert!(r_spec.changed);
    assert_eq!(r_spec.ops_after, 1);
    assert!(r_spec.rules_used.iter().any(|s| s == "xor_cancel_const"));
}

#[test]
fn tree_tapply_higher_order() {
    use WInstr::*;
    let mut a = Arena::new();
    // succ_fn(x) = fork(leaf, x), compiled from λx. (△ △) x
    let succ_fn = compile(
        &mut a,
        Lam("x", Box::new(Tm::A(Box::new(Tm::A(Box::new(Tr(LEAF_ID)), Box::new(Tr(LEAF_ID)))), Box::new(Var("x"))))),
    );
    let mut b = 10_000i64;
    let two = tnat(&mut a, 2);
    let three = tnat(&mut a, 3);
    assert_eq!(a.reduce(succ_fn, two, &mut b).ok().unwrap(), three);

    // Direct TApply: (f, x) => f(x)
    let wt_app = WFunc { arity: 2, num_locals: 0, mem_words: 0, is_tree: true, body: vec![LGet(0), LGet(1), TApply] };
    let four = tnat(&mut a, 4);
    let five = tnat(&mut a, 5);
    assert_eq!(both_tree(&mut a, &wt_app, &[succ_fn, four]), (WStatus::Done, five));

    // Higher-order List.map(xs, f) in a WTFunc using TApply + reverse-accumulate:
    // args: 0 = xs, 1 = f; locals: 2 = rev_acc (leaf), 3 = out (leaf)
    let wt_map = WFunc {
        arity: 2,
        num_locals: 2,
        mem_words: 0,
        is_tree: true,
        body: vec![
            Loop(vec![
                LGet(0), TTag,
                If(vec![
                    LGet(1), LGet(0), TChild0, TApply, LGet(2), TMkFork, LSet(2),
                    LGet(0), TChild1, LSet(0),
                    Br(1),
                ], vec![]),
            ]),
            Loop(vec![
                LGet(2), TTag,
                If(vec![
                    LGet(2), TChild0, LGet(3), TMkFork, LSet(3),
                    LGet(2), TChild1, LSet(2),
                    Br(1),
                ], vec![]),
            ]),
            LGet(3),
        ],
    };
    let n0 = tnat(&mut a, 0);
    let n1 = tnat(&mut a, 1);
    let n2 = tnat(&mut a, 2);
    let n3 = tnat(&mut a, 3);
    let n5 = tnat(&mut a, 5);
    let n6 = tnat(&mut a, 6);
    let xs = a.encode_list(&[n0, n2, n5]);
    let want = a.encode_list(&[n1, n3, n6]);
    assert_eq!(both_tree(&mut a, &wt_map, &[xs, succ_fn]), (WStatus::Done, want));

    #[cfg(feature = "legacy-egraph")]
    {
        // Verify egraph keeps TApply (never dead-code-eliminated as pure) while folding its args:
        use crate::wasm::egraph::{optimize_func, EgraphOpts};
        let with_redundant = WFunc {
            arity: 2,
            num_locals: 0,
            mem_words: 0,
            is_tree: true,
            body: vec![LGet(0), LGet(1), TLeaf, TMkFork, TChild0, TApply],
        };
        let opt = optimize_func(&with_redundant, &EgraphOpts::default());
        assert!(opt.changed);
        assert_eq!(opt.func.body, vec![LGet(0), LGet(1), TApply]);
    }
}

// ── Milestone A2: WModule / WTModule + direct WCall ──

#[test]
fn module_word_calls_and_recursion() {
    use crate::wasm::{emit, WModule};
    let mut a = Arena::new();
    // Recursive fib(n) using self-call Call(0): if n < 2 { n } else { fib(n-1) + fib(n-2) }
    let fib_fn = func(
        1,
        0,
        0,
        vec![
            LGet(0), Const(2), Bin(BinOp::LtU),
            If(
                vec![LGet(0), Ret],
                vec![],
            ),
            LGet(0), Const(1), Bin(BinOp::Sub), Call(0),
            LGet(0), Const(2), Bin(BinOp::Sub), Call(0),
            Bin(BinOp::Add),
        ],
    );
    let m = WModule::single(fib_fn.clone());
    let mut jit = WasmJit::new().unwrap();
    let id = jit.compile_module(&m).unwrap();
    let expected = [0u64, 1, 1, 2, 3, 5, 8, 13, 21, 34, 55];
    for (n, &want) in expected.iter().enumerate() {
        let g = grade::run_module_graded(&m, &[n as u64], &[], 1_000_000);
        let (js, jv) = jit.run(id, &[n as u64], &mut []);
        assert_eq!((g.status, g.value), (WStatus::Done, want), "graded fib({n})");
        assert_eq!((js, jv), (WStatus::Done, want), "jit fib({n})");
    }
    let wasm_bytes = emit::emit_module_bytes(&m).unwrap();
    assert!(wasm_bytes.starts_with(b"\0asm\x01\0\0\0"));

    // Multi-function WModule: fn 0 = add_pair(x, y) = x + y; fn 1 (entry) = sq_sum(a, b) = add_pair(a*a, b*b)
    let f_add = func(2, 0, 0, vec![LGet(0), LGet(1), Bin(BinOp::Add)]);
    let f_entry = func(
        2,
        0,
        0,
        vec![
            LGet(0), LGet(0), Bin(BinOp::Mul),
            LGet(1), LGet(1), Bin(BinOp::Mul),
            Call(0),
        ],
    );
    let mod2 = WModule { fns: vec![f_add, f_entry], entry: 1, is_tree: false };
    let h = a.encode_module(&mod2);
    assert_eq!(a.decode_module(h).as_ref(), Some(&mod2), "WModule round-trip");
    let meas = a.wasm_measure(h, &[3, 4], &[], 10_000, 10).unwrap();
    assert_eq!((meas.graded.status, meas.graded.value), (WStatus::Done, 25));
    let jm = meas.jit.unwrap();
    assert!(jm.agree && jm.value == 25);
    assert!(meas.wasm_bytes_len.unwrap() > 20);
}

#[test]
fn module_tree_recursive_and_morphism() {
    use crate::wasm::WModule;
    let mut a = Arena::new();
    // fn 0 (helper): mk_succ(n) = fork(leaf, n)
    let f_succ = tfunc(1, 0, 0, vec![TLeaf, LGet(0), TMkFork]);
    // fn 1 (entry, recursive): nat_add(a, b) = if tag(a) == 0 { b } else { mk_succ(nat_add(child1(a), b)) }
    let f_add = tfunc(
        2,
        0,
        0,
        vec![
            LGet(0), TTag,
            If(
                vec![LGet(0), TChild1, LGet(1), Call(1), Call(0), Ret],
                vec![LGet(1), Ret],
            ),
        ],
    );
    let m = WModule { fns: vec![f_succ, f_add], entry: 1, is_tree: true };
    let prog = a.encode_module(&m);
    assert_eq!(a.decode_module(prog).as_ref(), Some(&m), "WTModule round-trip");

    let n7 = tnat(&mut a, 7);
    let n9 = tnat(&mut a, 9);
    let n16 = tnat(&mut a, 16);
    let meas = a.wasm_measure_tree(prog, &[n7, n9], &[], 100_000, 20).unwrap();
    assert_eq!((meas.status, meas.value), (WStatus::Done, n16));
    let jm = meas.jit.unwrap();
    assert!(jm.agree && jm.value == n16);

    // Register the multi-function WTModule as a native morphism on Nat.add!
    let spec = nat_add_spec(&mut a);
    assert!(a.register_wasm_morphism(spec, prog, 2));
    let h12 = tnat(&mut a, 12);
    let h30 = tnat(&mut a, 30);
    let h42 = tnat(&mut a, 42);
    let hits0 = a.morphisms.hits;
    let mut b = 1i64 << 30;
    let p = a.reduce(spec, h12, &mut b).ok().unwrap();
    let r = a.reduce(p, h30, &mut b).ok().unwrap();
    assert_eq!(r, h42);
    assert_eq!(a.morphisms.hits, hits0 + 1);
}

#[test]
fn module_call_traps_and_depth_guard() {
    use crate::wasm::WModule;
    let mut a = Arena::new();
    // 1. Infinite recursion traps cleanly at MAX_CALL_DEPTH in both graded and JIT (no stack overflow!)
    let inf = func(1, 0, 0, vec![LGet(0), Call(0)]);
    let m_inf = WModule::single(inf);
    let h_inf = a.encode_module(&m_inf);
    let g = grade::run_module_graded(&m_inf, &[1], &[], 1_000_000);
    assert_eq!(g.status, WStatus::Trap);
    let (js, jv, _) = a.wasm_run_jit(h_inf, &[1], &[]).unwrap();
    assert_eq!((js, jv), (WStatus::Trap, 0));

    // 2. Callee DivZero propagates out through caller without clobbering status
    let f_div = func(2, 0, 0, vec![LGet(0), LGet(1), Bin(BinOp::DivU)]);
    let f_call = func(2, 0, 0, vec![LGet(0), LGet(1), Call(0), Const(1), Bin(BinOp::Add)]);
    let m_div = WModule { fns: vec![f_div, f_call], entry: 1, is_tree: false };
    let h_div = a.encode_module(&m_div);
    let meas = a.wasm_measure(h_div, &[10, 0], &[], 10_000, 1).unwrap();
    assert_eq!(meas.graded.status, WStatus::DivZero);
    let jm = meas.jit.unwrap();
    assert!(jm.agree && jm.status == WStatus::DivZero);

    #[cfg(feature = "legacy-egraph")]
    {
        // 3. Optimize a multi-function module via egraph
        let messy_helper = func(1, 0, 0, vec![LGet(0), Const(0), Bin(BinOp::Add)]);
        let messy_entry = func(1, 0, 0, vec![LGet(0), Const(1), Bin(BinOp::Mul), Call(0)]);
        let m_messy = WModule { fns: vec![messy_helper, messy_entry], entry: 1, is_tree: false };
        let h_messy = a.encode_module(&m_messy);
        let (h_opt, rep) = a.wasm_egraph_optimize(h_messy, &crate::wasm::egraph::EgraphOpts::default()).unwrap();
        assert!(rep.changed && rep.ops_after < rep.ops_before);
        let m0 = a.wasm_measure(h_messy, &[42], &[], 1000, 1).unwrap();
        let m1 = a.wasm_measure(h_opt, &[42], &[], 1000, 1).unwrap();
        assert_eq!((m0.graded.status, m0.graded.value), (m1.graded.status, m1.graded.value));
    }
}

#[test]
fn tconst_grade_jit_egraph_and_roundtrip() {
    use crate::wasm::WInstr::TConst;
    let mut a = Arena::new();
    let tag_some = a.string_tree("Some");
    let tag_none = a.string_tree("None");
    let f = tfunc(
        1,
        0,
        0,
        vec![
            LGet(0),
            TChild0,
            TConst(tag_some),
            TEq,
            If(vec![LGet(0), TChild1], vec![TConst(tag_none), TLeaf, TMkFork]),
        ],
    );
    let h = a.encode_func(&f);
    assert_eq!(a.decode_func(h).as_ref(), Some(&f), "TConst encode/decode round-trip");

    let n7 = tnat(&mut a, 7);
    let some7 = a.fork(tag_some, n7);
    let none = a.fork(tag_none, LEAF_ID);
    assert_eq!(both_tree(&mut a, &f, &[some7]), (WStatus::Done, n7));
    assert_eq!(both_tree(&mut a, &f, &[none]), (WStatus::Done, none));

    #[cfg(feature = "legacy-egraph")]
    {
        // E-graph lifts & lowers TConst cleanly (and simplifies `(tchild0 (tmkfork (tconst tag_some) x))` -> `(tconst tag_some)`)
        let messy = tfunc(1, 0, 0, vec![TConst(tag_some), LGet(0), TMkFork, TChild0]);
        let hm = a.encode_func(&messy);
        let (hopt, rep) = a.wasm_egraph_optimize(hm, &crate::wasm::egraph::EgraphOpts::default()).unwrap();
        assert!(rep.changed && rep.ops_after < rep.ops_before);
        let opt_fn = a.decode_func(hopt).unwrap();
        assert_eq!(both_tree(&mut a, &opt_fn, &[n7]), (WStatus::Done, tag_some));
    }
}

#[test]
fn memo_aware_recursive_morphism_handles_shared_dag() {
    use crate::wasm::WModule;
    let mut a = Arena::new();
    // Recursive `occurs(haystack, needle)` over shared binary trees:
    // if haystack == needle => tt; else if tag(haystack) == 1 => occurs(child0, needle);
    // else if tag(haystack) == 2 => if occurs(child0, needle) == tt => tt else occurs(child1, needle); else ff.
    let f_occurs = tfunc(
        2,
        0,
        0,
        vec![
            LGet(0),
            LGet(1),
            TEq,
            If(
                vec![TLeaf],
                vec![
                    LGet(0),
                    TTag,
                    Const(1),
                    Bin(BinOp::Eq),
                    If(
                        vec![LGet(0), TChild0, LGet(1), Call(0)],
                        vec![
                            LGet(0),
                            TTag,
                            Const(2),
                            Bin(BinOp::Eq),
                            If(
                                vec![
                                    LGet(0),
                                    TChild0,
                                    LGet(1),
                                    Call(0),
                                    TTag,
                                    Const(0),
                                    Bin(BinOp::Eq),
                                    If(vec![TLeaf], vec![LGet(0), TChild1, LGet(1), Call(0)]),
                                ],
                                vec![TLeaf, TMkStem],
                            ),
                        ],
                    ),
                ],
            ),
        ],
    );
    let m = WModule::single(f_occurs);
    let prog = a.encode_module(&m);
    // Build a depth-24 shared DAG (2^24 = 16.7M expanded paths, only 25 distinct nodes!)
    let mut dag = LEAF_ID;
    for _ in 0..24 {
        dag = a.fork(dag, dag);
    }
    let s1 = a.stem(LEAF_ID);
    let missing = a.stem(s1);
    let spec = a.fork(LEAF_ID, s1); // dummy handle to register morphism on
    assert!(a.register_wasm_morphism(spec, prog, 2));

    let t0 = std::time::Instant::now();
    let mut budget = 1i64 << 30;
    let p = a.reduce(spec, dag, &mut budget).ok().unwrap();
    let r = a.reduce(p, missing, &mut budget).ok().unwrap();
    let elapsed_ms = t0.elapsed().as_millis();
    assert_eq!(r, a.ff, "missing needle not found in depth-24 shared DAG");
    assert!(elapsed_ms < 500, "memoized recursive DAG walk must stay O(|DAG|), took {elapsed_ms} ms");

    // Second identical call hits the top-level apply memo table directly!
    let memo_hits_before = a.counters.memo_hits;
    let r2 = a.reduce(p, missing, &mut budget).ok().unwrap();
    assert_eq!(r2, a.ff);
    assert!(a.counters.memo_hits > memo_hits_before, "repeat morphism call must hit apply memo");
}

#[test]
fn f64_byte_and_simd_three_way_graded_jit_v8() {
    use crate::wasm::{UnaryOp, VBinOp, VUnOp};

    let mut j = jit();

    // 1. Scalar f64 + UnaryOp: hypot(a, b) = sqrt(a*a + b*b), round-tripped through trees
    let f_hypot = func(
        2,
        0,
        0,
        vec![
            LGet(0), LGet(0), Bin(BinOp::FMul),
            LGet(1), LGet(1), Bin(BinOp::FMul),
            Bin(BinOp::FAdd),
            Un(UnaryOp::FSqrt),
        ],
    );
    let g1 = both(&mut j, &f_hypot, &[3.0f64.to_bits(), 4.0f64.to_bits()], &[]);
    assert_eq!(f64::from_bits(g1.value), 5.0);

    // 2. SIMD f64x2 + bitmask + VLoad/VStore + I8Swizzle
    let f_simd = func(
        0,
        0,
        6,
        vec![
            // v0 = mem[0..2] = [3.0, 4.0], v1 = mem[2..4] = [4.0, 3.0]
            Const(0), VLoad { reg: 0, off: 0 },
            Const(2), VLoad { reg: 1, off: 0 },
            // v2 = v0*v0 + v1*v1 = [25.0, 25.0]; v3 = sqrt(v2) = [5.0, 5.0]
            VBin { op: VBinOp::F64Mul, dst: 2, a: 0, b: 0 },
            VBin { op: VBinOp::F64Mul, dst: 3, a: 1, b: 1 },
            VBin { op: VBinOp::F64Add, dst: 2, a: 2, b: 3 },
            VUn { op: VUnOp::F64Sqrt, dst: 3, src: 2 },
            Const(4), VStore { reg: 3, off: 0 },
            // v4 = splat(5.0), v5 = (v3 <= v4) -> bitmask == 3
            Const(5.0f64.to_bits()), VSplatF64(4),
            VBin { op: VBinOp::F64Le, dst: 5, a: 3, b: 4 },
            VBitmask { wide: false, reg: 5 },
        ],
    );
    let mem_init = [
        3.0f64.to_bits(), 4.0f64.to_bits(),
        4.0f64.to_bits(), 3.0f64.to_bits(),
        0, 0,
    ];
    let g2 = both(&mut j, &f_simd, &[], &mem_init);
    assert_eq!(g2.value, 3);
    assert_eq!(f64::from_bits(g2.mem[4]), 5.0);
    assert_eq!(f64::from_bits(g2.mem[5]), 5.0);

    // 3. I8Swizzle + Load8U / Store8: reverse 16 bytes in one SIMD instruction!
    let f_rev16 = func(
        0,
        0,
        4,
        vec![
            Const(0), VLoad { reg: 0, off: 0 },
            Const(2), VLoad { reg: 1, off: 0 },
            VBin { op: VBinOp::I8Swizzle, dst: 2, a: 0, b: 1 },
            Const(0), VStore { reg: 2, off: 0 },
            Const(1), Const(0), Load8U(0), Store8(0),
            Const(1), Load8U(0),
        ],
    );
    let ascii_lo = u64::from_le_bytes(*b"ABCDEFGH");
    let ascii_hi = u64::from_le_bytes(*b"IJKLMNOP");
    let idx_lo = u64::from_le_bytes([15, 14, 13, 12, 11, 10, 9, 8]);
    let idx_hi = u64::from_le_bytes([7, 6, 5, 4, 3, 2, 1, 0]);
    let g3 = both(&mut j, &f_rev16, &[], &[ascii_lo, ascii_hi, idx_lo, idx_hi]);
    assert_eq!(g3.value, b'P' as u64);

    // Tree encode/decode round-trip for f64 + SIMD + Load8U/Store8
    let mut a = Arena::new();
    for f in [&f_hypot, &f_simd, &f_rev16] {
        let h = a.encode_func(f);
        assert_eq!(a.decode_func(h).as_ref(), Some(f));
    }

    // Verify all 3 also run identically in V8 WebAssembly SIMD!
    let dir = std::env::temp_dir().join(format!("wasm-simd-v8-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let cases = [
        (&f_hypot, vec![3.0f64.to_bits(), 4.0f64.to_bits()], vec![]),
        (&f_simd, vec![], mem_init.to_vec()),
        (&f_rev16, vec![], vec![ascii_lo, ascii_hi, idx_lo, idx_hi]),
    ];
    for (i, (f, args, mem)) in cases.iter().enumerate() {
        let p = dir.join(format!("{i}.wasm"));
        std::fs::write(&p, emit::emit_wasm_bytes(f).unwrap()).unwrap();
        let js = format!(
            "const fs=require('fs');const m=new WebAssembly.Instance(new WebAssembly.Module(fs.readFileSync({:?})),{{}});const v=m.exports.memory?new BigUint64Array(m.exports.memory.buffer):null;const init={:?};if(v)init.forEach((w,i)=>v[i]=BigInt(w));const r=BigInt.asUintN(64,m.exports.run(...{:?}.map(BigInt)));console.log(m.exports.status()+' '+r);",
            p.to_str().unwrap(),
            mem.iter().map(u64::to_string).collect::<Vec<_>>(),
            args.iter().map(u64::to_string).collect::<Vec<_>>(),
        );
        let out = std::process::Command::new("node").arg("-e").arg(js).output().unwrap();
        assert!(out.status.success(), "v8 simd case {i}: {}", String::from_utf8_lossy(&out.stderr));
        let g = grade::run_graded(f, args, mem, u64::MAX);
        assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), format!("{} {}", g.status.code(), g.value));
    }
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn wasm_atomics_and_multithreading_parity() {
    use crate::wasm::{parallel, AtomicRmwOp, WModule};
    use BinOp::*;
    use WInstr::*;

    // 1. All atomic instructions round-trip through trees & match Graded == Cranelift == V8 Shared Wasm!
    let f_atomics = func(
        0,
        1,
        4,
        vec![
            Const(0), Const(10), AtomicStore(0),
            AtomicFence,
            Const(0), Const(5), AtomicRmw { op: AtomicRmwOp::Add, off: 0 }, Drop,
            Const(0), Const(3), AtomicRmw { op: AtomicRmwOp::Sub, off: 0 }, Drop,
            Const(0), Const(0xff), AtomicRmw { op: AtomicRmwOp::And, off: 0 }, Drop,
            Const(0), Const(0x10), AtomicRmw { op: AtomicRmwOp::Or, off: 0 }, Drop,
            Const(0), Const(0x04), AtomicRmw { op: AtomicRmwOp::Xor, off: 0 }, Drop,
            // Now mem[0] == ((10 + 5 - 3) & 0xff | 0x10) ^ 0x04 == (12 | 16) ^ 4 == 28 ^ 4 == 24
            Const(0), Const(24), Const(99), AtomicCmpxchg(0), LSet(0), // old = 24, mem[0] = 99
            Const(0), Const(100), AtomicRmw { op: AtomicRmwOp::Xchg, off: 0 }, // returns 99, mem[0] = 100
            LGet(0), Bin(Add), // 99 + 24 = 123
            Const(0), AtomicLoad(0), Bin(Add), // 123 + 100 = 223
        ],
    );
    let mut j = WasmJit::new().unwrap();
    let g = both(&mut j, &f_atomics, &[], &[0, 0, 0, 0]);
    assert_eq!(g.value, 223);
    assert_eq!(g.mem[0], 100);

    // Tree encode/decode round-trip
    let mut a = Arena::new();
    let h = a.encode_func(&f_atomics);
    assert_eq!(a.decode_func(h).as_ref(), Some(&f_atomics));

    // Verify emitted shared-memory Wasm Threads (`0xfe`) binary instantiates and runs in V8 with SharedArrayBuffer!
    let shared_bytes = emit::emit_module_shared_bytes(&WModule::single(f_atomics.clone()), Some(4)).unwrap();
    let dir = std::env::temp_dir().join(format!("wasm-mt-v8-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let p = dir.join("atomics.wasm");
    std::fs::write(&p, &shared_bytes).unwrap();
    let js = format!(
        "const fs=require('fs');const mem=new WebAssembly.Memory({{initial:1,maximum:4,shared:true}});const m=new WebAssembly.Instance(new WebAssembly.Module(fs.readFileSync({:?})),{{env:{{memory:mem}}}});const r=BigInt.asUintN(64,m.exports.run());const v=new BigUint64Array(mem.buffer)[0];console.log(m.exports.status()+' '+r+' '+v);",
        p.to_str().unwrap(),
    );
    let out = std::process::Command::new("node").arg("-e").arg(js).output().unwrap();
    assert!(out.status.success(), "v8 shared atomics: {}", String::from_utf8_lossy(&out.stderr));
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), "0 223 100");
    let _ = std::fs::remove_dir_all(&dir);

    // 2. Real 8-thread contention test: each thread does 10,000 atomic adds to mem[0] + CAS max(tid+1) into mem[1]!
    // args: (tid=0, num_threads=1, iters=2); locals: i=3, old=4, want=5
    let f_mt = func(
        3,
        3,
        4,
        vec![
            Const(0), LSet(3),
            Block(vec![Loop(vec![
                LGet(3), LGet(2), Bin(LtU),
                If(vec![], vec![Br(2)]),
                Const(0), Const(1), AtomicRmw { op: AtomicRmwOp::Add, off: 0 }, Drop,
                LGet(3), Const(1), Bin(Add), LSet(3),
                Br(0),
            ])]),
            // CAS loop: mem[1] = max(mem[1], (tid + 1) * 10)
            LGet(0), Const(1), Bin(Add), Const(10), Bin(Mul), LSet(5),
            Block(vec![Loop(vec![
                Const(1), AtomicLoad(0), LSet(4),
                LGet(4), LGet(5), Bin(LtU),
                If(vec![], vec![Br(2)]),
                Const(1), LGet(4), LGet(5), AtomicCmpxchg(0), LGet(4), Bin(Eq),
                BrIf(1),
                Br(0),
            ])]),
            LGet(0),
        ],
    );
    let pr = parallel::run_parallel_module(&WModule::single(f_mt), 8, &[10_000], &[0, 0, 0, 0]).unwrap();
    assert_eq!(pr.status, WStatus::Done);
    assert_eq!(pr.values, vec![0, 1, 2, 3, 4, 5, 6, 7]);
    assert_eq!(pr.mem[0], 80_000);
    assert_eq!(pr.mem[1], 80);
}

#[test]
fn wasm_eval_batch_parallel_parity() {
    use crate::wasm::BinOp::*;
    use crate::wasm::WInstr::*;
    use crate::wasm::WModule;
    // f(x, y) = (x * x + y * 3) ^ (x + 7)
    let f = func(
        2,
        0,
        0,
        vec![
            LGet(0), LGet(0), Bin(Mul),
            LGet(1), Const(3), Bin(Mul), Bin(Add),
            LGet(0), Const(7), Bin(Add), Bin(Xor),
        ],
    );
    let mut a = Arena::new();
    let h = a.encode_func(&f);
    let batches: Vec<Vec<u64>> = (0..500u64).map(|i| vec![i, i * 2 + 1]).collect();
    let res = a.wasm_eval_batch_parallel(h, &batches, &[], 8).unwrap();
    assert_eq!(res.values.len(), 500);
    for (i, &val) in res.values.iter().enumerate() {
        let x = i as u64;
        let y = x * 2 + 1;
        let want = (x.wrapping_mul(x).wrapping_add(y.wrapping_mul(3))) ^ x.wrapping_add(7);
        assert_eq!(res.statuses[i], WStatus::Done);
        assert_eq!(val, want);
    }
    let _ = WModule::single(f);
}

#[test]
fn io_ticks_keep_the_continuation_and_reclaim_discarded_input() {
    use crate::io::MemoryIoHost;

    fn run(interval: u32) -> u32 {
        let mut a = Arena::new();
        let prior = a.encode_disp_string("caller handle");
        let pure = a.encode_disp_string("Pure");
        let op = a.encode_disp_string("Op");
        let io = a.encode_disp_string("IO");
        let line = a.encode_disp_string("read_line");
        let read = a.fork(io, line);
        let runtime = a.encode_disp_string("Runtime");
        let gc = a.encode_disp_string("gc_tick");
        let tick = a.fork(runtime, gc);
        let unit = a.fork(LEAF_ID, LEAF_ID);
        let pair = |l, r| ap2(Tr(LEAF_ID), l, r);
        let request = |tag, k| pair(Tr(op), pair(Tr(tag), pair(Tr(unit), k)));
        let mut body = pair(Tr(pure), Var("saved"));
        for _ in 0..3 {
            body = request(tick, lam("_", body));
            body = request(read, lam("_", body));
        }
        let root = compile(&mut a, request(read, lam("saved", body)));
        let mut host = MemoryIoHost::default();
        host.stdin_lines = vec!["live".into(), "a".repeat(1600), "b".repeat(1600), "c".repeat(1600)];
        let result = a.exec_disp_io_with_interval(root, &mut host, 7, 1 << 30, interval).unwrap();
        assert_eq!(result.performed, 7);
        assert_eq!(a.decode_disp_string(result.exit_tree).as_deref(), Some("live"));
        assert_eq!(a.decode_disp_string(prior).as_deref(), Some("caller handle"));
        a.node_count() - a.free_count()
    }

    assert!(run(1) + 3 * 1600 <= run(u32::MAX));
}

#[test]
fn rust_io_executor_memory_capabilities_os_and_replay() {
    use crate::io::{
        is_path_within_roots, normalize_virtual_path, CapabilityGuardedHost, IoCapabilities,
        IoError, IoHost, MemoryIoHost, OsIoHost, RecordingIoHost, ReplayIoHost,
    };

    // 1. Cross-platform path normalization (POSIX + Windows + traversal escape)
    assert_eq!(normalize_virtual_path("/a/b/../c/./d.txt"), "/a/c/d.txt");
    assert_eq!(normalize_virtual_path(r"C:\Users\alice\..\bob\file.txt"), "/C:/Users/bob/file.txt");
    assert!(is_path_within_roots("/sandbox/sub/a.txt", &["/sandbox".into()]));
    assert!(!is_path_within_roots("/sandbox/../etc/passwd", &["/sandbox".into()]));
    assert!(is_path_within_roots(r"C:\work\proj\a.txt", &["C:/work".into()]));
    assert!(!is_path_within_roots(r"C:\work\..\secret.txt", &["C:/work".into()]));

    // 2. Build a Disp Eff program in Arena:
    //    Op(pair("IO","read_line"), unit, \line ->
    //      Op(pair("FS","write_file"), pair("/app/out.txt", line), \_ ->
    //        Op(pair("IO","print"), line, \_ -> Pure(line))))
    let mut a = Arena::new();
    let str_pure = a.encode_disp_string("Pure");
    let str_op = a.encode_disp_string("Op");
    let tag_read = {
        let e = a.encode_disp_string("IO");
        let o = a.encode_disp_string("read_line");
        a.fork(e, o)
    };
    let tag_print = {
        let e = a.encode_disp_string("IO");
        let o = a.encode_disp_string("print");
        a.fork(e, o)
    };
    let tag_write = {
        let e = a.encode_disp_string("FS");
        let o = a.encode_disp_string("write_file");
        a.fork(e, o)
    };
    let path_h = a.encode_disp_string("/app/out.txt");
    let unit = a.fork(LEAF_ID, LEAF_ID);
    let pair_tm = |l: Tm, r: Tm| ap2(Tr(LEAF_ID), l, r); // fork(l, r) = △ l r

    let prog_tm = pair_tm(
        Tr(str_op),
        pair_tm(
            Tr(tag_read),
            pair_tm(
                Tr(unit),
                lam(
                    "line",
                    pair_tm(
                        Tr(str_op),
                        pair_tm(
                            Tr(tag_write),
                            pair_tm(
                                pair_tm(Tr(path_h), Var("line")),
                                lam(
                                    "_w",
                                    pair_tm(
                                        Tr(str_op),
                                        pair_tm(
                                            Tr(tag_print),
                                            pair_tm(
                                                Var("line"),
                                                lam("_p", pair_tm(Tr(str_pure), Var("line"))),
                                            ),
                                        ),
                                    ),
                                ),
                            ),
                        ),
                    ),
                ),
            ),
        ),
    );
    let root = compile(&mut a, prog_tm);

    // 3. Default stdio-only capability rejects FS/write_file
    let mut mem_denied = MemoryIoHost::default();
    mem_denied.stdin_lines = vec!["hello rust io".into()];
    let mut guarded_denied = CapabilityGuardedHost::new(mem_denied, IoCapabilities::default_stdio(), "/app");
    let err = a.exec_disp_io(root, &mut guarded_denied, 1000, 1i64 << 30).unwrap_err();
    assert!(matches!(err, IoError::CapabilityDenied { .. }));

    // 4. Scoped FS write root succeeds + records trace
    let mut mem = MemoryIoHost::default();
    mem.stdin_lines = vec!["hello rust io".into()];
    let mut caps = IoCapabilities::default_stdio();
    caps.fs_write_roots = vec!["/app".into()];
    let guarded = CapabilityGuardedHost::new(mem, caps, "/app");
    let mut rec = RecordingIoHost::new(guarded);
    let res = a.exec_disp_io(root, &mut rec, 1000, 1i64 << 30).unwrap();
    assert_eq!(res.performed, 3);
    assert_eq!(res.exit_code, 0);
    assert_eq!(a.decode_disp_string(res.exit_tree).as_deref(), Some("hello rust io"));
    assert_eq!(rec.inner.inner.stdout_text(), "hello rust io\n");
    assert_eq!(rec.inner.inner.files.get("/app/out.txt").map(String::as_str), Some("hello rust io"));

    // 5. Offline replay reproduces identical result with zero real IO
    let mut replay = ReplayIoHost::new(rec.trace.clone(), "memory");
    let res_rep = a.exec_disp_io(root, &mut replay, 1000, 1i64 << 30).unwrap();
    assert_eq!(res_rep.performed, 3);
    assert_eq!(a.decode_disp_string(res_rep.exit_tree).as_deref(), Some("hello rust io"));
    assert_eq!(replay.remaining(), 0);

    // 6. Real OsIoHost sandboxed to a temp directory
    let tmp = std::env::temp_dir().join(format!("disp-rust-io-test-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&tmp);
    std::fs::create_dir_all(&tmp).unwrap();
    let os_host = OsIoHost::new(Some(tmp.clone()), true, Some(vec!["os line".into()]));
    let mut os_caps = IoCapabilities::default_stdio();
    os_caps.fs_write_roots = vec![tmp.to_string_lossy().into_owned()];
    os_caps.fs_read_roots = vec![tmp.to_string_lossy().into_owned()];
    let mut os_guarded = CapabilityGuardedHost::new(os_host, os_caps, tmp.to_string_lossy().into_owned());
    // Note: test direct trait calls via OsIoHost
    let p = tmp.join("written.txt").to_string_lossy().into_owned();
    os_guarded.write_file(&p, "hello os").unwrap();
    assert_eq!(os_guarded.read_file(&p).unwrap(), "hello os");
    assert!(matches!(os_guarded.read_file("/etc/passwd"), Err(IoError::CapabilityDenied { .. })));
    let _ = std::fs::remove_dir_all(&tmp);
}

#[test]
fn binary_dag_compression_and_strict_kernel_gate() {
    let mut a = Arena::new();
    // Build a shared DAG tree + a valid WTFunc morphism (`prog` = identity on tree arg)
    let mut t = LEAF_ID;
    for i in 0..40 {
        let s = a.encode_disp_string(&format!("node-{i}-payload"));
        t = a.fork(s, t);
    }
    let fk = a.fork(LEAF_ID, LEAF_ID);
    let spec = a.stem(fk);
    let prog = a.encode_func(&programs::wt_nat_dbl());
    let root = a.fork(spec, t);

    let ascii = crate::dump_disp_dag_image(&mut a, root, &[(spec, prog, 1)]);
    let bin = crate::dump_disp_dag_bytes(&mut a, root, &[(spec, prog, 1, false)], false);
    // Binary delta-LEB128 DAG must be substantially smaller than ASCII DISP_DAG_V1
    assert!(
        bin.len() * 2 < ascii.len(),
        "expected binary DAG ({} B) to be >2x smaller than ASCII ({} B)",
        bin.len(),
        ascii.len()
    );

    // Non-strict load registers the uncertified morphism; strict load refuses it
    let mut b_norm = Arena::new();
    let r_norm = crate::load_disp_dag_bytes(&mut b_norm, &bin, false).unwrap();
    assert_eq!(b_norm.morphisms.len(), 1);
    let mut b_strict = Arena::new();
    let r_strict = crate::load_disp_dag_bytes(&mut b_strict, &bin, true).unwrap();
    assert_eq!(b_strict.morphisms.len(), 0);
    assert_eq!(crate::dump_disp_dag_image(&mut b_norm, r_norm, &[]), crate::dump_disp_dag_image(&mut b_strict, r_strict, &[]));

    // Certified morphism IS registered even under strict_kernel = true
    let bin_cert = crate::dump_disp_dag_bytes(&mut a, root, &[(spec, prog, 1, true)], false);
    let mut b_cert = Arena::new();
    let _ = crate::load_disp_dag_bytes(&mut b_cert, &bin_cert, true).unwrap();
    assert_eq!(b_cert.morphisms.len(), 1);

    // Packed trailer round-trip strips cleanly on re-pack
    let stub = b"FAKE_STUB_BYTES_0123456789";
    let packed1 = crate::pack_embedded_binary(stub, &["ALLOW_READ .".into(), "STRICT_KERNEL".into()], &bin_cert);
    assert_eq!(crate::strip_embedded_stub_bytes(&packed1), stub);
    let packed2 = crate::pack_embedded_binary(&packed1, &["ALLOW_ALL_IO".into()], &bin);
    assert_eq!(crate::strip_embedded_stub_bytes(&packed2), stub);
}
