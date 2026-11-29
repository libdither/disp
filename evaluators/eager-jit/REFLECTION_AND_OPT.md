# Continuous Optimization While Maintaining Self-Reflection

This is the central design tension for a tree-calculus JIT: **in tree calculus, programs are data, and any program can inspect the exact binary-tree structure of any other program.** How do you continuously recompile and optimize hot code without breaking reflection?

---

## 1. The paradox: reflection makes contextual equivalence trivial

In a standard λ-calculus, a compiler can freely replace `f` with a faster extensionally-equal `f'` (say, `nat_add_spec` with `nat_add_fast`) because callers can only *apply* `f`.

In a reflective calculus, that freedom disappears. Mitchell Wand proved that adding a primitive that inspects syntax collapses contextual equivalence to literal structural identity:

> "two terms in the language are contextually equivalent iff they are alpha-congruent." — [Wand 1998, abstract](https://www.khoury.northeastern.edu/home/wand/pubs.html#Wand98)

John Shutt generalized this: for any set $S$ of objects that programs can structurally take apart, ["equivalence of objects in S is trivial"](https://dcreager.net/pdf/Shutt2010.pdf#page=354). In disp's binder-free tree calculus, `triage` decomposes any normal-form tree ([Jay 2021, p. 40](https://raw.githubusercontent.com/barry-jay-personal/tree-calculus/master/tree_book.pdf#page=40)) and `tree_eq` compares structure directly, so **contextual equivalence = `tree_eq`** (the exact crux analyzed in [`research/OPTIMIZER.typ`](../../research/OPTIMIZER.typ) §6 and [`FOUNDATIONS.md`](../../FOUNDATIONS.md) §7).

Concretely, in disp:

```disp
// Suppose f and g compute the exact same function on Nat,
// e.g. Nat.add's recursive spec vs. a single-triage fast version.
// A reflective observer can still distinguish them immediately:
let same_tree : Bool := tree_eq(f, g)
let top_is_fork : Bool := is_fork(f)
let left_branch : Tree := triage(t, {c} => c, {l, _r} => l, f)
```

If an optimizer silently replaces `f`'s tree with `g`'s tree, or compiles `f` into an opaque machine-code closure and throws away its tree, **self-reflection breaks**.

---

## 2. The resolution: three distinct layers of optimization

The key insight is that **"optimizing how a tree executes"** and **"replacing a tree with a different tree"** are *completely different operations*. Separating them gives us continuous native-speed optimization with **zero loss of self-reflection**, plus a clean boundary for tree-changing semantic optimizations.

```text
┌──────────────────────────────────────────────────────────────────────┐
│ Layer 3: Semantic / Tree-Level Rewriting (visible to reflection)     │
│   e.g. `guard(fn2_equiv_guard(Nat, Nat))` + `.opt.disp` overlays     │
│   Changes the tree itself, so MUST be explicitly licensed (`~_T`).   │
├──────────────────────────────────────────────────────────────────────┤
│ Layer 2: Virtualization + Lazy Materialization (invisible)           │
│   Partial Escape Analysis keeps transient forks/stems/Nats in regs;  │
│   materializes exact hash-consed `u32` handles on escape or deopt.   │
├──────────────────────────────────────────────────────────────────────┤
│ Layer 1: Side-Table Continuous JIT (invisible)                       │
│   Canonical tree `h: u32` NEVER changes.                             │
│   Compiled native code lives in `code_table[h]` and is continuously  │
│   re-tiered / re-specialized behind atomic entry-point swaps.        │
└──────────────────────────────────────────────────────────────────────┘
```

### Layer 1 — Observation-transparent continuous JIT (dual representation via side table)

In `eager-jit`, **every value in the universe stays an ordinary canonical hash-consed `u32` handle in the `Arena`**. Compiled machine code is *never* a new value tag and *never* mutates a tree node. Instead, it lives in a side table:

```text
Arena:
  nodes[h]  -> packed u64: Leaf | Stem(c) | Fork(l, r)     // THE canonical tree (immutable)

JitCache (side table, purely derived):
  code[h]   -> TieredEntry { tier, heat, fn_ptr, specializations, deps }
```

Look at what happens under both operations a program can perform on `h`:

- **Execution (`apply(h, x)`):** if `code[h]` has a compiled entry point (or a specialization matching `x`'s shape), call the native machine code directly!
- **Reflection (`triage(..., h)`, `tree_eq(h, y)`, `dumpTernary(h)`, passing `h` to `m_advance`):** reads `arena.nodes[h]` directly — the exact, untouched canonical binary tree.

This gives **continuous optimization for free**:

1. **Tier 0 (Interpreter):** `h` runs in `reduce_spine` while a cheap heat counter increments on `h` (and call sites record inline-cache feedback).
2. **Tier 1 (Fast baseline):** once `h` crosses a low threshold (e.g., 64 calls), copy-and-patch or LBBV emits a quick native body and installs its pointer in `code[h]`.
3. **Tier 2 (Optimizing Cranelift JIT):** once `h` stays hot (e.g., 1,000 calls) and has gathered PIC/shape feedback, compile an aggressively inlined, loop-converted version and **atomically swap** the pointer in `code[h]`.
4. **Continuous re-optimization:** if a speculative assumption goes cold (guard failure rate exceeds a threshold — e.g., a polymorphic higher-order function starts seeing a new callback handle `g₂` in addition to `g₁`), deoptimize to the interpreter, update the call site's PIC profile, and recompile `code[h]` with the updated feedback ([Würthinger et al., PLDI 2017, p. 1](https://chrisseaton.com/rubytruffle/pldi17-truffle/pldi17-truffle.pdf#page=1); [Hölzle & Ungar, PLDI 1994, p. 1](https://bibliography.selflanguage.org/_static/type-feedback.pdf#page=1)).

**Bonus from content addressing:** in tree calculus, programs dynamically synthesize new code at runtime via `stem`/`fork` and partial application (`t(a, b)`). Because handles are hash-consed, *any* dynamically generated tree immediately has a canonical `u32` ID:
- If it becomes hot, it gets JIT-compiled like any static definition.
- If two completely unrelated metaprograms dynamically synthesize the *same* tree, they get the *same* handle `h` and immediately hit the already-compiled `code[h]`!

### Layer 2 — Virtualization & Lazy Materialization (unboxed speed with exact reflection)

Layer 1 keeps *functions* fast without touching their trees. What about **data and intermediate trees** allocated inside hot loops — unary `Nat` chains `t(t, t(t, ...))`, intermediate pairs `pair(a, b)`, `Option` wrappers `Some(x)`, or partial-application forks built and immediately applied?

If the JIT calls `arena.fork(l, r)` (hash-cons lookup + allocation) on every loop iteration, it stays memory-bound even in native code.

The solution comes straight from **Partial Escape Analysis (PEA)** ([Stadler 2014, p. 58](https://ssw.jku.at/Teaching/PhDTheses/Stadler/Thesis_Stadler_14.pdf#page=58)) and **PyPy's trace allocation removal** ([Bolz 2012, p. 49](https://cfbolz.de/stuff/cfbolz-meta-tracing.pdf#page=49)):

- **Keep non-escaping trees virtual in registers:**
  - A short-lived `pair(a, b)` that is immediately projected by `pair_fst`/`pair_snd` inside the compiled body never touches `arena.intern` at all — `a` and `b` just sit in two CPU registers.
  - Even better: a **representation-specialized view** (a *virtual unary `Nat`* or *virtual spine*). Suppose a compiled loop recognizes `nat_add_fast` peeling `Fork(Leaf, k)` down to `Leaf` and rebuilding `Fork(Leaf, ...)` on return: the loop can count iterations in a single `u64` CPU register and only rebuild the canonical `Fork(Leaf, ...)` chain if the result escapes to a caller that needs a real handle!
- **Materialize lazily on *any* reflective escape or deoptimization:**
  - If a virtual tree is passed to an unknown function, passed to `triage`/`tree_eq` on an un-inlined path, written into the memo table, returned across the `Session` boundary, or live when a speculative guard fails, the cold exit stub calls `arena.stem`/`arena.fork` to **materialize** the exact canonical hash-consed `u32` handle before transferring control.
- **Why reflection cannot tell:** because tree calculus has no pointer identity distinct from structural identity (hash-consing guarantees `fork(l, r)` always returns the unique canonical ID for `(l, r)`), **lazy materialization is 100% observationally indistinguishable from eager allocation**! Unlike Java (where `Object` identity `==` and `identityHashCode` make scalar replacement subtle), pure hash-consed trees have *no* identity hazard at all.

### Layer 3 — Self-reflective continuous optimization (Futamura collapse & guarded tree rewrites)

Layers 1 and 2 are *invisible* to programs inside disp. What about programs that **deliberately inspect, interpret, or rewrite disp programs**? Two distinct things happen here:

#### 3a. Collapsing self-interpretation automatically (the 1st Futamura projection)
Disp already has an in-language small-step tree-calculus evaluator: `m_advance` in [`lib/core/machine.disp`](../../lib/core/machine.disp) (and higher-level checkers in `lib/confirm.disp` and `lib/kernel/`). Today `rust-eager` hard-codes a hand-written native interceptor for `m_advance` ([`machine.rs`](../rust-eager/crate/src/machine.rs)).

In a continuous JIT with **argument-constant specialization** (or meta-tracing, [Bolz 2012, p. 3](https://cfbolz.de/stuff/cfbolz-meta-tracing.pdf#page=3)), you don't need a hand-written Rust port for every reflective interpreter:
- When a reflective evaluator `interp` is called repeatedly on a fixed program tree `p`, the JIT specializes `interp` to `(interp, p)` — folding away `interp`'s `triage` dispatches over `p`'s static nodes!
- Both `interp` and `p` remain ordinary inspectable trees in the arena; yet running `interp(p, input)` compiles down to native code for `p`!
- Even a *paused* machine state `Machine.run(f, x, stack)` can be inspected at any step boundary by `m_fn`, `m_arg`, `m_stack`, because deoptimization / step-boundary materialization reconstructs the exact `pair("Run", ...)` tree whenever a reflective observer looks at it.

#### 3b. Tree-changing continuous optimization (licensed by `guard` / `~_T`)
Some optimizations genuinely change the *algorithm* (e.g., turning $O(n^2)$ recursion into $O(n)$, or fusing two list traversals) or replace a spec tree with a faster tree. Because `triage` and `tree_eq` *can* tell those two trees apart (Wand's theorem), a runtime JIT **must never** do semantic tree-replacement silently behind a reflective caller's back.

Instead, disp already has the right boundary for this: **guarded rebinding** (`guard(fn2_equiv_guard(Nat, Nat))` in [`lib/nat.disp`](../../lib/nat.disp) + certified overlays in [`lib/nat.opt.disp`](../../lib/nat.opt.disp)), which explicitly declares the extensional interface (`Nat -> Nat -> Nat`) on which `nat_add_fast` may replace `nat_add_spec` once a proof witness checks:

```disp
// From lib/nat.disp & lib/nat.opt.disp:
// Spec tree stays readable; replacement is explicitly guarded and proof-checked.
guard(fn2_equiv_guard(Nat, Nat)) Nat.add : Nat -> Nat -> Nat := nat_add_spec
// ...
Nat.add := { new := nat_add_fast; proof := pf_nat_add }
```

Look how cleanly the three layers compose for disp's `GOALS.md` endgame:
- **Layers 1 + 2 (`eager-jit`)** automatically make *every* tree — including specs, checkers, proof witnesses, and un-optimized reflective tools — run at compiled native speed while preserving bit-exact `tree_eq` and `triage` semantics.
- **Layer 3 (`guard` / `.opt.disp` / future self-improving optimizer)** performs *algorithmic* tree-to-tree rewrites whenever an explicit equivalence contract (`~_T`) permits changing the tree itself — and `eager-jit` immediately compiles the newly synthesized tree as soon as it becomes hot, speeding up the optimizer's own search loop!

---

## 3. One subtle reflection trap: self-modifying / dynamic code invalidation

In mainstream VMs (Java, Self, JS), self-reflection breaks JITs when a program **mutates** a class or method in place — forcing complex global dependency tracking and on-stack replacement (OSR) to invalidate stale inlined callers ([Hölzle, Chambers & Ungar, PLDI 1992, p. 1](https://bibliography.selflanguage.org/_static/dynamic-deoptimization.pdf#page=1)).

In pure tree calculus, **trees are immutable — code can never be mutated in place!**
- If a reflective program transforms tree `f` into a new optimized tree `f'`, `f` still has handle `h₁` (whose compiled code remains forever valid for `h₁`), and `f'` gets a brand-new handle `h₂` (which starts at Tier 0 and tiers up if hot).
- There is **never** a stale-code soundness bug from code mutation!
- The *only* source of handle invalidation in disp is **`endScope` handle-ID reuse** in the `Arena` — a clean, explicit memory-management event, not arbitrary runtime mutation (handled in [`ARCHITECTURE.md`](ARCHITECTURE.md) §3).
