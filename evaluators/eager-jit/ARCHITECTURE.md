# `eager-jit` Architecture & Requirements for disp

This document translates the JIT theory ([`THEORY.md`](THEORY.md)) and reflection discipline ([`REFLECTION_AND_OPT.md`](REFLECTION_AND_OPT.md)) into concrete requirements, traps, and a phased build plan for a disp evaluator backend under `evaluators/eager-jit/`. §0 is what actually landed; §1–§5 are the original requirements and plan, kept for the reasoning behind it.

---

## 0. As-built architecture

The code is the authority (`crate/src/jit.rs`'s header lists the same points); this is the short version, with the reason for each choice.

- **Side table, never the tree.** Compiled code is keyed by handle; the arena is untouched, so `triage`, `tree_eq` and `dumpTernary` see the same trees with or without the JIT (§1, [`REFLECTION_AND_OPT.md`](REFLECTION_AND_OPT.md)).
- **Dispatch: a direct-mapped `NativeSlot` table.** Indexed by `handle & mask` and tagged with the handle, so both the interpreter's fork dispatch and compiled call sites find a callee with one load and one compare. It starts at 2^10 slots and doubles on a collision up to 2^20 (`MAX_SLOT_BITS`); a handle that still collides is reached through the slow call helper.
- **Calls: `CallConv::Tail`.** Tail calls are `return_call_indirect`s and run in constant stack; Rust enters through one SystemV trampoline per arity. `preserve_frame_pointers = true` because x64 `return_call` needs frame pointers in Cranelift 0.138. Non-tail calls nest at most 512 deep (`MAX_NATIVE_DEPTH`), then go to the interpreter (§1.2).
- **Curried calls reach saturated code.** The interpreter feeds arguments one at a time, so the native tier records partial applications in a `Pap` cache (2^12 entries) and, on entry, takes along argument values already waiting as contiguous `ApplyTo` frames on the interpreter's stack. Either way a multi-argument function runs its saturated entry, and its loops, at the last argument.
- **Arity past a closure.** Continuation arity extension: for a recursive function, the lifter also tries entries with more arguments than its pure arity, and keeps the longest one whose last argument is actually used rather than captured in a returned closure (needed for 5-argument CPS loops like `run_ev`, whose 4th argument is evaluated before the 5th arrives). An `if` arm that picks a closure carries on with it instead of joining on it (the late-join bypass); if that outgrows the 512-statement cap (`MAX_STMTS`) the lifter falls back to the joined version.
- **Heat: sampled 1 in 8.** `HeatTable` records one fork dispatch in 8 (every one when the tier-up point is below 8), and the native hook returns at once while nothing is compiled. This cut the interpreter tax that writing heat on every step cost.
- **Memo: grows on demand, plus an L2.** `Cache` starts at 2^15 entries and grows to 2^23, so short runs never fault in a big table. `Cache2` (2^15) memoizes saturated 2-argument calls, which kept the 30–50% hit rates helpers like `settle_m` had in the interpreter (§2).
- **Two tiers.** A handle is lifted after 1024 calls (`TIER_UP_CALLS`) and compiled once its heat passes a point that grows with its statement count (`compile_at`: 1024 calls up to 32 statements, 32 calls per statement beyond, at most 16384), so cold big functions never pay for Cranelift. Tier 1 compiles at `opt_level = none`. Each dynamic call site has an inline cache; at 2^16 calls (`REOPT_AT`) a function is recompiled at `opt_level = speed` with its monomorphic sites called directly behind a guard (`GuardId`), and its slot swapped to the new code. Higher eagerness spent most of small benchmarks' time inside Cranelift.
- **Budget** is charged at function entry and at branches, not per combinator step (§1.3).
- **Loops.** A `TailSelfLoop` is a jump with Brent's power-of-two checkpoint (a repeated argument tuple halts as `Halt::Loop`). Mutual tail-call loops never hit that check, so tail calls spend `TAIL_FUEL` (2^20); when it runs out, a short interpreter probe looks for a loop.
- **Reclamation: two `JITModule`s per tier.** Code whose dependencies all sit below the outermost open scope goes in a permanent module (the kernel and prelude); the rest goes in a scoped one, freed at `end_scope` once nothing in it is alive (§1.5).
- **Snapshots** use the magic `DJITMEMO`, never rust-eager's `DISPMEMO`, so neither evaluator loads the other's cache.

Not built from the plan below: full partial escape analysis (the lifter only keeps stems/forks virtual until they escape, within one function), on-stack replacement, a copy-and-patch tier, and the Futamura-style specialization of `m_advance`. See [`README.md` § Measured results](README.md#measured-results) for what the build achieves and its known limits.

---

## 1. Hard correctness invariants (parity with `rust-eager`)

A JIT backend for disp is only useful if it is a **drop-in `Session` backend** (`src/eval/types.ts`) that passes differential testing against `disp-eager` and `rust-eager-native` on every test, including kernel verification. Five invariants are non-negotiable:

### 1.1 Exact K-discard laziness parity
In [`evaluators/rust-eager/crate/src/reduce.rs`](../rust-eager/crate/src/reduce.rs#L139-L156) and [`reduce.rs:226-244`](../rust-eager/crate/src/reduce.rs#L226-L244), the `S` rule `△ (△ c) b x → (c x)(b x)` obeys two exact short-circuits:
1. **Static `c = K v`:** if `v = K w`, return `w` immediately without touching `b x`; else if `b = K u`, evaluate `apply(v, u)` directly; else evaluate `b x` then `apply(v, res)`.
2. **Dynamic `c x` result:** evaluate `r = apply(c, x)` *first*. If `r` is `K`-shaped (`Fork(Leaf, w)`), return `w` immediately and **discard `b x` unevaluated**!

As [`EVALUATOR.md`](../../EVALUATOR.md) documents, kernel-loading paths depend on this discard to survive diverging-but-discarded subterms. **JIT requirement:** the compiler must *never* speculatively hoist or eagerly evaluate `b x` before checking whether `c x` is `K`-shaped (unless it can statically prove `c x` cannot produce a `K`-shaped value, or `b x` is statically pure-and-total like `K u` or a constructor build).

### 1.2 Explicit heap continuation stack (no native-stack recursion)
Disp's kernel reduction spines reach **tens of millions of frames deep** ([`reduce.rs:5-6`](../rust-eager/crate/src/reduce.rs#L5-L6)), far beyond the OS thread stack (~8 MiB).
- **JIT requirement:** compiled functions must **never** recurse unboundedly on the native CPU stack!
- **Design options:**
  1. **Explicit shadow/continuation stack + trampoline (recommended for Tier 1–2):** compiled code receives `(arena_ptr, cont_stack_ptr, budget_ptr, x)` and uses native tail-calls (Cranelift `return_call` / `tail` calling convention) for tail applications, pushing only non-tail continuations (`ApplyTo`, `ApplyResultTo`, `SAfterCx`, or compiled-frame return continuations) onto an explicit heap `Vec`!
  2. **Bounded native stack with depth check + spill-to-heap:** allow up to e.g. 256 fast native frames in CPU registers/stack, and on overflow spill/deoptimize to the heap continuation stack. Gives C-like speed on shallow calls (like `Nat` / `List` helpers) while remaining 100% stack-safe on 10M-deep kernel spines!

### 1.3 Budget accounting and loop detection (`Halt::Budget`, `Halt::Loop`)
- **Budget:** `Session.apply` takes a divergence budget (`EVALUATOR.md`: unit is backend-declared, so it does not need to match `rust-eager`'s step count 1-to-1, only halt cleanly on divergence and admit every total program). Compiled code should **amortize** budget decrements — subtract a basic-block or loop-iteration cost once at function entry and loop back-edges, rather than decrementing per-combinator step!
- **Loop detection (`Halt::Loop`):** `rust-eager` catches exact repeating `(f, x)` spines in $O(1)$ per frame using Brent's cycle check (`open_frame` in [`reduce.rs:259-269`](../rust-eager/crate/src/reduce.rs#L259-L269)). A JIT can either:
  - maintain the same power-of-two checkpoint on the explicit continuation stack (zero overhead on inlined/tail-looped steps that don't push frames, plus a back-edge loop-state check for self-loops), OR
  - fall back to the interpreter when a call depth / back-edge counter crosses a runaway threshold so the interpreter's exact Brent check catches definite loops cleanly without bloating hot compiled code.

### 1.4 Native intercepts (`tree_eq`, `m_advance`)
`Session.recognizeNative` registers `tree_eq_id` and `machine_id`.
- Compiled code sees `tree_eq` calls statically whenever `tree_eq_id` appears in `f`'s spine and emits a **single inline `a == b` integer compare** (selecting `arena.tt` or `arena.ff` via `cmov` — zero call overhead, zero `Susp` allocation!).
- Dynamic `apply` slow paths check `f == tree_eq_id` / `f == machine_id` just like `reduce.rs`.

### 1.5 `endScope` handle reuse & code invalidation (critical disp-specific trap!)
Look closely at [`arena.rs:142-154`](../rust-eager/crate/src/arena.rs#L142-L154): `beginScope()` / `endScope(keep)` frees unreachable nodes allocated inside the scope and pushes their `u32` IDs onto `free_list`, where future `stem`/`fork` calls **reuse those exact IDs for completely different trees**!

If compiled code for handle `f` either:
- is indexed in `code[f]` after `f` was freed and its ID reused, OR
- embeds a literal constant handle `c` (e.g., `K c`, or a devirtualized callee `g`) that was allocated in an inner scope and later freed,

then reusing that ID would silently execute the **wrong code**!

**Clean invariant (scope-watermark pinning):**
- Every compiled artifact records its **max referenced handle ID** `max_dep` (or the scope depth `scope_depth` at which its highest handle was allocated).
- At `endScope(keep)`:
  - Any compiled code whose `scope_depth` is inside the closing scope (or whose `f` or any embedded constant handle fails `live(id)`) is dropped from `code_table` — the exact same `retain(live)` discipline [`memo.rs:157`](../rust-eager/crate/src/memo.rs#L157) and [`profile.rs:113`](../rust-eager/crate/src/profile.rs#L113) already enforce!
  - Better yet: the kernel and prelude live below the first scope watermark (`baseline`, permanently live for the session), so **kernel-level compiled code is never invalidated across test files**, just like kernel memo entries!
  - For code memory reclamation, allocate compiled code in scope-tagged arenas or a simple epoch-freed executable slab (freeable once no active stack frames point into it; at `endScope` the reducer stack is always empty!).

---

## 2. The biggest disp-specific design axis: Memoization × JIT

This is where a tree-calculus JIT for disp differs most from a JavaScript or Haskell JIT.

In `rust-eager`:
- Every `S` and `triage` dispatch checks a 96 MiB direct-mapped apply memo (`Cache` in [`memo.rs`](../rust-eager/crate/src/memo.rs)).
- That memo is load-bearing on disp's type-checking workloads: without cross-occurrence sharing, DAG-heavy verification explodes work massively ([`FOUNDATIONS.md`](../../FOUNDATIONS.md) §11).
- **But** checking a 96 MiB DRAM cache on *every single combinator glue step* (`S (K f) (S (K g) I)` — pure argument routing from bracket abstraction) is a huge part of why `rust-eager` spends time stalling on cache misses!

Notice the dichotomy between two kinds of fork handles in compiled disp trees:

1. **Bracket-abstraction glue (routing combinators):** internal `S`/`K` nodes generated by `src/elab/cir.ts` just to thread arguments `x₁ … xₖ` into a function body. They are cheap (2–5 ops), called in fixed chains, and rarely benefit from individual memoization.
2. **Semantic entry points (definitions, `fix` loops, shared sub-checkers):** multi-argument functions where the *whole* saturated call `(f, x₁, ..., xₖ)` (or recursive step `(go, arg)`) is expensive and frequently repeated with identical arguments.

**Architectural design: Selective Memoization at Compiled Boundaries**

| Call kind | What `eager-jit` does |
|---|---|
| Internal `S`/`K`/triage glue inside a compiled handle `f` | **Un-memoized, fully inlined & folded** into native control flow and registers. Zero DRAM memo probes! |
| Entry into a hot compiled handle `f` (or recursive `fix` back-edge) | **Adaptive memo gate:** profile `f`'s memo hit rate in Tier 0 (`profile.rs` already tracks `[hits, misses]` per handle!). If `f` has a high memo hit rate (e.g., > 5% hits, or high cold cost per miss), emit an inline direct-mapped cache probe at `f`'s entry. If `f` has ~0% memo hits (e.g., streaming `Nat` arithmetic or unique-input loops), **omit the memo probe completely**! |
| Dynamic / uncompiled `apply(unknown_f, x)` | Falls through to the standard memoized dispatch path. |

This gets the **strictly best of both worlds**:
- Pure compute loops (`Nat.add`, `List.map`, `m_advance` stepping) run **memo-free** in registers at native speed.
- Shared DAG type-checking calls (kernel recognizers, `tree_eq`-heavy lemmas, repeated sub-checks) **keep 100% of their memo sharing** — and actually get *better* cache locality because routing-glue junk no longer pollutes the direct-mapped `Cache` slots!

---

## 3. What compiling a tree actually looks like: Combinator Lifting → Micro-IR

Before emitting machine code, `eager-jit` needs a tiny intermediate representation (IR) lifted directly from the hash-consed `Arena`. Because every tree is immutable and closed, **lifting a hot fork handle `f` into an IR function `fn(x) -> u32` is a simple static partial evaluation of `reduce` over `f`**:

### Example: lifting a combinator spine
Consider a hot handle `f = Fork(Stem(c), b)` (an `S` node):
- Its semantics on argument `x` is: evaluate `r1 = apply(c, x)`; if `k_shaped(r1)` return `r1.right`; else evaluate `r2 = apply(b, x)` and return `apply(r1, r2)`.
- Now partially evaluate `apply(c, x)` and `apply(b, x)` symbolically up to a bounded node/inline budget:
  - If `c = Fork(Leaf, v)` (`K v`): no call at all! `r1` is statically known to be `v`.
  - If `c = Fork(Stem(K), K)` (`I`, identity): `r1` is statically `x`!
  - If `c = Leaf`: `r1` is virtual `Stem(x)` (not even interned yet!).
  - If `c = Fork(Fork(w, u), b2)` (`triage`): emit a 3-way switch on `tag(x)`:
    - `Leaf` → inline `w`
    - `Stem(v)` → symbolically apply `u` to `v`
    - `Fork(s, t)` → symbolically apply `b2` to `s`, then the result to `t`!
- **Multi-argument arity recovery (supercombinator fusion):**
  When `f x₁` statically builds a `Fork(c', b')` containing `x₁` (a partial application / closure waiting for `x₂`), the lifter recognizes the multi-argument pattern! For callers that pass `x₁` then immediately apply `x₂` (`apply(apply(f, x₁), x₂)`), we emit a **saturated entry point** `f_2(x₁, x₂)` that skips constructing the intermediate closure tree altogether — while keeping the 1-arg curried entry `f_1(x₁)` that materializes the exact canonical partial-application fork if `f x₁` escapes!
- **Fixpoint / tail-loop recognition:**
  In disp, recursive functions are compiled via `fix` (`wait(omega, ...)` — see [`research/TREE_READBACK.md`](../../research/TREE_READBACK.md)). When `f` is applied and its body calls back to **`f` itself** in tail position (or via a known `wait` wrapper that unfolds directly back to `f`), the lifter turns that self-call into a **native loop jump** (`cur_x = next_x; continue;`) with a single back-edge budget check — eliminating continuation pushes, closure rebuilds, and memo churn on every iteration!

### The Micro-IR instruction set (~12 ops)
Tree calculus is so small that the entire JIT IR needs only ~12 SSA operations:

```text
v = Const(u32)                       // pinned arena handle (tracks scope watermark)
v = Tag(x)                           // arena.nodes[x] & 0b11
v = Child0(x) | Child1(x)            // (arena.nodes[x] >> 2) & MASK | (>> 33)
v = IsK(x)                           // Tag(x) == Fork && Child0(x) == LEAF_ID
v = MkStem(c) | MkFork(l, r)         // virtualizable! materialized on escape/deopt
v = Eq(a, b)                         // O(1) u32 compare (inline tree_eq fast-path)
v = MemoGet(f, x) / MemoPut(f, x, r) // selective memo probes (only on high-hit entries)
v = CallDirect(target_fn, args...)   // known compiled target (or tail-call / loop jump)
v = CallDynamic(f, x)                // PIC-guarded call -> fallback to interpreter
Guard(cond, deopt_frame_state)       // bail out to interpreter + materialize virtuals
BudgetCheck(cost)                    // batched safe-point check -> Halt::Budget
SwitchTag(x, on_leaf, on_stem, on_fork)
```

---

## 4. Backend & tiering choices

| Option | Compile speed | Peak code quality | Maintenance / portability | Verdict for `eager-jit` |
|---|---|---|---|---|
| **Cranelift** (`cranelift-jit` in Rust) | Fast (~0.1–1 ms/fn) | Very good (SSA, regalloc, x86-64 + aarch64, tail calls!) | Pure Rust crate, drops right into a Cargo workspace alongside `rust-eager` | **Best Tier 2 backend** (and usable as the *only* backend for a clean first prototype; already proven on reflective graphs in LogosLang — see [`research/awesome-langs/logoslang.md`](../../research/awesome-langs/logoslang.md)) |
| **Copy-and-Patch** (build-time stencils) | Ultra-fast (~1–10 µs/fn) | Good baseline (no global regalloc) | Small stencil C/Rust file compiled by Clang at build time | **Best Tier 1 baseline** if Tier 2 compile latency shows up on short-lived test files |
| **LLVM (Inkwell / ORC JIT)** | Slow (10–100 ms/fn) | Highest peak | Huge C++ dependency, kills test-iteration speed | **Avoid** for interactive disp testing |
| **Hand-rolled x86-64 emitter** | Ultra-fast | Depends on effort | Arch-specific, high bug surface | Only worth considering for tiny PIC/trampoline stubs |

Note on WASM vs. Native: JITting native machine code requires `mmap(PROT_EXEC)` / W^X pages, so `eager-jit` is naturally a **native N-API addon** (like `rust-eager-native`), not a wasm32 build. (`src/eval/registry.ts` already degrades gracefully when native artifacts are unbuilt.)

---

## 5. Phased exploration & implementation roadmap

Every phase is independently benchmarked against `rust-eager-native` (using warm `cold_equiv` + wall-clock ms, under memory-capped `systemd-run`) and differentially tested against `disp-eager` on kernel loads + `std.test.disp`.

### Phase 0 — Profile `rust-eager-native` first (no JIT code yet)
- Instrument or run `--stats` / `--stats-defs` across representative workloads: kernel verification, `std.test.disp`, `nat.opt.disp` arithmetic, and `m_advance` stepping.
- Answer the four empirical questions in [`README.md`](README.md): hot-handle Pareto curve, routing-glue vs. semantic-call split, memo hit-rate distribution per handle, and time spent in `intern` vs. `memo` vs. dispatch switch.

### Phase 1 — Static Tree Lifter & Supercombinator Interpreter (offline IR validation)
- Write the `lift(arena, f) -> MicroIR` pass in Rust and execute `MicroIR` in a tiny register-based bytecode interpreter over the exact same `Arena`.
- Validates K-discard parity, arity recovery, `tree_eq` inlining, selective memoization, and `endScope` invalidation **before** touching machine codegen — and immediately measures how much speedup comes purely from collapsing bracket-abstraction glue and skipping glue memo lookups!

### Phase 2 — Tier 2 Cranelift JIT (method/combinator compilation)
- Wire `cranelift-jit` to compile hot `MicroIR` functions into native x86-64/aarch64 code in `code_table[h]`.
- Implement the explicit heap continuation stack + bounded native recursion + safe-point budget checks + `endScope` watermark invalidation.
- Add monomorphic/polymorphic inline caches (PICs) at `CallDynamic` sites and deoptimization back to `reduce_spine`.

### Phase 3 — Loop Conversion, Partial Escape Analysis & Tier 1 Baseline
- Detect `fix` tail-loops and lower them to native loops with register accumulators.
- Add Partial Escape Analysis over `MkStem`/`MkFork` (plus optional virtual unary `Nat` counting) with cold-path hash-cons materialization on escape/deopt.
- If compile latency shows up on short test files, add a Copy-and-Patch or LBBV Tier 1 baseline ahead of Cranelift.

### Phase 4 — Continuous Re-optimization & Meta-Specialization
- Profile-guided re-compilation when PICs change shape or guard failures accumulate.
- Argument-constant specialization (`(interp, fixed_program)`): test whether the JIT automatically collapses `lib/core/machine.disp`'s `m_advance` (with `noNativeIntercept` enabled!) to approach the hand-written Rust `machine.rs` fast path — the ultimate empirical test of reflection + continuous optimization in disp.
