# `eager-jit` — a JIT for disp's tree-calculus evaluator

> **Status:** working. An optional `Session` backend: rust-eager's hash-consed reducer plus a Cranelift JIT for hot function handles, as a native N-API addon. It passes the conformance suites and gives byte-identical output to `rust-eager-native`. It is **not** a default backend: on real disp files it roughly ties `rust-eager-native` (see [Measured results](#measured-results)). The design reasoning behind it is in [`THEORY.md`](THEORY.md) and [`REFLECTION_AND_OPT.md`](REFLECTION_AND_OPT.md); what actually landed is in [`ARCHITECTURE.md` § As-built](ARCHITECTURE.md#0-as-built-architecture).

## Build & run

```sh
evaluators/eager-jit/build-native.sh            # → artifacts/eager_jit.node (+ artifacts/jit-cli)

# one file
tsx src/run.ts --evaluator=eager-jit --stats lib/nat.disp

# a suite (always memory-capped and timed; see AGENTS.md)
DISP_EVALUATOR=eager-jit DISP_MEMO_CACHE=0 npx vitest run test/disp.test.ts

# compute benchmarks, JIT vs plain interpreter on one command line
evaluators/eager-jit/artifacts/jit-cli [-budget B] [-tier-up N] [--no-jit] [--jit-stats] [-runs N] [-file PATH] -ternary t0 t1 …
```

`src/eval/registry.ts` registers the backend only when `artifacts/eager_jit.node` exists, so `npm test` never needs cargo. `EAGER_JIT_ARTIFACT` points the TS wrapper (`src/eval/eager-jit.ts`) at another build for A/B runs. `cargo test` in `crate/` runs the Rust suite, which checks the interpreter step for step against `rust-eager`.

## Crate map (`crate/src/`)

| Module | What it holds |
|---|---|
| `arena` | nodes, hash-cons table, scopes (`begin_scope`/`end_scope`), the frozen tier snapshots load into |
| `memo` | the growing direct-mapped apply cache (`Cache`, 2^15 → 2^23) and the 2-argument L2 cache `Cache2` |
| `interp` | tier 0: the eager/lazy reducers, sampled heat counts (`HeatTable`), the hook into compiled code |
| `ir/mod` | the micro-IR (`IrFunc`, `IrOp`, `IrTerm`), tier-up thresholds, guard ids |
| `ir/lift` | the lifter: partially evaluates a fork handle into IR (arity recovery, K-discard, self-loops) |
| `ir/fixpoint` | recognizes `fix`/`wait` wrappers so recursive calls become loops |
| `ir/eval` | reference evaluator for the IR (the oracle the native tier is tested against) |
| `jit` | the Cranelift tier: codegen, dispatch slots, inline caches, tier 2, scoped code reclamation |
| `native` | the N-API `JitSession` (feature `napi`) |
| `codec`, `machine`, `profile`, `snapshot` | ternary I/O, native `m_advance`, cost centres, persistent memo cache (`DJITMEMO`) |
| `bin/jit-cli` | the benchmark CLI above |

## Measured results

Phase 4, cold (`DISP_MEMO_CACHE=0`), best of 3 wall time, on a noisy machine. "JIT off" is this crate's interpreter alone.

| Workload | `rust-eager-native` | eager-jit, JIT off | eager-jit, JIT on |
|---|---|---|---|
| `test/disp.test.ts` (29/29) | — | — | 113 s |
| `std.test.disp` (114/114) | 31.96 s | 33.94 s | **31.88 s** |
| `nat.disp` | **3.30 s** | 3.51 s | 3.37 s |
| `refuter.test.disp` (22/22) | 0.43 s | 0.36 s | **0.35 s** |
| `confirmer.test.disp` (189/189) | **1.45 s** | 1.65 s | 1.65 s |

Compute benchmarks through `jit-cli`, in ms. Warm is the third run of `-runs 3`: compiled code kept, memo emptied (rust's CLI has no warm mode).

| Benchmark | rust | JIT off | JIT on | warm, JIT off | warm, JIT on |
|---|---|---|---|---|---|
| fib 25 | 299.2 | 259.6 | **153.0** | 279.0 | **38.7** |
| silly-exp 12 | 69.9 | **6.2** | 8.1 | 4.2 | 9.0 |
| exercise 20000 | 103.8 | **19.8** | 25.6 | 11.8 | 14.1 |
| merge-sort 60 | 38.6 | **1.8** | 4.0 | 1.1 | 2.9 |
| run5, fuel 100k | – | 1942 | **29** (67×) | – | – |

Most of the compute win over rust comes from this crate's interpreter, not the JIT. The JIT itself pays off only on fib 25, warm exercise and run5.

**Known limits**

- **Short runs:** compiling costs more than it saves. The first compile costs about 1.7 ms of setup, and on merge-sort the steady-state native code is slower than the interpreter (cause not found).
- **No on-stack replacement:** one long call that is already running never switches into native code (`sat-sub` 200k−100k: 467 ms JIT on vs 430 ms off).
- **`run_ev`** (the evaluation loop in `lib/nat.disp`) still gets no self-loops: carrying the closure-returning `if` through without a join (the late-join bypass) grows it to 3,388 statements, past the statement cap, so the lifter falls back to the joined version. The same shape in a small fixture does loop (`closure_returning_if_loops`).
- The JIT-off interpreter is 6–8% slower than rust's on long files.

## Why tree calculus is an unusual JIT target

eager-jit is a sibling backend to [`evaluators/rust-eager/`](../rust-eager/) behind the same [`Session`](../../src/eval/types.ts) ABI.

Compared to mainstream dynamic languages (JS, Python, Ruby), pure hash-consed tree calculus actually makes several notoriously hard parts of JIT compilation **much simpler**:

- **Zero mutability, zero aliasing:** every tree is immutable; there are no write barriers, prototype mutations, or side-effect ordering hazards across speculative guards.
- **Exact $O(1)$ function identity:** every tree has a canonical hash-consed `u32` handle in the `Arena` ([`evaluators/rust-eager/crate/src/arena.rs`](../rust-eager/crate/src/arena.rs)). Two dynamically built trees that reduce to the same combinator automatically share one handle — and immediately share compiled native code.
- **Tiny operational core:** only two constructor builds (`Leaf`, `Stem`) and three fork-dispatch rules (`K`, `S`, `triage`), plus two native intercepts (`tree_eq`, `m_advance`).

At the same time, disp's tree calculus throws **four specific curveballs** that a naive JIT would get wrong:

1. **Full intensional reflection (`triage`, `tree_eq`):** any compiled function can also be handed as *data* to a tree inspector, so the JIT cannot destroy or replace a value's tree structure.
2. **The memoization × JIT trap:** `rust-eager` memoizes every `S`/`triage` dispatch to avoid exponential blowup on shared DAGs (removing hash-cons memoization inflates work dramatically; see [`FOUNDATIONS.md`](../../FOUNDATIONS.md)). A JIT that blindly skips the memo can go *slower* than the interpreter; a JIT that checks the memo on every tiny bracket-abstraction glue step pays DRAM latency on two-instruction ops.
3. **K-discard laziness parity:** in the `S` rule `(c x)(b x)`, if `c x` evaluates to `K w`, `b x` must *never* be evaluated ([`EVALUATOR.md`](../../EVALUATOR.md)). Kernel loads depend on this exact termination domain.
4. **Millions-deep spines and `endScope` handle reuse:** kernel reduction spines overflow the native C/Rust stack (`reduce.rs` uses an explicit heap continuation stack), and `endScope` frees and *reuses* `u32` node IDs — meaning compiled code that embeds literal handles must be invalidated or scoped alongside the arena.

## Where `eager-jit` fits in disp's evaluator map

| Backend | Strategy | Role |
|---|---|---|
| `eager` (TS) | Hash-consed tree reducer | Canonical reference oracle |
| `rust-eager` / `rust-eager-native` | Hash-consed interpreter + direct-mapped memo | Current default fast checker |
| **`eager-jit` (this folder)** | **Hash-consed arena + tiered side-table JIT + selective memo** | **Optional fast checker & compute accelerator (same `Session` ABI, validated differentially against `rust-eager`); not a default yet** |
| `rust-ic-net` | Materialized interaction net (no shared memo) | Parallel / provenance-preserving optimizer substrate (different job; not replaced by `eager-jit`) |

## Document map

- **[`THEORY.md`](THEORY.md)** — General JIT compiler theory (Futamura projections / partial evaluation, Polymorphic Inline Caches & type feedback, tracing & meta-tracing, Truffle/Graal AST partial evaluation, Copy-and-Patch, Lazy Basic Block Versioning, formal deoptimization soundness, Partial Escape Analysis) and how each mechanism maps onto tree calculus.
- **[`REFLECTION_AND_OPT.md`](REFLECTION_AND_OPT.md)** — How to do **continuous optimization while maintaining full self-reflection**: resolving Wand's fexprs/reflection paradox via three cleanly separated layers (observation-transparent side-table JIT, partial escape analysis with lazy hash-cons materialization, and guarded semantic rewriting / Futamura meta-collapse).
- **[`ARCHITECTURE.md`](ARCHITECTURE.md)** — The as-built design (§0), then the original requirements for building `eager-jit` in disp: `Session` parity checklist, the selective-memoization boundary, explicit shadow stack & loop conversion, `endScope` code invalidation, Cranelift vs copy-and-patch tiering, and a phased measurement-first roadmap.
