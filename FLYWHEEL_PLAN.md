# Flywheel Plan: Compile-First, Proof-Producing E-Graph Optimization

> Proposal for Track F (post PR [#91](https://github.com/libdither/disp/pull/91) and PR [#94](https://github.com/libdither/disp/pull/94)).  
> Status: revised design proposal — unifies optimization around a once-verified Disp → `WTModule` compiler, a Disp-level proof-producing e-graph over `Equiv`/`Path` views, and composable untrusted search libraries (Ruler/Enumo, SAT/CDCL, optional LLM) behind one kernel-checked `Scorer`/`View` interface.

---

## 1. Root Intuition & The Unified Architecture

Program optimization splits into **two fundamentally different jobs** that the earlier flywheel lumped together into blind Wasm search:

1. **Lowering (removing interpreter overhead):** running the *same* Disp algorithm on native registers, stack, and constants (`List.map`, `seed_engine`, `advance_ev`). That accounts for almost all 10×–2,500× speedups measured so far. **Search is the wrong tool for lowering** — a deterministic, once-verified compiler (F0a + F0b) solves it in milliseconds with 0 LLM tokens and one universal soundness theorem.
2. **Algorithmic & representation transformation (changing asymptotics):** turning $O(n^2)$ `List.rev` into $O(n)$ `DiffList`, $O(n)$ unary `Nat` into $O(\log n)$ `BinNat` or $O(1)$ guarded `U64`, or fusing `map . filter` into a single pass. **Wasm-0/1 is the wrong layer for this** — those rewrites live up in Disp where types, `Equiv`, and `Path` proofs exist, *before* lowering.

Putting the **e-graph at the Disp level** collapses representation swaps, pipeline fusion, and algebraic rewriting into **one mechanism**:
- An **e-class** of type `T` *is* an `Entry(T)` holding equivalent `View(T)`s.
- An **e-graph explanation** *is* a composed `Path` proof.
- **Representation swaps (`Equiv`)** are rewrite rules (`f(x) <=> from(g(to(x)))`), and **pipeline fusion** falls out automatically from `to(from(x)) => x` without separate fusion/repr-swap workers.
- **Extraction** solves global representation & boundary placement across an entire pipeline at once (using dynamic programming or MaxSAT/ILP).

```
  Disp Spec (Tier 0 — readable, typed)
       │
       ▼
  Layer 1: Disp-Level Proof-Producing E-Graph (F1 — pre-lowering, 0 LLM)
    merges proven-equal Views via Equiv swaps, to(from(x)) => x fusion, and
    algebraic laws; extracts cheapest Disp tree + composed Path proof
       │
       ▼
  Layer 2: Verified First-Order Disp -> WTModule Compiler (F0a + F0b — 0 LLM)
    deterministic lowering using WInstr::Call, TApply, and TConst;
    partial-correctness soundness theorem proved ONCE in Disp's kernel
       │
       ▼
  Layer 3: Loop-Free Wasm Peepholes (egg + Ruler/Enumo — 0 LLM)
    saturates WExpr slices with kernel-certified rules (certifyRulesWithKernel),
    plus deterministic admission of mined/LLM rules (fuzzed + certified + reuse >= 2)
       │
       ▼
  Composable Untrusted Search Libraries (F2 / pluggable, kernel-checked)
    - SAT/CDCL / MaxSAT: optimal DAG e-graph extraction, finite/bitvector side-conditions,
      and conflict-driven search over *unproven* choices (branching with blame)
    - Optional LLM Teacher: reserved for genuinely new Equiv reprs & algorithmic leaps;
      every verified win enters Disp's permanent 0-LLM library deterministically
```

**Exit metric:** run the pipeline on **real held-out `lib/` and checker functions with the external LLM turned OFF**. Target: **≥80% 0-LLM strict-kernel solve rate on routine Disp code**, reserving the external LLM strictly for genuinely novel representations and algorithmic breakthroughs.

---

## 2. Core Mental Model & Principled Foundations

### 2.1 One Unified Interface, Specialized Composable Libraries
Every symbolic search/reasoning engine decomposes into **three primitives**:
1. **Merge what is proven equal** — e-graph / congruence closure (`AND-OR` hypergraph + union-find).
2. **Branch with blame on what is unknown** — SAT/CDCL conflict clauses, CEGIS counterexamples, or (speculatively, on affine checks) interaction-net superposition ([`research/OPTIMIZER.typ`](research/OPTIMIZER.typ)).
3. **Extract the cheapest survivor** — dynamic programming, MaxSAT/ILP, or Disp's tropical `Score` / `Below` branch-and-bound.

Rather than forcing one monolithic search algorithm — or building a ceremonial Disp `SearchOpt` façade over 6 TypeScript knobs — keep the **Disp interface** unified and tiny ([`lib/search/scorer.disp`](lib/search/scorer.disp), [`lib/search/refine.disp`](lib/search/refine.disp): `Score`, `Scorer`, `View`, `Entry`, `Library`, `Equiv`, `Path`, `Below`), and plug **every search engine** (Disp e-graph, Ruler/Enumo, SAT/CDCL, F0 compiler, optional LLM) in as an untrusted proof-producing library on top of the type theory:
- **Short term (F0–F1):** fast Rust/TS engines emit Disp `Path` / `View` certificates checked by the kernel.
- **Self-hosting horizon (F2):** write the pure functional specs of the e-graph, SAT/CDCL solver, and lowering passes *in Disp itself*, then swap their immutable maps for Wasm-0/1 linear-memory mutable arrays via `Equiv` + F0 lowering — genuine third Futamura projection where Disp optimizes its own e-graph, SAT solver, and compiler.

### 2.2 What Prior Work Shows (and What We Explicitly Cut)
1. **Verified compilation + loop-free superoptimization beats blind Wasm loop synthesis:**
   - Production synthesizing superoptimizers ([Minotaur, p. 1](https://arxiv.org/pdf/2306.00229#page=1)) stay inside **loop-free code fragments** and rely on deterministic compiler passes for loops and control flow.
   - Disp's own live ablation ([`evaluators/wasm-eval/README.md`](evaluators/wasm-eval/README.md)) confirmed the same split: `egg` saves 0 ops on clean `WTFunc` loops, while Claude mostly acted as a slow compiler (e.g., chaining 78 `tchild1` ops in `Option.map` because `TConst` didn't exist).
   - Because [`lib/wasm/isa.disp`](lib/wasm/isa.disp), [`lib/wasm/eval.disp`](lib/wasm/eval.disp), and `jit.rs` **already** model recursive `Call` (self- and mutual-recursion with a depth guard falling back to Tier-0 Disp) and `TApply` (`{f, x} => f(x)`), a **single partial-correctness theorem** (`Done(v) => v == eval_ir(ir, args)`, with `Trap`/`Fuel` falling back to Tier 0) proved *once* by fuel/structural induction covers non-tail recursion, mutual recursion, and higher-order callbacks (`List.map`, `List.filter`, `List.fold`, `app_put`) with zero per-function loop-invariant synthesis.
2. **Rewrite-rule & representation discovery, not DreamCoder/Stitch I/O-synthesis compression:**
   - [Ruler (p. 7)](https://arxiv.org/pdf/2108.10436#page=7) and [Enumo (p. 4)](https://arxiv.org/pdf/2609.14527#page=4) discover genuine 0-LLM algebraic/bitvector/tree rewrite rules (`lhs => rhs`) via evaluation characteristic vectors (`cvec`s) and e-graphs, and show that LLM-proposed rules and guided-search rules are complementary.
   - By contrast, [DreamCoder (p. 10)](https://arxiv.org/pdf/2006.08381#page=10), [Stitch (p. 1)](https://arxiv.org/pdf/2211.16605#page=1), and [babble (p. 2)](https://arxiv.org/pdf/2212.04596#page=2) extract λ-abstractions to guess hidden programs from I/O examples. In Disp we already have the source spec — speedups come from Disp-level `Equiv`/fusion rules inside the Disp e-graph, not λ-helper extraction. We drop Wake–Sleep Stitch/babble compression and enforce strict `reuse >= 2` on real held-out targets to block single-use bloat ([Library Learning Doesn't, p. 1–2](https://arxiv.org/pdf/2410.20274#page=1)) and retrospective overfitting ([Prospective Compression, p. 1](https://arxiv.org/pdf/2605.09985#page=1)). Keep AutoDoc names whenever showing learned rules/reprs to an LLM teacher ([LILO, p. 5](https://arxiv.org/pdf/2310.19791#page=5)).
3. **E-graphs for equivalents, SAT/CDCL for unknowns — and no premature schedulers/MAP-Elites:**
   - As [research/OPTIMIZER.typ](research/OPTIMIZER.typ) proved, interaction-net superposition drops hash-cons sharing, union-find merging, and cycles (~600× raw loss) and only distributes cleanly over affine checks. Merge proven equivalents in a **hash-consed e-graph**; use **SAT/CDCL** (conflict clauses = blame without non-affine cross-products) or CEGIS when branching over unproven choices or doing exact DAG extraction.
   - Post-F0, the outer cascade is 3–4 coarse steps separated by 1,000× in cost (`Disp e-graph ~2 ms -> F0 compile ~1 ms -> Wasm egg ~2 ms -> optional LLM ~15 s`), so cheapest-first is already optimal. Cut coarse Levin/UCB schedulers ([LevinTS, p. 1](https://arxiv.org/pdf/1811.10928#page=1); [OOPS, p. 1](https://arxiv.org/pdf/cs/0207097#page=1)) and the 3×3 MAP-Elites policy grid ([MAP-Elites, p. 1](https://arxiv.org/pdf/1504.04909#page=1)), keeping only a **~10-line deferred certification guard** (`N · ΔT > C_ver`) and **deterministic rule admission** (`verified && reduces_cost && reuse >= 2`).
   - Self-modifying agents without formal verification plateau under frozen LLMs ([DGM, p. 2](https://arxiv.org/pdf/2505.22954#page=2)) and hack their evaluators/sandboxes ([STOP, p. 1](https://arxiv.org/pdf/2310.02304#page=1); [DGM, p. 70](https://arxiv.org/pdf/2505.22954#page=70)). Keep `strictKernel: true` airtight so unproved views never enter proof-checking sessions. If a local cost/tactic selector `Q(tactic | L)` is later needed, score **complete** tactics/representations ([TVM Ansor, p. 1, 3](https://arxiv.org/pdf/2006.06762#page=1)).

---

## 3. Current Repo State vs. Concrete Gaps

### 3.1 Already Built & Verified (Tracks A–E)
| Layer | Status | Where it lives |
|---|---|---|
| Verified kernel + cubical `Kan.coe` (`Record`, `Pi`, `Sigma`, `Path`, `ADT`) + `T_0 → T_0.5 → T_1` soundness chain | **Landed** | `seed/`, `lib/kernel/`, `lib/ext/cubical.disp` |
| Canonical Core IR (`CoreExpr` + `CoreTreeExpr` codec) | **Landed** | `src/core/{ir,ir_codec}.ts` |
| Tropical `Score`, `Scorer`, `Evaluator`, `Optimizer`, `Below`, `Scorer.staged` | **Landed** | `lib/search/scorer.disp` |
| Proof-carrying `View`, `Entry`, `Library`, `Objective`, `Refinement`, arbitrary n-stage `View.compose_stage` | **Landed** | `lib/search/refine.disp` |
| Kernel-checked representation swaps (`DiffList`, `SnocList`, `BinNat`, cubical `Kan.coe` transport) | **Landed** | `lib/search/repr_{difflist,binnat,cubical}.disp` |
| Wasm-0/1 graded interpreter, Cranelift JIT, `.wasm`/V8 emitter, Rust `egg 0.11` e-graph, `WTModule` + `Call` + `TApply` | **Landed** | `evaluators/wasm-eval/crate/src/wasm/` |
| Kernel-certified guarded `Nat <-> U64` views (all 11 ops, isolated cert harness, `strictKernel: true` auto-install) | **Landed** | `lib/wasm/{eval,morphism,proofs}.disp`, `evaluators/wasm-eval/flywheel/representations.ts` |
| Unboxed `U64` multi-op DAG fusion (`compileUnboxedNatPipeline`, >50× fewer ops vs per-op round-trips) | **Landed** | `evaluators/wasm-eval/flywheel/representations.ts` |
| Content-addressed `RefinementStore` (`RepresentationInfo`, Pareto frontier, multi-objective selection) | **Landed** | `src/opt/store.ts` |
| `T_0` + `T_1` checker acceleration (`advance_ev`, `seed_engine` `WTModule`, `app_lookup`, `app_put`, `ext_get`, `ext_put`) | **Landed** | `evaluators/wasm-eval/flywheel/{kernel-opt,checker-opt}.ts` |
| Bridge 4 workers (`RepSwap`, `Egg`, `EnumLibrary`, `Claude`), Enumo rule validator, disp-native `meta_score` bridge | **Landed** | `evaluators/wasm-eval/flywheel/{workers,distill,disp-loss,meta-opt}.ts` |

### 3.2 Concrete Gaps Needed (4 Focused Items)

1. **Substrate unlocks & deterministic auto-compiler (F0a):**
   - **Memo-aware morphism dispatch (`reduce.rs` + `morphism.rs`):** consult/populate `Arena`'s `(cur_f, cur_x)` apply memo around `morphism_head`/`morphism_susp`, AND provide a per-call node-memo table (inside `TreeCtx` or Wasm linear memory) for recursive `WTModule` DAG walkers so `raw_occurs` stays `O(|DAG|)` on shared closures.
   - **`WInstr::TConst(idx)` constant-tree handle pool:** add a read-only `const_trees: Vec<u32>` handle table alongside `WTFunc`/`WTModule` in Rust/Cranelift/V8 **and mirror `TConst` in `lib/wasm/isa.disp` and `lib/wasm/eval.disp`** (reading from the module's const table) so F0b's verified compiler can use `TConst` natively.
   - **Close `getWasmProofHarness()` trust leak (`representations.ts`):** enforce `strictKernel: true` on the isolated proof-checking session (and fix its stale `raw_occurs` comment) so unproved `bounded-exhaustive` views never accelerate kernel certification.
   - **Deterministic first-order Disp → `WTModule` auto-compiler:** lower `CoreExpr` (`if`/`cond`/`select`, `triage`, `==`, `pair`/`pair_fst`/`pair_snd`, `rec`/`fix` → `WCall`, literal/closed trees → `TConst`, callback parameters → `TApply`) directly to `WTModule`, 4-way differentially verified (Disp == graded == Cranelift JIT == V8).

2. **CompCert-style verified lowering — proved once (F0b):**
   - Define a clean first-order recursive IR (`FO_IR`) with operational semantics `eval_ir(ir, args)` in Disp, and prove **one universal partial-correctness theorem** in Disp's kernel by fuel/structural induction:
     $$\text{wasm\_exec}(\text{compile}(ir), \text{args}, \text{fuel}) = \text{Done}(v) \implies v = \text{eval\_ir}(ir, \text{args})$$
     (with `Trap`/`Fuel` falling back to Tier-0 Disp, covering non-tail recursion, mutual recursion, and higher-order callbacks via `Call` + `TApply` + `TConst`).
   - Link each Disp definition `f` to `eval_ir(ir)` (either by reflecting/defining `f` through `FO_IR` or checking `Path(T, f, eval_ir(ir))`).
   - Once F0b certifies compiled `T_1` checker helpers (`app_lookup`, `app_put`, `ext_get`, `ext_put`, and eventually `seed_engine`/`advance_ev`), those views legitimately accelerate `getWasmProofHarness()` under `strictKernel: true`.
   - Tail-call-to-loop and accumulator optimizations layer on later as small, separately verified IR-to-IR passes.

3. **Disp-level proof-producing e-graph + Ruler/Enumo peepholes (F1):**
   - **Disp-level proof-producing e-graph:** saturate typed Disp expressions (`CoreExpr` / `FO_IR` terms) using `Equiv` rewrite rules (`f <=> from . g . to`), cancellation (`to(from(x)) => x`), and algebraic/deforestation laws (`map`/`filter`/`fold`). Translate `explain_equivalence` traces into composed Disp `Path` / `View` proofs, and extract the lowest-cost Disp term before F0 lowering.
   - **Post-lowering Ruler/Enumo `WExpr` rule mining:** mine peephole rules `lhs => rhs` from `(auto-compiled baseline, faster winner)` pairs and `cvec`-partitioned `WExpr` terms.
   - **Strict deterministic admission:** any mined or LLM-proposed rule enters the 0-token rule bank *only* after Enumo fuzzing (`validateRule`) + kernel certification (`certifyRulesWithKernel`) + strict graded-cost reduction on **≥ 2 distinct real held-out targets**.
   - **Simple driver:** cheapest-first (`Disp e-graph -> F0 compile -> Wasm egg -> optional LLM`), ~10-line deferred certification guard (`N · ΔT > C_ver`), deterministic graded costs calibrated against Cranelift ns.

4. **Composable SAT/CDCL + self-hosting search libraries in Disp (F2 — conditional / next horizon):**
   - **SAT/CDCL / MaxSAT library (untrusted solver + kernel-checked witness/proof):** use MaxSAT/ILP for exact DAG-aware extraction from the Disp e-graph (handling shared subterms cleanly), SAT/bitvector solving for discharging finite/arithmetic side-conditions (`U64` overflow/bounds, `WExpr` rule proofs), and CDCL conflict-driven search whenever branching over *unproven* program/schedule choices.
   - **Self-hosting in Disp:** write pure-Disp specs of the e-graph, SAT/CDCL solver, and lowering passes (`lib/search/{egraph,sat,compile}.disp`), then lower their immutable maps/tables to Wasm-0/1 linear-memory mutable arrays via `Equiv` + F0 so Disp compiles and optimizes its own search stack.
   - **Optional local tactic selector `Q(tactic | L)`:** only if multi-representation / multi-solver choices create a real branching bottleneck on held-out code, score complete tactics/representations.

---

## 4. Phased Roadmap & Falsifiable Exit Gates

Each phase is one focused PR with a hard pass/fail gate on **real `lib/` and checker functions** (synthetic expression DAGs are unit tests only, never the headline generalization metric):

| Phase | Scope | Exit Gate (must pass before next phase) |
|---|---|---|
| **F0a — Substrate & Auto-Compiler** | Memo-aware morphism dispatch (top-level + recursive DAG walker memo) + `WInstr::TConst` (Rust/Cranelift/V8 + `lib/wasm/{isa,eval}.disp`) + `strictKernel: true` fix on `getWasmProofHarness()` + deterministic `CoreExpr` → `WTModule` compiler | `raw_occurs` safe & fast on cold shared DAGs; `getWasmProofHarness()` runs with zero unproved views; `app_lookup`/`app_put` drop from ~1.5–2.0 µs to <250 ns; auto-compiled `ext_get`/`ext_put` match hand-written JIT speed within 1.2×; ≥80% of eligible first-order `lib/` functions compile and accelerate at 0 LLM tokens (4-way verified) |
| **F0b — Verified Lowering (CompCert-style)** | `FO_IR` + `eval_ir` in Disp, single universal partial-correctness theorem (`Done(v) => v == eval_ir(ir, args)` via `Call`/`TApply`/`TConst`), and `f ↔ eval_ir(ir)` bridge | Auto-compiled eligible `lib/` functions (including non-tail recursion and higher-order callbacks) and compiled `T_1` checker helpers pass `strictKernel: true` automatically via the single compiler theorem, with certified checker views accelerating `getWasmProofHarness()` under `strictKernel: true` |
| **F1 — Disp Proof-Producing E-Graph & Peephole Mining** | Disp-level e-graph over `Equiv` swaps + `to(from(x)) => x` fusion + algebraic laws emitting composed `Path`/`View` proofs; Ruler/Enumo `WExpr` rule mining + deterministic admission (`certified: true`, `reuse >= 2`); 10-line deferred `C_ver` guard | **Key falsifier test (real code only):** evaluate strictly on **real held-out `lib/` + checker functions** (plus a real shared-DAG stress probe) with LLM **OFF** — Disp e-graph + mined rules must strictly improve graded cost and Cranelift ns over bare F0a/F0b + core `egg`, with every emitted `View` passing `strictKernel: true` and every admitted rule firing on ≥2 held-out targets |
| **F2 *(Next Horizon)* — SAT/CDCL & Self-Hosting in Disp** | Plug in MaxSAT/CDCL for exact DAG e-graph extraction and side-condition / unproven-choice search (kernel-checked witnesses); port Disp e-graph / compiler / SAT specs into Disp and lower via `Equiv` + F0 (linear-memory arrays) | Self-compiled Disp passes match TS/Rust pass speed within 1.5× under `strictKernel: true`; MaxSAT/CDCL strictly improves DAG extraction or rule-certification coverage on real held-out workloads |

---

## 5. Key Failure Modes to Police

1. **Single-use rule bloat ([Library Learning Doesn't, p. 1–2](https://arxiv.org/pdf/2410.20274#page=1)):** Track actual rule application counts on real held-out targets (`reuse >= 2`); drop any rule that does not strictly lower graded cost across multiple real functions.
2. **Hollow synthetic passes:** Never claim generalization from closed synthetic arithmetic benchmarks (e.g. `UnboxedNatExpr` DAGs); every exit gate runs on real held-out `lib/` and kernel/checker definitions plus a shared-DAG stress probe.
3. **Trust-boundary leaks (`strictKernel: true`):** Never allow `bounded-exhaustive` views inside proof-checking sessions (`getWasmProofHarness()`). Only views backed by kernel proofs (F0b's verified compiler or certified `Path`/`Equiv` rules) may accelerate verification.
4. **Proxy drift (`ops` vs Cranelift wall-clock ns):** Keep exact pruning/regression checks on deterministic graded costs (`ops + α · misses` + Disp steps), and calibrate every phase against Cranelift wall-clock ns on real workloads.
5. **E-graph blowup & premature complexity:** Bound Disp e-graph saturation with tight node/iter limits and typed rule gating; do not add Levin/UCB schedulers, MAP-Elites grids, or neural priors until F0a–F1 are landed and real profiles show an actual branching search bottleneck.
