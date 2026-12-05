# The optimization flywheel: design

Goal: disp finds faster programs for its own hot code, proves each one equal to the original,
and gets better at finding them over time. This file maps the pieces and the numbers that decide
whether the loop pays for itself. `README.md` covers the code.

## 1. The machine: Wasm-0/1

A deterministic subset of WebAssembly over 64-bit unsigned words, small enough to define in
disp (`lib/wasm/eval.disp`) and close enough to real Wasm that V8, browsers and Cranelift run
it natively.

- **Values:** `U64` words (in trees, a depth-6 balanced tree of bits, low half on the left) and, in
  `WTFunc` programs, raw tree handles (`u32` arena indices in Rust, `Tree` in disp).
- **State:** an operand stack, `arity` argument locals then `num_locals` zeroed (or leaf) ones, and
  `mem_words` slots of linear memory.
- **Instructions:** `Const`; `LGet`/`LSet`/`LTee`; `Drop`; `Add Sub Mul DivU RemU And Or Xor
  Shl ShrU Eq LtU LeU`; `Load`/`Store` (word offset); `Block`/`Loop`/`If` (each one label);
  `Br`/`BrIf` (label depth); `Ret`; `Trap`; plus 7 deterministic tree ops (`TLeaf`, `TTag`,
  `TChild0`, `TChild1`, `TMkStem`, `TMkFork`, `TEq`).
- **Statuses:** `Done`, `Fuel`, `DivZero`, `OOB`, `Trap`, `Underflow`, `BadLocal`.

Full rules: the header of `lib/wasm/eval.disp`. Entry point:
`wasm_exec(prog, pair(pair(args, mem_init), fuel)) = pair(status, pair(result, pair(mem_out, pair(ops, misses))))`.

## 2. The evaluator morphism

A compiled routine `c` (a `WFunc`) soundly replaces a disp program `p` when, for every input
`x` in its domain,

    decode(eval_wasm(c, encode(x))) == eval_tc(p, x)

`encode` maps disp values to words (`Nat` → `U64` when below 2^64), `eval_wasm` is
`wasm_exec`, `decode` maps the result back. Outside the domain (a `Nat` ≥ 2^64, a trap, out of
fuel) the wrapper falls back to `p` itself (`run_wasm_nat2` in `lib/wasm/morphism.disp`), so
the replacement is total.

Since `wasm_exec` is an ordinary disp definition, equality is a disp theorem, checked by disp's
kernel. This crate never decides soundness: its `wasm_exec` intercept returns exactly what the
definition returns (and runs the definition when it cannot), so a proof about the definition
covers the native answer.

## 3. The graded cost model

Every run reports a cost alongside its result, deterministically:

- **ops:** one per executed instruction (entering `Block`/`Loop`/`If` included, a branch back
  to a `Loop` free). Fuel counts the same thing, so `ops ≤ fuel`.
- **misses:** each in-bounds `Load`/`Store` at word `idx` touches line `idx >> 3` of a 16-line
  direct-mapped cache (slot `line & 15`, empty at start); a line not already in its slot is a
  miss. Summing 16 adjacent words costs 2 misses, 16 words a line apart cost 16.

The grade is a coarse proxy, cheap to compute inside disp. `wasmMeasure` reports it next to
real Cranelift nanoseconds so the proxy can be calibrated (fit `ns ≈ α·ops + β·misses`) and
checked for drift.

## 4. The loop, five stages

1. **Propose.** A candidate `(c, π)`: a Wasm-0/1 program for target `p` and a proof sketch.
   Sources: an LLM, an enumerator over small programs, rewrites from the library (stage 5).
2. **Fast refuter.** Run `c` and `p` on sampled inputs (edge words, random words, the target's
   recorded real inputs). Any disagreement kills `c`. Natively this is the graded interpreter,
   about 2 ns per op; a disp-side `refute` sees the same answers through the intercept.
3. **Formal verifier.** The kernel checks `π`: the morphism equation for all inputs in the
   domain. Only candidates that survived stage 2 get here.
4. **Graded and hardware scorer.** Grade `(ops, misses)` on a benchmark input set, then measure
   native ns with `wasmMeasure` (and in V8 via `wasmEmitBytes`). Accept `c` only if it is both
   proved and strictly faster than what it replaces.
5. **Library compression.** Accepted `(p, c, π)` triples are compressed into general rewrite
   functions (`opt : Program → (Program, Proof)`), which feed stage 1 for the next targets and
   are themselves targets of the loop.

## 5. The make-or-break numbers (FOUNDATIONS.md Q3)

Per candidate:

| Symbol | Meaning |
|---|---|
| `C_prop` | cost to propose one candidate |
| `C_fast` | cost of the fast refuter on it |
| `C_ver`  | cost of one formal check |
| `p` | chance a candidate is both valid and faster (the hit rate) |
| `q` | chance an invalid candidate survives the refuter (the leak rate) |
| `ΔT` | time saved per run of the target, `T − T'` |
| `N` | how many times the target will run |

Every candidate pays `C_prop + C_fast`; it reaches the verifier when valid (`p`) or when it
leaks (`(1 − p) q`). One accepted speedup takes `1/p` candidates on average:

    E[search] = (C_prop + C_fast + (p + (1 − p) q) · C_ver) / p

A target is worth optimizing when its lifetime savings beat that:

    N · ΔT > E[search]

For the loop to compound: round `k` spends `S_k` improving the toolchain itself (refuter,
verifier, proposer) and makes every later round `G_k` times faster. Over the next `M` rounds it
returns

    ROI_k = (1 − 1/G_k) · (S_{k+1} + … + S_{k+M}) / S_k

and the flywheel turns only while `ROI_k > 1`.

What to log for each candidate, so every symbol above is measured rather than guessed: proposal
cost, refuter cost and verdict, verifier cost and verdict, graded `(ops, misses)` before and
after, native ns before and after, and the target's call count from profiling.

Three ways it stalls, to watch for on a ladder of targets (`Nat.add` → `Nat.mul` →
`List.length` → `List.map` → the tree machine's step → its run loop):

- **Hit rate collapse:** `p` falls faster than `C_ver` shrinks once the easy wins are taken.
- **Proof inflation:** faster code needs longer proofs, so `C_ver` grows with each round.
- **Proposer floor:** an external proposer's `C_prop / p` does not shrink as disp improves; only
  library compression (stage 5) moves it.

## 6. Where each piece lives

| Piece | Location | State |
|---|---|---|
| Wasm-0/1 definition, `U64`, example programs, morphism theorems | `lib/wasm/` | built |
| Kernel theorems about candidates (`certify_wasm_prim`, `certify_wasm_bin_if`, loop step / exit, accumulator inductions) | `lib/wasm/proofs.disp`, tested in `proofs.test.disp` | built |
| Native `wasm_exec`, graded interpreter, JIT, emitter, N-API | `evaluators/wasm-eval/` | built |
| `--evaluator=wasm-eval` and `recognizeWasmExec` in the host | `src/eval/` | built |
| V8 differential tests from the host | `test/eval-wasm-eval.test.ts`, `test/flywheel.test.ts` | built |
| Proposer, refuter harness, verifier, library compression (word and tree targets) | `evaluators/wasm-eval/flywheel/` | built |
| Bridge 1: winners as morphisms (run time) and as guarded `.opt.disp` overlays (source) | `flywheel/apply.ts` | built |
| Bridge 4: 4-layer tropical `Score`/`Tower`/`Archive`/`Worker` spine, Rust `egg 0.11` e-graph, `claude --bare` (`fable`/`opus`) proposer, Enumo rule distillation, whole-`lib/` corpus & 3-way ablation | `crate/src/wasm/egraph.rs`, `flywheel/{score,archive,distill,llm-proposer,workers,corpus,optimize-lib}.ts`, `test/bridge4.test.ts` | built |
| Kernel checking-time speedup (`G_k > 1`): auto-compiled `advance_ev` (`T_1`), `seed_engine` `WTModule` (`T_0`, untouched `seed/seed.disp`), and F0b-certified `app_lookup`/`app_put`/`ext_get`/`ext_put`/`raw_occurs` | `lib/kernel/engine.disp`, `flywheel/{auto-compile,kernel-accel}.ts`, `test/{kernel-opt,checker-opt,flywheel-apps}.test.ts` | built |
| Disp-native `Score`/`Scorer`/`Evaluator`/`Optimizer`/`View`/`Library`/`Refinement`, verified repr swaps (`DiffList`, `SnocList`, `BinNat`, cubical `Kan.coe`), kernel-certified `Nat <-> U64` views (`strictKernel`), and unboxed `U64` DAG fusion | `lib/search/{scorer,refine,repr_difflist,repr_binnat,repr_cubical}.disp`, `flywheel/{disp-loss,representations}.ts`, `test/repr-opt.test.ts` | built |
| Verified compile-first `FO_IR`, Layer 1 U64 + MaxSAT DAG e-graph, hardware-calibrated cost model, profile cache, and self-hosted Disp e-graph / `FO_IR` optimizer | `lib/wasm/{fo_compiler,fo_opt}.disp`, `lib/search/{egraph,linmem}.disp`, `flywheel/{auto-compile,fo-layer1,cost-model,rule-miner}.ts`, `src/opt/profile-cache.ts` | built |
| Self-hosting bootstrap (`egraph`/`linmem`/`fo_opt`/`Fo.compile_mod_tce`), profile-guided proof-checking accelerator, automatic `.opt.disp` replacement, and scaling-guided algorithmic upgrades (`O(2^n)→O(n)`, `O(n^2)→O(n)`) | `flywheel/{self-host,proof-profile,auto-opt,algo-opt}.ts`, `scripts/opt-build.ts`, `test/flywheel-next4.test.ts` | built |

## 7. Bridge 4: the 4-layer tropical search architecture

A problem is a single callable `Loss := Tree -> Score` over the tropical semiring
`Score := Option(Nat)` (`None = +∞` for invalid/refuted, `Some(c)` for valid with cost `c`,
`⊕ = min`, `⊗ = +`). That collapses validity and cost into one object and unifies every layer:

- **Layer 0 (`score.ts`):** `Score` (`number | null`), lifted `RichScore` carrying diagnostic
  provenance (`why_at` counterexamples, stage attribution, rule traces) with forgetful map `forget`.
- **Layer 1 (`score.ts`):** a monotonic approximation tower `L_0 <= L_1 <= ... <= L` where
  cheaper levels (`L0-quick` probes → `L1-grid+v8+jit` → optional disp kernel check) prune any
  candidate with `scoreGe(L_i(x), B)` against incumbent `B`, unifying fast refutation and
  branch-and-bound in one inequality.
- **Layer 2 (`archive.ts`, `distill.ts`):** per-target `Archive` blackboard sharing incumbent `B`,
  deduplicated candidates, and CEGIS counterexamples across heterogeneous workers; persistent
  `KnowledgeState` (`rules.json` + LILO-style AutoDoc `docs`) enforcing a two-tier rule discipline
  (certified kernel rules vs fuzz-validated `certified: false` speculative rules).
- **Layer 3 (`workers.ts`, `llm-proposer.ts`, `corpus.ts`, `optimize-lib.ts`):** pluggable
  workers running in a cheap-first cascade — `EggWorker` (`egg 0.11` equality saturation +
  `explain_equivalence`), `EnumLibraryWorker` (0-token enumerator + learned library), and
  `ClaudeWorker` (`claude -p --bare --model fable|opus` with CEGIS, `egg` polish, and rule
  distillation) — evaluated at the meta-level by tropical `MetaLoss` (which returns `+∞` if any
  returned candidate is unsound).

Measured numbers are in `README.md`. What they say about the loop so far:

- **Stage 3 is the cost.** Even after migrating onto `origin/main`'s callable-type `T(v)`/`as`
  kernel (which sped up `emitLibOptDisp` guard loading 4×, from 7.5 s → 1.86 s), kernel
  certification still dominates `E_search` whenever a theorem applies.
- **Tiered cascades pay off immediately.** On the 12-target real `lib/` slice, `egg+claude`
  matches `claude-only`'s 12/12 solve rate (0 unsound) while cutting LLM tokens by **36.4%**
  (29,255 → 18,598) and cold-equivalent search time by **37.3%** (289.7 s → 181.6 s), because
  Tier 1 handles 5/12 targets in 22–67 ms at 0 tokens before escalating the 7 harder multi-loop
  and tag-string targets to `claude:fable` (`opus` never needed).
- **Fuzzing catches real LLM rule bugs.** `validateRule` caught 4 unsound LLM-proposed rewrite
  rules out of 19 (`21%`) while admitting 15 valid ones as `certified: false` (e.g. `teq-fork-fork`).
- **E-graph polish shines on messy algebraic/tree expressions, not already-clean control flow.**
  `egg 0.11` rewrites `div_u(x, 2)` → `shr_u(x, 1)` and collapses redundant tree/arithmetic ops
  with full `explain` traces, whereas clean `fable`-synthesized `WTFunc` loops already have zero
  redundant expression ops.
- **Checking-time wins (`G_k > 1`) are now real.** Profiling showed 86–92% of kernel steps lived in
  `run_ev`/`mk_base_s_step`/`settle_m`/`deliver_m`. Keyed hook lists + `advance_ev` compiled to
  Cranelift x86-64 via `WTFunc` sped up real cold kernel checks **3.02×–37.67×** (**16.65×** on
  `lib/wasm/proofs.test.disp`, 53.2 s → 3.2 s, 0 fallbacks, 347/347 identical verdicts).
- **The scorer is now disp data.** `lib/search/scorer.disp` defines `Score := Option(Nat)`,
  `Scorer := Tree -> Score`, `Evaluator`, `Optimizer`, `Scorer.on` (benchmarks and the meta-scorer),
  `Scorer.of_guard` (a rewrite guard as a scorer), and `Scorer.staged` / `Below` (towers) in
  kernel-checked disp, and `flywheel/disp-loss.ts` lets external searchers (`EggWorker`,
  `EnumLibraryWorker`, `ClaudeWorker`) optimize disp `Scorer` handles directly. Next up:
  kernel-certifying the 15 distilled rules in `rules.json` + LLM loop-invariant proof emission, and
  unlocking the 24 deferred higher-order `lib/` combinators (`List.map`, `filter`, `fold`).
