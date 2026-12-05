# wasm-eval

A native disp evaluator for the optimization flywheel (see `FLYWHEEL_DESIGN.md`). It is
rust-eager's hash-consed eager tree reducer with one more native intercept, `wasm_exec`, plus
the Wasm-0/1 toolchain behind it:

- a **graded interpreter** that runs a Wasm-0/1 function exactly as `lib/wasm/eval.disp` does
  and reports its cost: ops executed and misses in a simulated 16-line cache;
- a **Cranelift JIT** that compiles the same function to x86-64 / aarch64 machine code;
- a **`.wasm` emitter** that writes a WebAssembly 1.0 module, so V8 and browsers run it too.

The disp model (`lib/wasm/`) is the definition. This crate answers it faster, and measures the
same program on real hardware.

## Build and run

```sh
./build-native.sh            # artifacts/wasm_eval.node (N-API addon) + artifacts/wasm-cli
./build-native.sh --no-cli   # addon only
(cd crate && cargo test)     # 42 tests, ~1.1 s once built
```

Wrap builds and tests in a memory cap, as everywhere in this repo:
`systemd-run --user --scope -p MemoryMax=4G -p MemorySwapMax=2G timeout 600s ./build-native.sh`.

`wasm-cli` works on the example programs (`wasm-cli list`) or on a `WFunc` tree saved as
preorder ternary (`@file`):

```sh
artifacts/wasm-cli run    sum_to_n 10                 # graded status/value/ops/misses, then native
artifacts/wasm-cli bench  fib_iter 90 --reps 100000   # graded vs Cranelift, ns per run
artifacts/wasm-cli emit   fib_iter -o fib.wasm        # a module exporting run, status (, memory)
artifacts/wasm-cli tree   fib_iter                    # the program's tree, in ternary
artifacts/wasm-cli egraph sum_to_n_closed             # egg 0.11 equality saturation + explain trace
```

## From the host

`src/eval/registry.ts` registers the backend as `wasm-eval` once the addon is built (it is the
local default when built; CI stays on pure `rust-eager-native`), and the elaborator hands it
`wasm_exec` with `tree_eq` and `m_advance`:

```sh
tsx src/run.ts --evaluator=wasm-eval lib/wasm/wasm.test.disp    # 161 tests, ~7 s
tsx src/run.ts --evaluator=wasm-eval --opt-objective=x86-latency lib/wasm/proofs.test.disp  # 40 kernel certs (~15 s cold with checker views)
npx vitest run test/eval-wasm-eval.test.ts                      # pure eval.disp ↔ native ↔ Cranelift ↔ V8 (71 tests)
npx vitest run test/flywheel.test.ts test/bridge4.test.ts test/repr-opt.test.ts test/checker-opt.test.ts  # Bridges 1–4 + Tracks B–E
```

`src/eval/wasm-eval.ts`'s `WasmEvalSession` adds the measurement hooks below to a Session.

## The flywheel (`flywheel/`)

Synthesis, verification, library learning, cost calibration, and putting the winners to work,
over Wasm-0 word programs and Wasm-1 tree programs (`WTFunc`s, the tree ops of `isa.disp`):

```sh
npm run opt:build                                    # build verified T_1/T_0/Layer-1/F2 RefinementStore
npx tsx evaluators/wasm-eval/flywheel/bench-lib.ts   # the two lib/ benchmarks alone
npx vitest run test/flywheel-f0.test.ts test/flywheel-apps.test.ts
```

| File | What it holds |
|---|---|
| `ast.ts` | `WInstr` / `WFunc` (word and tree ops), `buildWFunc` (the exact tree `w_func` / `wt_func` builds), `dispSource`, `formatWFunc`, and TS mirrors of `eval.disp` for words and for hash-consed JS trees (`J`), which the proposer fingerprints with |
| `proposer.ts` | Round 0: straight-line expressions bottom-up, `[cond, if [..] else [..]]`, a checked-op guard, a count-down loop, and for trees peel loops `[loop [cond, if [actions, br 1] []], lget ret]` over the blocks `isForkAt`, `stepTail`, `stepSucc`, `consHead`. Programs that act the same on fixed inputs are proposed once. Round 1: the library's skeletons filled with its fragment instances (tree ones in MDL order), then the cold search |
| `library.ts` | each winner splits into a skeleton and fragments; word fragments are anti-unified into templates with `?OP`, `?CMP`, `?CONST`, `?LOCAL` holes; tree fragments are typed (`cond`, `action → lset`, `ret`) with locals as `?L0`, `?L1`, and runs of actions become `actions{min..max}`. `saveLibrary` / `loadLibrary` write and read `library.json` |
| `verifier.ts` | the targets and their disp specs, and the stages: propose; refute fast (quick probes on native `wasm_exec`, then edge and random ones graded beside Cranelift, `wasmMeasureTree` for trees); verify (a bounded grid on graded `wasm_exec` and on V8, tree programs with the session's trees behind `env.t_*` imports; then the kernel, below); calibrate |
| `apply.ts` | Bridge 1. Path A: `applyMorphisms` (gated by `minCertKind`), `verifyReflectionInvariance`, `guardTreeDomain`, and `wtHasTokKernel`, a hand-written program for `kernel.disp`'s `has_tok`. Path B: `emitLibOptDisp` (a guarded `.opt.disp` overlay plus `wasm_morphism_manifest`), `applyOptManifest`, `emitU64CertDisp` |
| `bench-lib.ts` | Benchmark A (real `lib/` at run time: spec, `.opt.disp`, morphism) and Benchmark B (the kernel's own checking time without and with morphisms) |
| `score.ts` | Bridge 4 Layer 0–1: tropical semiring `Score := Option(Nat)` (`null = +∞`), provenance `RichScore`, `evalTower` with unified `>= B` pruning, and tropical `computeMetaLoss` |
| `archive.ts` | Bridge 4 Layer 2: per-Loss `Archive` blackboard (incumbent `B`, dedup, shared CEGIS counterexamples), persistent `KnowledgeState` (`rules.json` + AutoDoc `docs`), and serializable `STRATEGIES` |
| `distill.ts` | `egg` s-expr parser & Enumo soundness validator (`validateRule` fuzz-tests `lhs` vs `rhs` on 1,000 word / 256 tree inputs via `wasm-eval`, rejecting unsound rules and tagging admitted ones `certified: false`) |
| `llm-proposer.ts` | Pluggable `LlmBackend`: `ClaudeCliBackend` (`claude -p --bare --model fable\|opus --output-format json --json-schema ...`), `RecordingLlmBackend` (`llm-cache.json`), and offline `ReplayLlmBackend` |
| `workers.ts` | Bridge 4 Layer 3: `EggWorker`, `EnumLibraryWorker`, `ClaudeWorker` (CEGIS + `egg` polish + rule distillation + AutoDoc), and `runCascade` |
| `corpus.ts` | Whole-`lib/` auto-discovery across `lib/{nat,list,option,result,cmp}.disp`, profiler ranking via `profileLabel`, and `L0-quick` → `L1-grid+v8+jit` Tower builder |
| `optimize-lib.ts` | Whole-`lib/` CLI (`--live`, `--ablate`, `--limit N`) running the 4-layer cascade and 3-way ablation (`egg-only` vs `claude-only` vs `egg+claude`) |
| `auto-compile.ts` | CompCert-style verified `CoreExpr -> FO_IR -> WTModule` auto-compiler with small-peer/dispatch inlining, self-TCE (`W.block`/`W.loop`), DAG-safe `TConst`, `lowerAssocListToLinearMem`, guarded unboxed `U64` codegen, and structural verification (`verifyAutoCompiledDefStructural`) against `lib/wasm/fo_compiler.disp` |
| `fo-layer1.ts` | Layer 1 pre-lowering passes over `FO_IR`: automatic guarded unboxed `U64` region fusion (`lowerUnboxedNatRegions`) and proof-producing Disp e-graph optimization (`optimizeFoWithEgraph`: `DiffList` `reverse`, `map . map`, `filter . filter`, `append` right-assoc, deforestation) |
| `kernel-accel.ts` | CompCert-certified `T_1` (`advance_ev` + core helpers) & `T_0` (`seed_engine`) kernel views under `strictKernel: true`, Layer 1 stdlib view builder (`populateLayer1StdlibViews`), real `profileReport()` break-even admission, and F2 linear-memory view builder |
| `disp-loss.ts` | Part 2 bridge wrapping disp-native `Scorer := Tree -> Option(Nat)` handles (and lists of them, as towers) from `lib/search/scorer.disp` directly as Bridge 4 `TowerLevel<WFunc>`s |
| `meta-opt.ts` | Step 4 disp-native `meta_score` self-play loop over searcher `Strategy` configs + `egg 0.11` self-optimization |
| `representations.ts` | Tracks B, C, E2: representation registry (`DiffList`, `SnocList`, `BinNat`, guarded `Nat <-> U64`), `RepSwapWorker`, live isolated-session kernel certifier (`certifyU64ReprOpInKernel` across all 11 U64 ops), `emitReprOptDisp`, and unboxed multi-op `U64` DAG fusion (`compileUnboxedNatPipeline`) |
| `proof-tactic.ts` | Disp-native `:= auto` equality tactic using `src/parse.ts` AST, `lib/search/laws.disp`, and F0a-compiled `lib/search/tactic.disp` |
| `inline.ts` | Milestone A1: all 16 L1 `Val.*` primitives (`lib/kernel/engine/val.disp`), `certifyValPrimitives` universal kernel certifier, `emitInlinedCall`, `composeAndInline`, and `inlineModuleHelpers` |
| `cost-model.ts` | Hardware-calibrated Cranelift microbenchmark cost model (`calibrateHardwareCostModel`, `predictModuleLatencyNs`) and multi-size asymptotic scaling profiler (`measureModuleMultiSize`: `O(1)`..`O(2^n)`) |
| `self-host.ts` | Self-hosting bootstrap loop compiling `lib/search/{egraph,linmem}.disp` (with O(1) linear-memory UF), `lib/wasm/fo_opt.disp`, and `lib/wasm/fo_compiler.disp` (`Fo.compile_mod_tce`) into native Cranelift `WTModule`s |
| `proof-profile.ts` | Profile-guided proof-checking accelerator: profiles cold Disp proof files into `.disp-cache/profiles.json`, populates hot native views, and benchmarks cold proof speedup |
| `auto-opt.ts` | Automatic `.opt.disp` replacement pipeline (`autoOptimizeModule` + 3-way `benchmarkSpecVsHandOptVsAuto` parity/speedup check) combining rule mining, algorithmic rewrites, and unboxed `U64` workers |
| `algo-opt.ts` | Scaling-guided complexity-class upgrades: multi-branch recursion → unboxed `CallMemo` DP (`O(2^n)→O(n)`), quadratic left-append → tail-recursive accumulator (`O(n^2)→O(n)`), and assoc-list → linear memory |

See `lib/wasm/fo_compiler.disp`, `evaluators/wasm-eval/flywheel/auto-compile.ts`, and `evaluators/wasm-eval/flywheel/fo-layer1.ts` for the live verified compile-first + Layer 1 e-graph/U64 architecture.

`certKind` says what proof a winner has, and never more than the kernel accepted:

- `kernel-certified`: the disp kernel accepted an end-to-end theorem about this very program:
  `proofs.disp`'s `certify_wasm_prim` (straight-line, one primitive) or `certify_wasm_bin_if`
  (a compare and an op under an `if`), "for any primitives in their place, any inputs and
  enough fuel, the program answers the spec". Applies only when the program uses no loops, no
  memory and only the theorem's primitives.
- `kernel-step-and-inductive`: for a tree peel loop, the kernel accepted the loop step and the
  loop exit on the candidate's own `loop_body_of`, plus the induction from that accumulator
  loop to the lib/ definition (`mk_cert_add_acc` / `_len_acc` / `_rev_acc` and the bridges to
  `List.len` / `List.rev`). The chaining of the step lemma over the whole run is not itself
  kernel-checked, hence not `kernel-certified`.
- `bounded-exhaustive`: only the grid (and, for closed forms, a few edge values) was checked.

### Measured (2026-11-29, one `run.ts` run, `DISP_MEMO_CACHE=0`)

Host load (kernel prelude, `nat.disp`, `list.disp`, `lib/wasm` with `proofs.disp`): 10.8 s.
`lib/wasm/wasm.test.disp` runs in 7.2 s (156 tests, 7.1 s with `--no-native-intercept`); the 13
kernel certificates live in `proofs.test.disp`, 42.5 s.
The library is learned from `add_u64`, `dbl_u64`, `sat_sub_u64`, `wt_nat_add`, `wt_list_rev`
and used only on held-out targets.

Round 0 winners (all found, every wrong candidate killed by the quick probes, so q = 0):

| target | split | winner | proposed | certKind | kernel ms |
|---|---|---|---|---|---|
| add_u64 | train | `[lget 0, lget 1, add]` | 10 | kernel-certified | 1409 |
| dbl_u64 | train | `[lget 0, lget 0, add]` | 5 | kernel-certified | 1348 |
| sat_sub_u64 | train | `[lget 0, lget 1, lt_u, if [const 0] else [lget 0, lget 1, sub]]` | 2853 | kernel-certified | 4218 |
| sum_to_n | train | `[lget 0, lget 0, lget 0, mul, add, const 1, shr_u]` | 11969 | bounded-exhaustive | — |
| sub_u64 | held-out | `[lget 0, lget 1, sub]` | 11 | kernel-certified | 1508 |
| mul_u64 | held-out | `[lget 0, lget 1, mul]` | 12 | kernel-certified | 1528 |
| min_u64 | held-out | `[lget 0, lget 1, lt_u, if [lget 0] else [lget 1]]` | 2400 | kernel-certified | 3755 |
| max_u64 | held-out | `[lget 0, lget 1, lt_u, if [lget 1] else [lget 0]]` | 2403 | kernel-certified | 3886 |
| add_checked | extra | `[lget 0, lget 1, add, ltee 2, lget 0, lt_u, if [trap] else [], lget 2]` | 6249 | kernel-certified | 6344 |
| wt_nat_add | train | peel: `stepTail(0), stepSucc(1)`, return 1 | 6 | kernel-step-and-inductive | 3034 + 949 + 2935 |
| wt_list_rev | train | peel: `consHead(0, 1), stepTail(0)`, return 1 | 8 | kernel-step-and-inductive | 3137 + 950 + 4338 + 1543 |
| wt_list_len | held-out | peel: `stepTail(0), stepSucc(1)`, return 1 | 5 | kernel-step-and-inductive | 2569 + 952 + 3234 + 248 |
| wt_nat_dbl | held-out | peel: `stepTail(0), stepSucc(1), stepSucc(1)`, return 1 | 12 | bounded-exhaustive | — |
| wt_nat_sat_sub | held-out | peel while both are forks: `stepTail(0), stepTail(1)`, return 0 | 18 | bounded-exhaustive | — |

Kernel columns for tree loops are step + exit + induction (+ bridge). 8 of 9 word targets are
kernel-certified (`sum_to_n`'s closed form uses `mul` and `shr_u`, which no theorem covers);
the 3 tree targets with loop lemmas are `kernel-step-and-inductive`. A mutant (the `if`
branches of `min` swapped, a peel loop with the succ on the wrong local) is rejected by the
kernel in the tests.

Library: word skeletons `S0 [$]`, `S2 [$, if [$] else [$]]`, tree skeleton
`S1 [loop [$cond, if [actions{1..3}, br 1] else []], $ret]`, and 8 fragments. Library plus
encodings is 90 nodes against 79 raw: five winners are too few for compression to pay off in
size.

Round 0 → Round 1 on held-out targets:

| target | proposed R0 → R1 | C_prop + C_fast ms | note |
|---|---|---|---|
| sub_u64 | 11 → 10 | 1.16 → 1.73 | |
| mul_u64 | 12 → 11 | 1.13 → 1.21 | |
| min_u64 | 2400 → 82 | 64.2 → 11.1 | `S2` carries `sat_sub`'s `if` shape |
| max_u64 | 2403 → 83 | 66.4 → 12.3 | |
| wt_list_len | 5 → 6 | 19.1 → 45.0 | |
| wt_nat_dbl | 12 → 12 | 53.6 → 72.8 | |
| wt_nat_sat_sub | 18 → 12 | 58.9 → 52.0 | finds a shorter loop: `while b is a fork { a := pred a; b := pred b }; a` (pred 0 = 0, so it is right on all Nats) |

Words pooled: p 8.3e-4 → 0.0215, about 26×. Trees pooled: 35 → 30 proposals, no real gain: the
cold tree grammar is already built from the same blocks the library learns, so there is
little left to learn at this level. E_search is dominated by the kernel (1.4 to 6.3 s a
winner), so it barely moves for words; for trees Round 1 reuses Round 0's induction lemmas,
so its E_search is not comparable.

Q3, per call (spec on the eager reducer, memo cleared, fresh inputs; tree workloads Nat 200 and
200-item lists):

| target | spec µs | Cranelift ns | V8 ns | break-even calls |
|---|---|---|---|---|
| add_u64 | 1214 | 6.0 | 22.9 | 1170 |
| mul_u64 (R1) | 10940 | 6.7 | 21.0 | 127 |
| min_u64 (R1) | 45.0 | 5.7 | 23.9 | 78465 |
| sum_to_n | 7150 | 5.9 | 21.8 | 88 |
| add_checked | 479 | 6.1 | 25.7 | 13686 |
| wt_nat_add | 743 | 2745 | 175225 | 9402 |
| wt_list_rev | 8427 | 2803 | 263240 | 1189 |
| wt_list_len (R1) | 752 | 2703 | 173858 | 4868 |
| wt_nat_sat_sub (R1) | 1400 | 414 | 160616 | 47 |

V8's tree times are mostly the `env.t_*` host calls. Locality is as before: at 16 to 512 loads
the hardware shows little layout difference (512 loads: 189 against 234 ns net); at 8 MiB strided is 2.3× slower net on Cranelift
against 8× in graded misses (V8 the same both ways here).

Bridge 1, path B: `emitted/lib.flywheel.opt.disp` (Nat.add, List.len, List.rev rebound
through their guards) loads in 7.5 s and its manifest registers 6 morphisms; a copy with
`succ(succ(acc))` in the loop is rejected by Nat.add's guard. `emitted/u64_certs.disp` loads in
19.9 s and the kernel accepts all 8 word winners. List.len is rebound to the direct recursion
`succ(go(tl))` read off the loop's step, not to the accumulator: the accumulator does not pass
the kernel's type check at `List.len`'s `Implicit({A} => List(A) -> Nat)` (A shows only in the
argument, so the assumed loop cannot be instantiated).

Benchmark A, real `lib/` at run time (first call on unseen inputs, memo cleared; morphisms are
the guarded winners on Cranelift, each call 1 hit and 0 eager steps):

| call | spec steps / ms | `.opt.disp` steps / ms | morphism ms | × vs spec | × vs `.opt.disp` |
|---|---|---|---|---|---|
| Nat.add(2000, 3000) | 37792 / 6.69 | 12020 / 3.55 | 0.57 | 11.8 | 6.2 |
| Nat.dbl(2000) | 6010 / 2.83 | 12011 / 4.06 | 1.35 | 2.1 | 3.0 |
| Nat.saturating_sub(2500, 1000) | 28153 / 6.84 | 17524 / 6.20 | 0.01 | 581 | 527 |
| List.len (1000 items) | 24052 / 4.57 | 6008 / 2.45 | 0.31 | 14.9 | 8.0 |
| List.rev (400 items) | 70562 / 11.7 | 6430 / 2.68 | 0.07 | 161 | 37 |
| has_tok (515 distinct / 125k nodes, no token) | 19333 / 1.38 | none | 0.32 | 4.4 | |
| has_tok (2017 distinct / 691k nodes, no token) | 75944 / 5.01 | none | 1.51 | 3.3 | |

Single first-call timings on a busy machine: they vary up to about 2.5× between runs (the
Nat.add spec took 2.5 ms in an earlier run, 6.7 ms here); the morphism columns stay well apart. `has_tok`'s program walks the
expanded tree while the disp definition shares work across shared subtrees, so its gain shrinks
as sharing grows. `wtHasTokKernel` agrees with `has_tok` on graded, Cranelift and V8 on 59
tricky trees in the tests; past 512 pending right children it stops with OOB and the morphism
hands the call to `has_tok` itself.

Benchmark B, the kernel's own checking time on cold sessions, without vs with the morphisms
(`has_tok` and the tree winners): every verdict is the same tree both ways, and nothing gets
faster (0.87× to 1.01×; 1 to 61 hits). The kernel's time is not spent in these functions.

| kernel check | without ms | with ms | hits |
|---|---|---|---|
| `mk_cert_wasm_sat_sub` | 3888 | 4287 | 3 |
| `mk_cert_wasm_min` | 3006 | 3444 | 1 |
| `mk_cert_add_acc` | 2682 | 3082 | 21 |
| `mk_cert_len_acc` | 2487 | 2644 | 24 |
| elaborate `lib/nat.opt.disp` (its guards) | 5164 | 5122 | 61 |

A session's native memory is freed only when V8 collects its wrapper, and the N-API finalizer
runs on a later turn of the event loop: `bench-lib.ts`'s `freeSession` collects and yields, or
a loop of fresh sessions grows by about 1 GB per pair.

### Bridge 4: Whole-`lib/` live pass & 3-way ablation (2026-11-29, `origin/main` kernel, `DISP_MEMO_CACHE=0`)

Rebased onto `origin/main`'s callable-type kernel (`T(v)`, `why_at`, `as`, no `certify`/`certs`/`has_tok`):
`emitLibOptDisp` guard loading dropped from 7.5 s → **1.86 s** (~4× faster).

`optimize-lib.ts --ablate --limit 12` auto-discovered **89** definitions across
`lib/{nat,list,option,result,cmp}.disp` (**56** eligible first-order, **24** higher-order deferred),
ranked them by profiler self-steps, and ran all three strategies across the 12-target slice using
cold-equivalent spend accounting (`cachedLlmMs` added back on cache hits):

| strategy | solved | unsound | LLM tokens | cold-equiv spend | baseline (weighted) | MetaLoss |
|---|---|---|---|---|---|---|
| `egg-only` (`enum+lib` + `egg`) | 5 / 12 | 0 | 0 | 8.8 s | 49.3 ms | 8,848.7 ms |
| `claude-only` (`claude:fable`) | 12 / 12 | 0 | 29,255 | 289.7 s | 48.7 ms | 289,668.9 ms |
| `egg+claude` (cascade + `egg`) | **12 / 12** | **0** | **18,598 (−36.4%)** | **181.6 s (−37.3%)** | 47.4 ms | **181,630.6 ms** |

Per-target results under `egg+claude` (`claude:opus` escalation was never needed — Tier 1 solved 5/12
with 0 tokens in 22–67 ms each, and `claude:fable` solved all 7 remaining targets in 1–2 CEGIS rounds;
all 12 verified on graded + Cranelift + V8 `env.t_*` and registered live via `registerWasmMorphism`):

| target | solved by | baseline µs | winner µs | speedup | ops | tokens |
|---|---|---:|---:|---:|---:|---:|
| `List.rev` | `enum+lib` | 1,207.1 | 0.47 | 2,551.2× | 16 | 0 |
| `Nat.saturating_sub` | `enum+lib` | 86.7 | 0.08 | 1,109.1× | 14 | 0 |
| `List.take` | `claude:fable` | 431.2 | 0.46 | 933.7× | 47 | 2,313 |
| `List.len` | `enum+lib` | 202.5 | 0.46 | 444.9× | 15 | 0 |
| `Nat.le` | `claude:fable` | 31.9 | 0.08 | 404.0× | 24 | 1,393 |
| `Nat.min` | `claude:fable` | 13.0 | 0.08 | 157.7× | 27 | 1,543 |
| `List.append` | `claude:fable` | 152.9 | 1.01 | 151.3× | 31 | 1,445 |
| `Nat.add` | `enum+lib` | 34.9 | 0.26 | 136.0× | 15 | 0 |
| `List.last` | `claude:fable` | 149.2 | 1.80 | 82.8× | 96 | 4,949 |
| `Nat.mul` | `claude:fable` | 240.4 | 14.07 | 17.1× | 27 | 1,579 |
| `List.skip` | `enum+lib` | 1.2 | 0.08 | 14.3× | 14 | 0 |
| `Option.unwrap_or` | `claude:fable` | 3.8 | 1.97 | 1.9× | 243 | 5,376 |

Two honest empirical findings from the live run:
- **Rule distillation soundness (Enumo discipline):** across the live pass, `validateRule` admitted **15**
  rules into `rules.json` (all tagged `certified: false`, including `teq-fork-fork: (teq (tmkfork ?x ?y)
  (tmkfork ?x ?z)) => (teq ?y ?z)`) and caught **4 unsound** LLM-proposed rules (`4/19 = 21%` unsound).
- **E-graph polish scope (Fallin observation):** `egg 0.11` measurably shrinks messy arithmetic /
  tree-beta / stack-peephole expressions (e.g. `wasm-cli egraph sum_to_n_closed` rewrites `div_u(x, 2)`
  → `shr_u(x, 1)` with full `explain` traces, and `test/bridge4.test.ts` verifies tree-beta and
  arithmetic shrinkage), while clean control-flow `WTFunc` loops synthesized by `fable` already had
  0 redundant expression ops (`opsBefore == opsAfter`).

### Part 1 & Part 2: Kernel checking-time speedup (`G_k > 1`) & disp-native `Loss`/`Tower` (2026-11-29)

Profiling `lib/kernel/kernel.test.disp` (29M steps) and `lib/wasm/proofs.test.disp` (136M steps) showed
that four functions in `lib/kernel/engine.disp` (`run_ev` 51–52%, `mk_base_s_step` 24–28%, `settle_m`
7–9%, `deliver_m` 3%) accounted for **85.6%–92.0%** of all kernel steps. Changing `E.on_s`/`E.on_k`/`E.on_tf`
to carry function-keyed target lists (`t` empty, `t(fn)` wildcard, `pair(targets, fn)` keyed) and
factoring the pure multi-step Val-boxed loop `advance_ev` (analogous to `m_advance`) put **87.9%** of
`kernel.test.disp` inside `advance_ev`. Compiling `advance_ev` + `twice` to native x86-64 via Cranelift
   (historical prototype `flywheel/kernel-opt.ts`, later replaced by `auto-compile.ts` + `kernel-accel.ts`, 16/16 3-way differential verified, 0 fallbacks) gives:

| suite | tests | without steps | with steps | step ratio | without ms | with ms | speedup `G_k` | hits | fallbacks |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `lib/kernel/kernel.test.disp` | 169 | 34,010,642 | 5,768,490 | 5.9× | 10,453 | 2,933 | **3.56×** | 992 | 0 |
| `lib/kernel/resources.test.disp` | 118 | 14,666,398 | 3,629,480 | 4.0× | 4,995 | 1,653 | **3.02×** | 593 | 0 |
| `lib/kernel/soundness.test.disp` | 47 | 119,723,828 | 1,452,518 | 82.4× | 35,683 | 947 | **37.67×** | 295 | 0 |
| `lib/wasm/proofs.test.disp` | 13 | 178,721,620 | 8,167,006 | 21.9× | 53,247 | 3,198 | **16.65×** | 1,038 | 0 |

Across all 347 tests (104.4 s → 8.73 s, **11.96×** overall), every verdict is bit-for-bit identical;
Stage 3 (`proofs.test.disp`) drops from 53.2 s → 3.2 s (**16.65×**).

`lib/search/scorer.disp` holds the tropical search framing in disp itself (`Score := Option(Nat)`,
`Scorer := Tree -> Score`, `Scorer.of(T, cost)` over callable types `T(x) : Bool`, `Scorer.on(run, cases)`
over an `Evaluator` such as `Evaluator.wasm(fuel)`, `Scorer.staged` towers, `Below`, and `Score.total`),
kernel-verified in `lib/search/scorer.test.disp` (including kernel-checked algebraic and tower
pruning-soundness theorems). `flywheel/disp-loss.ts` wraps any disp `Scorer` handle (or list of them)
directly as Bridge 4 `TowerLevel<WFunc>`s so `EggWorker` and `EnumLibraryWorker` optimize first-class
disp `Scorer` handles (verified in `test/bridge4.test.ts`).

### Steps 1–4: Auto-Install Kernel JIT, Rule Certification, `TApply` Higher-Order Ops & Disp `meta_score` Self-Play (2026-11-29)

1. **Zero-overhead `advance_ev` + Auto-Install JIT + Strict Lint:** Ported keyed hooks onto
   `origin/main`'s split `lib/kernel/engine/{eval,layers}.disp` and hoisted invariant `Eval` fields
   outside `advance_ev`'s inner `fix` loops, cutting pure-disp overhead on `lib/kernel/tests/kernel.test.disp`
   from +17.4% (34.01M) → **+3.1% (29.89M vs 28.97M)**. `src/eval/wasm-eval.ts` now auto-registers
   `wtAdvanceEv()` on `recognizeNative("advance_ev")` (opt-out via `DISP_NO_KERNEL_JIT=1` or
   `--no-native-intercept`), bringing cold `proofs.test.disp` to **~4 s**, `selfcheck.test.disp` to
   **5.7 s**, and `bootstrap.test.disp` to **12.1 s**. All 125 strict lint errors cleared (**0 errors**
   across 103 files).
2. **Formal Rule Certification & LLM Proof Verification:** Added `certify_wt_rule0..3` in
   `lib/wasm/proofs.disp` (18/18 tests) and `certifyRulesWithKernel` + `verifyDispProof` in
   `flywheel/distill.ts`. Across all **26** distilled rules in `rules.json`, disp's kernel formally
   certified **23/26** (`certified: true`, ~7–22 ms/rule); the remaining **3/26** (`teq-fork-fork`,
   `teq-sym`, `teq-fork-same-right`) honestly remain `certified: false` (symbolic unequal-fork `TEq`).
3. **`TApply` (8th Tree Op) & 28-Target `lib/` Pass:** Added `TApply` (`pair("TApply", {f, x} => f(x))`
   in `lib/wasm/{isa,eval}.disp`, `WInstr::TApply` / `LInstr::TApply` / `rt_tapply` / `env.t_apply` /
   `WExpr::TApply { pure: false }` in Rust + Cranelift + V8 + `egg`). Unlocks **22/24** previously
   deferred higher-order `lib/` defs (**80/91** total defs eligible; only `List.ap` and `Option.ap`
   remain deferred). Live pass (`optimize-lib.ts --higher-order/--extra-fo --live --certify`) solved
   **8/8** higher-order combinators (`List.map` **554.3×**, `List.fold` **540.9×**, `List.all` **367.5×**,
   `List.any` **362.3×**, `List.filter` **262.1×**, `Option.map` **34.5×**, `List.find` **12.0×**,
   `Result.map` **6.0×**) and **7/8** additional first-order targets (`List.is_empty` **640.1×**,
   `Nat.dist` **636.1×**, `Nat.lt` **482.0×**, `Nat.max` **390.7×**, `List.get` **201.4×**,
   `Result.unwrap_or` **9.5×**, `Result.is_ok` **2.4×**; `Option.is_some` honestly kept at 1.8 µs
   baseline with 0 regressions) — **27/28** targets accelerated overall, **0 unsound**.
4. **Disp-Native `meta_score` Self-Play & Kernel Self-Opt (`flywheel/meta-opt.ts`):** Evaluated 13
   searcher `Strategy` variants directly via disp's `lib/search/scorer.disp:Score.total` (then named `meta_score`): poisoned unsound
   control returned **`None` (`+∞`, rejected)**; at low call-volume weights, `meta_score` discovered
   `egg-only+noPolish` (**1325** vs `egg-only` 1464, `egg+claude` 2207, `claude-only` 3066) because
   skipping `egg` on already-minimal Tier-1 enum loops saves 1.35 s, while `egg+claude` dominates at
   higher deployment call volumes (12/12 solved, −24.8% tokens vs `claude-only`). Running `egg 0.11`
   on `wtAdvanceEv()` itself shrunk it from **1535 → 1512 ops (−23 ops)** via `peephole:lset_lget_to_ltee`
   across all 4 weight profiles, passing **16/16** differential verification against pure disp `advance_ev`.

### Milestone A (A1–A3): Modular Compositional Compilation & Soundness Gate (2026-11-29)

1. **A1 — Certified L1 `Val.*` Primitives & Link-Time Inliner (`flywheel/inline.ts`):**
   - Cleared all 17 strict `no-deep-pair-chain` lint errors across `lib/wasm/` (**0 errors**).
   - Added universal spec certifiers `certify_wt_spec1` / `certify_wt_spec2` in `lib/wasm/proofs.disp`
     and formally **kernel-certified all 16/16 L1 `Val.*` primitives** (`Val.conc`, `is_conc`,
     `conc_val`, `to_raw`, `stem`, `is_stem_v`, `is_fork_v`, `is_sym`, `fork`, `is_leaf`, `is_stem`,
     `is_fork`, `left`, `right`, `child`, `k_shaped`) universally over all `Tree` (catching a real
     stem-arm discrepancy in `Val.right` vs `pair_snd` during certification).
   - Built `emitInlinedCall`, `composeAndInline`, and `inlineModuleHelpers` (alpha-renamed locals,
     `Ret`/`Br` rewriting to an enclosing `Block`, and `egg 0.11` `certifiedOnly: true` cross-boundary
     simplification).
2. **A2 — Multi-Function `WModule`/`WTModule` + Direct Native `WCall`:**
   - Added `w_call`, `w_module`, `wt_module` to `lib/wasm/{isa,eval}.disp` (with lazy `fix` dispatch
     for self- and mutual-recursion, verified 168/168 on both `wasm-eval` and pure disp `rust-eager-native`).
   - Implemented `WModule` and `WInstr::Call(u64)` across Rust (`decode`, `grade`, `lower`, Cranelift
     `jit` direct native `call` + entry trampoline, `.wasm` `emit`, `egraph::optimize_module`, and
     `register_wasm_morphism`), with a shared `MAX_CALL_DEPTH = 512` recursion guard trapping cleanly
     with `WStatus::Trap` across graded, Cranelift, and V8 (45/45 Rust tests).
3. **A3 — Generic Fuel-Indexed Loop Refinement, `WCall` Congruence, Modular Kernel & `--strict-kernel`:**
   - Added spine-indexed `run_loop_k` + `certify_wt_fuel_loop` (Nat induction) and `certify_wt_list_loop`
     (List induction) to `lib/wasm/proofs.disp`, closing the multi-step loop chaining gap with full
     composed kernel proofs `mk_cert_wt_nat_add_full` and `mk_cert_wt_list_rev_full`, plus universal
     `WCall` & link-time inlining congruence theorems (`mk_cert_wt_call_module`, `mk_cert_inline_equiv`,
     `mk_cert_wt_pair_snd`; **25/25** kernel-checked tests in `lib/wasm/proofs.test.disp`).
   - Built modular `WTModule`s (historical prototype `flywheel/kernel-modular.ts`, later superseded by `auto-compile.ts`) for `hook_has` (2-fn), recursive
     `Val.occurs` (2-fn), and 6-fn `deliver_pure`+`settle_pure` composing certified L1 `Val.*` helpers
     via `WCall` (plus `inlineModuleHelpers` + `egg`), 4-way verified across pure disp, graded,
     Cranelift JIT, and V8.
   - Wired `--strict-kernel` / `DISP_STRICT_KERNEL=1` in `src/eval/wasm-eval.ts` and `src/run.ts`:
     `registerWasmMorphism(spec, prog, arity, certKind?)` accepts `"kernel-certified"` morphisms and
     cleanly refuses any `"bounded-exhaustive"` morphism (including unproved `wtAdvanceEv`) during
     strict proof verification.

## Crate map (`crate/src/`)

| File | What it holds |
|---|---|
| `arena.rs`, `codec.rs`, `memo.rs`, `machine.rs`, `profile.rs`, `snapshot.rs` | rust-eager's base, ported: hash-consed arena with scopes, ternary codec, the growing apply memo (eager-jit's), native `m_advance`, cost centres, the persistent cache (magic `DWSMMEMO`, so no other evaluator loads it) |
| `reduce.rs` | the eager and lazy reducers; `apply(wasm_exec, prog)` suspends, and applying that to `input` calls `step_wasm_exec`, which runs the definition instead whenever `prog` or `input` falls outside the encoding |
| `wasm/mod.rs` | `WInstr`, `WFunc`, `WStatus`, `WResult`, `measure`, and the per-session cache of decoded and compiled programs keyed by handle (swept by `end_scope`) |
| `wasm/u64.rs` | `U64` words as depth-6 balanced bit trees; the all-zero subtrees are built once and rooted, so 0 and small words encode fast |
| `wasm/decode.rs` | trees ⇄ programs, inputs and results |
| `wasm/grade.rs` | the graded interpreter (`run_graded`) |
| `wasm/lower.rs` | operand stack → numbered slots, when stack heights are static; both backends read this |
| `wasm/jit.rs` | `WasmJit`: Cranelift, `fn(args, mem, status) -> u64` |
| `wasm/emit.rs` | `emit_wasm_bytes`: the `.wasm` module (`WTFunc` imports 7 `env.t_*` host functions including `t_apply`) |
| `wasm/egraph.rs` | `egg 0.11` equality saturation over `WExpr` (word + tree ops), purity-guarded constant/leaf folding, two-tier certified vs speculative rule sets, `GradedCost` extraction, `explain_equivalence` traces, and stack/control peepholes |
| `wasm/morphism.rs` | runtime verified-morphism side-table (`registerWasmMorphism`, reflection-invisible dispatch) |
| `wasm/programs.rs` | lib/wasm/morphism.disp's example word and tree programs, in Rust |
| `native.rs` | the N-API `WasmSession` |
| `bin/wasm-cli.rs` | the CLI |
| `tests.rs` | rust-eager's reducer tests plus the Wasm ones (graded vs JIT on every word and tree instruction, the emitted modules run in V8 via `node`, the intercept, morphism table, scope sweeping) |

`WasmSession` has every `EagerSession` method, plus `recognizeWasmExec`, `wasmEmitBytes`,
`wasmEgraphOptimize`, `wasmMeasure`, `wasmMeasureTree` (graded and native runs side by side, with ns timings and
whether they agree), `wasmRunJit`, `wasmJitRunTrees`, `registerWasmMorphism`,
`clearWasmMorphisms`, and `wasmCounters`. 64-bit words cross as decimal strings; trees cross as
session handles.

## How it differs from rust-eager and eager-jit

- **rust-eager** is the plain eager reducer (and a wasm32 build). wasm-eval is that reducer plus
  `wasm_exec`; nothing about tree reduction changes.
- **eager-jit** compiles *tree-calculus code* (lifted combinators) to machine code. wasm-eval
  compiles *Wasm-0/1 programs*, a separate low-level language the disp code builds as data.
  The JIT here is small because Wasm-0/1 is: 64-bit words, locals, structured control, one
  linear memory.

## Semantics notes

The rules are `lib/wasm/eval.disp`'s header; the graded interpreter follows them one for one.
Two of them differ from the first spec draft: a `Br`/`BrIf` past every open label **returns**
the top of the stack (it does not trap), and an instruction whose tag is none of the known ones
runs as `Trap`.

Native code has no fuel and no grade. `wasm_exec` therefore always uses the graded interpreter;
the JIT and the emitted module are for measuring and for callers that already know the run
finishes (`wasmMeasure` runs native code only when the graded run did not run out of fuel). A
function whose stack heights disagree between paths (legal in Wasm-0/1, which is untyped) is
not compiled or emitted; it still runs graded. Compiled code stays mapped until its session
ends, even after `end_scope` drops the program from the cache.
