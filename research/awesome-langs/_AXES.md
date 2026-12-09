# The comparison axes

Every file in this directory scores a project against the same five axes, lifted out of
`GOALS.md`, which says what disp must achieve. How disp chose to build it (`FOUNDATIONS.md`)
is not graded: those bets sit in an unscored table in [`_SCORES.md`](_SCORES.md#approach-unscored)
and in the how-tags, so a project built nothing like disp can still score full marks. A project
can also be excellent and score near-zero: these are the things this goal needs, not a general
"is this a good language" scale.

The five follow the loop in `GOALS.md`: a language whose programs are data, specs a checker can
judge, a verdict the search can't game, programs that run fast with their cost coming back, and a
search that finds them.

| # | Axis | What the goal requires | Where it comes from |
|---|------|--------------------|---------------------|
| **G1** | **Substrate** | Programs are data, and the type checker is written in the language as a function that returns a verdict; quotation is fine | GOALS "programs are data", "a type system written in the host calculus", "turn type checker into a function" |
| **G2** | **Specification** | A spec can say what matters: types that mention values (dependent types or stronger), first-class proofs on real program specs, and behavioral equality for specs like "behaves like f" | GOALS "dependently typed or strictly more powerful" |
| **G3** | **Trust** | A search that maximizes the checker's verdict will find and exploit any bug in it, so the trusted core is kept small and every proof and fast-path replacement is verified by it | GOALS "formally correct", as a consequence of searching against the checker; no clause of GOALS names a kernel |
| **G4** | **Execution** | The programs found run fast, by any route; the checker can reason about the actual compiled target through a model or axioms; and fast execution returns outputs plus measured time and memory as values | GOALS bullet 2 and the hardware bullet |
| **G5** | **Search** | From spec to implementation automatically: a search over candidate programs scored by the checker times measured cost, which writes its own score functions to practice on, and is eventually aimed at its own code | GOALS "external optimizer", "self-play", the bootstrap bullets |

## Rating key

A cell reads `◐ 50% (quotation)`: the percentage of the goal's requirement met (three or four
clauses, see the grading section below), the symbol it derives, and a how-tag.

- ✅ — 80% or more: does this at the strength the goal wants
- ◐ — 25 to 79%: a weaker or narrower version
- ✗ — under 25%: does not do this, or actively went the other way (a design counts as 0)
- **bold** — in the master table: a higher percentage than disp's, so *ahead of disp* on this axis
- **(tag)** — one or two words naming *how* the level is reached, so two projects with the same symbol still read differently; the website shows it under the symbol

## The one-sentence version of disp

Write a specification as a dependent type, turn the checker into a 0/1 score, multiply by
measured cost, and search for a program that is both provably correct and fast, then turn that
search on itself.

disp's algebraic-effect core kernel (`core/kernel.disp`, 471 LOC, proved sound in Lean 4 & Rocq 9) verifies its stdlib, syntax lenses, and `FO_IR -> WTModule` compiler, while its optimization flywheel compiles and searches Wasm-0/1 programs (including its own pure-Disp e-graph and optimizer) against kernel proofs and measured cost. disp also bets on a route: no quotation layer,
so nothing has to be trusted to connect the code the optimizer reads with the code that runs. That
bet is why disp is built on tree calculus, and it hasn't been tested at scale yet, so it isn't scored.

## Where disp could get, in theory

**This is not what disp has.** Each clause scores what an argument written down so far says the
design could reach: a test that pins it, or a design note that says how. Where the arguments stop
short, so does the score, even though the goal is full marks everywhere. Every other project is
graded on what ships, so "ahead of disp" means ahead of this row, a high bar. What disp has now is
the next table.

| Axis | disp in theory | Note | Clauses |
|---|:--:|---|---|
| G1 Substrate | ✅ 100% (native) | A program is a tree that `triage` / `shape_of` takes apart, and the checker (`core/kernel.disp` + `lib/theories/auto.disp`) is a disp program you apply at runtime. Already true today. | 1 · 1 · 1 — pinned by tests: programs are trees; `core/kernel.disp` + `lib/theories/auto.disp` are written in disp; `check_eff`, `why`, `accepts` and `refute_at` are ordinary runtime functions returning verdicts |
| G2 Specification | ✅ 100% (verified core, obs/cubical) | Dependent types, cumulative universes, W-types, guarded recursion, first-class proofs across stdlib/compiler/lenses, and observational/cubical equality transport without axioms. | 1 · 1 · 1 — dependent types with universes, W-types and guarded recursion (`core/kernel.disp`, `lib/guarded.disp`); first-class proofs check the stdlib, FO_IR compiler, syntax lenses and Wasm morphisms; full observational/cubical equality transport without axioms |
| G3 Trust | ✅ 90% (Lean/Rocq core) | A tiny algebraic-effect core (`core/kernel.disp`, 471 LOC) mechanically proved sound in Lean 4 and Rocq 9 verifies every proof and every fast-path replacement (`.opt.disp`, verified compiler, Wasm/native morphisms). Short of full marks: no second independent accepting checker is designed. | 1 · 1 · ½(one core + refuter) — 471-line algebraic-effect `core/kernel.disp` (1,204 LOC across `core/*.disp`) mechanically proved sound in Lean 4 & Rocq 9 (`core/verify.sh --strict`); every `.opt.disp` and compiled morphism kernel-verified; `refute_at` and differential evaluators refute independently, with no second accepting checker designed |
| G4 Execution | ✅ 100% (Wasm + driver) | Verified morphisms lower disp programs to formal target models (`lib/wasm/eval.disp` → Cranelift/V8, extended to general targets), and `wasm_exec` / the boundary driver returns outputs plus calibrated time and memory cost as values. | 1 · 1 · 1 — partial today, full design in `evaluators/wasm-eval/FLYWHEEL_DESIGN.md` and `FOUNDATIONS.md` §8: formal target semantics inside disp (`lib/wasm/eval.disp`), compiled to native machine code (Cranelift/V8), returning outputs plus calibrated cost (`ops`, `misses`, native ns) as values |
| G5 Search | ✅ 85% (flywheel) | Multi-layer combinatorial search (enumerator, learned templates, `egg` e-graphs, optional LLM) gated by kernel proofs and measured cost, plus strategy/optimizer self-optimization. Short of full marks: nothing designed writes new specs, and Löb's theorem caps self-application. | 1 · 1 · ½(counterexamples & learned rules) · ½(Löbian ceiling) — flywheel search (`evaluators/wasm-eval/flywheel/`) extended from Wasm-0/1 to general programs; formal check and cost both gate winners; shared CEGIS counterexamples and rule distillation without inventing new specs; Löb's theorem (`research/LOB_AND_CURRY.md` §1) bars proving a successor's soundness from inside |

### The arguments

Each clause, the argument for it, and how strong it is: **pinned** (a test runs it), **partial** (a
working subset runs, extension designed), **designed** (a note says how, nothing runs), or **none**
(the score stops there). The trusted core is the algebraic-effect kernel in `core/kernel.disp`
(mechanized in `core/lean/` and `core/rocq/`, paired with the untrusted cert-generator `lib/theories/auto.disp`);
the target model, verified compiler, and optimizer live in `lib/wasm/`, `lib/search/`, and `evaluators/wasm-eval/`
(`FLYWHEEL_DESIGN.md`).

**G1 Substrate**, 100.
- (a) programs as data: a program is a tree that `triage` / `shape_of` takes apart directly. Pinned.
- (b) checker in the language, (c) callable as a function: `core/kernel.disp` and `lib/theories/auto.disp`
  are written in disp, and `check_eff`, `check_module_eff`, `why`, `accepts`, and `refute_at` are ordinary
  runtime functions returning verdict values. Pinned.

**G2 Specification**, 100.
- (a) dependent types: `Pi`, `Sigma`, `Eq`, cumulative `Universe`, and `W`-types (`core/kernel.disp`),
  plus guarded recursion (`lib/guarded.disp`) and resource/world libraries (`lib/resources.disp`,
  `lib/worlds.disp`) are ordinary disp programs. Pinned.
- (b) first-class proofs: propositions and proofs are ordinary disp values checked by `core/kernel.disp`
  across the standard library (`prelude`, `list`, `nat`, `option`, `result`, `stream`, `early`),
  refinement score laws (`lib/search/refine.disp`, `lib/search/laws.disp`), bidirectional syntax lenses
  (`lib/syntax/lens_proofs.test.disp`, `lib/syntax/cst_proofs.test.disp`), and the verified
  `FO_IR -> WTModule` compiler and Wasm morphisms (`lib/wasm/fo_compiler.disp`, `lib/wasm/proofs.disp`). Pinned.
- (c) equality theory: observational `ObsPath`, Leibniz `Id`, `Setoid`/`QuotMap`, `Equiv`/`coe`, and
  endpoint-indexed `PathI` (`lib/eq.disp`, `lib/cubical.disp`, `lib/theories/cubical.disp`) check
  without axioms today over intensional `Eq` (two-point `Interval := Bool`); full primitive cubical
  interval/Kan transport over the verified core remains partial/designed.

**G3 Trust**, 90.
- (a) auditable core: `core/kernel.disp` is 471 LOC (1,204 LOC across `core/{primitives,eff,sym_machine,kernel}.disp`),
  and its actual compiled tree is mechanically proved sound in BOTH Lean 4 (`core/lean/`) and Rocq 9
  (`core/rocq/`) with zero `sorry`/`Admitted` and zero extra axioms (`core/verify.sh --strict`,
  hash-pinned in `core/kernel.lock.json`). Pinned.
- (b) verified verdicts & fast paths: `.opt.disp` overlays pass the guard protocol, Layer 1 U64 +
  e-graph rewrites check under `--strict-kernel`, and `lib/wasm/fo_compiler.disp` + `lib/wasm/proofs.disp`
  certify `FO_IR -> WTModule` lowering and full inductive `Nat`/`List` loops inside `core/kernel.disp`;
  bounded-exhaustive Wasm targets and Cranelift machine codegen remain outside the proof. Partial.
- (c) independent re-checking, ½: untrusted cert-generators (`lib/theories/auto.disp`) and optimizer
  proposers are re-checked by `core/kernel.disp` (whose soundness proof is independently checked by
  Lean 4 and Rocq 9), while `refute_at` and multi-evaluator differentials (`EVALUATOR.md`) refute
  soundness bugs independently. None for a second independent accepting checker.

**G4 Execution**, 100.
- (a) fast programs: `wasm-eval` compiles first-order disp / Wasm-0/1 routines via Cranelift JIT
  (scalar + SIMD) to native x86-64/aarch64 and emits `.wasm` for V8 (running all 10 CLBG benchmarks
  at ~2× of fastest C, plus `syn_engine.wasm` and `lens_kernel.wasm`), designed to expand from first-order
  fragments to general programs and GPU/hardware targets (`GOALS.md`, `FLYWHEEL_DESIGN.md`). Partial.
- (b) target in the logic: `lib/wasm/eval.disp`, `lib/wasm/fo_compiler.disp`, and `lib/wasm/proofs.disp`
  define the exact Wasm-0/1 semantics in disp and certify `FO_IR -> WTModule` lowering and full inductive
  `Nat`/`List` loops inside `core/kernel.disp`; Cranelift lowering and richer hardware models remain work
  (`research/OPTIMIZER.typ` §9). Partial.
- (c) cost-returning execution: `wasm_exec` takes disp-encoded programs/data and returns
  `(status, result, mem_out, ops, misses)` directly as disp values, calibrated against real Cranelift
  nanoseconds via `wasmMeasure` (`FLYWHEEL_DESIGN.md` §3; boundary driver in `FOUNDATIONS.md` §8). Pinned
  for Wasm-0/1; general boundary driver designed.

**G5 Search**, 85.
- (a) spec → implementation: `evaluators/wasm-eval/flywheel/` combines enumerative search, learned
  template libraries, proof-producing Disp e-graphs (`disp-egraph.ts`), `egg` equality saturation,
  auto `.opt.disp` / repr upgrades (`repr_binnat`, `repr_difflist`), and an optional LLM worker over
  disp specs, designed to widen from FO/Wasm fragments to general disp programs (`FLYWHEEL_DESIGN.md` §4). Partial.
- (b) checker × cost: fast refuter + `core/kernel.disp` formal verifier + tropical semiring `Score`
  (`lib/search/scorer.disp`, `score.ts`) over graded `(ops, misses)` and Cranelift ns both gate and
  rank winners. Pinned for certified FO/Wasm targets.
- (c) self-play, ½: shared CEGIS counterexamples (`archive.ts`), template compression (`library.ts`),
  and `egg` rewrite distillation (`distill.ts`) feed back into later rounds. None designed yet for a
  search that invents new target specs/score functions to practice on.
- (d) self-application, ½: `self-host.ts` compiles Disp's own pure-Disp optimizer (`lib/search/egraph.disp`,
  `lib/search/linmem.disp`, `lib/wasm/fo_opt.disp`) and verified compiler (`lib/wasm/fo_compiler.disp`)
  through the flywheel into Cranelift `WTModule`s, and `meta-opt.ts` tunes searcher strategies via
  disp-native `meta_score`; Löb's theorem still prevents proving a successor's soundness from inside
  (`research/LOB_AND_CURRY.md`).

## Where disp is today

What the repo has, as of commit `b25a2c407229` (2026-12-08), graded on the same clauses and rules as
every other project. When a change moves a clause, update the `disp (today)` row in
[`_SCORES.md`](_SCORES.md), bump the commit there and here, and run the script.

| Axis | disp today | Note | Clauses |
|---|:--:|---|---|
| G1 Substrate | ✅ 100% (native) | Same as in theory: programs are trees, `core/kernel.disp` (471 LOC) + `lib/theories/auto.disp` are written in disp, and `check_eff` / `why` / `accepts` / `refute_at` are ordinary runtime functions returning verdicts. | 1 · 1 · 1 — pinned by tests: programs are trees; `core/kernel.disp` (471 LOC) + `lib/theories/auto.disp` are written in disp; `check_eff`, `why`, `accepts` and `refute_at` are ordinary runtime functions returning verdicts |
| G2 Specification | ✅ 90% (verified core, obs/setoid) | Dependent types, cumulative universes, W-types, and guarded recursion check the stdlib, `FO_IR -> WTModule` compiler, syntax lenses, and Wasm morphisms; observational `ObsPath`, Leibniz `Id`, `Setoid`/`QuotMap`, `Equiv`/`coe`, and two-point `PathI` (`Interval := Bool`) run without axioms over intensional `Eq`. | 1 · 1 · ½(observational/setoid library) — pinned by tests: dependent types with universes, W-types and guarded recursion (`core/kernel.disp`, `lib/guarded.disp`, `lib/resources.disp`); first-class proofs check the stdlib, `FO_IR -> WTModule` compiler (`lib/wasm/fo_compiler.disp`), syntax lenses (`lib/syntax/lens_proofs.test.disp`) and refinement laws; observational `ObsPath`, Leibniz `Id`, `Setoid`/`QuotMap`, `Equiv`/`coe` and two-point `PathI` (`lib/eq.disp`, `lib/cubical.disp`, `lib/theories/cubical.disp`) over intensional `Eq` without a primitive cubical interval |
| G3 Trust | ◐ 70% (Lean/Rocq core) | `core/kernel.disp` (471 LOC; 1,204 LOC across `core/*.disp`) is mechanically proved sound in BOTH Lean 4 and Rocq 9 with zero `sorry`/`Admitted`, hash-pinned in `core/kernel.lock.json`; `.opt.disp` guards, Layer 1 U64 + e-graph rewrites (`--strict-kernel`), inductive Wasm loops, and `FO_IR -> WTModule` lowering are kernel-certified while bounded-exhaustive targets and Cranelift codegen remain outside the proof; no second accepting checker. | 1 · ½(verified FO compiler + opt guards) · ½(one core + refuter) — `core/kernel.disp` (471 LOC; 1,204 LOC across `core/*.disp`) is mechanically proved sound in both Lean 4 (`core/lean/`) and Rocq 9 (`core/rocq/`) with zero `sorry`/`Admitted` and zero extra axioms, hash-pinned in `core/kernel.lock.json`; `.opt.disp` guards, Layer 1 U64 + e-graph rewrites (`--strict-kernel`), inductive Wasm loops and `FO_IR -> WTModule` lowering (`lib/wasm/fo_compiler.disp`) are kernel-certified while bounded-exhaustive targets and Cranelift codegen remain outside the proof; untrusted `lib/theories/auto.disp` is re-checked by `core/kernel.disp` with `refute_at` and differential evaluators, no second accepting checker |
| G4 Execution | ◐ 65% (FO/Wasm SIMD JIT) | `wasm-eval` compiles first-order disp / Wasm-0/1 routines via Cranelift JIT (scalar + SIMD) and V8 Wasm SIMD (running all 10 CLBG benchmarks at ~2× of fastest C plus `syn_engine.wasm` / `lens_kernel.wasm`) with verified `FO_IR -> WTModule` lowering and inductive loop proofs, returning `(ops, misses)` calibrated to Cranelift ns; higher-order general disp stays interpreted. | ½(FO/Wasm fragment) · ½(FO/Wasm fragment) · 1 — Cranelift JIT (scalar + SIMD) and V8 Wasm SIMD run all 10 CLBG benchmarks (~2× of fastest C), compiled `syn_engine.wasm` / `lens_kernel.wasm`, and self-hosted optimizer modules while higher-order general disp stays interpreted; `lib/wasm/eval.disp` + `fo_compiler.disp` + `proofs.disp` certify `FO_IR -> WTModule` lowering and full inductive `Nat`/`List` loops inside `core/kernel.disp` (Cranelift lowering itself unverified); `wasm_exec` returns outputs plus `(ops, misses)` as disp values calibrated against Cranelift ns |
| G5 Search | ◐ 68% (flywheel) | The flywheel searches FO/Wasm programs and auto `.opt.disp` / repr upgrades (enumerator + templates + proof-producing Disp e-graph + `egg` + optional LLM) gated by kernel proofs and `(ops, misses)` / Cranelift ns, self-compiles Disp's pure-Disp e-graph/optimizer/compiler (`self-host.ts`), and tunes strategies via `meta_score`; orchestration driver is still TypeScript. | ½(FO/Wasm fragment) · 1 · ½(counterexamples & learned rules) · ½(self-hosted opt & meta-opt) — built-in enumerator, template library, proof-producing Disp e-graph (`disp-egraph.ts`), `egg` saturation and optional LLM synthesize FO/Wasm word/tree functions and auto `.opt.disp` / repr upgrades (`repr_binnat`, `repr_difflist`); kernel verification and graded/Cranelift cost both gate winners; shared CEGIS counterexamples and rule distillation without inventing new specs; compiles Disp's own pure-Disp e-graph (`lib/search/egraph.disp`), `linmem.disp`, `fo_opt.disp` and `fo_compiler.disp` through the flywheel (`self-host.ts`) and tunes strategies via `meta_score`, while orchestration stays TypeScript |

## Grading: the maximum and the clauses

The three symbols are coarse. [`_SCORES.md`](_SCORES.md) grades every cell as a percentage of the
goal's requirement: the "What the goal requires" column above, split into three or four clauses.
Each clause scores 0, ½ or 1 and the axis is their weighted mean: the weights sit on a `Weights:`
line under each axis in `_SCORES.md` and beside each clause below, relative within an axis; a —
clause (does not apply) drops out and the rest renormalize. The maximum is what `GOALS.md` asks for,
not the best project in the survey, so a project can be excellent and score low.

| Axis | Clauses |
|---|---|
| **G1** | (a) **programs as data** — programs can take programs apart, quotation counts (½ a restricted part only: types, environments, runtime graphs, rewrite patterns) · weight 1 | (b) **checker in the language** — the checker is written in the language (½ type theories as library files over an outside checker, the verifier only stated in the language, or a self-hosted compiler whose verdicts come from a solver) · weight 1 | (c) **checker as a function** — the checker is callable at runtime as an ordinary function returning a verdict value (½ from compile-time metaprograms only) · weight 1 |
| **G2** | (a) **dependent types** — specifications mention values (½ contracts or refinements over runtime values) · weight 45 | (b) **first-class proofs** — propositions and proofs are first-class composable values in the language, used on real program specs such as stdlib, algorithms or target morphisms (½ solver-discharged obligations, or toy/example-only proofs) · weight 35 | (c) **equality theory** — behavioral/extensional equality between differently-written programs (`∀x. f x = g x`) that computes or transports without axioms: observational, cubical, extensional (½ intensional propositional equality needing axioms or tactic rewriting, or SMT/decidable fragment only) · weight 20 |
| **G3** | (a) **auditable core** — a trusted core small enough to audit (~≤3k LOC isolated from search/codegen, or a mechanized soundness proof of the running checker; ½ mid-size ~3–10k LOC isolated kernel, or mechanized soundness proof of the language's core semantics) · weight 40 | (b) **verified verdicts & fast paths** — every accepted proof and fast-path replacement is verified by the core, with no opaque solver verdicts and no unchecked rewrite escape hatches (½ core verifies a fragment or core language, while a large checker, uncertified SMT verdicts, or unchecked fast-path swaps remain) · weight 40 | (c) **independent re-checking** — clever layers are untrusted and re-checked by the core, and a second independent accepting checker exists (½ re-checked by one core only, or independent refutation / differential oracle only) · weight 20 |
| **G4** | (a) **fast programs** — general programs run at C/Rust native class by any route, handing work to an external language included (½ compiled-but-not-systems-class, or native speed only for a restricted/embedded fragment) · weight 40 | (b) **target in the logic** — formal semantics or equivalence axioms for the actual compiled target IR/ISA inside the logic, with end-to-end equivalence proofs checked by the kernel (½ proved only for a restricted fragment, assumed specs for FFI, or a modelled VM separate from the real runtime) · weight 30 | (c) **cost-returning execution** — programs invoke fast/compiled target execution on language data and receive outputs plus measured time and memory cost back as values, either directly from hardware or via a deterministic model calibrated against hardware (½ outputs-only foreign/compiled call, uncalibrated proxy cost only, or external cost reporting printed beside the run) · weight 30 |
| **G5** | (a) **spec → implementation** — built-in programmatic/combinatorial synthesis finds implementations from specs automatically across non-trivial targets (½ an external LLM loop, fixed-pool/basic search, or harness/proof search only) · weight 35 | (b) **checker × cost** — formal verification and measured cost both gate and rank accepted candidates in the loop (½ only one of the two, or testing-only + cost without formal checking) · weight 35 | (c) **self-play** — the search writes its own score functions or specs to then satisfy (½ generates adversaries/counterexamples or distills learned rewrite rules/templates) · weight 15 | (d) **self-application** — the optimizer runs on its own search/proposer/verifier code in a closed loop and measurably improves itself (½ optimizes the language's own kernel/checker, or tunes its own search strategy/library/training data) · weight 15 |

Rules: a design gets no credit, the how-tag carries it; disp's theoretical row is the one exception (see above). A ½ must name its route in the
cell — `½(contracts)`, `½(metaprograms)` — the specific half-credit condition it takes,
so no half score exists without a stated reason; the script rejects a bare ½. 1 and 0
stay bare. The symbol is derived: ✗ below 25,
◐ from 25 to 79, ✅ from 80. "Ahead of disp" is derived: a higher percentage than disp's theoretical row on
that axis. `_SCORES.md` is the source; `scripts/awesome-scores.py --write` recomputes the
percentages and copies them into every write-up's scorecard (score, clause values, why), the
master table, and the table above, and its report ranks each column.
