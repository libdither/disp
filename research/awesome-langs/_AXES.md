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

disp's evaluator-map kernel runs over its stdlib and Wasm-0/1 morphisms, and its optimization flywheel searches Wasm-0/1 programs against kernel proofs and measured cost. disp also bets on a route: no quotation layer,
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
| G1 Substrate | ✅ 100% (native) | A program is a tree that `triage` / `shape_of` takes apart, and the checker (`accepts`, `why`, `refute_at`) is a disp program you apply at runtime. Already true today. | 1 · 1 · 1 — pinned by tests: programs are trees; `lib/kernel/` is written in disp; `accepts`, `why` and `refute_at` are ordinary runtime functions returning verdicts |
| G2 Specification | ✅ 100% (eval-map, cubical) | Dependent types, cumulative universes, guarded recursion, first-class proofs across stdlib/target morphisms, and observational + cubical `Path` equality with computable transport and `S1` HIT. Already true today. | 1 · 1 · 1 — pinned by tests: dependent types with universes and guarded recursion (`lib/kernel/`, `lib/ext/`); first-class proofs check the stdlib, categorical laws and Wasm morphisms; observational and cubical `Path` (`lib/kernel/formers/path.disp`, `lib/ext/cubical.disp`) compute transport and univalence |
| G3 Trust | ✅ 90% (eval-map kernel) | A small audited evaluator-map kernel (`lib/kernel/`) verifies every proof and every fast-path replacement (`.opt.disp`, Wasm/native morphisms). Short of full marks: no second independent accepting checker is designed. | 1 · 1 · ½(one core + refuter) — shrinking `lib/kernel/` toward an auditable core over the tree machine; every `.opt.disp` and compiled morphism is kernel-verified; `refute_at` and differential evaluators refute independently, but no second accepting checker is designed |
| G4 Execution | ✅ 100% (Wasm + driver) | Verified morphisms lower disp programs to formal target models (`lib/wasm/eval.disp` → Cranelift/V8, extended to general targets), and `wasm_exec` / the boundary driver returns outputs plus calibrated time and memory cost as values. | 1 · 1 · 1 — partial today, full design in `evaluators/wasm-eval/FLYWHEEL_DESIGN.md` and `FOUNDATIONS.md` §8: formal target semantics inside disp (`lib/wasm/eval.disp`), compiled to native machine code (Cranelift/V8), returning outputs plus calibrated cost (`ops`, `misses`, native ns) as values |
| G5 Search | ✅ 85% (flywheel) | Multi-layer combinatorial search (enumerator, learned templates, `egg` e-graphs, optional LLM) gated by kernel proofs and measured cost, plus strategy/kernel self-optimization. Short of full marks: nothing designed writes new specs, and Löb's theorem caps self-application. | 1 · 1 · ½(counterexamples & learned rules) · ½(Löbian ceiling) — flywheel search (`evaluators/wasm-eval/flywheel/`) extended from Wasm-0/1 to general programs; formal check and cost both gate winners; shared CEGIS counterexamples and rule distillation without inventing new specs; Löb's theorem (`research/LOB_AND_CURRY.md` §1) bars proving a successor's soundness from inside |

### The arguments

Each clause, the argument for it, and how strong it is: **pinned** (a test runs it), **partial** (a
working subset runs, extension designed), **designed** (a note says how, nothing runs), or **none**
(the score stops there). The core checker is the evaluator-map kernel in `lib/kernel/` (`TYPE_SYSTEM.typ`,
`TYPE_SYSTEM_GOALS.md`); the target model and optimizer live in `lib/wasm/` and `evaluators/wasm-eval/`
(`FLYWHEEL_DESIGN.md`).

**G1 Substrate**, 100.
- (a) programs as data: a program is a tree that `triage` / `shape_of` takes apart directly. Pinned.
- (b) checker in the language, (c) callable as a function: `lib/kernel/` is written in disp, and
  `accepts`, `why`, and `refute_at` are ordinary runtime functions returning verdict values. Pinned.

**G2 Specification**, 100.
- (a) dependent types: `Pi`, `Sigma`, cumulative `Universe`, guarded recursion (`Later`/`Always`/`Nu`),
  and resource/effect formers (`lib/ext/resources.disp`) are ordinary self-contained disp programs. Pinned.
- (b) first-class proofs: propositions and proofs are ordinary disp values checked by `lib/kernel/`
  across the standard library (`prelude`, `list`, `nat`, `option`, `result`, `stream`), categorical/monad
  laws (`lib/kernel/tests/categorical_laws.disp`), refinement score laws (`lib/search/refine.disp`),
  and Wasm-0/1 target morphisms (`lib/wasm/proofs.disp`). Pinned.
- (c) equality theory: observational `Path` (`lib/kernel/formers/path.disp`) and Cartesian cubical
  `Path` (`lib/ext/cubical.disp`, `Glue`, `Kan.{coe,hcom}`, `S1` HIT) satisfy the shared law suite
  `lib/hott/spec.disp` (`Funext`, `Happly`, `QuotIntro`, `Ua`, `Coe`, `coe_ua`) with computable
  transport. Pinned.

**G3 Trust**, 90.
- (a) auditable core: `lib/kernel/` is an isolated evaluator-map kernel (`TYPE_SYSTEM_GOALS.md`),
  being shrunk toward an auditable ~≤3k LOC core (or externally proved sound over the tree machine);
  Löb's theorem means soundness rests on an external anchor (`research/LOB_AND_CURRY.md` §1). Partial
  (currently ~3.8k LOC).
- (b) verified verdicts & fast paths: `.opt.disp` overlays pass the guard protocol and Wasm-0/1
  replacements are licensed by kernel-checked morphism theorems (`lib/wasm/proofs.disp`), with no
  opaque solver verdicts; full coverage of loops/closed forms and verified lowering remain work. Partial.
- (c) independent re-checking, ½: untrusted search/proposers are re-checked by `lib/kernel/`, while
  `refute_at` and multi-evaluator differential testing (`EVALUATOR.md`, 4-way Wasm checks) refute
  soundness bugs independently. None for a second independent accepting checker.

**G4 Execution**, 100.
- (a) fast programs: `wasm-eval` compiles Wasm-0/1 routines via Cranelift JIT to native x86-64/aarch64
  and emits `.wasm` for V8 (`evaluators/wasm-eval/README.md`), designed to expand from hot fragments
  to general programs and GPU/hardware targets (`GOALS.md`, `FLYWHEEL_DESIGN.md`). Partial.
- (b) target in the logic: `lib/wasm/eval.disp` defines the exact Wasm-0/1 semantics in disp and
  `lib/wasm/proofs.disp` certifies morphism theorems inside `lib/kernel/`, designed to cover full
  loops, memory, and richer hardware models (`research/OPTIMIZER.typ` §9). Partial.
- (c) cost-returning execution: `wasm_exec` takes disp-encoded programs/data and returns
  `(status, result, mem_out, ops, misses)` directly as disp values, calibrated against real Cranelift
  nanoseconds via `wasmMeasure` (`FLYWHEEL_DESIGN.md` §3; boundary driver in `FOUNDATIONS.md` §8). Pinned
  for Wasm-0/1; general boundary driver designed.

**G5 Search**, 85.
- (a) spec → implementation: `evaluators/wasm-eval/flywheel/` combines enumerative search, learned
  template libraries, `egg` equality saturation, and an optional LLM worker over disp specs, designed
  to widen from Wasm-0/1 fragments to general disp programs (`FLYWHEEL_DESIGN.md` §4). Partial.
- (b) checker × cost: fast refuter + `lib/kernel/` formal verifier + tropical semiring `Score`
  (`lib/search/scorer.disp`, `score.ts`) over graded `(ops, misses)` and Cranelift ns both gate and
  rank winners. Pinned for certified Wasm-0/1 targets.
- (c) self-play, ½: shared CEGIS counterexamples (`archive.ts`), template compression (`library.ts`),
  and `egg` rewrite distillation (`distill.ts`) feed back into later rounds. None designed yet for a
  search that invents new target specs/score functions to practice on.
- (d) self-application, ½: `kernel-opt.ts` / `kernel-modular.ts` optimize `lib/kernel/` itself
  (`advance_ev`, `Val.*`, `deliver_pure`) and `meta-opt.ts` runs disp-native `meta_score` over searcher
  strategies, designed to eventually run the optimizer on its own disp code (third Futamura projection);
  Löb's theorem still prevents proving a successor's soundness from inside (`research/LOB_AND_CURRY.md`).

## Where disp is today

What the repo has, as of commit `d9ede0c4a5e8` (2026-12-03), graded on the same clauses and rules as
every other project. When a change moves a clause, update the `disp (today)` row in
[`_SCORES.md`](_SCORES.md), bump the commit there and here, and run the script.

| Axis | disp today | Note | Clauses |
|---|:--:|---|---|
| G1 Substrate | ✅ 100% (native) | Same as in theory: programs are trees, `lib/kernel/` is written in disp, and `accepts` / `why` / `refute_at` are ordinary runtime functions returning verdicts. | 1 · 1 · 1 — pinned by tests: programs are trees; `lib/kernel/` is written in disp; `accepts`, `why` and `refute_at` are ordinary runtime functions returning verdicts |
| G2 Specification | ✅ 100% (eval-map, cubical) | Dependent types, cumulative universes, and guarded recursion check the stdlib, categorical laws, and Wasm morphisms; observational and cubical `Path` compute transport, univalence, and `S1` HIT. | 1 · 1 · 1 — pinned by tests: dependent types with universes and guarded recursion (`lib/kernel/`, `lib/ext/`); first-class proofs check the stdlib, categorical laws, refinement laws and Wasm morphisms; observational and cubical `Path` (`lib/kernel/formers/path.disp`, `lib/ext/cubical.disp`) compute transport and univalence |
| G3 Trust | ◐ 50% (eval-map kernel) | `lib/kernel/` (~3.8k LOC) checks stdlib, `.opt.disp` guards, and straight-line Wasm morphisms, while loop/closed-form Wasm wins still rely on bounded checks and the Rust intercept is differentially tested rather than verified; no second accepting checker. | ½(mid-size kernel) · ½(partial fast-path certs) · ½(one core + refuter) — `lib/kernel/` is ~3.8k LOC audited by exploit/soundness suites; `.opt.disp` guards and straight-line Wasm wins are kernel-certified while loop/closed-form wins fall back to bounded tests and the Rust intercept is differentially checked; `refute_at` and multi-evaluator differentials refute independently but no second accepting checker exists |
| G4 Execution | ◐ 65% (Wasm-0/1 JIT) | `wasm-eval` compiles Wasm-0/1 word and tree routines via Cranelift JIT and V8 against `lib/wasm/eval.disp`, returning `(ops, misses)` as disp values calibrated to Cranelift ns; general disp code still runs interpreted and loop-chaining proofs are incomplete. | ½(Wasm fragment) · ½(Wasm fragment) · 1 — Cranelift JIT and V8 run Wasm-0/1 word/tree routines at native speed while general disp code stays interpreted; `lib/wasm/eval.disp` models Wasm-0/1 in disp with end-to-end proofs for straight-line ops and single peel steps only; `wasm_exec` returns outputs plus `(ops, misses)` as disp values calibrated against Cranelift `wasmMeasure` ns |
| G5 Search | ◐ 68% (flywheel) | The flywheel searches Wasm-0/1 programs (enumerator + learned templates + `egg` + optional LLM) gated by kernel proofs and `(ops, misses)` / Cranelift ns, optimizes hot kernel routines, and runs disp-native `meta_score` over strategies; still limited to Wasm-0/1 fragments and TS-hosted search code. | ½(Wasm fragment) · 1 · ½(counterexamples & learned rules) · ½(kernel & meta-opt) — built-in enumerator, template library, `egg` saturation and optional LLM synthesize small Wasm-0/1 word/tree functions; kernel verification and graded/Cranelift cost both gate winners; shared CEGIS counterexamples and rule distillation without inventing new specs; optimizes `lib/kernel/` (`wtAdvanceEv`, `Val.*`) and tunes strategies via disp `meta_score`, while the flywheel itself is still TypeScript |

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
