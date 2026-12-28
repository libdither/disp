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

disp's algebraic-effect core kernels (`core/min_kernel.disp` 749 LOC and production `core/kernel.disp` 766 LOC, plus 10 extension power tiers in `core/power_kernels.disp`, all proved sound in Lean 4 & Rocq 9 and independently re-checked by two standalone C11 checkers in `core/chk/`) verify its stdlib, presheaf/cubical models, syntax lenses, VDC frontend optimizations (`lib/virtual_double/`), pure-Disp x86-64 translation validator (`lib/x86/verify.disp`), AArch64/Wasm lowerings, and GPU/SPIR-V 1.3 certificates, while its zero-TS self-hosted native compiler and pure-Disp optimization search (`lib/search/`, `lib/legacy_compiler/flywheel/`) compile ordinary pure-Disp CLBG programs and search x86-64/Wasm/recursive-equation programs against kernel proofs and measured cost. disp also bets on a route: no quotation layer,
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
| G1 Substrate | ✅ 100% (native) | A program is a tree that `triage` / `shape_of` takes apart, and the checker (`core/kernel.disp`, `core/power_kernels.disp`, `lib/theories/auto.disp`) and self-hosted compiler are disp programs. Already true today. | 1 · 1 · 1 — pinned by tests: programs are trees; `core/kernel.disp`, `core/power_kernels.disp`, `lib/theories/auto.disp` and the self-hosted compiler (`scripts/bootstrap.sh --verify-fixpoint`) are written in disp; `check_eff`, `accepts` and `accepts_at` are ordinary runtime functions returning booleans |
| G2 Specification | ✅ 100% (verified core, obs/cubical) | Dependent types, cumulative universes, W-types, erased `forall`, capability rows, guarded recursion, 10 verified extension power tiers, first-class proofs across stdlib/x86/Wasm/GPU/lenses, and observational/cubical equality transport without axioms. | 1 · 1 · 1 — dependent types with cumulative universes, W-types, erased `forall`, capability rows, guarded recursion and 10 verified extension power tiers (`core/kernel.disp`, `core/power_kernels.disp`, `lib/guarded.disp`); first-class proofs check the stdlib, x86/Wasm/GPU models, syntax lenses and certified guards; full observational/cubical equality transport without axioms |
| G3 Trust | ✅ 100% (Lean/Rocq + C chk) | A minimal flat-store reference kernel (`core/min_kernel.disp`, 749 LOC) and production kernel (`core/kernel.disp`, 766 LOC, plus 221-line `core/power_kernels.disp`) mechanically proved sound in Lean 4 and Rocq 9 with `CertifiedTransfer` verify every proof and fast-path replacement, with two standalone C11 checkers (`core/chk/`) re-checking exported `.dcert` certificates without Disp tools. | 1 · 1 · 1 — 749-line minimal flat-store `core/min_kernel.disp` (819 LOC with `primitives.disp`) and 766-line production `core/kernel.disp` (1,365 non-test LOC across core files, plus 221-line `core/power_kernels.disp`) mechanically proved sound in Lean 4 & Rocq 9 (`core/verify.sh --strict`, `core/verify_min.sh --strict`, `core/verify_ext.sh --strict`) with `CertifiedTransfer`; every `.opt.disp`, derived equation and compiled target morphism kernel-verified; standalone C11 checkers (`core/chk/{ref_eval.c,disp_chk.c}`) independently re-check exported `.dcert` certificates without Disp tools |
| G4 Execution | ✅ 100% (native x86/ARM/GPU/Wasm) | Verified morphisms and translation validation lower disp programs to formal target models (`lib/x86/`, `lib/aarch64/`, `lib/wasm/`, `lib/gpu/`) compiled to native CPU/GPU/Wasm binaries, returning outputs plus hardware/calibrated time and memory cost as values. | 1 · 1 · 1 — partial today, full design in `CONTINUOUS_RSI.md` and `FOUNDATIONS.md` §8: formal target semantics inside disp (`lib/x86/`, `lib/aarch64/`, `lib/wasm/`, `lib/gpu/`), compiled to native CPU/GPU/Wasm machine code, returning outputs plus hardware/calibrated cost as values |
| G5 Search | ✅ 85% (pure-Disp search) | Pure-Disp combinatorial search (`lib/search/`, `lib/legacy_compiler/flywheel/`: x86 tactics, derived recursive equations, compiler slot search, optional replay-verified LLM) gated by kernel proofs and measured cost, plus self-optimizing compiler generations and policy transfer. Short of full marks: nothing designed writes new specs, and Löb's theorem caps self-application. | 1 · 1 · ½(counterexamples & derived rules) · ½(Löbian ceiling) — pure-Disp search (`lib/search/`, `lib/legacy_compiler/flywheel/`, `CONTINUOUS_RSI.md`) extended from FO/x86/recursive-equation fragments to general disp programs; formal check and hardware/calibrated cost both gate winners; CEGIS counterexamples and derived rewrite rules without inventing new specs; Löb's theorem (`research/LOB_AND_CURRY.md` §1) bars proving a successor's soundness from inside |

### The arguments

Each clause, the argument for it, and how strong it is: **pinned** (a test runs it), **partial** (a
working subset runs, extension designed), **designed** (a note says how, nothing runs), or **none**
(the score stops there). The trusted core is the algebraic-effect kernel in `core/min_kernel.disp`
and `core/kernel.disp` (plus the 10-tier extension stack in `core/power_kernels.disp`, mechanized
in `core/lean/` and `core/rocq/`, independently re-checked by `core/chk/`, and paired with the
untrusted cert-generator `lib/theories/auto.disp`); target models, verified lowerings/validators,
and the pure-Disp optimizer live in `lib/x86/`, `lib/aarch64/`, `lib/wasm/`, `lib/gpu/`,
`lib/virtual_double/`, `lib/search/`, and `lib/legacy_compiler/flywheel/` (`CONTINUOUS_RSI.md`).

**G1 Substrate**, 100.
- (a) programs as data: a program is a tree that `triage` / `shape_of` takes apart directly. Pinned.
- (b) checker in the language, (c) callable as a function: `core/kernel.disp`, `core/power_kernels.disp`,
  `lib/theories/auto.disp`, and the self-hosted compiler (`scripts/bootstrap.sh --verify-fixpoint`,
  Stage-2 == Stage-3 bit-for-bit) are written in disp, and `check_eff`, `check_module_eff`, `accepts`
  and `accepts_at` are ordinary runtime functions returning booleans. Pinned.

**G2 Specification**, 100.
- (a) dependent types: `Pi`, `Sigma`, `Eq`, cumulative `Universe`, `W`-types, erased `forall`
  (`v_k_shaped`), `Cap.Intensional`, composable `TyOp` effects (`core/kernel.disp`), 10 verified
  extension power tiers (`core/power_kernels.disp`), guarded recursion (`lib/guarded.disp`), open PERs
  (`lib/per.disp`), and resource/world libraries (`lib/resources.disp`, `lib/worlds.disp`) are ordinary
  disp programs. Pinned.
- (b) first-class proofs: propositions and proofs are ordinary disp values checked by `core/kernel.disp`
  across the standard library, refinement score laws (`lib/search/refine.disp`, `lib/search/laws.disp`),
  VDC frontend/checker optimizations (`lib/virtual_double/`), bidirectional syntax lenses
  (`lib/syntax/lens_proofs.test.disp`, `lib/syntax/cst_proofs.test.disp`), the x86-64 ISA/encoder/translation
  validator (`lib/x86/proofs.disp`, `lib/x86/proofs_tv.disp`), the verified `FO_IR -> WTModule` compiler
  (`lib/legacy_compiler/fo_compiler.disp`, `lib/wasm/proofs.disp`), and GPU/SPIR-V 1.3 certificates
  (`lib/gpu/proofs.disp`). Pinned.
- (c) equality theory: observational `ObsPath`, Leibniz `Id`, `Setoid`/`QuotMap`, open `PER`,
  `Equiv`/`coe`, two-point `PathI`, De Morgan/Cartesian `Kan` (`lib/presheaf/cubical_kan.disp`,
  `kan_core.disp`, `cart_ua.disp`), and circle 1-groupoid `S1Gpd` (`lib/eq.disp`, `lib/per.disp`,
  `lib/presheaf/`, `lib/groupoid_s1.disp`) check without axioms today over intensional `Eq`; general
  arbitrary-dimensional Kan composition / primitive cubical interval over the verified core remains
  partial/designed.

**G3 Trust**, 100.
- (a) auditable core: `core/min_kernel.disp` is 749 LOC (819 LOC with `primitives.disp`) and production
  `core/kernel.disp` is 766 LOC (1,365 non-test LOC across `core/{primitives,eff,store_buckets,sym_machine,kernel}.disp`,
  plus 221 LOC in `core/power_kernels.disp`); the actual compiled trees are mechanically proved sound
  in BOTH Lean 4 (`core/lean/`) and Rocq 9 (`core/rocq/`) with zero `sorry`/`Admitted` and zero extra
  axioms (`core/verify.sh --strict`, `core/verify_min.sh --strict`, `core/verify_ext.sh --strict`,
  lockfile-pinned in `core/*.lock.json`). Pinned.
- (b) verified verdicts & fast paths: `.opt.disp` and certified guards, VDC frontend/checker proofs,
  the pure-Disp x86-64 translation validator (`lib/x86/verify.disp`, `lib/x86/proofs_tv.disp`),
  `FO_IR -> WTModule` lowering and inductive Wasm loops (`lib/legacy_compiler/fo_compiler.disp`,
  `lib/wasm/proofs.disp`), GPU/SPIR-V 1.3 certificates (`lib/gpu/proofs.disp`), and derived recursive
  equations (`lib/legacy_compiler/flywheel/derive/certificate.disp`) are kernel-certified; the
  standalone runtime and ELF64 linker remain outside the proof. Partial.
- (c) independent re-checking, 1: untrusted cert-generators (`lib/theories/auto.disp`) and optimizer
  proposers are re-checked by the kernel (whose soundness proof is independently checked by Lean 4
  and Rocq 9), and two standalone C11 checkers in `core/chk/` (`ref_eval.c` ~70 LOC running the locked
  `min_kernel` tree, and `disp_chk.c` ~950 LOC implementing the 17 rules directly in C) re-check
  exported `.dcert` certificates without any Disp tools (`python core/chk/test.py` in CI on ~450 certs
  + 400 mutants; sharing `tree.h` and `min_kernel` rule design). Pinned.

**G4 Execution**, 100.
- (a) fast programs: zero-TS self-hosted compiler emits standalone zero-libc Linux x86-64 ELF64
  binaries — all 10 CLBG benchmarks in `bench/clbg/` now compile from ordinary pure Disp via
  `disp build --mode=io` with zero manual x86 assembly and zero staged-DSL generators (automatically
  extracted, certified, and translation-validated `@x86` views using unboxed `U64`/`F64` XMM and
  `BufIO`, tracked in `website/static/benchmarks/native.json`) — alongside AArch64 W^X JIT
  (`lib/aarch64/`, `boot/disp-boot/src/aarch64.rs`), Wasm modules, and SPIR-V 1.3 Vulkan shaders
  (`lib/gpu/spirv.disp`); general higher-order boxed Disp is still not C/Rust systems-class
  (`CONTINUOUS_RSI.md`). Partial.
- (b) target in the logic: `lib/x86/` (`isa.disp`, `eval.disp`, `proofs.disp`, `verify.disp`,
  `proofs_tv.disp`), `lib/aarch64/`, `lib/wasm/` (`eval.disp`, `proofs.disp`, plus legacy
  `lib/legacy_compiler/fo_compiler.disp`), and `lib/gpu/` (`ir.disp`, `eval.disp`, `proofs.disp`)
  define formal target semantics and kernel-checked proofs inside disp; ELF64 linking and the
  standalone runtime remain unverified (`CONTINUOUS_RSI.md`). Partial.
- (c) cost-returning execution: `IO.bench_x86` / `IO.bench_x86_tree` return `(output, rdtscp_cycles)`
  without memory cost, `x86_sim_block_x4` (`lib/x86/sim.disp`) models pipeline cycles only,
  `lib/wasm/eval.disp` (`ops, misses`) is an uncalibrated interpreter cache proxy, and `image_profile`
  reads arena bump-allocations/GC counters only via an external `disp profile` file dump on compiler
  views; a single in-process hardware time + memory value (`FOUNDATIONS.md` §8) remains designed. Partial.

**G5 Search**, 85.
- (a) spec → implementation: the pure-Disp search & flywheel (`lib/search/opt_loop.disp`,
  `lib/legacy_compiler/flywheel/`, built via `self-build --with-optimizer`, zero TypeScript) combines
  x86-64 tactic search (`lib/legacy_compiler/flywheel/x86_flywheel.disp`), derived recursive equations
  (`lib/legacy_compiler/flywheel/derive/`, `lib/legacy_compiler/flywheel/recursive.disp`), compiler
  slot search (`memo`/`x86`), and optional replay-verified LLM proposals, designed to widen from
  FO/x86/recursive-equation fragments to general disp programs (`CONTINUOUS_RSI.md`). Partial.
- (b) checker × cost: `core/kernel.disp` + `lib/x86/verify.disp` + `lib/legacy_compiler/flywheel/elf_audit.disp`
  formal checks and measured hardware cycles/wall time/OOO sim cost (`lib/search/scorer.disp`,
  `lib/search/trial.disp`) both gate and rank winners. Pinned for certified FO/x86/recursive targets.
- (c) self-play, ½: derives, validates, and reuses recursive equations (`derived-equations-v1`) and
  keeps CEGIS counterexamples and policy history across generations without inventing new target specs.
- (d) self-application, ½: `lib/legacy_compiler/flywheel/compiler.disp` and `generation.disp` profile
  the native compiler on its own prover and frontend (`CompilerWork.symbolic`), verify and ELF-audit
  replacement patches in isolated processes, and `policy.disp` / `meta_driver.disp` transfer search
  policies; Löb's theorem still prevents proving a successor's soundness from inside
  (`research/LOB_AND_CURRY.md`).

## Where disp is today

What the repo has, as of commit `9a8739711377` (2026-12-28), graded on the same clauses and rules as
every other project. When a change moves a clause, update the `disp (today)` row in
[`_SCORES.md`](_SCORES.md), bump the commit there and here, and run the script.

| Axis | disp today | Note | Clauses |
|---|:--:|---|---|
| G1 Substrate | ✅ 100% (native) | Same as in theory: programs are trees, `core/kernel.disp`, `core/power_kernels.disp`, `lib/theories/auto.disp`, and the zero-TS self-hosted compiler (`scripts/bootstrap.sh --verify-fixpoint`) are written in disp, and `check_eff`, `accepts` and `accepts_at` are ordinary runtime functions returning booleans. | 1 · 1 · 1 — pinned by tests: programs are trees; `core/kernel.disp`, `core/power_kernels.disp`, `lib/theories/auto.disp` and the zero-TS self-hosted compiler (`scripts/bootstrap.sh --verify-fixpoint`) are written in disp; `check_eff`, `accepts` and `accepts_at` are ordinary runtime functions returning booleans |
| G2 Specification | ✅ 90% (verified core, obs/presheaf) | Dependent types, cumulative universes, W-types, erased `forall`, capability rows, open PERs, guarded recursion, and 10 verified extension power tiers check the stdlib, x86-64/AArch64/Wasm/GPU proofs, VDC frontend optimizations, syntax lenses, and certified guards; axiom-free `ObsPath`, `Setoid`, `PER`, De Morgan/Cartesian `Kan`, and `S1Gpd` models run over intensional `Eq` without general Kan `comp`. | 1 · 1 · ½(obs/presheaf/cubical models) — pinned by tests: dependent types with cumulative universes, W-types, erased `forall` (`v_k_shaped`), capability rows, open PERs (`lib/per.disp`), guarded recursion and 10 Lean/Rocq-verified extension power tiers (`core/kernel.disp`, `core/power_kernels.disp`); first-class proofs check the stdlib, x86-64/AArch64/Wasm/GPU proofs (`lib/x86/proofs.disp`, `lib/x86/proofs_tv.disp`, `lib/legacy_compiler/fo_compiler.disp`, `lib/wasm/proofs.disp`, `lib/gpu/proofs.disp`), syntax lenses, VDC frontend optimizations (`lib/virtual_double/`) and certified guards; axiom-free observational `ObsPath`, `Setoid`, `PER`, De Morgan/Cartesian `Kan` (`lib/presheaf/cubical_kan.disp`, `kan_core.disp`, `cart_ua.disp`) and `S1Gpd` models (`lib/eq.disp`, `lib/groupoid_s1.disp`) over intensional `Eq` without a primitive cubical interval or general Kan `comp` |
| G3 Trust | ✅ 80% (Lean/Rocq + C chk) | `core/min_kernel.disp` (749 LOC) and `core/kernel.disp` (766 LOC; 1,365 non-test LOC across active core files, plus 221-line `core/power_kernels.disp`) are mechanically proved sound in BOTH Lean 4 and Rocq 9 with zero `sorry`/`Admitted`, lockfile-pinned, and independently re-checked by two standalone C11 checkers (`core/chk/{ref_eval.c,disp_chk.c}`); `.opt.disp`/certified guards, VDC proofs, pure-Disp x86-64 translation validator, Wasm/GPU certificates, and derived equations are kernel-certified while the standalone runtime and ELF linker remain outside the proof. | 1 · ½(verified x86/Wasm/GPU + opt guards) · 1 — `core/min_kernel.disp` (749 LOC; 819 LOC with `primitives.disp`) and `core/kernel.disp` (766 LOC; 1,365 non-test LOC across active core files, plus 221-line `core/power_kernels.disp`) are mechanically proved sound in both Lean 4 (`core/lean/`) and Rocq 9 (`core/rocq/`) with zero `sorry`/`Admitted` and zero extra axioms (`core/verify.sh --strict`, `core/verify_min.sh --strict`, `core/verify_ext.sh --strict`), lockfile-pinned; `.opt.disp`/certified guards, VDC frontend/checker proofs, pure-Disp x86-64 translation validator (`lib/x86/verify.disp`, `lib/x86/proofs_tv.disp`), `FO_IR -> WTModule` lowering (`lib/legacy_compiler/fo_compiler.disp`), GPU/SPIR-V certificates (`lib/gpu/proofs.disp`) and derived recursive equations (`lib/legacy_compiler/flywheel/derive/certificate.disp`) are kernel-certified, while the standalone runtime and ELF linker remain outside the proof; untrusted `lib/theories/auto.disp` is re-checked by the kernel, and two standalone C11 checkers (`core/chk/{ref_eval.c,disp_chk.c}`, tested in CI on ~450 certs + 400 mutants) re-check `min_kernel` `.dcert` certificates without Disp tools (sharing `tree.h` and `min_kernel` rule design) |
| G4 Execution | ◐ 50% (pure-Disp x86/ARM/GPU/Wasm) | Zero-TS self-hosted compiler emits standalone zero-libc Linux x86-64 ELF64 binaries — all 10 CLBG tasks in `bench/clbg/` compile from ordinary pure Disp via `disp build --mode=io` with zero manual x86 assembly and zero staged-DSL generators — plus AArch64 W^X JIT, Wasm, and SPIR-V 1.3 Vulkan shaders, while general higher-order boxed Disp is still not C/Rust systems-class; formal semantics/proofs cover x86/AArch64/Wasm/GPU fragments; `IO.bench_x86_tree` returns hardware cycles without memory cost and `image_profile` reads arena counters via an external `disp profile` file dump. | ½(pure-Disp FO/BufIO x86 + AArch64/GPU/Wasm) · ½(x86/AArch64/Wasm/GPU fragments) · ½(cycles only; file-dumped allocs) — zero-TS self-hosted compiler emits standalone zero-libc Linux x86-64 ELF64 binaries — all 10 CLBG benchmarks in `bench/clbg/` now compile from ordinary pure Disp via `disp build --mode=io` with zero manual x86 assembly and zero staged-DSL generators (automatically extracted, certified, and translation-validated `@x86` views using unboxed `U64`/`F64` XMM and `BufIO`, tracked in `website/static/benchmarks/native.json`) — alongside AArch64 W^X JIT (`lib/aarch64/`, `boot/disp-boot/src/aarch64.rs`), Wasm modules, and SPIR-V 1.3 Vulkan shaders (`lib/gpu/spirv.disp`), while general higher-order boxed Disp is still not C/Rust systems-class; formal target semantics and kernel-checked proofs cover x86-64 (`lib/x86/proofs.disp`, `lib/x86/proofs_tv.disp`), AArch64, Wasm (`lib/wasm/eval.disp`, `lib/wasm/proofs.disp`) and GPU IR (`lib/gpu/proofs.disp`) fragments while ELF64 linking and the standalone runtime remain unverified; `IO.bench_x86` / `IO.bench_x86_tree` return `(output, rdtscp_cycles)` without memory cost, `x86_sim_block_x4` models pipeline cycles only, `lib/wasm/eval.disp` (`ops, misses`) is an uncalibrated interpreter proxy, and `image_profile` reads arena bump-allocations/GC counters only via an external `disp profile` file dump (no single in-process hardware time + memory value) |
| G5 Search | ◐ 68% (pure-Disp search) | Pure-Disp search & flywheel (`lib/search/opt_loop.disp`, `lib/legacy_compiler/flywheel/`, zero TypeScript, built via `self-build --with-optimizer`) runs x86 tactic search, derived recursive equations, compiler slot search, and optional replay-verified LLM proposals gated by kernel/TV/ELF checks and measured cycles/wall time, profiling and self-optimizing the native compiler's own prover/frontend and transferring search policies. | ½(FO/x86/recursive-eqs) · 1 · ½(counterexamples & derived rules) · ½(self-optimizing native compiler) — pure-Disp search & flywheel (`lib/search/opt_loop.disp`, `lib/legacy_compiler/flywheel/`, zero TypeScript, built via `self-build --with-optimizer`) runs x86 tactic search (`lib/legacy_compiler/flywheel/x86_flywheel.disp`), derived recursive equations (`lib/legacy_compiler/flywheel/derive/`, `lib/legacy_compiler/flywheel/recursive.disp`), compiler slot search (`memo`/`x86`) and optional replay-verified LLM proposals over FO/x86/recursive-equation targets; kernel verification (`core/kernel.disp`, `lib/x86/verify.disp`, `lib/legacy_compiler/flywheel/elf_audit.disp`) and measured hardware cycles/wall time/OOO sim cost both gate winners; derives, validates and reuses recursive equations and counterexamples without inventing new specs; profiles its own prover/frontend (`lib/legacy_compiler/flywheel/generation.disp`, `lib/legacy_compiler/flywheel/compiler.disp`), audits ELF self-patches in isolated processes and transfers search policies (`lib/legacy_compiler/flywheel/policy.disp`, `lib/legacy_compiler/flywheel/meta_driver.disp`) |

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
