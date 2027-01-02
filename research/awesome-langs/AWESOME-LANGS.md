# AWESOME-LANGS

Languages and systems surveyed against **disp**'s goals, January 2027.
Scored on the five axes defined in [`_AXES.md`](_AXES.md); one file per project with
the full argument. The survey began in August 2026: activity dates verified via the GitHub API on 2026-08-03
(Mojo: 2026-08-18, the day its compiler went open source; Telomare: 2026-08-26; Stellogen: 2026-09-04; Nock/Hoon: 2026-09-12; Thermite: 2026-09-14; HVM4 and Bend 2: 2026-09-17; Narya, Dedukti / Lambdapi and Andromeda 2: 2026-09-30; Vine: 2026-11-11; Vx: 2026-11-25). Rattle / AnTT was checked on 2026-12-18; Blood was checked on 2026-12-22; Omega was checked on 2026-12-31; XHC was checked on 2027-01-02.

**disp in one sentence:** write a spec as a dependent type, turn the checker into a
0/1 score, multiply by measured cost, search for a program that is both provably
correct and fast — then turn that search on itself.

| Axis | Short name |
|---|---|
| **G1** | Substrate: programs as data, the checker a function in the language |
| **G2** | Specification: dependent types, proofs, equality |
| **G3** | Trust: a small core the search can't game, every proof and fast path verified |
| **G4** | Execution: fast programs, the target in the logic, cost returned as values |
| **G5** | Search: spec → implementation, self-play, self-application |

---

## The master table

Cells are `symbol percent`: the share of what `GOALS.md` asks for, per [`_AXES.md`](_AXES.md) clauses; ✅ from 80%, ◐ from 25%, ✗ below · **bold = ahead of disp's theoretical row on that axis** · the two disp rows are what its design could reach, by the arguments written down so far (not something disp has), and what it has today, as of the commit named in [`_AXES.md`](_AXES.md#where-disp-is-today) · the write-ups carry the how-tags and clause values

| Project | G1 | G2 | G3 | G4 | G5 | Closest to disp on |
|---|:--:|:--:|:--:|:--:|:--:|---|
| *disp theoretical* | ✅ 100% | ✅ 100% | ✅ 100% | ✅ 100% | ✅ 85% | not built: [what the design's arguments reach](_AXES.md#where-disp-could-get-in-theory) |
| *disp today* | ✅ 100% | ✅ 90% | ✅ 80% | ◐ 50% | ◐ 68% | [what the repo has](_AXES.md#where-disp-is-today) as of `9a8739711377` |
| [**HVM4 / Interaction Calculus**](hvm4.md) | ✗ 17% | ✗ 0% | ✗ 0% | ◐ 55% | ✗ 18% | the *search substrate*: label-coordinated duplication and superposition, shipped but dormant |
| [**Bend 2 / BendTT / BendRT**](bend2.md) | ✗ 0% | ◐ 72% | ◐ 40% | ◐ 55% | ◐ 35% | the shipped *law / proof / gate* loop, and consistency from affinity instead of universes |
| [**Vine / Ivy / IVM**](vine.md) | ✗ 17% | ✗ 0% | ✗ 0% | ◐ 35% | ✗ 0% | the *net runtime* disp's Rust net evaluator was modelled on; copying done by code, so one copier is enough |
| [**Metamath Zero**](metamath-zero.md) | ◐ 67% | ◐ 35% | ✅ 100% | ◐ 50% | ✗ 0% | the *kernel* + hardware model + self-verification |
| [**Verus**](verus.md) | ✗ 0% | ◐ 50% | ✗ 0% | ◐ 70% | ◐ 52% | *delivered outcomes* — verified fast systems code from specs |
| [**Rattle / AnTT**](rattle.md) | ✅ 83% | ✅ 100% | ◐ 30% | ✅ 85% | ◐ 42% | cubical proofs of systems code, including handwritten vector instructions in a linked executable |
| [**F\* / Low\* / Pulse**](fstar-lowstar-pulse.md) | ◐ 67% | ✅ 90% | ✗ 20% | ✅ 85% | ✗ 0% | the *shipping baseline*: dependent spec → verified fast C |
| [**Lean 4**](lean4.md) | ✅ 100% | ✅ 90% | ✅ 80% | ◐ 35% | ◐ 35% | *spec power* + where the AI provers live |
| [**Nova**](nova.md) | ✗ 0% | ✅ 82% | ✅ 90% | ✗ 0% | ✗ 0% | the *equality* answer + certificate/kernel split |
| [**Blight**](blight.md) | ✗ 17% | ✅ 82% | ✅ 100% | ✗ 0% | ✗ 0% | the *kernel architecture*, independently reinvented |
| [**Soma**](soma.md) | ✗ 0% | ◐ 45% | ✗ 0% | ◐ 55% | ✗ 0% | same four ingredients, assembled for speed |
| [**fiat-crypto + CryptOpt + Jasmin**](fiat-crypto-cryptopt-jasmin.md) | ✅ 100% | ✅ 90% | ✅ 80% | ✅ 85% | ◐ 70% | the *whole endgame*, at 1/1000th scope |
| [**Velvet / Loom / WybeCoder**](velvet-loom-wybecoder.md) | ✅ 100% | ✅ 90% | ✅ 80% | ✗ 0% | ◐ 35% | the *agentic proof loop*, with numbers |
| [**Agda / Cubical**](agda-cubical.md) | ◐ 50% | ✅ 100% | ✗ 20% | ✗ 15% | ✗ 0% | cubical equality; reflection-by-quotation contrast |
| [**Narya**](narya.md) | ✗ 0% | ◐ 72% | ✗ 20% | ✗ 0% | ✗ 0% | the *interval-free* equality answer, shaped like disp's per-type metadata |
| [**Dedukti / Lambdapi**](dedukti-lambdapi.md) | ◐ 33% | ✅ 90% | ◐ 60% | ✗ 0% | ◐ 35% | *types as library files* over one small checker, and rewrite rules as overlays without a license |
| [**Andromeda 2**](andromeda.md) | ◐ 50% | ✅ 82% | ◐ 70% | ✗ 0% | ✗ 0% | the *LCF nucleus* for dependent theories, and an equality checker built from user rules |
| [**Idris 2 / QTT**](idris2-qtt.md) | ✅ 83% | ✅ 90% | ✗ 20% | ◐ 35% | ✗ 0% | the *grading* formalism disp's cost ledger uses |
| [**CakeML + Pancake**](cakeml-pancake.md) | ✗ 0% | ◐ 50% | ✅ 100% | ✅ 85% | ✗ 0% | verified *all the way to the binary* |
| [**ATS3 / Xanadu**](ats-xanadu.md) | ◐ 33% | ✅ 80% | ✗ 20% | ◐ 55% | ✗ 0% | the 25-year prior attempt at G2+G4 |
| [**Vow**](vow.md) | ✗ 17% | ◐ 40% | ✗ 0% | ◐ 55% | ◐ 35% | the *agent-facing interface* |
| [**Dafny**](dafny.md) | ✗ 0% | ◐ 50% | ✗ 0% | ✗ 15% | ◐ 35% | calibration: what AI writes best |
| [**NanoLang**](nanolang.md) | ✗ 0% | ✗ 0% | ✗ 20% | ◐ 70% | ✗ 0% | mechanized metatheory, solo |
| [**Rust cluster**](rust-verification-cluster.md) | ✗ 0% | ✅ 90% | ◐ 50% | ◐ 70% | ◐ 35% | the competition, and the fallback |
| [**Mojo**](mojo.md) | ✗ 17% | ✗ 22% | ✗ 0% | ◐ 55% | ◐ 35%ᶠ | one language at every stage, at industrial scale |
| [**Vx**](vx.md) | ✗ 0% | ◐ 50% | ✗ 0% | ◐ 70% | ✗ 0% | the *hardware model in the type system*, and a field report on how a solver-backed checker goes wrong |
| [**LogosLang**](logoslang.md) | ✗ 17% | ✗ 0%ᵈ | ✗ 0% | ◐ 55% | ✗ 0% | nearest indie statement of disp's thesis |
| [**Acorn**](acorn.md) | ✗ 0% | ◐ 35% | ✗ 20% | ✗ 0% | ◐ 42% | *local* neural proposer in the loop |
| [**Salt**](salt.md) | ✗ 0% | ◐ 40% | ✗ 0% | ◐ 35%ᶜ | ✗ 0% | proof-coverage as a continuous signal |
| [**Telomare** (Stand-In Language)](telomare.md) | ✗ 17% | ✗ 22% | ✗ 0% | ✗ 15%ᵗ | ✗ 0% | the *static cost bound*: totality by inferred iteration counts, `--certificate`/`--meter` |
| [**Stellogen**](stellogen.md) | ✅ 100% | ✗ 22% | ◐ 40% | ✗ 0% | ✗ 0% | *types as user-space test suites*; the usine/usage split disp's early claim prototype re-derived, with the same function-type gap |
| [**Nock / Hoon**](nock-hoon.md) | ✅ 100% | ✗ 0% | ◐ 40% | ◐ 35% | ✗ 0% | the *substrate*: a frozen reflective combinator VM whose jets are `.opt.disp` overlays without licenses |
| [**Thermite**](thermite.md) | ✗ 0% | ◐ 50% | ◐ 50% | ◐ 70% | ◐ 42% | the *enumerated trust ledger* and the CI-budgeted generated skill — two of this survey's steal items, shipped |
| [**Blood**](blood.md) | ◐ 50% | ✗ 22% | ✗ 0% | ◐ 70% | ✗ 8% | *first-class runtime cost values* (`std.perf`, `@budget`) plus a content-addressed incremental verdict cache and static `needs`/`provide` effects |
| [**Omega**](omega.md) | ◐ 33% | ✅ 90% | ◐ 30% | ◐ 70% | ✗ 0% | *zero-LLVM, zero-SMT verified systems*: predicative sMLTT proof kernel, checked `asm machine`, and mandatory linear-time `PSINWIT\0` native PCC |
| [**XHC**](xhc.md) | ✅ 100% | ◐ 72% | ✗ 0% | ◐ 35% | ✗ 0% | *whole-program GRIN Haskell + bolted-on 2LTT*: self-hosted modular `xhc-tc` library, pre-GRIN `EraseCubical` gate, `VerifiedRule` injection, and a field report on unsound surface cubical hooks |
| [**Indie AI-first cluster**](indie-ai-first-cluster.md) | ✗ 17% | ◐ 40% | ✗ 0% | ◐ 50% | ◐ 42% | LSTS shares the library-not-kernel thesis |
| [**Graveyard**](graveyard.md) | — | — | — | — | — | what happens when this is attempted |

ᵈ designed, not built · ᶜ claimed, unverified provenance · ᶠ cost-only parameter sweeps, not program search · ᵗ static iteration bounds, no native speed

---

## How close is anyone to disp's actual goal?

**Nobody has the whole loop.** The closest external system that ships is fiat-crypto + CryptOpt: a Rocq checker,
assembly that beats compilers, and a search scored by that checker and measured cost, for
straight-line code only. Nobody's search writes its own score functions yet, and nobody has aimed an optimizer at its own full codebase end-to-end.

disp's theoretical row is not comparable to the others: it is what the design's arguments say
disp could reach, while the others show what ships. Compare them with the *disp today* row instead: a 749-line minimal flat-store kernel (`core/min_kernel.disp`) and 766-line production algebraic-effect kernel (`core/kernel.disp`, plus 10 verified extension power tiers in `core/power_kernels.disp`) mechanically proved sound in Lean 4 & Rocq 9 and re-checked by two standalone C11 checkers (`core/chk/`), a zero-TS self-hosted native ELF64 compiler (all 10 CLBG benchmarks in `bench/clbg/` compiled from ordinary pure Disp via `disp build --mode=io`, alongside AArch64 W^X JIT, while general higher-order boxed Disp is still not C/Rust systems-class), certified pure-Disp x86-64 translation validation (`lib/x86/verify.disp`), a SPIR-V 1.3 Vulkan GPU backend, and pure-Disp search/flywheel loops (`lib/search/`, `lib/legacy_compiler/flywheel/`) that profile and self-optimize the compiler itself.

disp's bet is about the route: a substrate with no quotation layer, so the optimizer reads the same
thing that runs, with nothing trusted to connect the two. Lean and Rocq meet the goal's substrate
requirement through quotation, so this is a claim that disp's route is easier to self-apply. It is
untested at scale, and the [unscored approach table](_SCORES.md#approach-unscored) tracks who shares it.

### Closest by axis

- **G1 (substrate):** disp, Lean, Rocq (through MetaCoq), Nock, Stellogen and [XHC](xhc.md) (through `xhc-th` quotation and self-hosted modular `xhc-tc` libraries) have programs as data
  and a checker written in the language as an ordinary function. Nock has never pointed its checker
  at a search; Stellogen cannot run what it inspects. Only disp, Nock and Stellogen do it without
  quotation, which is not scored.
- **G2 (specification):** Lean, Rocq, Agda and Idris have far larger mature libraries than disp, and on equality
  Nova (extensional), Agda, Blight and [AnTT](rattle.md) (cubical) and Narya (observational) have built-in computable transport,
  whereas disp's minimal verified core (`core/kernel.disp`) currently encodes observational `ObsPath`, Leibniz `Id`,
  `Setoid`/`QuotMap`, open `PER`, two-point `PathI`, lawful 2-box `CartKan`, `CartUA.GluePSh`, and circle 1-groupoid `S1Gpd`
  in axiom-free libraries (`lib/eq.disp`, `lib/per.disp`, `lib/presheaf/`, `lib/groupoid_s1.disp`)
  without a primitive cubical interval or general Kan `comp`. Dedukti and Andromeda let the user add equality rules: Dedukti assumes
  they are confluent and terminating, Andromeda admits only the shapes its checker can use soundly.
- **G3 (trust):** MM0, Blight and CakeML lead with tiny audited cores and independent second checkers; Nova, Lean and
  Rocq match the architecture, and Dedukti exists to re-check other provers. disp's minimal 749-line flat-store core
  (`core/min_kernel.disp`) and 766-line production core (`core/kernel.disp`, 1,365 non-test LOC across active core files,
  plus 221-line `core/power_kernels.disp`) are mechanically proved sound in both Lean 4 (`core/lean/`) and Rocq 9
  (`core/rocq/`) with zero `sorry`/`Admitted`, independently re-checked by two standalone C11 checkers in `core/chk/`
  (`ref_eval.c` and `disp_chk.c`), and certify `.opt.disp`/certified guards, VDC frontend optimizations, the pure-Disp
  x86-64 translation validator (`lib/x86/verify.disp`), `FO_IR -> WTModule` lowering, GPU/SPIR-V 1.3 certificates
  (`lib/gpu/proofs.disp`), and derived recursive equations.
- **G4 (execution):** Verus/Rust ≈ Mojo ≈ Vx ≈ ATS ≈ Soma ≈ Bend 2 on raw speed; CakeML, MM0 and the
  Jasmin/bedrock2 line have the verified path to the machine, Low* a model of C, and Vx a declared
  model of the memory hierarchy that its type checker reads and prices transfers with: a model of
  the machine's resources, where the others model what its instructions do.
  [Rattle](rattle.md) carries contracts from its intermediate representation to an x86-64 Linux
  process model, even when a verified assembly routine replaces a loop, while [Omega](omega.md)
  pairs a zero-LLVM native backend and closed checked-assembly catalog with mandatory linear-time
  `PSINWIT\0` native PCC verification over emitted x86-64/AArch64 machine code. On cost-returning execution,
  [Blood](blood.md)'s `std.perf` leads by returning monotonic time, heap allocs/bytes, buffer copies,
  RSS, and hardware PMU counters directly in-process as Blood values; disp's `IO.bench_x86` /
  `IO.bench_x86_tree` return hardware `rdtscp` cycles as values without memory cost (`image_profile`
  reads arena bump-allocations/GC counters via an external `disp profile` file dump on compiler views,
  `lib/x86/sim.disp` models pipeline cycles only, and `lib/wasm/eval.disp` is an uncalibrated
  interpreter cache proxy), while CryptOpt's measuring lives in its external tool and HVM4, Vine and
  Telomare only print cost beside the run.
- **G5 (search):** CryptOpt (randomized, certified) and Verus+IDS (neural, with cost in the loop)
  lead externally; HVM4's superposition enumeration ships for values only and is dormant, and Bend 2's search is
  a commercial LLM outside the language. disp's pure-Disp search & flywheel (`lib/search/opt_loop.disp`,
  `lib/legacy_compiler/flywheel/`, zero TypeScript, built via `self-build --with-optimizer`) pairs x86 tactic search,
  derived recursive equations (`lib/legacy_compiler/flywheel/derive/`), compiler slot search (`memo`/`x86`), and
  optional replay-verified LLM proposals with kernel/translation-validator/ELF-audit certification, measured hardware
  cycles/wall time, self-optimizing compiler generations, and policy transfer.

### The four results that most change the picture

1. **Inductive Deductive Synthesis** (Berkeley+Google, May 2026): autonomously
   produced verified distributed KV stores for **7/7 consistency specs**, some
   **3× faster than published human-verified systems**, with performance
   benchmarks *inside* the verification loop. disp's stated endgame, achieved for
   a real workload — using Verus + an LLM, not a reflective calculus. → `verus.md`
2. **WybeCoder** (Meta, 2026): Lean/Velvet proof success went from **4.9%
   single-shot to 74.1% agentic** on the same benchmark. The gain came from search
   structure (subgoal decomposition, conflict-driven revision), not model scale.
   → `velvet-loom-wybecoder.md`
3. **CryptOpt is unmaintained since June 2024.** The one project whose architecture
   matched disp's endgame exactly — untrusted randomized search + verified
   equivalence checker + measured on-CPU cost — stopped. → `fiat-crypto-cryptopt-jasmin.md`
4. **Bend 2 shipped (September 2026) by dropping the interaction-net runtime.** The
   company that built the only superposition-search substrate moved its product to
   affine ownership and compiled C, kept dependent types and proofs, and dropped its
   cost counter. The search half and the proof half now live in different repos, and
   the search half is dormant. → `bend2.md`, `hvm4.md`

---

## What to steal, ranked by value per unit of effort

1. **Evaluate egg/e-graphs before building more bespoke rewrite machinery** for Q1.
   ROVER-style certificate emission (replayed by a kernel) is disp's §12
   architecture, already working. → `../../archive/docs/interaction-net-superposition-optimizer.typ` (the archived e-graph/ic-net analysis)
2. **Soma's flat/heap tiering.** Duplication of flat values is a free register copy;
   only heap types pay for SUP/ERA. Directly attacks disp's measured no-memo tax.
   → `soma.md`
3. **HVM4's label algebra, as shipped code.** disp's open Q2 is HVM4's feature set;
   `src/hvm.c`'s DUP/SUP rules and the collapser's priority queue are readable
   today, though the repo has sat "before launch" since May 2026 and its own company
   shipped Bend 2 on a runtime without nets. → `hvm4.md`
4. **A benchmark.** DafnyBench took Dafny from 68%→96% in a year by making progress
   measurable. disp now has initial suites (`bench/suite/`, `bench/antt/`, `bench/assoc/`, `bench/proposals/`),
   but still needs a broader synthesis arena like Bend 2's tiered law-proving directory to test generalization.
   → `dafny.md`, `velvet-loom-wybecoder.md`, `bend2.md`
5. **Structured, machine-readable checker output** (Vow's JSON-for-agents) plus a
   **fallback ladder** (Velvet: SMT → tactics → property testing). `Ok false` gives
   a proposer nothing. Thermite ships both, with every degrade a named outcome; Bend 2
   ships the simplest form, a human-owned laws file and an AI-owned proof file with the
   checker as the gate. → `vow.md`, `velvet-loom-wybecoder.md`, `thermite.md`, `bend2.md`
6. **Proof-coverage as a continuous build metric** with graceful degradation to
   runtime checks. A second smooth signal beside cost. → `salt.md`
7. **A CI-enforced `TRUST_ASSUMPTIONS.md` / axiom ledger.** Thermite's per-clause trust
   profiles + `#[slag]` inventory + audit chain is this, as the project's central idea.
   → `indie-ai-first-cluster.md` (Verity), `metamath-zero.md` (thinking-sand), `thermite.md`
8. **Source-directed `.compile()`** as the reflection escape hatch — full
   reflectivity by default, native speed on demand. → `logoslang.md`
9. **Scope the first real win like CryptOpt or Pancake did:** one narrow domain
   where search terminates and the equivalence checker can be small and verified.
   → `fiat-crypto-cryptopt-jasmin.md`, `cakeml-pancake.md`
10. **Mechanized metatheory for the core kernel** *(done for `core/kernel.disp`)*: `core/lean/`
    and `core/rocq/` now mechanically prove soundness of the exported core kernel trees with zero
    `sorry`/`Admitted` (`core/verify.sh --strict`), giving the external anchor Q5 needs.
    → `nanolang.md`
11. **Inferred iteration bounds as a static cost certificate**, with the two failure kinds
    named (budget exhausted vs. input nothing bounds) and the analysis cached in a
    compile-once artifact. → `telomare.md`
12. **A spec-level conformance vector file for the substrate** (Nock's `norm/tests.json`: 63
    vectors including crash cases). disp cross-checks its Rust bootstrapper, native ELF runtime,
    and standalone C checkers, but no third party can yet run a standalone substrate vector file
    against a fresh backend. → `nock-hoon.md`
13. **The jet failure catalogue as a checklist for `.opt.disp` overlays:** registration by
    side effect, matching on intensional identity, silent loss under hint drift, mismatches
    visible only in traces, no differential check in production. → `nock-hoon.md`
14. **A CI-enforced token budget on a generated language reference:** derive the
    agent-facing reference from the elaborator's own vocabulary and let a token budget
    veto surface growth ("any feature that doesn't fit doesn't ship"). Bend 2 caps
    every tracked file in the repo the same way. → `thermite.md`, `bend2.md`
15. **Per-test cost snapshots in the repo.** Vine commits every test's step counts, heap
    peak and parallel depth beside its expected output, so a change that makes any program
    costlier shows up in the diff. disp measures cost per run and compares by hand.
    → `vine.md`
16. **Treat the checker's glue as the attack surface.** Vx's z3 post lists five months of a
    solver-backed checker proving false things, every one in the glue rather than the solver: a
    missing solver that answered "proved" for ten weeks, skipped facts, facts that outlived their
    variable. Its rules: a proof that did not run is a failed proof, and each part of the prover is
    broken on purpose to check a test fails (108 breaks of its borrow checker, 15 missed).
    `core/kernel.test.disp` does adversarial exploit checking for the core kernel. → `vx.md`
17. **A machine file the checker reads.** Vx declares each part's memory spaces, capacities,
    bandwidths and edges in a file, checks placements and prices transfers against it before code
    exists, and states vendor figures as unverified rather than fitting them. A working format for
    the resource side of the hardware bullet of `GOALS.md`. → `vx.md`
18. **Test which rewrites the proof rules forbid.** [Rattle](rattle.md#what-disp-could-borrow)
    proves that a particular call can be inlined and that changing its answer or making it loop
    violates the same rule. Use a valid rewrite and two impossible ones to test each new rule.
19. **Transitive-cone pure-test verdict caching and `@budget` allocation gates.**
    [Blood](blood.md#what-disp-could-borrow) caches pure (`needs {}`, fiber-free) test verdicts
    by compiler image, target, flags, and transitive dependency cone digest, and exposes
    compiler-tracked heap allocation and buffer-copy counters both as `std.perf` values and as
    `@budget(max_heap_allocs: 0)` test assertions, alongside private `VerifiedUnit` emission tokens.
20. **Linear-time native Proof-Carrying Code (`PSINWIT\0`) and fact-transport conservation.**
    [Omega](omega.md#what-disp-could-borrow) gates every emitted x86-64/AArch64 binary with an
    independent single-pass PCC verifier consuming only checked IR, raw `.text` bytes, and a
    BLAKE3-committed flat witness (instruction decode, span coverage, ABI/callee-saved invariants,
    value homes, and obligation/trap backing), and enforces an exact stage-boundary fact
    conservation law (`tools/fact_dashboard`) that fails CI on any unexplained fact loss.
21. **Fail-closed pre-lowering erasure gates, bounded `aegraph` LIR simplification, and `Searchable` encoder round-trips.**
    [XHC](xhc.md#what-disp-could-borrow) enforces `checkFcNoCubical` inside `Xhc.Grin.Lower` so no
    un-erased proof symbol can leak into codegen, runs a 362-line Cranelift-style bounded acyclic
    e-graph weighted by `(Steps, Allocs)` in LIR, checks EVEX/VEX instruction encoders exhaustively
    with `forAllSearchable`, and ships a dedicated `xhc-soundness-audit` exploit suite in CI — while
    its live `hit`/`sym (ua e)` soundness holes show why curated negative tests cannot substitute for
    a verified kernel.

---

## The uncomfortable finding

Two of them, stated plainly:

**disp's weakest clauses are the ones it identified as its spine.** FOUNDATIONS Part V
says equality (the intensional/extensional gap) is make-or-break Q1. This survey confirms
disp holds half an equality theory and half a rewrite license, while two small projects
(Nova, Blight) already have working equality theories by choosing different foundations,
and egg has a tooled, certificate-emitting rewrite engine for the first-order fragment.
Bend 2 is a data point the other way: it also chose intensional equality with no
extensionality principle, and shipped a working proof language on it, rewriting by
hand through an explicit motive.

**The thing disp wants to automate is the thing AI provers are worst at.** The
production verdict from the Rust→Lean pipeline (Runtime Verification + Ethereum
Foundation, May 2026): AI provers are a productivity multiplier for structural
lemmas and linear arithmetic, but **weak at domain-specific algebra and
loop-invariant discovery, and spec design stays human**. Proof-*closing* is getting
solved; invariant *discovery* and implementation *synthesis* are not. disp's G5
needs the second category.

Both point the same way: nobody has aimed a search at itself, so that spot is open, but disp
has only a small search so far, and whether its no-quotation route gets there first is untested.
