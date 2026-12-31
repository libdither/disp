# Scores

Every score, in one place (2026-12-28). Each axis's maximum is what `GOALS.md` asks for, split into
three or four clauses in [`_AXES.md`](_AXES.md#grading-the-maximum-and-the-clauses); every clause
scores 0, ½ or 1 and the axis percentage is their weighted mean. The write-ups' scorecard notes are the
evidence. `†` marks a value taken from general knowledge beyond the write-up; `?` marks a clause the
write-up does not settle (scored 0, percentage provisional); `—` marks a clause that does not apply
(left out of the mean). Rows follow the master table, disp first. disp has two rows. **disp (theoretical)** is not what disp has: each clause scores what an existing argument says the design could reach, pinned by a test or written in a design note, and a clause with no argument scores what the argument stops at. The arguments are in [`_AXES.md`](_AXES.md#the-arguments). **disp (today)** is what the repo has, checked as of commit `9a8739711377` (2026-12-28); bump the commit when you re-check it. Every other row is graded on what ships, and "ahead of disp" means ahead of the theoretical row. This file is the source:
`scripts/awesome-scores.py --write` recomputes the percentages and copies every cell into the
write-ups, the master table and disp's own table.

## G1 Substrate

(a) programs can take programs apart, quotation counts (½ a restricted part only: types, environments, runtime graphs, rewrite patterns) · (b) the checker is written in the language (½ type theories as library files over an outside checker, the verifier only stated in the language, or a self-hosted compiler whose verdicts come from a solver) · (c) the checker is callable at runtime as an ordinary function returning a verdict value (½ from compile-time metaprograms only)

Weights: 1 · 1 · 1

| Project | a | b | c | % | Why |
|---|:-:|:-:|:-:|--:|---|
| disp (theoretical) | 1 | 1 | 1 | 100 | pinned by tests: programs are trees; `core/kernel.disp`, `core/power_kernels.disp`, `lib/theories/auto.disp` and the self-hosted compiler (`scripts/bootstrap.sh --verify-fixpoint`) are written in disp; `check_eff`, `accepts` and `accepts_at` are ordinary runtime functions returning booleans |
| disp (today) | 1 | 1 | 1 | 100 | pinned by tests: programs are trees; `core/kernel.disp`, `core/power_kernels.disp`, `lib/theories/auto.disp` and the zero-TS self-hosted compiler (`scripts/bootstrap.sh --verify-fixpoint`) are written in disp; `check_eff`, `accepts` and `accepts_at` are ordinary runtime functions returning booleans |
| HVM4 / Interaction Calculus | ½(runtime graphs) | 0 | 0 | 17 | terms are runtime graph nodes ([`src/hvm.c`](https://github.com/HigherOrderCO/HVM4/blob/6defdfc7dae2a3cca5dd6e74ed0612385b5646a8/src/hvm.c)) with no in-language inspection; untyped, no checker |
| Bend 2 / BendTT / BendRT | 0 | 0 | 0 | 0 | no reflection; templates re-parse closed source text at compile time; the checker ([`bend2/bend.ts`](https://github.com/bendlang/bend/blob/698b3c9094b8/bend2/bend.ts)) is TypeScript |
| Vine / Ivy / IVM | ½(types only) | 0 | 0 | 17 | built-in structure traits let library code take a type apart field by field ([`Show`](https://github.com/VineLang/vine/blob/cf0c325834d5bf4c8d43aa36f7fb76faf2496988/root/debug/Show.vi#L172), `Eq`, `Fork` are derived that way), never code; the checker is Rust |
| Metamath Zero | 1 | ½(verifier stated in MM0) | ½(metaprograms) | 67 | MM1 metaprograms manipulate terms and invoke the elaborator's proof checker at compile time via `refine`/`add-thm!` ([`mm1.md`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/mm0-hs/mm1.md#L598-L624), [`verify.rs`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/mm0-rs/src/elab/verify.rs#L11-L12)); [`verifier.mm0`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/examples/verifier.mm0) states the verifier in MM0 while the standalone `mm0-c` verifier is C and external |
| Verus | 0 | 0 | 0 | 0 | ghost code is erased; the checker is not a Verus program |
| Rattle / AnTT | 1 | ½(foreign kernel) | 1 | 83 | the self-hosted compiler handles terms and derivations, but the [final proof check](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/antt/src/lib.rt#L4-L14) runs in Rust |
| F* / Low* / Pulse | 1 | ½(solver verdict) | ½(metaprograms) | 67 | [Meta-F*](https://github.com/FStarLang/FStar/blob/6c959fbd4225f64ac209e2f166308b7897f8b19b/src/tactics/FStarC.Tactics.V2.Builtins.fst) reflects syntax; [F* is self-hosted](https://github.com/FStarLang/FStar/tree/6c959fbd4225f64ac209e2f166308b7897f8b19b/src/typechecker) but Z3 gives the verdicts; tactics can call the typechecker |
| Lean 4 | 1 | 1 | 1 | 100 | [`Expr`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Expr.lean) is programs-as-data; [`lean4lean`](https://github.com/digama0/lean4lean/blob/23fd0341e823a332ce5df21a1897c8afcbf34471/README.md) is a checker for Lean written in Lean, an ordinary function |
| Nova | 0 | 0 | 0 | 0 | standard elaborator and kernel pipeline ([`NovaPipeline.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaPipeline.txt)), written in Idris 2 |
| Blight | ½(syntax-rules macros) | 0 | 0 | 17 | compile-time `syntax-rules` macros rewrite raw s-expressions before elaboration ([`macros.rs`](https://github.com/sjqtentacles/blight/blob/43fc6f56d1f7/crates/blight-elab/src/macros.rs#L1-L14)) with no runtime quotation or term inspection; the kernel ([`blight-kernel`](https://github.com/sjqtentacles/blight/blob/43fc6f56d1f7/crates/blight-kernel/src/lib.rs#L1-L34)) is Rust |
| Soma | 0 | 0 | 0 | 0 | conventional [compiler pipeline](https://github.com/gmntl/soma/tree/2883df25496b/compiler) in Lean and Rust |
| fiat-crypto + CryptOpt + Jasmin | 1 | 1 | 1 | 100 | Gallina deep embeddings ([`fiat-crypto`](https://github.com/mit-plv/fiat-crypto/tree/5899c99a657329d6453530345e23d5898f96dcf4/src/Arithmetic)); [MetaCoq's safe checker](https://github.com/MetaCoq/metacoq/blob/12e029c84d1113dc432f6865c6ae605237186fd8/README.md) is Rocq's checker written in Rocq, an ordinary function |
| Velvet / Loom / WybeCoder | 1 | 1 | 1 | 100 | inherits Lean's [`Expr`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Expr.lean) and [`lean4lean`](https://github.com/digama0/lean4lean/blob/23fd0341e823a332ce5df21a1897c8afcbf34471/README.md) |
| Agda / Cubical | 1 | 0 | ½(metaprograms) | 50 | `quoteTerm`/`unquote` ([`Agda.Builtin.Reflection`](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/src/data/lib/prim/Agda/Builtin/Reflection.agda)); the checker is Haskell, reachable through the TC monad |
| Narya | 0 | 0 | 0 | 0 | no reflection API; the checker is OCaml |
| Dedukti / Lambdapi | ½(rewrite patterns) | ½(theories as files) | 0 | 33 | rules match unevaluated calls; each type theory is a [library file](https://github.com/Deducteam/Dedukti/tree/b828866d2163/libraries/theories) but the checker is OCaml |
| Andromeda 2 | ½(object judgements) | ½(theories as files) | ½(metaprograms) | 50 | [AML](https://www.andromeda-prover.org/language.html#operations) matches object judgements and calls the nucleus; theories are user files over an OCaml nucleus |
| Idris 2 / QTT | 1 | 1 | ½(metaprograms) | 83 | [elaborator reflection](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/libs/base/Language/Reflection.idr); Idris 2 is [written in Idris 2](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/src/Core/TT.idr) |
| CakeML + Pancake | 0 | 0 | 0 | 0 | conventional verified compiler; the proofs live in HOL4 |
| ATS3 / Xanadu | 0 | 1 | 0 | 33 | no programs-as-data; the [compiler](https://github.com/githwxi/ATS-Xanadu/tree/441e38379424e136f0febc5ed09c59bc2302573d/srcgen2) is written in ATS |
| Vow | 0 | ½(solver verdict) | 0 | 17 | macros excluded on purpose ([`vow_design.md`](https://github.com/vow-lang/vow/blob/a9f4a90822bd/docs/vow_design.md)); the compiler is self-hosted but ESBMC gives the verdicts |
| Dafny | 0 | 0 | 0 | 0 | none |
| NanoLang | 0 | 0 | 0 | 0 | none |
| Rust cluster | 0 | 0 | 0 | 0 | the checkers are separate tools over Rust |
| Mojo | ½(types only) | 0 | 0 | 17 | [`reflect[T]`](https://github.com/modular/modular/blob/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/stdlib/std/reflection/reflect.mojo) reads type structure only; the checker is C++ |
| Vx | 0 | 0 | 0 | 0 | no reflection on code or types; `comptime` runs Vx while compiling; the checker is Rust |
| LogosLang | ½(walk only) | 0 | 0 | 17 | the Logic Graph ([`DESIGN.md`](https://github.com/ThobiasKnudsen/LogosLang/blob/6fc6e8098016/DESIGN.md)) is walkable today; self-rewriting and the proof layer are unbuilt |
| Acorn | 0 | 0 | 0 | 0 | none |
| Salt | 0 | 0 | 0 | 0 | none |
| Telomare (Stand-In Language) | ½(env only) | 0 | 0 | 17 | a closure's environment can be projected ([`Machine.hs`](https://github.com/Stand-In-Language/stand-in-language/blob/4e97040795d6/src/Telomare/Machine.hs)), its code cannot; every analysis is Haskell |
| Stellogen | 1 | 1 | 1 | 100 | code is a term that shape checkers unify against ([`KERNEL.md`](https://github.com/engboris/stellogen/blob/bf992848b0ef/KERNEL.md)); types are library constellations you can apply |
| Nock / Hoon | 1 | 1 | 1 | 100 | formulas are nouns ([spec](https://docs.urbit.org/nock/definition)); Hoon's checker is written in Hoon ([`hoon.hoon`](https://github.com/urbit/urbit/blob/87d1772c31a5/pkg/arvo/sys/hoon.hoon)), and `mint` and `nest` are ordinary gates |
| Thermite | 0 | 0 | 0 | 0 | Forge is an external tool and programs are never data |
| Blood | ½(types & sigs) | 1 | 0 | 50 | [`std.meta`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/std/meta.blood#L258-L282) reflects types, layouts, services and fn signatures (never bodies) for `@deriver` AST generation; the ~624k-LOC compiler (`check/`, `own/`, `prove/`) is [self-hosted in pure Blood](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/compiler/README.md#L3-L16) with no external solver; no user-callable checker function |
| Omega | ½(types & exports) | ½(partial self-host) | 0 | 33 | [`reflect.omg`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/source/library/core/types/reflect.omg#L8-L46) and `{psi}/inspect.omg` reflect type schemas, callable metadata and export rosters (never code bodies, [`reflection.md`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/wiki/spec/language/reflection.md#L474)); `source/` is a 4.04M-LOC Omega compiler reaching Stage 1 ELF while Rust remains the reference compiler and Stage 2 / `PublishedPsi` parity are still open ([`linux_x86_64.md`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/wiki/benchmarks/linux_x86_64.md#L88-L133)); checker is not a user-callable runtime function |
| Indie AI-first cluster | 0 | ½(one member) | 0 | 17 | contracts + SMT on a host; [LSTS](https://github.com/Lambda-Mountain-Compiler-Backend/LSTS/blob/7e2db115eb5e/README.md)'s compiler is mostly written in LSTS |

## G2 Specification

(a) specifications mention values (½ contracts or refinements over runtime values, 1 dependent types) · (b) propositions and proofs are first-class composable values in the language, used on real program specs such as stdlib, algorithms or target morphisms (½ solver-discharged obligations, or toy/example-only proofs) · (c) behavioral/extensional equality between differently-written programs (`∀x. f x = g x`) that computes or transports without axioms: observational, cubical, extensional (½ intensional propositional equality needing axioms or tactic rewriting, or SMT/decidable fragment only)

Weights: 45 · 35 · 20

| Project | a | b | c | % | Why |
|---|:-:|:-:|:-:|--:|---|
| disp (theoretical) | 1 | 1 | 1 | 100 | dependent types with cumulative universes, W-types, erased `forall`, capability rows, guarded recursion and 10 verified extension power tiers (`core/kernel.disp`, `core/power_kernels.disp`, `lib/guarded.disp`); first-class proofs check the stdlib, x86/Wasm/GPU models, syntax lenses and certified guards; full observational/cubical equality transport without axioms |
| disp (today) | 1 | 1 | ½(obs/presheaf/cubical models) | 90 | pinned by tests: dependent types with cumulative universes, W-types, erased `forall` (`v_k_shaped`), capability rows, open PERs (`lib/per.disp`), guarded recursion and 10 Lean/Rocq-verified extension power tiers (`core/kernel.disp`, `core/power_kernels.disp`); first-class proofs check the stdlib, x86-64/AArch64/Wasm/GPU proofs (`lib/x86/proofs.disp`, `lib/x86/proofs_tv.disp`, `lib/legacy_compiler/fo_compiler.disp`, `lib/wasm/proofs.disp`, `lib/gpu/proofs.disp`), syntax lenses, VDC frontend optimizations (`lib/virtual_double/`) and certified guards; axiom-free observational `ObsPath`, `Setoid`, `PER`, De Morgan/Cartesian `Kan` (`lib/presheaf/cubical_kan.disp`, `kan_core.disp`, `cart_ua.disp`) and `S1Gpd` models (`lib/eq.disp`, `lib/groupoid_s1.disp`) over intensional `Eq` without a primitive cubical interval or general Kan `comp` |
| HVM4 / Interaction Calculus | 0 | 0 | 0 | 0 | untyped; the typed language became Bend 2, which does not run on this runtime |
| Bend 2 / BendTT / BendRT | 1 | ½(small library) | ½(propositional) | 72 | affine dependent types with Type : Type, laws proven by defs over a small Base; quantities &0/&1/&2 are a usage grade; intensional J with a written motive, no extensionality |
| Vine / Ivy / IVM | 0 | 0 | 0 | 0 | structs, enums, traits and generics with a use count per type; nothing states a property of a value, no proofs; equality is the `Eq` trait |
| Metamath Zero | 0 | 1 | 0 | 35 | a HOL subset with explicit proof objects and a modest library; no dependent types, no resource types, equality not addressed |
| Verus | ½(contracts) | ½(solver-discharged) | ½(SMT-fragment) | 50 | first-order contracts with ghost state, Z3-discharged, over a large verified codebase; SMT-fragment equalities |
| Rattle / AnTT | 1 | 1 | 1 | 100 | [dependent cubical types](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/README.md#antt), composable proofs of program contracts and computing paths without an extensionality axiom |
| F* / Low* / Pulse | 1 | 1 | ½(SMT-fragment) | 90 | dependent types, refinements, effects, Pulse, with HACL* as the library; SMT-fragment equality |
| Lean 4 | 1 | 1 | ½(propositional) | 90 | full dependent types, universes, mathlib; propositional equality with Quot and axioms, rewriting tactic-driven |
| Nova | 1 | ½(no library) | 1 | 82 | extensional MLTT: anything provably equal is treated as equal and certificates recover decidability; solo, no library |
| Blight | 1 | ½(no library) | 1 | 82 | cubical + QTT + effects: computational univalence and quantities in the kernel; two months old, no library |
| Soma | 1 | 0 | 0 | 45 | dependent types + QTT + rows, not a proof assistant; quantities are a usage grade; equality not addressed |
| fiat-crypto + CryptOpt + Jasmin | 1 | 1 | ½(asm fragment) | 90 | full CIC with fiat-crypto and bedrock2 as the library; a verified equivalence checker for straight-line assembly is the equality story, a tiny fragment |
| Velvet / Loom / WybeCoder | 1 | 1 | ½(SMT-fragment) | 90 | Lean + mathlib behind a Dafny-style surface; Lean's equality plus SMT in its fragment |
| Agda / Cubical | 1 | 1 | 1 | 100 | dependent types, HITs, univalence with the standard and cubical libraries; cubical equality computes |
| Narya | 1 | ½(no library) | ½(some formers) | 72 | HoTT + parametricity + modalities, no library yet; observational Id per former, transport computing on some formers so far |
| Dedukti / Lambdapi | 1 | 1 | ½(user rewrite rules) | 90 | dependent types with every theory a library file and large translated proof libraries; equality is conversion modulo user rules, decidable only when they are confluent and terminating, which is assumed |
| Andromeda 2 | 1 | ½(no library) | 1 | 82 | user-defined dependent theories with example theories only; equality reflection is a one-rule theory and a sound extensible checker handles user equality rules |
| Idris 2 / QTT | 1 | 1 | ½(propositional) | 90 | dependent types + QTT with a working standard library; quantities give erasure; intensional propositional equality |
| CakeML + Pancake | ½(contracts) | ½(compiler-level) | ½(pass preservation) | 50 | Viper contracts for user code, HOL4 proofs about the compiler; per-pass semantics preservation is the equality, proved by humans |
| ATS3 / Xanadu | 1 | 1 | 0 | 80 | [dependent](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_DEPTYPES) + linear types with an [explicit proof language](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_THMPRVING) and a 25-year library; equality not addressed |
| Vow | ½(contracts) | ½(BMC-discharged) | 0 | 40 | contracts + loop invariants under bounded model checking; young; equality not addressed |
| Dafny | ½(contracts) | ½(solver-discharged) | ½(SMT-fragment) | 50 | first-order + quantifiers over a decade of AWS specs; SMT-fragment equality |
| NanoLang | 0 | 0 | 0 | 0 | no user-level spec language; the proofs are about the language |
| Rust cluster | 1 | 1 | ½(per-tool translation) | 90 | from Flux refinements to RefinedRust's Iris and Aeneas's Lean, with libcrux and ACE-RISCV as the library; Aeneas's borrow translation is a machine-produced equivalence, per tool |
| Mojo | ½(comptime values) | 0 | 0 | 22 | types indexed by compile-time values only; no propositions, no proofs, no equality |
| Vx | ½(contracts) | ½(solver-discharged) | ½(SMT-fragment) | 50 | contracts and invariants over runtime values, z3-discharged on every build; shapes are compile-time values; dependent types are an unchecked roadmap item |
| LogosLang | 0 | 0 | 0 | 0 | the proof layer and the rewriting engine are design documents |
| Acorn | 0 | 1 | 0 | 35 | a theorem-proving language for mathematics with a growing library; no program specifications |
| Salt | ½(contracts) | ½(solver-discharged) | 0 | 40 | Z3 contracts (claimed), no library, equality not addressed |
| Telomare (Stand-In Language) | ½(runtime refinements) | 0 | 0 | 22 | STLC-shaped statics with refinements as runtime validators; a static, inferred iteration bound per site; structural equality only |
| Stellogen | ½(value tests) | 0 | 0 | 22 | types are user-space test galaxies over values; no dependent types, no proofs; `==` is syntactic |
| Nock / Hoon | 0 | 0 | 0 | 0 | structural types with variance; nothing states a value property; opcode 5 is structural equality |
| Thermite | ½(contracts) | ½(solver-discharged) | ½(SMT-fragment) | 50 | contracts and invariants, solver-discharged along a recorded ladder; termination measures but no cost or resource types; SMT-fragment equality |
| Blood | ½(runtime contracts) | 0 | 0 | 22 | `where` refinements and `requires`/`ensures` check at runtime ([`SECURITY.md`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/.github/SECURITY.md#L31); unsigned constant ranges carried in [`law.blood`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/compiler/check/sig/law.blood#L1-L6)); [`compiler/prove`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/compiler/prove/README.md#L5) discharges internal BIR safety guards rather than user proofs, and [`pkg/verify`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/pkg/verify/model.blood#L3-L8) is finite-state model-based testing; `std.Eq` runtime equality only |
| Omega | 1 | 1 | ½(propositional) | 90 | predicative dependent core (`Type`/`Strict`, `Pi`/`Sigma`, native inductives, GADT case constraints, named `domain`s, `reaches`/`crashes?`/`terminates by`; [`foundation.md`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/wiki/spec/proofs/foundation.md#L10-L27)); 9,361 LOC of first-class proofs in `source/library/core/{proof,math}/` ([`equality.omg`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/source/library/core/proof/equality.omg#L97-L118)) plus verified stdlib/sample contracts; intensional proof-relevant `Identity` with `J` and typed function eta (no equality reflection, UIP/K, or funext; assumption-bearing set quotients in [`quotients.md`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/wiki/spec/proofs/quotients.md#L18-L21)) |
| Indie AI-first cluster | ½(contracts) | ½(solver-discharged) | 0 | 40 | Z3 contracts throughout, Aver and Verity borrowing Lean proofs; no equality story |

## G3 Trust

(a) a trusted core small enough to audit (~≤3k LOC isolated from search/codegen, or a mechanized soundness proof of the running checker; ½ mid-size ~3–10k LOC isolated kernel, or mechanized soundness proof of the language's core semantics) · (b) every accepted proof and fast-path replacement is verified by the core, with no opaque solver verdicts and no unchecked rewrite escape hatches (½ core verifies a fragment or core language, while a large checker, uncertified SMT verdicts, or unchecked fast-path swaps remain) · (c) clever layers are untrusted and re-checked by the core, and a second independent accepting checker exists (½ re-checked by one core only, or independent refutation / differential oracle only)

Weights: 40 · 40 · 20

| Project | a | b | c | % | Why |
|---|:-:|:-:|:-:|--:|---|
| disp (theoretical) | 1 | 1 | 1 | 100 | 749-line minimal flat-store `core/min_kernel.disp` (819 LOC with `primitives.disp`) and 766-line production `core/kernel.disp` (1,365 non-test LOC across core files, plus 221-line `core/power_kernels.disp`) mechanically proved sound in Lean 4 & Rocq 9 (`core/verify.sh --strict`, `core/verify_min.sh --strict`, `core/verify_ext.sh --strict`) with `CertifiedTransfer`; every `.opt.disp`, derived equation and compiled target morphism kernel-verified; standalone C11 checkers (`core/chk/{ref_eval.c,disp_chk.c}`) independently re-check exported `.dcert` certificates without Disp tools |
| disp (today) | 1 | ½(verified x86/Wasm/GPU + opt guards) | 1 | 80 | `core/min_kernel.disp` (749 LOC; 819 LOC with `primitives.disp`) and `core/kernel.disp` (766 LOC; 1,365 non-test LOC across active core files, plus 221-line `core/power_kernels.disp`) are mechanically proved sound in both Lean 4 (`core/lean/`) and Rocq 9 (`core/rocq/`) with zero `sorry`/`Admitted` and zero extra axioms (`core/verify.sh --strict`, `core/verify_min.sh --strict`, `core/verify_ext.sh --strict`), lockfile-pinned; `.opt.disp`/certified guards, VDC frontend/checker proofs, pure-Disp x86-64 translation validator (`lib/x86/verify.disp`, `lib/x86/proofs_tv.disp`), `FO_IR -> WTModule` lowering (`lib/legacy_compiler/fo_compiler.disp`), GPU/SPIR-V certificates (`lib/gpu/proofs.disp`) and derived recursive equations (`lib/legacy_compiler/flywheel/derive/certificate.disp`) are kernel-certified, while the standalone runtime and ELF linker remain outside the proof; untrusted `lib/theories/auto.disp` is re-checked by the kernel, and two standalone C11 checkers (`core/chk/{ref_eval.c,disp_chk.c}`, tested in CI on ~450 certs + 400 mutants) re-check `min_kernel` `.dcert` certificates without Disp tools (sharing `tree.h` and `min_kernel` rule design) |
| HVM4 / Interaction Calculus | 0 | 0 | 0 | 0 | trust is `hvm.c` |
| Bend 2 / BendTT / BendRT | ½(one-file kernel) | ½(proof defs) | 0 | 40 | bend.ts is "the trusted kernel", one human-written file, checking in one pass; proofs are defs the kernel checks, no certificate minted; nothing re-checks, and the Lean model admittedly lags the checker |
| Vine / Ivy / IVM | 0 | 0 | 0 | 0 | trust is the Rust compiler, the net optimizer and IVM; `become` swaps a field-by-field copy for the raw copier on the author's `safe`, unchecked; snapshots are the only check |
| Metamath Zero | 1 | 1 | 1 | 100 | a C verifier small enough to formalize; MMB proof objects; MM1 untrusted; independent verifiers in Rust and Kotlin; MMC's verified compilation is the one licensed rewrite |
| Verus | 0 | 0 | 0 | 0 | TCB = Verus + Z3 + rustc |
| Rattle / AnTT | 0 | ½(trusted native operations) | ½(related checkers) | 30 | proof terms and assembly replacements are checked, but the kernel [trusts native reductions](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/kernel/judge.md#what-a-yes-rests-on) and the [reported consistency proof](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/kernel/proved.md#what-is-proved) applies only to the slower checker under further conditions |
| F* / Low* / Pulse | 0 | ½(large checker) | 0 | 20 | typechecker, Z3 and KaRaMeL are all trusted; proof terms exist, SMT verdicts have none |
| Lean 4 | ½(mid-size kernel) | 1 | 1 | 80 | a small kernel, larger than MM0's; proof terms; elaborator and tactics untrusted; lean4lean and lean4export re-check; `@[csimp]` swaps a definition for one the kernel proved equal (`implemented_by` is the unchecked escape hatch) |
| Nova | 1 | 1 | ½(one core) | 90 | a small kernel ([`NovaKernel.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaKernel.txt)) re-checks certificate-carrying artifacts from an untrusted elaborator ([`NovaPipeline.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaPipeline.txt)); no second independent checker exists |
| Blight | 1 | 1 | 1 | 100 | a microscopic kernel is the only thing that can mint a `Proof`; the tower is untrusted; a second independently written re-checker |
| Soma | 0 | 0 | 0 | 0 | trust the compiler |
| fiat-crypto + CryptOpt + Jasmin | ½(mid-size kernel) | 1 | 1 | 80 | [Rocq's kernel](https://github.com/rocq-prover/rocq/tree/c9b6569e436f7283f3fe612a256833398cc3bc19/kernel); CryptOpt's equivalence checker is verified in Rocq; [`coqchk`](https://github.com/rocq-prover/rocq/blob/c9b6569e436f7283f3fe612a256833398cc3bc19/checker/coqchk.ml) re-checks; CryptOpt's output is installed only on that verified check |
| Velvet / Loom / WybeCoder | ½(mid-size kernel) | 1 | 1 | 80 | Lean's kernel; Loom verifiers are foundational, no trusted VC generator |
| Agda / Cubical | 0 | ½(large checker) | 0 | 20 | the large typechecker is the TCB; proof terms exist, nothing smaller re-checks them; `COMPILE` pragmas swap a definition for unchecked Haskell |
| Narya | 0 | ½(large checker) | 0 | 20 | tens of thousands of OCaml lines are the trust base; NbE unproven |
| Dedukti / Lambdapi | ½(mid-size kernel) | ½(unchecked rewrites) | 1 | 60 | a 4,389-line kernel; proof terms; Lambdapi and Kontroli re-check the same calculus, and re-checking other provers is the purpose; user rewrite rules are accepted on type preservation only, with confluence and termination assumed and nothing tying a rule to a proof |
| Andromeda 2 | ½(mid-size nucleus) | 1 | ½(one core) | 70 | a 4,189-line nucleus is the only maker of judgements; the equality checker and AML are untrusted; no second checker |
| Idris 2 / QTT | 0 | ½(large checker) | 0 | 20 | the typechecker is the TCB; `%transform` swaps a definition at codegen, unchecked |
| CakeML + Pancake | 1 | 1 | 1 | 100 | HOL4's LCF kernel; theorems are the evidence; independent HOL checkers exist ([OpenTheory](https://github.com/gilith/opentheory/blob/7a51b621eacd1bfa75600dac3827f1a1f6a89978/README.md), [Candle](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/candle)); the compiler's proved passes are the only licensed rewrites, fixed rather than user-defined |
| ATS3 / Xanadu | 0 | ½(large checker) | 0 | 20 | the typechecker is the TCB; [explicit proof terms](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_THMPRVING) exist |
| Vow | 0 | 0 | 0 | 0 | TCB = vowc + ESBMC |
| Dafny | 0 | 0 | 0 | 0 | TCB = Dafny + Boogie + Z3 |
| NanoLang | ½(soundness proof) | 0 | 0 | 20 | no kernel, but the core semantics are proved sound in Coq, `Admitted`-free |
| Rust cluster | ½(per tool) | ½(per tool) | ½(per tool) | 50 | Aeneas/hax/RefinedRust inherit Lean/F*/Rocq kernels; Kani/Creusot/Flux trust SMT |
| Mojo | 0 | 0 | 0 | 0 | the whole MLIR/LLVM C++ stack; MLIR rewrites are asserted compiler transforms, unverified |
| Vx | 0 | 0 | 0 | 0 | trust is `vxc`, MLIR/LLVM and z3; z3's `unsat` carries no certificate; the Lean proofs cover a model of the checker, not `vxc` |
| LogosLang | 0 | 0 | 0 | 0 | no kernel discipline described; `.compile()` lowers a function without licensing a replacement |
| Acorn | 0 | ½(large checker) | 0 | 20 | serialized proof traces ([`Certificate`](https://github.com/acornprover/acorn/blob/91f29ff1d25a/src/certificate.rs#L91-L110)) are replayed without prover search via `acorn check` ([`checker.rs`](https://github.com/acornprover/acorn/blob/91f29ff1d25a/src/kernel/checker.rs#L133-L143)), but `src/kernel/` is ~16.2k non-test lines of Rust coupled to the elaborator, not an isolated small kernel |
| Salt | 0 | 0 | 0 | 0 | TCB = saltc + Z3 + MLIR (claimed) |
| Telomare (Stand-In Language) | 0 | 0 | 0 | 0 | the whole compiler is trusted; `--certificate` is a report nothing re-checks |
| Stellogen | 1 | 0 | 0 | 40 | ~3,200 lines with a normative spec and two trusted observations; checkers are user space; trust rests on paper theorems, no evidence objects to re-check |
| Nock / Hoon | 1 | 0 | 0 | 40 | a page of spec, a conformance suite, independent interpreters, but no evidence for any of them to re-check; jets are asserted equivalences dispatched on intensional identity, an unbounded trusted surface with no evidence and no production differential check |
| Thermite | ½(L4 via Lean) | ½(fragment evidence) | ½(audit replay) | 50 | L3 trusts Verus+Z3+rustc while L4 replays certificates through axiom-probed Lean; the manifest is a report, the Lean proofs are evidence for a fragment; audit re-derives the chain with independent replay but SMT verdicts carry nothing |
| Blood | 0 | 0 | 0 | 0 | TCB is the ~624k-LOC compiler (`compiler/prove/` alone is ~29.5k LOC; [`SECURITY.md`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/.github/SECURITY.md#L27-L29) notes pre-alpha ownership gaps), `std`, runtime, LLVM and linked C; [`VerifiedUnit`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/compiler/prove/verify_bir.blood#L76-L85) gates internal BIR guard elision and [`witness.blood`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/compiler/prove/witness.blood#L59-L148) is 151 LOC, but `shadow_verify` is [off by default](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/compiler/prove/kernel.blood#L777) and there are no user proofs or mechanized soundness proofs |
| Omega | 0 | ½(kernel + native PCC) | ½(one core + PCC) | 30 | `#![forbid(unsafe_code)]` sMLTT core is 13,852 non-test Rust LOC ([`mathematical.rs`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/source-rust/subsystems/compiler/psi/semantics/proofs/mathematical/mathematical.rs#L4-L18)) plus 8,544-LOC [`native-pcc-verifier`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/source-rust/subsystems/compiler/psi-to-code/verification/native-pcc-verifier/src/lib.rs#L1-L24) with [paper-only metatheory](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/wiki/spec/proofs/kernel_metatheory.md#L5-L7); zero external SMT — bounded proofs elaborate fail-closed into the kernel ([`proof.rs`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/source-rust/subsystems/compiler/psi/semantics/proofs/bounded/proof/proof.rs#L123-L125)) and native code runs mandatory PCC ([`compile_body.rs`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/source-rust/subsystems/compiler/psi-to-code/driver/register/compile_body.rs#L1460)), while `source-to-psi` lowering, `KernelDerived` primitive deciders ([`admission.rs`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/source-rust/subsystems/compiler/psi/semantics/proofs/bounded/admission/admission.rs#L118-L122)) and default optimizations remain trusted ([`optimizations.md`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/wiki/spec/build/optimizations.md#L72)); untrusted elaborators/backend are re-checked by the kernel + PCC, with a parallel Omega port whose cross-artifact parity is still open |
| Indie AI-first cluster | 0 | 0 | 0 | 0 | contracts + SMT; Verity (Lean, zero axioms) is the exception |

## G4 Execution

(a) general programs run at C/Rust native class by any route, handing work to an external language included (½ compiled-but-not-systems-class, or native speed only for a restricted/embedded fragment) · (b) formal semantics or equivalence axioms for the actual compiled target IR/ISA inside the logic, with end-to-end equivalence proofs checked by the kernel (½ proved only for a restricted fragment, assumed specs for FFI, or a modelled VM separate from the real runtime) · (c) programs invoke fast/compiled target execution on language data and receive outputs plus measured time and memory cost back as values, either directly from hardware or via a deterministic model calibrated against hardware (½ outputs-only foreign/compiled call, uncalibrated proxy cost only, or external cost reporting printed beside the run)

Weights: 40 · 30 · 30

| Project | a | b | c | % | Why |
|---|:-:|:-:|:-:|--:|---|
| disp (theoretical) | 1 | 1 | 1 | 100 | partial today, full design in `CONTINUOUS_RSI.md` and `FOUNDATIONS.md` §8: formal target semantics inside disp (`lib/x86/`, `lib/aarch64/`, `lib/wasm/`, `lib/gpu/`), compiled to native CPU/GPU/Wasm machine code, returning outputs plus hardware/calibrated cost as values |
| disp (today) | ½(pure-Disp FO/BufIO x86 + AArch64/GPU/Wasm) | ½(x86/AArch64/Wasm/GPU fragments) | ½(cycles only; file-dumped allocs) | 50 | zero-TS self-hosted compiler emits standalone zero-libc Linux x86-64 ELF64 binaries — all 10 CLBG benchmarks in `bench/clbg/` now compile from ordinary pure Disp via `disp build --mode=io` with zero manual x86 assembly and zero staged-DSL generators (automatically extracted, certified, and translation-validated `@x86` views using unboxed `U64`/`F64` XMM and `BufIO`, tracked in `website/static/benchmarks/native.json`) — alongside AArch64 W^X JIT (`lib/aarch64/`, `boot/disp-boot/src/aarch64.rs`), Wasm modules, and SPIR-V 1.3 Vulkan shaders (`lib/gpu/spirv.disp`), while general higher-order boxed Disp is still not C/Rust systems-class; formal target semantics and kernel-checked proofs cover x86-64 (`lib/x86/proofs.disp`, `lib/x86/proofs_tv.disp`), AArch64, Wasm (`lib/wasm/eval.disp`, `lib/wasm/proofs.disp`) and GPU IR (`lib/gpu/proofs.disp`) fragments while ELF64 linking and the standalone runtime remain unverified; `IO.bench_x86` / `IO.bench_x86_tree` return `(output, rdtscp_cycles)` without memory cost, `x86_sim_block_x4` models pipeline cycles only, `lib/wasm/eval.disp` (`ops, misses`) is an uncalibrated interpreter proxy, and `image_profile` reads arena bump-allocations/GC counters only via an external `disp profile` file dump (no single in-process hardware time + memory value) |
| HVM4 / Interaction Calculus | 1 | 0 | ½(cost report) | 55 | native C with GPU lineage; the runtime reports interaction counts ([`ITRS`](https://github.com/HigherOrderCO/HVM4/blob/6defdfc7dae2a3cca5dd6e74ed0612385b5646a8/src/hvm.c#L171-L181)); no verified path |
| Bend 2 / BendTT / BendRT | 1 | 0 | ½(FFI) | 55 | 0.8–1.5× hand-written C sequential, 9–12× on 16 threads, up to 67× on the GPU, self-reported ([`BendRT.pdf`](https://github.com/bendlang/bend/blob/698b3c9094b8/paper/BendRT.pdf)); clang, Metal and CUDA trusted and the C runtime unverified; user-defined foreign C/JS `IO` effects ([`EFFECTS.md`](https://github.com/bendlang/bend/blob/698b3c9094b8/guide/EFFECTS.md#L7-L34)) return outputs only and the pre-release `--stats` counter was dropped |
| Vine / Ivy / IVM | ½(net VM) | 0 | ½(cost report) | 35 | nets run on a parallel Rust virtual machine with native numbers, 63M interactions a second on one thread and 569M on 16 in [the docs' own sample](https://vine.dev/docs/ivy-ivm/statistics); host functions return outputs only; the CLI prints interactions, heap and time beside the run |
| Metamath Zero | ½(not general) | 1 | 0 | 50 | MMC compiles to a formal [x86 model](https://github.com/digama0/mm0/blob/0d414c0bfdaa/examples/x86.mm0) with the correctness proved; not a general systems language; no cost model |
| Verus | 1 | ½(assumed specs) | ½(FFI) | 70 | it is Rust (`extern "C"` FFI + [`external_body` / `assume_specification`](https://github.com/verus-lang/verus/blob/e0964d9157ea2fb77196d07c5b0b29582d7e792c/source/docs/guide/src/calling-unverified-from-verified.md)); rustc trusted, no cost model |
| Rattle / AnTT | 1 | 1 | ½(external timing) | 85 | [native performance](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/benchmark/README.md#results-preliminary) and a proof from MIR to a modeled process. The driver reports time alone |
| F* / Low* / Pulse | 1 | 1 | ½(FFI) | 85 | [Low*](https://arxiv.org/abs/1703.00053)→C via [KaRaMeL](https://github.com/FStarLang/karamel/blob/b661e7f4e34ce1d28afe89391c275e687afd1e14/krmllib/C.fst) (with C FFI) competitive with hand-optimized C; KaRaMeL and the C compiler are trusted |
| Lean 4 | ½(not systems) | 0 | ½(FFI) | 35 | via C, reference-counted; fine for tooling, not systems class; [`@[extern]`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/doc/dev/ffi.md) calls C and returns outputs only |
| Nova | 0 | 0 | 0 | 0 | a research-scale Idris 2 program |
| Blight | 0 | 0 | 0 | 0 | no native backend, no cost model |
| Soma | 1 | 0 | ½(FFI) | 55 | LLVM native, GC-free flat types at C cost; LLVM trusted; `@[extern]` C FFI and `ffi.*` pointer intrinsics ([`base/src/ffi.soma`](https://github.com/gmntl/soma/blob/b8be70dfbdb6/base/src/ffi.soma#L46-L56)) return outputs only, no cost model |
| fiat-crypto + CryptOpt + Jasmin | 1 | 1 | ½(in the tool) | 85 | beats GCC/Clang ([CryptOpt](https://github.com/0xADE1A1DE/CryptOpt/blob/c089d8ce3cac/Readme.md)); [Jasmin](https://github.com/jasmin-lang/jasmin/tree/758eec503add88c097bcd0781cdd6cff1b1b51d7/proofs/compiler) and bedrock2 compile under verified compilers; cost is measured on the CPU inside the search rather than modelled |
| Velvet / Loom / WybeCoder | 0 | 0 | 0 | 0 | programs are extracted for testing only |
| Agda / Cubical | 0 | 0 | ½(FFI) | 15 | research-grade [GHC/JS backends](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/tools/compilers.lagda.rst) with [`FOREIGN` FFI](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/language/foreign-function-interface.lagda.rst) |
| Narya | 0 | 0 | 0 | 0 | correctness-first, no performance story |
| Dedukti / Lambdapi | 0 | 0 | 0 | 0 | a proof checker: no compiled output, no cost model |
| Andromeda 2 | 0 | 0 | 0 | 0 | an interpreter for a proof checker |
| Idris 2 / QTT | ½(not systems) | 0 | ½(FFI) | 35 | Chez backend with [`%foreign` FFI](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/docs/source/ffi/ffi.rst); erasure is graded under Specification |
| CakeML + Pancake | 1 | 1 | ½(FFI) | 85 | verified native code ([`compiler/`](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/compiler)), the compiler proved down to the binary, with [`#(ffi)`](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/semantics/ffi); no cost model |
| ATS3 / Xanadu | 1 | 0 | ½(FFI) | 55 | to C with [direct C FFI](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_CINTERACT), no GC, no runtime; the C compiler trusted |
| Vow | 1 | 0 | ½(FFI) | 55 | Cranelift native with a byte-identical bootstrap; `extern "C"` FFI ([`vow_design.md`](https://github.com/vow-lang/vow/blob/a9f4a90822bd/docs/vow_design.md#L309-L324), [`extern_block_contracted.vow`](https://github.com/vow-lang/vow/blob/a9f4a90822bd/tests/run/extern_block_contracted.vow)) returns outputs only, no cost model |
| Dafny | 0 | 0 | ½(FFI) | 15 | managed backends with [`{:extern}` FFI](https://github.com/dafny-lang/dafny/blob/508befd3a35d4c28a608707fce93529ae74f5c4d/docs/DafnyRef/Attributes.md) |
| NanoLang | 1 | ½(modelled VM) | ½(FFI) | 70 | transpiles to C; [NanoISA](https://github.com/jordanhubbard/nanolang/blob/82c0f4f8097b/docs/NANOISA.md) is a modelled VM whose semantics are proved, used to sandbox FFI |
| Rust cluster | 1 | ½(assumed specs) | ½(FFI) | 70 | it is Rust (FFI + assumed specs via [Creusot `trusted`](https://github.com/creusot-rs/creusot/blob/bb2477c7424173a349f7b3eb8047a45e71942a8b/guide/src/trusted.md) / [Kani stubbing](https://github.com/model-checking/kani/blob/02261a064d757bbaa5dd10e51f35d26d957131c3/docs/src/reference/experimental/stubbing.md)) |
| Mojo | 1 | 0 | ½(FFI) | 55 | MLIR codegen for CPU/GPU/accelerators with [`std/ffi`](https://github.com/modular/modular/tree/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/stdlib/std/ffi) |
| Vx | 1 | ½(memory hierarchy) | ½(FFI) | 70 | native code through MLIR; GPU loops [within 5% of llm.c's CUDA kernels](https://github.com/vx-lang/Vx/blob/1ae171cf5dccb5b67791ecbac44b9791413ee921/www/blog/plain-loops-at-the-speed-of-cuda.html#L48) on one A100, self-reported; the checker reads a declared model of memory and transfers, not of instructions; `extern "C"` returns outputs only |
| LogosLang | 1 | 0 | ½(JIT call) | 55 | Cranelift JIT within 3× of vectorized C ([`README.md`](https://github.com/ThobiasKnudsen/LogosLang/blob/6fc6e8098016/README.md)) |
| Acorn | 0 | 0 | 0 | 0 | not a systems language |
| Salt | ½(claimed) | 0 | ½(FFI) | 35 | MLIR→LLVM with claimed `-O3` parity, unverified; `extern fn` C ABI calls and `@export` ([`07-ffi.md`](https://github.com/bneb/salt/blob/9879c5e53d1a/docs/tutorial/07-ffi.md#L7-L32), [`tests_ffi.rs`](https://github.com/bneb/salt/blob/9879c5e53d1a/salt-front/src/codegen/tests_ffi.rs)) return outputs only, no cost model |
| Telomare (Stand-In Language) | 0 | 0 | ½(cost report) | 15 | a Haskell tree-walker; [`--meter`](https://github.com/Stand-In-Language/stand-in-language/blob/4e97040795d6/src/Telomare/Eval/Meter.hs) counts steps and nodes deterministically; the static bound is graded under Specification |
| Stellogen | 0 | 0 | 0 | 0 | execution has "a horrible complexity" |
| Nock / Hoon | ½(jetted interpreter) | 0 | ½(jets) | 35 | C and Rust interpreters with [jets](https://github.com/urbit/vere/blob/5f539cc221f0/pkg/noun/jets.c); the frozen spec models Nock itself, not the machine, and no checker reasons about it; `%bout` timing hints, cost as a value forbidden; jets run in C and return outputs only |
| Thermite | 1 | ½(validated fragment) | ½(FFI) | 70 | native via rustc (Rust FFI via `#[slag]` boundaries, [`README.md`](https://github.com/maxinelevesque/Thermite3-staging/blob/2ba6d2ac4b6300d4df697ed7f97bd17edc6a1a38/README.md)); translation-validated lowering for a fragment; no cost model |
| Blood | 1 | 0 | 1 | 70 | native LLVM (`-O3`/ThinLTO/PGO) + Wasm SIMD128 beating Rust on self-reported suites ([`bvr41.json`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/bench/receipts/bvr41.json#L24), [`csv.json`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/bench/receipts/csv.json#L19-L25)) with [`extern service` FFI](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/docs/guide/ffi.md#L7-L18); no target model in a logic; [`std.perf`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/std/perf.blood#L1-L25) and [`Bencher`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/std/perf/bench.blood#L64-L76) return monotonic time, heap allocs/bytes, buffer copies, RSS and hardware PMU counters directly as Blood values |
| Omega | 1 | ½(checked asm + PCC) | ½(FFI + TimeHost) | 70 | zero-LLVM native x86-64/ARM64/RISC-V/Wasm backend beating Rust on 5/6 Squalr kernels and FFmpeg on 62/62 Omega-Prism workloads (self-reported, [`macos_arm64.md`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/wiki/benchmarks/macos_arm64.md#L61-L66)); closed `asm machine` instruction catalog checks architectural proof goals ([`assembly_obligations.rs`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/source-rust/subsystems/compiler/source-to-psi/pipeline/03_check/06_lowered-program-to-checked-program/src/discharge/assembly_obligations.rs#L1-L85)) and `native-pcc-verifier` checks emitted machine-code ABI/home/obligation invariants, without an end-to-end kernel refinement theorem; [`Build::bind_native`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/wiki/spec/build/foreign_bindings.md#L15-L26) FFI returns outputs only and [`TimeHost`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/source/library/system/time/time.omg#L743-L751) exposes monotonic time without in-process memory/alloc cost values |
| Indie AI-first cluster | ½(per member) | ½(one member) | ½(per member) | 50 | [LSTS](https://github.com/Lambda-Mountain-Compiler-Backend/LSTS/blob/7e2db115eb5e/README.md) compiles to C and [CLR](https://github.com/ityonemo/clr/blob/320e281fbca8/README.md) rides on Zig; [Verity](https://github.com/lfglabs-dev/verity/blob/1a111d8803f6/README.md) is a verified compiler to EVM bytecode |

## G5 Search

(a) built-in programmatic/combinatorial synthesis finds implementations from specs automatically across non-trivial targets (½ an external LLM loop, fixed-pool/basic search, or harness/proof search only) · (b) formal verification and measured cost both gate and rank accepted candidates in the loop (½ only one of the two, or testing-only + cost without formal checking) · (c) self-play: the search writes its own score functions or specs to then satisfy (½ generates adversaries/counterexamples or distills learned rewrite rules/templates) · (d) the optimizer runs on its own search/proposer/verifier code in a closed loop and measurably improves itself (½ optimizes the language's own kernel/checker, or tunes its own search strategy/library/training data)

Weights: 35 · 35 · 15 · 15

| Project | a | b | c | d | % | Why |
|---|:-:|:-:|:-:|:-:|--:|---|
| disp (theoretical) | 1 | 1 | ½(counterexamples & derived rules) | ½(Löbian ceiling) | 85 | pure-Disp search (`lib/search/`, `lib/legacy_compiler/flywheel/`, `CONTINUOUS_RSI.md`) extended from FO/x86/recursive-equation fragments to general disp programs; formal check and hardware/calibrated cost both gate winners; CEGIS counterexamples and derived rewrite rules without inventing new specs; Löb's theorem (`research/LOB_AND_CURRY.md` §1) bars proving a successor's soundness from inside |
| disp (today) | ½(FO/x86/recursive-eqs) | 1 | ½(counterexamples & derived rules) | ½(self-optimizing native compiler) | 68 | pure-Disp search & flywheel (`lib/search/opt_loop.disp`, `lib/legacy_compiler/flywheel/`, zero TypeScript, built via `self-build --with-optimizer`) runs x86 tactic search (`lib/legacy_compiler/flywheel/x86_flywheel.disp`), derived recursive equations (`lib/legacy_compiler/flywheel/derive/`, `lib/legacy_compiler/flywheel/recursive.disp`), compiler slot search (`memo`/`x86`) and optional replay-verified LLM proposals over FO/x86/recursive-equation targets; kernel verification (`core/kernel.disp`, `lib/x86/verify.disp`, `lib/legacy_compiler/flywheel/elf_audit.disp`) and measured hardware cycles/wall time/OOO sim cost both gate winners; derives, validates and reuses recursive equations and counterexamples without inventing new specs; profiles its own prover/frontend (`lib/legacy_compiler/flywheel/generation.disp`, `lib/legacy_compiler/flywheel/compiler.disp`), audits ELF self-patches in isolated processes and transfers search policies (`lib/legacy_compiler/flywheel/policy.disp`, `lib/legacy_compiler/flywheel/meta_driver.disp`) |
| HVM4 / Interaction Calculus | ½(value enumeration) | 0 | 0 | 0 | 18 | the primer solves X + 2 = 4 by collapsing an infinite superposition of naturals; the program-hole filler (SupGen, NeoGen) was never published; equation testing only, neither formal verification nor a cost objective |
| Bend 2 / BendTT / BendRT | ½(external LLM loop) | ½(checker only) | 0 | 0 | 35 | the shipped loop is a human LAWS.bend, an AI-written PROOF.bend and the checker as the gate (Bender wraps Anthropic/OpenAI models); the checker scores, cost never does; no search of its own |
| Vine / Ivy / IVM | 0 | 0 | 0 | 0 | 0 | none; trait lookup finds an implementation by type, nothing searches programs |
| Metamath Zero | 0 | 0 | 0 | 0 | 0 | MM1 tactics are human-written |
| Verus | ½(external LLM loop) | 1 | 0 | 0 | 52 | IDS synthesizes code and proofs with benchmarks inside the loop (7/7 KV-store specs); the proposer is an external LLM |
| Rattle / AnTT | ½(proof search) | ½(checker only) | 0 | ½(checker profiling) | 42 | the kernel checks proposed proofs without ranking implementations by cost. [Profiling the checker](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/overview.md#where-to-go-next) improves its build, with no generated practice specs or search over its own code |
| F* / Low* / Pulse | 0 | 0 | 0 | 0 | 0 | humans write the code and the proofs |
| Lean 4 | ½(external agents) | ½(checker only) | 0 | 0 | 35 | the richest external ecosystem of proof-search agents; nothing built in; no cost |
| Nova | 0 | 0 | 0 | 0 | 0 | none |
| Blight | 0 | 0 | 0 | 0 | 0 | tactics are human-written |
| Soma | 0 | 0 | 0 | 0 | 0 | none |
| fiat-crypto + CryptOpt + Jasmin | 1 | 1 | 0 | 0 | 70 | randomized search over assembly with measured cost and a verified equivalence check; straight-line only; unmaintained since 2024 |
| Velvet / Loom / WybeCoder | ½(external LLM loop) | ½(checker only) | 0 | 0 | 35 | WybeCoder's agentic loop proves 74% of Verina; correctness only, no cost |
| Agda / Cubical | 0 | 0 | 0 | 0 | 0 | `auto` is trivial |
| Narya | 0 | 0 | 0 | 0 | 0 | no tactics even |
| Dedukti / Lambdapi | ½(ATP proof export) | ½(checker only) | 0 | 0 | 35 | Zenon Modulo, LEO-III and SMT solvers via Carcara emit proofs the kernel checks; the `why3` tactic admits its goal as an axiom; no cost |
| Andromeda 2 | 0 | 0 | 0 | 0 | 0 | handlers direct hand-written proof procedures; no synthesis |
| Idris 2 / QTT | 0 | 0 | 0 | 0 | 0 | `auto` is basic |
| CakeML + Pancake | 0 | 0 | 0 | 0 | 0 | human-written |
| ATS3 / Xanadu | 0 | 0 | 0 | 0 | 0 | none |
| Vow | ½(LLM loop) | ½(checker only) | 0 | 0 | 35 | CEGIS with an external LLM; no cost objective |
| Dafny | ½(external LLMs) | ½(checker only) | 0 | 0 | 35 | LLMs write it best (82–96% on benchmarks) but the search lives in external tools; correctness only |
| NanoLang | 0 | 0 | 0 | 0 | 0 | designed as an LLM target with mandatory tests; no loop of its own for them to score in |
| Rust cluster | ½(harness gen) | ½(checker only) | 0 | 0 | 35 | Kani's autoharness; otherwise human-driven with AI assistance |
| Mojo | ½(sweeps) | ½(cost only) | 0 | 0 | 35 | offline parameter sweeps, cost only, correctness assumed |
| Vx | 0 | 0 | 0 | 0 | 0 | none; the compiler picks the cheapest transfer route, nothing searches programs |
| LogosLang | 0 | 0 | 0 | 0 | 0 | none |
| Acorn | ½(local model) | ½(checker only) | 0 | ½(data flywheel) | 42 | an embedded local model fills in proofs with the checker in the loop; the library becomes the next model's training data |
| Salt | 0 | 0 | 0 | 0 | 0 | none |
| Telomare (Stand-In Language) | 0 | 0 | 0 | 0 | 0 | superposition is aimed at bounds, not candidates |
| Stellogen | 0 | 0 | 0 | 0 | 0 | none intended |
| Nock / Hoon | 0 | 0 | 0 | 0 | 0 | `honk`'s parity policy is a differential oracle, not a search |
| Thermite | ½(agent loop) | ½(checker only) | ½(mutants) | 0 | 42 | a purpose-built external-agent loop with the checker and mutation scoring in it; no cost objective |
| Blood | 0 | 0 | 0 | ½(compiler PGO) | 8 | no synthesis or built-in agent loop ([`blood-suggest`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/tools/blood-suggest/README.md#L3-L5) only tries up to four local names for a typed hole); release builds profile-guide `blood` on `check .` over its own bootstrap workspace ([`compiler-release.yml`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/.github/workflows/compiler-release.yml#L1212-L1225), [`build-linux-compiler-release.sh`](https://github.com/anomalyco/blood/blob/ee77edfbe172fa973c0e30daa1d5461b44b53ec1/tools/build-linux-compiler-release.sh#L31-L36)) |
| Omega | 0 | 0 | 0 | 0 | 0 | no program synthesis, built-in agent loop, self-play, or closed-loop self-optimization ([`mathematical.rs`](https://github.com/CathedralOS/Omega/blob/03e7c374c4554085af9aad0cbe127231ad547ed4/source-rust/subsystems/compiler/psi/semantics/proofs/mathematical/mathematical.rs#L14-L16) explicitly excludes proof search and tactic synthesis; `tools/bench` tracks human/agent commits externally) |
| Indie AI-first cluster | ½(agent loops) | ½(checker only) | ½(refutation challenges) | 0 | 42 | agent loops around contracts; Prove's refutation challenges |

## Approach (unscored)

How each project builds things disp's way: disp's bets from `FOUNDATIONS.md`, not requirements of `GOALS.md`, so they count toward no axis. Same 0, ½, 1 values; a — means there is no native path to install.

| Project | no quotation layer | cost in types | deterministic cost | licensed fast paths |
|---|:-:|:-:|:-:|:-:|
| disp | 1 | ½(library formers) | 1 | ½(x86/Wasm/GPU + opt guards) |
| HVM4 / Interaction Calculus | ½(graphs only) | 0 | 1 | 0 |
| Bend 2 / BendTT / BendRT | 0 | ½(usage grade) | 0 | 0 |
| Vine / Ivy / IVM | 0 | ½(usage grade) | 1 | ½(asserted) |
| Metamath Zero | 0 | 0 | 0 | ½(compile only) |
| Verus | 0 | 0 | 0 | 0 |
| Rattle / AnTT | 0 | 0 | 0 | 1 |
| F* / Low* / Pulse | 0 | 0 | 0 | 0 |
| Lean 4 | 0 | 0 | 0 | 1 |
| Nova | 0 | 0 | 0 | — |
| Blight | 0 | ½(usage grade) | 0 | — |
| Soma | 0 | ½(usage grade) | 0 | 0 |
| fiat-crypto + CryptOpt + Jasmin | 0 | 0 | ½(measured outside model) | 1 |
| Velvet / Loom / WybeCoder | 0 | 0 | 0 | — |
| Agda / Cubical | 0 | 0 | 0 | ½(asserted) |
| Narya | 0 | 0 | 0 | — |
| Dedukti / Lambdapi | ½(patterns only) | 0 | 0 | ½(type-preservation only) |
| Andromeda 2 | 0 | 0 | 0 | — |
| Idris 2 / QTT | 0 | ½(erasure) | 0 | ½(asserted) |
| CakeML + Pancake | 0 | 0 | 0 | ½(fixed passes) |
| ATS3 / Xanadu | 0 | 0 | 0 | 0 |
| Vow | 0 | 0 | 0 | 0 |
| Dafny | 0 | 0 | 0 | — |
| NanoLang | 0 | 0 | 0 | 0 |
| Rust cluster | 0 | 0 | 0 | 0 |
| Mojo | ½(staging) | 0 | 0 | ½(asserted) |
| Vx | ½(staging) | ½(placement in types) | ½(modelled transfers) | ½(tested, not proved) |
| LogosLang | 1 | 0 | 0 | 0 |
| Acorn | 0 | 0 | 0 | — |
| Salt | 0 | 0 | 0 | 0 |
| Telomare (Stand-In Language) | 0 | ½(static bound) | 1 | — |
| Stellogen | ½(no eval back) | 0 | 0 | — |
| Nock / Hoon | 1 | 0 | ½(timing hints) | ½(asserted) |
| Thermite | 0 | 0 | 0 | 0 |
| Blood | 0 | 0 | ½(alloc/VM counts) | ½(BIR guard elision) |
| Omega | 0 | 0 | ½(work budget) | ½(checked asm + PCC) |
| Indie AI-first cluster | 0 | 0 | 0 | 0 |
