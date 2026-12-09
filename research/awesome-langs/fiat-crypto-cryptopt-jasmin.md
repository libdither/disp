# fiat-crypto + CryptOpt + Jasmin/EasyCrypt — the working superoptimizers

**Repos:**
- https://github.com/mit-plv/fiat-crypto (836★, pushed 2026-08-03) — Adam Chlipala's group, MIT
- https://github.com/0xADE1A1DE/CryptOpt (70★, **last pushed 2024-06-26** — unmaintained)
- https://github.com/jasmin-lang/jasmin (362★, pushed 2026-08-03) + EasyCrypt — Formosa Crypto
- https://github.com/mit-plv/bedrock2 (335★, pushed 2026-08-03) — verified low-level language in Rocq
**Verified:** 2026-08-03 (citations verified 2026-12-03 at commits `5899c99a6573` fiat-crypto, `c089d8ce3cac` CryptOpt, `758eec503add` Jasmin, `f19f64759206` bedrock2)

## Why these get one file

FOUNDATIONS §12–13 names equality saturation, translation validation, and
superoptimization as disp's lineage, and notes the graveyard reason:
superoptimization *"has never scaled past tiny straight-line kernels."*

This cluster is the **exception that proves the rule** — the only place where
"spec in, search runs, proof certifies, output is the fastest code in the world"
actually ships. It is the working precedent for disp's G5, and its limits are
disp's warning label.

## The pipeline that works

[**fiat-crypto**](https://github.com/mit-plv/fiat-crypto/blob/5899c99a657329d6453530345e23d5898f96dcf4/README.md): you write a high-level specification of modular arithmetic in
Rocq/Coq; the framework *generates* field-arithmetic implementations
([`src/Arithmetic`](https://github.com/mit-plv/fiat-crypto/tree/5899c99a657329d6453530345e23d5898f96dcf4/src/Arithmetic))
correct-by-construction, with the correctness proof produced alongside the code.
Output is deployed in **Google BoringSSL** — i.e. in Chrome and Android TLS.

[**CryptOpt**](https://github.com/0xADE1A1DE/CryptOpt/blob/c089d8ce3cac/Readme.md): takes fiat-crypto's output and runs **randomized search over x86-64
assembly** with **on-CPU benchmarking as the fitness function**, then connects the
result back with a **formally verified (Coq) equivalence checker**. It beats GCC
and Clang on field arithmetic. PLDI 2023 Distinguished Paper.

That is disp's architecture, exactly: *untrusted clever search + trusted
re-checker + real measured cost as the objective*. It exists, it won an award,
and its output runs on billions of devices.

[**Jasmin/EasyCrypt**](https://github.com/jasmin-lang/jasmin/blob/758eec503add88c097bcd0781cdd6cff1b1b51d7/README.md): assembly-level language with a **formally verified compiler**
([`proofs/compiler`](https://github.com/jasmin-lang/jasmin/tree/758eec503add88c097bcd0781cdd6cff1b1b51d7/proofs/compiler) in Rocq) plus functional-correctness and constant-time proofs in EasyCrypt.
libjade is a fully verified crypto library; this is the pipeline behind verified
post-quantum ML-KEM. Here the "optimizer" is a human writing Jasmin — the verified
compiler guarantees the assembly matches.

[**bedrock2**](https://github.com/mit-plv/bedrock2/blob/f19f64759206f7ddf6f255a97a35f29584c9e9a7/README.md): a C-like language with a verified compiler and program logic
*entirely inside Rocq* ([`bedrock2/src/bedrock2`](https://github.com/mit-plv/bedrock2/tree/f19f64759206f7ddf6f255a97a35f29584c9e9a7/bedrock2/src/bedrock2)), targeting verified firmware down to RISC-V binaries.

Because fiat-crypto, Jasmin's compiler proofs, and bedrock2 live inside Rocq, the
underlying proof assistant supplies both reflective checking via
[MetaRocq/MetaCoq's safe checker](https://github.com/MetaCoq/metacoq/blob/12e029c84d1113dc432f6865c6ae605237186fd8/README.md)
(a verified typechecker for Rocq written in Rocq as an ordinary function,
[`rocq-metarocq-safechecker.opam`](https://github.com/MetaCoq/metacoq/blob/12e029c84d1113dc432f6865c6ae605237186fd8/rocq-metarocq-safechecker.opam))
and independent proof-object re-checking via Rocq's standalone checker
([`checker/coqchk.ml`](https://github.com/rocq-prover/rocq/blob/c9b6569e436f7283f3fe612a256833398cc3bc19/checker/coqchk.ml)
/ [`checker/rocqchk.ml`](https://github.com/rocq-prover/rocq/blob/c9b6569e436f7283f3fe612a256833398cc3bc19/checker/rocqchk.ml)).

## Why disp should care: what this cluster proves, and what it doesn't

**Proves:** disp's §12 architecture is sound and practical. An arbitrarily clever,
completely untrusted search procedure whose every output is re-validated by a small
trusted checker produces code that is simultaneously *provably correct* and
*faster than the best compilers*. The cost model can be real measured wall-clock
(CryptOpt benchmarks on the actual CPU), which is disp's Q4 answered affirmatively
— **in a narrow domain**.

**Doesn't prove:** any of it generalizes. Every success here is **straight-line
field arithmetic** — no loops, no branches, no data structures, no allocation. The
search space is small enough for randomized mutation to work. Nobody has scaled
this to a program with control flow, which is disp's Q3 and the wall FOUNDATIONS
§13 names.

And a live data point on durability: **CryptOpt has been unmaintained since
June 2024**. The one project that most exactly matches disp's endgame architecture
stopped. That is worth understanding before disp builds the same thing at larger
scope.

## Scorecard

| Axis | This cluster | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✅ 100% (Gallina meta) | [fiat-crypto](https://github.com/mit-plv/fiat-crypto/tree/5899c99a657329d6453530345e23d5898f96dcf4/src/Arithmetic)/[bedrock2](https://github.com/mit-plv/bedrock2/tree/f19f64759206f7ddf6f255a97a35f29584c9e9a7/bedrock2/src/bedrock2) live inside Rocq, so program synthesis is Gallina metaprogramming — reflective in the deep-embedding sense, with [MetaCoq's safe checker](https://github.com/MetaCoq/metacoq/blob/12e029c84d1113dc432f6865c6ae605237186fd8/README.md) written in Rocq itself as an ordinary function. | 1 · 1 · 1 — Gallina deep embeddings ([`fiat-crypto`](https://github.com/mit-plv/fiat-crypto/tree/5899c99a657329d6453530345e23d5898f96dcf4/src/Arithmetic)); [MetaCoq's safe checker](https://github.com/MetaCoq/metacoq/blob/12e029c84d1113dc432f6865c6ae605237186fd8/README.md) is Rocq's checker written in Rocq, an ordinary function |
| G2 Specification | ✅ 90% (CIC) | Full CIC (Rocq). Specs are dependent types. Equality: A verified **equivalence checker** for straight-line assembly ([CryptOpt](https://github.com/0xADE1A1DE/CryptOpt/blob/c089d8ce3cac/Readme.md)) — a real, decidable, machine-checked licensing relation, but only for a tiny fragment. | 1 · 1 · ½(asm fragment) — full CIC with fiat-crypto and bedrock2 as the library; a verified equivalence checker for straight-line assembly is the equality story, a tiny fragment |
| G3 Trust | ✅ 80% (Rocq kernel) | [Rocq's kernel](https://github.com/rocq-prover/rocq/tree/c9b6569e436f7283f3fe612a256833398cc3bc19/kernel), independently re-checked by [`coqchk`](https://github.com/rocq-prover/rocq/blob/c9b6569e436f7283f3fe612a256833398cc3bc19/checker/coqchk.ml); CryptOpt's output is installed only on an equivalence check verified *in* Rocq. Textbook G3. | ½(mid-size kernel) · 1 · 1 — [Rocq's kernel](https://github.com/rocq-prover/rocq/tree/c9b6569e436f7283f3fe612a256833398cc3bc19/kernel); CryptOpt's equivalence checker is verified in Rocq; [`coqchk`](https://github.com/rocq-prover/rocq/blob/c9b6569e436f7283f3fe612a256833398cc3bc19/checker/coqchk.ml) re-checks; CryptOpt's output is installed only on that verified check |
| G4 Execution | ✅ 85% (beats GCC) | Beats GCC/Clang ([CryptOpt](https://github.com/0xADE1A1DE/CryptOpt/blob/c089d8ce3cac/Readme.md)); [Jasmin](https://github.com/jasmin-lang/jasmin/tree/758eec503add88c097bcd0781cdd6cff1b1b51d7/proofs/compiler) and bedrock2 compile under verified compilers. Cost is measured on-CPU, a report outside any model. Shipping in BoringSSL. The best G4 result in this survey. | 1 · 1 · ½(in the tool) — beats GCC/Clang ([CryptOpt](https://github.com/0xADE1A1DE/CryptOpt/blob/c089d8ce3cac/Readme.md)); [Jasmin](https://github.com/jasmin-lang/jasmin/tree/758eec503add88c097bcd0781cdd6cff1b1b51d7/proofs/compiler) and bedrock2 compile under verified compilers; cost is measured on the CPU inside the search rather than modelled |
| G5 Search | ◐ 70% (randomized) | [CryptOpt](https://github.com/0xADE1A1DE/CryptOpt/blob/c089d8ce3cac/Readme.md): randomized search with a real cost objective and a proof-carrying output. Narrow, but complete. | 1 · 1 · 0 · 0 — randomized search over assembly with measured cost and a verified equivalence check; straight-line only; unmaintained since 2024 |

## What disp could steal

- **CryptOpt's structure, verbatim, as disp's first G5 milestone.** disp's
  `evaluators/wasm-eval/flywheel/` has now built this exact CryptOpt-shaped loop
  for Wasm-0/1 word and tree routines: enumerator + learned templates + `egg`
  saturation proposing candidates, `core/kernel.disp` certifying morphism proofs
  (`lib/wasm/proofs.disp`), and `(ops, misses)` calibrated against Cranelift ns
  as the cost objective. CryptOpt's straight-line ceiling is the exact barrier
  disp now faces when widening to loops and general control flow (compare [CakeML + Pancake](cakeml-pancake.md)
  for whole-compiler verification and [Lean 4](lean4.md) for proof-search ecosystems).
- **On-CPU benchmarking as the fitness function** — the direct answer to disp's Q4
  (proxy vs. hardware fidelity): don't just model the hardware, *run on it*, and let the
  cost signal be calibrated against real execution. disp's `wasm_exec` and Cranelift
  `wasmMeasure` (`evaluators/wasm-eval/`) implement this for Wasm-0/1; extending it
  to general programs and wider hardware targets remains open.
- **The verified-equivalence-checker-as-a-component pattern**: the checker doesn't
  need to be general, only *sound and fast on the fragment the optimizer emits
  rewrites in*. That reframing is why disp's straight-line Wasm-0/1 morphism proofs
  landed before general loop-chaining proofs.

## Where disp differs

disp wants this for **general programs with control flow**, specified by
**dependent types** rather than a reference implementation, on a **reflective
substrate where the optimizer can be aimed at itself**. Each of those three
extensions is a research program, and the cluster's history says the third is the
least studied and the first is where everyone has stalled.

## Verdict

**The existence proof for disp's endgame architecture, at 1/1000th of disp's
intended scope — and a caution that this exact combination has already been built,
celebrated, and abandoned once.** The right lesson is scoping: disp's first
demonstrable win should look like CryptOpt, not like a general optimizer.

**Distance from disp's goals: same architecture, narrow domain, no reflection, no
self-application.**
