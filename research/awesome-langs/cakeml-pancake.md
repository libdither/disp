# CakeML + Pancake — Trustworthy Systems (UNSW), Chalmers, Cambridge

**Repos:** https://github.com/CakeML/cakeml (1,239★, `v3671` released 2026-11-07, pushed 2026-12-01)
Pancake lives in the CakeML repo ([`pancake/`](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/pancake)). https://trustworthy.systems/projects/pancake/
**Paper:** ["Verifying Device Drivers with Pancake"](https://arxiv.org/abs/2501.08249) (arXiv:2501.08249, revised May 2025)
**Verified:** 2026-12-03 (commits `ef117676c5ab` CakeML, `7a51b621eacd` OpenTheory)

## What they are

[**CakeML**](https://github.com/CakeML/cakeml/blob/ef117676c5ab61bf966995c5808e4d13032ac1f7/README.md) — a verified implementation of ML: the [compiler](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/compiler) is *proved correct in
HOL4*, and the proof extends down to the generated machine code. Famously
**bootstrapped**: the verified compiler compiled itself, so the binary you run
carries the correctness theorem. HOL4 theorems sit on an LCF kernel with
independent HOL proof checkers including [OpenTheory](https://github.com/gilith/opentheory/blob/7a51b621eacd1bfa75600dac3827f1a1f6a89978/README.md)
and [Candle](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/candle) (a verified HOL kernel inside CakeML itself).
Programs call out to host C code via CakeML's [`#(ffi)` Foreign Function Interface](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/semantics/ffi)
([`basis/RuntimeProgScript.sml`](https://github.com/CakeML/cakeml/blob/ef117676c5ab61bf966995c5808e4d13032ac1f7/basis/RuntimeProgScript.sml)), returning outputs only.

[**Pancake**](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/pancake) — a new imperative, C-like systems language (2024–2026) for **formally
verified device drivers** ([arXiv:2501.08249](https://arxiv.org/abs/2501.08249)), designed from scratch for verifiability. Semantics in
HOL4; user-level verification goes through **Viper** (SMT-backed separation logic);
compilation reuses CakeML's **verified backend**, so semantics are preserved to the
binary. A verified Ethernet NIC driver for LionsOS/seL4 Microkit took a first-year
PhD student ~3 person-months. New features landed February 2026 (function inlining).

## Why disp should care: this is G4 taken seriously

Everything else in this survey that claims systems performance either (a) trusts a
compiler ([Verus](verus.md) trusts rustc, [F*](fstar-lowstar-pulse.md) trusts KaRaMeL + the C compiler, [ATS](ats-xanadu.md) trusts the C
compiler) or (b) has no native backend at all. CakeML/Pancake is the only general-purpose stack
where **the compiler itself is verified end to end**, so the guarantee that reaches
the running binary is not "we verified the source and hope the toolchain is
honest."

disp's GOALS bullet about hardware — "deterministic models of the base hardware
encoded into the type system to generate programs that perfectly exploit available
resources" — has two prerequisites, and this project supplies the first:

1. **A verified path from source semantics to machine code.** CakeML has it for a
   full language. ([Metamath Zero](metamath-zero.md)/MMC has the other version of it;
   disp currently verifies straight-line Wasm-0/1 morphisms in `lib/wasm/proofs.disp`
   over `lib/wasm/eval.disp` while general disp code stays interpreted.)
2. **A cost model faithful to real hardware.** Neither CakeML nor MM0 has this;
   disp's `wasm_exec` calibrates graded `(ops, misses)` against Cranelift ns for
   Wasm-0/1, while hardware-faithful cost models for general programs remain open.

Pancake also demonstrates the *staging* strategy disp needs for G2: rather than
requiring dependent types for everything, it uses a separation-logic frontend
(Viper) for the properties drivers actually need, and gets tractable proof effort
(3 months for a real NIC driver by a beginner) as the payoff.

## Scorecard

| Axis | CakeML/Pancake | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✗ 0% (none) | Conventional verified compiler; no programs-as-data. | 0 · 0 · 0 — conventional verified compiler; the proofs live in HOL4 |
| G2 Specification | ◐ 50% (HOL4+sep logic) | HOL4 for the [compiler proof](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/compiler) (very strong); Viper/separation logic for user code ([arXiv:2501.08249](https://arxiv.org/abs/2501.08249), decidable fragment). Not dependent types in the user language. Equality: Compiler correctness *is* a semantics-preservation relation — the most industrial-strength "these two programs are equivalent" machinery in existence, but proved per-compiler-pass by humans, not searched. | ½(contracts) · ½(compiler-level) · ½(pass preservation) — Viper contracts for user code, HOL4 proofs about the compiler; per-pass semantics preservation is the equality, proved by humans |
| G3 Trust | ✅ 100% (HOL4 LCF) | HOL4's LCF kernel — the original LCF architecture disp's §4 descends from — with independent HOL checkers ([OpenTheory](https://github.com/gilith/opentheory/blob/7a51b621eacd1bfa75600dac3827f1a1f6a89978/README.md), [Candle](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/candle)). The compiler's proved passes are the only licensed rewrites, fixed rather than user-defined. | 1 · 1 · 1 — HOL4's LCF kernel; theorems are the evidence; independent HOL checkers exist ([OpenTheory](https://github.com/gilith/opentheory/blob/7a51b621eacd1bfa75600dac3827f1a1f6a89978/README.md), [Candle](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/candle)); the compiler's proved passes are the only licensed rewrites, fixed rather than user-defined |
| G4 Execution | ✅ 85% (verified native) | Verified native code ([`compiler/`](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/compiler)) with [`semantics/ffi/`](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/semantics/ffi) returning outputs only. [Pancake](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/pancake) drivers are performant and run in production-ish settings (LionsOS/seL4). | 1 · 1 · ½(FFI) — verified native code ([`compiler/`](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/compiler)), the compiler proved down to the binary, with [`#(ffi)`](https://github.com/CakeML/cakeml/tree/ef117676c5ab61bf966995c5808e4d13032ac1f7/semantics/ffi); no cost model |
| G5 Search | ✗ 0% (none) | None. All proofs and code are human-written. | 0 · 0 · 0 · 0 — human-written |

## What disp could steal

- **Compiler passes as the model for `~_T`-licensed rewrites.** CompCert and CakeML
  prove *exactly* the thing disp's optimizer needs to prove for each rewrite:
  source and target behave the same. Their per-pass simulation proofs are a library
  of worked equivalence arguments, and their structure (simulation relations,
  forward/backward preservation) is the shape disp's licensing relation should
  take. This is the most under-exploited resource for disp's Q1.
- **Pancake's scoping decision**: pick one high-value domain (device drivers),
  restrict the language to what that domain needs, and use a decidable frontend.
  This is the same lesson as [CryptOpt](fiat-crypto-cryptopt-jasmin.md)'s — disp's
  `wasm-eval` flywheel took the same domain-scoped route with Wasm-0/1 first.
- **Bootstrapping-with-a-theorem** as the template for disp's §14 self-application
  milestone: the meaningful version of "the optimizer optimized itself" is "the
  artifact carries a proof that it is the compilation of its own source."

## Where disp differs

These are *human-driven* verification projects with no automation ambitions. The
proofs are large, expensive, and written by experts (seL4-adjacent culture). disp's
entire premise is that this labor is what should be automated. CakeML/Pancake is
therefore both the quality bar for G4 and the cost demonstration that motivates
disp's G5.

## Verdict

**The gold standard for "verified all the way to the binary," and the best
available library of worked program-equivalence proofs — which is disp's Q1
problem in a different notation.**

**Distance from disp's goals: ahead on G4's verification depth, absent on G1 and
G5, and deliberately human-powered.**
