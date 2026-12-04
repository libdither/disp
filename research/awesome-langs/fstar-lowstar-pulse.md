# F* / Low* / Pulse / KaRaMeL — Microsoft Research, Inria, Project Everest

**Repos:** https://github.com/FStarLang/FStar (3,157★, release `v2026.11.29`, pushed 2026-12-04),
[FStarLang/pulse](https://github.com/FStarLang/pulse) (separation-logic DSL), [FStarLang/karamel](https://github.com/FStarLang/karamel) (extraction to C),
[hacl-star/hacl-star](https://github.com/hacl-star/hacl-star) (verified crypto, 1,851★)
**Activity:** FStar pushed 2026-12-04 (1,668 commits since Aug 2026, ongoing Cherry/Custard extraction work), 136+ contributors.
**Verified:** 2026-12-03 (HEAD `d645bada07d7` FStar; pinned citations at `6c959fbd4225` FStar, `b661e7f4e34c` KaRaMeL, `c35460e00483` Pulse, `f557259007db` HACL*)

## Why this file matters most

FOUNDATIONS §6 and Part V both name F*/HACL*/EverCrypt as **"the closest shipping
relative"** to disp, and state disp's delta in one sentence: *F\* still requires a
human to write the code and the proofs; disp wants the optimizer to synthesize
both.* So this is the baseline disp must beat, and the clearest statement of what
"already works" looks like.

## What it is

A dependently-typed language with **SMT-backed** verification (Z3 discharges proof
obligations automatically), refinement types, and an effect system; the compiler and
[typechecker](https://github.com/FStarLang/FStar/tree/6c959fbd4225f64ac209e2f166308b7897f8b19b/src/typechecker)
are self-hosted in F* itself (extracted to OCaml). **Low\***
([Protzenko et al., ICFP 2017](https://arxiv.org/abs/1703.00053)) is the formally modeled
C-like subset; [**KaRaMeL**](https://github.com/FStarLang/karamel/blob/b661e7f4e34ce1d28afe89391c275e687afd1e14/README.md)
extracts Low* to readable, idiomatic C and exposes external C functions via
[`krmllib/C.fst`](https://github.com/FStarLang/karamel/blob/b661e7f4e34ce1d28afe89391c275e687afd1e14/krmllib/C.fst).
[**Pulse**](https://github.com/FStarLang/pulse/blob/c35460e00483be17a38397b1594c29a9bf29df15/README.md) is the
newer concurrent-separation-logic DSL (PulseCore, PLDI 2025, impredicative CSL).

The output ships: [HACL\*/EverCrypt](https://github.com/hacl-star/hacl-star/blob/f557259007db9933442dde10aa995c1b00bd3446/README.md) verified crypto runs in Firefox, the Linux
kernel, WireGuard, mbedTLS, and Python. This is dependent-spec → verified fast C,
in production, at scale, for a decade.

## Why disp should care

**The pipeline shape disp wants.** Write a high-level functional spec in F*, write
a low-level implementation in Low*, prove the implementation refines the spec, and
extract to C with performance comparable to hand-written assembly-adjacent code
(compare [Verus](verus.md), the [Rust verification cluster](rust-verification-cluster.md), and [CakeML + Pancake](cakeml-pancake.md)).
disp's GOALS is this pipeline with the middle step automated.

**SMT as the automation layer.** F* proved that "dependent types + an SMT solver
doing the boring parts" is the ergonomically viable point in the design space —
the reason F* is usable where Coq/[Agda](agda-cubical.md) are not. disp's kernel (`lib/kernel/`) checks by *running*
(types are predicates/evaluator-maps, checking is application); F* checks by *encoding to SMT*.
These are different bets about where automation comes from, and F*'s has a
15-year track record.

**Meta-F\*** — tactics and metaprogramming *in F\* itself*, reflecting F* syntax
([`FStarC.Tactics.V2.Builtins.fst`](https://github.com/FStarLang/FStar/blob/6c959fbd4225f64ac209e2f166308b7897f8b19b/src/tactics/FStarC.Tactics.V2.Builtins.fst),
[`FStar.Reflection.Typing.Builtins.fsti`](https://github.com/FStarLang/FStar/blob/6c959fbd4225f64ac209e2f166308b7897f8b19b/ulib/experimental/FStar.Reflection.Typing.Builtins.fsti)),
allowing user-written proof automation that can invoke the F* typechecker directly from
compile-time metaprograms. This is G1-flavored, again via
quotation/deep embedding rather than native intensionality.

**The ICSE 2025 dataset** (940 KLOC of F* for neural synthesis of SMT-assisted
proof-oriented programming) is the incumbents building the AI on-ramp — direct
evidence that G5 is being attacked from the F* side too.

## Scorecard

| Axis | F*/Low*/Pulse | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ◐ 67% (Meta-F*) | [Meta-F*](https://github.com/FStarLang/FStar/blob/6c959fbd4225f64ac209e2f166308b7897f8b19b/src/tactics/FStarC.Tactics.V2.Builtins.fst) reflects F* syntax for tactics and lets metaprograms call the typechecker; the [typechecker](https://github.com/FStarLang/FStar/tree/6c959fbd4225f64ac209e2f166308b7897f8b19b/src/typechecker) is self-hosted in F* while Z3 gives SMT verdicts; deep embedding, not programs-as-data. | 1 · ½(solver verdict) · ½(metaprograms) — [Meta-F*](https://github.com/FStarLang/FStar/blob/6c959fbd4225f64ac209e2f166308b7897f8b19b/src/tactics/FStarC.Tactics.V2.Builtins.fst) reflects syntax; [F* is self-hosted](https://github.com/FStarLang/FStar/tree/6c959fbd4225f64ac209e2f166308b7897f8b19b/src/typechecker) but Z3 gives the verdicts; tactics can call the typechecker |
| G2 Specification | ✅ 90% (dependent+SMT) | Full dependent types + refinements + effects + separation logic ([Pulse](https://github.com/FStarLang/pulse/blob/c35460e00483be17a38397b1594c29a9bf29df15/README.md)), production-proven in [HACL*](https://github.com/hacl-star/hacl-star/blob/f557259007db9933442dde10aa995c1b00bd3446/README.md). Equality: SMT-decided equalities within its fragment — genuinely automates many rewrites, but it is "retreat to a decidable fragment" (FOUNDATIONS [P1]), not a general licensing relation. | 1 · 1 · ½(SMT-fragment) — dependent types, refinements, effects, Pulse, with HACL* as the library; SMT-fragment equality |
| G3 Trust | ✗ 20% (big TCB) | Trusted base is much larger than LCF-ideal: the F* typechecker *and* Z3 *and* [KaRaMeL](https://github.com/FStarLang/karamel/blob/b661e7f4e34ce1d28afe89391c275e687afd1e14/README.md) extraction are trusted. Bigger TCB than disp targets. | 0 · ½(large checker) · 0 — typechecker, Z3 and KaRaMeL are all trusted; proof terms exist, SMT verdicts have none |
| G4 Execution | ✅ 85% (via C) | [Low*](https://arxiv.org/abs/1703.00053)→C→native via [KaRaMeL](https://github.com/FStarLang/karamel/blob/b661e7f4e34ce1d28afe89391c275e687afd1e14/krmllib/C.fst) (with C FFI returning outputs only); [HACL*](https://github.com/hacl-star/hacl-star/blob/f557259007db9933442dde10aa995c1b00bd3446/README.md) is competitive with hand-optimized C. The proof that verified code can be fast. | 1 · 1 · ½(FFI) — [Low*](https://arxiv.org/abs/1703.00053)→C via [KaRaMeL](https://github.com/FStarLang/karamel/blob/b661e7f4e34ce1d28afe89391c275e687afd1e14/krmllib/C.fst) (with C FFI) competitive with hand-optimized C; KaRaMeL and the C compiler are trusted |
| G5 Search | ✗ 0% (human-written) | Humans write the code and the proofs. This is precisely disp's identified delta. | 0 · 0 · 0 · 0 — humans write the code and the proofs |

## What disp could steal

- **The Low*/KaRaMeL discipline**: define a *subset* of the verified language that
  maps 1:1 onto C, and verify at the high level while extracting at the low level.
  disp's "outsource execution to an external faster language" primitive
  (GOALS bullet 2) is a more ambitious version of the same idea, and KaRaMeL is
  the worked precedent for the boring-but-critical part (what subset extracts
  cleanly, and how you know the extraction is faithful).
- **SMT as a *component*, not a philosophy.** disp's kernel checks by running, but
  nothing stops an untrusted SMT-backed tactic from *proposing* a rewrite that the
  small trusted kernel (`lib/kernel/`) then re-validates. F* shows how much mileage SMT
  gives; disp's architecture lets it stay untrusted.

## Where disp differs

F* is the *ergonomic* answer and disp is the *automated* one. Concretely:

- F*'s TCB includes Z3 — an enormous, actively-fuzzed C++ program. disp's design
  refuses that: clever things are untrusted and re-checked.
- F* has no cost model and no optimizer. Performance comes from a human writing
  Low* carefully; nothing searches for a faster equivalent program (whereas disp's
  `evaluators/wasm-eval/flywheel/` searches Wasm-0/1 implementations against kernel
  proofs and calibrated cost).
- F*'s equality is SMT-fragment equality. disp pairs hash-consed structural
  conversion with observational and cubical `Path` (`lib/kernel/formers/path.disp`,
  `lib/ext/cubical.disp`) and kernel-certified morphism theorems (`lib/wasm/proofs.disp`),
  precisely so an optimizer (not a human) can compose and certify rewrites.

## Verdict

**The bar.** Any claim disp makes about "dependent spec → verified fast code"
must be stated as a delta against HACL*, because HACL* already ships that in
Firefox. disp's honest one-line pitch is: *F\* with the human removed from the
implementation step, on a substrate where the checker is itself optimizable.*
Everything in disp's Part IV is what it costs to earn that sentence.

**Distance from disp's goals: closest shipping system on G2+G4; zero on G5, which
is the entire point of disp.**
