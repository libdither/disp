# The Rust verification cluster — Creusot, Flux, Kani, Aeneas, hax, RefinedRust

All verified active on GitHub as of 2026-12-03 (see also [Verus](verus.md) for the flagship SMT-verified Rust tool).
**Verified:** 2026-12-03 (HEADs `02261a064d75` Kani `kani-0.68.0`, `9c684846b798` Creusot `v0.16.0`, `f10081bb43a6` Flux, `bdd300bddcc9` Aeneas, `403e95bae91e` hax `cargo-hax-v0.5.0`; pinned citations verified at `02261a064d75` Kani, `bb2477c74241` Creusot, `d1df86961db0` Flux, `bdd300bddcc9` Aeneas, `403e95bae91e` hax)

| Project | ★ | Pushed | Approach |
|---|---|---|---|
| [Kani](https://github.com/model-checking/kani) | 3,826 | 2026-11-30 | Bounded model checking (CBMC) for Rust (`kani-0.68.0`); AWS |
| [Creusot](https://github.com/creusot-rs/creusot) | 2,002 | 2026-12-03 | Deductive verification via Why3 + SMT (`v0.16.0`); prophecy-based mutable borrows |
| [Flux](https://github.com/flux-rs/flux) | 948 | 2026-12-04 | Refinement types on Rust, liquid-style inference |
| [Aeneas](https://github.com/AeneasVerif/aeneas) | 1,338 | 2026-12-04 | Rust → pure functional model in **[Lean](lean4.md)**/[F*](fstar-lowstar-pulse.md)/[Rocq](fiat-crypto-cryptopt-jasmin.md) via Charon |
| [hax](https://github.com/pereq-dev/hax) | 519 | 2026-12-03 | Rust → **[F\*](fstar-lowstar-pulse.md)**/[Rocq](fiat-crypto-cryptopt-jasmin.md)/ProVerif (`cargo-hax-v0.5.0`); powers libcrux (ships in Firefox); formerly `cryspen/hax` |
| [RefinedRust](https://gitlab.mpi-sws.org/lgaeher/refinedrust-dev) | — | 2026-08-03 | Refinement types + **Iris** separation logic, foundational proofs in Rocq; used by IBM's ACE-RISCV |

## Why they get one file

Individually these are tools, not language designs. Collectively they are the most
important *strategic* fact in this survey: **the industry's answer to "verified
systems code" is not a new language — it is Rust plus a verification layer.**

Six independent, well-funded, actively-developed attempts, all converging on the
same architecture: keep the fast mainstream language, bolt on specs, discharge them
either by SMT (Creusot, Flux, Kani) or by translating to a proof assistant
(Aeneas → [Lean](lean4.md), hax → [F*](fstar-lowstar-pulse.md), RefinedRust → Rocq/Iris).

## Why disp should care

**1. The two-layer architecture won.** disp's FOUNDATIONS argues for a unified
substrate where the type system, the checker, and the optimizer are all programs in
one calculus. The market has instead settled on *performance substrate + separate
proof layer*, and it works well enough to ship verified crypto in Firefox
(hax/libcrux) and verified confidential-computing monitors (RefinedRust/ACE-RISCV).

disp's counterargument is real and should be stated explicitly whenever this comes
up: the two-layer approach can never satisfy disp's §3 requirement, because **the
optimizer is written in a different language from the programs it optimizes** and
therefore can never be aimed at itself. Every project in this table is structurally
incapable of G5's self-application. That is disp's actual differentiator, more than
any individual mechanism.

**2. The Rust→Lean pipeline is the practical fallback.** If disp's Q1 fails, the
honest alternative for "fast verified code" is: write Rust, translate with
[Aeneas/Charon](https://github.com/AeneasVerif/aeneas/blob/bdd300bddcc9704c6c46273d38478ed30af1c5f3/README.md), prove in Lean, close obligations with commercial AI provers. That
pipeline is in *production* (Runtime Verification + Ethereum Foundation zkEVM,
[arXiv:2605.30106](https://arxiv.org/abs/2605.30106), May 2026), and its published verdict on AI provers is worth
quoting for calibration: they are a "productivity multiplier" — good at structural
lemmas and linear arithmetic, **weak at domain-specific algebra and loop-invariant
discovery**, and **spec design stays human**.

That last finding matters for disp's G5. The hard part is not proof-closing (AI is
getting good at it); it is *invariant discovery* and *spec design* — which is
exactly what disp's optimizer would have to do to synthesize implementations, not
just prove them.

**3. Kani's stdlib challenge is a data point on scale.** 16 months in: 725 manual
harnesses, 16,748 auto-generated ones ([Autoharness](https://github.com/model-checking/kani/blob/02261a064d757bbaa5dd10e51f35d26d957131c3/docs/src/reference/experimental/autoharness.md)), 989 functions verified against contracts —
but contract coverage of the unsafe core is still ~4%, and momentum plateaued
around October 2025 ([arXiv:2606.17374](https://arxiv.org/abs/2606.17374)). Verifying an *existing* large codebase is
brutally hard even with major funding. Relevant to any disp claim about
retrofitting.

Across the cluster, execution is native Rust (`extern "C"` FFI returning outputs
only), and external/unsafe boundaries rely on assumed specifications — e.g.
Creusot's [`#[trusted]` / `extern_spec!`](https://github.com/creusot-rs/creusot/blob/bb2477c7424173a349f7b3eb8047a45e71942a8b/guide/src/trusted.md),
Flux's [external specs](https://github.com/flux-rs/flux/blob/d1df86961db05fbba7f7c57e2f55e4399adfbc56/book/src/guide/specifications.md),
and Kani's [function stubbing](https://github.com/model-checking/kani/blob/02261a064d757bbaa5dd10e51f35d26d957131c3/docs/src/reference/experimental/stubbing.md).

## Scorecard (cluster-level)

| Axis | Cluster | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✗ 0% (two-layer) | None. Structurally impossible in the two-layer design. | 0 · 0 · 0 — the checkers are separate tools over Rust |
| G2 Specification | ✅ 90% (refinement–Iris) | Ranges from refinement types ([Flux](https://github.com/flux-rs/flux/blob/d1df86961db05fbba7f7c57e2f55e4399adfbc56/book/src/guide/specifications.md)) to full Iris separation logic (RefinedRust) and Lean ([Aeneas](https://github.com/AeneasVerif/aeneas/blob/bdd300bddcc9704c6c46273d38478ed30af1c5f3/README.md)). Equality: Aeneas's functional translation of borrows is a genuine semantic-equivalence achievement, but per-tool and human-directed. | 1 · 1 · ½(per-tool translation) — from Flux refinements to RefinedRust's Iris and Aeneas's Lean, with libcrux and ACE-RISCV as the library; Aeneas's borrow translation is a machine-produced equivalence, per tool |
| G3 Trust | ◐ 50% (per tool) | [Aeneas](https://github.com/AeneasVerif/aeneas/blob/bdd300bddcc9704c6c46273d38478ed30af1c5f3/README.md)/[hax](https://github.com/pereq-dev/hax/blob/403e95bae91e3c8308c3e83c07a2841ffecc605f/README.md)/RefinedRust inherit real kernels (Lean/F*/Rocq). Kani/[Creusot](https://github.com/creusot-rs/creusot/blob/bb2477c7424173a349f7b3eb8047a45e71942a8b/README.md)/Flux trust SMT. | ½(per tool) · ½(per tool) · ½(per tool) — Aeneas/hax/RefinedRust inherit Lean/F*/Rocq kernels; Kani/Creusot/Flux trust SMT |
| G4 Execution | ◐ 70% (Rust) | It is Rust (native `rustc` + `extern "C"` FFI returning outputs only), with assumed specs at unsafe/FFI boundaries ([Creusot `trusted`](https://github.com/creusot-rs/creusot/blob/bb2477c7424173a349f7b3eb8047a45e71942a8b/guide/src/trusted.md), [Kani stubbing](https://github.com/model-checking/kani/blob/02261a064d757bbaa5dd10e51f35d26d957131c3/docs/src/reference/experimental/stubbing.md)). | 1 · ½(assumed specs) · ½(FFI) — it is Rust (FFI + assumed specs via [Creusot `trusted`](https://github.com/creusot-rs/creusot/blob/bb2477c7424173a349f7b3eb8047a45e71942a8b/guide/src/trusted.md) / [Kani stubbing](https://github.com/model-checking/kani/blob/02261a064d757bbaa5dd10e51f35d26d957131c3/docs/src/reference/experimental/stubbing.md)) |
| G5 Search | ◐ 35% (harness gen) | Kani's [Autoharness](https://github.com/model-checking/kani/blob/02261a064d757bbaa5dd10e51f35d26d957131c3/docs/src/reference/experimental/autoharness.md) auto-generates harnesses; otherwise human-driven with AI assistance ([arXiv:2605.30106](https://arxiv.org/abs/2605.30106)). | ½(harness gen) · ½(checker only) · 0 · 0 — Kani's autoharness; otherwise human-driven with AI assistance |

## What disp could steal

- **Aeneas's functional translation of borrows.** Turning imperative
  pointer-manipulating code into a pure functional model *automatically* is a real
  equality-adjacent result: it is a machine-produced behavioral-equivalence argument. If
  disp ever needs to reason about mutable low-level code, this is the technique.
- **The production verdict on AI provers** (structural lemmas yes, invariant
  discovery no) as the realistic prior for disp's proposer.
- **Autoharness** as a model for machine-generated verification obligations.

## Verdict

**The competition, and the fallback.** disp is not competing with these on G4 or
G2 — it is competing on the claim that a unified reflective substrate enables
self-application that none of them can ever do. That claim is disp's whole reason
to exist, and this cluster is the reason it has to be stated sharply.

**Distance from disp's goals: maximal on G1 and G5, minimal on G4.**
