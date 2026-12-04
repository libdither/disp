# Nova — Russoul (solo)

**Repo:** https://github.com/Russoul/Nova (4★, 473 files, pushed 2026-08-03 — committing daily)
**Written in:** [Idris 2](idris2-qtt.md). Docs at https://russoul.github.io/Nova
**Verified:** 2026-08-03 (citations verified 2026-12-03 at commit `447ba7541c1b`)
**Clone inspected:** yes — [`README.md`](https://github.com/Russoul/Nova/blob/447ba7541c1b/README.md), [`docs/`](https://github.com/Russoul/Nova/tree/447ba7541c1b/docs) ([`NovaFoundation.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaFoundation.txt), [`NovaPipeline.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaPipeline.txt), [`NovaElaboration.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaElaboration.txt), [`NovaKernel.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaKernel.txt))

## What it is

A mechanised formal type theory based on **extensional Martin-Löf Type Theory**,
with an architecture the README states precisely:

> surface files elaborate to certificate-carrying artifacts that a small trusted
> kernel re-checks

That is disp's §12 architecture — untrusted clever producer, tiny trusted
re-checker — applied to *elaboration* rather than optimization. Four separate
specs: Foundation (the theory), Pipeline (architecture), Elaboration (surface
syntax), Kernel (the rules). [`docs/NovaPipeline.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaPipeline.txt)
draws the trust boundary explicitly: *"Everything above the kernel is UNTRUSTED.
The elaborator may be arbitrarily clever; the discharge engine may search, rewrite,
and heuristically match; none of it is believed."* Everything is re-checked by
Nova's single Idris 2 kernel ([`docs/NovaKernel.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaKernel.txt));
no second independent accepting checker exists (compare [Andromeda 2](andromeda.md)'s
single-nucleus setup).

## Why disp should care: the extensional choice

Nova is the one project here that takes the **opposite** side of disp's crux (equality).

- **disp** chose an *intensional* substrate: `tree_eq` is O(1) structural identity,
  the finest possible equality. FOUNDATIONS §7 concedes this "reopens the exact
  wound the field is healing" and calls it the spine of the project.
- **Nova** chose *extensional* type theory: equality reflection collapses
  propositional and definitional equality, so anything you can *prove* equal is
  *treated* as equal by the checker. That is exactly the rewrite-licensing power
  disp's optimizer needs — you get behavioral equivalence for free in the theory.

The catch is the classical one, and it is why ETT is a minority position:
**type checking becomes undecidable**. You cannot re-derive which equality proof
justified a step, so checking requires the proof terms to carry it. Nova's answer
is the certificate pipeline: the elaborator (untrusted, does search) emits
artifacts that record enough evidence for the small kernel to re-check
mechanically. Undecidable-in-general becomes decidable-given-the-certificate.

**This is directly applicable to disp's Q1.** disp is trying to find a *decidable
fragment* of `~_T` rich enough to license rewrites. Nova suggests a different
framing: don't restrict the relation, make the *optimizer* emit the evidence and
keep the checker dumb. disp's §12 already says this for rewrites; Nova shows what
it looks like when applied to the whole type theory.

## Scorecard

| Axis | Nova | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✗ 0% (none) | Standard elaborator/kernel pipeline ([`NovaPipeline.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaPipeline.txt)); no programs-as-data. | 0 · 0 · 0 — standard elaborator and kernel pipeline ([`NovaPipeline.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaPipeline.txt)), written in Idris 2 |
| G2 Specification | ✅ 82% (extensional MLTT) | Full extensional MLTT ([`NovaFoundation.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaFoundation.txt)) — strictly stronger equality story than disp has. Equality: Extensional — the thing disp needs, obtained by paying undecidability and recovering it with certificates. | 1 · ½(no library) · 1 — extensional MLTT: anything provably equal is treated as equal and certificates recover decidability; solo, no library |
| G3 Trust | ✅ 90% (certificates) | Explicit small trusted kernel with its own spec document ([`NovaKernel.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaKernel.txt)) re-checking certificate-carrying artifacts from an untrusted elaborator ([`NovaPipeline.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaPipeline.txt)); no second independent checker exists. | 1 · 1 · ½(one core) — a small kernel ([`NovaKernel.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaKernel.txt)) re-checks certificate-carrying artifacts from an untrusted elaborator ([`NovaPipeline.txt`](https://github.com/Russoul/Nova/blob/447ba7541c1b/docs/NovaPipeline.txt)); no second independent checker exists |
| G4 Execution | ✗ 0% (none) | Written in Idris 2, research-scale. No native codegen, no cost model, no systems ambition. | 0 · 0 · 0 — a research-scale Idris 2 program |
| G5 Search | ✗ 0% (none) | No synthesis. | 0 · 0 · 0 · 0 — none |

## What disp could steal

- **The four-document discipline** (Foundation / Pipeline / Elaboration / Kernel as
  separate specs). disp's current evaluator-map kernel lives in `lib/kernel/`
  (documented in `TYPE_SYSTEM.typ` and `TYPE_SYSTEM_GOALS.md`); Nova's four-way
  split is a clean model for keeping kernel specs modular and readable.
- **The certificate-carrying-artifact shape as a general answer to equality.** Worth
  reading `docs/NovaKernel.txt` specifically for what the kernel demands from the
  elaborator — that interface is the analogue of what disp's optimizer must emit.
- **Evidence that ETT is buildable by one person.** Nova is a solo project with a
  working elaborator/kernel split, which is a useful existence proof given disp is
  also solo-plus-AI.

## Where disp differs

disp gets extensional *power* on an intensional *substrate* by pairing O(1)
hash-consed structural conversion with observational and cubical `Path`
(`lib/kernel/formers/path.disp`, `lib/ext/cubical.disp`, compare
[Narya](narya.md) and [Agda / Cubical](agda-cubical.md)) and kernel-certified
morphism proofs (`lib/wasm/proofs.disp`). Nova starts extensional with equality
reflection directly in the core and pays with certificates. disp's route buys O(1)
conversion and a fast checker; Nova's buys equality reflection outright but has no
performance story at all.

The honest read: **Nova puts extensionality directly in the kernel via
certificates — the opposite route from disp's observational/cubical `Path` layers.** What
Nova cannot do is anything on G4/G5, which is most of why disp exists.

## Verdict

**The most theoretically instructive small project in this survey, and the one
whose architecture most resembles disp's intended optimizer/checker split.**
Tiny (4 stars) and unknown, but the author is an Idris 2 contributor committing
daily and writing real specs.

**Distance from disp's goals: solves equality differently and better; absent on G1, G4,
G5.**
