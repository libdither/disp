# Idris 2 — Edwin Brady

**Repo:** https://github.com/idris-lang/Idris2 (3,030★, v0.8.0 released 2025-10-31, pushed 2026-07-29)
**Verified:** 2026-07-29 (citations verified 2026-12-03 at commit `c99e4ade741e`)
**Relevance:** the shipping implementation of **Quantitative Type Theory** — the
formalism disp's §9 cost-as-graded-coeffect design is built on.

## Why disp should care: QTT is disp's cost ledger, one axis at a time

FOUNDATIONS §9 states disp's plan: treat **cost, usage, sharing, and staging as
axes of one semiring**, so that memoization, partial evaluation, JIT, and AOT
become the *same* graded rewrite at different points of "how much input is fixed."
The named lineage is Petricek/Orchard/Mycroft coeffects, Granule, and **QTT
(Atkey 2018; McBride 2016), shipping in Idris 2 (Brady 2021)**.

Idris 2 is what that looks like when it actually ships ([multiplicities tutorial](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/docs/source/tutorial/multiplicities.rst)). Every binder carries a
quantity — `0` (erased at runtime, present only for typing), `1` (used exactly
once), or `ω` (unrestricted):

```idris
0 n : Nat        -- erased: no runtime representation
1 x : Int        -- linear: consumed exactly once
```

The `0` quantity is the load-bearing one for disp's purposes: it makes
**erasure a typing-level fact** rather than a compiler heuristic. Idris 2 knows
statically that a proof term contributes nothing at runtime, so dependent types
stop costing performance. That is precisely the property disp needs if a *dependent
specification* is going to sit on top of code that must run at C speed — the spec
must be provably free.

And FOUNDATIONS' honest caveat is confirmed by Idris 2's experience: **most
implementations expose one grade (linearity/usage) and stop.** Idris 2 ships the
usage axis (compare [Soma](soma.md) and [Blight](blight.md) for other QTT implementations).
It does not ship cost, sharing, or staging as additional grades. disp now prototypes
substructural usage (`UsagePi`), sensitivity, stateful effects, and cost formers as
checked libraries in `lib/resources.disp`, while unifying all four axes ergonomically
at compiler scale remains unsolved — and Idris 2 is the evidence for how much work
one axis is.

## Other things Idris 2 does that disp's design touches

- **Self-hosted compiler and elaborator reflection**: Idris 2 is implemented in Idris 2
  itself ([`src/Core/TT.idr`](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/src/Core/TT.idr)),
  and exposes its elaborator through [`Language.Reflection`](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/libs/base/Language/Reflection.idr)
  so users can write type-directed metaprograms — the same G1-by-quotation approach as [Agda](agda-cubical.md)/[Lean](lean4.md).
- **Multiple backends and `%foreign` FFI** (Chez Scheme default, RefC, JS): a plurality discipline
  closer to disp's §10 than most languages, though without byte-identity demands;
  [`%foreign` declarations](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/docs/source/ffi/ffi.rst)
  call C/Scheme/JS functions returning outputs only, and [`%transform`](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/src/Core/Transform.idr)
  ([pragmas docs](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/docs/source/reference/pragmas.rst))
  rewrites expressions at compile time without proof.
- **Totality checking** as a separate, queryable judgement — relevant because disp
  keeps evaluation total and eager as its decidability strategy (§2).

## Scorecard

| Axis | Idris 2 | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✅ 83% (quotation) | [Elaborator reflection](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/libs/base/Language/Reflection.idr), quotation-based; self-hosted in Idris 2 ([`src/Core/TT.idr`](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/src/Core/TT.idr)). | 1 · 1 · ½(metaprograms) — [elaborator reflection](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/libs/base/Language/Reflection.idr); Idris 2 is [written in Idris 2](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/src/Core/TT.idr) |
| G2 Specification | ✅ 90% (dependent+QTT) | Full dependent types + [QTT](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/docs/source/tutorial/multiplicities.rst). Equality: Intensional MLTT; no extensional story. Same wall as Lean, without mathlib's social solution. | 1 · 1 · ½(propositional) — dependent types + QTT with a working standard library; quantities give erasure; intensional propositional equality |
| G3 Trust | ✗ 20% (trusted checker) | No LCF kernel; typechecker is the TCB. [`%transform`](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/src/Core/Transform.idr) swaps definitions unchecked. | 0 · ½(large checker) · 0 — the typechecker is the TCB; `%transform` swaps a definition at codegen, unchecked |
| G4 Execution | ◐ 35% (Chez + erasure) | Chez backend is respectable but not C/Rust-class; [`%foreign` FFI](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/docs/source/ffi/ffi.rst) calls host functions returning outputs only. **Erasure-by-quantity is genuinely relevant** to making specs free. No cost model. | ½(not systems) · 0 · ½(FFI) — Chez backend with [`%foreign` FFI](https://github.com/idris-lang/Idris2/blob/c99e4ade741e1568921f205461f0372a412c72f3/docs/source/ffi/ffi.rst); erasure is graded under Specification |
| G5 Search | ✗ 0% (basic auto) | Proof search (`auto`) is basic. No synthesis, no optimizer. | 0 · 0 · 0 · 0 — `auto` is basic |

## What disp could steal

- **`0`-quantity erasure as the mechanism that makes dependent specs
  performance-free.** disp intends specs to sit over fast code; Idris 2 has the
  shipped design for proving the spec costs nothing. This is the most directly
  reusable idea.
- **The realistic scoping lesson for §9.** Before attempting a four-axis semiring
  ledger, implement *one* axis end-to-end (usage or cost) and see what it costs in
  ergonomics and metatheory. Idris 2 took years on one axis with a strong theorist
  driving it.
- **Backend plurality without byte-identity** as a cheaper intermediate discipline
  than disp's current five-way agreement requirement.

## Where disp differs

Idris 2 is a conventional dependently-typed language with a good grading story and
no ambitions on equality or G5. Its type system is built into the compiler, not written
as library code over a 471-line verified core (`core/kernel.disp`); there is no
native reflective substrate, no observational/cubical path equality, and no
flywheel optimizer.

The interesting asymmetry: disp wants QTT-style grading *for the optimizer's
benefit* (cost as a searchable objective), whereas Idris 2 uses it *for the
programmer's benefit* (linearity, erasure). Same formalism, different consumer —
and disp's consumer is far more demanding, because a search procedure needs the
grades to be *compositional and cheap to compute*, not just checkable.

## Verdict

**The shipping precedent for disp's grading design, and the realistic estimate of
what one axis costs.** Also the cleanest answer to "how do dependent specs avoid
slowing down the generated code."

**Distance from disp's goals: shares G2, provides the G4-adjacent erasure
mechanism, nothing on G1's substrate question, equality, or G5.**
