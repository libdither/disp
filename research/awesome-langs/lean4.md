# Lean 4 — Lean FRO / Leonardo de Moura

**Repo:** https://github.com/leanprover/lean4 (10,638★, 269+ contributors, `v4.36.0` released 2026-11-16, `v4.37.0-rc2` on 2026-12-02)
**Verified activity:** 1,275 commits between Aug and Dec 2026; the single most-resourced project in this survey.
**Verified:** 2026-12-03 (HEAD `89f7d2bfc21e` lean4; pinned citations at `95d1c02fcf4f` lean4, `23fd0341e823` lean4lean, `26cd00e9c7ae` lean4export)

## What it is

A dependently-typed language and proof assistant that is also a real programming
language — self-hosted (Lean's elaborator, tactic framework, and much of the
compiler are written in Lean), compiling via C and calling C libraries through
[`@[extern]` FFI](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/doc/dev/ffi.md). It is the gravitational center of
the 2025–2026 AI-proving wave: Harmonic, Math Inc, Axiom Math, DeepMind's
AlphaProof, AWS's Cedar, [Verity](indie-ai-first-cluster.md), and [Velvet/Loom](velvet-loom-wybecoder.md) all target Lean.

## Why disp should care

**Metacircularity that shipped.** Lean's elaborator is written in Lean; [`Expr`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Expr.lean) is a
first-class inductive type; `MetaM`/`TacticM` let ordinary Lean programs construct
and inspect terms. This is disp's §3 discipline, realized in a mainstream system —
and it is *the* existence proof that "the checker is a program in the language" is
compatible with being fast and widely used. [**Lean4Lean**](https://github.com/digama0/lean4lean/blob/23fd0341e823a332ce5df21a1897c8afcbf34471/README.md) (Carneiro) is a Lean-4
kernel written in Lean 4, pushed 2026-08-03, the direct analogue of disp's
self-verification goal (Q5). For fast-path replacement, [`@[csimp]`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Compiler/CSimpAttr.lean)
substitutes a faster implementation only on a kernel-checked equality proof, while
[`@[implemented_by]`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Compiler/ImplementedByAttr.lean)
is the unchecked escape hatch.

**Reflection is quotation-based, not intensional.** This is the key divergence.
Lean's `Expr` is a *deep embedding*: you inspect a data structure that represents
a term, not the term itself. disp's tree calculus gives programs-as-data natively —
`shape_of` pattern-matches on any program with no quotation layer. Lean pays
Gödel-numbering-style overhead (quote/unquote, `Syntax` vs `Expr` vs the actual
function) that disp's substrate avoids by construction. Conversely, Lean's
approach keeps parametricity and extensionality intact, which disp's
intensionality deliberately breaks (FOUNDATIONS §1, "simultaneously its selling
point and a soundness hazard").

**The equality answer disp cites.** Lean is intensional MLTT with definitional
unfolding, `Quot`, and propositional extensionality as axioms. It does **not**
solve equality the way disp needs — mathlib works because humans supply the rewrite
chains, and `grind`/`simp` automate the easy ones. The Lean FRO Y3 roadmap
(Aug 2025–Jul 2026) explicitly targets software verification: `grind`/`simp`
scaling, counterexample generation, VC generation from `do`-notation.

**The AI proposer exists here.** Harmonic's Aristotle, Math Inc's Gauss, DeepMind's
AlphaProof Nexus all emit Lean and are refined against the Lean kernel — i.e.,
FOUNDATIONS §15's "verifier as hard filter, neural proposer" is operational in
Lean *today*. Raw-LLM program-proof rates are still poor (Verina: 4.9% single-shot
for o3; vericoding benchmark: 26.8% for Lean vs 82.2% for [Dafny](dafny.md)), but agentic
scaffolding changes that dramatically (see [Velvet / Loom / WybeCoder](velvet-loom-wybecoder.md)).

## Scorecard

| Axis | Lean 4 | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✅ 100% (quotation) | Full metaprogramming, but via quotation/[`Expr`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Expr.lean) deep embedding, not native intensionality; [`lean4lean`](https://github.com/digama0/lean4lean/blob/23fd0341e823a332ce5df21a1897c8afcbf34471/README.md) is a checker written in Lean as an ordinary function. | 1 · 1 · 1 — [`Expr`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Expr.lean) is programs-as-data; [`lean4lean`](https://github.com/digama0/lean4lean/blob/23fd0341e823a332ce5df21a1897c8afcbf34471/README.md) is a checker for Lean written in Lean, an ordinary function |
| G2 Specification | ✅ 90% (dependent) | Full dependent types + universes + mathlib (far larger proof library than disp's stdlib). Equality: Intensional MLTT + axioms. Rewriting is human/tactic-driven rather than computational path equality. | 1 · 1 · ½(propositional) — full dependent types, universes, mathlib; propositional equality with Quot and axioms, rewriting tactic-driven |
| G3 Trust | ✅ 80% (small kernel) | Small trusted kernel, external checkers exist ([`lean4lean`](https://github.com/digama0/lean4lean/blob/23fd0341e823a332ce5df21a1897c8afcbf34471/README.md), [`lean4export`](https://github.com/leanprover/lean4export/blob/26cd00e9c7aee06dffe313226ada0edafb58a717/README.md)). Larger than [MM0](metamath-zero.md)'s, much smaller than the elaborator. [`@[csimp]`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Compiler/CSimpAttr.lean) installs a faster definition only on a kernel-checked equality proof ([`@[implemented_by]`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Compiler/ImplementedByAttr.lean) is unchecked). | ½(mid-size kernel) · 1 · 1 — a small kernel, larger than MM0's; proof terms; elaborator and tactics untrusted; lean4lean and lean4export re-check; `@[csimp]` swaps a definition for one the kernel proved equal (`implemented_by` is the unchecked escape hatch) |
| G4 Execution | ◐ 35% (via C) | Compiles via C, reference-counted; [`@[extern]` FFI](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/doc/dev/ffi.md) calls C returning outputs only; fine for tooling, **not** C/Rust-class for systems code. No cost-as-resource. No hardware model. | ½(not systems) · 0 · ½(FFI) — via C, reference-counted; fine for tooling, not systems class; [`@[extern]`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/doc/dev/ffi.md) calls C and returns outputs only |
| G5 Search | ◐ 35% (external agents) | No built-in synthesis, but the richest external ecosystem of proof-search agents anywhere. | ½(external agents) · ½(checker only) · 0 · 0 — the richest external ecosystem of proof-search agents; nothing built in; no cost |

## What disp could steal

- **`grind`-style automation as a target for the optimizer.** Lean's Y3 roadmap is
  effectively an admission that equality must be attacked with engineering, not just
  theory. Whatever Lean lands there is directly relevant to scaling disp's proof automation.
- **The AI-proposer plumbing.** disp's `evaluators/wasm-eval/flywheel/` now runs
  enumerative, template, `egg`, and optional LLM search against `core/kernel.disp` for
  Wasm-0/1 targets, but Lean still has the most mature general-purpose interactive
  interface (`sorry`-holes, tactic state as a serializable goal, REPL) for letting a
  model propose and a kernel dispose. disp needs an equivalent general hole/goal
  protocol beyond Wasm-0/1 synthesis.
- **lean4lean as a template for Q5** — a self-hosted kernel that is honest about
  its external anchor.

## Where disp differs

Three ways, all deliberate:

1. **Types are not predicates.** Lean has an intrinsic typed term language; disp
   has one untyped universe where a type is a predicate or sealed wait-closure checked
   by `core/kernel.disp` (NuPRL tradition). disp's `test accepts(Nat, 3) = true` has
   no Lean analogue.
2. **Conversion and equality.** disp's fast conversion is O(1) pointer identity via
   hash-consed deterministic elaboration, paired with observational and cubical
   observational/endpoint paths (`lib/eq.disp`, `lib/cubical.disp`) for computable
   transport. Lean relies on definitional unfolding and propositional equality
   with axioms — the unfolding cost that makes big mathlib proofs slow.
3. **The optimizer.** Lean has no cost model, no superoptimization, no
   self-application-for-speed story. Its self-hosting buys assurance and
   extensibility, exactly the "buys assurance, not speed or self-improvement"
   outcome FOUNDATIONS §3 identifies as the graveyard reason.

## Verdict

**disp's most serious competitor for G2, and the place where the neural half of
G5 already works.** If scaling disp's optimizer beyond Wasm-0/1 fragments stalls,
the honest fallback for the whole project is "write specs in Lean and let
Aristotle/Gauss-class provers close obligations" — which is what Runtime
Verification's production zkEVM pipeline actually does (see the [Rust verification cluster](rust-verification-cluster.md)). disp's claim to exist is
G1 + computational equality + G4 + G5 as a *combination*; Lean leads on library scale
and independent re-checking, and loses on G4 badly.

**Distance from disp's goals: same destination on verification, opposite substrate;
no systems-performance or cost story at all.**
