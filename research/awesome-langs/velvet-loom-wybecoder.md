# Velvet / Loom / WybeCoder — VERSE Lab (NUS) + Meta AI Research

**Repos:**
- https://github.com/verse-lab/loom (156★, pushed 2026-08-03) — the framework
- https://github.com/verse-lab/velvet (71★, pushed 2026-07-06) — the verifier
- https://github.com/facebookresearch/wybecoder (36★, pushed 2026-05-06) — the agent
**People:** Ilya Sergey's VERSE Lab; Velvet paper at CAV 2026.
**Verified:** 2026-08-03 (citations verified 2026-12-03 at commits `78928abc9054` Loom, `ce0dc5c4082d` Velvet, `5cad973ddb19` WybeCoder)
**Clone inspected:** yes — Velvet README, `Velvet/Syntax.lean`, `Velvet/VelvetTheory.lean`; Loom README.

## What it is: a three-layer stack

[**Loom**](https://github.com/verse-lab/loom/blob/78928abc9054b31d0bea85985496490baae95244/README.md) — a framework for generating *foundational multi-modal verifiers*, based on
a monadic shallow embedding of executable program semantics into [Lean 4](lean4.md) ([`Loom/`](https://github.com/verse-lab/loom/tree/78928abc9054b31d0bea85985496490baae95244/Loom)). It does
**automated weakest-precondition generation** using monad transformer algebras, plus
executable semantics and non-determinism semantics. Because Loom and Velvet are Lean 4
libraries, they inherit Lean 4's [`Expr`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Expr.lean)
metaprogramming and [`lean4lean`](https://github.com/digama0/lean4lean/blob/23fd0341e823a332ce5df21a1897c8afcbf34471/README.md)
(Lean's kernel written in Lean as an ordinary function).

[**Velvet**](https://github.com/verse-lab/velvet/blob/ce0dc5c4082dfbeecdeb035b1884866627a9b1f8/README.md) — a [Dafny](dafny.md)-style auto-active verifier for imperative programs, built on
Loom ([`Velvet/Core.lean`](https://github.com/verse-lab/velvet/blob/ce0dc5c4082dfbeecdeb035b1884866627a9b1f8/Velvet/Core.lean), [`Velvet/Frontend.lean`](https://github.com/verse-lab/velvet/blob/ce0dc5c4082dfbeecdeb035b1884866627a9b1f8/Velvet/Frontend.lean)). Specifications via `method`/`requires`/`ensures`/`invariant`/`decreasing`
macros; obligations discharged by cvc5 and z3; **when SMT fails, you finish
interactively with Lean tactics** (`aesop`, `grind`) and you have all of mathlib
available. Also: property-based testing of extracted executables, separate partial
and total correctness, angelic/demonic non-determinism.

[**WybeCoder**](https://github.com/facebookresearch/wybecoder/blob/5cad973ddb1986125c9fceff4f4bee485c6bb8c2/README.md) (Meta) — an agentic *prove-as-you-generate* framework where "code,
invariants, and proofs co-evolve," running Claude Opus 4.5 agents over Velvet.
Results: **74.1% on Verina** (128 proved + 12 disproved, 32 turns × 16 agents) and
**62.1% on Clever-Loom**. Strategies: a sequential refinement loop with pass@k, and
**subgoal decomposition** — extract verification subgoals, dispatch parallel provers,
reconstruct the full proof, with conflict-driven method modification across
iterations.

## Why disp should care

**1. It is the clearest quantitative evidence for the §15 paradigm.** Verina's
single-shot Lean proof success for o3 was **4.9%**. WybeCoder on the same benchmark
gets **74.1%** with agentic scaffolding (compare [Verus](verus.md)'s IDS loop for systems code). That ~15× gap is the strongest available
answer to disp's Q3 ("can a proposer find certifiable improvements faster than
checking junk costs?") — for *proofs*, on *benchmark-scale* problems, the answer is
now clearly yes, and the improvement came from search structure, not model scale.

**2. Multi-modal verification is a design disp should copy.** Velvet's key
ergonomic move is the *fallback ladder*: SMT first, interactive tactics when SMT
fails, property-based testing when you just want evidence. disp's `accepts(T, v)`
is boolean while `why(T, v)` returns diagnostic failure reasons and `refute_at(T, v, n)`
finds concrete counterexamples — a start, though still short of Velvet's multi-modal
gradient showing *how close* a candidate came. Velvet institutionalizes the gradient.

**3. Subgoal decomposition is a search architecture, not a prompt.** WybeCoder
extracts subgoals, proves them in parallel, and reconstructs — with
*conflict-driven method modification*, i.e. failures feed back into the
decomposition. This is the closest existing thing to disp's reverse-mode credit
assignment (§13): blame flows from a failed whole back to the choices that made it.

## Scorecard

| Axis | Velvet/Loom/WybeCoder | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✅ 100% (Lean meta) | Inherits Lean 4's [`Expr`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Expr.lean) metaprogramming and [`lean4lean`](https://github.com/digama0/lean4lean/blob/23fd0341e823a332ce5df21a1897c8afcbf34471/README.md); [Loom](https://github.com/verse-lab/loom/blob/78928abc9054b31d0bea85985496490baae95244/README.md) generates verifiers *as* Lean developments, which is a real reflective move. | 1 · 1 · 1 — inherits Lean's [`Expr`](https://github.com/leanprover/lean4/blob/95d1c02fcf4fcd17e4f45aaa5a4ad243af6537c0/src/Lean/Expr.lean) and [`lean4lean`](https://github.com/digama0/lean4lean/blob/23fd0341e823a332ce5df21a1897c8afcbf34471/README.md) |
| G2 Specification | ✅ 90% (Lean+mathlib) | Full Lean + mathlib behind [Velvet](https://github.com/verse-lab/velvet/blob/ce0dc5c4082dfbeecdeb035b1884866627a9b1f8/README.md)'s Dafny-style surface. Equality: Lean's, plus SMT within its fragment. Not a rewrite-licensing relation. | 1 · 1 · ½(SMT-fragment) — Lean + mathlib behind a Dafny-style surface; Lean's equality plus SMT in its fragment |
| G3 Trust | ✅ 80% (Lean kernel) | Lean's kernel; [Loom](https://github.com/verse-lab/loom/tree/78928abc9054b31d0bea85985496490baae95244/Loom) verifiers are *foundational* (proofs bottom out in Lean, not in a trusted VC generator). | ½(mid-size kernel) · 1 · 1 — Lean's kernel; Loom verifiers are foundational, no trusted VC generator |
| G4 Execution | ✗ 0% (none) | Imperative programs extracted for testing; no native systems backend, no cost model. | 0 · 0 · 0 — programs are extracted for testing only |
| G5 Search | ◐ 35% (agentic loop) | [WybeCoder](https://github.com/facebookresearch/wybecoder/blob/5cad973ddb1986125c9fceff4f4bee485c6bb8c2/README.md): best-documented agentic verified-synthesis loop with published benchmark numbers (74.1% on Verina); the proposer is an external LLM and cost is not scored. | ½(external LLM loop) · ½(checker only) · 0 · 0 — WybeCoder's agentic loop proves 74% of Verina; correctness only, no cost |

## What disp could steal

- **The fallback ladder** (automated → interactive → testing) as the checker's
  external interface. Even inside disp's own architecture, surfacing rich stuck-term
  diagnostics from `why(T, v)` alongside `refute_at` witnesses is far more useful
  to a proposer than boolean `accepts(T, v)`.
- **Subgoal decomposition + conflict-driven revision** as the concrete algorithm to
  prototype before any neural work. It needs no model — it is a search strategy.
- **Loom's WP-generation-via-monad-transformer-algebras** as the mechanism for
  turning disp's effect/cost formers (`lib/ext/resources.disp`) into verification
  conditions automatically, which disp does not yet generate automatically.
- **Benchmark discipline.** Verina/Clever-Loom exist; disp's `evaluators/wasm-eval/flywheel/`
  now benchmarks Wasm-0/1 synthesis targets, but disp still lacks a general-program
  verification benchmark like Verina.

## Where disp differs

This stack has **no performance axis at all**. It verifies imperative programs
embedded in Lean; nothing compiles to fast native code, nothing models hardware,
nothing searches for a *cheaper* program — only a *correct* one. disp's scoring
function is `correctness × cost`; WybeCoder's is `correctness`.

Also, the proposer is a frontier LLM at 32 turns × 16 agents per problem — the
"compute-heavy, verifier-does-the-real-work" pattern FOUNDATIONS §15 names as the
graveyard reason. It works, expensively, on benchmark-sized problems.

## Verdict

**The state of the art for the neural half of disp's G5, with the numbers to prove
it, and zero overlap with disp's G4.** The single most useful external result for
calibrating what disp's proposer must beat.

**Distance from disp's goals: solves the proof-search half on benchmarks; ignores
cost, hardware, and self-application entirely.**
