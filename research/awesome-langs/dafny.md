# Dafny — AWS / Microsoft Research

**Repo:** https://github.com/dafny-lang/dafny (3,488★, 111 contributors, pushed 2026-08-03)
**Note:** commit velocity has slowed (14 commits in the last 3 months vs. 100+ for Verus/Lean/F*) — mature rather than fast-moving.
**Verified:** 2026-08-03 (citations verified 2026-12-03 at commit `508befd3a35d`)

## What it is

A [verification-aware imperative language](https://github.com/dafny-lang/dafny/blob/508befd3a35d4c28a608707fce93529ae74f5c4d/docs/DafnyRef/DafnyRef.md): `requires`/`ensures`/`invariant`/`decreases`,
discharged by Z3, compiling to C#/Java/Go/JS/Python with foreign code interoperability
via [`{:extern}` attributes](https://github.com/dafny-lang/dafny/blob/508befd3a35d4c28a608707fce93529ae74f5c4d/docs/DafnyRef/Attributes.md) (returning outputs only). A decade of production use at
AWS (authorization, storage, cryptographic protocols).

## Why disp should care: Dafny is the empirical ceiling for "AI writes verified code"

This is the one axis where Dafny leads everything, and it is directly relevant to
disp's G5 proposer question:

| Benchmark result | Language | Source |
|---|---|---|
| **82.2%** vericoding success (Claude Opus 4.1) | **Dafny** | [arXiv:2509.22908](https://arxiv.org/abs/2509.22908), Sep 2025 |
| 44.2% (GPT-5 best) | Verus | same |
| 26.8% (GPT-5 best) | Lean | same |
| **92.7%** DafnyBench (AxDafny, agentic) | Dafny | [arXiv:2606.32007](https://arxiv.org/abs/2606.32007) |
| 86% DafnyBench (DafnyPro, Claude Sonnet 3.5) | Dafny | [arXiv:2601.05385](https://arxiv.org/abs/2601.05385) |
| Pure Dafny verification: **68% → 96% in one year** | Dafny | vericoding paper |

Models are dramatically better at Dafny than at [Verus](verus.md) or [Lean](lean4.md) (see also [Velvet / Loom / WybeCoder](velvet-loom-wybecoder.md) for agentic Lean). The vericoding
authors attribute the Lean gap to LLMs being trained on *math* theorem proving
rather than *program* verification, and the Verus gap to ghost-vs-exec type
mapping and machine-level obligations (overflow, etc.).

**The lesson for disp is uncomfortable and worth stating plainly:** the languages
models write best are the *simplest, most conventional, most SMT-shaped* ones —
not the most expressive. Dafny wins because its spec language is small, its
failure modes are legible, and there are years of public examples. disp's tree
calculus, types-as-predicates, and verified algebraic-effect core (`core/kernel.disp`) are the opposite of
all three properties: novel, unusual, and with essentially zero training data.

If disp's optimizer ever wants a neural proposer, this is a real cost — and it is
an argument for combinatorial/enumerative search (`evaluators/wasm-eval/flywheel/`
or [HVM4](hvm4.md)-style superposition) over relying solely on a
neural proposer, since search doesn't care how unusual your syntax is. FOUNDATIONS §15
treats the neural proposer as the newly-available component that makes the endgame
thinkable; Dafny's numbers suggest that component arrives with a strong bias
toward conventional languages.

## Other things worth noting

- **AWS production use** demonstrates the "spec is the durable artifact" workflow
  at organizational scale — the Cedar authorization language is specified in Dafny
  and Lean and re-verified continuously.
- **Compilation is to managed backends** — so Dafny is a verified-logic tier, not a
  systems-performance endpoint. It fails G4 by construction.
- The **midspiral/LemmaScript** experiment (annotated TypeScript → Dafny *or* Lean)
  is a live indie attempt to use Dafny as a verification IR behind a familiar
  surface — the "verification-aware intermediate language" framing ([arXiv:2501.06283](https://arxiv.org/abs/2501.06283)).

## Scorecard

| Axis | Dafny | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✗ 0% (none) | None. | 0 · 0 · 0 — none |
| G2 Specification | ◐ 50% (SMT) | First-order + quantifiers ([Dafny reference](https://github.com/dafny-lang/dafny/blob/508befd3a35d4c28a608707fce93529ae74f5c4d/docs/DafnyRef/DafnyRef.md)); no dependent types. Deliberately SMT-shaped. Equality: SMT-fragment only. | ½(contracts) · ½(solver-discharged) · ½(SMT-fragment) — first-order + quantifiers over a decade of AWS specs; SMT-fragment equality |
| G3 Trust | ✗ 0% (SMT TCB) | TCB = Dafny + Boogie + Z3. Large. | 0 · 0 · 0 — TCB = Dafny + Boogie + Z3 |
| G4 Execution | ✗ 15% (managed) | Managed backends (C#/Java/Go/JS/Python) with [`{:extern}` FFI](https://github.com/dafny-lang/dafny/blob/508befd3a35d4c28a608707fce93529ae74f5c4d/docs/DafnyRef/Attributes.md) returning outputs only. Not a systems language. | 0 · 0 · ½(FFI) — managed backends with [`{:extern}` FFI](https://github.com/dafny-lang/dafny/blob/508befd3a35d4c28a608707fce93529ae74f5c4d/docs/DafnyRef/Attributes.md) |
| G5 Search | ◐ 35% (LLM-written) | The best *LLM-writability* of any verification language, by a wide margin ([vericoding, arXiv:2509.22908](https://arxiv.org/abs/2509.22908); [AxDafny, arXiv:2606.32007](https://arxiv.org/abs/2606.32007)). | ½(external LLMs) · ½(checker only) · 0 · 0 — LLMs write it best (82–96% on benchmarks) but the search lives in external tools; correctness only |

## What disp could steal

- **The benchmark culture.** DafnyBench made progress measurable, and measurable
  progress attracted the work that took it from 68% to 96% in a year. disp's
  `evaluators/wasm-eval/flywheel/` now benchmarks Wasm-0/1 synthesis targets, but
  a broader general-program spec benchmark — N specs, a scoring harness,
  a public number — is still worth more than any single feature.
- **Legible failure modes as a design goal.** Dafny's advantage is partly that when
  verification fails, the message is comprehensible and localized. disp's `why(T, v)`
  and `refute_at(T, v, n)` improve on boolean `accepts(T, v)` with diagnostic reasons
  and concrete witnesses, but localized source-level failure reporting still lags Dafny.

## Where disp differs

Everything except the goal. Dafny is the "retreat to a decidable SMT-shaped
fragment" strategy FOUNDATIONS calls out under [P1], executed extremely well, with
no reflection, no kernel discipline, no performance story, and no self-application.

## Verdict

**Not a design competitor — a *calibration instrument*.** Dafny tells disp what
the AI-writability ceiling looks like and what it costs (conventionality). Its
numbers are the strongest available argument for disp preferring a search-based
proposer over a neural one.

**Distance from disp's goals: opposite on G1–G4; the reference point for G5's
neural half.**
