# Verus — Microsoft Research / secure-foundations

**Repo:** https://github.com/verus-lang/verus (2,806★, 95 contributors, rolling release 2026-08-03)
**Verified:** 2026-08-03 (citations verified 2026-12-03 at commit `e0964d9157ea`)
**Ecosystem (all verified active):** `verified-memory-allocator`, `verified-ironkv`,
`verified-node-replication`, `secure-foundations/vest` (verified parsers),
`microsoft/verismo` (verified AMD SEV-SNP security module), `anvil-verifier/anvil`
(verified Kubernetes controllers), `verus-analyzer`, `verusfmt`.

## What it is

[Verified Rust](https://github.com/verus-lang/verus/blob/e0964d9157ea2fb77196d07c5b0b29582d7e792c/source/docs/guide/src/overview.md). You write ordinary Rust plus `requires`/`ensures`/`invariant`
clauses and ghost code; an SMT solver (Z3) discharges the obligations; the result
compiles with rustc and runs at native Rust speed. Specifications are written in
Rust syntax, so there is **no extraction gap** — the verified artifact *is* the
shipped binary. Calls into unverified Rust or C FFI code attach assumed
specifications via [`#[verifier::external_body]` and `assume_specification`](https://github.com/verus-lang/verus/blob/e0964d9157ea2fb77196d07c5b0b29582d7e792c/source/docs/guide/src/calling-unverified-from-verified.md) (returning outputs only).

## Why disp should care: the current best answer for "AI iterates on a spec"

This is the ecosystem where disp's G5 has actually been demonstrated end-to-end:

- **AlphaVerus** (CMU, ICML 2025) — bootstraps verified code generation with
  zero human-labeled data: translate from a higher-resource language, refine with
  "Treefinement" tree search against verifier feedback, filter spec-gaming with a
  critique phase.
- **AutoVerus** (SOSP 2025) — correct proofs for **>90% of VerusBench**, half in
  <30s or ≤3 LLM calls. Microsoft ships `verus-proof-synthesis` (113★).
- [**Inductive Deductive Synthesis**](https://arxiv.org/abs/2605.23109) (Berkeley + Google, arXiv:2605.23109, May 2026)
  — the single most disp-relevant result in this survey: joint code+proof synthesis
  with **performance benchmarks inside the verification loop**, autonomously
  producing verified distributed key-value stores for **7/7 consistency specs**
  (~6.8h, ~$106/spec) where Claude Code and Codex each managed 2/7 — and producing
  implementations **up to 3× faster than published human-verified systems**.

That last result is disp's stated goal — spec in, correct *and fast* implementation
out, machine-generated — achieved for a real distributed-systems workload, using
an LLM as the proposer and Verus as the 0/1 oracle. It is the strongest evidence
in existence that the FOUNDATIONS §15 paradigm works on systems code.

## Scorecard

| Axis | Verus | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✗ 0% (erased) | No programs-as-data. Ghost code is erased, not inspectable. The checker is not a Verus program. | 0 · 0 · 0 — ghost code is erased; the checker is not a Verus program |
| G2 Specification | ◐ 50% (SMT) | Rich first-order + quantifiers + linear ghost state ([overview](https://github.com/verus-lang/verus/blob/e0964d9157ea2fb77196d07c5b0b29582d7e792c/source/docs/guide/src/overview.md)); **not** dependent types. Deliberately SMT-shaped ([P1] retreat). Equality: SMT-fragment equality; no rewrite-licensing relation, no optimizer. | ½(contracts) · ½(solver-discharged) · ½(SMT-fragment) — first-order contracts with ghost state, Z3-discharged, over a large verified codebase; SMT-fragment equalities |
| G3 Trust | ✗ 0% (SMT TCB) | TCB = Verus + Z3 + rustc. No LCF discipline, no certificates. | 0 · 0 · 0 — TCB = Verus + Z3 + rustc |
| G4 Execution | ◐ 70% (Rust) | *It is Rust.* Native, zero-overhead, real kernels and allocators verified and shipped; external Rust/C FFI attaches assumed specs via [`external_body` / `assume_specification`](https://github.com/verus-lang/verus/blob/e0964d9157ea2fb77196d07c5b0b29582d7e792c/source/docs/guide/src/calling-unverified-from-verified.md) returning outputs only. | 1 · ½(assumed specs) · ½(FFI) — it is Rust (`extern "C"` FFI + [`external_body` / `assume_specification`](https://github.com/verus-lang/verus/blob/e0964d9157ea2fb77196d07c5b0b29582d7e792c/source/docs/guide/src/calling-unverified-from-verified.md)); rustc trusted, no cost model |
| G5 Search | ◐ 52% (LLM, cost loop) | Best-demonstrated spec→implementation loop for systems code, with cost in the loop ([IDS, arXiv:2605.23109](https://arxiv.org/abs/2605.23109)); the proposer is an external LLM. | ½(external LLM loop) · 1 · 0 · 0 — IDS synthesizes code and proofs with benchmarks inside the loop (7/7 KV-store specs); the proposer is an external LLM |

## What disp could steal

- **The IDS loop design** (arXiv:2605.23109) is close to a blueprint for disp's
  external optimizer: a partial-proof oracle, a programmatic interface, executable
  extraction, and *performance measurement inside the scoring function*. Its
  authors note the backend requirements are met by both Verus and [Lean](lean4.md) — disp
  should check itself against that same requirements list (see also the
  [Rust verification cluster](rust-verification-cluster.md), [F* / Low* / Pulse](fstar-lowstar-pulse.md),
  [Dafny](dafny.md), and [Thermite](thermite.md)).
- **VerusBench-style evaluation.** disp's `evaluators/wasm-eval/flywheel/` now
  benchmarks Wasm-0/1 synthesis targets, though nothing yet at VerusBench's
  systems-code scale. Verus's benchmark culture is why its agentic results are
  legible.
- **Spec-gaming defenses.** AlphaVerus's critique phase exists because models
  learn to write vacuous specs that pass. disp's checker-as-0/1-score has exactly
  this failure mode and no defense designed yet.

## Where disp differs

Verus is the **anti-disp on G1–G3 and equality** and the **proof of concept for G5**. It
succeeds by giving up everything disp considers foundational: no reflection, no
dependent types, no small kernel, no equality theory — just Rust plus an SMT
solver plus an enormous TCB. And it works, today, on real kernels.

The uncomfortable question this poses for disp: *if the goal is "spec in, fast
verified code out," and Verus+LLM already does it for distributed KV stores, what
does the tree-calculus substrate buy?* disp's answer must be some combination of:
(a) dependent specs express things SMT-shaped specs cannot; (b) the optimizer can
be aimed at itself, which Verus's can never be (its "optimizer" is a frontier LLM
in someone else's datacenter); (c) combinatorial/enumerative search (`evaluators/wasm-eval/flywheel/`)
is cheaper than $106/spec of LLM inference. disp's flywheel already demonstrates (c)
and kernel self-optimization on small Wasm-0/1 targets; scaling to distributed
systems remains undemonstrated.

## Verdict

**The system to beat on results, and the system to learn from on evaluation.**
Verus + agentic scaffolding is the current state of the art for disp's actual
goal, arrived at from the opposite architectural direction.

**Distance from disp's goals: furthest on substrate philosophy, closest on
delivered outcomes.**
