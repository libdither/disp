# Acorn — Kevin Lacker

**Repos:** https://github.com/acornprover/acorn (48★, ~4,600 commits since Oct 2024, last commit 2026-07-15) + [`acornlib`](https://github.com/acornprover/acornlib) (the library) + VS Code extension
**Site:** https://acornprover.org (blog active through 2026-05-26)
**Author:** Parse co-founder (acquired by Facebook), ex-Google, two-time Putnam Fellow.
**Verified:** 2026-07-15 (citations verified 2026-12-03 at commits `91f29ff1d25a` acorn, `3b5d205cd6eb` acornlib)
**Clone inspected:** yes — `src/`, `python/` (model training), README, AGENTS.md

## What it is

A [theorem-proving language](https://github.com/acornprover/acorn/blob/91f29ff1d25a/README.md) written in Rust with an **AI proof assistant built into
the prover itself**. The workflow: a human states the theorem and sketches the
structure; the built-in model fills in the details; everything is verified by
Acorn's own checker. The intended loop is self-reinforcing — as [`acornlib`](https://github.com/acornprover/acornlib/blob/3b5d205cd6eb/README.md) grows,
it becomes training data for the next model.

Critically, the model is **local and embedded**: [`python/`](https://github.com/acornprover/acorn/tree/91f29ff1d25a/python) trains with PyTorch and
exports **ONNX**, which the Rust prover loads at runtime. This is not an API call to
a frontier lab; it is a learned proposer shipped inside the binary.

## Why disp should care

**This is FOUNDATIONS §15's neural proposer, built by one person, running locally,
inside the checker.** Every other AI-verification result in this survey ([WybeCoder](velvet-loom-wybecoder.md),
[AutoVerus / AlphaVerus](verus.md), [Aristotle](lean4.md)) calls out to a large frontier model. Acorn
demonstrates the alternative disp will eventually need: a *small, domain-trained,
locally-runnable* proposer, tightly coupled to the verifier, with the verified
library as the training corpus.

On trust, Acorn does separate proof search from verification: the prover emits
serialized [`Certificate`](https://github.com/acornprover/acorn/blob/91f29ff1d25a/src/certificate.rs#L91-L110)
traces that `acorn check` replays without running prover search
([`AGENTS.md`](https://github.com/acornprover/acorn/blob/91f29ff1d25a/AGENTS.md#L20-L22))
through [`src/kernel/checker.rs`](https://github.com/acornprover/acorn/blob/91f29ff1d25a/src/kernel/checker.rs#L133-L143).
However, `src/kernel/` is ~16.2k non-test lines of Rust (including congruence closure,
clausification, and unification) coupled to the elaborator, not a tiny isolated LCF kernel,
and no independent second checker exists.

For disp specifically, the "library becomes training data" flywheel is the
mechanism that makes GOALS' **self-play** requirement ("continually improve by
generating score functions itself to then satisfy") concrete. Acorn is the smallest
existing worked example of that loop.

## The disqualifying caveat

**Acorn is math-only.** Nothing on the site, blog, or the Zero Knowledge podcast
(ep. 382, Oct 2025) indicates a software-verification orientation. There is no
systems language, no native codegen, no cost model, no programs-as-data. Its
`acornlib` targets Freek's Top 100 theorem list.

So Acorn is a *methodology* reference for disp, not a design competitor. The
transferable question is: does the "small local model + verifier + growing library"
flywheel work when the corpus is *programs with cost* rather than *theorems*?
Nobody has tried, and disp's substrate (cheap checker, dense cost signal) is
arguably a better fit for it than Lean's.

## Scorecard

| Axis | Acorn | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✗ 0% (none) | None. | 0 · 0 · 0 — none |
| G2 Specification | ◐ 35% (math prover) | A real theorem-proving language ([`acornlib`](https://github.com/acornprover/acornlib/blob/3b5d205cd6eb/README.md)), aimed at mathematics; not dependent-type-strength program specification. Equality: Not addressed for program rewriting. | 0 · 1 · 0 — a theorem-proving language for mathematics with a growing library; no program specifications |
| G3 Trust | ✗ 20% (own checker) | Replays serialized [`Certificate`](https://github.com/acornprover/acorn/blob/91f29ff1d25a/src/certificate.rs#L91-L110) traces without prover search via `acorn check` ([`AGENTS.md`](https://github.com/acornprover/acorn/blob/91f29ff1d25a/AGENTS.md#L20-L22), [`checker.rs`](https://github.com/acornprover/acorn/blob/91f29ff1d25a/src/kernel/checker.rs#L133-L143)), but `src/kernel/` is ~16.2k non-test lines of Rust coupled to the elaborator, not an isolated small kernel. | 0 · ½(large checker) · 0 — serialized proof traces ([`Certificate`](https://github.com/acornprover/acorn/blob/91f29ff1d25a/src/certificate.rs#L91-L110)) are replayed without prover search via `acorn check` ([`checker.rs`](https://github.com/acornprover/acorn/blob/91f29ff1d25a/src/kernel/checker.rs#L133-L143)), but `src/kernel/` is ~16.2k non-test lines of Rust coupled to the elaborator, not an isolated small kernel |
| G4 Execution | ✗ 0% (none) | Not a systems language at all. | 0 · 0 · 0 — not a systems language |
| G5 Search | ◐ 42% (local neural) | The only project here with a *locally-trained, embedded* neural proposer ([`python/`](https://github.com/acornprover/acorn/tree/91f29ff1d25a/python) → ONNX) in the verification loop. | ½(local model) · ½(checker only) · 0 · ½(data flywheel) — an embedded local model fills in proofs with the checker in the loop; the library becomes the next model's training data |

## What disp could steal

- **The embedded-ONNX-proposer architecture.** disp's `evaluators/wasm-eval/flywheel/`
  already pairs enumerative search, learned templates, and `egg` with an optional
  frontier-LLM worker; Acorn is the existence proof that a *local* neural proposer
  is a person-sized project and that PyTorch→ONNX→Rust is a viable path (disp already
  has Rust evaluators and Cranelift JIT crates).
- **Library-as-training-corpus flywheel** as the concrete reading of GOALS'
  self-play clause.
- **The interaction model**: human states the goal and the *structure*, machine
  fills details. disp's optimizer is envisioned as fully automatic; Acorn suggests
  the intermediate product (human sketches, machine completes) is both more
  achievable and independently useful — a plausible first milestone that is not
  "solve superoptimization."

## Verdict

**Not a competitor — the best available template for the neural half of disp's
endgame, built at solo scale by a highly credible engineer, and aimed at the wrong
domain.**

**Distance from disp's goals: zero overlap on G1–G4; the closest methodological
model for G5's proposer.**
