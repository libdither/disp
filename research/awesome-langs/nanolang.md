# NanoLang — Jordan Hubbard

**Repo:** https://github.com/jordanhubbard/nanolang (636★, created ~2025-09-30, `v4.0.0` released 2026-09-04, `v5.0.0` released 2026-09-16, pushed 2026-12-04)
**Author:** FreeBSD co-founder, ex-Apple Director of UNIX Technology, now NVIDIA.
**Verified:** 2026-12-03 (commit `82c0f4f8097b`)
**Clone inspected:** yes — [`README.md`](https://github.com/jordanhubbard/nanolang/blob/82c0f4f8097b/README.md), [`docs/SPECIFICATION.md`](https://github.com/jordanhubbard/nanolang/blob/82c0f4f8097b/docs/SPECIFICATION.md), [`docs/NANOISA.md`](https://github.com/jordanhubbard/nanolang/blob/82c0f4f8097b/docs/NANOISA.md), [`formal/`](https://github.com/jordanhubbard/nanolang/tree/82c0f4f8097b/formal)

## What it is

> *"I am a programming language designed for machines to write and humans to read,
> and a secure runtime that hosts least-privilege agent code."*

(The docs are written in first person, from the language's point of view — itself
an agent-facing design choice.)

Three legs, all real (expanded through `v4.0.0` NanoISA v2 / NanoVM v2 and
`v5.0.0` with algebraic effects, `async`/`await`, and `-pg` JSON performance
monitoring):

1. **Transpiles to C** for native performance; also ships **NanoISA** (v2, 161
   portable opcodes), its own verified bytecode VM that isolates dangerous
   external calls in a separate process.
2. **Core semantics mechanically proved in Coq** — type soundness, progress,
   determinism, and big-step ↔ small-step equivalence, all complete and
   **`Admitted`-free** (zero axioms).
3. **Designed as an LLM target**: shadow test blocks, unambiguous
   prefix/infix syntax, one canonical form (compare [Vow](vow.md) and the
   [indie AI-first cluster](indie-ai-first-cluster.md)). Self-hosting bootstrap in progress.

## Why disp should care: the verification is one level off

This is the sharpest distinction in the whole directory, and it is worth being
precise about because the project is easy to over-credit.

NanoLang's Coq development verifies **the language**, not **your program**. The
theorems say the semantics are deterministic and the type system is sound. They do
*not* let a programmer write `∀ n, sort n is sorted` and get a machine-checked
proof about their own code. There is no spec language for user-level properties,
no dependent types, no proof obligations in user code.

disp needs both levels: a proved-sound kernel (G3) **and** user-written
specifications strong enough to serve as the optimizer's scoring oracle (G2).
NanoLang has an exemplary version of the first and none of the second.

That said, the first level is done to a standard almost nobody meets. `Admitted`-free
mechanized metatheory for a language with a real C backend, by one person, in
under a year, is genuinely rare — most languages in this survey have *no*
mechanized metatheory at all, disp included (disp's self-verification is in-language
and Q5 explicitly flags open gaps).

## Scorecard

| Axis | NanoLang | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✗ 0% (none) | No programs-as-data. | 0 · 0 · 0 — none |
| G2 Specification | ✗ 0% (none) | No user-level spec language ([`SPECIFICATION.md`](https://github.com/jordanhubbard/nanolang/blob/82c0f4f8097b/docs/SPECIFICATION.md)). The proofs are *about* the language, not written *in* it. Equality: Not addressed. | 0 · 0 · 0 — no user-level spec language; the proofs are about the language |
| G3 Trust | ✗ 20% (metatheory) | No LCF kernel, but mechanized `Admitted`-free metatheory in Coq ([`formal/Soundness.v`](https://github.com/jordanhubbard/nanolang/blob/82c0f4f8097b/formal/Soundness.v), [`formal/Determinism.v`](https://github.com/jordanhubbard/nanolang/blob/82c0f4f8097b/formal/Determinism.v)) — a different and complementary kind of trust. | ½(soundness proof) · 0 · 0 — no kernel, but the core semantics are proved sound in Coq, `Admitted`-free |
| G4 Execution | ◐ 70% (to C) | Transpiles to C; [NanoISA](https://github.com/jordanhubbard/nanolang/blob/82c0f4f8097b/docs/NANOISA.md) sandbox for FFI. | 1 · ½(modelled VM) · ½(FFI) — transpiles to C; [NanoISA](https://github.com/jordanhubbard/nanolang/blob/82c0f4f8097b/docs/NANOISA.md) is a modelled VM whose semantics are proved, used to sandbox FFI |
| G5 Search | ✗ 0% (LLM target) | Designed as an LLM target (canonical syntax, mandatory tests) but no synthesis engine or optimizer of its own. | 0 · 0 · 0 · 0 — designed as an LLM target with mandatory tests; no loop of its own for them to score in |

## What disp could steal

- **Mechanized metatheory as a deliverable.** disp's Q5 (self-verification without
  a growing external anchor) is currently checked in-language (`lib/kernel/tests/soundness_laws.disp`)
  plus differential suites. A Coq/Lean development proving disp's `lib/kernel/`
  evaluator-map rules sound over the tree machine would be the external anchor
  FOUNDATIONS says the metacircular story needs, and NanoLang shows a solo dev can produce one.
- **Mandatory tests as a synthesis gate.** NanoLang's shadow tests make
  specification checks part of every definition. For a language whose programs
  are machine-written, making the specification artifact *non-optional* is a
  cheap structural defense against the spec-gaming failure mode disp's 0/1 scoring invites.
- **The sandboxed-FFI VM (NanoISA)** as a model for widening disp's `wasm_exec`
  (`evaluators/wasm-eval/`) beyond Wasm-0/1 to general sandboxed native calls that
  return measured cost safely.

## Where disp differs

disp's entire architecture is about making user-level specification cheap and
machine-checkable; NanoLang's is about making the *language* trustworthy and easy
for models to emit. They are complementary halves that don't overlap: NanoLang
would need a whole type theory to reach disp's G2, and disp would need a Coq
development to match NanoLang's G3-adjacent guarantee.

## Verdict

**The most credible developer in the indie AI-native cluster, executing a real but
narrower thesis.** Useful to disp as (a) proof that mechanized metatheory is
achievable solo, (b) a model for agent-facing language constraints, and (c) a
caution about the phrase "formally verified language" — always ask *which level*.

**Distance from disp's goals: shares G4 and the AI-target motivation; absent on
G1, G2, equality, G5.**
