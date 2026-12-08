# Metamath Zero (MM0 / MM1 / MMC) — Mario Carneiro

**Repo:** https://github.com/digama0/mm0 (408★, 393 files, pushed 2026-08-02)
**Recent:** x86 spec test suite (2026-08-01), "x86: correct the machine model against the Intel x86-64 SDM" (2026-07-28)
**Sibling:** https://github.com/digama0/thinking-sand (created 2026-08-01) — "how to verify a computer down to physics"
**Verified:** 2026-08-02 (citations verified 2026-12-03 at commits `0d414c0bfdaa` mm0, `5a24f5ea179f` thinking-sand)
**Clone inspected:** yes — [`README.md`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/README.md), [`mm0.md`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/mm0.md), [`examples/`](https://github.com/digama0/mm0/tree/0d414c0bfdaa/examples) (peano, x86, compiler, verifier)

## What it is

A specification-and-proof language built to be **verified all the way down to the
hardware**. Stated project goal: *"build a formally verified (in MM0) verifier for
MM0, down to the hardware, to build a strong trust base."*

The architecture is a clean two-layer split that disp will recognize immediately:

- **MM0** — specification-only, deliberately tiny. Proofs are fully explicit and
  verbose; nothing is inferred. The `mm0-c` verifier is a bare-bones C program.
- **MM1** — the *untrusted* authoring language on top: elaboration, unification, a
  Scheme-like metaprogramming environment for tactics. Compile-time metaprograms can
  invoke the elaborator's proof checker via `refine` and `add-thm!`
  ([`mm0-hs/mm1.md`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/mm0-hs/mm1.md#L598-L624),
  [`mm0-rs/src/elab/verify.rs`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/mm0-rs/src/elab/verify.rs#L11-L12)),
  while `infer-type` skips full checking and the standalone `mm0-c` verifier runs
  externally on the emitted `.mmb` binary proof file. **Because the process is proof-producing,
  it need not be trusted.**

This is the LCF discipline with the trust boundary drawn even more aggressively
than usual, plus a deliberate rejection of [Lean](lean4.md)'s monolith ("there is only one
program that can read `.lean` files… huge and full of bugs").

## Why disp should care

**Self-verification without hand-waving.** `examples/mm0.mm0` + `mm0.mm1` is a
complete formal specification of the MM0 format and its verification — input
strings, parser, proof checking — *written in MM0*. `verifier.mm0` states the
implementation-correctness theorem of an MM0 verifier as the project's main goal.
This is disp's §3 metacircular discipline and Q5 (self-verification without the
Löbian wall mattering), carried further than any dependently-typed system has.
Carneiro is explicit about the anchor: you get relative consistency, and MM0's
answer to keeping the anchor small is to make the checked artifact tiny and the
authoring layer untrusted.

**A hardware model in the same logic.** `x86.mm0`/`x86.mm1` formalize x86-64 (and
were corrected against the Intel SDM in July 2026), and **MMC** is a compiler
targeting that model (compare [CakeML + Pancake](cakeml-pancake.md) for a verified full-language compiler). This is disp's GOALS bullet — "deterministic models of the
base hardware encoded into the type system" — actually existing (disp now models
Wasm-0/1 in `lib/wasm/eval.disp`, while MM0 goes all the way to x86-64). `thinking-sand`
extends the ambition below the ISA: eight layers from field equations to
instruction set, with an explicit *axiom ledger* recording every claim that cannot
be a theorem.

**The differential-oracle pattern, socially.** Because the MM0 spec is small,
third parties wrote independent verifiers (`second_opinion` in Rust,
`trivial-rs`, `mm0kt` in Kotlin; compare [Blight](blight.md)'s independent re-checker). disp's §10 evaluator plurality is achieved here
by *specification minimalism* rather than by an in-repo harness.

## Scorecard

| Axis | MM0 | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ◐ 67% (deep embedding) | MM0 formalizes MM0 ([`examples/mm0.mm0`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/examples/mm0.mm0), [`examples/verifier.mm0`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/examples/verifier.mm0)) via deep embedding, and MM1 compile-time metaprograms invoke the elaborator's proof checker via `refine`/`add-thm!` ([`mm1.md`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/mm0-hs/mm1.md#L598-L624), [`verify.rs`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/mm0-rs/src/elab/verify.rs#L11-L12)), while `mm0-c` runs externally. No native intensionality. | 1 · ½(verifier stated in MM0) · ½(metaprograms) — MM1 metaprograms manipulate terms and invoke the elaborator's proof checker at compile time via `refine`/`add-thm!` ([`mm1.md`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/mm0-hs/mm1.md#L598-L624), [`verify.rs`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/mm0-rs/src/elab/verify.rs#L11-L12)); [`verifier.mm0`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/examples/verifier.mm0) states the verifier in MM0 while the standalone `mm0-c` verifier is C and external |
| G2 Specification | ◐ 35% (HOL subset) | Interpretable as a subset of HOL ([`mm0.md`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/mm0.md)) — deliberately *weaker* than dependent types. Expressiveness was traded away for verifier simplicity. Equality: Not addressed — MM0 is a proof format, not an optimizing calculus. No rewrite-licensing notion. | 0 · 1 · 0 — a HOL subset with explicit proof objects and a modest library; no dependent types, no resource types, equality not addressed |
| G3 Trust | ✅ 100% (tiny C verifier) | The strongest trusted-core story in existence: a C verifier ([`mm0-c/verifier.c`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/mm0-c/verifier.c)) small enough to formalize, with the whole authoring layer untrusted and proof-producing; MMC's verified compilation is the one licensed rewrite. | 1 · 1 · 1 — a C verifier small enough to formalize; MMB proof objects; MM1 untrusted; independent verifiers in Rust and Kotlin; MMC's verified compilation is the one licensed rewrite |
| G4 Execution | ◐ 50% (verified x86) | Checking is Metamath-fast (seconds for huge libraries). MMC compiles to verified x86 ([`examples/x86.mm0`](https://github.com/digama0/mm0/blob/0d414c0bfdaa/examples/x86.mm0), [`thinking-sand`](https://github.com/digama0/thinking-sand/blob/5a24f5ea179f/README.md)). But MM0 is not a general-purpose systems language you'd write applications in. | ½(not general) · 1 · 0 — MMC compiles to a formal [x86 model](https://github.com/digama0/mm0/blob/0d414c0bfdaa/examples/x86.mm0) with the correctness proved; not a general systems language; no cost model |
| G5 Search | ✗ 0% (none) | No synthesis. MM1 tactics are human-written metaprogramming. | 0 · 0 · 0 · 0 — MM1 tactics are human-written |

## What disp could steal

- **The "spec small enough that others reimplement it" strategy.** disp gets
  evaluator plurality by running multiple backends in-repo; MM0 gets it for free
  because the spec fits in a person's head. Now that `core/kernel.disp` is down
  to 471 LOC (proved sound in Lean 4 & Rocq 9), publishing it as a standalone
  spec could buy a second independent accepting checker.
- **The axiom ledger.** `thinking-sand`'s discipline — enumerate every claim that
  *cannot* be a theorem, classify it, price it — is exactly the honesty disp's
  FOUNDATIONS Part V is reaching for, as a maintained artifact rather than prose
  (compare [Verity](indie-ai-first-cluster.md)'s `TRUST_ASSUMPTIONS.md` and [Thermite](thermite.md)'s audit manifest).
- **Verbose-explicit proof format + untrusted elaborator.** disp's certificate
  story for the optimizer (§12) wants exactly this shape: clever untrusted
  producer, dumb fast checker.

## Where disp differs

MM0 bought its extraordinary kernel story by **giving up expressiveness**
(HOL-subset, not dependent types) and **giving up computation** (it is a proof
format; programs are not the objects being optimized). disp wants dependent types
*and* to run the programs *and* to optimize them. MM0 is the proof that the
minimal-kernel end of the design space works when you take nothing else with you.

The other difference is the target: MM0's endgame is *trust* (a verified verifier
on verified hardware). disp's endgame is *automation* (synthesize the program).
MM0 has no G5 at all and doesn't want one.

## Verdict

**The reference implementation of disp's G3, and the only project that has taken
G4's "hardware model in the logic" seriously.** Carneiro is also the single most
credible individual in this entire survey. Read `mm0.md` and the `verifier.mm0`
goal theorem before making any further decisions about disp's kernel/certificate
boundary.

**Distance from disp's goals: far on G2/G5 and on equality, ahead of disp on G3 and on
hardware modeling.**
