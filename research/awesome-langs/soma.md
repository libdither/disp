# Soma — Gabriel Minatel (solo)

**Repo:** https://github.com/gmntl/soma (formerly `SrGaabriel/soma`; 73★, 563 files, pushed 2026-06-03)
**Written in:** Lean 4 (compiler) + Rust (runtime/svm) + LLVM backend (note: later commits on default branch `pavana` moved the compiler to Haskell)
**Verified:** 2026-06-03 (citations verified 2026-12-03 at commit `2883df25496b`)
**Clone inspected:** yes — [README](https://github.com/gmntl/soma/blob/2883df25496b/README.md), [`compiler/`](https://github.com/gmntl/soma/tree/2883df25496b/compiler), `runtime/`, `backend/`

## What it is

A dependently-typed, pure functional language that **compiles to native code via
LLVM**, using **interaction nets as a compilation model** to get deterministic,
GC-free memory management with no annotations, no reference counting, and no
`free` calls. Quantities (`0`/`1`/`ω`) from **Quantitative Type Theory** appear in
binders; the compiler uses them to place duplication and erasure operations.

Feature list: dependent types, row polymorphism, type classes, first-class linear
types, open variants, and `@[extern]` C FFI / `ffi.*` pointer intrinsics on the
LLVM compiler branch ([`base/src/ffi.soma`](https://github.com/gmntl/soma/blob/b8be70dfbdb6/base/src/ffi.soma#L46-L56)).
Compare [Idris 2 / QTT](idris2-qtt.md), [Blight](blight.md), and [Vine / Ivy / IVM](vine.md).

## Why disp should care: same three ingredients, opposite bet

Soma combines *dependent types + QTT grading + interaction nets + native codegen* —
which is, ingredient for ingredient, disp's G2 + G4 + §9 + §11. It is the closest
technical cousin in this entire survey. And it makes the opposite call on the
central question:

> **Soma is not Lévy-optimal.** It does not share the reduction of duplicated
> redexes the way HVM does. The bet is that native code with good cache behavior
> wins over graph rewriting for most programs and that QTT eliminates most of the
> cases where sharing would help anyway.

disp made the *other* opposite call (drop hash-consing to keep cost attributable),
and HVM4 made the third (keep optimal sharing, lose attribution). Three projects,
three different points on the same tradeoff, and **disp has measured its own**:
dropping memoization inflates work heavily (600× raw speed loss; the 4,000–67,000× on record has no benchmark in the repo).

[Bend 2](bend2.md) (Taelin's own product, September 2026) then made Soma's call — native code,
unique ownership, no optimal sharing — and dropped its cost counter with it, leaving
[HVM4](hvm4.md) dormant. Two of the three points are now occupied by
people who tried the third first.

Soma's tiering is the pragmatic engineering answer disp doesn't currently have:

- **Flat types** (ints, bools, floats, all-flat structs): duplication is a register
  copy, erasure is a no-op — *zero overhead, same as C*.
- **Heap types** (closures, tagged unions, recursive data): duplication creates a
  SUP node deferring the copy; if only one side is ever accessed, SUP and ERA
  **annihilate and no copy happens**.

So "defensive duplication costs nothing when only one branch executes" — the
interaction-net machinery is used as a *compile-time memory-management discipline*
that lowers to ordinary native code, rather than as a runtime graph-rewriting
engine. That is a genuinely different way to cash in the same theory.

## Scorecard

| Axis | Soma | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✗ 0% (none) | No programs-as-data; conventional [compiler pipeline](https://github.com/gmntl/soma/tree/2883df25496b/compiler). | 0 · 0 · 0 — conventional [compiler pipeline](https://github.com/gmntl/soma/tree/2883df25496b/compiler) in Lean and Rust |
| G2 Specification | ◐ 45% (dependent+QTT) | Dependent types + QTT + row polymorphism ([README](https://github.com/gmntl/soma/blob/2883df25496b/README.md)). Real, though not a proof assistant. Equality: Not addressed. | 1 · 0 · 0 — dependent types + QTT + rows, not a proof assistant; quantities are a usage grade; equality not addressed |
| G3 Trust | ✗ 0% (trusted compiler) | No LCF kernel; trust the compiler. | 0 · 0 · 0 — trust the compiler |
| G4 Execution | ◐ 55% (LLVM native) | LLVM native, GC-free, flat types at C cost ([README](https://github.com/gmntl/soma/blob/2883df25496b/README.md)), plus `@[extern]` C FFI and `ffi.*` intrinsics ([`base/src/ffi.soma`](https://github.com/gmntl/soma/blob/b8be70dfbdb6/base/src/ffi.soma#L46-L56)) returning outputs only. Best G4 among the dependently-typed indies. | 1 · 0 · ½(FFI) — LLVM native, GC-free flat types at C cost; LLVM trusted; `@[extern]` C FFI and `ffi.*` pointer intrinsics ([`base/src/ffi.soma`](https://github.com/gmntl/soma/blob/b8be70dfbdb6/base/src/ffi.soma#L46-L56)) return outputs only, no cost model |
| G5 Search | ✗ 0% (none) | None. | 0 · 0 · 0 · 0 — none |

## What disp could steal

- **The flat/heap tiering.** disp's ic-net pays the no-memo tax uniformly. Soma's
  observation — that most values are flat and duplication of flats is *free* — is a
  cheap way to recover a large constant factor without touching the sharing
  semantics for the cases that matter. disp's no-memo work inflation is
  exactly the kind of number a tier split attacks.
- **SUP/ERA annihilation as the memory story.** disp currently frames interaction
  nets as the *search* substrate (superposition = candidate exploration). Soma
  shows the same nodes doing *memory management*. If disp's nets serve both roles,
  the cost model gets a second consumer, which strengthens §9.
- **QTT quantities in binders as the grading carrier.** disp now prototypes
  `UsagePi`, sensitivity, stateful effects, and cost formers as Ring-2 plugins in
  `lib/ext/resources.disp`; Soma lowers the usage axis directly into a native LLVM
  backend — the closest working precedent for turning usage grades into zero-cost codegen.

## Where disp differs

Soma is a *language*, not a *system that optimizes itself*. It has no reflection,
no kernel, no equality theory, no synthesis. Its dependent types serve program
correctness in the ordinary way; nothing turns a type into a search objective.

And its central bet — "native code beats graph rewriting" — is a bet **against**
the substrate disp is building the optimizer on. If Soma is right for general
programs, disp's ic-net only pays off *for search*, which sharpens rather than
weakens disp's Q2: the nets must earn their keep by making superposition
affordable, not by being a good way to run ordinary code.

## Verdict

**The technical cousin: same four ingredients, assembled for speed instead of
search.** Small and young, but a real compiler with a real backend by a competent
solo developer. The flat/heap tiering is the single most directly stealable idea
in this directory.

**Distance from disp's goals: shares G2 and beats disp on G4; nothing on G1, G3,
equality, G5.**
