# Mojo (Modular, now Qualcomm)

**Repo:** https://github.com/modular/modular (30,255★, ~875 MB monorepo, latest MAX release `max/v26.7.0` on 2026-10-22, dev head Mojo `1.3.0.dev` / MAX `26.8.0.dev`, pushed 2026-12-03)
**Written in:** C++ (KGEN/Mojo MLIR compiler under `Mojo/lib/`) + Mojo (stdlib, GPU kernels) + Python (tooling)
**Verified:** 2026-12-03 (commit `1703828df72b`)
**Clone inspected:** no; inspected via the GitHub API: `Mojo/lib/` layout (reorganized from `KGEN/lib/`), `std/reflection` sources, `roadmap.mdx`, release changelogs

## What it is

Chris Lattner's Python-syntax systems language on MLIR, targeting CPUs, GPUs, and
AI accelerators from one source language. Three weeks in August 2026 changed its
status: Qualcomm's acquisition of Modular closed (July 29, with a stated
commitment to continue Mojo and MAX), Mojo 1.0 shipped with source-stability
guarantees (August 11), and the full compiler and toolchain went open source
under Apache 2.0 with LLVM exceptions (August 18, with docs split out to
mojolang.org). Since then, 7,300+ commits landed through `max/v26.7.0` and
Mojo `1.3.0.dev`, moving most GPU programming APIs out of `std` into `max`
(`max/v26.5.0`) and reorganizing compiler sources under `Mojo/lib/`
(`MojoParser`, `Elaborator`, `Interpreter`, five MLIR dialects, and LLVM lowering,
all C++). Compare [Vx](vx.md) for a systems language putting hardware memory
topology and Z3 contracts into the type system.

The 1.0 feature set: a parameter system with `comptime if`/`for`, traits with
compositions and default methods, `where` clauses, parametric raises, Rust-style
ownership, explicitly-destroyed linear types, GPU programming abstractions, C/C++
FFI ([`std/ffi`](https://github.com/modular/modular/tree/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/stdlib/std/ffi)), and a
compile-time [`std/reflection`](https://github.com/modular/modular/blob/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/stdlib/std/reflection/reflect.mojo) module (`reflect[T].field_names()`, function name
introspection). Hundreds of thousands of lines of production GPU kernels are
written in it (the MAX kernel library, in the same repo).

## Why disp should care

**1. The staging half of G1, shipped at industrial scale.** Compile-time and
runtime Mojo are the same language: the compiler embeds an interpreter
([`Mojo/lib/Interpreter/`](https://github.com/modular/modular/tree/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/lib/Interpreter), originally `KGEN/lib/Interpreter/`) that evaluates ordinary Mojo during elaboration, types
are first-class compile-time values, and there is no quotation layer. This is the
nearest any mainstream-audience language comes to disp's position that the
metaprogram should be a program in the language. The boundary is just as
informative: programs never become data (there is no way to inspect a function
body), and the checker itself is C++, so the reflective loop disp needs for G5
cannot close here.

**2. Where "dependent types" land when you refuse propositions.** Types indexed
by compile-time values (`SIMD[dtype, width]`), `where` clauses, conditional
conformance, and `comptime assert` for instantiation-time predicate checks. The
roadmap checks off "predictable dependent types" and means exactly this much:
dependence on values the compile-time interpreter can fully evaluate, nothing
over runtime values, no proof objects anywhere. One real fragment of "types as
library code" exists (`Int`, `SIMD`, and friends are stdlib structs wrapping MLIR
primitives), though the checker is compiler-internal. This is useful calibration:
the ceiling of spec power an industrial audience will absorb.

**3. The autotune retreat.** Mojo launched with `autotune()` and `search()` as
language primitives: fork a function over a parameter space, benchmark, keep the
winner. v0.7.0 (January 2024) removed them for a redesign that never returned;
production autotuning today is offline benchmark-sweep scripts over kernel
parameter grids ([`max/kernels/benchmarks/autotune/`](https://github.com/modular/modular/tree/1703828df72bd26c507a15df149ad05dbb07df48/max/kernels/benchmarks/autotune)), cost-only, correctness
assumed. A well-funded team tried cost-in-the-loop search inside the language and
moved it out to tooling. disp's G5 differs on exactly the dimension Mojo dropped:
a checker multiplying the cost score.

## Scorecard

| Axis | Mojo | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✗ 17% (staging) | Same language at compile time ([`Mojo/lib/Interpreter/`](https://github.com/modular/modular/tree/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/lib/Interpreter)), no quotation layer; [`std/reflection`](https://github.com/modular/modular/blob/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/stdlib/std/reflection/reflect.mojo) reads type structure. Terms are never data; the checker is C++. | ½(types only) · 0 · 0 — [`reflect[T]`](https://github.com/modular/modular/blob/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/stdlib/std/reflection/reflect.mojo) reads type structure only; the checker is C++ |
| G2 Specification | ✗ 22% (comptime values) | Compile-time-value indexing, `where` clauses, conditional conformance, linear types. No propositions, no proofs, no runtime-value dependency. Equality: MLIR rewrites are unverified compiler transforms; no semantic licensing, no certificates. | ½(comptime values) · 0 · 0 — types indexed by compile-time values only; no propositions, no proofs, no equality |
| G3 Trust | ✗ 0% (MLIR stack) | Trust is the whole MLIR/LLVM C++ stack ([`Mojo/lib/`](https://github.com/modular/modular/tree/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/lib)). Now visible, never small; its rewrites are asserted transforms. | 0 · 0 · 0 — the whole MLIR/LLVM C++ stack; MLIR rewrites are asserted compiler transforms, unverified |
| G4 Execution | ◐ 55% (MLIR codegen) | The strongest hardware story in this survey: MLIR codegen for CPU/GPU/accelerators, vendor-class kernels, zero-cost flat structs, plus C/C++ FFI via [`std/ffi`](https://github.com/modular/modular/tree/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/stdlib/std/ffi) returning outputs only. | 1 · 0 · ½(FFI) — MLIR codegen for CPU/GPU/accelerators with [`std/ffi`](https://github.com/modular/modular/tree/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/stdlib/std/ffi) |
| G5 Search | ◐ 35% (param sweeps) | Offline benchmark sweeps over kernel parameter grids ([`max/kernels/benchmarks/autotune/`](https://github.com/modular/modular/tree/1703828df72bd26c507a15df149ad05dbb07df48/max/kernels/benchmarks/autotune)), cost only, no checker in the loop; the in-language `autotune` was removed in v0.7.0. | ½(sweeps) · ½(cost only) · 0 · 0 — offline parameter sweeps, cost only, correctness assumed |

## What disp could steal

- **The comptime interpreter as readable engineering.** [`Mojo/lib/Interpreter/`](https://github.com/modular/modular/tree/1703828df72bd26c507a15df149ad05dbb07df48/Mojo/lib/Interpreter)
  (formerly `KGEN/lib/Interpreter/`) is an industrial implementation of the job
  disp's elaborator does when it reduces during checking: evaluate the object
  language at elaboration time, fail compilation when a value will not resolve to
  a constant.
- **The reflection API surface.** `reflect[T]` in the prelude with `.name()`,
  `.field_count()`, `.field_names()`, and `comptime assert` building good error
  messages from it (their `constrained.mojo` does exactly this). A model for the
  friendly face disp's programs-as-data could expose, minimal enough that stdlib
  authors actually use it.
- **The autotune retreat as G5 calibration.** Measured-cost search lasted under a
  year as a language primitive before moving to offline tooling. disp's design
  (external optimizer, checker in the loop) is consistent with that lesson: the
  search loop wants to live outside the core language.
- **Linear types with a mainstream audience.** Explicitly-destroyed types landed
  in 1.0, precedent that usage discipline of the kind disp grades with QTT-style
  ledgers is sellable outside proof-assistant circles.

## Where disp differs

Verification is structurally out of scope: no propositions, no proofs, no
kernel, no equality story, and the trusted base is the entire MLIR/LLVM C++
stack. Mojo is the performance substrate of the two-layer world with no proof
layer yet built on top; if one appears it will be another [Rust-cluster](rust-verification-cluster.md)-shaped
system, with the optimizer living outside the language it optimizes. Nothing
here competes with disp's G1+G5 claim. The competition is for the audience:
people who want one language for hosts and accelerators in the AI era.

## Verdict

**The industrial proof that one-language-at-every-stage sells, and the
competition for the AI-hardware audience.** Mojo shows what G1+G4 look like with
the other four axes dropped: it stages without reflection, indexes types without
propositions, and rewrites without licenses. Now that the compiler is readable,
the comptime interpreter is the part worth an afternoon.

**Distance from disp's goals: minimal on G4 and the staging half of G1; maximal
on G3, equality, and G5.**
