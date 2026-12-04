# ATS3 / Xanadu — Hongwei Xi (Boston University)

**Repo:** https://github.com/githwxi/ATS-Xanadu (254★, 7,309 commits, 2,172 files, pushed 2026-08-03 — committing today) · [ATS-Postiats (ATS2)](https://github.com/githwxi/ATS-Postiats)
**Contributors:** 9 listed, but effectively a one-person effort spanning 25 years.
**Site:** https://www.cs.bu.edu/~hwxi/atslangweb/ · First successful ATS3 bootstrap: 2025-03-29.
**Verified:** 2026-08-03 (citations verified 2026-12-03 at commits `441e38379424` ATS-Xanadu, `d073977002be` ATS-Postiats)

## What it is

ATS is the longest-running serious attempt at exactly disp's G2 + G4 combination:
**dependent types + linear types at C-level performance** ([ATS2 book: dependent types](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_DEPTYPES)).
ATS2 compiles to C with direct [C interoperability / FFI](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_CINTERACT) (`ext#`, inline `%{ ... %}` C blocks),
runs with no runtime overhead, and has been used for embedded and kernel-adjacent
work; its [explicit theorem-proving sublanguage](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_THMPRVING)
(`dataprop`, `prfun`, linear views — checked by the typechecker and erased before C
codegen) supports proving memory-safety and functional-correctness properties of
low-level pointer code.

[**ATS3/Xanadu**](https://github.com/githwxi/ATS-Xanadu/blob/441e38379424e136f0febc5ed09c59bc2302573d/README.md) is a ground-up redesign implemented in ATS itself
([`srcgen1/`](https://github.com/githwxi/ATS-Xanadu/tree/441e38379424e136f0febc5ed09c59bc2302573d/srcgen1),
[`srcgen2/`](https://github.com/githwxi/ATS-Xanadu/tree/441e38379424e136f0febc5ed09c59bc2302573d/srcgen2)) whose stated purpose is fixing the reason
ATS never spread: *"ML-like type-checking first, dependent type-checking second."*
ATS2's notorious learning curve came from making programmers satisfy the dependent
layer immediately; ATS3 stages it.

## Why disp should care

**1. It is the closest thing to disp's G2+G4 intersection that actually exists and
runs.** Not [F*](fstar-lowstar-pulse.md) (which extracts to C through KaRaMeL), not [Verus](verus.md) (which is Rust +
SMT, no dependent types) — ATS is *natively* a dependently-typed language whose
compilation model is C with no GC and no runtime (compare [Soma](soma.md) and [Idris 2](idris2-qtt.md)). If disp's claim is "dependent
specs over C-speed code," ATS got there first, decades ago.

**2. Its failure mode is the most important cautionary tale in this directory.**
ATS is technically successful and socially unsuccessful. It has no ecosystem, tiny
adoption, and documentation that people bounce off. The lesson FOUNDATIONS §6
already states — dependent types win only in *bounded, high-assurance domains* —
is embodied here: ATS made everyday systems programming possible with dependent
types, and almost nobody came. The blocker was never capability; it was ergonomics
and the proof burden.

For disp this is a direct warning about G2. disp's answer (types are predicates,
checking is running, the type system is library code) is genuinely more ergonomic
in principle. But ATS3 is the reminder that "more ergonomic in principle" is what
every dependently-typed systems language has claimed, and the field's verdict is
40 years of niche use.

**3. Xanadu's staging insight is directly applicable.** "ML-like checking first,
dependent second" is a usable strategy for disp: most code should typecheck with
cheap structural checks, and the expensive evaluator-map / proof machinery should
engage only where the programmer actually states a strong property. disp's
`raw { ... }` blocks and `lib/kernel/` checking already draw a sharp line between
unchecked raw trees and kernel-verified annotations — Xanadu suggests
making that line a deliberate *user-facing staging* rather than an implementation
detail.

## Scorecard

| Axis | ATS3 | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ◐ 33% (none) | No programs-as-data; the [compiler](https://github.com/githwxi/ATS-Xanadu/tree/441e38379424e136f0febc5ed09c59bc2302573d/srcgen2) is self-hosted in ATS. | 0 · 1 · 0 — no programs-as-data; the [compiler](https://github.com/githwxi/ATS-Xanadu/tree/441e38379424e136f0febc5ed09c59bc2302573d/srcgen2) is written in ATS |
| G2 Specification | ✅ 80% (dependent+linear) | [Dependent](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_DEPTYPES) + linear types with an [explicit proof language](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_THMPRVING) (`dataprop`/`prfun`, erased before codegen) and a 25-year library ([`prelude/`](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/prelude)), natively, for low-level code. Equality: Not addressed as a rewrite-licensing problem. | 1 · 1 · 0 — [dependent](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_DEPTYPES) + linear types with an [explicit proof language](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_THMPRVING) and a 25-year library; equality not addressed |
| G3 Trust | ✗ 20% (trusted checker) | No LCF kernel; the compiler's typechecker checks [explicit proof terms](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_THMPRVING) and is the TCB. | 0 · ½(large checker) · 0 — the typechecker is the TCB; [explicit proof terms](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_THMPRVING) exist |
| G4 Execution | ◐ 55% (to C) | Compiles to C with direct [C FFI](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_CINTERACT), no GC, no runtime. Genuine systems performance with dependent types — rare. | 1 · 0 · ½(FFI) — to C with [direct C FFI](https://github.com/githwxi/ATS-Postiats/tree/d073977002bec8adf3ae1e86cc60eed00a973386/doc/BOOK/INT2PROGINATS/CHAP_CINTERACT), no GC, no runtime; the C compiler trusted |
| G5 Search | ✗ 0% (none) | None. | 0 · 0 · 0 · 0 — none |

## What disp could steal

- **Staged checking (cheap first, dependent second)** as an explicit user-facing
  mode, and as an engineering lever for iteration speed when `lib/kernel/` checks
  grow deep — the same class of problem ATS3 was rebuilt to solve.
- **25 years of accumulated evidence about which dependent-type ergonomics
  actually deter users.** Xi has written extensively about why ATS2 was too hard;
  that is free user research for anyone building in this space.

## Where disp differs

ATS is a language for *humans* to write verified systems code in. disp is a
substrate for a *machine* to synthesize it. That difference reframes ATS's
ergonomic failure: if the primary author of disp programs is an optimizer, the
learning-curve problem that killed ATS's adoption matters far less — which is
arguably disp's strongest reply to the "dependent types never went mainstream"
objection.

Conversely, ATS has none of G1/G3/G5, no equality story, and no ambition toward them.

## Verdict

**The 25-year prior attempt at disp's G2+G4, still actively maintained by its
author, and the field's best evidence about why that combination alone is not
enough.** Worth reading precisely because it shows what disp would be if it
stopped after the foundation and never built the optimizer.

**Distance from disp's goals: shares G2+G4, absent on everything that makes disp
disp.**

Footnote, same square at the opposite corner: **Wuffs** (Google, ~4,800★) is
G2+G4 at 5% of the ambition and 100% of the delivery — programmer-stated facts
proved at compile time (bounds/overflow safety only, not functional
correctness), transpiled to C with zero runtime cost, deployed in production
parsers. Where ATS shows depth without adoption, Wuffs shows shallowness that
shipped.
