# Agda + Cubical Agda

**Repo:** https://github.com/agda/agda (2,905★, pushed 2026-08-03) · [agda/cubical](https://github.com/agda/cubical) (cubical library)
**Verified:** 2026-08-03 (citations verified 2026-12-03 at commits `b2174cf23a05` agda, `70f296ea47db` cubical)
**Relevance:** the mature reference implementation of cubical path types (which
disp now ships as a Ring-2 plugin in `lib/ext/cubical.disp` alongside observational
`Path` in `lib/kernel/formers/path.disp`) and of *reflection done via quotation in a
dependently-typed language*.

## Why disp should care: two mechanisms

### 1. Cubical type theory = the heavyweight answer to equality

FOUNDATIONS §7 lists three responses to the intensional-equality problem, and
[Cubical Agda](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/language/cubical.lagda.rst)
(CCHM 2016, Cubical Agda JFP 2021; library in [`agda/cubical`](https://github.com/agda/cubical/blob/70f296ea47dbe6bcce16706dd0f8c253907e45c4/README.md)) is the one that *fully computes*:
computational univalence, higher inductive types, function extensionality as a
theorem rather than an axiom. If two implementations are equivalent, univalence
lets you transport everything proved about one to the other — which is exactly the
"replace a program with a differently-written but behaviorally-identical one"
capability disp's optimizer needs. (See also [Narya](narya.md) for the interval-free
observational pole, and [Blight](blight.md) for cubical + QTT in one kernel.)

disp's own note is the correct one: cubical is **heavyweight** — interval
variables and Kan operations carry real performance cost. For a system whose
central selling point is O(1) conversion via hash-consed structural identity,
adopting cubical wholesale would eat the main advantage. disp answered this by
keeping observational `Path` in `lib/kernel/formers/path.disp` and building
Cartesian cubical `Path` (`Glue`, `Kan.{coe,hcom}`, and the `S1` HIT) as an
opt-in Ring-2 plugin in `lib/ext/cubical.disp` over `lib/kernel/plugin_api.disp`,
both passing the shared `lib/hott/spec.disp` law suite with computable transport
while non-cubical code never touches interval machinery.

### 2. Agda's reflection = what G1 looks like without an intensional substrate

Agda has a full [reflection API](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/language/reflection.lagda.rst)
([`Agda.Builtin.Reflection`](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/src/data/lib/prim/Agda/Builtin/Reflection.agda)):
`quoteTerm`, `unquote`, `Term`/`Name` as inspectable data, and macros in the `TC`
monad that invoke Agda's Haskell typechecker (`inferType`, `checkType`, `unify`)
at compile time. This is the mainstream way to get programs-as-data —
and it is precisely the **quotation-based** approach disp's substrate avoids (as do
[Lean 4](lean4.md) and [Idris 2](idris2-qtt.md)).

The comparison is instructive. In Agda, to inspect a program you *quote* it,
obtaining a different object (a `Term`) that represents it; you then work in a
monad, and unquoting is a separate, partial operation. In disp, `shape_of` applies
directly to any program because programs *are* trees:

```disp
let shape_of := t(t("leaf", {_u} => "stem"), {_u, _v} => "fork")
test shape_of(t(t, t)) = "fork"
```

No quote, no monad, no representation layer. That is the concrete payoff of Jay's
tree calculus, and Agda is the cleanest system to measure it against — because
Agda's reflection is genuinely good, and it *still* requires the quotation dance.

The cost disp pays for this, which Agda does not: intensionality **breaks
parametricity and extensionality** (FOUNDATIONS §1: "simultaneously its selling
point and a soundness hazard"). Agda keeps both. disp's evaluator-map kernel
(`lib/kernel/`) must actively *police* reflection — rejecting shape inspection on
opaque abstract or cubical values
(`test accepts(Pi(Universe(0), {A} => Fn(A, A)), {A, x} => if (is_fork(A)) { x } else { t }) = false`)
— to recover what Agda gets for free.

For execution, Agda ships [GHC and JS compiler backends](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/tools/compilers.lagda.rst)
with a [Foreign Function Interface](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/language/foreign-function-interface.lagda.rst)
(`FOREIGN` / `COMPILE GHC` / `COMPILE JS` pragmas) that calls host code returning
outputs only and lets `COMPILE` pragmas swap definitions for unchecked Haskell.

## Scorecard

| Axis | Agda/Cubical | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ◐ 50% (quotation) | Full [reflection API](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/language/reflection.lagda.rst) (`quoteTerm`/`unquote` and `TC` monad in [`Agda.Builtin.Reflection`](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/src/data/lib/prim/Agda/Builtin/Reflection.agda)), quotation-based, reaching the Haskell checker from compile-time macros. | 1 · 0 · ½(metaprograms) — `quoteTerm`/`unquote` ([`Agda.Builtin.Reflection`](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/src/data/lib/prim/Agda/Builtin/Reflection.agda)); the checker is Haskell, reachable through the TC monad |
| G2 Specification | ✅ 100% (HoTT) | Full dependent types + HITs + univalence ([Cubical Agda](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/language/cubical.lagda.rst), [`agda/cubical`](https://github.com/agda/cubical/blob/70f296ea47dbe6bcce16706dd0f8c253907e45c4/README.md)). Equality: Cubical: computational univalence. | 1 · 1 · 1 — dependent types, HITs, univalence with the standard and cubical libraries; cubical equality computes |
| G3 Trust | ✗ 20% (big checker) | No LCF kernel; the typechecker is the TCB and it is large. Weaker than disp's design here. [`COMPILE` pragmas](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/language/foreign-function-interface.lagda.rst) swap in unchecked Haskell. | 0 · ½(large checker) · 0 — the large typechecker is the TCB; proof terms exist, nothing smaller re-checks them; `COMPILE` pragmas swap a definition for unchecked Haskell |
| G4 Execution | ✗ 15% (GHC/JS) | [GHC/JS backends](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/tools/compilers.lagda.rst) with [`FOREIGN` FFI](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/language/foreign-function-interface.lagda.rst) returning outputs only, research-grade. No systems performance, no cost model. | 0 · 0 · ½(FFI) — research-grade [GHC/JS backends](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/tools/compilers.lagda.rst) with [`FOREIGN` FFI](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/language/foreign-function-interface.lagda.rst) |
| G5 Search | ✗ 0% (none) | [`auto`](https://github.com/agda/agda/blob/b2174cf23a0525d2bf17f45e51c5b7d6f03063d3/doc/user-manual/tools/auto.rst)/agda-mode search is trivial. No synthesis. | 0 · 0 · 0 · 0 — `auto` is trivial |

## What disp could steal

- **Cubical Agda's performance war stories.** Now that disp ships opt-in Cartesian
  cubical paths as a Ring-2 plugin (`lib/ext/cubical.disp` over
  `lib/kernel/plugin_api.disp`), Agda's years of documented experience about *where*
  cubical costs bite (transport in large records, `hcomp` blowup) are direct
  reconnaissance for scaling disp's cubical library without losing checker speed.
- **Library-scale cubical conventions.** `agda/cubical` has settled idioms for
  higher inductive types, equivalences, and structure identity principles that disp's
  `lib/hott/spec.disp` can draw on as its proof library grows beyond `S1`.
- **The `TC` monad's design** as a cautionary contrast — a reminder of what disp
  is buying by not needing it.

## Where disp differs

Agda is the "do the type theory properly, ignore performance" pole. disp is
attempting a type theory *good enough* on a substrate chosen for speed and
self-application. Agda has a far larger cubical library; disp's bet is that
O(1) conversion plus native reflection plus a small kernel (`lib/kernel/`) and
a certified Wasm/Cranelift flywheel buys automation that Agda's expressiveness cannot.

## Verdict

**The mature-library benchmark for disp's cubical plugin (`lib/ext/cubical.disp`)
and the fairest benchmark for what native intensionality actually saves over
quotation-based reflection.**

**Distance from disp's goals: ahead on G2 (equality included), absent on G4/G5, opposite approach
on G1.**
