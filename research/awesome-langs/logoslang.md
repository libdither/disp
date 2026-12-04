# LogosLang — Thobias Knudsen (solo)

**Repo:** https://github.com/ThobiasKnudsen/LogosLang (9★, 120 files, created 2026-06-17, pushed 2026-07-26)
**Site:** https://logoslang.dev · **Clone inspected:** yes — [`README.md`](https://github.com/ThobiasKnudsen/LogosLang/blob/6fc6e8098016/README.md), [`DESIGN.md`](https://github.com/ThobiasKnudsen/LogosLang/blob/6fc6e8098016/DESIGN.md), [`language_sketch.logos`](https://github.com/ThobiasKnudsen/LogosLang/blob/6fc6e8098016/language_sketch.logos), [`seed/`](https://github.com/ThobiasKnudsen/LogosLang/tree/6fc6e8098016/seed)
**Verified:** 2026-07-26 (commit `6fc6e8098016`, citations verified 2026-12-03)

## What it is

> *"A self-hosting systems language where the compiler, types, proofs, and syntax
> all live in one structure the language can read and rewrite."*

That single sentence is the closest anyone in the indie tier comes to disp's
thesis. The structure is called the **Logic Graph**: source parses into it, the
interpreter walks it, and — per the design — the language can inspect and rewrite
it, with the borrow checker, proof layer, rewriting engine, and standard library
all specified as things that live *in* the graph rather than in the compiler.

## Honest status

The README is unusually forthright: this is "the bootstrap seed," and the
**borrow checker, proof layer, rewriting engine, and standard library are
specified and not yet built.** What ships today is a parser, a Logic Graph
interpreter, and `.compile()` — an explicit, source-directed call that lowers a
function to machine code via **Cranelift**.

So: G1 partially real (the graph is walkable and reflectable), G2 and equality are
design documents, G4 is measured and real.

## The performance table (measured, one core, Ryzen 7 5800U, July 2026)

| Runner | ns/iter | vs C |
|---|---|---|
| C, `gcc -O2` (auto-vectorized) | 0.47 | 1.0× |
| Rust, `rustc -O` (scalar) | 0.95 | 2.0× |
| **Logos, after `.compile()`** | **1.4** | **3.0×** |
| **Logos, interpreted** | **140** | **~300×** |
| Python 3.13 | ~170 | ~360× |

This is a genuinely useful data point for disp, because it measures the exact
tradeoff disp lives on: **a fully reflectable graph walk costs ~300× native**, and
a JIT call to Cranelift recovers to within 3× of vectorized C. disp's interpreted
tree-walking is in the same architectural class; disp now uses Cranelift JIT and
V8 `.wasm` (`evaluators/wasm-eval/`) for certified Wasm-0/1 routines while general
disp code still runs interpreted.

The author's framing is also the right one: *"interpreted Logos sits in CPython's
class while staying a graph walk over fully reflectable structure, and one
`.compile()` call puts the same function within about 1.5× of Rust's scalar code."*
Reflection is affordable **if you can drop out of it on demand**.

## Scorecard

| Axis | LogosLang | Note | Clauses |
|---|---|---|---|
| G1 Substrate | ✗ 17% (logic graph) | The Logic Graph ([`DESIGN.md`](https://github.com/ThobiasKnudsen/LogosLang/blob/6fc6e8098016/DESIGN.md), [`seed/`](https://github.com/ThobiasKnudsen/LogosLang/tree/6fc6e8098016/seed)) is the design's centerpiece and is walkable today; self-rewriting is specified, not built. | ½(walk only) · 0 · 0 — the Logic Graph ([`DESIGN.md`](https://github.com/ThobiasKnudsen/LogosLang/blob/6fc6e8098016/DESIGN.md)) is walkable today; self-rewriting and the proof layer are unbuilt |
| G2 Specification | ✗ 0% (designed) | A "proof layer" is specified ([`DESIGN.md`](https://github.com/ThobiasKnudsen/LogosLang/blob/6fc6e8098016/DESIGN.md)). No type theory exists yet. Equality: The "rewriting engine" is named but unspecified. | 0 · 0 · 0 — the proof layer and the rewriting engine are design documents |
| G3 Trust | ✗ 0% (none) | No kernel discipline described; `.compile()` lowers a function without licensing a replacement. | 0 · 0 · 0 — no kernel discipline described; `.compile()` lowers a function without licensing a replacement |
| G4 Execution | ◐ 55% (Cranelift JIT) | Cranelift JIT, measured, 3× vectorized C ([`README.md`](https://github.com/ThobiasKnudsen/LogosLang/blob/6fc6e8098016/README.md)). Ships binaries for three platforms. | 1 · 0 · ½(JIT call) — Cranelift JIT within 3× of vectorized C ([`README.md`](https://github.com/ThobiasKnudsen/LogosLang/blob/6fc6e8098016/README.md)) |
| G5 Search | ✗ 0% (none) | None. | 0 · 0 · 0 · 0 — none |

## What disp could steal

- **Source-directed `.compile()` as the reflection escape hatch.** disp now JITs
  certified Wasm-0/1 fragments via Cranelift (`evaluators/wasm-eval/`), while
  general disp functions still run interpreted. Logos makes compilation an
  *explicit act in the source* ("compilation is directed in source, never by
  compiler flags"), which is a clean ergonomic model for opting general functions
  into native compilation on demand (compare [Vow](vow.md) and the [indie AI-first cluster](indie-ai-first-cluster.md)).
- **Publishing a measured comparison table.** disp has `perf_logs/` and benchmarks
  but no public "here is what reflection costs and what we recover" statement.
  Logos's table is a model for how to make Q6 legible.

## Where disp differs

disp has actually built the parts LogosLang has only specified: a dependent type
system (`lib/kernel/`), observational and cubical `Path` equality
(`lib/kernel/formers/path.disp`, `lib/ext/cubical.disp`), a formal Wasm-0/1 target
model (`lib/wasm/eval.disp`), and a Cranelift JIT + flywheel optimizer for that
fragment. LogosLang lets arbitrary functions opt into Cranelift via `.compile()`
without proofs, whereas disp currently restricts its Cranelift JIT to Wasm-0/1
routines gated by kernel checks.

The honest comparison is that LogosLang is at the stage disp was several years ago,
with a better performance escape hatch and a much weaker foundation. Its trademark
policy and one-way-door release discipline suggest a builder thinking about
longevity, but the proof layer being entirely unbuilt means the hard parts are all
ahead of it.

## Verdict

**The nearest indie statement of disp's thesis — reflective structure the language
can rewrite, at systems speed — with the foundation still missing and the
performance escape hatch already working.** Worth watching, and worth stealing the
`.compile()` idea from immediately.

**Distance from disp's goals: same ambition on G1+G4, nothing yet on G2, G3, G5.**
