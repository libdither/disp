# Disp

[![Playground](https://img.shields.io/badge/playground-disp--lang.net-2e8f83)](https://disp-lang.net/playground/)
[![Tests](https://github.com/libdither/disp/actions/workflows/test.yml/badge.svg)](https://github.com/libdither/disp/actions/workflows/test.yml)
[![Verified Core](https://github.com/libdither/disp/actions/workflows/core.yml/badge.svg)](https://github.com/libdither/disp/actions/workflows/core.yml)
[![License: Unlicense](https://img.shields.io/badge/license-Unlicense-7f927f)](LICENSE)

Disp is a self-hosted, dependently-typed programming language built on Barry Jay's [tree calculus](https://github.com/barry-jay-personal/tree-calculus) — a computation model where every value and every program is a binary tree that other programs can inspect directly, without quoting. Because programs can inspect programs, types are ordinary functions, and the compiler, proof checker, and optimizer all live in Disp itself.

**[Website](https://disp-lang.net)** · **[Playground](https://disp-lang.net/playground/)** · **[Learn](https://disp-lang.net/learn/)** · **[Benchmarks & Status](https://disp-lang.net/status/)** · **[Language Comparison](https://disp-lang.net/compare/)**

<a href="https://github.com/search?q=repo%3Alibdither%2Fdisp+path%3A*.disp&type=code">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset=".github/assets/languages-dark.svg">
    <source media="(prefers-color-scheme: light)" srcset=".github/assets/languages-light.svg">
    <img alt="Languages: Disp 28.4%, Python 15.0%, Rust 12.5%, TypeScript 9.9%, Svelte 7.8%, Lean 6.1%, HTML 5.8%, JavaScript 4.9%, Rocq 3.6%, Other 6.0%" src=".github/assets/languages-light.svg">
  </picture>
</a>

## Why Disp?

[Rust](https://www.rust-lang.org/) is fast, but it cannot formally verify general properties of your code. [Lean](https://lean-lang.org/) lets you verify programs, but proving properties takes heavy effort and the result is rarely fast. And in every mainstream language you still write the implementation by hand: no toolchain takes a high-level specification and derives a fast, verified implementation for you. Coding agents can search for implementations, but they are expensive at scale and still need a language designed for fast, modular specification checking.

Disp is built around that problem: write constraints as rigorously as you need, check them against a tiny machine-verified kernel, and let verified optimization passes derive faster code. Its long-term goals are:

- **A universal, extensible language:** User-definable surface syntaxes (`#syntax` dialects) and user-definable type theories that translate cleanly to and from other languages and dialects.
- **Specification-driven optimization:** Treat a type, predicate, or loss function as input to a general-purpose optimizer that searches for a fast implementation meeting the spec.
- **Interpretable self-improvement:** Because the compiler, checker, and optimizer are themselves Disp trees, the optimizer can target its own internals under the same formal verification gate.
- **Explicit hardware cost models:** Target real CPUs and GPUs (x86-64, AArch64, WebAssembly, Vulkan SPIR-V) with verified lowerings and measured cost models.

## AI Usage

Disp is developed with heavy AI assistance. AI is effective for writing code, proofs, tests, and drafts, while language design, architecture, and final review remain human-directed — especially in programming language design, where good abstractions are hard to find.

Most of the current self-hosted compiler, standard library, verified kernels, Lean 4 and Rocq 9 proof scripts, native backends, website, and documentation were written with frontier coding models under human guidance and review. Core vision documents ([`GOALS.md`](GOALS.md), [`TYPE_SYSTEM_GOALS.md`](TYPE_SYSTEM_GOALS.md), [`SUBSTRATE_GOALS.md`](SUBSTRATE_GOALS.md)) reflect the author's own design goals directly.

## Disp by Example

Everything below comes directly from one checked file ([`lib/tests/by_example.test.disp`](lib/tests/by_example.test.disp)): `bin/disp test --profile lib/tests/by_example.test.disp` runs its compile-time tests, and `npm --prefix website run validate:learn` verifies each annotated region through the kernel ([`core/kernel.disp`](core/kernel.disp)) alongside the [Learn page](https://disp-lang.net/learn/)'s live browser examples. Ordinary programs only need `open use "../std.disp"`; the extra `raw` imports below are only used by the final refutation/CEGIS block. Code blocks are tagged `rust` solely to borrow GitHub's syntax highlighting.

<!-- The blocks below are copied from lib/tests/by_example.test.disp, which the test
     suite runs; the website's Learn page shows the same file. Edit that file, then run
       python scripts/sync-examples.py -->

<!-- example: imports -->
```rust
open use "../std.disp"
open use raw "../meta/verdict.disp"
open use raw "../data/stream.disp"
open use raw "../data/trees.disp"
open use raw "../meta/claim.disp"
```

<!-- example: taste -->
```rust
// A checked function and compile-time tests.
// `:` is verified by disp's self-hosted kernel for EVERY input, not just tests.
bool_to_nat : Bool -> Nat := {b} => if (b) { 1 } else { 0 }
test bool_to_nat(true) = 1
test bool_to_nat(false) = 0

// Is 3 a natural number?
test Nat(3) = true
// Does adding one to any natural number always give a natural number?
test accepts(Nat -> Nat, succ) = true
```

### Everyday syntax, records, and sum types

<!-- example: everyday -->
```rust
// `let` is file-private; bare `:=` exports.
// `:=>` binds the named parameters from the type; `rec` enables self-recursion.
let inc := {n} => succ(n)
rec count_down : {n : Nat} -> List(Nat) :=>
	if (is_zero(n)) { [] } else { cons(n, count_down(nat_pred(n))) }
test count_down(3) = [3, 2, 1]

// Glued `.name(...)` passes the left value as the first argument.
// `std.disp` gives Option, Result, Nat, and List Rust-style dot chains:
test [1, 2, 3].map(inc) = [2, 3, 4]
test Nat.checked_sub(5, 2).map(inc).unwrap_or(0) = 4
test Nat.checked_sub(2, 5).map(inc).unwrap_or(0) = 0
```

<!-- example: data-types -->
```rust
// Records compile to nested pairs; field names exist only at compile time.
export Record.new("Point") {
	x : Nat
	y : Nat
}
test Point.new(3, 4).x = 3
test Point.new{ y := 4, x := 3 } = Point.new(3, 4)

// Algebraic data types (`data`) and pattern matching (`match`):
data Shape := Circle(r : Nat) | Rect(w : Nat, h : Nat)
shape_size : Shape -> Nat := {s} =>
	match s {
		Circle(r) => r
		Rect(w, h) => Nat.add(w, h)
	}
test shape_size(Circle(5)) = 5
test shape_size(Rect(3, 4)) = 7

// `Option` (`Some` / `None`) consumed with `if let`:
safe_head : {xs : List(Nat)} -> Option(Nat) :=>
	if (xs.is_nil) { None } else { Some(xs.head) }
head_or_zero : List(Nat) -> Nat := {xs} =>
	if let Some(x) = safe_head(xs) { x } else { 0 }
test head_or_zero([10, 20]) = 10
test head_or_zero([]) = 0
```

### Everything is a tree

<!-- example: trees -->
```rust
// Every value in disp is a binary tree built from one leaf `t`:
test true = t                                // leaf
test false = t(t)                            // stem
test 3 = t(t, t(t, t(t, t)))                 // 0 = t, succ(n) = t(t, n)
test [1, 2] = t(1, t(2, t))                  // [] = t, cons(h, tl) = t(h, tl)

// Rule 5 (triage) dispatches on leaf, stem, or fork — so programs can inspect
// any value, including other functions, with no quoting and no reflection API:
let shape_of := triage("leaf", {_u} => "stem", {_l, _r} => "fork")
test shape_of(t) = "leaf"
test shape_of(t(t)) = "stem"
test shape_of(t(t, t)) = "fork"
test shape_of(not) = "fork"
```

### Dependent types, totality, and polymorphism

<!-- example: types-dependent -->
```rust
// A refinement type carves out values passing any computable predicate:
PosNat : Type := Refine(Nat, is_succ)
inc_pos : Nat -> PosNat := {n} => succ(n)
test inc_pos(0) = 1

// A dependent function's return type can depend on its runtime argument:
zero_or_nat : {n : Nat} -> if (is_zero(n)) { Unit } else { Nat } :=>
	if (is_zero(n)) { unit } else { n }
test zero_or_nat(0) = unit
test zero_or_nat(4) = 4
```

<!-- example: types-totality -->
```rust
// Total recursion: every recursive call passes a strictly smaller sub-tree.
rec is_even : Nat -> Bool := {n} =>
	if (is_zero(n)) { true } else { not(is_even(nat_pred(n))) }
test is_even(4) = true
test is_even(3) = false

// Non-structural recursion (like halving) takes an explicit `fuel : Nat` via `PartialFn`:
rec log2_go : PartialFn(Nat, Nat) := {fuel, n} =>
	if (is_zero(fuel)) { (false, unit) }
	else if (is_zero(n) || is_zero(nat_pred(n))) { (true, 0) }
	else {
		let r := log2_go(nat_pred(fuel), Nat.halve(n))
		if (r.fst) { (true, succ(r.snd)) } else { r }
	}
test log2_go(8, 8) = (true, 3)
test log2_go(2, 8) = (false, unit)
```

<!-- example: types-poly -->
```rust
// Explicit type parameter: caller passes the type, and the kernel seals `x`
// behind an opacity barrier so polymorphic code cannot inspect its tree shape.
id_val : {A : Type} -> A -> A := {_A, x} => x
test id_val(Nat, 7) = 7

// Erased implicit parameters (`[A, B] -> ...`): caller passes only values.
swap_pair : [A, B] -> Pair(A, B) -> Pair(B, A) := {p} => (p.snd, p.fst)
test swap_pair((1, true)) = (true, 1)
```

### Proofs and verified optimizations

<!-- example: proofs -->
```rust
// `Eq(a, b)` is inhabited by `qed` (an alias for the leaf `t`) when both sides reduce equal.
two_plus_two : Eq(Nat.add(2, 2), 4) := qed
not_not : {b : Bool} -> Eq(not(not(b)), b) := {_b} => qed

// Induction is just structural recursion: recursing on `nat_pred(n)` supplies
// the induction hypothesis for `n - 1`.
rec add_zero_r : {n : Nat} -> Eq(Nat.add(n, 0), n) :=>
	if (is_zero(n)) { qed } else { add_zero_r(nat_pred(n)) }
test add_zero_r(5) = qed

// Reuse a proved lemma with `as(T, pf)` (memoized cut) and `seq(step, rest)`
// (forces a lemma returning `qed` so eager `K` cannot drop it):
// First call strips the outer `+ 0`; second strips the inner `+ 0`.
let T_add0 := {n : Nat} -> Eq(Nat.add(n, 0), n)
add_zero_twice : {n : Nat} -> Eq(Nat.add(Nat.add(n, 0), 0), n) :=>
	seq(as(T_add0, add_zero_r)(Nat.add(n, 0)), as(T_add0, add_zero_r)(n))
test add_zero_twice(5) = qed
```

<!-- example: verified-opt -->
```rust
// 1. Write the obvious spec and lock it behind a pointwise-equivalence guard:
let rec len_spec : List(Nat) -> Nat := {xs} =>
	if (xs.is_nil) { 0 } else { succ(len_spec(xs.tail)) }
guard(fn_equiv_guard(List(Nat))) my_len : List(Nat) -> Nat := len_spec

// 2. Write a faster single-triage implementation (one dispatch per node):
let rec len_fast : List(Nat) -> Nat := {xs} =>
	triage(0, {_} => 0, {_h, tl} => succ(len_fast(tl)), xs)

// 3. Prove `len_fast(xs) == len_spec(xs)` for every list and swap it in place:
let rec pf_len := {xs} =>
	if (xs.is_nil) { qed } else { pf_len(xs.tail) }
my_len := { new := len_fast; proof := pf_len }

test my_len([1, 2, 3, 4]) = 4
```

### Refutation and counterexample-guided search

<!-- example: search -->
```rust
// A claim is a runnable test `{witness, challenge} => Bool`.
// `Claim.honest` walks every tree (`Trees.all`), smallest first, up to a budget:
let nat_fn := {g, x} => if (NatP(x)) { NatP(g(x)) } else { true }
let search := Claim.honest(Stream.as_items(Trees.all))

// Refuted is final; Open only means "no counterexample within budget":
let sneaky_fn := {n} => if (n == 3) { false } else { n }
test search(nat_fn, sneaky_fn, 64) = "Open"
test search(nat_fn, sneaky_fn, 65) = Verdict.refuted(3)

// `Claim.cegis` tries candidate programs and keeps every counterexample that
// refuted an earlier candidate, so later wrong candidates fail fast:
let pool := [t, {_x} => true, {x} => not(x), {x} => x]
test Claim.cegis(
	Stream.as_items(Trees.all),
	{v, x} => if (BoolP(x)) { v(x) == x } else { true },
	pool,
	[],
	30
) = (Some({x} => x), [false, true])
```

The [native frontend](lib/frontend/cli.disp) elaborates these definitions and the [kernel](core/kernel.disp) replays their proofs. See [`FOUNDATIONS.md`](FOUNDATIONS.md) for the design lineage behind each piece.

## What Works Today

- **Self-hosted compiler & bootstrap:** The parser, elaborator, type checker, linter, code generators, and CLI run in Disp ([`lib/frontend/`](lib/frontend/), [`lib/tools/`](lib/tools/)). A small [Rust bootstrapper](boot/disp-boot/) compiles the first Linux x86-64 executable, and `scripts/bootstrap.sh --verify-fixpoint` checks that two self-builds produce identical binaries.
- **Verified algebraic-effect kernels:**
  - The production kernel ([`core/kernel.disp`](core/kernel.disp)) replays certificates (`check_cert`) over eight effect families (`PureOp`, `PiOp`, `UnivOp`, `IndOp`, `WOp`, `TreeRecOp`, `WRecOp`, and opt-in `IntensionalOp`), with type predicates issuing separate `TyOp` requests. Untrusted proof search ([`lib/prover/auto.disp`](lib/prover/auto.disp)) runs outside the kernel.
  - A standalone minimal reference kernel ([`core/min_kernel.disp`](core/min_kernel.disp)) shrinks the trusted flat-store checker (`M_sym`) and anchors certified transfer chains so faster untrusted checkers can be verified inside Disp ([`CATEGORICAL_SOUNDNESS_PLAN.md`](CATEGORICAL_SOUNDNESS_PLAN.md)).
  - Two standalone C programs ([`core/chk/`](core/chk/README.md)) re-check exported `min_kernel` certificates without any Disp tool: one runs the locked `check_cert` tree, the other implements the proof rules directly.
  - A separate 10-tier proof-power extension hierarchy ([`core/power_kernels.disp`](core/power_kernels.disp)) stacks on `eff_engine` without being imported by `core/kernel.disp`.
- **Direct Lean 4 and Rocq 9 soundness proofs:** Soundness is proved directly on the compiled binary trees of `core/kernel.disp`, `core/min_kernel.disp`, and `core/power_kernels.disp` (pinned in `core/*.lock.json` and exported by [`core/export.py`](core/export.py)) in both **Lean 4** ([`core/lean/`](core/lean/)) and **Rocq 9** ([`core/rocq/`](core/rocq/)), with zero `sorry`/`Admitted` and zero custom axioms (`./core/verify.sh --strict`, `./core/verify_min.sh --strict`, `./core/verify_ext.sh --strict`).
- **Native codegen & hardware targets:** Pure-Disp x86-64 lowering ([`lib/x86/`](lib/x86/)) compiles all 10 [Computer Language Benchmarks Game](bench/clbg/README.md) tasks from ordinary Disp. Checked lowering and proof suites also cover [AArch64](lib/aarch64/), [WebAssembly](lib/wasm/), and [Vulkan SPIR-V GPU](lib/gpu/).
- **Multi-syntax modules:** A `#syntax` header selects the parser per file, and modules import across syntaxes (for example, [`examples/stage2-syntax/demo_ml.disp`](examples/stage2-syntax/demo_ml.disp) imports S-expression and Disp modules into ML syntax).
- **Verified optimizations & opt-in self-evolution:** `*.opt.disp` overlays swap slow reference definitions for faster implementations only when backed by a kernel-checked equivalence proof, supported by reusable relational proof combinators ([`lib/virtual_double/`](lib/virtual_double/)). Opt-in self-evolution (`disp evolve`, [`CONTINUOUS_RSI.md`](CONTINUOUS_RSI.md)) searches over implementations and proof policies with held-out timing gates and automatic rollback.
- **Browser playground:** [disp-lang.net](https://disp-lang.net) ([`website/`](website/)) runs a packed Disp frontend on a WebAssembly tree evaluator, with TypeScript handling the editor UI and browser adapters.

*What remains unproven:* The substrate, self-hosted compiler, verified kernels, and checked native lowerings are built. Whether autonomous library learning and search priors can generalize to unseen optimization problems and beat fixed heuristics once search costs are paid is still an open empirical bet (see [`FOUNDATIONS.md`](FOUNDATIONS.md)).

## Getting Started

To try Disp immediately without installing anything, open the [online playground](https://disp-lang.net/playground/) or walk through the interactive [Learn guide](https://disp-lang.net/learn/).

### Local build

Local native builds target **Linux x86-64** and require Bash, Rust/Cargo, GNU coreutils, findutils, and `flock`. By default `scripts/bootstrap.sh` downloads a matching prebuilt `seed-latest` binary from GitHub Releases (falling back to Stage-0 Rust `disp-boot` if offline or with `--from-stage0`, which takes a few minutes); subsequent runs reuse the cached compiler while inputs match. Running `nix-shell` ([`shell.nix`](shell.nix)) also supplies Python, Wasmtime, Lean 4, and Rocq 9.

```shell
bin/disp --help
bin/disp test --profile core/kernel.test.disp
bin/disp run examples/hello.disp
bin/disp lint --strict --docs core lib
bin/disp test --verify examples/stage2-syntax/demo_ml.disp
```

How checks work:
- A file contains definitions and `test` equations (`lhs = rhs`, passing when both sides reduce to the same tree).
- Normal `use` imports verify the imported module's annotations; `raw` imports opt out of verification for that module.
- `test --verify` also verifies annotations in the root test file (`run` and `build` verify the entry module by default).
- For fast edit-check loops, keep `bin/disp test --verify --stdin --profile` open and send one file path per line — the loader reuses unchanged declarations from the last passing batch while still running tests and guards.
- See [`scripts/test-native-cli.py`](scripts/test-native-cli.py) for IO permissions, record/replay, and build targets, and [`bench/clbg/README.md`](bench/clbg/README.md) for the CLBG benchmarks.

### Full self-build, regression suites, and proof checks

```shell
scripts/bootstrap.sh --verify-fixpoint
scripts/capped.sh python scripts/native-check.py bin/disp-native
for i in {0..13}; do
  DISP_TIMEOUT=5400 scripts/capped.sh python scripts/native-check.py bin/disp-native --shard "$i/14" || break
done
scripts/verify-proofs.sh
./core/verify_min.sh --strict
python core/chk/test.py
```

See [`scripts/native-check.py`](scripts/native-check.py) and [`.github/workflows/test.yml`](.github/workflows/test.yml) for suite coverage and the full CI matrix.

## Documentation

Pick an entry point by goal:

- **Learning Disp hands-on:** Start with the interactive [Learn guide](https://disp-lang.net/learn/) or the two-track [Playground Guide](https://disp-lang.net/playground/?lesson=t1-leaf), then use [`SYNTAX.typ`](SYNTAX.typ) as a grammar reference.
- **Evaluating the research bet & type theory:** Read [`FOUNDATIONS.md`](FOUNDATIONS.md) (lineage and falsifiable empirical questions), [`GOALS.md`](GOALS.md) & [`TYPE_SYSTEM_GOALS.md`](TYPE_SYSTEM_GOALS.md) (core design checks), [`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ) (verified algebraic-effect kernel spec), and [Benchmarks & Status](https://disp-lang.net/status/).
- **Contributing or auditing the core:** Read [`REVIEW_RUBRIC.md`](REVIEW_RUBRIC.md) & [`PEDAGOGY_RUBRIC.md`](PEDAGOGY_RUBRIC.md), trace [`core/primitives.disp`](core/primitives.disp) → [`core/eff.disp`](core/eff.disp) → [`core/sym_machine.disp`](core/sym_machine.disp) → [`core/kernel.disp`](core/kernel.disp) → [`core/min_kernel.disp`](core/min_kernel.disp) → [`lib/prover/auto.disp`](lib/prover/auto.disp) → [`lib/surface_core.disp`](lib/surface_core.disp), and run [`core/kernel.test.disp`](core/kernel.test.disp), [`core/power_kernels.test.disp`](core/power_kernels.test.disp), and [`lib/prover/prover.test.disp`](lib/prover/prover.test.disp).

### Guides and specifications

| Document | What it covers |
|---|---|
| [`GOALS.md`](GOALS.md) | Long-term vision: specification-driven synthesis and a self-improving optimizer. |
| [`TYPE_SYSTEM_GOALS.md`](TYPE_SYSTEM_GOALS.md) | Five checks for Disp's type system (refutation as meaning, sound shortcuts, evaluator-as-checker). |
| [`SUBSTRATE_GOALS.md`](SUBSTRATE_GOALS.md) | Draft goals for a reversible, local hardware/calculus substrate. |
| [`FOUNDATIONS.md`](FOUNDATIONS.md) | Precedent for each design piece, why prior attempts stalled, Disp's bet, and falsifiable questions. |
| [`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ) | Kernel semantics, termination, checked imports, rewrite guards, 10 extension tiers, and Lean/Rocq proof scope. |
| [`SYNTAX.typ`](SYNTAX.typ) | Authoritative surface grammar and AST specification. |
| [`CATEGORICAL_SOUNDNESS_PLAN.md`](CATEGORICAL_SOUNDNESS_PLAN.md) | Minimal trusted kernel (`M_sym`), certified transfer chains, and verified checker refinement. |
| [`CONTINUOUS_RSI.md`](CONTINUOUS_RSI.md) | Architecture and trust boundaries for continuous verified self-improvement. |
| [`core/chk/README.md`](core/chk/README.md) | Standalone C11 certificate checkers (`.dcert` v1 format, trust boundary, and mutation tests). |
| [`REVIEW_RUBRIC.md`](REVIEW_RUBRIC.md) | PR review rubric (trust tiers, weighted criteria, anti-loop rules). |
| [`PEDAGOGY_RUBRIC.md`](PEDAGOGY_RUBRIC.md) | Two-stage pedagogy rubric for the homepage, Learn page, and docs. |
| [`research/CLAIMS_OVER_TREES.md`](research/CLAIMS_OVER_TREES.md) | Claims as bounded witness/challenge tests over trees and compositional lenses. |
| [`research/LOB_AND_CURRY.md`](research/LOB_AND_CURRY.md) | Curry's paradox vs. Löb's theorem and why Disp's soundness floor lives outside the language. |

### Core and type-system source

The type system is a library, so these files serve as both implementation and reference:

| Source file | Role |
|---|---|
| [`core/primitives.disp`](core/primitives.disp) | Booleans, pairs, tree inspection, recursion, natural-number order, and structural tree equality. |
| [`core/eff.disp`](core/eff.disp) | Effect trees, continuations, sequencing, and handlers. |
| [`core/sym_machine.disp`](core/sym_machine.disp) | Unforgeable `Val`, 6-field bucketed `Env`, symbolic machine `Mach`, equality, and resolution. |
| [`core/kernel.disp`](core/kernel.disp) | Production certificate checker (`TyOp`, eight proof families, `eff_engine`, and `check_cert`). |
| [`core/min_kernel.disp`](core/min_kernel.disp) | Standalone minimal flat-store reference kernel (`M_sym`) for Layer 1 soundness and transfer chains. |
| [`core/power_kernels.disp`](core/power_kernels.disp) | Separate 10-tier proof-power hierarchy (`H_SUPER`..`H_VOPENKA`) stacked on `eff_engine`. |
| [`lib/prover/auto.disp`](lib/prover/auto.disp) | Untrusted proof search and certificate construction (`synth_goal`, `auto_cert_module_row`, `pack_cert`). |
| [`lib/surface.disp`](lib/surface.disp) | Surface types, declaration guards, enum/record builders, and checked loader integration. |
| [`lib/meta/claim.disp`](lib/meta/claim.disp) | Claims and lenses: honest search, finite checks, implication, and counterexample-guided search. |

`.typ` files are [Typst](https://typst.app/) sources compiled to PDFs for the site by [`website/scripts/build-pdfs.mts`](website/scripts/build-pdfs.mts). Historical docs and the retired two-op kernel live under [`archive/`](archive/README.md).

## Repository Layout

```text
bin/disp                          -- launcher and source-keyed build cache
boot/disp-boot/                   -- Rust bootstrapper (stage-0 seed and Wasm build)
scripts/                          -- bootstrap, test runners, benchmarks, RSI tooling, and proof checks
website/                          -- disp-lang.net playground, interactive docs, benchmarks, and status

core/                             -- verified kernels & direct Lean 4 / Rocq 9 soundness proofs
  primitives.disp, eff.disp       --   tree primitives, effect trees, and handlers
  sym_machine.disp                --   symbolic values, 6-field bucketed environment, and machine
  kernel.disp                     --   production checker (`TyOp`, eight proof families, `check_cert`)
  min_kernel.disp                 --   standalone minimal reference kernel (`M_sym`)
  power_kernels.disp              --   separate 10-tier proof-power hierarchy (`H_SUPER`..`H_VOPENKA`)
  lean/, rocq/                    --   direct compiled-tree proofs (`verify.sh`, `verify_min.sh`, `verify_ext.sh`)
  export.py                       --   lockfile verification (`*.lock.json`) and proof exporter (`--min`, `--ext`)
  chk/                            --   two standalone C checkers for `min_kernel` certificates

lib/                              -- the language and compiler, written in Disp
  frontend/, tools/               --   parser, elaborator, checked loader, CLI, and linter
  x86/, aarch64/, wasm/, gpu/     --   native x86-64, AArch64, WebAssembly, and Vulkan SPIR-V backends & proofs
  wire/, stage/                   --   wire-graph IR, bit/word proofs, and staged native kernels
  syntax/                         --   multi-syntax parsers, CSTs, and dialect definitions
  search/, legacy_compiler/       --   scoring, verified representation swaps, and legacy FO_IR / flywheel modules
  virtual_double/                 --   virtual double category relational proof combinators
  meta/keeps.disp                 --   laws about plain functions (`f : A -> B keeps R => S := v`), such as non-interference
  meta/, hott/, data/             --   claims/resources/growth, HoTT/presheaf/PER modules, and data structures
  prelude.disp, std.disp          --   tree substrate and standard library (`nat`, `list`, `option`, `result`, `*.opt.disp`)
  surface.disp, surface_core.disp --   surface `:` hooks, `Path`/`Equiv`, module checking, and guards
  prover/                         --   untrusted proof search (`auto.disp`), tactics, and bidirectional/refinement helpers
  checkers/                       --   Layer-2 fast-checker refinement, translators, and witness bundles
  logics/                         --   embedded object logics (`stlc`, `linear`, `cubical`, `ref_gat`)
  theory/                         --   typed effect theories (`Sig`, `Theory`, `Mod`, `TheoryMap`) and verified models
  presheaf/                       --   presheaf toposes (incl. cubical Kan)
  tests/                          --   core/library test suites and `by_example.test.disp`

examples/                         -- runnable examples and multi-syntax demos
test/                             -- checked `.cases` fixtures and target/optimizer test suites
bench/                            -- CLBG tasks (`clbg/`), checker workloads (`antt/`, `assoc/`), proposals, and wire benchmarks
research/                         -- active research notes, studios, and language surveys
editors/                          -- editor support (`vscode-disp` TextMate grammar)
archive/                          -- retired evaluators, old two-op kernel, and historical experiments
```

## Acknowledgments

Disp builds directly on Barry Jay's [tree calculus](https://github.com/barry-jay-personal/tree-calculus) and stands in the NuPRL tradition of types as predicates (a type is a program you run on a value; the verdict is the type check). [`FOUNDATIONS.md`](FOUNDATIONS.md) credits the full ancestry, from LCF and the Futamura projections to equality saturation and verifier-filtered neural search.

## License

Dedicated to the public domain under the [Unlicense](LICENSE).
