# Disp

Disp is a self-verified dependently-typed programming language built on the [tree calculus](https://github.com/barry-jay-personal/tree-calculus), a computation model whose programs can inspect other programs. That reflection is what lets types be ordinary functions: a type takes a value and returns true or false. The long-term goals are to:
 - Create the ultimate programming language, one that other programming languages can be re-created in and transpiled to.
 - Create a "decentralized" programming language, where different programmers can build and adopt new features (syntax, types) independently, with automatic translation between their dialects.
 - Use disp to create a general-purpose program optimizer: a program that takes a specification (a type, a predicate, or more generally a loss function) and returns something that maximally satisfies it.
 - Write the type of such optimizers and have the optimizer create itself, yielding an interpretable (symbolic) recursively self-improving optimizer.
 - Create hardware cost models at varying levels of detail and have the optimizer target to produce behaviorally equivalent code that minimizes cost for those hardware models.

## Why Disp?

[Rust](https://www.rust-lang.org/) is fast, but you can't verify your programs. [Lean](https://lean-lang.org/) can verify your programs, but it takes real effort and the result is usually not fast. And in every language you still write the implementation yourself: no toolchain takes a high-level specification and satisfies it for you. The closest thing today is a coding agent like Claude Code, which gets expensive at scale and still needs a language that can state formal specifications in the first place (Lean does not make this as easy as it could be).

A language where all you write is the constraints, as detailed and rigorous as you need, with the implementation derived automatically, requires constraint checking that is itself fast and modular. This is the problem disp solves.

## AI usage

For disp in its current state, AI is heavily used for development. AI is mostly good for writing code and idea generation / reflection but still needs a lot of oversight for design decisions, especially for the field of PL design where good design is rather rare. AI use should be rather obvious based on how it writes, but as of 7/7/26 nearly all of the TypeScript host, type system kernel, standard library, tests, evaluator backends and documentation were written using Claude Opus 4.8 and Fable 5.

The [Documentation](#documentation) section below details important docs and source files, whether they are human or AI-written, and how important they might be to read for understanding. The website's Learn page (`website/src/routes/learn/`) walks through the language from first principles with live, editable examples.

## Disp by example 🤖

This section is one file, top to bottom ([`lib/tests/by_example.test.disp`](lib/tests/by_example.test.disp)): `npm test` runs its compile-time tests, and `npm --prefix website run validate:learn` runs each region (typechecking the annotated ones through disp's verified kernel `core/kernel.disp` via `lib/surface.disp`) alongside the Learn page's *Break it* counterexamples. Code blocks are tagged `rust` only to borrow GitHub's syntax highlighting; the code is disp. The website's Learn page (`website/src/lib/learn/`) runs the same examples inline in the browser.

<!-- The blocks below are copied from lib/tests/by_example.test.disp, which the test
     suite runs; the website's Learn page shows the same file. Edit that file, then run
       python scripts/sync-examples.py -->

<!-- example: imports -->
```rust
open use "../std.disp"
open use raw "../verdict.disp"
open use raw "../stream.disp"
open use raw "../trees.disp"
open use raw "../claim.disp"
```

<!-- example: taste -->
```rust
// A checked function and compile-time tests.
// `:` is verified by disp's self-hosted kernel for EVERY input, not just tests.
bool_to_nat : Bool -> Nat := {b} => if (b) { 1 } else { 0 }
test bool_to_nat(true) = 1
test bool_to_nat(false) = 0

// Types are ordinary programs too — you can apply predicates directly to values,
// or ask the verified checker `why(T, v)` for any function/dependent type:
test Nat(3) = true
test why(Nat -> Nat, succ) = true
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

### Types, totality, and recursion

<!-- example: types-totality -->
```rust
// Total recursion: every recursive call passes a strictly smaller sub-tree.
rec is_even : Nat -> Bool := {n} =>
	if (is_zero(n)) { true } else { not(is_even(nat_pred(n))) }
test is_even(4) = true
test is_even(3) = false

// Non-structural recursion (like halving) takes an explicit `fuel : Nat` via `PartialFn`:
rec log2_go : PartialFn(Nat, Nat) := {fuel, n} =>
	if (is_zero(fuel)) { pair(false, unit) }
	else if (is_zero(n) || is_zero(nat_pred(n))) { pair(true, 0) }
	else {
		let r := log2_go(nat_pred(fuel), (Nat.halve : Nat -> Nat)(n))
		if (r.fst) { pair(true, succ(r.snd)) } else { r }
	}
test log2_go(8, 8) = pair(true, 3)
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
) = pair(Some({x} => x), [false, true])
```

The TypeScript and Rust hosts only accelerate these in-language definitions and are validated against them. Five evaluator backends sit behind one ABI and must agree byte for byte, so no single evaluator has to be trusted ([`EVALUATOR.md`](EVALUATOR.md)). Each decision above is argued against its historical precedents in [`FOUNDATIONS.md`](FOUNDATIONS.md).

## Status 🤖

Working today:

- The full pipeline: parser, elaborator, linter (`src/lint/`), and tree-calculus evaluation (`src/`), with the surface grammar specified in [`SYNTAX.typ`](SYNTAX.typ).
- The verified algebraic-effect kernel (`core/`): specified in [`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ), spanning `core/primitives.disp`, `core/eff.disp` (`eff_engine`), `core/sym_machine.disp` (unforgeable `Val`, 6-field bucketed `Env`), and `core/kernel.disp` (five prism-lifted handlers `h_pure`, `h_pi`, `h_univ`, `h_ind`, `h_w` supporting raw predicates, `Eq`, `Sigma`, `Pi`, cumulative `Universe(k)`, arbitrary-arity lexicographic induction `IndOp.Lex`, arbitrary-level `W`-types, and cross-entry module verification `check_module_eff`). Separate 10-tier proof-power extensions (`H_SUPER` through `H_VOPENKA`) live in `core/power_kernels.disp` (never imported by `core/kernel.disp`). Untrusted proof synthesis (`lib/theories/auto.disp`), surface wiring (`lib/surface.disp`), presheaf/cubical `Kan` libraries (`lib/presheaf/`), contextual worlds (`lib/worlds/`), unified checked stdlib (`lib/*.disp`), and verified `.opt.disp` rewrite guards (`lib/nat.opt.disp`, `lib/list.opt.disp`, `lib/growth.opt.disp`) sit cleanly above the kernel.
- Direct machine-checked soundness: Lean 4 (`core/lean/`) and Rocq 9 (`core/rocq/`) prove soundness directly on the compiled binary trees of `core/kernel.disp` (`core/kernel.lock.json`, `./core/verify.sh --strict`) and `core/power_kernels.disp` (`core/power_kernels.lock.json`, `./core/verify_ext.sh --strict`), with zero `sorry`/`Admitted` and zero extra axioms, pinned bit-for-bit against the live evaluator by `test/soundness-pin.test.ts` and `test/power-hierarchy.test.ts`.
- The Wasm-0/1 optimization flywheel (`lib/wasm/`, `lib/search/`, `evaluators/wasm-eval/`, `src/opt/store.ts`): CompCert-style verified `Core -> FO_IR -> Opt/TCE -> WTModule` compiler (`lib/wasm/fo_compiler.disp`, `evaluators/wasm-eval/flywheel/auto-compile.ts`), Layer 1 automatic guarded unboxed `U64` lowering and proof-producing Disp e-graph (`fo-layer1.ts`, `disp-egraph.ts`), `RefinementStore` auto-install, and kernel-certified Tier-2 checker acceleration (`advance_ev`, `seed_engine`, `app_lookup`, `app_put`, `ext_get`, `ext_put`, `raw_occurs`) under `--strict-kernel`.
- Rust evaluator backends (`evaluators/`): `rust-eager` / `rust-eager-native` (default fast checker backend), `wasm-eval` (Wasm-0/1 graded interpreter + Cranelift JIT + `.wasm`/V8 emitter + `egg` e-graph), `rust-ic-net` M0-M2 (materialized interaction net), and `rust-ic-strands` (spatial strand lattice on `tree-net`).
- Earlier archived kernel: [`archive/live-kernel/`](archive/live-kernel/) (the retired two-op trusted core, kept loadable for legacy host tests and website examples).

In progress / next: the native frontend bootstrap ([`research/NATIVE_BOOTSTRAP_PLAN.typ`](research/NATIVE_BOOTSTRAP_PLAN.typ)) and scaling Disp's self-hosted search & proof libraries (`lib/search/`). Open research risks are tracked as falsifiable questions in [`FOUNDATIONS.md`](FOUNDATIONS.md) §V.

## Getting Started 🤖

Requires Node.js. The Rust backends are optional; the test suite runs without a Rust toolchain.

```shell
npm install
npm test                                                       # host + object-language suites (vitest)
npm run disp -- core/kernel.test.disp                          # run a single .disp file
npm run disp -- --evaluator=rust-eager core/kernel.test.disp   # pick a backend (if built)
./core/verify.sh --strict && ./core/verify_ext.sh --strict     # verify Lean 4 & Rocq 9 kernel proofs
```

A `.disp` file is a sequence of definitions and `test` declarations. Running a file elaborates it and reports test results; a test passes when both sides reduce to the identical tree.

Suggested reading order:

1. [`FOUNDATIONS.md`](FOUNDATIONS.md): what disp is attempting, the lineage of every design piece, and the risk assessment. Written for a general reader.
2. [`GOALS.md`](GOALS.md): the original goal statement.
3. [`core/kernel.test.disp`](core/kernel.test.disp), [`core/power_kernels.test.disp`](core/power_kernels.test.disp), [`lib/theories/theories.test.disp`](lib/theories/theories.test.disp), and `lib/tests/`: the language and type system, demonstrated (the archived corpus under `archive/live-kernel/tests/` is a museum of an earlier surface).
4. [`SYNTAX.typ`](SYNTAX.typ) and [`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ): the formal surface grammar and the verified algebraic-effect kernel specification.
5. `core/`: the type system's verified source. Reading order: [`core/primitives.disp`](core/primitives.disp), [`core/eff.disp`](core/eff.disp) (free-monad proof trees & `eff_engine`), [`core/sym_machine.disp`](core/sym_machine.disp) (`Val`, 6-field `Env`, symbolic machine), [`core/kernel.disp`](core/kernel.disp) (the 5 prism-lifted handlers & `check_module_eff`), and [`core/power_kernels.disp`](core/power_kernels.disp) (separate 10-tier proof-power hierarchy), followed by [`lib/theories/auto.disp`](lib/theories/auto.disp) (untrusted proof synthesizer) and [`lib/surface_core.disp`](lib/surface_core.disp) (surface `:` wiring & guards).

<a id="documentation"></a>

## Documentation 🤖

The 🧑/🤖 column estimates who typed the words; git does not record the split, so the percentages are honest guesses, and a plain 🤖 means the human share is under 10%. Everything passed through both hands regardless: AI drafts land through human review, and the human prose has picked up AI-written annotations. Quality is a reading guide, from 10/10 (polished and current) down to 1/10 (working notes, possibly stale, kept for the record).

| Document | What it is | 🧑/🤖? | Quality |
|---|---|---|---|
| [`README.md`](README.md) | This file. The example section is machine-checked literate code. | 🧑 25% · 🤖 75% | 9/10 |
| [`GOALS.md`](GOALS.md) | The long-term vision: neural-guided synthesis, self-improving optimizer. | 🧑 85% · 🤖 15% | 8/10 |
| [`TYPE_SYSTEM_GOALS.md`](TYPE_SYSTEM_GOALS.md) | The five design goals for Disp's type system (refutation as meaning, sound shortcuts, evaluator-as-checker). | 🧑 85% · 🤖 15% | 8/10 |
| [`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ) | Specification of the verified algebraic-effect kernel (`core/kernel.disp`): `eff_engine`, 5 prism-lifted handlers, `IndOp.Lex`, `check_module_eff`, 10-tier extensions (`core/power_kernels.disp`), and direct Lean 4 / Rocq 9 compiled-tree verification. | 🤖 | 8/10 |
| [`FOUNDATIONS.md`](FOUNDATIONS.md) | Every design piece's precedent, why prior attempts stalled, disp's bet, and the make-or-break questions. *Interesting Read* | 🤖 | 8/10 |
| [`EVALUATOR.md`](EVALUATOR.md) | The reduction-backend subsystem: the `Session` ABI, the five backends, the differential-oracle discipline. | 🤖 | 6/10 |
| [`SYNTAX.typ`](SYNTAX.typ) | Surface grammar and AST. Authoritative for the parser. | 🤖 | 7/10 |
| [`research/CLAIMS_OVER_TREES.md`](research/CLAIMS_OVER_TREES.md) | The claim layer: a claim is a test on bounded runs under quantifiers over all trees; optimizations remove quantifiers; §9 the landed lens form. | 🤖 | 7/10 |
| [`archive/live-kernel/TYPE_THEORY.typ`](archive/live-kernel/TYPE_THEORY.typ) | Type-theory spec for the *archived* two-op kernel (`archive/live-kernel/`). Superseded by [`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ). *Long* | 🤖 | 5/10 |
| [`archive/live-kernel/KERNEL_DESIGN.md`](archive/live-kernel/KERNEL_DESIGN.md) | Tree-calculus implementation idioms for the archived kernel: wait/fix, signatures, neutrals, bracket abstraction. | 🤖 | 6/10 |

The kernel is source code written to be read: the type system is a library, so these files are the type theory's implementation and its documentation at once.

| Source file | What it is | 🧑/🤖? | Quality |
|---|---|---|---|
| [`core/primitives.disp`](core/primitives.disp) | Minimal kernel substrate: booleans, pairs, triage, wait/fix, `Nat`, `List`, `tree_eq`. | 🤖 | 8/10 |
| [`core/eff.disp`](core/eff.disp) | Free-monad proof trees (`Eff`), first-order continuations, prism-lifted handlers, and `eff_engine`. | 🤖 | 8/10 |
| [`core/sym_machine.disp`](core/sym_machine.disp) | Unforgeable `Val`, 6-field bucketed `Env`, symbolic machine `Mach`, equality & resolution. | 🤖 | 8/10 |
| [`core/kernel.disp`](core/kernel.disp) | The verified dependent type kernel: 5 prism-lifted handlers (`h_pure`..`h_w`), `IndOp.Lex`, `check_module_eff`. | 🤖 | 8/10 |
| [`core/power_kernels.disp`](core/power_kernels.disp) | Separate 10-tier proof-power hierarchy (`H_SUPER`..`H_VOPENKA`) stacked on `eff_engine` (never imported by `core/kernel.disp`). | 🤖 | 8/10 |
| [`lib/theories/auto.disp`](lib/theories/auto.disp) | Untrusted proof-tree synthesizer (`auto_cert_module_row`, `synth_goal`, `find_lex_rec`, `find_w_univ`). | 🤖 | 8/10 |
| [`lib/surface.disp`](lib/surface.disp) | Surface barrel (`lib/surface_core.disp`, `enum.disp`, `record.disp`): `:` hooks, `Path`/`Equiv`, `check_module` (`t0-root`), and declaration guards. | 🤖 | 8/10 |
| [`lib/claim.disp`](lib/claim.disp) | Claims and lenses: the honest search, the finite check, the lens law, implication between claims, counterexample-guided search. | 🤖 | 7/10 |

The retired two-op kernel remains intact under [`archive/live-kernel/`](archive/live-kernel/) for legacy host tests and website playground examples.

`.typ` files are [Typst](https://typst.app/) sources; prebuilt PDFs (`SYNTAX.pdf`, `archive/live-kernel/TYPE_THEORY.pdf`) sit alongside them.

## Repository Layout 🤖

```
src/                        -- the host implementation (TypeScript; an accelerator for the in-language spec)
  core/tree.ts              --   tree-calculus runtime: hash-consed trees, apply, tree_eq fast-path
  parse.ts                  --   tokenizer / parser (implements SYNTAX.typ)
  compile.ts, elab/         --   elaborator: surface AST -> trees (bracket abstraction, sugar, driver)
  lint/                     --   Disp linter (`npm run lint`)
  eval/                     --   Session ABI + backend registry (eager / naive / rust / lambada)
  opt/                      --   content-addressed `RefinementStore` (multi-objective Pareto views, `strictKernel`)
  run.ts                    --   file runner / CLI (`--opt-objective`, `--strict-kernel`, `--stats`)

core/                       -- the verified algebraic-effect kernel & direct Lean 4 / Rocq 9 proofs
  primitives.disp, eff.disp --   substrate + free-monad `Eff` trees, prisms, and `eff_engine`
  sym_machine.disp          --   unforgeable `Val`, 6-field bucketed `Env`, symbolic machine `Mach`
  kernel.disp               --   5 prism-lifted handlers (`h_pure`..`h_w`), `IndOp.Lex`, `check_module_eff`
  power_kernels.disp        --   separate 10-tier proof-power hierarchy (`H_SUPER`..`H_VOPENKA`)
  lean/, rocq/              --   direct compiled-tree soundness proofs (`verify.sh --strict`, `verify_ext.sh --strict`)
  *.lock.json, export*.ts   --   pinned kernel & extension SHA-256 lockfiles and tree exporters

lib/                        -- the language, written in itself (unified raw + checked via `raw { ... }`)
  prelude.disp              --   the substrate: booleans, pairs, triage, wait/fix, tree_eq
  surface.disp, surface_core.disp -- surface `:` hooks, `Path`/`Equiv`, `check_module` (`t0-root`), guards
  nat.disp, list.disp, ...  --   unified stdlib (`enum`, `option`, `result`, `cmp`, `verdict`, `machine`, `trees`, `growth`, `stream`, `claim`, `cubical`, `traits/`, `*.opt.disp`)
  theories/                 --   untrusted proof synthesizer (`auto.disp`), tactics (`tactics.disp`), and embedded theories (`stlc`, `bidir`, `cubical`, `linear`, `refinement`)
  presheaf/                 --   presheaf toposes (`trees`, `setoid`, `sierpinski`, `metric`, `kripke`, `linear`, `sep`, `cubical`, `cubical_kan`, `cubical_s1`)
  worlds/                   --   contextual type worlds (`data`, `level0`, `metered`, `pure`, `sierpinski`)
  wasm/                     --   Wasm-0/1 ISA, graded interpreter, `U64`, morphisms, and kernel certification theorems (`proofs.disp`)
  search/                   --   tropical `Score`/`Scorer`/`View`/`Library`/`Refinement` and verified repr swaps (`repr_difflist`, `repr_binnat`, `repr_cubical`)
  tests/                    --   substrate-level tests, presheaf/world/cubical tests, the refuter, stream/growth tests, and `by_example.test.disp`

evaluators/                 -- alternative reduction backends (`rust-eager`, `wasm-eval` + flywheel, `rust-ic-net`, `rust-ic-strands`, `lambada`)
test/                       -- vitest harness + host, flywheel, and bootstrap-cert unit tests
bench/                      -- evaluator benchmarks
research/                   -- research notes and designs (`OPTIMIZER.typ`, `CLAIMS_OVER_TREES.md`, `NATIVE_BOOTSTRAP_PLAN.typ`, `reports/`)
archive/                    -- retired `live-kernel/` kept loadable for legacy tests and website examples (see `archive/README.md`)
editors/                    -- editor support (vscode-disp)
*.md, *.typ                 -- docs for what runs today: the kernel, the host pipeline, the evaluator (rated in the Documentation table above)
```

## Acknowledgments

Disp builds directly on Barry Jay's [tree calculus](https://github.com/barry-jay-personal/tree-calculus) and stands in the NuPRL tradition of types as predicates (a type is a program you run on a value; the verdict is the type check). [`FOUNDATIONS.md`](FOUNDATIONS.md) credits the full ancestry, from LCF and the Futamura projections to equality saturation and verifier-filtered neural search.

## License

This is licensed under the [Unlicense](LICENSE), i.e. it is dedicated to the public domain.
