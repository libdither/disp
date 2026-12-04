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

This section is one file, top to bottom ([`lib/tests/by_example.test.disp`](lib/tests/by_example.test.disp)), and the test suite runs and typechecks it. A `test lhs = rhs` passes when both sides reduce to the identical tree, and `:` annotations are checked by disp's self-hosted kernel (`lib/kernel/`). Code blocks are tagged `rust` only to borrow GitHub's syntax highlighting; the code is disp. The website's Learn page (`website/src/lib/learn/`) runs the same examples inline in the browser, with interactive *Break it* counterexamples.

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
```rust
```

### Everyday syntax, records, and options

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
```rust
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
```rust
```

<!-- example: types-totality -->
```rust
// Total recursion: every recursive call passes a strictly smaller sub-tree.
rec is_even : Nat -> Bool := {n} =>
	if (is_zero(n)) { true } else { not(is_even(nat_pred(n))) }
test is_even(4) = true
test is_even(3) = false

// Non-structural recursion (like halving) opts into `PartialFn`:
rec log2_floor : PartialFn(Nat, Nat) := {n} =>
	if (is_zero(n)) { 0 }
	else if (is_zero(nat_pred(n))) { 0 }
	else { succ(log2_floor((Nat.halve : Nat -> Nat)(n))) }
test log2_floor(8) = 3
```rust
```

### Proofs and verified optimizations

<!-- example: proofs -->
```rust
// `Eq(a, b)` is inhabited by `t` when both sides reduce to the same tree.
two_plus_two : Eq(Nat.add(2, 2), 4) := t
not_not : {b : Bool} -> Eq(not(not(b)), b) := {_b} => t

// Induction is just structural recursion: recursing on `nat_pred(n)` supplies
// the induction hypothesis for `n - 1`.
rec add_zero_r : {n : Nat} -> Eq(Nat.add(n, 0), n) :=>
	if (is_zero(n)) { t } else { add_zero_r(nat_pred(n)) }
test add_zero_r(5) = t
```rust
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
```shell
npm install
npm test                                               # host + object-language suites (vitest)
npm run disp -- lib/kernel/tests/kernel.test.disp      # run a single .disp file
npm run disp -- --evaluator=rust-eager lib/kernel/tests/kernel.test.disp   # pick a backend (if built)
```

A `.disp` file is a sequence of definitions and `test` declarations. Running a file elaborates it and reports test results; a test passes when both sides reduce to the identical tree.

Suggested reading order:

1. [`FOUNDATIONS.md`](FOUNDATIONS.md): what disp is attempting, the lineage of every design piece, and the risk assessment. Written for a general reader.
2. [`GOALS.md`](GOALS.md): the original goal statement.
3. `lib/kernel/tests/kernel.test.disp`, `lib/kernel/tests/pts.test.disp`, and `lib/tests/`: the language and type system, demonstrated (the archived corpus under `archive/live-kernel/tests/` is a museum of an earlier surface).
4. [`SYNTAX.typ`](SYNTAX.typ) and [`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ): the formal surface grammar and the evaluator-map type-system specification.
5. `lib/kernel/`: the type system's source. Reading order: `engine.disp` (layered `Eval`/`Kit` machine and protocol), `formers.disp` (composable type formers and universes), `resources.disp` & `worlds.disp` (substructural/effect/cost formers and type worlds), `kernel.disp` (entrypoints), `surface.disp` (surface `:` vocabulary, `check_module`, and verified rewrite guards), and `prelude.disp` (the barrel).

<a id="documentation"></a>

## Documentation 🤖

The 🧑/🤖 column estimates who typed the words; git does not record the split, so the percentages are honest guesses, and a plain 🤖 means the human share is under 10%. Everything passed through both hands regardless: AI drafts land through human review, and the human prose has picked up AI-written annotations. Quality is a reading guide, from 10/10 (polished and current) down to 1/10 (working notes, possibly stale, kept for the record).

| Document | What it is | 🧑/🤖? | Quality |
|---|---|---|---|
| [`README.md`](README.md) | This file. The example section is machine-checked literate code. | 🧑 25% · 🤖 75% | 9/10 |
| [`GOALS.md`](GOALS.md) | The long-term vision: neural-guided synthesis, self-improving optimizer. | 🧑 85% · 🤖 15% | 8/10 |
| [`TYPE_SYSTEM_GOALS.md`](TYPE_SYSTEM_GOALS.md) | The five design goals for Disp's type system (refutation as meaning, sound shortcuts, evaluator-as-checker). | 🧑 85% · 🤖 15% | 8/10 |
| [`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ) | Specification of the promoted evaluator-map kernel (`lib/kernel/`): `(check, assume)` types, `Eval -> Eval` layers, totality, universes, cubical Kan ops, soundness chain, and verified rewrites. | 🤖 | 8/10 |
| [`FLYWHEEL_PLAN.md`](FLYWHEEL_PLAN.md) | Track F proposal: unifying `Library` + `Policy` in `SearchOpt`, anti-overfitting `MetaTower`, Wake–Sleep MDL compression, Levin ordering, and MAP-Elites evolution toward an LLM-free optimizer. | 🤖 | 8/10 |
| [`FOUNDATIONS.md`](FOUNDATIONS.md) | Every design piece's precedent, why prior attempts stalled, disp's bet, and the make-or-break questions. *Interesting Read* | 🤖 | 8/10 |
| [`EVALUATOR.md`](EVALUATOR.md) | The reduction-backend subsystem: the `Session` ABI, the five backends, the differential-oracle discipline. | 🤖 | 6/10 |
| [`SYNTAX.typ`](SYNTAX.typ) | Surface grammar and AST. Authoritative for the parser. | 🤖 | 7/10 |
| [`research/CLAIMS_OVER_TREES.md`](research/CLAIMS_OVER_TREES.md) | The claim layer: a claim is a test on bounded runs under quantifiers over all trees; optimizations remove quantifiers; §9 the landed lens form. | 🤖 | 7/10 |
| [`archive/live-kernel/TYPE_THEORY.typ`](archive/live-kernel/TYPE_THEORY.typ) | Type-theory spec for the *archived* two-op kernel (`archive/live-kernel/`). Superseded by [`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ). *Long* | 🤖 | 5/10 |
| [`archive/live-kernel/KERNEL_DESIGN.md`](archive/live-kernel/KERNEL_DESIGN.md) | Tree-calculus implementation idioms for the archived kernel: wait/fix, signatures, neutrals, bracket abstraction. | 🤖 | 6/10 |

The kernel is source code written to be read: the type system is a library, so these files are the type theory's implementation and its documentation at once.

| Source file | What it is | 🧑/🤖? | Quality |
|---|---|---|---|
| [`lib/prelude.disp`](lib/prelude.disp) | The raw substrate below the type system: booleans, pairs, triage, wait/fix, tree_eq. | 🤖 | 8/10 |
| [`lib/kernel/engine.disp`](lib/kernel/engine.disp) | The layered `Eval`/`Kit` machine, `Val` algebra, case derivation, assumption layers, and callable type protocol (`engine/*`). | 🤖 | 8/10 |
| [`lib/kernel/formers.disp`](lib/kernel/formers.disp) | Composable `(check, assume)` type formers, ADTs, polymorphism, quotients, and stratified universes (`formers/*`). | 🤖 | 8/10 |
| [`lib/kernel/kernel.disp`](lib/kernel/kernel.disp) | Public entrypoints (`why`, `accepts`, `check_all`, `refute_at`) and kernel barrel. | 🤖 | 8/10 |
| [`lib/kernel/surface.disp`](lib/kernel/surface.disp) | The surface `:` hook (`Pi`, `check_module`), declaration guard protocol (`default_guard`, `freeze`, `let`, `guard`, `given`), and verified rewrite guards (`rel_guard`, `fn_equiv_guard`). | 🤖 | 8/10 |
| [`lib/kernel/prelude.disp`](lib/kernel/prelude.disp) | The kernel barrel: opens `prelude.disp`, `list.disp`, `enum.disp`, `engine.disp`, `formers.disp`, `resources.disp`, `worlds.disp`, `stream_refute.disp`, `kernel.disp`, and `surface.disp`. | 🤖 | 8/10 |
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

lib/                        -- the language, written in itself (unified raw + checked via `raw { ... }`)
  prelude.disp              --   the substrate: booleans, pairs, triage, wait/fix, tree_eq
  nat.disp, list.disp, ...  --   unified stdlib (`enum`, `option`, `result`, `cmp`, `verdict`, `machine`, `trees`, `growth`, `stream`, `claim`, `cubical`, `traits/`, `worlds/`, `*.opt.disp`)
  kernel/                   --   the promoted evaluator-map kernel (`engine/`, `formers/`, `kernel.disp`, `surface.disp`, `prelude.disp`, `soundness_cert.disp`) and kernel test suites (`tests/`)
  ext/                      --   kernel extensions (`cubical.disp`, `resources.disp`, `worlds.disp`, `guarded.disp`, `stream_refute.disp`)
  wasm/                     --   Wasm-0/1 ISA, graded interpreter, `U64`, morphisms, and kernel certification theorems (`proofs.disp`)
  search/                   --   tropical `Score`/`Scorer`/`View`/`Library`/`Refinement` and verified repr swaps (`repr_difflist`, `repr_binnat`, `repr_cubical`)
  tests/                    --   substrate-level tests, cubical tests, the refuter, stream/growth tests, and `by_example.test.disp`

seed/                       -- pinned `T_0` seed kernel (`seed.disp`) and `T_0.5` intermediate checker (`t05/`) bridging Lean/Rocq to `T_1`
proofs/                     -- machine-checked soundness proofs (Lean 4, Rocq 9, Disp)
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
