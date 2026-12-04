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

The [Documentation](#documentation) section below details important docs and source files, whether they are human or AI-written, and how important they might be to read for understanding. The website's Why page (`website/src/routes/why/`) explains what disp is trying to do and how, for a general technical reader.

## Disp by example 🤖

This section is one file, top to bottom ([`lib/tests/by_example.test.disp`](lib/tests/by_example.test.disp)), and the test suite runs it. A `test lhs = rhs` passes when both sides reduce to the identical tree, so everything this section claims is machine-checked. Code blocks are tagged `rust` only to borrow GitHub's syntax highlighting; the code is disp. The website's Learn page (`website/src/lib/learn/`) runs the same examples in the browser and explains them at length.

<!-- The blocks below are copied from lib/tests/by_example.test.disp, which the test
     suite runs; the website's Learn page shows the same file. Edit that file, then run
       python scripts/sync-examples.py -->

<!-- example: imports -->
```rust
open use raw "../prelude.disp"
open use raw "../option.disp"
open use raw "../list.disp"
open use raw "../verdict.disp"
open use raw "../stream.disp"
open use raw "../claim.disp"
open use raw "fixtures.disp"
open use raw "../../IDEAS.disp"
open use raw "../kernel/engine.disp"
open use raw "../kernel/formers.disp"
open use raw "../kernel/kernel.disp"

eq_by_induction : {step_f : Tree, step_g : Tree} -> Verdict :=> {
	let N := data_t(fix({P, v} => if (is_leaf(v)) { true } else if (is_fork(v)) { is_leaf(v.fst) && P(v.snd) } else { false }))
	let step_eq := pi_t(fn_t(N, N), {ih} => pi_t(N, {n} => eq_t(step_f(ih, n), step_g(ih, n))))
	if (accepts(step_eq, {_ih, _n} => t)) { "Proved" }
	else {
		let r := refute_at(pi_t(N, {n} => eq_t(fix(step_f)(n), fix(step_g)(n))), {_n} => t, 64)
		if let Found(ce) = r { Verdict.refuted(ce.fst) } else { "Open" }
	}
}
```

### Everything is a tree

<!-- example: trees -->
```rust
// Disp compiles to the tree calculus: five rewrite rules over binary trees grown
// from a single leaf `t`. Numbers, functions and tests are all such trees.

test true = t                                     // the leaf itself
test false = t(t)                                 // a stem: one branch up
test (3 == succ(succ(succ(zero)))) = true         // 3 is sugar, and the trees are identical

// Three of the five rules dispatch on the shape of a tree (leaf, stem or fork),
// so any program can take any other apart, with no quoting and no reflection API:

let shape_of := t(t("leaf", {_u} => "stem"), {_u, _v} => "fork")
test shape_of(t) = "leaf"
test shape_of(t(t)) = "stem"
test shape_of(t(t, t)) = "fork"
test shape_of(not) = "fork"
```

### A claim is a test, asked of every tree

<!-- example: claim -->
```rust
// A claim is a program from a witness and a challenge to a Bool. This one says a
// function takes numbers to numbers. It says nothing about trees that are not numbers.

nat_fn := {g, x} => if (NatR(x)) { NatR(g(x)) } else { true }

// `Trees` is every tree there is, smallest first. The honest check searches it for
// a challenge the witness fails, up to a budget.

by_search := Claim.honest(Stream.as_items(Trees))
test by_search(nat_fn, {n} => pair(n, n), 60) = Verdict.refuted(1)

// A failure is final, but running out of budget proves nothing. Open only means
// "no failure so far". This program is wrong on 3, the 65th tree:

sneaky := {n} => if (n == 3) { t(t) } else { n }
test by_search(nat_fn, sneaky, 64) = "Open"
test by_search(nat_fn, sneaky, 65) = Verdict.refuted(3)
test by_search(nat_fn, succ, 150) = "Open"
```

### Proved needs a shortcut

<!-- example: proved -->
```rust
// The stream of trees never ends, so search can never say Proved. A finite list
// of challenges can, when every tree is covered by something on the list:

bool_fn := {v, x} => if (Bool(x)) { Bool(v(x)) } else { true }
test Claim.over(bool_fn, not, [true, false]) = "Proved"

// The cover is a lens: it carries witnesses forward and challenges back. Its
// promise is that a witness passing the pulled-back challenge passes the original.
// That promise is itself a claim, so search can catch a bad shortcut. This one
// sends every tree to `true`, and misses a program that fails only on `false`:

half_bad := {x} => if (x) { true } else { pair(x, x) }
bool_cover := lens({w} => w, {_w, x} => if (Bool(x)) { x } else { true })
bad_cover := lens({w} => w, {_w, _x} => true)
test by_search(Lens.holds(bool_fn, bool_fn, bool_cover), half_bad, 60) = "Open"
test by_search(Lens.holds(bool_fn, bool_fn, bad_cover), half_bad, 60) = Verdict.refuted(false)
```

### Different programs, proved the same

<!-- example: same -->
```rust
// This is what an optimizer needs: two different programs, known to do the same
// thing. Comparing trees is instant, and too strict. These are different programs:

dbl_add := {d2, n} => if (is_zero(n)) { zero } else { add(2, d2(nat_pred(n))) }
test (dbl_step == dbl_add) = false

// Two cases cover every number, zero and one more than some number, and each
// program's recursive call on the smaller number is named by one token. Both cases
// match, so the programs agree on every number:

test eq_by_induction(dbl_step, dbl_add) = "Proved"

// A wrong step disagrees on a case, and the checker returns a number to run:

wrong_step := {d2, n} => if (is_zero(n)) { zero } else { succ(d2(nat_pred(n))) }
test eq_by_induction(dbl_step, wrong_step) = Verdict.refuted(1)

// Whether this reaches the rewrites that matter is the project's biggest open
// question (FOUNDATIONS.md, Q1). Map fusion and strength reduction are not yet
// attempted here. The rules for building shortcuts are the trusted part, and they
// have not themselves been proved sound.
```

The TypeScript and Rust hosts only accelerate these in-language definitions and are validated against them. Five evaluator backends sit behind one ABI and must agree byte for byte, so no single evaluator has to be trusted ([`EVALUATOR.md`](EVALUATOR.md)). Each decision above is argued against its historical precedents in [`FOUNDATIONS.md`](FOUNDATIONS.md).

## Status 🤖

Working today:

- The full pipeline: parser, elaborator, linter (`src/lint/`), and tree-calculus evaluation (`src/`), with the surface grammar specified in [`SYNTAX.typ`](SYNTAX.typ).
- The kernel (`lib/kernel/`): the promoted evaluator-map type system ([`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ)), where every type is a callable `(check, assume)` pair and assumptions and execution modes are composable `Eval -> Eval` morphisms on a minimal 4-field `Eval` (`app`, `resolve`, `eq`, `ext`) with zero custom runtime opcodes, structural/lexicographic totality (plus explicit `PartialFn` with Scott induction), quotients, Cartesian cubical extensions (`Interval`, `Glue`/`ua_line`, `Kan.{coe,hcom}` over `Record`, curried `Pi`, `Path`, `ADT`, `Sigma`, and circle HIT `S1` in `lib/ext/cubical.disp`), stratified cumulative universes (`Type_0..3`), sub-universes/type worlds (`TotalType`, `PureType`, `LinearType`, `FinType`, `SetType`), extensible `Eval.ext` state for substructural/effect/sensitivity/cost types (`lib/ext/resources.disp`), stream-backed refutation (`lib/ext/stream_refute.disp`), self-checking via `raw { ... }`, unified checked stdlib (`lib/*.disp`), and verified `.opt.disp` rewrite guards (`lib/nat.opt.disp`, `lib/list.opt.disp`).
- Machine-checked soundness chain: Lean 4 and Rocq 9 proofs (`proofs/`) verify the pinned seed kernel `T_0` (`seed/seed.disp`), which checks `T_0.5` (`seed/t05/soundness.disp`), which in turn checks `T_1` (`lib/kernel/soundness_cert.disp`).
- The Wasm-0/1 optimization flywheel (`lib/wasm/`, `lib/search/`, `evaluators/wasm-eval/`, `src/opt/store.ts`): tropical-semiring `Score`/`Scorer`/`View`/`Library`/`Refinement`, kernel-certified guarded `Nat <-> U64` views (`strictKernel: true`), representation swaps (`DiffList`, `SnocList`, `BinNat`, cubical `Kan.coe` transport), unboxed multi-op `U64` pipeline fusion, Rust `egg 0.11` e-graph rewriting, `RefinementStore` auto-install, and Tier-2 checker acceleration (`advance_ev`, `seed_engine`, `app_lookup`, `app_put`, `ext_get`, `ext_put`). Next stage (Track F, weaning off the external LLM toward a local Wake–Sleep compressor) is laid out in [`FLYWHEEL_PLAN.md`](FLYWHEEL_PLAN.md).
- Rust evaluator backends (`evaluators/`): `rust-eager` / `rust-eager-native` (default fast checker backend), `wasm-eval` (Wasm-0/1 graded interpreter + Cranelift JIT + `.wasm`/V8 emitter + `egg` e-graph), `rust-ic-net` M0-M2 (materialized interaction net), and `rust-ic-strands` (spatial strand lattice on `tree-net`).
- Earlier archived kernel: [`archive/live-kernel/`](archive/live-kernel/) (the retired two-op trusted core, kept loadable for legacy host tests and website examples).

In progress / next: Track F of the flywheel ([`FLYWHEEL_PLAN.md`](FLYWHEEL_PLAN.md) — 0-LLM Wake–Sleep library compression, Levin search ordering, MAP-Elites evolution, and a tiny local recognition model), plus the native frontend bootstrap ([`research/NATIVE_BOOTSTRAP_PLAN.typ`](research/NATIVE_BOOTSTRAP_PLAN.typ)). Open research risks are tracked as falsifiable questions in [`FOUNDATIONS.md`](FOUNDATIONS.md) §V.

## Getting Started 🤖

Requires Node.js. The Rust backends are optional; the test suite runs without a Rust toolchain.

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
