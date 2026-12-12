# From self-hosting to self-improvement

[GOALS.md](GOALS.md) asks for an optimizer that can eventually improve itself.
The first useful demonstration is a compiler that profiles its own work, finds
a faster implementation of a hot function, proves the replacement correct,
builds a successor that actually uses it, and repeats from that successor.

A compiler that reproduces its own bytes has solved a different problem. Keep
that test too. Fix the inputs to a build, including the selected implementations,
and require identical output. Let search change those inputs between generations.

This is a plan. The exit tests below define progress. An implemented command,
a successful benchmark on one function, or a green legacy test suite alone
doesn't establish a milestone.

## What runs where

* **Cold bootstrap and independent audit.** A small Rust tree evaluator can
  construct the first compiler from readable source. Keep its reference path
  independent of the optimized code it checks.
* **Everyday use.** A standalone Linux x86-64 executable built by Disp runs
  the frontend, kernel, compiler, IO, tests and tools. It checks imports and
  loads applicable verified implementations. Profiling is optional. Ordinary
  builds work offline without Node, Rust, a running optimizer or a model.
* **Search.** Disp runs bounded experiments on the same library, compiler
  and search code. It can run once or continuously. An external model can
  propose algorithms, proofs and search strategies when explicitly enabled.
  A stopped search leaves the last working generation usable.

Preserve readable definitions as the reference. Store faster realizations
with evidence, including guarded replacements in optimization overlays.
Keep proofs, empirical measurements and guesses distinguishable in storage,
in the CLI and at the point of installation.

## One search problem at several levels

Start with [scorers](lib/search/scorer.disp), [refinements](lib/search/refine.disp)
and the [examples of scoring optimizers](lib/search/scorer.test.disp).
A problem specifies the required behavior, admissible evidence, workload,
resources, budget and objective. A candidate is a tree. A run returns the
best admissible candidate so far, its evidence, costs and unfinished work.

For a program, require the specification and minimize measured cost. For an
optimizer, give it previously unseen problems and charge for the search as
well as its answers. One possible objective for optimizer O on problems Lᵢ is

    sum over i of weightᵢ × (search cost of O on Lᵢ + expected usesᵢ × Lᵢ(O(Lᵢ)))

Choose units and weights before the experiment. Retain the individual costs
including verification, failed attempts, memory, compilation, external calls
and training. Compare at equal budgets and record the best solution available
at intermediate budgets. Use the old valid solution as a fallback when one
exists. Record invalidity, exhaustion of resources and incomplete evidence
separately, even when all three prevent promotion.

### A tower of proposers

| Source of candidates | Useful when |
| --- | --- |
| Retrieve certified implementations and similar problems | We have solved something close before |
| Enumerate small typed terms and edits | A local change may suffice |
| Apply laws, equality saturation and proof tactics | Many equivalent expressions are accessible |
| Change algorithms, representations, recursion or storage | The expensive part is structural |
| Use learned templates and local predictive models | Prior runs suggest a promising direction |
| Ask an external model | A new idea or proof is worth the cost |
| Synthesize proposers | A recurring class of problems warrants a reusable strategy |

The scheduler can interleave these. A proposal can include an implementation,
a proof attempt, a transformation, a heuristic or an experiment. For instance,
an external model might discover an accumulator-based traversal. Save the
specific solution, abstract its transformation, discover when to apply it,
and learn to construct the proof. Test the resulting local proposer on new
traversals with the external model disabled.

### A tower of loss functions

Evaluate cheap constraints, small examples, known counterexamples, partial
runs, static estimates, learned predictions and CPU simulations as appropriate.
Use full verification and representative execution to decide what to install.

Two relations matter.

* **Proven bounds.** If a cheap loss is provably at most the final loss for
  every candidate, reaching the incumbent cost rules out strict improvement.
  Use the existing Below relation and staged scoring where that argument
  holds. A prefix of nonnegative costs can supply such a bound. Check the
  assumptions before applying it to a different objective.
* **Predictions.** A model may rank candidates or estimate proof difficulty.
  Preserve an exploration budget for unlikely candidates and model errors.
  An estimate alone cannot establish invalidity or an equivalence proof.

Measure a heuristic by what the whole search achieves with it enabled at a
fixed budget. Include its evaluation cost and track the good answers it
misses. A cheap, rough model can outperform an accurate, expensive one.

## Milestones and exit tests

### A. Finish the native compiler

1. Profile allocation, peak live memory and evaluation cost per file and
   compiler operation. Reclaim temporary work during long evaluations,
   preserving live continuations, compiled roots and constants. Bound the
   work of each candidate and stream large artifacts where possible.
2. Check ordinary imports by default, preserve raw imports and root-file
   semantics, pin automatic type cuts, and apply the incumbent guard on
   imports. Match field resolution, typed lambdas, block-local recursion,
   postfix question marks and verbatim strings. Compare accepted programs,
   rejected programs and exported trees against the reference host.
3. Ground every installable implementation in its original definition.
   Verify the semantic replacement, extraction, intermediate rewrites and
   emitted bytes with the correct constants and calling convention. Keep
   sample-only synthesis experimental. Reject missing evidence, missing
   targets and incomplete runs.
4. Exercise the actual Rust-to-native bootstrap in CI, compare consecutive
   self-builds, run the core and library suites, and include negative tests
   for checks and tampered artifacts. Record per-test costs and memory.

**Exit.** A clean checkout reproduces native builds. All core and library
suites run within bounds, checked imports reject invalid definitions, and
unsupported optimizations fall back to a valid implementation.

### B. Close the first loop

1. Collect function identities, invocation counts, representative arguments,
   allocation and execution costs and the implementation used. Start with a
   real compilation or checking workload. Estimate savings over the expected
   number of uses, including the cost of finding the improvement.
2. Share one route for candidate validation, live installation and embedding
   in the next executable. Save the exact selected artifacts. Recompiling
   with a generic optimized emitter can silently lose a winning strategy.
3. Give each generation an immutable manifest containing source and dependency
   hashes, trust roots, target CPU and ABI, selected artifacts and evidence,
   compiler configuration, parent and experiment records. Keep timing and
   other volatile observations out of deterministic build inputs.
4. Stage a successor separately. Check its fixtures and proofs, rebuild the
   same manifest, and compare hashes. Compare paired runs on disjoint,
   representative workloads with the same cache policy, machine and budget.
   Set a minimum useful gain and noise policy in advance. Preserve the
   incumbent on failure, uncertainty or regression. Atomically switch the
   active generation after validation and support rollback.

**Exit.** Without hand-selecting the winner, a normal compiler finds an
improvement to itself, builds a correct faster successor, verifies the
selected code is exercised and continues search from it. Test the failure
path too. A forced rebuild or deliberately weakened starting point is a
useful fixture, insufficient evidence of improvement over the normal build.

### Running the first experiment

On Linux x86-64, build the ordinary compiler and run its acceptance checks
from the repository root. Use a **new private store** for a new source tree.
The following commands only change the compiler in the experiment's store.

    scripts/bootstrap.sh --verify-fixpoint
    scripts/capped.sh python scripts/native-check.py bin/disp-native
    store=$(mktemp -d)
    DISP_TIMEOUT=3000 scripts/capped.sh python scripts/native-generation.py --compiler bin/disp-native --store "$store"

The active compiler runs [the Disp driver](scripts/native-generation.disp).
It profiles linting the frontend and ranks eligible compiler functions by
cycles. Only functions that ran without trapping are eligible. The driver
tries one change to the hottest eligible function. It prefers caching
results for a pure unary function and otherwise tries replacing the
machine code. Use `--strategy memo` or `--strategy x86` to restrict the
search to one kind. The driver still selects the target. Allow more time
for a replacement because both builds run the verifier.

    DISP_TIMEOUT=3000 scripts/capped.sh python scripts/native-generation.py --store "$store" --strategy x86

The [promotion rules](lib/flywheel/generation.disp) apply to both strategies.

* Caching may change exactly one dispatch bit in the executable. Both
  evaluation workloads must show fewer executions and actual cache hits.
* For a replacement, [the selector](scripts/native-view.disp) checks the
  extracted module against the source tree and resolved definitions. It tries
  a matching accumulator loop, first-order simplification and the original
  module, in that order. Each choice needs a verified rewrite and a checked
  x86 translation. The first one that fits goes to measurement. Replay
  checks the same choice, evidence and compiler bytes. The reference
  bytes must match the incumbent. Arity and constants must match. The body
  must fit its original slot. The host checks that the only change is the
  verified code followed by trap padding. Other code addresses stay fixed.
* The successor must rebuild itself byte for byte, match the incumbent's
  core test output and exercise the selected function without trapping.
  Two directories, tools and flywheel, are reserved for evaluation. Each
  must produce identical output, win at least four of five alternating
  timing pairs and have a median successor/incumbent time ratio at most 0.95.
* The projected savings over 1,000 repetitions of the combined workload
  must exceed the search cost. Set `--expected-uses` before the run to
  change this assumption. The result applies only to these lint workloads.

Inspect `$store/active/manifest.json` and the winner's `experiment.json`.
The following commands run another search from the active compiler and
then restore its parent. A rejected trial returns a failure status and
leaves the active link alone. Its observations under `rejected/` exclude
only that policy and function on that parent. Rollback always goes back
one accepted generation, even after a rejection.

    DISP_TIMEOUT=3000 scripts/capped.sh python scripts/native-generation.py --store "$store"
    python scripts/native-generation.py --store "$store" --rollback

[The Python host](scripts/native-generation.py) runs isolated processes,
reads counters, audits executable bytes, checks the evidence and switches
the active link under a lock. The initial compiler, runtime tree equality,
cache invalidation and reference emitter remain trusted. A compiler built
with `self-build --x86=NAME` writes the raw and checked bodies next to its
output for the audit. A successful build by itself establishes no speedup.

For diagnostics, `disp test --profile` reports per-test timestamps on
stderr. `DISP_ELF_PROFILE=1` writes little-endian 64-bit counters to file
descriptor 3. The first four are emergency sweeps, copying collections,
peak live nodes observed at collection and cache hits. Each compiler view
then reports successful executions, inclusive cycles, bump allocations
and traps. Recycled slots are excluded from the allocation count. Disable
both options for timings. The library job in the manual Tests workflow
runs every library suite in a separate process spread across 12 shards.

### C. Retire the TypeScript optimizer

The automatic compiler, Wasm and x86 optimizers, fast-cache builder and
meta-optimizer launchers use [the same Disp verifier](lib/flywheel/certified_extract.disp)
for extraction. It reconstructs the entry and dependencies, checks the
first-order module and verifies the rewrite. The host still packages
evidence and compares emitted artifacts. An unchecked bootstrap compilation
cannot request a kernel certificate by passing a label.

The [local proposer](lib/flywheel/accumulate.disp) recognizes recursive
unary counting and append-based list reversal. It builds a loop carrying
the partial result. The [replacement checker](lib/flywheel/cert.disp)
compares the original and proposed recurrences before installation.
The offline optimizer measures these candidates even if its static cost
estimate would discard them. Explicit model runs retain their existing
proposal and replay order. These two patterns are hand-written. Learning
a pattern from a successful proposal is still open.

Port the remaining host code for enumeration, equality saturation,
representation changes, counterexample reuse, template mining, cost models,
bounded workers, oracle replay and fast-cache construction. Use the graph
store for content-addressed objects, persistent indexes and provenance.
Separate verified edges from measurements tied to a CPU and workload.
Recheck inputs and payload digests on load and invalidate stale dependencies.

**Exit.** Delete the TypeScript optimizer and automatic compiler. Reproduce
saved experiments offline and load verified winners in fresh native processes.

### D. Delete TypeScript and the old runtime

* Inventory each test and migrate its assertions or explain why the tested
  interface has gone away. Include rejection, generated inputs, file and
  process fixtures, cross-backend checks, tampering, profiling and sharding.
* Port kernel and extension exports, symbolic lifting, lock generation and
  freshness checks. Preserve independent Lean and Rocq builds. Switch the
  fast CI gates and nightly straight evaluation to native tools.
* Finish the Wasm emitter and use external Wasmtime. Supply the tree runtime
  imports for tree programs. Keep the semantics and proof suites. Remove
  the legacy Rust evaluator, Cranelift, egg and Node bindings.
* Give the browser a Wasm build of the Disp frontend, evaluator and tools.
  Replace direct compiler imports in the playground, editor and graph views.
  Verify browser behavior before removing those APIs. Move remaining site
  code, scripts, benchmarks and active research utilities off TypeScript,
  keeping browser glue small. Preserve retired experiments in Git history.

**Exit.** A clean machine without Node or TypeScript can bootstrap, test,
verify, optimize and develop Disp. The independent website build and
playground still work. Audit the repository for remaining TypeScript,
including embedded scripts, before calling deletion complete.

### E. Minimize Rust

Replace the duplicate Rust frontend with a readable tree-expression loader.
Use a small compiler expressed in that representation to load a restricted
Disp subset, then the full frontend. Retain tree allocation, equality,
reference reduction, exact memoization, reclamation and minimal file IO.
Aim for roughly two to three thousand auditable lines. Measure cold build
cost before removing the old bootstrap. A cached image is optional.

**Exit.** Source alone suffices to reconstruct the compiler. Rust has no
full language parser, optimizer, native code generator or production runtime.

### F. Make the two towers programmable

Use one budgeted search loop over problems, proposals, predictions, bounds,
experiments and observations. A scheduler selects the next action, initially
using expected improvement per additional cost plus exploration. Extend the
[search effects](lib/search/eff.disp) with live, replay, local-model and
no-model handlers. Explicitly authorize external commands and limit input,
time, tokens and spend. Log ordered requests, responses and failures for
private replay. Treat responses as untrusted candidates.

**Exit.** Swap any proposer, heuristic or scheduler as a Disp value and
measure its contribution under the same budget. Replay requires no network.

### G. Learn and generate practice problems

Mine recurring successful traces into reusable tactics and proof templates.
Start with simple frequencies and symbolic predictors. Let learned numerical
models compete on the same terms. Generate tasks by composing specifications,
varying representations, mutating counterexamples and seeking disagreements
between models. For hardware research, prefer cheap low-noise experiments that
separate predictions, then investigate large errors shared by all models.
Retain practice problems that improve transfer to independent problems.

**Exit.** With external calls disabled, improve solution quality or solve
more unseen problems under the same total budget. Account for training and
check that the improvement survives fresh problem families.

### H. Improve the whole search process

Apply the same optimizer to programs, compiler transformations, proposers,
loss approximations, schedules, learning procedures and task generators.
Bound recursion by charging every nested run to its parent. Keep an independent
evaluation suite and rotate unseen tasks. Preserve the original objectives,
trusted semantics and verification roots across automatic promotions. Changes
to those commitments require separate review.

**Exit.** Across multiple generations, improve the rate of verified progress
on independent workloads after charging all search and learning costs.
Measure both model-assisted and completely local runs. Retain reproducible
evidence for rejected generations as well as accepted ones.
