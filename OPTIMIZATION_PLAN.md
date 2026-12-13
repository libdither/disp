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

### Running the experiment

On Linux x86-64, [the launcher](bin/disp) bootstraps from source and caches
the resulting compiler. The first optimization command also builds the
optimizer into the executable. Use a fresh, private directory on a
local filesystem. The driver executes compiler images from it. The content
hashes catch changes to saved objects. They do not authenticate a directory
supplied by someone else. Keep the directory to inspect evidence, run the
successor or roll back.

```sh
work=$(mktemp -d)
compiler=$(bin/disp --compiler-path)
DISP_TIMEOUT=2400 scripts/capped.sh python scripts/optimizer-study.py "$compiler" "$work/study"
state="$work/study/state"
(
  export DISP_NATIVE="$work/study/optimizer"
  bin/disp opt --recursive --state-dir="$state" --info
  bin/disp opt --recursive --state-dir="$state" --target=lib/nat.disp:Nat.halve
  bin/disp evolve --state-dir="$state" --strategy=memo
  bin/disp evolve --state-dir="$state" --info
  bin/disp evolve --state-dir="$state" --strategy=x86
)
```

[The study](scripts/optimizer-study.py) runs two predeclared sets of problems,
writes `report.json` after each, checks the paired measurements, and reloads
each promoted policy in a fresh process. The commands above reuse the
study's packed executable to avoid compiling the optimizer twice. The optimizer runs with an empty executable search path.
The study charges the optimizer build to the first experiment. Use
`--rounds=1` for just the first set, or `--packed --setup-ns=N` to account for
a previously timed optimizer build. Exit 1 with a recorded rejection means
the incumbent survived. An error without a decision needs investigation.
A second attempt on the same held-out inputs is no longer a blind test.

One round is also available directly. Choose different functions for each
subsequent evaluation. Keep all three groups disjoint within a round.

```sh
bin/disp opt --recursive --state-dir="$work/other" \
  --train-target=lib/raw_util.disp:raw_len \
  --train-target=lib/raw_util.disp:raw_nat_add \
  --validation-target=lib/raw_util.disp:raw_rev \
  --validation-target=lib/list.disp:reverse \
  --heldout-target=lib/nat.disp:Nat.halve \
  --heldout-target=lib/nat.disp:Nat.min \
  --time-ms=600000 --fuel=4096 --expected-uses=1000
```

### C. Learn a search strategy in Disp

[One search loop](lib/search/trial.disp) runs a problem with three functions.
One proposes candidates, another predicts their order, and the judge rejects a
candidate or returns a measured loss and evidence. A judge can ask the same
loop to solve a smaller problem. Children share the remaining fuel and the
absolute deadline. An exhausted or interrupted search cannot promote a winner.
The deadline is checked between operations. Keep the outer process cap for a
single operation that fails to return.

There are three different decisions in [the experiment](lib/flywheel/transfer.disp).

1. For one function, [search](lib/flywheel/strategy.disp) for a small verified
   x86 implementation. Check the original definition, extracted module,
   rewrites, emitted bytes, constants and calling convention. Run sample
   comparisons too. Score valid implementations by code size in bytes.
2. For a set of functions, learn a cheaper way of doing that search. Generate
   [policies](lib/flywheel/policy.disp) from the arities and winning passes and
   emitters on the training set. A policy can order or omit work and specialize
   by arity. Reject it if it changes the reference artifact on training or
   validation. Rank survivors by measured search time. Freeze one choice
   before trying the held-out tasks.
3. On each unseen function, alternate the incumbent and challenger over five
   pairs. Check that they produce the same artifact. After the first
   generation, compare against the full search too. Reset memoization and
   collect temporary trees before each measurement. Time construction,
   ranking, verification and emission. Charge setup, training, validation
   and the transfer experiment against expected reuse.

Promotion requires at least four wins and three savings of at least 5% on
**each** held-out task. Sum the per-task median savings and multiply by
expected uses. This must exceed the discovery cost. The use count is a
prediction. Report break-even as well as the decision. A search-time
improvement says nothing about execution speed of the identical output.

[The archive](lib/flywheel/archive.disp) records problem fingerprints,
measurements, policies, parents and decisions. An alias of a previously
seen first-order module cannot become a new held-out task. Applying a saved
policy to a new target still requires verification and falls back to a full
search if it finds no admissible solution. An arbitrary new function may
have a smaller solution outside the learned subset. Use `--out=FILE` on one
target to save the body and its `.constants` companion. Use `--rollback` on
the policy command to restore its parent.

An external model is optional. [The adapter](lib/flywheel/recursive.disp)
accepts `--llm=COMMAND` with repeated `--llm-arg=ARG`. It sends the request
and training traces on stdin. The command must return one policy on stdout.
The default rule starts with `*`. Order passes from `BOIEAL` (base, optimize,
inline, e-graph, accumulator, linear memory), then `/`, then emitters from
`RXM` (raw, optimized, memoized). For example, `*BOIEAL/X` tries every pass
with the optimized emitter. A rule such as `,2BA/X` overrides the default for
binary functions. The model gets no authority to change the verifier, loss
or acceptance rule. Use `--replay=RESPONSE_ID` to reuse the recorded answer
offline. Replay checks the request digest. The [integration tests](scripts/test-native-optimizer.py)
use a local command to exercise this interface without sending data to a service.

### Improving the executable

[The generation driver](lib/flywheel/compiler.disp) profiles linting the
frontend. It chooses a hot compiler function that ran without traps. The
default strategy considers memoization and verified x86 replacement.
`--strategy=memo` and `--strategy=x86` restrict the kind of change. Both
leave target selection to the compiler.

* Memoization may change one dispatch bit. Both evaluation workloads must
  show cache hits and fewer executions.
* For x86, [the selector](scripts/native-view.disp) uses the active search
  policy and the same checked search. The candidate must have compatible
  arity and constants and fit the original slot. [The auditor](lib/flywheel/elf_audit.disp)
  checks the bytes, trap padding and the rest of the executable.
* Rebuild the successor from itself, compare all bytes, and require the
  same core test output. Check that the selected code actually ran without
  trapping. Time five alternating pairs each on linting the tools and
  optimizer directories. Require output parity, the same win thresholds and
  enough expected reuse to repay the experiment.
* [Recheck stored evidence](lib/flywheel/evidence.disp) on load. Validate
  compiler, source inputs and CPU. A rejected child leaves the old pointer
  intact. A fresh `evolve` dispatches to the active compiler.
  `evolve --rollback` restores its parent. The compiler and policy pointers
  are separate. Normal builds outside this directory are unaffected.

These are bounded experiments. The learned policies select from a fixed
vocabulary. Synthesizing new transformations, learning better predictors
for different objectives, and demonstrating sustained progress across new
problem families remain open.

### What happened in a recorded run

The [two search rounds](bench/recursive-study.json) and [two compiler trials](bench/compiler-trials.txt)
used the same state directory. The starting optimizer's SHA-256 is in the
report. This run predates a diagnostic change for a duplicate memoization flag.
It used no model and no executable search path. All numbers are elapsed time
on one machine. Each row assumes 1,000 future uses of the indicated batch.

| Change | Decision | Experiment cost | Saving per batch | First profitable batch |
| --- | --- | ---: | ---: | ---: |
| Keep all six passes and use the optimized emitter alone | Promoted | 293.26 s | 7.962 s | 37 |
| Further restrict the passes to base and accumulator | Rejected | 65.25 s | No reliable gain | — |
| Memoize the compiler's lexer | Promoted | 293.41 s | 1.499 s | 196 |
| Replace that lexer's x86 code using the learned policy | Rejected | 558.59 s | 0.102 s on one workload only | — |

The first batch is one search each for `Nat.halve`, `Nat.min`, `st_mem` and
`raw_str_concat`. All 20 paired searches were faster and returned identical
code and constants. The cost includes 174.92 s to build the optimizer.
The narrower policy won only three of five pairs on `raw_assoc_lookup`.
That ended the second trial at its first held-out function.

The compiler batch is one lint of `lib/tools` and one of `lib/flywheel`.
Training used `lib/frontend`. Memoization halved lexer executions on both
evaluation sets and won all ten pairs. That compiler rebuilt the browser
image. It also ran the next trial, which produced verified code but missed
the gain threshold on `lib/tools`. It kept the memoized parent. The text
records begin with the trial ID, parent manifest ID and candidate binary
digest, followed by the native measurements.

Savings are sums of paired median differences. Break-even uses the exact
nanoseconds before rounding and charges each experiment separately. The
two rejections also consumed time. Including both in the total makes
the four experiments cost 1,210.50 s. Reuse is a forecast. These runs do
not establish an improvement on every function or sustained gains over
many generations.

### D. Retire the TypeScript compiler and old runtime

The root TypeScript compiler, its package and Vitest harness, and the Rust
evaluator with Cranelift, egg and the Node addon have been removed. The
[regression map](test/MIGRATION.md) lists the replacements and the retired
interfaces. The [CI workflow](.github/workflows/test.yml) builds the Rust
seed, checks consecutive native self-builds, runs every library and checked
source suite, and tests the command line, executable targets, optimizer
and proof exports. [Nightly](.github/workflows/nightly.yml) uses a compiler
without optimized views. [Independent proof checks](scripts/verify-proofs.sh)
rebuild Lean and Rocq from the native exports.

The [browser worker](website/src/lib/disp/native.ts) loads a snapshot of the
Disp frontend and kernel into a separate small Wasm tree evaluator. Refresh
the snapshot with [the packager](scripts/web-compiler.py) when the source
changes. Node and TypeScript remain in the website build, editor, supporting
scripts and separate experiments. Python still runs test orchestration and
proof generation. The application language migration is incomplete.

**Exit.** Bootstrap, check, compile and optimize without Node. Preserve
independent web and proof builds. Track remaining TypeScript separately
until the editor, website, tooling and active research can drop it too.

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
