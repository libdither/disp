# From self-hosting to self-improvement

[GOALS.md](GOALS.md) asks for an optimizer that can eventually improve itself.
The first useful demonstration is a compiler that profiles its own work, finds
a faster implementation of a hot function, proves the replacement correct,
builds a successor that actually uses it, and repeats from that successor.

A compiler that reproduces its own bytes has solved a different problem. Keep
that test too. Fix the inputs to a build, including the selected implementations,
and require identical output. Let search change those inputs between generations.

## Current result

The [native compiler](lib/frontend/cli.disp) now builds and runs without
the TypeScript compiler or its Rust addon. It can learn a search policy
offline and use the saved policy on new inputs. It also profiles its own
work and promotes or rejects one change to the compiler per invocation.
The [migration map](test/MIGRATION.md) covers the replaced and retired interfaces.

The most recent [transfer experiments](bench/transfer/README.md) separate
three questions that need different controls.

* **Can a learned rule change a new program?** Nine fresh tasks in three
  families [combined two or three equations](bench/transfer/README.md#can-a-generated-function-be-optimized-again).
  On large inputs they beat four fresh guesses per site by 1.76–3.33×,
  including startup and I/O. Smaller inputs showed no qualifying process
  win. [Ten fresh guesses](bench/transfer/README.md#what-did-the-extra-search-cost)
  matched every binary at comparable build cost. On a
  [measured stream of 6,144 requests](bench/transfer/README.md#did-a-real-stream-of-jobs-pay-for-training),
  training and reuse saved 312 seconds over ordinary compilation but
  took 111 seconds more than ten guesses. We also
  [replayed the installed proofs](bench/transfer/README.md#replaying-the-installed-proofs)
  from source in fresh processes without the training history.
* **Can a policy reduce search time?** The [emitter study](bench/transfer/README.md#what-changed-automatically)
  found identical machine code and constants on six additional optimizer
  functions. Ten commands across five rounds took 607.80 s with full
  search and 527.49 s including learning. This assumes a packed compiler.
* **Can a compiler improve a successor?** An [automatic trial](bench/transfer/README.md#does-the-compiler-improve-itself)
  enabled lexer caching. The successor beat its parent on 10 of 13 new
  lint directories on two cores. It rejected a replacement lexer built
  with the learned emitter choice and then rejected parser caching. The
  three trials cost 1,406.93 s. That projects to 314–317 sweeps to
  break even before charging the emitter training. We measured 15 per core.
  The new compiler showed no qualifying gain on three optimization commands.

The [earlier study](bench/recursive-methods) used the [recursive-method
fix](https://github.com/libdither/disp/commit/5e0ad568f3b1599c6b95955ee58049de9118364a).
A clean bootstrap and a packed optimizer rebuilding itself produced the
same optimizer bytes. With no model and an empty executable search path,
the learner kept all six passes and chose one emitter. It found identical code and constant
tables faster in **55 of 55 paired searches** across eleven functions.

| Evaluation | What was timed | Median paired saving | Wins |
| --- | --- | ---: | ---: |
| [Four held-out functions](bench/recursive-methods/recursive-study.json) | Searches used to decide promotion | 7.97 s per batch | 20/20 |
| [Four additional functions](bench/recursive-methods/confirmation.json) | Fresh commands after promotion | 11.58 s per command | 20/20 |
| [Three optimizer functions](bench/recursive-methods/optimizer-targets.json) | Fresh commands after promotion | 18.13 s per command | 15/15 |

The first saving sums the four per-function medians. The other two use
the median of five whole-command differences. The experiment cost 248.84 s,
including the optimizer build, and would pay for itself after 32 batches
like the first. The runner checked that none of these eleven functions had
been used for training or validation. These are repeats on known benchmark
sets using fresh state. Repeating the study adds no independent examples.

In [two compiler trials](bench/recursive-methods/compiler-trials.txt), caching
the lexer won all ten comparisons. It cost 303.64 s and saved 1.196 s per
pair of lints, for a projected payback on pair 254. The successor used
the learned policy to find replacement lexer code. Both workloads fell
short of three savings of at least 5%, so it kept the cached lexer. The
rejected search cost another 653.17 s. Each payback estimate covers one
promoted change. The study did not track enough subsequent uses to measure
an actual return.

[Reproduce the experiment](#running-the-experiment) or see
[the first build and its follow-ups](#what-happened-in-a-clean-build).
Generating new algorithms and learning new loss functions are still open.

## What runs where

* **Cold bootstrap and independent audit.** A small Rust tree evaluator can
  construct the first compiler from readable source. Keep its reference path
  independent of the optimized code it checks.
* **Everyday use.** A standalone Linux x86-64 executable built by Disp runs
  the frontend, kernel, compiler, IO, tests and tools. It checks imports and
  loads applicable verified implementations. Profiling is optional. Ordinary
  builds work offline without Node, Rust, a running optimizer or a model.
* **Search.** Disp runs bounded experiments on the same library, compiler
  and search code. Today each invocation makes one decision. An optional
  external process can suggest a policy from a fixed vocabulary. Longer
  campaigns and model-generated proofs and transformations remain goals.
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
DISP_TIMEOUT=2400 scripts/capped.sh python scripts/optimizer-study.py "$compiler" "$work/study" \
  --rounds=1 --confirm --confirm-optimizer
state="$work/study/state"
(
  export DISP_NATIVE="$work/study/optimizer"
  bin/disp opt --recursive --state-dir="$state" --info
  bin/disp opt --recursive --state-dir="$state" --target=lib/nat.disp:Nat.halve
  bin/disp evolve --state-dir="$state"
  bin/disp evolve --state-dir="$state" --info
  bin/disp evolve --state-dir="$state"
)
```

[The study](scripts/optimizer-study.py) defaults to two predeclared sets of problems,
writes `report.json` after each, checks the paired measurements, and reloads
each promoted policy in a fresh process. The commands above reuse the
study's packed executable to avoid compiling the optimizer twice. The optimizer runs with an empty executable search path.
The study charges the optimizer build to the first experiment. Use
`--packed --setup-ns=N` to account for a previously timed optimizer build.
The example runs just the first set. After a promotion, `--confirm` compares
the saved policy and full search in fresh processes, verifies the code and
constants and writes `confirmation.json`. The `--confirm-optimizer` flag runs
the same comparison on three functions in the optimizer itself and writes
`optimizer-targets.json`. Omit `--rounds=1` to also try a second policy.
Each `evolve` invocation runs one compiler trial. Exit 1 with a recorded rejection means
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
accepts `--llm=COMMAND` with repeated `--llm-arg=ARG`. Use a trusted local
command. It runs with the caller's permissions and receives the request
and training traces on stdin. It has 20 seconds to return one policy on
stdout. Set any token and spending limits in that command.
The default rule starts with `*`. Order passes from `BOIEAL` (base, optimize,
inline, e-graph, accumulator, linear memory), then `/`, then emitters from
`RXM` (raw, optimized, memoized). For example, `*BOIEAL/X` tries every pass
with the optimized emitter. A rule such as `,2BA/X` overrides the default for
binary functions. The response can only propose a policy. Disp retains
control of verification, scoring and promotion. Use `--replay=RESPONSE_ID` to reuse the recorded answer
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
  If the full search finishes with no compatible replacement, record the
  cost and skip that slot for this parent on the next launch. A build
  error or failure to reproduce an inherited replacement stops the trial.
  An interrupted search leaves its slot eligible.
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

Those policies select from a fixed vocabulary. The next experiment tests
whether a discovered equation can yield a different implementation of
a previously unseen recursive program.

### What happened in a clean build

The [two search rounds](bench/recursive-study.json) and [first two compiler trials](bench/compiler-trials.txt)
used [these sources](https://github.com/libdither/disp/commit/933dbfffef7bdd5387a6fdcaf586814a8f1d4a7d).
The compiler reproduced itself and built the optimizer used for both studies.
All five pairs for each task ran on one CPU with alternating order, no model
and an empty executable search path. Each decision assumes 1,000 future uses
of the indicated batch. These are measurements on one machine.

| Change | Decision | Experiment cost | Saving per batch | First profitable batch |
| --- | --- | ---: | ---: | ---: |
| Keep all six passes and use the optimized emitter alone | Promoted | 176.70 s | 5.927 s | 30 |
| Restrict the passes to base and accumulator | Rejected | 52.33 s | No reliable gain | — |
| Memoize the compiler's lexer | Promoted | 215.91 s | 0.727 s | 297 |
| Replace that lexer's x86 code using the learned policy | Rejected | 626.92 s | No reliable gain | — |

The first batch is one search each for `Nat.halve`, `Nat.min`, `st_mem` and
`raw_str_concat`. All 20 paired searches were faster and returned identical
code and constants. The cost includes 84.84 s to build the optimizer.
The narrower policy won four of five pairs on `raw_assoc_lookup`, but only
two saved at least 5%. That ended the second trial at its first held-out function.

The compiler profiled `lib/frontend` and chose both the target and the change.
Its evaluation batch is one lint of `lib/tools` and one of `lib/flywheel`.
Memoization halved lexer executions on both evaluation sets and won all ten
pairs. The successor reproduced the Lean and Rocq exports and the browser
image. It also ran the next trial, which produced verified code but won
only two and three pairs respectively. The memoized parent remained active.
The text records begin with the trial ID, parent manifest ID and candidate
binary digest, followed by the native measurements.

Savings are sums of paired median differences. Break-even uses the exact
nanoseconds before rounding and charges each experiment separately. Including
both rejections, these four experiments cost 1,071.86 s. Reuse is a forecast.
The measurements show one improvement at each level. Sustained progress
across generations remains open.

A subsequent attempt to replace `lint_source_body` found no compatible
body. At that point the builder signalled an error before it wrote a
trial. That separate attempt used 475.64 s of wall time and is excluded
from the four completed trials. It exposed the need to record an
unsuccessful search so the next run can move on.

### Does the policy help a fresh process?

The [additional check](bench/confirmation.json) used a copy of the saved
state after the search rounds. It compared the full search and the saved
policy on four more functions that were absent from the history. Each pair
launched two fresh processes, each solving the entire batch. Every run
returned identical code and constant tables. These observations were
collected after selection and are separate from the promotion costs.

| Task | Full search median | Saved policy median | Wins |
| --- | ---: | ---: | ---: |
| `Char.is_ws` | 1.38 s | 0.68 s | 5/5 |
| `at_eof` | 11.02 s | 5.67 s | 5/5 |
| `Nat.max` | 3.51 s | 2.08 s | 5/5 |
| `raw_nth` | 2.22 s | 1.05 s | 5/5 |
| Complete command including loading, checks and artifact storage | 25.28 s | 15.99 s | 5/5 |

The median paired saving for the complete command was 8.43 s. That is
the median of five differences, which can differ from the difference
between two medians. Repeating this check measures reproducibility on
those same four examples. It cannot establish transfer to more problems.

### A second build

A [fresh build](https://github.com/libdither/disp/commit/2cd15faa01d4b2772781154c57037626f0b37791)
repeated the first [policy search](bench/repeat/recursive-study.json) on
the same split. It chose the same policy, won all 20 comparisons with the
same artifacts and saved 8.596 s per batch. It cost 241.59 s including
setup, so it would pay off on batch 29.

In [three automatic compiler trials](bench/repeat/compiler-trials.txt),
the lexer cache won all ten pairs again. It cost 272.33 s, saved 1.072 s
per pair of lints and would pay off on batch 255. The successor rejected
the smaller lexer after inconsistent timings. It then tried a parser cache
and rejected it before timing because the tools workload had no cache hits.
Both rejections are in the history. All four decisions cost 1,417.60 s.

The [fresh-process check](bench/repeat/confirmation.json) used the promoted
compiler for both policies on the same four additional functions. The saved
policy won all 20 comparisons again, with identical code and constants.
Complete commands took a median 29.93 s and 21.00 s respectively, with a
paired saving of 11.43 s. The repeated measurements use the same eight
functions and add no new independent problems.

### Searching the optimizer's own code

The saved policy from the second build also ran on three new targets.
An initial attempt stopped before any timing because the extractor counted
zero parameters for a recursive method. The frontend introduces a short name
for the method inside the recursion. [The fix](https://github.com/libdither/disp/commit/5e0ad568f3b1599c6b95955ee58049de9118364a)
makes both the extractor and verifier substitute the bound self variable
before counting parameters. We kept all three targets and the same policy.

The promoted compiler built the revised optimizer. In this [exploratory
check](bench/repeat/optimizer-targets.json), both policies ran in that
same executable. Code and constant tables matched in all 15 comparisons.

| Task | Full search median | Saved policy median | Wins |
| --- | ---: | ---: | ---: |
| Rank a pass or emitter (`Policy.rank`) | 2.63 s | 1.20 s | 5/5 |
| Check a search result (`Search.won`) | 1.88 s | 1.16 s | 5/5 |
| Select a compiler change (`generation_choose`) | 35.24 s | 18.14 s | 5/5 |
| Complete command | 58.03 s | 40.04 s | 5/5 |

The median paired saving was 18.21 s per complete command. The optimizer
found the same implementations of its own functions in less time. The
check did not install these functions or use their timings to select a
policy.

### C.1. Transfer a proved transformation to another program

[`opt --recursive --derive`](lib/flywheel/derive/cli.disp) uses the same
budgeted search loop. It enumerates equations over calls, constructors
and variables. A successful proposal constructs a worker, proves the law
and the worker invariant in the kernel, then competes on measured native
execution time. A separate validation program must also benefit before a
new equation can guide a fresh process. The archive retains measurement
receipts. Every new use requires a new proof.

The [transfer study](bench/transfer/README.md) withholds entire classes of
programs from training. It compares a frozen history against the compiler,
equal-budget discovery, four attempts and exhaustive discovery. Keep the
first two cohorts separate from later changes to the learner. Both met
the original transfer criterion. Four fresh attempts also found the
same code on both. The added numeric examples test a harder equation
and exposed a regression when two rules competed for the same cases.

The revised [selector](lib/flywheel/derive/selector.disp) learns which
structural features distinguish successful equations. A separate
[observation proof](lib/flywheel/derive/observe.disp) lets a caller keep
only a needed part of an accumulator. This is a fixed proposal available
to both searches. Attribute a speedup to the history only when it also
beats the corresponding empty search.

On [twelve new tasks](bench/transfer/results/final/followup.json) the
revision beat equal-budget search in native execution time on seven
programs, including three where it also beat four fresh attempts. Three
whole processes cleared the same threshold against equal-budget search.
The selector found all ten changes that exhaustive search found. The
best single [saved consumer rule](bench/transfer/results/final/fixed.json)
found four. A [new training run](bench/transfer/results/final/reversed.json)
with the order reversed within each split reproduced all twelve binaries.
No compiler wall-time advantage has been established.

The next tests separate new programs from new combinations of
[structural features](lib/flywheel/derive/selector.disp). Changing the
[argument order used for induction](lib/flywheel/derive/reify.disp) let
the kernel accept more workers. On [nine new programs](bench/transfer/results/ordered/challenge.json)
the same saved examples then won five native and three process comparisons
against both the ordinary compiler and one fresh attempt. Two also beat
four fresh attempts in native time. All nine matched exhaustive search.

An equivalent worker [repeated a subtree exponentially](bench/transfer/README.md#when-a-correct-rewrite-repeats-work).
[Sharing recursive results](lib/flywheel/derive/share.disp) fixed that
timeout while retaining [88 earlier binaries](bench/transfer/results/shared/retention.json).
It was a compiler fix. The ledger was unchanged.

The [next eight tasks](bench/transfer/results/shared/sharing.json) gave
four native wins, including two over four attempts, and one process win.
On [six tasks over real source files](bench/transfer/results/shared/corpus.json)
the figures were three, one and zero. Both sets missed a harder test
of transfer. Each needed two wins apiece in two previously unseen
consumer profiles at least two features from training and validation.
In each set, only one profile qualified. Keep these misses visible
alongside the earlier results in the [report](bench/transfer/report/index.html).

The [direct library scan](bench/transfer/results/final/inventory.json)
found no advantage over one fresh attempt among eighteen definitions.
Two failed extraction and twelve exposed no eligible site. Among
[24 distinct compositions](bench/transfer/results/final/pairs.json) of
existing list functions, learning helped four native functions and two
complete processes. Four fresh attempts matched all 24 binaries.

The [broader scan of 151 unchanged definitions](bench/transfer/README.md#unmodified-callers)
found no advantage from learning. Of 76 definitions processed by both
searches, 66 input graphs were new to the study. Only one of those
66 received a proposal. The next experiment should separate extraction
failures from gaps in worker synthesis. Hold back entire modules while
developing those changes. Record the costs of loading, proving and
executing separately. Measure useful new code only on untouched callers.

The [newer tests](bench/transfer/README.md#changing-the-program-the-representation-and-the-compiler)
require a win in both representations or both source forms of the same
task. Of eight tasks over two encodings, six won in native time against
one fresh proposal and three against four. Moving a condition across
a call exposed six new pairs, all matched by four proposals. Composing
two functions helped four of ten pairs against one proposal. No pair
which the previous compiler had left completely untouched met the
stricter transfer criterion.

[Continuing search on a new worker](lib/flywheel/derive/sites.disp)
lets the same equations apply repeatedly. The first test completed six
of nine chains. Carrying independent helpers in the proof fixed the
three deeper chains. Replaying those programs earns no transfer credit.
The [fresh tasks](bench/transfer/windows/cases.py) use a shrinking queue,
a repeated phrase and a clock ramp. The new compiler used one guess
per site and found all nine solutions on 21 proposals. All nine began
with the same rule at rank ten in the fresh order. The next step varied.
A fixed sequence recovers at most three. On a small input the cheaper
ordinary build can still be preferable.

[Proof strategies](lib/flywheel/derive/proof_study.disp) can be learned
alongside the equations. A saved template still needs fresh checking on
the exact reconstructed goal. In [14 held-out cases](bench/transfer/results/proofs.json.gz)
the proof guide restored 21 obligations but failed to save build time.
Keep training opt-in. Manually enabling verified native execution of
proof search and the symbolic evaluator sped up 10 of 14 complete builds
under the same proof strategy. Two automatic trials to improve those
routines further were rejected. Report all three interventions separately.

The grammar and proof tactics are still supplied by the programmer.
Proof construction and checking dominate search time on these examples.
The open questions are whether learning can reduce that cost, discover
other representations, and improve independent workloads over successive
rounds. A benchmark win here does not establish end-to-end correctness
of the backend or competition with optimized C.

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

The [lifetime experiment](research/LIFETIME_OPTIMIZATION.md) scores a
sequence of requests, including the cost of changing the optimizer itself.
The [local pilot](bench/lifetime/README.md) applies that loss to filter fusion.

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
