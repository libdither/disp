# When does a saved optimization transfer?

This is a test of reuse across **program structures**. An example is a complete
function and its transitive dependency graph. Different data for the same
function do not add examples.

## Question

Can a learner trained only on linear list traversals make new native programs
faster, including programs with different recursion, result types and control
flow? How much of that result comes from the saved state?

* Training sees ordinary Disp definitions with at most one recursive result
  on any one execution path through a step. Validation uses separate linear
  programs. Both use lists as input and output.
* Hold back entire groups. Include branching tree traversals, arithmetic
  reductions and programs with multiple dependent computations. Include
  tempting false equations and programs already doing linear work. Keep
  unsupported programs, declines, failures and losses in the denominator.
* Test both small and large inputs, including empty and adversarial shapes.
  Compare full values with independently implemented oracles. The input
  generators and oracles stay outside optimization. Do not give the learner
  answers, names as features, handwritten targets or benchmark-specific emitters.
* Freeze the learner, learned state and evaluation protocol before measuring.
  Evaluate in new processes. Exclude any duplicate extracted program, including
  aliases. Do not train on a test outcome. A suite used for debugging becomes
  development data. Use fresh confirmation tasks for subsequent changes.
* The programmer knows the broad categories. This is a controlled shift in
  structure, not an independently administered blind benchmark.

## Controls and success criteria

Compare the ordinary optimizing compiler, the same search with an empty store
and the frozen learner. Give both searches the same trial and time limits.
Also run discovery without the tight trial limit. This distinguishes the
ability to find a solution from the cost of finding it. Report any equivalent
cold solution. A cold solution which matches the learned one counts as a tie
on runtime. Record training cost separately from per-program search, compilation
and execution. No external model or target-specific helper may run during replay.

Require exact agreement and successful checking for every installed candidate.
Sample tests alone cannot authorize a change. Recheck the learned evidence
against the actual extracted function. Test near misses and corrupt evidence.
State where machine-code, runtime and proof assumptions remain.

The primary per-program statistic is the median paired execution-time ratio
on the larger workload, over at least nine interleaved pairs. A win needs a
ratio of at least 1.20 and a faster candidate in at least 80% of pairs. Credit
transfer only when the learned state improves runtime over equal-budget fresh
search or reduces the work to reach the same verified solution. Report the
two effects separately. Require wins on at least two different withheld groups,
with at least two independently written tasks per successful group. Include a
negative control and report all results, not just winners. Speed against
unrelated C/Rust implementations is a separate question.

## Fixed design for this run

The optimizer sees three unary training functions and three independent
validation functions. A training measurement is the median of three native
runs over four lists of lengths 0, 2, 64 and 160. A rule needs at least a
1.20× improvement on both code identities. Validation may reject the
decision. Its measurements cannot suggest another rule. No C, Rust, model,
generated answer, or timing probe participates in choosing a rewrite at test
time. Search is deterministic given the stored equations and extracted code.

The development fixtures, unit tests and scratch probes do not count as
held-out examples. Development includes a simple left fold over chunks, a
pair of list consumers, a renamed alias and a punctuation variant. The
programmer built the search space knowing that associativity, fold order
and moving work out of an accumulator are useful. The learner has to find
the actual terms, rebind them and construct a proof for every new worker.

Freeze the packed optimizer, source digest, learned history, harness and this
protocol before benchmarking. Record individual source hashes for the test
programs. Report a first suite and a later confirmation suite separately.
They share a frozen optimizer. Any implementation fix prompted by a measured
task retires its suite to development.

* Use the optimizing compiler (zero proposals), a fresh search with one
  proposal, a frozen search with one proposal, a fresh search with four
  proposals and a fresh exhaustive search. A proposal is a candidate
  derivation at a distinct call site. Report the number of sites, total
  attempts, ranks, failed proofs and elapsed time. The per-site limit and
  whole-command search deadline are identical in each paired comparison.
  Apply the same deterministic candidate ordering and size tie-breaker.
* The empty order favors one operator, a right-associated tree and
  unchanged operand order. Try a proof without extra lemmas first.
  A compound proposal can include a supporting law. The saved history
  moves previously validated terms to the front, including as support
  for new conjectures. All terms still require verification. Exhaustion
  means 192, 216 or up to 386 admissible proposals per site, depending on
  the expression. A fuel limit of 512 covers all of them.
* Include at least two examples of each of branching input, numeric results
  and dependent computations. Include negative controls. Report unsupported
  tasks in the counts. Each group is a statement about the relationship to
  training and can involve more than one change.
* Run each distinct artifact with ordinary stdin/stdout and with the native
  timer. Compare every output byte, including on adversarial inputs.
  Interleave competitors in randomized, balanced order on one logical CPU.
  Use at least nine pairs on each timed size. The primary endpoint is the
  native function's TSC ticks. Also measure whole-process time without
  timing instrumentation, including startup and encoding/decoding.
  Byte-identical executables share measurements. Equal program graphs
  always count as ties. Do not drop a run because it is slow.
* Record the cost of learning, extraction, candidate search including
  proof checks, emission, and end-to-end compiler invocations. Report
  same-budget gains separately from wins against the compiler. A *causal*
  win requires beating the fresh search at equal fuel as well as the
  compiler. Require two such wins in each of two withheld groups.
  The stronger controls test whether larger budgets erase that advantage.
