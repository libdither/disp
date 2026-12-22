# One loss for a self-improving optimizer

This is the design and acceptance test for the programmable search, practice and
self-improvement parts of the [optimization plan](../OPTIMIZATION_PLAN.md)
(originally Section F of the [earlier two-Spark plan](https://github.com/libdither/disp/blob/3384c72e682a620d7b54767fa4f20e4f5882d99c/OPTIMIZATION_PLAN.md#f-make-the-two-towers-programmable)).
The question is what to change in an optimizer when every change, including
thinking about the change, costs something.

**Serve a sequence of external requests correctly at the lowest total cost on
a specified machine.** Start with one program that produces an answer and the
program to call next. The successor can be the same program. Its representation
includes the knowledge it keeps. An optimization can change a single definition,
two cooperating definitions, a learning rule, or the entire program.

## The experiment owns the loss

Fix the machine, admissible evidence, resource limits and distribution of
request sequences before comparing agents. A job contains a public request and
a private judge. The request can include a specification, budget, reference
implementation, expected use and feedback already available from previous jobs.
Keep later requests, test inputs, realized use counts not yet observed, private
judges and evaluation state out of the program's reach. Passing an inspectable
scorer containing the exam to a reflective agent would give away the exam.

At step $t$ the runner applies $P_t$ to $(P_t,x_t)$ and meters the
work $w_t$. It receives an answer $a_t$ and successor $P_{t+1}$.
For a finite episode the remaining loss is

$$
L_t(P_t) = w_t + J_t(a_t) + L_{t+1}(P_{t+1}), \qquad L_{T+1}=0.
$$

Use [Score](../lib/search/scorer.disp), with zero for the empty sequence and
infinity for invalid service. A paid failed attempt can still end in a valid
answer using the last verified fallback. A failed attempt cannot authorize an
unverified delivery. Reject a broken successor or a breached hard limit. Keep
the last good state available after any rejected installation.

The evaluator and meter, the kernel, and the environment that supplies and
judges jobs stay fixed. Everything the agent does to solve problems belongs
inside the comparison. Start with a hard storage limit and a deadline per
request. That lets us ask whether remembering a fact saves computation
without choosing a conversion rate between bytes and steps.

Here is the small pure version tested on the [reference machine](../lib/search/evaluator_machine.disp).
The runner is responsible for validating replies and enforcing resource limits.
`Scorer.on` adds the cost of running the agent. The judge bills the result.
The rest of the sequence is itself a scorer of the reply.

```disp
open use "lib/surface.disp"
open use "lib/search/scorer.disp"
open use "lib/search/evaluator_machine.disp"

let rec lifetime := {run, jobs, p} =>
    if (jobs.is_nil) { Score.ok(0) }
    else {
        let (request, judge) := jobs.head
        let rest := {reply} => {
            let here := judge(reply.fst)
            if (Score.is_ok(here)) {
                Score.add(here, lifetime(run, jobs.tail, reply.snd))
            } else { Score.inf }
        }
        Scorer.on(run, [pair(pair(p, request), rest)], p)
    }

let in_context := {loss, plug} => {candidate} => loss(plug(candidate))
```

### What counts as work

- Use one unit per comparison. Start with deterministic machine steps. For a
  native trial report complete command and execution costs separately from
  reference steps. Preserve raw measurements. Attempt and proof instruction
  counts help diagnose where work went. They omit other costs.
- Charge proposal, prediction, scheduling, internal experiments, practice,
  loading, reconstruction, failed branches, proofs, checking and installation
  exactly once. Charge nested work to its parent. Measure work before, inside
  and after the search loop. In [the trial interpreter](../lib/search/trial.disp)
  proposal and ranking precede attempt accounting. Counting just those
  attempts misses work. Reserve time for a verified fallback.
- For a compiled function, bill production and verification once, then execution
  for actual calls. Exclude the evaluator's own research comparisons, such as
  rerunning a control for confidence. If the agent requests a comparison to
  decide what to do, it pays for it. Avoid double billing overlapping timers.
- Bound peak resources and retained bytes. Fix a shared base and count each
  reachable serialized dependency outside it once, including learned code,
  templates and any old state the successor can read. A hash gives the identity
  of an object, never free storage. Test restart with only the declared base
  and retained state. A bounded, self-contained encoding is sufficient.
- Compare repeated episodes with the same agreed weights and finite budgets.
  Guard against overflow. When allocating research, count discovery costs.
  Once work is sunk on both branches, compare the remaining cost of installing
  the result with the remaining cost of keeping the incumbent.

## One objective, many places to make edits

For a context $C$ with a hole, score a replacement by $L_C(f)=L(C[f])$.
Nested contexts obey $L_{C\circ D}=(L_C)_D$. Substitution is structural.
Evaluate all candidate-controlled behavior under the meter. In a paired trial
hold other definitions fixed at the start, then let their behavior and future
state respond to the edit. A changed program can ask different questions.
Replay the same external inputs and regenerate the appropriate answers.

A proposer offers computations. A heuristic estimates their consequences.
A scheduler spends the next unit of work or stops. A task generator proposes
a computation that supplies practice. Start with these as editable parts of
one Disp program. They may share code, merge or disappear. Exercise all four
roles and allow the same mechanism to edit how future edits are chosen.

### How much is another computation worth?

Let $V(s)$ estimate remaining loss from state $s$. For an action costing $c$
that leads to $s'$, predict a saving of $V(s)-c-V(s')$. Candidates include
trying another proof, generating a practice problem, calling a permitted
external model, compressing a memory, changing the predictor and stopping
with the current verified answer. Even consulting a better predictor costs
work. The scheduler can compare all these actions in the same units.

For a realized path, use the same estimate on both sides of each boundary.
The intermediate predictions then cancel.

$$
\sum_{i=0}^{m-1} [V(s_i)-c_i-V(s_{i+1})]
= V(s_0)-\sum_{i=0}^{m-1} c_i-V(s_m).
$$

If the predictor changes, record its estimate once at the boundary. If the
path ends after all service costs have been charged, set the last estimate to
zero. The identity does not make a single prediction reliable. A generated
problem earns no reward for its own solution. It earns its place through
later external performance, relative to spending that compute directly.
Only a justified bound may prune as a proof, and only the independent
checker may accept evidence.

### How to compare replacements

Fork the incumbent, install a proposed edit in one copy and run both on the
same fresh requests. Let each copy adapt as it goes. Use total measured loss
for selection, keeping the incumbent on a tie. Continue on fresh requests.
Distinguish a paid trial the agent uses to choose an edit from an independent
audit that measures how well that decision worked. Keep audit results out of
the running agent.

Score both single changes and bundles. A scratch probe used a function that
constructs a pair and takes its first field. The Nat guard accepted the direct
identity as equivalent. For $n$ calls the measured choice and execution
costs in reference steps were

| Proposer and chooser | Cost | At 16 calls |
|---|---:|---:|
| Original | 8 + 5n | 88 |
| Wider proposer alone | 16 + 5n | 96 |
| Second choice alone | 19 + 5n | 99 |
| Both edits | 35 + 2n | 67 |

The standalone edits lose and the pair wins above nine calls. The guard check
was separate from these illustrative timings. Re-evaluate combined edits
before promotion. Marginal savings measured against different contexts cannot
be added. Strict improvement on one fixed finite score prevents cycles there.
It gives no guarantee of a global optimum or a win on a new workload.

Ordering changes the value of memory, too. In a scratch run on eight
Fibonacci requests, computing each answer afresh took 26,184 steps. Keeping
the last result took 13,891 steps for four requests for 6 followed by four
for 7, and 33,943 for alternating 6 and 7. With cheap parity computations,
even the grouped requests favored recomputation. Vary the environment while
keeping the loss fixed.

## First implementation and evidence

1. **Execute the loss.** Build a small, readable Disp runner with an observable
   cost breakdown and explicit refusal paths. Use the existing scorer and
   evaluator semantics. Keep policy data and the trusted evaluator separate.
   Show changed successors being called and an invalid later answer being
   rejected. Include single and joint edits, cap exhaustion and state recovery.
2. **Close the loop.** The agent must propose an executable change to its own
   decision or update logic. Let the changed agent make another decision about
   its own future. Observe at least two successive update opportunities and a
   later request affected by their choices. Compare against a frozen agent,
   a strong fixed policy, and a control with the same initial knowledge but
   learning disabled. Distinguish updating an optimizer from updating its cache.
3. **Connect to real work.** Use at least one existing Disp optimization or
   proof path with fresh, independently checked answers and actual work counts.
   Choose actions that can change which work runs, such as bounded portfolios,
   proof strategies with fallback, or reuse versus fresh search. Exhaustive
   evaluation of a reordered list can hide the entire effect of a predictor.
   An opt-in pilot can run locally without a model or a new trusted primitive.
4. **Test transfer.** Freeze practice, selection and fresh evaluation families.
   Vary reuse, task order, a long quiet period, a change and a return to earlier
   tasks. Include a regime where adaptation costs more than it saves. On a
   matched branch, remove each learned choice or practice opportunity and
   account for the resulting work. Reopen a saved successor in a fresh run.
   Report costs, controls, failures and exact reproduction instructions.
   A holdout used to design a fix becomes development data.
5. **Keep claims narrow.** Compare from identical starting resources. Show the
   difference between improving a solution, a search policy and the procedure
   for learning policies. A negative result is informative. Label modeled costs,
   measured costs, sample checks and kernel proofs separately. A toy or an
   offline replay alone cannot demonstrate a live recursive improvement.

The [archived deployment study](../archive/bench/transfer/README.md#did-a-real-stream-of-jobs-pay-for-training)
is a useful calibration. Across the full 512-batch stream, ten tries per site
beat ordinary compilation for each of the twelve programs. Even perfect
selection between those two options could save nothing over the stronger
fixed choice. Use a range of workloads where different decisions can pay.
Keep the final test independent of the examples used to design the learner.

## Review rubric

Score each row from executable evidence. The goal is **above 90 out of 100**.
Full credit requires the behavior and a test or reproducible observation.
Partial credit reflects what was actually exercised. A favorable benchmark
alone never earns correctness points.

| Points | What the reviewer should be able to verify |
|---:|---|
| 20 | Correct lifetime semantics, causal feedback, hidden future, independent verification, safe refusal and fallback |
| 20 | Complete, nonduplicated resource accounting, enforceable time and state limits, no accessible unbilled dependencies |
| 20 | Executable self-change and a subsequent update by the successor, contextual scoring of individual and cooperating changes |
| 15 | Proposals, prediction, practice and stopping affect work through the same mechanism, with a real checked Disp application |
| 15 | Independent sequences, matched strong controls, retention and adverse cases, repeatable measurements with accurate claims |
| 10 | Small idiomatic Disp, clear trust boundary, useful tests, stable replay and concise instructions |

A correctness bypass, exposure of future answers, material unmetered work,
or a simulated successor that never executes blocks acceptance at any score.
Fix and recheck findings against the same rubric. Record remaining limitations
separately from the score. A high implementation score does not certify that
open-ended self-improvement has been achieved.

## Independent review

**94/100 for the [checked filter pilot](../archive/bench/lifetime/README.md).**
It passes the implementation threshold. The learner finished fourth of
24 starting programs. A useful change to its own updater survived a fresh
process, affected the next update, and lowered the cost of later work.
The strongest simple competitor still won the full experiment.

| Score | Evidence and limits |
|---:|---|
| 20/20 | Only the current public request and retained program reach the agent. Invalid inputs and failed checks preserve the old image. Removing a predicate broke kernel verification. |
| 20/20 | The [runner](../archive/bench/lifetime/lifetime.disp) charges the decision, checks, uses and storage, including a metered reopen before a change commits. The reference limits, persistent byte bound and host deadlines hold in the archived runs. |
| 17/20 | The successor changes how it makes later edits. The audit measures both isolated and joint effects. The running learner still follows a fixed fitting procedure. It cannot compare competing edits by their measured lifetime loss. |
| 14/15 | All four roles affect the work of a [checked transformation](../archive/bench/lifetime/fusion.disp). The agent changes its proposals, predictions and updater. The schedule and practice generator vary only between controls. |
| 14/15 | The controls include all 16 fixed rules, a stateless input-dependent strategy, long gaps, reversals and a losing regime. This is one synthetic family with one disclosed repeated request from the pilot. |
| 9/10 | The Disp core is small and the [reproduction](../archive/bench/lifetime/README.md#evidence-and-reproduction) works from scratch. Reproducing the evidence still needs substantial host code and a slow build. |

I checked all 36 records in the [primary archive](../archive/bench/lifetime/results.json.gz)
against a separate interpreter. It derived the expected outputs from the rows
and the next program from the public request alone. All 1,344 reference
requests, 56 repeats, 117 interventions and 8,064 native transitions matched.
I checked phase counts, limits, repeated charges and totals, and independently
re-executed a subset. The auditor rejected twelve altered records. The clean
check took 28 minutes, including bootstrap and a deliberately failed proof.
Its 123 individual test assertions each took under four milliseconds.

The [updater comparison](../archive/bench/lifetime/README.md#did-changing-the-update-rule-matter)
is the clearest evidence of learning to learn. Restoring only the old updater
after the first request of **Change** left the next answer unchanged. It
changed what was learned from that request. Nine later filter choices differed,
starting at request four. Keeping the new updater saved 376,354 of 3,372,356
remaining steps. Separately, I reproduced the 16-use example in which changing
either proposal or prediction alone lost, while changing both saved 35%.

Removing the repeated request, **Change** 15, leaves the same top four in
the same order. All 24 programs returned their input bytes unchanged there,
so the suffix is unaffected. The learner still saves 345,210 steps against
no practice. The original score includes the request.

### How much could a better decision save?

All four actions were actually run on every input. For each call, take the
smallest measured service and output-check cost among the original filters,
both fused orders and the first-row rule. Summing those minima gives
**5,175,197 steps**. Choosing one action per request in hindsight gives the
same sum. The learner already spent just 5,188,088 steps on this work.

Even perfect foresight about which action to take could save only 12,891
more steps. Holding the learner's other 1,732,319 steps fixed would still
leave it 1,028,183 steps behind the first-row rule. A better learner can
also change its overhead, or discover an action outside this catalogue.
Those are the places to look for larger gains.

### When is a forecast worth keeping?

The learner carries four extra bytes to skip practice when demand looks
low. Its simpler sibling practices whenever it has examples. Across the
[four original episodes](../archive/bench/lifetime/README.md#which-strategy-won)
they chose the same filter order on every request. After each request,
replacing just the schedule tree in the learner reproduced the sibling's
exact bytes. Skipping practice saved 89,756 steps in decisions but added
185,793 steps to load, store and reopen the program. The simpler sibling
won each episode, so changing their relative weights cannot reverse that
comparison.

Changing the frequency of requests *within* an episode can reverse it.
At requests 7, 11 and 15 in both **Change** and **Reverse**, the agent has
examples and expects little demand. Both programs return their input
image unchanged. Insert extra copies immediately after these requests.

| Copies per position | Requests | With forecast | Always practice | Lower cost |
|---:|---:|---:|---:|---|
| 1 | 56 | 6,920,407 | 6,824,370 | Always practice by 96,037 |
| 2 | 62 | 7,083,289 | 7,063,076 | Always practice by 20,213 |
| 3 | 68 | 7,246,171 | 7,301,782 | Forecast by 55,611 |

For this follow-up I ran the 24 inserted requests across the two policies
in fresh processes in both modes. Each returned the same action and bytes
as the original at that position. All reference charges matched too.
The unchanged suffix therefore starts with exactly the original image.
To reproduce the totals, add 162,882 steps for the learner and 238,706
for its sibling per extra copy of the six requests. Only the first row
is in the original score. The other rows compare these two policies on
repeated examples.

### Independent short stream

I fixed nine more requests before running the checked binary. For each request
I started each of eight policies in a fresh process with an empty environment
and an empty directory. They received the job and their saved bytes. Native
and reference execution agreed on all 72 actions and successor images. A
separate interpreter also predicted each image byte for byte.

| Initial program | Service and output check | Solve and approve | Load, save and reopen | Total steps |
|---|---:|---:|---:|---:|
| Original filters | 78,529 | 3,948 | 4,509 | 86,986 |
| Left first | 74,283 | 8,484 | 11,196 | 93,963 |
| Right first | 66,622 | 10,077 | 17,406 | 94,105 |
| Inspect first row | 83,122 | 8,151 | 18,279 | 109,552 |
| No practice | 74,283 | 16,691 | 63,720 | 154,694 |
| Fixed rule 6 | 68,994 | 12,405 | 74,016 | 155,415 |
| Practice one projection | 66,516 | 47,322 | 155,990 | 269,828 |
| Adaptive | 65,528 | 77,980 | 247,501 | 391,009 |

The adaptive policy saved 13,001 service steps relative to the original
filters, but spent 317,024 extra steps elsewhere. Even giving it 32 copies
of the most favorable measured call on each request could save at most
153,664 service steps. For each request take the largest per-call saving,
clamp it at zero, then sum and multiply by 32. Changing the private call
counts leaves these programs' other decisions and costs unchanged. This
bound applies only to those inputs and the stated limit.

Even setting state costs to zero while holding other work fixed leaves the
learner at 143,508 steps against 86,986 for the original filters. On this
stream, state compression alone cannot close the gap. The current learner
can skip practice but cannot switch itself to the cheap original program.
Making that choice available would test whether it can recognize when to
stop paying for learning.

<details>
<summary>Reconstruct these nine packets</summary>

Use the [experiment encoding](../archive/bench/lifetime/episodes.py) and the
[checked runner](../archive/bench/lifetime/run.disp). The table above uses
`source`, `fixed-f`, `fixed-0`, `sample`, `no-practice`, `fixed-6`,
`broadcast` and `agent`, in order.

| Request | Projection | Swapped | Practice and hot forecast | Typical row | Calls |
|---|---|---|---|---|---:|
| 1 | A | no | yes | 0110 | 1 |
| 2 | B | no | yes | 0110 | 1 |
| 3 | A | yes | no | 0110 | 4 |
| 4 | B | no | no | 0110 | 2 |
| 5 | A | no | yes | 1010 | 1 |
| 6 | A | no | no | 1010 | 4 |
| 7 | B | yes | no | 1010 | 1 |
| 8 | A | no | yes | 0110 | 1 |
| 9 | A | yes | no | 0110 | 4 |

A selects the first field and B the second. Row bits give the truth of
the left and right predicates for A, then for B, before swapping. Store
each row as a pair of columns, each containing its fields for A and B.

Cycle through the following path pairs from request 1.

| Left predicate | Right predicate |
|---|---|
| Right to a leaf | Left twice to a stem |
| Left to a stem | Right to a leaf |
| Right then left to a stem | Right to a leaf |

In a recipe, left and leaf use the Disp true value. Right and stem use
false. Build each field by putting the requested constructor at the end
of its path for a 1 and the opposite for a 0. Use a leaf for unused left
siblings and a stem of a leaf for unused right siblings. All terminal stems
contain a leaf.

Practice rows are 1111, typical, typical, 0000 when enabled and empty
otherwise. The first row of each service input is 1001 when typical is
0110, and 0110 otherwise. Follow it with four typical rows. On even calls
within each request, counting from one, replace the third row of the full
input with 1111. Keep exactly the rows whose two selected bits are 1.

Concatenate each encoded pair of public request and private calls in order,
excluding the saved programs. The resulting 3,082 bytes have SHA-256
`911aeeebd89efc2efd854ca5b5aaef584a679d2faa8a9bd4b6939f8c5de01f68`.

</details>

## Separate experiment on compute and memory

### What would faster hardware change?

Making every machine transition faster by the same factor saves time and
leaves the step ranking alone. Separate episodes can run in parallel. Each
successor still has to follow its own predecessor.

I replayed the learner, the first-row rule and the controls that always or
never practice on a Spark CPU. This used a scratch integration of
[#209](https://github.com/libdither/disp/pull/209) with the tree codec
exports and two portable operations for copying and filling words. All 224
actions, successor programs and 2,334 phase charges agreed with the x86
run. On the first three requests of **Change** across these four programs,
one Spark CPU core took 92.14 seconds on average and four cores took
29.41 seconds. Two passes per
configuration in opposite orders did the same 1,448,954 steps each. This
measures throughput for independent trials.

Changing the *relative* price of work is different. The original learner
saved 526,909 steps serving inputs compared with inspecting the first row.
It spent 286,478 extra deciding and admitting, plus 1,281,505 extra loading,
storing and reopening. Divide state costs on **both** sides by a factor
$s$, leaving everything else fixed. The learner wins when

$$
s > \frac{1{,}281{,}505}{526{,}909 - 286{,}478} \approx 5.33.
$$

Even free loads would leave a loss of 79,024 steps if storing and reopening
stayed at their old prices.

### Can a smaller program actually cross that threshold?

After seeing the original results, I tried a different encoding in isolation.
Each of the five rules maps two booleans to one boolean. There are 16 such
functions. Store one index per reduced rule and one byte for the program
kind. Restore the exact decision trees before the solver runs. The decoder
only constructs well-formed programs. On a change, charge for writing the
bytes, decoding again and comparing the result with the proposed successor.
All policies get the same format, including the first-row rule.

All $16^5 = 1{,}048{,}576$ five-rule programs and the 18 controls round-tripped
and passed the original validity predicate in an exhaustive native check.
The largest learner state in the original study went from 34 bytes to six.
The common ARM executable grew from 87,236 to 89,716 bytes. The 16 trees
alone take 120 bytes as a prefix-encoded list. They belong to the new shared
decoder. A learner keeping a private copy would exceed the 96-byte limit.

I fixed four new sets of 56 jobs before running either representation on
them. Each set uses new random seeds in the same synthetic family. The
original set informed the design and stays separate. The numbers below
are actual reference steps, including the new storage operations.

| Job set | Original learner | Original first row | Compact learner | Compact first row | Compact learner minus first row |
|---|---:|---:|---:|---:|---:|
| Original | 6,920,407 | 5,879,333 | 5,758,917 | 5,789,565 | −30,648 |
| Fresh 1 | 6,948,154 | 5,969,324 | 5,786,664 | 5,879,556 | −92,892 |
| Fresh 2 | 6,952,045 | 5,911,828 | 5,790,555 | 5,822,060 | −31,505 |
| Fresh 3 | 6,688,194 | 5,546,970 | 5,526,704 | 5,457,202 | +69,502 |
| Fresh 4 | 6,657,921 | 5,644,650 | 5,496,431 | 5,554,882 | −58,451 |
| Four fresh sets | 27,246,314 | 23,072,772 | 22,600,354 | 22,713,700 | −113,346 |

Across the four fresh sets the learner went from **18.09% more work to
0.50% less** than the first-row rule. Every paired comparison preserved
the action and decoded successor, as well as the cost of deciding,
admitting and serving. Only the cost of handling state changed. The
compact learner also beat always practicing and never practicing in each
fresh set. Across all runs, the 1,456 paired native executions matched the
reference actions and saved images.

This advantage is fragile. Across the new sets, the compact learner saved
556,567 steps in Change, Reverse and Sharing combined and lost 443,221 in
**Short**. Raising the weight of Short alone by 26% would reverse the
overall ranking against the first-row rule. On the separate nine-request
stream above, compact storage reduced the learner's cost to 187,511 steps.
The original filters with the same new format cost only 82,936.

I wrote the decoder by hand. The learner changed rules inside that format.
A stronger experiment would offer the same choice of formats to every
agent. Let the running program decide when to change representation or
stop learning. Charge for discovering a private decoder, retaining it and
migrating the state whenever those are choices the agent makes.

<details>
<summary>Reproduce the compact representation experiment</summary>

Use separate scratch copies of the [pilot](../archive/bench/lifetime). Keep the
regular runner as the control. In the other copy put the following module
at the repository root as `alphabet.disp`. Import it into
[the lifetime runner](../archive/bench/lifetime/lifetime.disp) using the relative
path `../../alphabet.disp`. In `attempt`, use `Alphabet.load` as the load
function, `Alphabet.replacement(current)` for the store phase and
`Alphabet.reopen(reply.snd)` for the reopen phase. These three functions
specialize the storage interface to this grammar and a fixed six-byte
maximum. The original generic runner accepts a wider set of trees.
The proof catalogue, solver, meter, service checks and refusal logic stay
the same. Both builds used verification. The source below also built as a
checked x86 executable for the nine-request replay.

```disp
open use "lib/surface.disp"
open use "bench/lifetime/agent.disp"

// The complete set of reduced binary truth tables in order of size and then wire bytes.
let a := true
let b := false
let c := t(pair(a,b))
let d := t(pair(b,a))
let rules := [a,b,pair(a,b),pair(b,a),c,d,pair(a,c),pair(a,d),pair(c,a),pair(d,a),
              pair(b,c),pair(b,d),pair(c,b),pair(d,b),pair(c,d),pair(d,c)]
let rec select_word := {words} =>
    if (words.is_nil) { {_} => t }
    else {
        let rest := select_word(words.tail)
        triage(t(words.head), {_} => t, {zero, n} => if (is_leaf(zero)) { rest(n) } else { t })
    }
let expand := select_word(rules)

let arm := {aa,bb,cc,dd,x} =>
    if (is_leaf(x)) { aa }
    else if (is_leaf(x.fst)) { bb }
    else if (is_leaf(x.fst.fst)) { cc }
    else { dd }
let rank := arm(arm(0,2,6,7), arm(3,1,10,11), arm(8,12,4,14), arm(9,13,15,5))
let index := {x} => if (is_fork(x)) { rank(x.fst,x.snd) } else { rank(x,x) }
let image := {p} =>
    if (is_leaf(p)) { [0] }
    else if (is_stem(p)) { [2,index(p.fst)] }
    else if (p == pair(t,t)) { [1] }
    else {
        let (proposal, prediction, schedule, practice, updater) := p
        [3,index(proposal),index(prediction),index(schedule),index(practice),index(updater)]
    }

let entire := {list} =>
    if (is_fork(list) && is_fork(list.tail) && is_fork(list.tail.tail) &&
        is_fork(list.tail.tail.tail) && is_fork(list.tail.tail.tail.tail) &&
        is_leaf(list.tail.tail.tail.tail.tail)) {
        let x := expand(list.head)
        let y := expand(list.tail.head)
        let z := expand(list.tail.tail.head)
        let w := expand(list.tail.tail.tail.head)
        let v := expand(list.tail.tail.tail.tail.head)
        if (is_stem(x) && is_stem(y) && is_stem(z) && is_stem(w) && is_stem(v)) {
            t(pair((x.fst,y.fst,z.fst,w.fst,v.fst),6))
        } else { t }
    } else { t }
let load := {bytes} =>
    if (not(is_fork(bytes))) { t }
    else if (is_leaf(bytes.tail)) {
        if (bytes.head == 0) { t(pair(t,1)) }
        else if (bytes.head == 1) { t(pair(pair(t,t),1)) } else { t }
    }
    else if (bytes.head == 3) { entire(bytes.tail) }
    else if (bytes.head == 2 && is_fork(bytes.tail) && is_leaf(bytes.tail.tail)) {
        let r := expand(bytes.tail.head)
        if (is_stem(r)) { t(pair(t(r.fst),2)) } else { t }
    } else { t }

impl Alphabet {
    image := image
    load := load
    with_valid := {bytes} => {
        let x := load(bytes)
        if (is_stem(x) && Agent.valid(x.fst.fst)) { x } else { t }
    }
    replacement := {old, p} => if (old == p) { t } else { t(image(p)) }
    reopen := {p, bytes} => {
        let back := load(bytes)
        if (is_stem(back) && back.fst.fst == p) { back } else { t }
    }
    rules := rules
}
```

Start from the [programs and request generator](../archive/bench/lifetime/episodes.py).
The original build takes the prefix encoding. For the compact build use
`Alphabet.image` on the starting tree. For each sequence, reset the program
and hand the next fresh process the request packet followed by the bytes
from the last accepted call. Check each decoded successor against the
original tree. The receipt format and step limits stay the same.

For set $i$ from 1 through 4, prefix each of the four episode names with
`lifetime/representation-v1/`, the decimal number $i$ and a slash. Use the
resulting strings as the seeds for `shifts` with reversal off for `change`,
`shifts` with reversal on for `reverse`, `common` for `sharing`, and `adverse`
for `short`. The first seed is `lifetime/representation-v1/1/change`.
Run `agent` and `sample` with both encodings. Also run `no-practice` and
`always-practice` with the compact encoding. Sum the phase counts, with
one copy of each episode. Use the original `exam` for the two compact
runs on the original set. Each reference command has a paired native
execution for checking the action and returned image.

For the exhaustive check, enumerate the list of 16 rules in order. For
each five-tuple with indices $i,j,k,l,m$, check the original validity
predicate on the tuple, its encoding against the six bytes $3,i,j,k,l,m$,
and both load and reopen against the original tuple and length. Also check
the original filters, the single-row sampler and the 16 fixed programs.

</details>
