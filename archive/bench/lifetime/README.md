# Does changing the optimizer pay for itself?

In this [lifetime experiment](../../research/LIFETIME_OPTIMIZATION.md), a
program chooses how to run two filters and writes the code that will answer the
next request. Each request starts a fresh process. The only state it can
recover is the byte string the previous process returned.

**The learning rule can change.** In a [process test](checks.py), two second
requests lead to programs with identical proposal, prediction, scheduling
and practice code. Only the rule for routing future edits differs. Both give
the same answer to the third request. They learn different things from it
and choose opposite filter orders on the fourth.

## Which strategy won?

Learning saved **4.5% against the same starting policy with practice
disabled**. It cost **17.7% more than inspecting the first row of each
input**. The first-row rule pays for the inspection on every call.

| Program | Change | Reverse | Sharing | Short | Total steps |
|---|---:|---:|---:|---:|---:|
| Inspect first row | 2,606,622 | 1,975,344 | 1,268,582 | 28,785 | 5,879,333 |
| Always practice | 3,009,378 | 2,356,458 | 1,245,165 | 213,369 | 6,824,370 |
| Always left first (fixed f) | 2,931,328 | 2,467,650 | 1,447,795 | 23,873 | 6,870,646 |
| Learner | 3,038,672 | 2,380,256 | 1,267,643 | 233,836 | 6,920,407 |
| Original filters | 2,950,478 | 2,495,349 | 1,465,044 | 16,791 | 6,927,662 |
| No practice | 3,079,501 | 2,615,823 | 1,488,215 | 64,697 | 7,248,236 |
| Frozen rules | 3,178,270 | 2,714,528 | 1,520,812 | 136,816 | 7,550,426 |
| Keep all edits local | 3,066,186 | 2,407,304 | 1,863,173 | 263,669 | 7,600,332 |
| Always share edits | 3,569,979 | 2,940,553 | 1,268,592 | 149,232 | 7,928,356 |

Among all 24 starting programs, the learner came fourth. The table shows
the eight named policies and the best single fixed truth table for the full
sequence, selected in hindsight. [Inspect the costs by episode](report/index.html)
or [download all receipts](results.json.gz). No jobs failed. All 56 decisions,
saved images and 589 charges in a fresh learner run matched exactly. The
learner changed its program 11 times.

The **two-byte left-first rule** and the **ten-byte no-practice program**
chose the same actions and paid the same 6,748,310 service steps. The smaller
program saved 377,590 steps in overhead. That exceeds the learner's 327,829
step saving against no practice, leaving it 49,761 steps behind left-first.
Disabling learning measures what practice contributes to this agent.
Comparing with the smaller program measures whether learning is worth
carrying at all.

The winner depended on the episode. Inspecting the first row won Change and
Reverse. Fixed rule 9 won Sharing at 1,200,154 steps. Running the original
filters won Short. The original also won the reviewer's
[independent nine-request test](../../research/LIFETIME_OPTIMIZATION.md#independent-short-stream).

Practice saved 1,560,222 service steps against skipping it and added
1,232,393 other steps. During the two nine-job quiet periods the learner
spent 495,926 steps against 199,442. Its program survived both gaps but
the two return jobs still cost 611,208 against 576,797.

The forecast rule made a clean comparison possible. Replacing its decision
tree with constant permission to practice reproduced the always-practice
program after every request, byte for byte. Both chose identical orders
and paid exactly the same service costs. Skipping work saved 89,756 solve
steps. Carrying the four extra bytes cost 185,793 steps across load, store
and reopen. The simpler rule won all four episodes, saving 96,037 steps.
In a separate [test of longer quiet periods](../../research/LIFETIME_OPTIMIZATION.md#when-is-a-forecast-worth-keeping),
inserting twelve low-demand requests reversed the result. Skipping those
experiments saved 55,611 steps overall.

### Why the learner lost to a single row

The learner served **346 of 354 calls** more cheaply. This saved 526,909
steps. Deciding and admitting cost an extra 286,478 steps. Loading, saving
and reopening cost an extra 1,281,505. The net loss was 1,041,074.

How much could better prediction help? Take the cheapest measured service
among the original, both fused orders and first-row selection on every
one of the 354 calls. This gives 5,175,197 steps, the same minimum as
choosing once per request. The learner used 5,188,088. Even free perfect
foresight for service would save just 12,891 more and leave a gap of
1,028,183 with its other costs unchanged. This bound is specific to the
four available implementations.

Could higher demand alone close the gap? Suppose each job draws calls
uniformly from its own recorded inputs. In this model, 32 uses for every
job would save an expected 1,428,203 service steps. Even choosing each
job's count in hindsight, 32 if the mean saving is positive and one
otherwise, gives only 1,504,494 against 1,567,983 extra steps. This holds
for this mix of inputs and the 32-use cap. The exact comparison above
uses only measured work.

The median over six native passes was 8.17 seconds with learning and
8.19 seconds without practice. Each won three passes. The two-byte left-first
rule had the lowest median at 7.83 seconds. In a [clean replay](replay.json.gz)
the learner won two of six, with medians of 5.04 seconds with learning and
4.93 seconds without practice. Compare policies within each run. We saw
no clear native benefit from learning.

A [separate experiment with a six-byte encoding](../../research/LIFETIME_OPTIMIZATION.md#can-a-smaller-program-actually-cross-that-threshold)
changed how every program was stored. Across four new draws of 56 requests,
the learner used 0.50% fewer steps than first-row selection with the compact
encoding, winning three of the four draws. With the original encoding it
used 18.09% more. A person designed the decoder and added it to the shared
machine. The learner chose neither the format nor when to use it.

### Did changing the update rule matter?

We forked the learner after request one of **Change**. Each fork started
with the indicated code already installed. It paid to load it, answered the
same 21 remaining requests and did its own further learning. Work on request
one was already sunk. The audit never fed these outcomes back to the agent.

| Restored from the initial program | Remaining steps | Extra steps | Filter orders changed |
|---|---:|---:|---:|
| Nothing | 2,996,002 | 0 | 0 |
| Proposal | 3,123,092 | 127,090 | 5 |
| Prediction | 3,047,570 | 51,568 | 5 |
| Update rule | 3,372,356 | 376,354 | 9 |
| All three | 3,368,146 | 372,144 | 10 |

Restoring just the updater left the order on request two unchanged, but
that practice updated a different set of rules. The first different filter
order appeared on request four. **Keeping the learned updater saved 11.2%**
of the rest of this sequence. The effects overlap. Adding the three individual
savings would overstate the value of the full edit.

The other three writes in **Change** each changed the prediction alone.
We also rolled each one back individually and reran the rest of the episode.
In each row we compare against leaving the new prediction in place. Later
practice is enabled in both runs. Request numbers start at one.

| Undo after request | Remaining steps with edit | Remaining steps without | Extra steps | Different orders |
|---|---:|---:|---:|---:|
| 2 | 2,935,435 | 3,097,618 | 162,183 | 7 |
| 17 | 1,255,408 | 1,581,471 | 326,063 | 2 |
| 18 | 1,190,222 | 1,452,455 | 262,233 | 2 |

These comparisons cover all four writes in this episode. Their time
windows overlap, so the deltas cannot be added.

### Two changes can pay only in combination

In a separate 16-use request, changing either tree alone left the chosen order
unchanged. The first edit made both orders available. The second ranked the
other order first. Only together did they change the work that ran.

| Initial program | Decision | Service | Other work | Total steps |
|---|---|---:|---:|---:|
| Original policy | Left | 416,117 | 10,987 | 427,104 |
| Add the proposal | Left | 416,117 | 11,781 | 427,898 |
| Add the prediction | Left | 416,117 | 13,957 | 430,074 |
| Add both | Right | 262,820 | 14,936 | 277,756 |

Each alternative starts with the specified code installed, pays to load it
and runs the same actual calls. This measures the value of the edits after
discovery. It does not charge their discovery again. The primary score
includes the practice and writes that produced them.

## What can change?

[Agent](agent.disp) interprets five small decision trees. Each tree tests two
Boolean inputs. Each role can express all 16 truth tables.

| Role | Decision |
|---|---|
| Proposal | Offer source-order fusion alone or both fused orders |
| Prediction | Rank the two orders for a field and argument order |
| Schedule | Stop now or use a public sample, given the field and demand forecast |
| Practice | Also generate an experiment on the other field of the same rows |
| Update | Which destinations should inherit a change from this field? |

The [starting programs](episodes.py) share the catalogue and resource
caps. They pay for their own sizes. The no-practice control starts
with the learner's proposals, predictions and updater but turns practice
off. Frozen runs practice with a rule that sends updates nowhere. Local and
always-share disable the second experiment and fix where edits go.
Always-practice replaces just the forecast rule. The sixteen fixed rules
directly map a field and an argument order to a choice of which filter runs
first. Their hexadecimal names encode those four choices.

A practice experiment counts how many rows each predicate lets through.
Fewer survivors predict fewer second-predicate calls. This heuristic can be
wrong about cost. The decision for this request is already fixed when it runs.

In the first change sequence, the 13-byte initial program shares predictions
everywhere. The two fields disagree in practice. The first successor (28 bytes)
offers both orders, predicts an order and rewrites its updater to keep future
edits local. The second successor (34 bytes) can then learn the other order
without forgetting the first. The ranking also accounts for swapped arguments.

Three roles change during learning. The schedule and practice generator are
editable experimental controls. The grammar, features and fitting procedure
stay fixed. This is a bounded change to search and learning, with no discovery
of a new filter law or general-purpose compiler pass.

## What must be trusted?

[Work](work.disp) constructs an independently executable specification over two
nested fields. The [checked catalogue](fusion.disp) uses the existing
[filter fusion theorem](../../lib/search/laws.disp), proves the opposite order
by list induction, and covers an input-dependent choice of order. Only these
implementations and the original filters can be served. The shared build checks
the proofs once. Dropping a predicate must fail kernel verification before tests
run. Every actual use additionally checks the whole returned list against an
independently generated expected list. Those comparisons are sample checks.

The trusted boundary includes the frontend and kernel, evaluator, catalogue
dispatch, input validation, runner, codec, machine code, host and I/O. There
is no end-to-end machine-code proof. The fixed runner sees a private judge.
The agent receives only its own program and the current public request.
The restricted tree interpreter has no I/O or path to the judge or suffix.
This isolation would need revisiting before allowing arbitrary effectful agents.

## What is charged?

[Lifetime.step](lifetime.disp) loads and validates the image, runs the agent,
admits its answer, pays for each use and comparison, then compares the successor
and stores it if changed. A changed image must also reopen under the same limit
before commit, including on the last job. The next process pays for its own load.
A failed request retains the old bytes, records attempted work and gives
[Score.inf](../../lib/search/scorer.disp). The empty sequence costs zero.

* The primary loss adds reference steps with unit weights across four episodes.
  Each starts from the recorded initial image. One step is one transition of
  [Machine](../../lib/machine.disp), including the last one. The counter uses the
  inclusive cutoff of [Evaluator.machine](../../lib/search/evaluator_machine.disp).
  Load, solve, store, reopen and each use get 65,536 steps apiece. Admission gets
  4,096. A job has 1–32 uses, hence at most 2,363,392 steps. Scores are naturals.
  All program data, including the updater, must fit in 96 prefix-encoded bytes.
* The [driver](measure.py) starts the [runner](run.disp) in an empty directory
  with an empty environment. Each process receives the encoded pair of request
  and private tests followed by the exact retained bytes. No filesystem state,
  runtime memo table or old program survives. Job generation and framing,
  job shape checks, fixed control flow and receipt printing are outside the step
  score. All candidate decisions, including inconclusive practice, are inside.
* Native measurements cover the complete command, including launch, transport,
  input validation, service and output. They use a 30-second deadline per
  process and the same storage and use limits. Native mode skips the step
  meter. The paired reference run establishes feasibility under the phase
  limits and has a separate 900-second host safety limit. The original runs
  had a 3 GiB cap per reference worker and 2 GiB for native timing, with
  256 MiB maximum swap. Host times and reference steps are separate units.
  Building the common executable, repeating trials and evaluating alternatives
  are independent research expenses.

## Which requests are new?

The [protocol](protocol.json) pins the sources, programs, limits, job digests
and realized uses. [Requests](episodes.py) use separate random streams for
recipes, public rows, use counts and service inputs. Public practice uses
depth 0–1 paths ending in leaf tests. The transfer tasks include depth 3–6
paths, stem tests, swapped arguments and, in the reverse sequence, truncated
paths. All tasks belong to one synthetic filter family.

* **Change** and **reverse** each have two early practice opportunities,
  four deep requests, nine low-demand jobs, a return, two new opportunities
  with preferences reversed and four more deep jobs.
* **Sharing** gives practice for just one field while both favor the same order.
* **Short** forecasts high demand but supplies a single use on each request.

The 56 public requests are distinct. The 354 calls contain 4,757 rows.
Independent sampling allows coincidences. Eleven shallow requests share a row
value between practice and service, and two private payloads are identical.
No deep input list repeats. A two-row quiet request (change 15) also occurred
in the [superseded pilot](prior.json.gz). It remains in the predeclared total.
All 24 programs returned unchanged bytes on that job. Removing its cost
leaves the same four leaders and a 345,210-step advantage over no practice.

The pilot archive preserves the old sources, six native runs, 13 reference receipts
from four interrupted comparisons and the recovery counterexample. None of
its measurements enters the new score. The earlier runner could write a
successor in 555 steps that needed 1,622 steps to reload under a 1,024-step cap.

### A separate test of row order

[This sensitivity test](row_order.py) was designed after seeing how well
the first-row rule worked. It keeps the learner and all controls unchanged.
In two new nine-request sequences the fields first agree, then disagree.
We run each sequence twice, once with randomly mixed rows and once grouped
by the two predicate outcomes. Sorting alternates between ascending and
descending on successive calls within a job. All 2,595 rows and the exact
ordered outputs stay the same. The order changes on 175 of 182 calls.

Grouping deliberately makes the first row uninformative. On 176 deep
calls the first-row rule picks the predicate with fewer survivors 161 times
when mixed and 88 times when grouped. That count describes a heuristic.
The comparison charges actual executions, including the inspection. Neither
ordering contributes to the primary score.

Across both sequences the learner used 6.5% fewer steps than the best
single fixed field-and-order rule in either ordering. It lost to inspecting the first row
by 4.0% on mixed rows and beat it by 14.5% on grouped rows. Only the
first-row strategy changed its total when the inputs were reordered.

| Starting program | Mixed | Grouped |
|---|---:|---:|
| Inspect first row | 3,797,007 | 4,619,252 |
| Always practice | 3,882,699 | 3,882,699 |
| Learner | 3,950,133 | 3,950,133 |
| Best single fixed rule (9) | 4,224,423 | 4,224,423 |
| Original filters | 4,505,994 | 4,505,994 |
| No practice | 4,571,781 | 4,571,781 |

The restriction to one fixed rule matters. Rule 9 alone won the second
sequence for both orderings. Picking the best fixed rule *per sequence*
in hindsight would cost 3,847,089 steps. The learner and always-practice
both paid 3,407,726 service steps. Always-practice spent 67,434 fewer
steps on everything else and won overall on grouped rows.

The [order archive](row-order.json.gz) contains 864 reference commands,
36 learner repeats and 864 native commands for agreement checks.
A [clean rebuild and replay](row-order-replay.json.gz) reproduced all
1,764 actions and successor images and all 12,756 reference phase charges
in 10 h 30 min. There is no native timing claim for this comparison.

## Evidence and reproduction

The primary [archive](results.json.gz) contains 1,344 reference commands,
56 learner repeats, 117 interventions and 8,064 native commands. The summed
command times were 40,148, 1,590, 4,570 and 1,180 seconds respectively.
These are research costs across concurrent workers. The highest recorded
child peak was 1,307,008 KiB. The [independent review](../../research/LIFETIME_OPTIMIZATION.md#independent-review)
rated the implementation 94/100 under the original rubric. The learner
still uses a fixed procedure to fit its next set of rules. Only the external
experiment compares the remaining lifetime costs of alternative edits.

The [clean replay](replay.json.gz) rebuilt from scratch and ran all 24
programs serially. All 9,581 commands matched the original choices and
successor bytes, including all 15,852 reference phase charges. The full
reproduction took 10 h 39 min including the build. The interactive report
retains the original run.

From the repository root on Linux x86-64 with Bash, Cargo, Python and the
standard build tools, run [the reproduction script](reproduce.sh). The
measurement host used Python 3.14.10 and an AMD Ryzen 7 5700G.

| Command | Result |
|---|---|
| `bench/lifetime/reproduce.sh audit` | Check archived decisions, every bill and replay agreement without building |
| `python -B bench/lifetime/audit.py --compare bench/lifetime/replay.json.gz` | Compare all decisions, images and charges across the two complete runs |
| `python -B bench/lifetime/test_receipts.py` | Reject altered charges and a valid but incorrect final image |
| `python -B bench/lifetime/chart.py` | Recalculate the interactive report from the raw receipts and check every displayed series |
| `bench/lifetime/reproduce.sh check` | Bootstrap, self-build twice, lint, verify tests, build, exercise the wire format and reject an unsound proof |
| `bench/lifetime/reproduce.sh repeat` | Also run the learner from scratch and compare every action, step and successor |
| `bench/lifetime/reproduce.sh all` | Also run all controls, interventions and six native passes, then compare with the archive |
| `python -B bench/lifetime/row_order.py` | Check the separate row-order archive |
| `python -B bench/lifetime/row_order.py --archive bench/lifetime/row-order-replay.json.gz` | Check the same protocol on the clean replay |
| `bench/lifetime/reproduce.sh order` | Rebuild and rerun just the row-order study and compare all receipts |

Full reference evaluation takes hours. The script runs sequentially and removes
its temporary directory. For `all` and `order`, supply a new output path ending
in `.json.gz` as a second argument to keep the fresh receipts. The original
reference run split methods over four workers with `--part` values `0/4` through `3/4`. Set `CPU` to choose a timing
core. Adjacent native passes reverse each shuffled order. Exact replay compares
state bytes, actions and step counts. Wall times vary.

The [auditor](audit.py) checks the receipt structure and repeated costs, derives
each action from the previous image and reconstructs the successor from the
public rows using truth tables. It also compares every native transition with
the reference. Re-execution is needed to independently establish an individual
step count. The measured executable has SHA-256
`89d5a1845625b298375c41b70323906fc38ab053084783885dbbd640c204ffa4`.

### Cross-check of the separate representation experiment

The x86-64 replay of the [hand-written decoder comparison](../../research/LIFETIME_OPTIMIZATION.md#can-a-smaller-program-actually-cross-that-threshold)
agreed with the ARM records on all 1,456 reference and native pairs. This
includes every action, successor image and 15,135 phase charges totaling
157,436,789 steps. These measurements stay outside the primary score.

To check the digest, concatenate each request's exact stdout bytes,
reference first, then native, without adding separators. Visit the original
set first with compact `agent` and `sample`. Then visit sets 1–4 in order.
For each, use compact `agent`, `sample`, `no-practice`, `always-practice`,
then original `agent` and `sample`. For each program use Change, Reverse,
Sharing, Short, resetting between episodes. The 232,097 bytes have SHA-256
`c05ecca6aaf8c5b8c9119a61a5c7a2cb032c7f53b3de8fd370d1854a53b05266`.
