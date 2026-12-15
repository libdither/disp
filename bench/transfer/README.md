# Can a saved optimization transfer to an unseen Disp program?

[Open the interactive measurements](report/index.html) or [audit the raw records](audit.py).
Each benchmark starts with an ordinary recursive Disp definition. Its source,
an independent Python oracle, and a program compiled with zero search are
separately runnable. The generated x86-64 executables accept binary trees on
stdin and write the full result on stdout.

**Yes, within a grammar of recursive programs.** The strongest test of
which rule to try used [six new programs and two controls](#when-the-same-reader-needs-different-rules).
The optimizer learned six equations from six programs and validated them
on six others. With one guess per call site it chose different equations
for two calls to the same reader on all six new tasks. Each site had a
new combination of features. Each rewrite needed a fresh proof.

On the original large inputs, native computation ran **12.2–306×** as
fast as with ten guesses per site from an empty store. **Zero of the six**
met the 1.20× target against ten guesses for a whole process on both
cores. A fresh search with 51 attempts produced the same eight binaries,
as did trying all five saved rules that apply to consumers.

An earlier test gives a different answer for the whole process. Disp
combined two or three equations on each of [nine new programs](#can-a-generated-function-be-optimized-again)
about jobs, music or time. On large inputs, they ran **1.76–3.33×**
as fast as with four guesses per site from an empty store. None met
the same criterion on small inputs. These are two cores on one machine.

All nine used a combination of structural features absent from the fitting
examples. Three qualifications matter.

* The nine programs share three underlying producer designs. The author
  knew what the optimizer could express. [Unmodified library functions](#unmodified-callers)
  were much harder to reach.
* All nine needed the same first equation. It was tenth in the fixed search
  order. [Ten attempts per site](#what-did-the-extra-search-cost) matched
  every learned binary. Most rejected guesses were cheap. The selector
  saves proposals, with no clear build-time advantage over ten attempts.
  On [6,144 mixed requests](#did-a-real-stream-of-jobs-pay-for-training),
  training saved 312 seconds against ordinary compilation but cost 111
  seconds more than ten attempts.
* [Choosing which x86 emitters to try](#what-changed-automatically) is a
  different learning problem. It saves compiler time when it works. We test
  that separately, requiring the same native code and constants.

[Compiler search on unmodified functions](#does-emitter-selection-help-outside-the-optimizer)
provides another test. The emitter policy sped up eight of 23 complete
compiler commands, counting failed extractions. On a separate sample
of eleven typed functions it sped up seven searches and zero complete
commands. A [proof-selection experiment](#can-a-new-proof-method-rescue-a-missed-rewrite)
met its strict transfer criterion on just one of six programs.

The [sequence of studies](#experiments) below includes the original
holdouts, a serious regression and several failed criteria. The [demo](#inspect-or-run-one-program)
can either retrain from scratch or load saved measurements.

A win requires a median paired ratio of at least **1.20×** with the new
executable faster in **12 of 15 pairs** on the specified large input. For
learning to get credit it must beat both the ordinary compiler and the
specified search control. The report includes small inputs, declines and
losses. Each cohort uses one frozen compiler and one frozen history.

## Experiments

The [original protocol](PROTOCOL.md) fixes the controls and pass criteria.
Three training programs and three validation programs all traverse linear
lists. The learner never receives a held-out input, output, timing, benchmark
identifier as a feature, or a handwritten implementation of a target.

| Independent cohort | Programs | Native wins over compiler | Native wins also over one fresh attempt | Whole-process wins also over one fresh attempt |
|---|---:|---:|---:|---:|
| [Initial holdout](results/first/holdout.json) | 20 | 14 | 10 | 7 |
| [Unchanged learner, new confirmation](results/first/confirmation.json) | 12 | 6 | 6 | 5 |

The first cohort had at least two such native wins in **each of four**
withheld groups. The confirmation had three each on mixed tree programs and
synchronized streams. None of its three state-heavy programs improved. One
of the original compiler wins was ordinary reverse, which an existing
built-in tactic already recognizes. It received no credit for learning.

For example, [leaf_codes](holdout/leaf_codes.disp) turns tree tips into
variable-length codes on a stack. Compared with one fresh attempt, native
speedup was 511× on a long left spine, 5.03× on a balanced tree and 2.75×
on a right spine. The complete executable sped up 1.62× on
the long left spine. The other two shapes showed no material process win.
The inputs differ in both size and shape.

Both cohorts met the preset threshold at one proposal per site. On all 32
programs the four-attempt control and exhaustive enumeration matched the
learned graph and executable. Learning took 112.86 s. The learner tried
31 proposals, compared with 7,548 for exhaustive search. The summed search
times were 754 s and 690 s respectively. About 99.7% of the learner's search
time was spent on proof work. The repeat used exactly the same number
of proposals. Search took 566 s with learning and 585 s exhaustively.
Proofs alone took 564 s with learning. The ordering of the two elapsed
times reversed between runs. These are single compiler invocations on a
shared host, including concurrent compiles. They give no evidence of
consistently faster compilation from the shorter search.

### Adding an equation and measuring interference

The [second experiment](EXTENSION.md) extends a copy of the history with
one numeric training example and one numeric validation example. No explicit
rule is supplied. The learner found a way to keep a finalization step until
the end of a traversal. In [six new programs](results/first/extension.json)
it reached the solution on proposal 1 instead of proposal 10. These programs
manipulate noncommutative lists and trees. They ran 1.96–3.27× faster in
native code than the older history and four fresh attempts. All six were
effectively tied on complete process time.

The first learner preferred the newest validated rule for a class. On
[escape](extension/escape.disp) that choice displaced a valid older rule.
The native function became about 485× slower and the process about 1.58×
slower than with the older history. The repeat found a 514× native and
1.53× process slowdown. The eighth program was unchanged.

The [current selector](../../lib/flywheel/derive/selector.disp) builds a
small decision tree from successful training receipts. Each split separates
the most pairs of examples with conflicting labels. It can ask whether a
step calls itself directly, whether the base returns the state, and six other
structural questions. A remaining conflict yields no hint. Validation
controls promotion, and its features stay out of the fitting data.

With these training receipts, the learned choice for a consumer reduces
to two questions.

1. Does a step end in a call to itself? If so, consume the left part
   first, passing its state to the right.
2. Otherwise, does the base case return the incoming state unchanged?
   If so, consume the right part first. If it does more work, try applying
   the final step once at the very end.

The [three rules](#what-is-learned-and-what-is-supplied) and both
splits follow from three labeled consumer examples. A fourth example
supplies an associativity rule. The feature list and how to search for
the rules are fixed. Several held-out programs differ on features that
the fitted tree ignores. Those shifts test whether the same equations
still work, without requiring a new branch of the decision tree.

The [replay of the same eight programs](results/final/extension.json)
retained all six gains and restored the original executable for `escape`.
Recompiling the [first 32 programs](results/final/retention.json) with the
final eight-example history also reproduced all 32 learned executables byte
for byte. These are regression checks.

### Fresh follow-up

The [follow-up criteria](followup/cases.py) were set before compiling
[twelve more programs](results/final/followup.json) with the revised
compiler. Seven beat both the ordinary compiler and one fresh attempt.
Three beat four fresh attempts. All twelve matched exhaustive discovery.

| Family | Native wins over compiler | Also over one fresh attempt | Also over four fresh attempts | Whole process over compiler and one fresh attempt |
|---|---:|---:|---:|---:|
| Keep only part of a returned state | 4/4 | 4/4 | 0/4 | 3/4 |
| Transfer the newer numeric rule to structured outputs | 3/3 | 3/3 | 3/3 | 0/3 |
| Retain the older rule | 3/3 | 0/3 | 0/3 | 0/3 |
| Unsafe or unnecessary projection | 0/2 | 0/2 | 0/2 | 0/2 |

All three newer-rule wins also beat the previous history, by 1.91–2.33×
in native time. The corresponding fresh solutions appeared at proposal
10. The three older-rule cases retained the previous history's code. The
two boundary cases declined to change the program.

The [fixed-rule control](fixed.py) removes all but one validated consumer
equation from the history, retaining its original measurements. On the
ten programs where exhaustive search changed the code, the learned choice
recovered 10/10 of the same executables. The three constant choices
recovered [4, 3 and 3](results/final/fixed.json). Every control matched
a timed executable. This extra diagnostic was added after seeing the
builds. It tests whether always trying one of these rules suffices.
A programmer could still handwrite a structural decision rule.

A [separate clean run](repeat.py) reversed the order of the three training
examples and the order of the three validation examples. It then repeated
the two-example extension. New timing measurements produced a different
ledger but promoted the same equations and reproduced [all twelve
executables](results/final/reversed.json). Order and timing were varied
together. This is one check of stability on the same host.

### When does it pay?

The revised history took 122.14 s to discover and validate plus 38.35 s
for the second round. The following costs sum single invocations across
the twelve programs from the [first follow-up](#fresh-follow-up).
Concurrent jobs contribute their individual elapsed times. Proof work
is included in search. Emission includes the final replay of the proof.

| Method | Proposals | Search | Of which proofs | Total compilation |
|---|---:|---:|---:|---:|
| Ordinary compiler | 0 | 0.0 s | 0.0 s | 137 s |
| One fresh attempt per site | 15 | 75.5 s | 74.9 s | 250 s |
| One learned attempt per site | 15 | 184.8 s | 183.8 s | 428 s |
| Four fresh attempts per site | 45 | 142.3 s | 141.3 s | 358 s |
| Exhaustive discovery | 2,165 | 204.1 s | 199.2 s | 437 s |

The [audit trail program](followup/audit_trail.disp) makes the distinction
concrete. Both searches first proved that the caller needs just one field.
One fresh attempt then failed to combine the two remaining traversals. The
learned rule did combine them. On a list of length 1,280 the paired native ratio
was 1,902× and the paired whole-process ratio was 1.68×. Both improved in
all 15 pairs. At length 32 the process ratio was 1.02×. Repeated copying
of a growing list accounts for the extreme native ratio on large inputs.

The compiler took 69.7 s with the history and 40.0 s without. Saving a median
92 ms per large invocation would repay that extra build cost after roughly
320 launches with a trained history. Charging the entire training run to
this program would raise the estimate to about 2,100 launches. This is an
illustration using one build per configuration on a shared host. Neither
a lower trial count nor a faster kernel implies lower total cost.

The report also offers a [projection for a whole group](audit.py). One
pass launches each distinct program once on its primary input. Sum each
program's median paired saving in process time, including losses, multiply
by the number of passes and subtract the extra time to compile each once.
Optionally charge training once, or just its incremental cost against the
previous history. One failed measurement disables the projection for the
whole group. This is a model of repeated use, separate from the win criteria.

For instance, with 1,000 passes and training included, the initial holdout
would save about 2,772 s against one fresh attempt in the original run
and 2,966 s in the repeat. On the twelve follow-up tasks a pass saved an
estimated 275 ms and 150 ms respectively. After 1,000 passes learning
would still cost an extra 63 s and 124 s. Each scenario charges the
group independently. Summing them would charge training more than once.

### Harder consumer structures

The [lookup comparison](audit.py) uses the fixed-rule executables above.
For an exact match it chooses the corresponding training rule. On a miss it
uses the empty history. For a nearest match it minimizes the number of
different bits across the eight structural features. It tries all six fixed
ways of breaking ties between the three training profiles. These are
counterfactual choices among **already compiled binaries**, with no timing
feedback. Exact lookup recovered 5/10 solutions and nearest lookup recovered
7–9/10. The learned selector recovered 10/10.

On the later nine, eight and six programs I also checked a weaker
question retrospectively. Could nearest lookup have proposed the same
consumer equations where the compiler installed one? None of the six,
six and three installed equations had an exact training profile on its
target. Depending on how ties are resolved, nearest lookup agreed on
4–6 of 6, 4–6 of 6 and 2–3 of 3 respectively. Three of the six tie orders
agreed on every installed equation across all three sets. This check
compares suggestions only. It gives no timing result for other choices
or prediction on failures. These later tests establish reuse of equations
without showing a need for this particular decision tree.

This control also exposed how little the consumer code had changed.
Among the twelve tasks, six used consumer profiles absent from training
and validation but different in just one bit. Five of those tasks gave a
native win against fresh search. To push further, the
[distance experiment](distance/cases.py) crosses three producers with
four consumers, all **two or three features** from any training or
validation consumer. Distance here counts changed answers to the
[selector's questions](../../lib/flywheel/derive/selector.disp). It says
nothing about the distance between application domains.

The [shared module](distance/streams.disp) emits infix notation, selects
rows with a mask, or inserts a frame between tokens. A caller then counts
runs, filters data onto a stack, marks positions, or adds a trailer.
An additional three callers compute the same filtered stacks with an
`if` outside the recursive call. Their oracles and input bytes are
identical to the corresponding stack cases. They count only as a test
of sensitivity to source form.

The source checker must accept the original definitions before the
optimizer can try a law. In preparing these suites, I made some tail
arguments explicit and placed the decreasing input before a changing
state where required by the source checker. This affected the distance,
challenge and sharing programs. The [runner](study.py) records the
source and oracle hashes when building begins.

The [first run](results/final/distance.json) missed the two-profile
criterion. Three of twelve native functions improved against the
compiler and one fresh attempt. One process did. The successful
programs all had the same consumer profile. One other program timed out.
Several failures were proof refusals even though the search found a
plausible worker.

An investigation of the proof failures showed that induction could
fail when a changing accumulator preceded the decreasing argument.
[Reification](../../lib/flywheel/derive/reify.disp) now places the
decreasing argument first in a proof. It permutes formal parameters and
applications together, including recursive calls. This leaves the order
of arguments in native code alone. Both the new compiler and its successor
loaded the same two ledgers [byte for byte](replay.py). The training and
validation times in their records are the original measurements.

The [proof replay](results/ordered/distance.json) reached seven native
wins across two profiles. Two also beat four fresh attempts and the
previous history. Just one produced a whole-process win over one fresh
attempt. The same program timed out. Moving the branch still prevented
all three stack rewrites, even with exhaustive discovery. The twelve
programs became development data as soon as they informed the proof change.

### Nine new programs after changing the proof

The [challenge criteria](challenge/cases.py) require two wins on each
of two profiles at least two bits from training and validation, two wins
over four fresh attempts, successful output checks, and both boundary
tasks unchanged. The [nine independently defined programs](results/ordered/challenge.json)
met these criteria. Their profiles are new to the training history but
have appeared in the preceding diagnostic. Each row uses the larger
input and compares with one fresh attempt per site.

| Program | Native speedup | Process speedup | First successful proposal without training |
|---|---:|---:|---:|
| [Count repeated stations](challenge/layovers.disp) | 4,188× | 1.73× | 3 |
| [Report changes in a common prefix](challenge/corrections.disp) | 1,248× | 1.24× | 3 |
| [Time since the last alarm](challenge/quiet_time.disp) | 4,105× | 2.04× | 3 |
| [Finish a directory path](challenge/directory.disp) | 2.42× | 0.98× | 10 |
| [Bind a numbered logbook](challenge/logbook.disp) | 2.65× | 0.94× | 10 |
| [Fill missing text](challenge/fallback_text.disp) | 1× | 1× | Proof refused |
| [Mark free slots](challenge/free_slots.disp) | 1× | 1× | 1 |
| [Double every byte](challenge/stuffed.disp) | 1× | 1× | No replacement |
| [Shift the key](challenge/moving_key.disp) | 1× | 1× | No replacement |

The first three programs avoid repeatedly copying an increasingly long
list. Their processes were faster in every pair at the large size. None
cleared the process threshold at the small size. The two programs at rank
ten beat both four fresh attempts and the history before numeric training.
Their processes showed no material improvement. Marking free slots sped
up the ordinary executable 1.62×, but one fresh attempt did just as well.
All nine learned binaries matched exhaustive discovery.

The learned builds tried nine equations across the cohort and took 432 s
in total. Of their 237 s of search, 236 s went into proofs. One fresh attempt per site took
113 s in total. Exhaustive discovery tried 1,944 equations and took 491 s.
These are summed single builds on a shared host. The extra code the
learner manages to prove makes its compile cost substantially higher than
the one-attempt control.

### When a correct rewrite repeats work

On [infix_runs](distance/infix_runs.disp) the inlined update used the
left subtree once to check the previous token and again to recover the
count. Each recursive level could double the work. A kernel proof of
equal output permits this. Both the original and reordered proofs gave
the same learned binary, which exceeded the 45 s execution limit. That
failure remains visible in both records.

[Sharing](../../lib/flywheel/derive/share.disp) now binds an identical
recursive call once when it is guaranteed to execute. It keeps calls
local to their branch. The proof generator reifies the new binding as
a lambda application. Both proof checking and installation reconstruct
the worker with that binding. Discovery and replay use the same rule.

The [current replay](results/shared/distance.json) completed all twelve
main tasks. Eight beat one fresh attempt in the native function, two did
so as processes, and two beat four fresh attempts in native code. On
the tree with 1,024 forks the repaired worker improved the native time
443× and the process time 1.52× over the ordinary compiler and one
fresh attempt. Four attempts found the same worker. All three branch
variants still blocked the transformation.

A [separate diagnostic](results/shared/growth.json) compares the earlier
and repaired workers directly on left spines. The table reports median
native ticks for 15 trials per depth. All outputs matched. These smaller
cases illustrate the cost of duplication and earn no transfer credit.

| Depth | Ordinary | Earlier worker | Repaired worker |
|---:|---:|---:|---:|
| 4 | 3,534 | 4,294 | 1,140 |
| 8 | 12,388 | 66,348 | 2,052 |
| 12 | 14,326 | 1,054,842 | 3,154 |
| 16 | 19,456 | 15,304,842 | 3,724 |
| 20 | 32,528 | 226,785,824 | 3,800 |

### How far did sharing transfer?

The [next eight programs](sharing/cases.py) used the same history.
This time two profiles had to be entirely absent from the earlier
distance and challenge sets, as well as differing from training and
validation by at least two features. Each profile needed two native
wins. [The results](results/shared/sharing.json) **missed that goal**.

| Tasks | Different features | Native wins over one fresh attempt | Also over four | Whole process over one |
|---|---:|---:|---:|---:|
| Count packed words and empty fields | 1 | 2/2 | 0/2 | 1/2 |
| Decode edits and clip rows | 2 | 0/2 | 0/2 | 0/2 |
| Gather paths and pair frames | 3 | 2/2 | 2/2 | 0/2 |
| Two boundary cases | 2–3 | 0/2 | 0/2 | 0/2 |

Both [gather_paths](sharing/gather_paths.disp) and
[pair_frames](sharing/pair_frames.disp) used the finalization rule
learned from numbers on sequences of tree records. They ran 3.38× and
2.05× faster than four attempts or the earlier history. Only one
profile qualified. On [empty_fields](sharing/empty_fields.disp) the
process ran 1.58× faster, but its profile was only one feature away.
On [decode_edits](sharing/decode_edits.disp) the native function
improved 1,495× over ordinary compilation. The very first proposal
without training did the same thing. That case earns no learning credit.

The learned build used eight proposals and took 648 s in total.
Exhaustive search used 1,728 proposals and took 558 s. The learned search
spent 353 of 354 s constructing and checking proofs. Both searches gave
the same eight binaries. A [clean, reversed-order training run](results/shared/reversed.json)
with this compiler took 223 s and reproduced all eight. The compiler at that point
[also reproduced](results/shared/retention.json) 88/88
learned binaries from earlier sets outside the distance grid, counting
each library composition once.

### Source files as input

For [six exploratory programs](corpus/cases.py) I chose data structures
after seeing earlier feature profiles, then froze the tasks before
running optimization. This tests two new structures on real inputs.
The programs themselves were written for the experiment.

Both [char.disp](../../lib/char.disp) and [primitives.disp](../../core/primitives.disp)
are used in full, once per input, with pinned content hashes. The harness
groups bytes into pages, lines, or leaves of a balanced rope. A zero
byte is a leaf. For a positive byte, a stem records an even low bit
and a fork with an empty left child records an odd one. The remaining
bits follow in the child on the right or the sole child. All bytes can
be recovered. Python packing is outside both clocks. Whole-process time
includes the executable reading and decoding these trees and writing its
entire answer. A raw text API would have different costs.

| Program | Native on 1,851 bytes | Native on 3,141 bytes | Whole process on 3,141 bytes |
|---|---:|---:|---:|
| [Count line breaks](corpus/line_breaks.disp) | 9.84× | 11.54× | 0.98× |
| [Reverse text without tabs](corpus/backward_text.disp) | 2.21× | 1.88× | 0.98× |
| [Assemble a source record](corpus/source_record.disp) | 2.61× | 2.25× | 1.00× |
| [Order pages and append NULs](corpus/padded_buffer.disp) | 1× | 1× | 1× |
| [Find the first tab](corpus/first_tab.disp) | 1× | 1× | 1× |
| [Trim one final line break](corpus/strip_eol.disp) | 1× | 1× | 1× |

All ratios compare with one fresh attempt and the ordinary compiler,
which emitted the same binary on these six tasks. Each of the first
three won all 15 native pairs on both inputs. Four attempts still lost
on the source record. Neither scan beat four attempts. Even exhaustive
enumeration installed no change on the page task. The available
finalization rule leaves the earlier pages under a repeated traversal.
The last two programs test early exit and lookahead, which
can invalidate a rewrite. Both stayed unchanged.

The [records](results/shared/corpus.json) show **three native wins and
no whole-process wins**. For example, the line count reads 38,950 bytes
in the executable's input format on the larger file. Its native function
took 355,376 median ticks. The process took 410 ms. The stricter target
required two wins in each of two new profiles and two against four
attempts. Each requirement fell short by one win. All six learned
binaries matched exhaustive enumeration.

### Existing library code

The [frontend trial](frontend/cases.py) uses the compiler's existing
[header scanner](../../lib/frontend/parse.disp) and two new one-line
callers. One reverses the headers and one counts them. The inputs are
synthetic syntax trees using the scanner's actual tags. The
[first attempt](results/first/frontend.json) changed none of them.
[Exposing](../../lib/flywheel/derive/expose.disp) field bindings and
forwarding wrappers made the two callers recognizable. On the scanner
alone the kernel check still refused the direct rewrite.

For the [two callers](results/final/frontend.json), native speedups over
one fresh attempt were 86× and 177× on a chain of 192 nested items. On
192 items in shallow groups the figures were 1.60× and 1.87×. The same
programs on another core gave 94× and 103× for the chain, and 1.52× and
1.70× for shallow groups. Treat the large ratios as input and machine
dependent. Four fresh
attempts recovered both solutions. No whole-process measurement met the
threshold. The deep input alone occupied 532,765 bytes using the tree
encoding, and both complete processes took about five seconds. These
examples share one function and informed the change to the compiler.
They do not count as independent held-out programs.

The [library inventory](inventory.py) takes every exported, top-level
recursive definition in the non-test library sources that both calls
itself and mentions concatenation in its text. It uses the definitions
directly, including a staging helper from the working tree. Of
[18 matches](results/final/inventory.json), two failed first-order
extraction because of a remaining lambda. Twelve yielded no proposal,
three yielded no replacement and only `reverse` changed. One fresh attempt
also found that rewrite. **There was no advantage from learning on this
sample.** This checks graph changes only. It is a textual filter, includes
the scanner above and says nothing about the fraction of all programs
that are optimizable.

A separate [signature-based grid](pairs/cases.py) pairs all five eligible
list producers with the six eligible consumers in the list and raw utility
modules. The new programs contain just the two calls. The compiler built
[30 sources under five conditions](results/final/pairs.json). Six had the
same extracted program and the same five binaries as another source.
They were checked for correctness and counted only once.

At 1,024 elements, **4 of 24 distinct compositions** improved in native
time against both the ordinary compiler and one fresh attempt. Counting
or reversing a flattened list sped up 2.08× and 1.98×. The corresponding
operations on a reversed list sped up 1,775× and 2,220× because they
avoided repeatedly copying the growing intermediate list. Only those last
two gave whole-process wins, 1.48× and 1.35×. No process cleared the
threshold at 32 elements. The same equation accounts for all four gains.
It came third in fresh search. Four attempts and exhaustive search
reproduced the learned binaries on all 24 programs. This measures coverage
on related combinations of existing code, with no new pass criterion.

### Unmodified callers

A broader [coverage check](callers.py) used the sharing compiler and
original eight examples. I froze all 184 non-test modules in `lib` that
were byte-identical to the [base revision](https://github.com/libdither/disp/commit/4e1c06b993cb3bec3fc7ab8d6d3eaadf97d04db9).
I selected every named top-level definition matching a text filter for
nested calls. The inner name had to be declared recursive somewhere
in that set. This includes homonyms, proof code and code generators.
It misses calls through local names, methods or intermediate bindings.
I knew the compiler and inspected the names before launching the scan.

That gave **151 definitions across 61 modules**, six in common with
the earlier inventory. Each went through two fresh processes with one
attempt per site, once with an empty store and once with the saved
history. The [records](results/callers.json.gz) compare extracted and
resulting graphs only. There was no execution benchmark.

| Outcome | Definitions |
|---|---:|
| Unapplied lambda during extraction | 53 |
| Entry takes no arguments | 17 |
| Extraction could not be verified | 2 |
| Ten-minute deadline in one of the two modes | 3 |
| Both completed, no equation attempted | 73 |
| Both tried an equation and retained the original | 1 |
| Both made the same change | 2 |
| Different graph with learning | 0 |

Of the 76 definitions processed in both modes, 71 had distinct input
graphs, including 66 absent from the earlier inventory and all timed
sets. Only one of those 66, [trie_set](../../lib/wasm/eval.disp), got a
proposal. Neither mode constructed a replacement for it. The two successful
rewrites were [reverse](../../lib/list.disp) and
[rev_spec_nat](../../lib/search/repr_difflist.disp), which extract to the
same previously seen graph. Broadening which programs reach the proposal
stage would matter more here than ranking the current proposals better.

The check took 3 h 4 min on one worker. Six definitions in
[the binary natural number module](../../lib/search/repr_binnat.disp)
accounted for 61% of that time. Each process loaded and checked its
module separately. Loading alone took 490–583 s on successful runs of
these six. The budget expired on `bin_to_nat` with history and on
`bin_add` and `bin_mul` without it. All three remain failures.

The [same 151 names with the final compiler](results/callers-repeat.json.gz)
took 76 min on one worker. Source files for 92 names were unchanged.
The other 59 come from modules that changed during development. All
three earlier timeouts now completed. **79** definitions compiled in both
modes, giving 74 distinct input graphs. Of these, five were absent from
the first 71, including those three timeouts. The other 72 definitions
still failed extraction or lacked an argument.

Only four reached an equation attempt. The two reversals above and
[flattening syntax trivia](../../lib/syntax/cst.disp) changed identically
with and without training. Both searches declined `trie_set`. Neither the
full set nor the unchanged subset showed a graph advantage from learning.

## Changing the program, the representation and the compiler

Each row below asks whether *both* versions of the same task benefit. All
use the same four saved equations. Native wins are over the ordinary
compiler and the indicated fresh search. The process column compares
with one fresh attempt, including startup and all I/O.

| Test | Pairs | Native vs one | Native vs four | Whole process |
|---|---:|---:|---:|---:|
| [Two tree encodings](results/encodings.json.gz) | 8 | 6 | 3 | 1 |
| [Move a conditional](results/conditions.json.gz) | 6 | 6 | 0 | 5 |
| [Direct recursion and map](results/pipelines.json.gz) | 10 | 4 | 1 | 0 |

* The [first test](encoding/cases.py) changes how a delay is represented.
  Both forms run on the same input bytes. The win must hold on both CPUs
  with histories from two separate trainings. Three tasks also beat the
  earlier six-example history.
* The [second test](conditions/cases.py) moves an input- or state-dependent
  decision across a call. [Factoring the two calls](../../lib/flywheel/derive/terms.disp)
  gives search a shared view of the two branches. The new proof must still
  cover the source branches. Before this change the trained compiler left
  all six outer forms unchanged. The two extra boundary programs stayed
  unchanged on both compilers.
* On these two sets, the [control runs](results/constant.json.gz) tried
  always choosing one rule, requiring an exact feature match and using
  the closest example. An exact match recovered none of the twelve changed
  programs in either set. Nearest lookup recovered 6–12 and 12 respectively.
  The best constant also recovered all twelve conditional forms. The
  conditional result shows better coverage of the compiler.
* The [third test](pipelines/cases.py) combines two calls before using the
  trained equations. [Composition](../../lib/flywheel/derive/compose.disp)
  is a fixed transformation offered to both searches. Only two pairs also
  beat the earlier trained compiler, and **zero** met the stricter requirement
  that it had left both versions unchanged. Four additional, previously
  inspected library definitions earned no learning credit.

### Can a generated function be optimized again?

[The search](../../lib/flywheel/derive/sites.disp) looks for new applications
of each newly created worker. It can combine the worker with a surrounding
function. Each step consumes a new proof. The installer starts with the
original program and replays the entire sequence.

In the [first test](results/chains.json.gz), on records, routing and sizes,
six of nine non-controls completed a chain and won in native time. All
three deeper programs stopped after step two. Their new functions referred
to another independent recursive helper. We extended the
[dependency check](../../lib/flywheel/derive/roles.disp) and
[reification](../../lib/flywheel/derive/reify.disp) to carry these definitions.
On the [same programs](results/helpers.json.gz), 9/9 completed and won in
native time. **Zero** achieved the required process speedup. Both versions
missed a control criterion. One early return also allowed a second
valid rewrite. It stays a control. Only the first run counted as fresh.

The source checker initially rejected four of these examples using
polymorphic list concatenation, before optimization ran. We used checked
definitions of append and concatenation specialized to lists of natural
numbers. The inputs and oracle stayed fixed. Both compilers passed the
same 84 source checks on those specifications.

The next [test](windows/cases.py) asks whether this works on different
programs with little I/O compared to the amount of work described.
A queue serves every waiting job, retires the first job, then repeats.
A musical score repeats a phrase following a sequence of cues. A clock
expands a decreasing sequence of intervals. Each family has a stateful
consumer, a result-building consumer, a third transformation and a control.
There are three independent producer designs. The programs within each
family share code.

For example, [deadline](windows/deadline.disp) computes a remaining budget.
Its [specification](windows/clock.disp) constructs the ticks for a ramp,
adds a coast and a braking interval, then counts the budget down. The
optimizer learns none of these concepts. It uses the same equation twice
to postpone the extra ticks, then a different one to pass the budget
directly along the computation. The independent oracle uses the triangular
number and subtraction. The executable must produce the entire remaining
budget, even when it is longer than the input.

The [paired measurements](chain_trials.py) have eight arms. They compare
ordinary compilation, one and four fresh proposals per site, full
enumeration, the six-example and eight-example histories, and two earlier
compilers with the eight-example history. Identical programs share one
timing series. Each distinct executable occupies every timing position.
Each run starts a new process. The native timer includes one warmup before
measuring the function. We require wins over *all three* of the ordinary
compiler, four fresh attempts and the earlier trained single-step compiler
on **each** core. A completed chain must also use at least two different
validated equations, find every step on proposal one, and produce the same
executable as exhaustive search.

[All nine](results/windows.json.gz) non-controls met all three comparisons
on **both** cores on the large input. Every ordinary executable here
also came out of both fresh budgets of one and four. The six-example
history produced that same code. These comparisons share timings.

| Large input, nine paired medians per core | CPU 4 | CPU 2 |
|---|---:|---:|
| Whole process vs ordinary or four fresh | 1.79–3.25× | 1.76–3.33× |
| Whole process vs one trained step | 1.28–2.57× | 1.23–2.44× |
| Whole process vs full search | Same binary | Same binary |

The input sizes were 12, 192 and 1,152. No whole process met the
threshold on either smaller size. On the smallest, every process
median favored the ordinary compiler. Native time improved at all
three sizes. The three boundary cases each accepted the first step
and declined the next, just as the earlier compiler did. They earn
no credit.

The nine paths took **21 proposals**. All began with a finalization
rule discovered from natural numbers. Fresh enumeration reaches it at
proposal ten. Three paths need that rule twice, and the final step
differs across tasks. There is just one successful proposal per site
in all 4,536 exhaustive attempts on these paths. This lets us reconstruct
the following one-guess comparisons from [the logs](chain_trials.py).

| Selection method | Complete paths recovered |
|---|---:|
| Always the same sequence of equations, best in hindsight | 3/9 |
| Exact feature match, otherwise first fresh choice | 1/9 |
| Nearest of the three consumer examples across six tie orders | 2–8/9 |
| Fitted selector | 9/9 |

There is a simpler way to trade proposals for coverage. Consider the
best fixed subset of the three validated consumer equations at every
step. With one, two and three attempts it can reconstruct **0, 6 and 9**
complete paths respectively. A fixed sequence in the table may change
the rule with depth. A fixed subset makes the same rules available at
every depth. Both comparisons use the unique valid results reported
by full enumeration.

This comparison counts paths without running extra timing trials. Every path
includes a feature pattern absent from the validated training rows.
The same first guess followed by a handwritten structural rule could
also work. The measured selector was fitted before seeing these tasks.

The [interactive report](report/index.html) reconstructs each choice
from its logged structural features and the approved training rows.
For example, [first urgent job](windows/priority_job.disp) and
[stop at a break](windows/before_break.disp) have the *same* eight
feature bits at the second step. The same equation is proposed.
Only the first application works. The other stays unchanged at this
step even in exhaustive search. The selector can prioritize a search
without knowing that a solution exists.

In [a separate check](robustness.py), a simulator materialized the events
on 64 new inputs per program. All [4,608 output comparisons](results/robustness.json.gz)
passed across the distinct binaries and both execution modes. The two
lookups can exit early. Their native speedups on the original large
inputs reach thousands of times. Forcing them to scan every event
while preserving the input size reduced those ratios to 11.9–12.3×
and 49.0–49.3× against ordinary compilation. The complete processes
still won by 1.89–1.99×. Against the earlier trained compiler one of
those four process ratios was 1.199×, just below the threshold.

We also [enumerated](small_trees.py) every tuple of raw trees with at
most nine nodes **in total** across all the arguments, including values
outside the source types. This gives 814 tuples at arity three and 588
at arity four. The [8,864 program and input pairs](results/tuples.json.gz)
led to 51,828 executions across the distinct programs in both modes.
Every result matched ordinary compilation. This is a bounded differential
check. It cannot detect a bug shared by all executables.

### What did the extra search cost?

The first useful guess came tenth in fresh enumeration. After seeing
the ranks, we added a ten-attempt control. We [built all twelve programs](expense.py)
eight times per setting on CPU 6, starting a new process with the same
frozen state each time. The four settings each occupied every position
twice per program. The table sums per-program medians from [384 builds](results/expense.json.gz).
Proof time is included in search time, which is included in build time.

| Proposals per site | Total proposals | Same executable as trained | Proof | Search | Whole build |
|---|---:|---:|---:|---:|---:|
| One, trained | 27 | 12/12 | 25.69 s | 26.81 s | 234.18 s |
| Four, fresh | 48 | 0/12 | 0 s | 0.48 s | 147.99 s |
| Ten, fresh | 270 | 12/12 | 25.99 s | 27.87 s | 230.43 s |
| Exhaustive | 5,832 | 12/12 | 26.06 s | 40.00 s | 241.92 s |

A win here requires a 1.20× median difference and seven faster pairs out
of eight. Trained search beat exhaustive search **12/12**. Counting the
whole build, it beat none of the three alternatives on any program and
lost to four attempts ten times. Four attempts failed to reach proof
construction. Ten attempts found every rewrite at little extra search cost.

The earlier training and validation took 160.49 s. Against four attempts,
the sum of the median paired extra build costs was 87.47 s. A pass over
all twelve large inputs saved 1.84 s on CPU 4 and 1.85 s on CPU 2. That
projects to 135 or 134 passes to recover both costs. These estimates
combine separate measurements. Ten attempts and exhaustive search leave
no execution-time difference to recover training costs.

How much does *ordering* add once we have the equations? In a
[separate control](ranking.py) both sides started with the same three
consumer equations. One used the fitted selector and the other tried
all three. In [192 timed builds](results/ranking.json.gz), eight pairs
per program, all output bytes matched. The sums of the program medians
were 233.92 s for the learned order and 233.57 s for the fixed inventory.
The selector cut attempts from 81 to 27. No program met the timing
criterion for a win in proof time, search or the entire build.

### Did a real stream of jobs pay for training?

[The cost experiment](payback.py) retrained from empty storage and built
all twelve programs with each of five settings. It then served 512
batches, one job per program per batch. The inputs were new, 128 batches
small, 128 medium and 256 large, interleaved. This is a workload choice.
There were no discarded first runs. For each job the harness ran both
distinct executables in balanced order, checked their full outputs and
charged the same process time to strategies producing identical bytes.

| Strategy | Training | Builds | 6,144 requests | Total | Saved by switching to trained |
|---|---:|---:|---:|---:|---:|
| Ordinary compiler | — | 131.65 s | 1,261.49 s | 1,393.14 s | 311.71 s |
| Four attempts | — | 134.26 s | 1,261.49 s | 1,395.75 s | 314.32 s |
| Ten attempts | — | 208.74 s | 761.75 s | 970.49 s | −110.94 s |
| Exhaustive | — | 228.50 s | 761.75 s | 990.25 s | −91.18 s |
| One trained attempt | 107.75 s | 211.93 s | 761.75 s | 1,081.43 s | — |

Including training, the [recorded total](results/payback.json.gz) stayed
lower than four attempts from batch 207 on and lower than ordinary
compilation from batch 208. All the larger searches found the same
executables as training. **Ten attempts cost least on this workload.**
These are sums of process times on CPU 7 starting from a packed
compiler. Setup of the test harness, oracle computation, machine
provisioning and the build of the compiler itself are outside the
comparison. Unlike the projection above, each build happened once and
the training time is from that same run.

### When the same reader needs different rules

The first studies left an obvious shortcut. Just try ten equations in a
fixed order. We kept that control and extended the training history with
[two programs](indexing/listing.disp) that [build indexes](indexing/latest.disp).
One records a value beside a recursively computed annotation. A later
pass reads the values and discards the annotations. The second program
reads in reverse order. The two solutions ranked 21st and 51st in the
existing 216-equation enumeration. They passed validation on
[other field choices](indexing/extract.disp) and [other seeds](indexing/restore.disp).

The optimizer discovered the equations. We supplied the grammar, the
training problems and each revision to the structural features. After a
failure we tested the next revision on new programs. Each row below has
six new primary programs. Earlier programs used to develop the next
revision only earn credit for retention.

| Frozen rule selector | Main test | Qualifying native wins | Qualifying whole-process wins | Earlier graphs preserved |
|---|---|---:|---:|---:|
| [Reader features alone](results/indexing.json.gz) | Predict an index rule on a new reader profile | 3/6 | 1/6 | 115/117 |
| [Add the producer's base case](results/dual.json.gz) | Two different rules for the same reader | 2/6 | 0/6 | 115/117 |
| [Observe how the producer passes state](results/forward.json.gz) | Two different rules even when both base cases change the state | 6/6 | 0/6 | 117/117 |

The [first test](indexing/cases.py) had a fourth native win on an
already-seen feature combination. That did not meet the novelty
requirement. Two deliberate collisions lost valid optimizations.
The combined history also displaced the old rule for two earlier text
programs. Four other controls stayed unchanged. The learner matched
exhaustive search on eight of twelve programs.

The [second test](dual/cases.py) added a bit indicating whether the
producer returns the state unchanged for empty input. It applied both
rules on three of six programs and matched exhaustive search on all
eight including the controls. Why did even full search miss some calls?
Two candidate equations work on lists but fail on trees with just one
child. The [concrete counterexamples](dual/roles.test.disp) explain why
an unrestricted tree proof must fail. A third program, [reminders](dual/reminders.disp),
exposed a proof-search limit. This selector also displaced an older
rule on two other programs.

The [current selector](../../lib/flywheel/derive/selector.disp) asks
whether the state argument is passed unchanged through recursive calls
and otherwise unused in the recursive branch. This observation is a
search hint. It cannot justify erasing a computation. The optimizer
retrained on the same twelve input graphs and chose the same equations
for them. Training and validation took **156.77 seconds**. Adding the
last four examples to the older eight-entry history also preserved
all 117 earlier graphs. Neither form of retention counts as a new win.

The [third test](forward/cases.py) puts a new demand on this distinction.
For example, [tolls](forward/tolls.disp) first builds a list of nonempty
charges and a schedule of free days. It reads them with the same
accumulator loop, then checks which holidays are consecutive. Neither
producer simply returns the accumulator in its base case. The optimizer
must discover which call can drop the recursive annotation. Both calls
have the same eight reader features, but their producers pass state
differently.

| New program | Fresh ranks of the two equations | Native speedup over ten attempts | Whole-process speedup over ten |
|---|---|---|---|
| [Revisions](forward/revisions.disp) | 3 and 51 | 68.4×, 78.7× | 1.10×, 1.09× |
| [Blocks](forward/blocks.disp) | 10 and 21 | 39.4×, 51.6× | 1.02×, 1.12× |
| [Tolls](forward/tolls.disp) | 3 and 51 | 20.1×, 12.2× | 1.00×, 1.00× |
| [Alarms](forward/alarms.disp) | 10 and 21 | 73.3×, 72.8× | 0.99×, 1.11× |
| [Decisions](forward/decisions.disp) | 3 and 51 | 67.8×, 70.5× | 1.20×, 1.05× |
| [Tokens](forward/tokens.disp) | 10 and 21 | 284.6×, 305.8× | 1.14×, 1.14× |

Each pair gives the median of 15 paired ratios on CPU 6 and CPU 2.
The first process ratio for decisions rounds up from 1.197. All six
qualified in native time against ordinary compilation, one or ten fresh
attempts, the previous four rules and both earlier feature sets. Three
beat ordinary compilation in whole-process time on both cores. None
beat all the required process controls. On [provenance](forward/provenance.disp)
and [offsets](forward/offsets.disp) one caller needs the discarded field.
Search changed just the independent site on each.

All 16 sites had feature combinations absent from fitting. The six main
programs use eight distinct combinations. Those are deliberately related
tests of how a rule composes with a different caller. The tasks were
written with knowledge of the grammar. They are not a random sample of
what people program. At all eight inputs the learned order, a fixed
inventory of five relevant rules, 51 attempts and exhaustive enumeration
produced identical binaries. The ability to put the right equation
first matters under a tight proposal budget. The broader searches can
recover every result.

The [replay study](portable.py) sent the resulting proofs to a build of
the earlier checker, which has neither of the new producer observations.
It reloaded the sources for the twelve, eight and eight programs above.
Of these, 24 had a rewrite to install with the last selector. The
[archived certificates](results/portable.json.gz) cover 33 steps and
231 declaration proofs. Every re-emitted binary matched. All 432 output
checks passed. Nine deliberate corruptions were rejected in each of
five runs. The untouched programs require no replacement proof.

### Where do the end-to-end gains come from?

We replayed the eight state-passing programs on [a new input stream](stream.py)
before changing their I/O. Across [16,384 requests](results/stream.json.gz),
the learned policy cost 3,454.55 s including 156.77 s of fitting and 183.42 s
of builds. Ordinary compilation cost 3,909.91 s. Ten fresh attempts cost
3,417.13 s. Allowing 51 cost 3,302.59 s and produced the same executables
as learning. The harness checked 57,344 distinct process runs, charging
one measurement to all strategies with the same binary on the same input.

Next the [I/O study](codecs_study.py) offered native implementations of
the existing tree reader and writer. The optimizer timed all four combinations on `echo` and `annotate`. It picked both and validated
that choice on `framed` and `tagged`. Preparing the tools took 547.09 s.
Training and validation cost 222.94 s. With the solution held fixed,
**faster I/O alone** cleared the two-core threshold on large inputs for
all 10 library functions, 12 list programs and eight state-passing programs
in [5,280 measured executions](results/codecs.json.gz).

With the same fast I/O on both sides, one learned attempt beat ten on
only one of the eight original large inputs. [Increasing input length](scales.py)
gave the optimized computation more of the total. Each entry below counts
the six eligible programs that beat both ordinary compilation and ten
fresh attempts in whole-process time, including I/O.

| Input length | Original I/O | Selected I/O |
|---|---:|---:|
| Twice the original large size | 2/6 | 6/6 |
| Four times the original large size | 5/6 | 6/6 |

The [2,640 runs](results/scales.json.gz) included both dependent controls
and had no failures. This tests input size on known programs.

### Does it transfer to tree-shaped computations?

The [tree study](forest/cases.py) keeps the earlier six-equation training
history, the selected I/O pair and two previously selected compiler functions.
We wrote eight new specifications that construct overlapping alternatives.
On six, a later consumer only reads the labels. On two, it needs the branch
data. This deliberately favors eliminating unused work. We revised some
definitions to get the source proofs through the existing checker before
timing. The [earlier forms](results/forest-inputs.patch) are preserved.
Only one subject had a feature vector absent from training.

In [1,680 whole-process samples](results/forest.json.gz) on two cores,
one learned attempt beat ordinary compilation and ten fresh attempts on
all six eligible large cases. The median paired speedups against ten
ranged from 1.26× to 1.91×. None qualified on the small inputs.
The dependent controls produced the same program with all six strategies.
The earlier verifier replayed all 42 proof obligations for the six rewrites.
Changing only the two compiler functions preserved the emitted binaries
and reduced build time in all 40 matched pairs.

A wider search and a fixed inventory of five stored rules both produced
the same eight binaries as the learner. This limits what faster execution
can repay. The [deployment comparison](forest_trials.py) starts with
prepared compilers with the same native functions and I/O. It pays once for
the equation history where needed, then for one build per subject and
every call. The 2,048 mixed batches included repeated values, particularly
on the two small input domains. The harness ran 28,672 fresh processes.

| Strategy | Training | Builds | 16,384 requests | Total |
|---|---:|---:|---:|---:|
| Ordinary | — | 47.33 s | 849.26 s | 896.59 s |
| Ten attempts | — | 46.39 s | 849.26 s | 895.66 s |
| 51 attempts | — | 60.04 s | 718.21 s | 778.26 s |
| One fixed stored rule | 156.77 s | 56.27 s | 794.49 s | 1,007.53 s |
| Five stored rules | 156.77 s | 70.14 s | 718.21 s | 945.12 s |
| One learned attempt | 156.77 s | 73.29 s | 718.21 s | 948.27 s |

**The wider search cost least.** Learning saved 131.05 s of service
against ten attempts but spent 183.66 s more up front. The [separate
compiler builds](carry.py) cost 446.31 s for the packer and 2,732.14 s
for the new optimizer. The fixed and inventory controls use a separate
optimizer that cost 2,632.70 s to build with that packer. The table excludes
tool construction, the earlier compiler search and the I/O experiment.

A [clean rebuild](results/forest-repeat.json.gz) reran the same study on
two other cores. Every graph, executable and proof matched. Five of the six
large cases cleared the speed threshold on both cores. The sixth,
`after_breaks`, was faster in 12 of 15 pairs on each core, but its medians
of 1.18× and 1.19× missed the 1.20× cutoff. Over the same 16,384 requests,
51 attempts again cost least, 761.73 s against 919.81 s for learning.

### What about the order of proof attempts?

We [rebuilt the proof comparison](proof_order.py) with the same checked
compiler functions and both I/O routines. These eight programs had already
been examined. They are regression cases. All four orders produced identical
optimized graphs and executables for each program. The [first run](results/proof-order.json.gz),
[repeat](results/proof-order-repeat.json.gz) and [full replay](results/proof-order-rebuild.json.gz)
each checked 128 outputs. The timings below cover the build commands.
Only the learned order also pays for training.

| First choice | Extra proof attempts | First run | Repeat | Full replay |
|---|---:|---:|---:|---:|
| Full context, with fallback | 8 | 105.88 s | 117.29 s | 97.74 s |
| Split proof, with fallback | 2 | 85.62 s | 99.21 s | 87.13 s |
| Learned, with fallback | 2 | 116.88 s | 95.49 s | 101.05 s |
| Always try both | 15 | 125.94 s | 118.90 s | 100.56 s |
| Training | — | 26.27 s | 29.24 s | 24.84 s |

The learned order tied the better fixed rule on proof attempts and lost
on total cost in all three runs. The second compiler build took 1,792.86 s. A 1,850 s outer
limit interrupted the comparison after two commands. We checked the
rebuilt compiler byte for byte and repeated the entire measurement from
empty state with a separate limit. The partial timings are excluded.

### Can proof search learn too?

The [proof study](../../lib/flywheel/derive/proof_study.disp) revisits
the original four training graphs. It tries all prior facts, direct
dependencies or local reconstruction, minimizing proof instructions.
It abstracts references to the declarations into
[templates](../../lib/flywheel/derive/template.disp). Only templates that
survive a separate validation program can guide a fresh proof. On a miss
the solver falls back to ordinary proof search. Every template application
is checked against the newly reconstructed goal.

The [frozen experiment](results/proofs.json.gz) selected the full context
on all four examples. It restored 12 validation obligations without
lengthening the proofs. Training took 62.75 s. Over 14 held-out programs,
it restored 21 obligations on nine programs. One needed a fallback.
The binaries matched the ordinary proof strategy. Seven alternating
pairs per target, 196 builds in total, required 1.20× and five wins.
One program sped up in proof generation, one slowed down. Including
checking and loading, zero proofs sped up and six slowed down. The
sum of median proof times rose from 7.90 to 9.69 s. No whole build
cleared the threshold in either direction. Learning the guide is opt-in
with `--proof-strategy=learn`. Without a guide, automatic mode uses
ordinary proof search.

[The native control](results/engines.json.gz) gave a different result.
We manually enabled native execution of proof search and the symbolic
evaluator in the packed optimizer. The [comparison](engines.py) checks
that the two images have the same program, runtime and first 15 native
routines. Using the same full proof strategy across another 196 builds,
10 of 14 proofs and 10 of 14 complete builds sped up, with no qualifying
loss. The sum of median build times fell from 193.63 to 138.39 s.
A separate observer pass on the 17-routine compiler found 9,835 → 8,959
native search invocations and 9,371 → 9,527 checker invocations when
enabling the guide. Less work in one function did not reduce total time.

A separate [196 builds on CPU 0](results/guide-control.json.gz) tested
the same guide with both proof routines interpreted. The exact same
proof choices now sped up generation on seven programs and slowed one.
Three gains and one loss survived checking and loading. None cleared
the whole-build threshold. Summed per-program medians fell from 28.95
to 26.43 s for generation and from 53.42 to 52.62 s for all proof
work. Total build time went from 234.96 to 237.79 s. This comparison
isolates the guide within the slower engine. The faster engine has
less search time for a saved proof to eliminate.

The [current implementation](../../lib/flywheel/derive/certificate.disp)
also follows dependencies of prior facts backwards. It can reuse a cached
kernel decision only on the same complete immutable job. Installation
reconstructs and compares the declarations before resubmitting the job.
The [negative tests](check_proofs.py) corrupt receipts, code or association
with the original inputs. The earlier timing studies remain on the versions
they actually measured.

### Can a new proof method rescue a missed rewrite?

A [separate pilot](case-proof.patch) keeps the six-equation ledger
fixed. The ordinary proof collects hypotheses from the branches of an
inner condition. The second method first splits the proof at that
condition, allowing each branch to use different hypotheses. The
optimizer can try both and minimize checked proof instructions, with
ties going to the ordinary method. Both still require exact reconstruction
of the declarations and a kernel check. To admit the alternate proof,
the installer recomputes it and compares the statement of every declaration
to the ordinary version.

On [reminders](dual/reminders.disp), each method solved a different
call at depth five. The optimizer learned two labels on this one program.
It chose the first feature separating them, the presence of equality in
the recursive body. Several bits tied. The features and their order
were supplied by hand. It then checked all four sites of [calendar](dual/calendar.disp)
and [registry](dual/registry.disp), recording three informative
validation labels. Training and validation took 33.76 s. Raising the
ordinary depth to eight had required 527.3 s of proof work and 10,365
instructions on reminders. Trying both proof methods at depth five
took 6.6 s of proof work and retained 2,421 instructions. This contrast
motivated the pilot. Reminders is a training case.

The [eight new programs](paths/cases.py) were frozen before the first
application. Each method ran in a separate process. The first six
each have two conditional traversals. We required four programs across
two complete pairs on which the learner proves **both** rewrites using
one try per site, matches searching both methods, sees a new proof profile
and beats *each* single method on coverage. Two must need different
methods for the same equation.

| Calls proved | Always ordinary | Always split | Try both | Learned method |
|---|---:|---:|---:|---:|
| [Interrupts](paths/interrupts.disp) | 1 | 2 | 2 | 2 |
| [Returns](paths/returns.disp) | 1 | 2 | 2 | 2 |
| [Escapes](paths/escapes.disp) | 1 | 1 | 2 | 2 |
| [Check-ins](paths/checkins.disp) | 1 | 2 | 2 | 2 |
| [Tickets](paths/tickets.disp) | 0 | 1 | 1 | 1 |
| [Unlocks](paths/unlocks.disp) | 1 | 2 | 2 | 2 |
| [Equality and a longer step](paths/paired_hits.disp) | 0 | 1 | 1 | 0 |
| [No inner condition](paths/indexes.disp) | 2 | 2 | 2 | 2 |

**One program qualified.** On the first six, prediction matched the
best executable and proof count from trying both methods every time.
Eleven of twelve rewrites succeeded. Ten also succeeded by always
splitting. On escapes the two calls need different methods even though
the equation is the same. Neither method solved the second tickets call.
On the first control the predictor chose the wrong method and lost a
valid rewrite. A practical policy would need a fallback and should
account for the cost of using it.

The [runner](proof_paths.py) checks every distinct binary against an
independent oracle in both execution modes. It also tests damaged or
incomplete histories, a validation label inconsistent with prediction,
and reuse of fitting graphs under new names. All ten rejection cases
passed five times. The pilot is isolated from the normal compiler. Its
hashes bind a stored decision to the equation ledger. They cannot prove
where the measurements came from.

### Rechecking earlier programs on one compiler

The first [integration run](results/integrated.json.gz) rejected five
sources that used `raw_len`, four distinct programs after removing one
alias. An exported function referred to a private declaration and the
loader dropped the checked dependency. The [repair](../../lib/frontend/module.disp)
retains its checked index without exporting the private name.

We then [retrained from scratch](results/repaired.json.gz) for 118.08 s
on the same eight examples and spent another 66.84 s fitting the proof
guide. All 708 builds across 123 named programs succeeded, including
the original five failures. Six sources were aliases. Of the remaining
117, **113 reproduced their earlier optimized graphs**. Three had new
conditional rewrites and one had a different captured constant with
no rewrite. The embedded runtime changed, so none of these whole
executables had the earlier byte hash.

| Comparison on the original large inputs | Native wins out of 117 | Process wins out of 117 |
|---|---:|---:|
| Ordinary compilation | 70 | 35 |
| Also over one fresh attempt | 56 | 24 |
| Also over four | 14 | 0 |
| Also over exhaustive search | 0 | 0 |

The proof guide restored at least one proof on 58 programs and fell
back to ordinary synthesis at least once on 11. Both can happen in one
build. These figures describe a regression run on known programs.
They are separate from the original generalization tests.

An [additional replay](results/recheck.json.gz) used the same new history
on 92 later programs. All 92 optimized graphs matched. The 16 programs
from the representation experiment had different runtimes in their
executables but identical function bodies. The other 76 binaries matched
in full. We checked 1,716 outputs in both modes combined.

### What changed automatically?

The compiler can train a separate policy to search for small verified x86
functions. It can also build and evaluate a replacement for itself. Each
has its own active pointer. In the [earlier trial](results/prover.json.gz)
one policy kept every pass and used only the optimized emitter. It met
the acceptance criteria on two functions and became active. The compiler
then proposed new implementations of proof search and symbolic evaluation.
Both passed image audit and self-replay. Neither passed the timing gate.

| Candidate | Observation wins | Kernel wins | Cost | Decision |
|---|---:|---:|---:|---|
| Proof search | 3/5 | 1/5 | 1,688 s | Retain parent |
| Symbolic evaluation | 1/5 | 3/5 | 2,324 s | Retain parent |

Each workload had to win four pairs, including three savings of at least
5%. In the already accelerated parent those two native routines together
accounted for about 1–2% of elapsed cycles. A rejected timing result now
excludes that [specific recipe](../../lib/flywheel/compiler_store.disp).
An exhaustive search that finds no compatible implementation still
excludes the slot for that parent.

Starting with an empty store, the [current compiler](results/policy.json.gz)
trained on `v_is_sym`, selected on `env_lookup_tagged` and checked its
forecast on `env_has_pair` and `resolve_head`. In 143.95 s it again
chose `*BOIEAL/X`, keeping all six passes and trying just the optimized
emitter. The promotion used 7.61 s of median savings per admission batch.
All four input graphs are excluded below.

| Fresh processes after promotion | Paired search wins | Whole-command speedup | Saved per command |
|---|---:|---:|---:|
| Four library functions from an earlier experiment | 20/20 | 1.50× | 10.44 s |
| Three optimizer functions from that experiment | 15/15 | 1.56× | 19.68 s |
| Four new functions operating on expressions | 20/20 | 1.61× | 33.87 s |
| Two new functions checking proposals | 10/10 | 1.55× | 10.42 s |

There are five alternating pairs per batch on CPU 4. [The audit](policies.py)
checks matching function identities, code and constant tables from both
stores. Complete commands include loading, verification and saving the
result. The first seven functions repeat earlier work. The last six
were added with the new optimizer and were chosen by the experimenter.

Over five rounds of the two new batches, the old commands took
607.80 s. The learned commands took 383.54 s, or 527.49 s including
training. The difference is **80.31 s saved**. Starting with a packed
compiler, the first round alone saved 47.93 s before training. Four
rounds covered the cost. This arithmetic uses observed process times
for repeated commands. It does not count ten independent programs.

### Does emitter selection help outside the optimizer?

The [library test](sample.py) took the lowest two seeded hashes per
directory and recursion class, after excluding earlier test programs,
training and admission targets. Some groups contain fewer than two.
The filter looks for named definitions with a tractable argument list
in unchanged, non-test modules. This is a reproducible sample within
that population. It cannot represent the whole language.

The policy was already frozen. It used all six optimization passes
and only the optimized emitter, whereas the reference checked every
emitter. Five fresh-process pairs ran on each of two physical cores.
A win needs four faster pairs on each core, with three savings of at
least 5%. Changed code or constant tables get no credit. An unavailable
function counts against the target.

| Sample | Eligible | Selected | Same code and constants | Search wins | Whole-command wins |
|---|---:|---:|---:|---:|---:|
| [Mixed definitions](results/sample.json.gz) | 476 | 23 | 10 | 10 | 8 |
| [Previously unseen typed definitions](results/typed.json.gz) | 141 | 11 | 7 | 7 | 0 |

On the first sample, all ten comparable searches sped up, by 1.58–2.72×.
The eight complete-command wins covered five areas, including six
recursive functions. The target of a third of selections in at least
three areas was met. We missed the search target of a majority of *all*
selections. The 13 unavailable definitions are a practical limitation.

The ordinary optimizer loader could not find any of the eleven exports
in the second sample. The compiler's checked loader could extract seven.
We [let optimizer targets use checked modules](../../lib/frontend/program.disp)
and timed both policies on that same compiler. The four failures remain
in the denominator. Search was 1.67–2.21× as fast on the other seven,
but only one was recursive. The search goal needed at least two.
No complete command qualified. This is evidence about which compiler
work to omit while preserving generated code. It says nothing about
speeding up the generated functions themselves. A fixed choice of that
same emitter after seeing the winner makes the same decisions.

### Does the compiler improve itself?

We gave [the compiler](../../lib/flywheel/compiler.disp) its usual
frontend lint profile, a private state directory and a forecast of
1,000 uses. It selected `disp_lex` on its own. A byte comparison of the
two images shows just the cache flag for this slot changed. The compiler
rebuilt the candidate from itself, compared bytes and evidence, and ran
core tests. It saved 97 ms on the tools directory and 1.16 s on the
optimizer directory. All ten pairs saved at least 5%. The trial cost
336.70 s. That projects to 268 such pairs to break even. The cache
decision uses a built-in strategy. It operates independently of the
emitter choice and the equations.

[The follow-up](upgrade.py) covers every other subdirectory under
the library. The 183 files exclude byte-identical copies of training
or admission inputs. Each of two cores ran 15 alternating fresh-process
pairs per directory. In separate profiles, lexer invocations fell
from 366 to 183 on each core. The [timings](results/upgrade.json.gz)
showed 10/13 wins on both cores at 1.26–1.49×. Graphs, traits and
worlds missed the combined threshold. No directory lost by 20% on
either core. A sweep invokes the compiler once on each of the 13
directories. Median savings were 4.48 and 4.45 s per sweep. Recovering
just the initial trial would take an estimated 76 sweeps. We measured
15 on each core.

The cache did little for three different tasks. We optimized
[a timer](windows/deadline.disp), [a lookup](windows/solo.disp) and
[a queue](windows/switches.disp) with and without the cache. All 60
builds matched the reference executables. None of the three commands
met the compiler's timing criterion on either core.

Two more [automatic trials](results/generations.json.gz) started from
the cached compiler. Both left it active.

| Proposed change | Win counts on tools and optimizer | Cost | Decision |
|---|---:|---:|---|
| Cache the lexer | 5/5 and 5/5 | 336.70 s | Adopt |
| Replace lexer code using the learned emitter policy | 3/5 and 3/5 | 766.21 s | Reject |
| Cache the parser | No reuse on the first workload | 304.02 s | Reject |

The new lexer code passed verification and rebuilt itself identically.
We [checked the saved parent chain and rolled it back](generations.py)
in a separate copy. The three decisions cost **1,406.93 s** together.
At the observed median lint savings, that would take 314 or 317 sweeps
to recover. Adding the 143.95 s to learn the emitter policy raises those
estimates to 347 and 349. The measured 15 sweeps saved only 67.55 s and
69.40 s respectively. One useful change survived. The campaign as a
whole has yet to pay for itself.

### Choosing which compiler functions run natively

The [experimental optimizer](view_search.disp) asks a different question
from the [ordinary compiler trial](../../lib/flywheel/compiler.disp).
Can it *add* a native entry for a function still being interpreted?
The [driver](activation.py) builds a private compiler from the measured
source with this one experiment linked in. This leaves the regular
17-entry optimizer and its deployment mechanism alone.

The candidates are the [optimizer's](../../lib/flywheel/meta_tools.disp)
two additional emitters and the two matching translation validators.
A development probe had shown that running one emitter and its validator
together could cut the emission phase. We supplied the candidate set.
Disp must choose by timing complete commands. Each trial uses
[the same search interpreter](../../lib/search/trial.disp) as equation
discovery. It builds each addition from a checked extraction using the
ordinary unoptimized backend and profiles whether it runs. Candidates
that see no calls get no credit.

The training target is [a quoting operation](train/quote.disp). The
optimizer ranks candidates by median time saved over five pairs.
The top choice must rebuild itself byte for byte, match its parent on
the two core test files and clear both the [filter](validate/skip.disp)
and [framing](validate/frame.disp) workloads. The four-win and 5%
rules apply to each workload separately. Every compilation of a target
has to emit the same executable. The 1,000-use forecast has to recover
the entire trial cost. The experiment stops after two decisions or the
first refusal. A second trial must start from the saved successor.

The [transfer test](native_trials.py) reserves the original twelve
job, music and countdown programs for compiler timing. It also uses
the next two unused hashes per stratum from the library selection,
giving 22 functions across six areas, 12 recursive. The optimizer
does not see these timings. A win must hold against both the regular
packed compiler and the private parent on each of two cores. The
test keeps the learned emitter policy fixed for that comparison and
also times full emitter search. As in the earlier study, only identical
code and constants can earn credit.

## What is learned and what is supplied

The [search loop](../../lib/search/trial.disp) runs the same bounded
[grammar](../../lib/flywheel/derive/grammar.disp) for every subject. Disp
binds the operations by their data flow and decreasing arguments. The table
uses mathematical notation. Let O combine two intermediate values, S consume
one with a state, and F be the original recursion.

| Saved term | Equation reconstructed and proved on the target |
|---|---|
| `oacoaobc` | O(O(a, b), c) = O(a, O(b, c)) |
| `sacsbsac` | S(O(a, b), c) = S(b, S(a, c)) |
| `sacsasbc` | S(O(a, b), c) = S(a, S(b, c)) |
| `sacoasbc` | S(O(a, b), c) = O(a, S(b, c)) |

For instance, the second equation says that consuming a concatenation
means processing the left segment and passing its state into the right
segment. Rewriting the recursive definition with that equation gives a
[worker](../../lib/flywheel/derive/context.disp) that carries the state
directly. Its result must equal S(F(x), state) for **all** inputs and states.
When using an implicit empty seed, the optimizer must also prove the
required right identity on the producer's range. The
[separator example](confirmation/separator.disp) is associative but fails
this last requirement.

For an accumulated input, the first equation can serve as a lemma in a
[new proof](../../lib/flywheel/derive/transport.disp) of
F(c, O(a, b)) = O(a, F(c, b)). The combined term is
`oacoaobcscaoascb`. No accumulated-input example appeared in training.
In [ledger](holdout/ledger.disp), the charge for each item traverses the
entire previous balance. A law discovered for list concatenation helps
prove a new law about moving addition through this recursion. The new
program traverses each individual charge instead. On 2,048 items the
native speedup was 233× and the process speedup was 1.31× over one fresh
attempt. Four fresh attempts found the same code.

The search space, structural tests, proof tactics, features and cold
ordering are handwritten. The optimizer enumerates actual equations,
constructs code and proofs, measures candidate code on training examples
and keeps a [content-addressed history](../../lib/flywheel/derive/memory.disp).
The history only affects proposal order. Replay starts a new process,
uses a private state directory, and ranks valid candidates by worker size.
No external model, benchmark-specific code generator, TypeScript or new
Rust path participates. This mode is opt-in and leaves ordinary builds alone.

### A caller that sees only part of the state

The [observation proof](../../lib/flywheel/derive/observe.disp) uses the
idea of preserving only the caller's observation from
[#208](https://github.com/libdither/disp/pull/208). This implementation
synthesizes a first-order worker and uses the existing kernel independently
of that library. For a projection P, it checks P(F(x, s)) = W(x, P(s)).
A dropped field cannot be consulted by the projected worker. Returning the
whole state or depending on a discarded field prevents this transformation.

This is a deterministic proposal shared by both searches. An observation
such as `.10` selects the second field and then its first field. If its
proof succeeds, the resulting program can expose another opportunity for
a learned equation. The trial limit applies separately at each step.
[Audit trail](followup/audit_trail.disp) is an example of this composition.

### What the evidence covers

* The [entry loader](../../lib/flywheel/derive/native.disp) uses checked
  source and [certified extraction](../../lib/flywheel/certified_extract.disp).
  The frontend field test calls existing raw library code. Each ordinary
  test specification is also interpreted on small examples before timing.
* The [certificate generator](../../lib/flywheel/derive/kernel.disp) builds
  universal equality proofs about [reified](../../lib/flywheel/derive/reify.disp)
  pure first-order functions on finite trees. The pinned kernel checks the
  obligations before selection. Installation reconstructs them and verifies
  the winning evidence again. A history entry, speed measurement, or matching
  output cannot authorize a replacement.
* The correspondence of the IR to its reification, including argument
  permutation and local bindings, termination and purity
  checks, [projection substitutions](../../lib/flywheel/derive/expose.disp),
  and [plugging a proven call into its context](../../lib/flywheel/derive/sites.disp)
  remain trusted. The extraction and emission checkers, instruction semantics,
  runtime, ABI, I/O and timer are also in the trusted boundary. The kernel
  proof ends before the machine-code and I/O boundary.
* Every distinct timed executable runs in both modes. All output bytes must match
  the independent oracle, including during timing. These are sampled checks.
  Within a compiler version, equal graphs must give identical ELF files and share one measurement series.
  Native measurements use the existing [fenced timer](../../lib/x86/elf64.disp)
  after one warmup, with a fresh process for each invocation. Wall times
  include startup and full I/O without instrumentation.
* A [differential test](small_trees.py) also enumerated all 216 finite
  trees with at most eight nodes as the first argument of ten programs.
  Two programs had a second argument, tested at three values each. On
  all 3,024 inputs both modes of the learned executable gave the same
  bytes as the ordinary compiler. This checks agreement. The ordinary
  executable could share a bug with the learned one.
* A second enumeration checks [infix_runs](distance/infix_runs.disp),
  [packed_words](sharing/packed_words.disp) and
  [line_breaks](corpus/line_breaks.disp) on all 216 shapes, with one,
  two and three argument settings respectively. The ordinary executable
  and both modes of the sharing compiler’s learned executable matched all 1,296
  independent Python answers, including on irregular rope inputs.

The author knew the mechanisms while writing these tasks. Exact graph
deduplication still permits shared helpers such as concatenation.
The evidence covers controlled changes to recursive programs. It leaves
open the results on a blind sample of general software, competition with C
or Rust on the Benchmarks Game and autonomous discovery of new families of
compiler passes.

### Replaying the installed proofs

The [saved evidence](results/witnesses.json.gz) covers all 12 programs in
[the last cohort](windows/cases.py), including the three controls. An
[observer](record.disp) in a separate build recorded only accepted
rewrites after the ordinary installer had checked and emitted each program.
It reproduced the measured search choices, proof lengths and executable
hashes. The 196,346 bytes before compression contain two graph identities
per program and a sequence of sites, equations and declaration proofs.
They contain no replacement machine code.

The [replay program](replay.disp) runs in a fresh process per source.
It uses no history, selector or fallback worker proof search. It loads the
source, reconstructs the candidate and the declarations for each site,
and decodes each proof using the new declaration environment. The normal
[installer](../../lib/flywheel/derive/native.disp) reconstructs the goals,
checks the jobs and verifies code emission. This supports the eight-byte
worker equations in this set. It shares the compiler and kernel with the
optimizer, so a bug in the trusted parts above can affect both.

All **171 declaration proofs** across **24 rewrites** checked, the
12 output executables were byte-identical, and 264 executions in both
modes matched the expected answers. The [driver](witness.py) also tests
nine negative cases. Replacing the final proof of the three-step timer
with the well-formed code for a leaf keeps the identities and proposed
code intact. Installation still refused it and wrote no executable. All
nine cases passed in five independent runs. The ordinary report audit
checks identities and framing. Run replay to perform the kernel checks.

## Reproduce

Use x86-64 Linux with the usual bootstrap dependencies, Python, Git and
GNU patch. Run from the repository root. The offline audits reconstruct
the measured libraries from the [initial base](https://github.com/libdither/disp/commit/4e1c06b993cb3bec3fc7ab8d6d3eaadf97d04db9)
and the [later base](https://github.com/libdither/disp/commit/47d8c2c8ac1eb775a4cdb0bfb98bade6f532d018)
plus [archived patches](frozen.py). Keep both commits in local Git history.
New measurements still check the modules they actually compile.

Check memory first and select an allowed CPU. Most of the original
timings used CPU 2. The replication
and later tests also used CPU 4. The build-cost experiment used CPU 6.
Choose different physical cores for the paired rerun. The host was shared.

### Inspect or run one program

[Audit the measurements](audit.py) without a build, or run the
[one-program comparison](demo.py) with the restored history. The first example
trains on eight list programs, starts a new process, and constructs three
workers for a timer. The second reloads the earlier published history
and applies it to directory assembly. Each of the five builds runs in a fresh
process. The script checks the ordinary source, the full output of each
binary, and reports how many program graphs and executables match the
reference run. For directory assembly that comparison uses the newer
runtime, while proposal ordering uses the original history. The first run can
take several minutes including the compiler bootstrap.

```sh
python bench/transfer/audit.py
python bench/transfer/callers.py
python bench/transfer/test_audit.py
python bench/transfer/report.py --check
free -h
work=$(mktemp -d /tmp/disp-transfer-XXXXXX)
export TMPDIR="$work" DISP_MEM_MAX=5G DISP_SWAP_MAX=256M DISP_TIMEOUT=1800
scripts/capped.sh python bench/transfer/demo.py --learn deadline --out "$work/timer"
scripts/capped.sh python bench/transfer/demo.py directory --out "$work/demo"
```

For proof replay alone, use `scripts/capped.sh python bench/transfer/witness.py "$work/checked" --case deadline --negative`
after the setup above. Omit `--case deadline` for all twelve. Add
`--record` to rebuild the observer and require a byte-for-byte match
with the saved proofs before replay. Give each run a new output directory.

To use the saved rules directly on another ordinary function, restore
the store to a new path. An existing optimizer binary can replace
`bin/disp` here or be passed to the demo with `--compiler`.

```sh
python bench/transfer/audit.py --restore ordered/challenge --dest "$work/replay"
scripts/capped.sh bin/disp opt --recursive --derive --state-dir="$work/replay" --info
scripts/capped.sh bin/disp opt --recursive --derive --state-dir="$work/replay" \
  --target=bench/transfer/followup/audit_trail.disp:audit_trail --fuel=1 --out="$work/audit"
printf '\000' | scripts/capped.sh "$work/audit" | od -An -tu1
```

Input and output use the tree prefix encoding. A leaf is byte 0, a stem is
byte 1 and its child, and a fork is byte 2 and both children in order. The
example sends an empty list and should print a single 0. See
[trees.py](trees.py) for larger inputs. For discovery use repeated
`--train-target=file:entry` and `--validation-target=file:entry` with unary
list-input functions. Use one `--target=file:entry` for replay. A zero fuel
limit emits the unmodified compiler baseline. One is the replay default.
512 covers the enumerated grammar per site. The search deadline is checked
between operations. Keep an outer timeout.

### Repeat the initial cohorts

[The initial driver](reproduce.sh) creates a private scratch directory,
bootstraps the compiler, checks the self-build fixed point, learns from
scratch, and runs the four versions in order. This involves hundreds of
proofs and can take hours. It prints the scratch and report paths. It
leaves the binaries and receipts there for inspection. Allow sufficient
disk space and remove the directory after inspection.

```sh
CPU=2 JOBS=2 DISP_MEM_MAX=6G DISP_SWAP_MAX=256M bench/transfer/reproduce.sh
```

[Historical reconstruction](initial.py) applies the archived compiler
deltas to scratch copies only. The compiler input digest must match
before and after each step. The digest covers all compiler sources,
including the staged x86 support present in the measured checkout.
The benchmarks never use that build mode. The result directories are named
`initial`, `selector`, `ordered` and `shared`. The archived directory
called `final` refers to the selector stage. The source of each suite and
its independent oracle are bound by hashes as well. New measurements
change receipts and can change activation. The audit checks the split,
rebuilds the ledgers, checks source and input hashes, verifies program
and executable identities and recomputes every paired result. To
recheck the new run, set `work` to the directory the driver printed.

```sh
python bench/transfer/audit.py --runs "$work/initial" "$work/selector" "$work/ordered" "$work/shared"
python bench/transfer/report.py --runs "$work/initial" "$work/selector" "$work/ordered" "$work/shared" \
  --out "$work/report.html"
```

The 151-definition coverage check is a separate experiment. Collect it
in the restored source tree with the packed `current` compiler left by
the full driver. The same history is restored from the published receipts.
The original records stay untouched.

```sh
python bench/transfer/callers.py --list
DISP_TIMEOUT=33000 DISP_MEM_MAX=4G DISP_SWAP_MAX=256M scripts/capped.sh \
  python "$work/src-shared/bench/transfer/callers.py" --collect "$work/callers" --compiler "$work/current"
python bench/transfer/callers.py --archive "$work/callers/callers.json.gz"
```

### Repeat a later study

[The follow-up driver](supplement.sh) reconstructs the needed versions of
the compiler in [a fresh directory](frozen.py). It checks a source digest
for every layer. The driver prints the output location, runs the paired
comparisons and audits its results. The current working tree and the
published records stay untouched. A full run can take many hours.

```sh
free -h
CPU=4 SECOND_CPU=2 JOBS=2 DISP_MEM_MAX=6G DISP_SWAP_MAX=256M bench/transfer/supplement.sh windows
```

Replace the final argument to select an experiment.

| Study | Observations collected |
|---|---|
| `windows` | Fresh programs, two earlier compilers, empty stores, two trained histories, randomized inputs, full scans |
| `cost` | Same work plus eight rounds of four build configurations and a comparison with the unranked rule store |
| `witnesses` | Regenerate and independently replay all saved worker proofs, then test invalid proof bundles |
| `payback` | Train from scratch, build five ways, then serve the same 512 batches from distinct executables |
| `chains` | The original incomplete chains and their recheck with helper functions |
| `pairs` | Two representations, moving a branch, pipelines, constant choices |
| `proofs` | Learned proof guide, native evaluator control, invocation counts using GDB |
| `integrated` | Fresh training and comparison with all earlier suites before and after the private-dependency repair |
| `callers` | The same 151 library names with the final compiler |
| `policy` | Learn an x86 search policy, then run it on four more batches |
| `sample` | Train that policy, then apply it to a predetermined library sample on two cores |
| `typed` | Check the missing typed exports, then compare policies under the repaired loader |
| `factorial` | Time the two compiler changes separately and together on new build requests |
| `indexing` | Add two indexing equations and score reader-only selection and retention |
| `dual` | Retrain with the base-case feature, hold back paired programs and compare against a fixed inventory |
| `forward` | Repeat with the state-flow feature, all eleven controls and earlier-task replay |
| `stream` | Repeat the forwarding study and charge all selected builds and 2,048 batches of requests |
| `portable` | Archive or independently replay the new program proofs with the older verifier |
| `paths` | Fit a proof method on a previous miss, test eight sources and compare six fresh solver orders |
| `codecs` | Choose native input and output routines and keep the regular and selected builds for every comparison |
| `scales` | Include two larger input sizes for the same eight standalone programs |
| `forest` | Rebuild the I/O experiment, reuse two checked compiler functions, run the tree study and repeat the proof-order comparison |
| `activation` | Choose native compiler entries, check the successor and time separate programs and library targets |
| `upgrade` | Train a policy, run one automatic compiler trial and test any promotion |
| `generations` | Include the next two compiler decisions and check rollback in a copy |
| `all` | All of the above, including a cross-runtime check on the earlier representation binaries |

`pairs` and `all` use cores 4 and 2 in that order to replay the original
histories. The full driver needs the original Git objects, GNU patch and
the native bootstrap tools. The instruction counts in `proofs` require
hardware breakpoints. They are separate from timed measurements. New
training or a new environment may produce a different decision. A
different compiler, guest program or output cannot silently take the place
of a published measurement.
