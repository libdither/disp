# Making verified optimization pay for itself

A faster function is useful when it saves more time on real inputs than it costs to find,
check and maintain. Measure two loops independently. The developer waits for a verdict on
an edit. The optimizer spends a bounded search budget to reduce the cost of future work.

Small proof edits now meet the subsecond target on three real files. The biggest remaining
costs show up on wide modules and new proofs. The first verified data structure change
reduced whole-module CPU time on very wide inputs. Learned proposal order is still an experiment.

## What checks what

- **Source definitions.** Keep a readable reference and its [guard](lib/guards.disp).
  A checked [optimization overlay](lib/list.opt.disp) supplies a replacement and a witness.
  The guard builds the claim from the actual old and new values. For raw bootstrap consumers,
  [check the installed function](lib/frontend/export_index_verified.disp) separately.
- **Compiler.** [Extraction](lib/legacy_compiler/flywheel/certified_extract.disp), [search](lib/search/trial.disp),
  [artifact checks](lib/legacy_compiler/flywheel/elf_audit.disp) and [compiler generation](lib/legacy_compiler/flywheel/compiler.disp)
  have distinct jobs. Matching output on samples is useful for measurement. The precise claim
  covered by each certificate depends on the stage. A source theorem alone says nothing about
  machine-code emission.
- **Graph transformations.** The [graph](lib/wire/graph.disp) and the
  [relation proof library](lib/virtual_double/optimization.disp) let a pass describe how two
  representations simulate the same operations. Compose the local proofs and show agreement
  on the result a caller can observe. The [earlier study](archive/experiments/wire/PLAN.md)
  preserves the graph semantics, resource rules, experiments and open proof obligations.

[Proof search](lib/theories/auto.disp) proposes certificates. The
[pinned checker](core/kernel.disp) decides whether they establish the claim. The compiler
can reuse a verified result only while its inputs still match. Neither timing nor an
external proposal can discharge a proof.

## 1. Keep experiments out of the bootstrap

The [Rust bootstrapper](boot/disp-boot/) retains evaluation, IO, native emission and hardware
measurement. The [wire experiment](archive/experiments/wire/) owns the Rust enumerator, its
generation schedules and its Python driver. The [proof policy experiment](archive/experiments/proof-policy/evolve.py)
uses the same [session client](scripts/proof_bench.py) as the benchmarks. Hardware drivers
live in [bench/wire](bench/wire/). The [runtime fork packer](lib/x86/rt_fork.disp) stays
separate from the [experimental assembly](lib/wire/rt_fork_asm.disp).

[The build key](scripts/compiler-key.sh) follows literal imports from the build roots and
includes host and build inputs. Ambiguous cases fall back to broader hashing. This trades a
fraction of a second per lookup for avoiding a bootstrap on unrelated edits. Check the
[launcher regression](scripts/test-compiler-key.sh) when changing imports or build roots.

## 2. Establish the costs

Run `bin/disp --compiler-path` once to obtain the matching local executable. Use
`python -B scripts/perf.py run --preset edits --label before` for the three real edits and
`--preset quick` for proof and loader workloads. Give the next run a different label and
use `python -B scripts/perf.py diff before after`. [perf.py](scripts/perf.py) records the
compiler, work done, time and memory. A first run may need to fill the import cache.

[The checker workloads](bench/antt/README.md) include dependency graphs, natural numbers,
lists, independent copies and Church conversions. They also compare fresh processes and live
edits with a pinned AnTT checkout. Use the original inputs, altered claims and restores
together. Separate process startup, elaboration, proof discovery, replay and reused work.
The checkers have different input languages and obligations.

## 3. Make a small edit cheap

Keep one `test --verify --stdin --profile` process alive and send a path on each line.
The [loader](lib/frontend/loader.disp) remembers the last successful streamed verification
batch. Its key includes the root, checker settings, proof policy, guards and imported context.
It compares ordered entries, recorded reads and resolved certificates. After a change, full
search needs the same prior facts. First-stage scoped searches can use narrower evidence
when earlier alternatives and ambient hints cannot change the decision. Unsupported cases
recheck. Tests and guards still run. A failed request leaves the last passing batch intact.
The loader scans the equal prefix in a pure loop, entering the IO verifier on the
first mismatch. The same reads into an identical ordered certificate pool resolve
to the same direct dependencies.

The [CLI tests](scripts/test-native-cli.py) exercise changes to premises, hints, policy,
paths and failure recovery. We ran the [edit benchmark](scripts/proof_bench.py) on the
original and final compilers in both orders, pinned to the same logical CPU with disk
caching disabled. Each session restored the final declaration or block three times.
These are medians over the six edits per compiler.

| Module | Before | With reuse | Checked on restore |
| --- | ---: | ---: | ---: |
| [x86 proof](lib/x86/verify_laws.disp) | 7.80 s | 0.32 s | 1 of 35 |
| [Guarded recursion](lib/guarded.disp) | 0.56 s | 0.14 s | 1 of 15 |
| [Equality](lib/eq.disp) | 5.62 s | 0.39 s | 3 of 56 |

Preload, file writes and unchanged replays are excluded. The three input files were
identical across compiler versions. The comparison includes all compiler changes.
Position changes can invalidate a suffix. Inactive transitive dependencies can still
cause a session reset. Use fresh-process parity on the same edits when widening the reuse rule.

A separate run on the self-built compiler after optimizing the prefix scan measured
0.28 s, 0.19 s and 0.32 s on those three edits, respectively, with three samples each.
That run used warm imports. For an isolated comparison of the prefix scan see the
[Fan edit results](bench/antt/README.md).

### New proofs in a warm session

The six independent snippets in `scripts/proof_bench.py --mode warm` still cost about
two seconds each after preloading imports. Across 12 alternating pairs, the median of
the six-proof means went from 2.13 s to 2.23 s. The new compiler was slower in eight
pairs, with a median paired slowdown of 4.7%. Both builds used the same revised
[bit congruence lemma](lib/wire/bit_cong.disp) so the earlier compiler could preload
the library. All 144 requests passed and checked the same number of declarations.

**Keep related candidates in one process.** In a separate run we checked those six
snippets and six variants at distinct paths, three sessions in each order. The variants
changed the bit variable from 0 to 3, reversed the word arguments in the addition and
subtraction claims, and added an unused word argument to the zero law. Median time per
snippet, averaged within each group, fell from 1.69 s for the first group to 0.78 s
for the second. All 228 declarations were checked with zero root reuse. The biggest
difference was in initial certificate replay for subtraction, from 2.80 s to 0.027 s.
Both variants rejected an incorrect result. This measures the benefit of a warm session
on related claims. It does not establish a speedup for arbitrary new proofs.

## 4. Reduce cold work

- Recognize a closed pair before trying to prove universe formation for a repeated product.
  Fan 1024 now finishes and retains 1,024 dependencies at the join. The old run timed out
  after ten minutes. Short-circuiting failed branches also took a small invalid tree test
  from about 25 seconds to under 0.1 seconds.
- Keep explicit proof frames for long application spines and use existing checked memo
  operations for repeated symbolic operands. NatConv 1,000 and both depth-15 tree cases now
  pass at the original limits. [Tree conversion](bench/antt/README.md) still spends tens
  of seconds constructing and replaying a single certificate.
- [Share the commutative congruence lemma](lib/wire/bit_cong.disp) to keep the default
  policy from spending minutes on one expanded term. Direct or closure-first search can
  help on separate workloads. Earlier failed stages and error diagnostics also cost time.
- On an error, resume diagnosis at the first failure if the successful prefix used the
  default search and initial replay, with no wrapped hints. Other cases diagnose from
  the beginning. [Paired checks](bench/antt/README.md) covered both routes.
- In the [Cartesian univalence proof](lib/presheaf/cart_ua.disp) and the
  [equivalence fiber](lib/presheaf/glue_core.disp), unpack the tuple and use the
  equality it already carries. Converting the witness to reflexivity again stalled
  two suites for more than 20 minutes each. Check the [concrete Glue laws](lib/tests/cart_glue.test.disp)
  separately with `test --verify`. An uncached run took 338 s, including 113 s for the
  general law and 61 s for its specialization. The cost depends on surrounding declarations.
- [Intern captured constructors](lib/frontend/cir.disp) so cold imports find native
  implementations. Both [Rust](boot/disp-boot/src/lib.rs) and [Disp](lib/frontend/cli.disp)
  use the same checked selection for tree equality. The pinned function and arity must match.
  On a tiny cold root the first bootstrap stage fell from about 126 seconds to 3.3 seconds.

## 5. Prove a real compiler change

The [reference export scan](lib/frontend/export_index.disp) visits newest definitions first,
keeps the last binding of each name and returns the winners in declaration order.
[The replacement](lib/frontend/export_index_impl.disp) buckets names by final byte, then
compares the complete key. It keeps the reference scan below 192 entries or when at least
three of the four sampled endings agree.

The virtual double category (VDC) library expresses lookup and insertion as operations on
related states. [ScanCell](lib/virtual_double/scan.disp) composes those witnesses by induction.
Observation proves equality of the entire output, including payload and order, for arbitrary
lists of trees. The [overlay](lib/frontend/export_index.opt.disp) checks the replacement.
The [installation theorem](lib/frontend/export_index_verified.disp) connects it to the
exact function used by the raw frontend. The raw build does not import the proof library.

The [operation benchmark](lib/frontend/export_index.bench.disp) alternates the scan and
installed implementation. Seven fresh-process pairs per input gave the following medians.

| Input | Scan | Installed |
| --- | ---: | ---: |
| Surface, 300 entries | 71 ms | 41 ms |
| State, surface, state again, 484 entries | 160 ms | 57 ms |
| Numbered names, 2,048 entries | 3,876 ms | 634 ms |
| 254 identical endings and two outliers | 47 ms | 62 ms |

The last case defeats the sample. Worst-case work remains quadratic. A separate native
comparison built two otherwise identical compilers choosing the scan or the index. It
loaded a raw module of numbered bindings and checked the count and first, middle and last
values with disk caching off. At 4,096 entries the median paired saving in user CPU was
5.37% over four alternating pairs. Results at 2,048 were mixed. Most frontend steps do
other work. Count time spent proving the replacement separately from using it.

Two other implementations passed the same guard. One used a trailing digit or name
length, the other sampled more widely and could use the penultimate byte. Both improved
the two-outlier case in five paired trials, but lost all five on the mixed barrel and
all three on surface. The simpler installed index remains the default.

### Reusing the relation proof across a family of frontend scans

To test whether proof infrastructure compounds across targets, we factored the shared
lookup agreement and filtering induction into [SelectCell](lib/virtual_double/select.disp)
and an unparameterized [bucket index](lib/frontend/assoc_buckets.disp) (supporting both
27-bucket tree-shape slots for syntax trees and suffix-skipping slots for names, cached on
disk with zero `given` parameters), paired with a width-gated
[planner](lib/frontend/assoc_plan.disp) (`96 × 192` cutoff) and a
[compound-key shape guard](lib/frontend/assoc_shape.disp).

We then proved and installed four more frontend scans in [state.disp](lib/frontend/state.disp)
and [module.disp](lib/frontend/module.disp), with checked installation theorems in
[binding_filter_verified.disp](lib/frontend/binding_filter_verified.disp) and
[core_index_verified.disp](lib/frontend/core_index_verified.disp):

- **`unshadowed_meta`** (metadata shadowing on opens and finalization): O(1) tagged-pair
  rejection via [assoc_shape.disp](lib/frontend/assoc_shape.disp) plus an O(1) empty-incoming
  shortcut. Proof cost: 3.26 s.
- **`matching_records`** and **`exported_guards`**: width-gated shared-suffix bucketing via
  [assoc_plan.disp](lib/frontend/assoc_plan.disp). Marginal proof costs: **2.05 s** and
  **1.30 s** (5 lines of proof each, versus 21.59 s for the original standalone export scan).
- **`st_merge_core_map`**: 27-bucket tree-shape indexing gated at 128 source entries via
  [core_index_impl.disp](lib/frontend/core_index_impl.disp), reusing `assoc_buckets.disp`.
  Marginal proof cost: **3.56 s**.

Guard re-checking in the overlays remains the main verification cost (5.3 s for
`core_index.opt.disp`; keeping the three binding-filter proofs inline in
[binding_filter.opt.disp](lib/frontend/binding_filter.opt.disp) avoids a cold un-deduplicated
certificate blowup, finishing the opt file cold in ~101 s and the full cold
[binding_filter.test.disp](lib/frontend/binding_filter.test.disp) suite in 177.5 s).
[The association-list benchmark](bench/assoc/README.md) records five alternating native pairs
across real, held-out and adversarial inputs (`unshadowed_meta` 2.83×–45.7× on real opens and
33,816× on empty-env finalization; `st_merge_core_map` 1.77×–2.96× across all six real opens;
adversarial worst cases 0.70×–0.95×). In alternating whole-compiler comparisons pinned to CPU 0
against the pre-change compiler, real unmodified standard-library loads sped up consistently:
`lib/domain.test.disp` **-21.9%** (`11.73 s → 9.16 s`, 5/5), `lib/verdict.disp` **-21.5%**
(`0.845 s → 0.664 s`, 5/5), `lib/std.disp` **-12.3%** (`2.532 s → 2.220 s`, 5/5), and cold
`lib/frontend/loader.test.disp` (`DISP_MOD_CACHE=0`) **-3.5%** (`16.55 s → 15.98 s`, 2/3).

## 6. Test external proposals

[The proposal experiments](bench/proposals/README.md) compare search policies and
candidate equations under equal slot limits. An external process may suggest an ordering.
Disp checks grammar membership and constructs fresh evidence for a new program. Keep
training, validation and held-out targets disjoint. Record the budget spent, including
proposal generation, and compare with a cheap deterministic ordering.

The model found a framing rule within six attempts that the native order missed. The
structural ordering found it earlier. On reversal the native prior beat both alternatives.
Interleaving orders is promising on these related examples. Keep the model optional until
it gives a repeatable benefit after setup and verification on new programs. A third
case, duplicating elements in selected rows, gave every arm the same final code.
The first attempt without any saved rule found it too.

## What to measure next

1. On large edits, time frontend processing and reuse separately. Restoring all 258
   declarations in the Fan benchmark still takes about half a second with zero checks.
2. Reduce the cost of new conversion proofs. Compare discovery and replay on both a true
   goal and an altered one, then check real proof suites for regressions.
3. Reuse the scan witnesses to test a better index on concentrated names and measure the
   whole module, including small inputs. Keep the readable scan as the control.
4. Freeze the proposal order before adding independent operation families. Require a gain
   over native search and a non-model ordering after charging inference and checking.
