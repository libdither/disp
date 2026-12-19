# The reference kernel and checked imports

The kernel separates the proof interpreter from search and module loading. The executable specification is in
[the symbolic machine](core/sym_machine.disp) and [the checker](core/kernel.disp).
The lockfile pins both `check_module_eff` and `check_mod`. The former remains the
entry point for standalone handler stacks and the root of the provenance chain.

## 1. Termination and evaluation

A proof is a finite tree. `eff_engine` follows strict subtrees of its current
branch, including operation payloads for cuts and function applications, and
first-order continuations for branches. A closed branch needs an operation or
a contradiction in the context. A bare effect return cannot prove a goal.
The frame contains the context, goal, operation and continuation. An extension
delegating to the core reconstructs the proof from the last two fields.

There is no global fuel argument. Each operation specifies how far to advance
its symbolic machine. Reaching the end of that allowance without the required
evidence fails the check. Search still has configurable depth and work limits.
Neither evaluating an arbitrary supplied Disp program nor calling an arbitrary
user-defined handler has a termination guarantee. The pinned interpreter runs
only its known handlers.

`Val` represents concrete or symbolic values. `Mach` also describes unfinished
applications, the continuation stack and stuck states. Machine evaluation
follows [Tree.lean](core/lean/Tree.lean), including the lazy K case of the S rule.
Keeping the two representations separate prevents discarding a diverging
argument on a call-by-value path. Neither a broad result predicate nor an
unused projection makes a divergent application a value.

## 2. Context and assumptions

The symbolic machine and checker accept a `raw given Store`. Its first
component is the empty environment. The second supplies the `Env` record
operations at elaboration. [The default](core/store_buckets.disp) gives
substitutions, memoized calls, predicates, comparisons and handler facts
separate newest-first lists. [The flat store](core/store_flat.disp) makes
all five views aliases of one list. Both carry a separate contradiction flag.

A tag's home view is selected at the call site. For example, `Env.push_fact`
prepends to the view read by `env.facts`. Readers check the tag as they scan,
so projecting a view requires no copying. `env_lookup_tagged` returns the
newest value for a key. `env_has_pair` can still find an older signature.
`env_w_desc` reads descent and recursion facts in a single ordered view.
The first matching recursion guard stops it from reusing an older descent.
Hypothesis-driven splits (`PureOp.StepHyp` and `PureOp.SplitValid`) restrict
case analysis to structural descendants of the hypothesis or formation subject,
while untyped structural and equality splitting live behind `Cap.Intensional`.

[Lean](core/lean/Store.lean) and [Rocq](core/rocq/Store.v) define
`SoundStore` by its initial state, flag and update equations, including
which views alias. For any such store, `StoreSat` requires every view to
satisfy the same fact invariant. Insertion preserves all views, including
the semantic index change at W descent. The invariant survives adding
fresh variables and lowering the index. A pruned state cannot satisfy it.

The empty, hit and frame laws apply to a tag or an ordered family of tags.
For a common history of pushes, both stores give the same filtered log
when the selected tags share a home view. `store_observations` consequently
proves agreement on the contradiction flag, newest-value lookup, exact
membership, head and deep substitution, and W ancestry. It also proves
the same memo lookup result when both scans use the same context for
comparing symbolic arguments. Filtering preserves the order of child
edges and recursion barriers. [Disp tests](core/store.test.disp) check the
bucket equations on symbolic arguments and exercise shadowing and W guards.
[Flat-store tests](core/store_flat.test.disp) check the aliases. The same
fold certificate also replays against both specializations. The log theorem
assumes consistent routing. Equality of all checker verdicts across stores
remains open.

`SoundStore` exposes five ordered list views. The checker scans them
directly. A trie could implement these projections, but using its indexed
lookups would require generalizing the reader interface and its proofs.
They must preserve shadowed signatures and W barriers as well as the latest
value.

Both builds recheck the same soundness proofs against their own exported
checker. Definitional equality connects the compiled projections and
updates to the selected store. Run [core/flat.sh](core/flat.sh) with
`DISP_NATIVE` set to the current native compiler for the second proof build.
The optional extension proofs use the default layout. Delegating to
the core strips extension tags from the facts view.

| Facts | Meaning |
| --- | --- |
| Pruned | Contradiction closes this branch |
| Subst | Refinement of a symbolic atom |
| Eq, Neq | Outcomes of equality splits |
| Pred | A predicate holds of a value |
| Sigma, SigSnd | Pair typing and deferred typing of the second component |
| Pi, Rec | Function signature and structural recursion guard |
| Univ, Abs | Universe level and opaque membership |
| W, WF, WRec, WSub | Well-founded tree, child map, recursion barrier and descent |
| Memo | An evaluated call with a symbolic result |

`Ty.assume_val` resolves the type and dispatches on its shape. For
example, applying a function whose result is a W-tree establishes a
typing. The W rule records it, so the application rule needs no knowledge
of W. A symbolic type records membership only if the environment knows
its universe.

The rules compose in [Lean](core/lean/Model.lean) and [Rocq](core/rocq/Model.v).
`SoundAssume` says that learning a justified typing preserves the environment
invariant. Each layer proves this property given any sound fallback.
`assumePair` shares the dispatch for pairs, functions and W-trees. Each
has its own proof about the fact it adds.

`assume_layers_eq` checks by reduction that the composed model computes
the same function as the flat case split exported by Disp. This keeps the
proofs independent without allocating a chain of callbacks at runtime.

`store_partition` lets two groups of rules prove their fact invariants
separately. Their tag sets must cover the log. Both groups use the same
meaning for shared tags and must retain W descent, which changes the
semantic index for older facts. The proof projects a valid log onto each
group and joins the two projections by lowering their indices to the
smaller bound at each shared step. The contradiction flag is checked once.
This works within the shared vocabulary of facts. Adding a new kind of
fact still requires defining its semantics.

A row controls operations. For example, a tree fold can prove a function
type using just the tree operation. Any subproof using ordinary function
introduction must also declare `Cap.Pi`. Each handler proves soundness for
any sound continuation. The dispatcher uses the first matching handler.
The extension checker passes an already resolved type to the same
dispatcher. Its proof shows that core rules leave extension
facts alone.

`PiOp.App` carries the selected domain and family. The checker resolves the
function and looks for this exact signature among its `LPi` facts. Extending
the context with another signature for the same tree preserves the original
one. Search tries other matching signatures if the argument or continuation
fails. An explicit ascription selects its exact signature and requires a cut
only if that fact is missing.

Resolution folds the older tail before a new refinement. Both recursive calls of
`resolve_head` use the older tail, including the call on a selected right-hand
side. Splits and unpacking supply fresh children. `assume_eq_pair` normalizes
both operands against the older facts before it stores a replacement. This
lets `deep_resolve` fold the substitutions once. Recursively normalizing each
stored value during the fold duplicated work in native code even though the
interpreter could memoize it. Concrete values return immediately. Structural
traversal of the boxed value handles nested substitutions, equality, scope and strict subterms.
Search normalizes both operands of a split before recording the fact so the
next comparison can find the same key. A symbol supplied by a proof must be
in scope. `Ty.is_pred` requires positive separation from the five sealed type
heads. An unknown comparison cannot establish separation. Universe levels
must be concrete naturals.

## 3. Module certificates

A module contains its capability row, import edges, entries and proofs. An edge
contains the complete dependency certificate and a list of zero-based entry
indices. The native loader constructs the entries and edges. Only proof proposals come
from the synthesizer or an explicit proof script.

1. Validate the row against Pi, Univ, Ind, W, WData, TreeRec, WRec and Intensional. A dependency needs
   a subset of the importing row. W includes WData in either order. Standard rows (`ROW_PURE` through
   `ROW_HYBRID`) omit `Cap.Intensional`, preventing non-intensional modules from importing intensional certificates.
2. Recursively check the dependency with the same root state on every path.
   Currying the state first makes `mod_walk(t)` identical to `check_mod`.
   A warm evaluator can reuse this key in a diamond. Eviction causes replay.
3. Reject malformed or out-of-range indices. Add only the selected closed
   facts using `Ty.assume_verified`. The dependency's internal context stays
   private.
4. Check the module's complete entry and proof lists in lockstep. Each success
   makes a fact available to later entries. Filled givens precede the other
   obligations. Private annotations keep their declaration order. Guards
   retain ownership of rebindings. A rewrite guard receives selected edges and
   earlier private annotations. It checks these and the proposal via `check_mod`
   using the [row in scope](lib/frontend/rows.disp) at the rewrite. The loader
   checks the whole module with its final settings. Later settings cannot
   retroactively approve a rewrite. Without module settings a guard uses
   `ROW_PURE`. An unrecognized stack is rejected. Standalone requests that
   omit the settings field keep the legacy `ROW_FULL` default.

[The frontend](lib/frontend/module.disp) records each checked field under
its resolved name and value. Its reference holds the module certificate, the
entry index and indices of earlier public bindings read directly by the
declaration. This lets a caller unfold a wrapper such as `Trees.cat` and use
the recursive laws it contains. Private entries remain in the dependency's
own batch. Unrelated exports contribute no assumptions.

[The loader](lib/frontend/loader.disp) verifies a batch before attaching its
certificate to the public fields. During a compilation, the module cache
keys each artifact by path, raw mode and fills. Opens, re-exports and
qualified projections reuse the references. A raw load publishes no evidence.
Checked and raw loads of `Nat.le`, `Nat.add` and `Nat.mul` now produce the same
trees. Only explicit ascriptions produce cuts.

The symbolic machine loads its store twice. Bootstrap sees the raw constructor,
getters and updaters. An ordinary import also gets the record type and checks
the declared store and `empty_env` types. Both stores certify their data
under `ROW_PURE`, so even a machine using `ROW_BASE` can import them. A flat
alias copies the corresponding field's signature.

Both store tests compare raw and checked values and apply
the checked `Env` predicate to states built by raw code. This does not type
every helper. A single colon requests a proof. A double colon supplies
elaboration metadata only. Raw-only dependencies remain unchecked.

A cut checks its premise in the current context, so it can use earlier lemmas.
A closed ascription gets the initial case-split depth for its own proof.
It inherits the remaining search fuel and the verified facts in scope.
Search unfolds ordinary definitions, uses signatures for recursive or symbolic
calls and honors explicit ascriptions. It accumulates preceding declarations
once. After a failure the loader checks each remaining declaration against
the last valid prefix. This keeps one failed declaration from masking another.
For a worker outside that certificate the caller can reference the worker
directly or use an explicit ascription. For example,
[cube composition](lib/presheaf/cubical.disp) ascribes `Cube.subst_f` so
downstream proofs can apply it to symbolic formulas without splitting them.

[The extension kernels](core/power_kernels.disp) have a different entry point.
They erase extension assumptions with `strip_ext_env` before core delegation.
A classical witness cannot be imported as a core fact by claiming a stronger
row or by placing a foreign operation in a core proof.

### Recursion profiles

| Row | Operations available above the base | Typical use |
| --- | --- | --- |
| `ROW_DATA` | W formation, variables and constructors | A client taking a fold as an argument |
| `ROW_ELIM` | W data, `TreeRecOp.Check`, `WRecOp.Check` | Programs written as folds |
| `ROW_FIX` (alias of `ROW_FULL`) | Structural, lexicographic and W induction | Existing recursive programs |
| `ROW_HYBRID` | Both sets | Interoperation and equivalence proofs |

The [sealed recursors](core/kernel.disp) are ordinary executable trees.
The checker recognizes their heads. Each new effect has one operation.
Neither rule pushes recursion guards or ancestry facts.

For example, addition recurses on the right child of a successor. The
leaf returns the other operand. The stem case is impossible for naturals.

```disp
let add := tree_rec({m} => m, t, {_l, r, _il, ir, m} => succ(ir(pair(r, t), m)))
test add(3, 2) = 5
```

`TreeRecOp.Check` branches on the input shape. It assumes the input type
before refining the parent so ordinary predicate inversion can establish
that the right child is a natural. It checks the actual application in
each branch. Each delayed child call has a local function signature. To
force `ir` the caller must give a child in the domain and evidence that
it equals `r`. This is why a proof cannot ask for the result on an
unrelated tree. Unused children stay unevaluated. `TreeRecOp.Check` requires
`Ops.triage_domain`, ensuring the domain predicate performs a `triage` on its
fresh argument and rejecting uninspectable domains such as `Any`, a universe,
a function or an abstract binder.

`WRecOp.Check` turns the entire step into one dependent function goal.
First introduce the shape, then the child function, then a function from
positions to results for those children. For W naturals, splitting the
Boolean shape before introducing children reduces the position type to
`Empty` or `Unit`. The [Lean](core/lean/Recursors.lean) and
[Rocq](core/rocq/Recursors.v) proofs use induction on semantic W membership.
The lifter derives the step equation from the compiled combinator. W data
rules remain shared with direct W induction.

[The checked examples](lib/theories/recursors.test.disp) exercise both rules,
including Ackermann as nested folds. [The refinement test](lib/search/refine.test.disp)
checks the fold, direct addition and their pointwise equality as one module
before using `View.of_path` to select direct addition. A second dependent
fold proves that both W workers return the same natural. Both proof
systems prove inclusion of the base stack in the data stack, the data
stack in each recursion profile and both profiles in the hybrid stack. Search can use verified
signatures of sealed calls on symbolic arguments, just as it can for a fixpoint.
The equality proof itself uses tree recursion.

The [earlier library technique](lib/theories/elim.disp) remains available.
Its input-first folds take their branches as arguments and require a separate
induction proof for each motive. [Those clients](lib/theories/elim.test.disp)
use `ROW_BASE` or `ROW_DATA` and link under `ROW_IND` or `ROW_FULL`.
A former data-only `ROW_ELIM` dependency should use `ROW_DATA` to remain
importable by `ROW_FULL`. A dependency using the new operations needs a
consumer that declares them.

[Lean](core/lean/Proofs.lean) and [Rocq](core/rocq/Proofs.v) also prove
three properties of the exported trees. The import and handler proofs
meet at `ElimRow`. It says every capability in a row belongs to `ROW_ELIM`,
regardless of order.

- `elim_import` proves `ElimRow` for every dependency reachable from an
  accepted `ROW_ELIM` module, even along edges that select no entries.
  The general lemma `import_policy` handles any restriction that permits
  W data whenever it permits full W induction.
- `elim_rejects_recursion` rules out induction operations, W unpacking and
  guarded W calls for arbitrary payloads.
- `elim_rejects_w_fix` rules out opening induction on a fixpoint outside
  the W data case.

Both refusal proofs assume a continuation with an evaluation proof. They
cover the fixed stack and the module dispatcher for every `ElimRow`.

[Kernel tests](core/kernel.test.disp) check that full W takes precedence
over W data in either row order and reject a W tag with a payload.
Hand-built handlers that share a prism take the first match.

## 4. Verification boundary

The [Lean proofs](core/lean/Proofs.lean) and [Rocq proofs](core/rocq/Proofs.v)
establish `check_mod_sound` on the exported checker. `proofSize` is tree height.
A common upper bound covers the entire finite module tree, including its
dependencies. The proof of the module walk establishes the closed entry
invariant at that height before selected entries are added to the next
context. The directional lower-to-upper semantic bridge thus needs no
runtime height argument. Check the generated lifts and the assumption
reports with `./core/verify.sh --strict` and `./core/verify_ext.sh --strict`.

The native evaluator, arena and compiler remain outside the formal proof.

## 5. Costs and choice of default

Keep the bucket layout and direct induction as the default. Every example
below needed fewer search steps with direct induction, including W naturals.
Removing W induction would also remove unpacking and guarded calls from
existing certificates. A fold can avoid that state when the program is
written as a fold. A program with general lexicographic calls still needs
a different implementation or an equality proof.

### Size and proofs

The shared verifier comprises 1,447 source lines across primitives, effects,
the bucket layout, symbolic machine and kernel, including comments. The
recursor-specific operations occupy 57 lines from `Ops.tree_ih` through
`Ops.w_rec_step`. The direct induction step and W step together occupy 102
lines, including W data shared with the eliminator profile. Choosing a row
leaves the module checker capable of checking the other profiles.

| Exported stack | Distinct reachable tree nodes |
| --- | ---: |
| `H_BASE` | 9,544 |
| `H_DATA` | 12,281 |
| `H_ELIM` | 13,559 |
| `H_FIX` | 13,576 |
| `H_HYBRID` | 14,853 |

These counts follow children from each exported stack root and count a
structural hash once. The whole kernel export grew from 15,784 to 17,334
nodes. The native compiler grew from 6,540,802 to 6,554,124 bytes. Stage
two and three matched exactly.

The dedicated recursor lemmas occupy 159 Lean and 142 Rocq lines. Compiling
these files took 1.81 and 2.34 seconds respectively on one shared Linux
host. The shared handler proofs in `Sound` took 33.52 and 11.37 seconds.
These are individual compilation times with imports already built. Both
profiles share the semantic model and the generated proof modules.

### Search and replay

Run `cargo test --release --locked --manifest-path boot/disp-boot/Cargo.toml recursor_profiles -- --nocapture`.
Each [case](lib/theories/recursor_cases.disp) starts with fresh evaluator
memoization. Steps count stage-zero evaluator interactions through search
and forcing the proof. Words count the packed proof DAG in 64-bit words,
including its local evaluation allowances. Each proof must replay successfully.

| Program | Fold steps | Direct steps | Fold words | Direct words |
| --- | ---: | ---: | ---: | ---: |
| Addition | 976,207 | 266,841 | 2,561 | 2,201 |
| Multiplication | 2,385,984 | 545,453 | 2,683 | 2,402 |
| List append | 1,216,167 | 467,733 | 2,696 | 2,509 |
| Ackermann | 2,630,145 | 834,679 | 2,677 | 2,261 |
| W natural to natural | 824,457 | 234,286 | 2,156 | 2,201 |
| Binary tree lookup | 1,773,444 | 614,415 | 2,701 | 2,311 |

The hybrid module for both additions and their equality took 8,837,553
steps and 3,121 words. The refinement test also checks structural identity of the selected
worker with the direct worker. Their native computation is the same,
so the direct timing covers both. It excludes view construction.

Run `bin/disp-native run --raw bench/recursors.disp -- elim` and repeat
with `fix`. The harness times the same six computations, including result
checks and one print, with a monotonic clock inside each fresh process.
The workload includes 512 lookups along 64-node paths. In five alternating
runs, elapsed times were 1.99–3.35 seconds for folds (median 2.70) and
0.43–1.16 seconds for direct calls (median 0.45). These are aggregate
measurements on a shared machine. The test checks outputs and has no
timing threshold.

### Cold native imports

[The driver](scripts/bench-kernel.py) runs the same 112 tests from
[the original bucket kernel](https://github.com/libdither/disp/commit/755df831a10eb33db65b047c06acb412911f547b)
using `--cases` and three checked imports in fresh processes. Use the
compiler built for each source tree. Both the compiler and the loaded
library must use the same store. The native loader checks the pinned
kernel, so start the flat compiler from the Rust bootstrapper.

With `FLAT` set to an absolute output path and `CASES` pointing to the
original test file, run
`./core/flat.sh "$PWD/boot/disp-boot/target/release/disp-boot" bootstrap -o "$FLAT"`,
then `chmod +x "$FLAT"` and
`./core/flat.sh python "$PWD/scripts/bench-kernel.py" "$FLAT" --cases "$CASES"`.

Each cell gives median CPU seconds and peak resident MiB on Linux. The
machine was shared. The arithmetic, x86 and I/O cases load `lib/nat.opt.disp`,
`lib/x86/verify_laws.disp` and `lib/io.disp`.

| Workload | Original buckets | Merged base | New buckets | Flat |
| --- | ---: | ---: | ---: | ---: |
| Common core | 2.63 / 105 | 2.57 / 104 | 3.05 / 115 | 3.17 / 117 |
| Arithmetic | 21.57 / 175 | 30.52 / 242 | 19.25 / 202 | 48.40 / 332 |
| x86 laws | 48.07 / 436 | 42.71 / 437 | 45.15 / 471 | 66.07 / 609 |
| I/O | 49.90 / 279 | 45.02 / 279 | 46.35 / 282 | 124.36 / 550 |

To isolate specialization, I applied just the bucket record and the
`given Store` plumbing to the original kernel. All 204 exported definition
hashes matched the original, including the checker. The complete change
adds capabilities, opacity checks and search rules. The common core cost
rose by 0.42 CPU seconds and 10 MiB over the original. The flat version
scans unrelated facts in each view, most visibly on I/O. These four-way measurements
precede the guard and search corrections.

After the final guard, search and checked import changes, I repeated
the paired comparison three times. Each column uses the compiler and
library from the corresponding revision.

| Workload | Original buckets | Final buckets |
| --- | ---: | ---: |
| Common core | 2.94 / 104 | 3.24 / 115 |
| Arithmetic | 20.74 / 198 | 23.04 / 216 |
| x86 laws | 47.05 / 436 | 44.90 / 472 |
| I/O | 46.32 / 238 | 57.67 / 249 |

To measure the cost of loading the core, I kept the same five imports
and replaced the 112 tests with `test t = t`. The median of three runs
rose from 1.51 / 88 to 2.08 / 99. The extra time and memory are visible
even without the individual proof cases. These timings include startup,
loading and elaboration. They do not isolate the cost of a single rule.

### Native compilation and reuse

The native bootstrap builds a standalone compiler with
`./scripts/bootstrap.sh --verify-fixpoint`. The Rust bootstrapper emits Stage 1.
Two native self-builds must produce byte-identical Stage 2 and Stage 3 images.
[The tree exporter](lib/tools/core_trees.disp) supplies the definitions to
[the lock generator](core/export.py) and [the lifter](core/lift.py).
The standalone root `t_B` is still `t_check_module_eff`. The generated trees
also cover `check_mod` and the structural recursion of `mod_walk`.

In [the Rust bootstrapper](boot/disp-boot/src/arena.rs), closing a scope
reclaims temporary nodes even in recycled slots below its starting point.
A 4,096-slot second memo table protects expensive outer applications from
collisions with intermediate calls. Both tables drop entries that mention
reclaimed nodes.

The [standalone x86 runtime](lib/x86/elf64.disp) checks a second table only
on a miss in its normal application cache. It reserves 1,024 slots (16 KiB)
and an equal amount of scratch space. To qualify, an application must allocate
at least 131,072 fresh nodes and both inputs must predate the current IO
continuation. A lower threshold admitted thousands of intermediate calls
during a single verification, enough to evict the earlier certificates.
Recycling a slot can make the allocation estimate low. This affects cache
admission only.

The table is weak. After Cheney collection, every dynamic handle in the
function, argument and result must already have a forwarding address from
the current collection. Permanent handles stay fixed. The runtime rehashes
surviving entries with the new epoch and discards the rest. An explicit
memo reset invalidates entries before forcing collection. No lookup can
approve a new certificate without running the same pure checker.

The [loader](lib/frontend/loader.disp) builds a complete certificate from
the search result before replay. It passes the certificate through an IO
continuation so the collector can reclaim search temporaries. A second
boundary after replay releases checker temporaries. Standalone callers and
the IO loader use the same verifier and diagnostic path.

## 6. Regression coverage

- [Core tests](core/kernel.test.disp) cover negative recursion, divergence
  under Any, projection and S-rule evaluation order, induction argument
  mismatch, child-map labels, future atoms, universe resizing, malformed
  imports, row escalation, diamonds, lexicographic Ackermann and W recursion.
  They also apply two signatures of the same identity tree in either order
  and reject an unverified signature. [Search tests](lib/theories/theories.test.disp)
  check backtracking after a failed continuation and explicit selection.
- [Extension tests](core/power_kernels.test.disp) check the classical witness
  boundary.
- [Native imports](scripts/test-native-cli.py) exercise a diamond over
  arithmetic, a private helper, a transparent wrapper, raw tree identity,
  root diagnostics and both valid and invalid guarded replacements.
  [Loader tests](lib/frontend/loader.test.disp) reject forged settings,
  invalid indices and insufficient rows. [Bootstrap tests](boot/disp-boot/src/lib.rs)
  check that a shared dependency costs zero further interactions on a
  memo hit and still checks successfully after eviction.
- A compiled [ELF fixture](scripts/test-native-cli.py) reverses a runtime
  input twice. The collector runs once with a live argument, twice when
  the argument is released, and three times with an explicit reset. This
  checks reuse and reclamation without a timing threshold.
- [Binary transport](lib/tests/bridge_ua_binnat.test.disp) checks the recursive
  successor and conversion workers in a standalone module before proving the
  same transport equality at an arbitrary natural number.
- [Arithmetic rewrites](lib/nat.opt.disp) and [x86 laws](lib/x86/verify_laws.disp)
  must be loaded via a checked import. Running a file as an unchecked root
  alone does not discharge its annotations.

The [native test workflow](.github/workflows/test.yml) lists the bootstrap,
library shards and tool checks. Run `python scripts/native-check.py bin/disp-native`
for the command fixtures and add `--shard 0/14` through `--shard 13/14` for the
library and checked source cases. The [strict proof scripts](scripts/verify-proofs.sh)
also check the generated definitions against the installed compiler.
