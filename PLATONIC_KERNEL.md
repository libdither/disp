# The reference kernel and checked imports

Candidate C+ separates the proof interpreter from search and module loading. The executable specification is in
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

The reference checker and proof search share six fields. The contradiction flag
is separate from the five newest-first lists for substitutions, memoized calls,
predicate applications, equalities and structural facts. The lists contain the
original tagged facts. The same semantics applies to each list in the Lean and
Rocq models. There is one checker and one representation to audit.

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
The fact tags and storage remain shared. A row selects which proof operations
may use those facts. The extension checker passes an already resolved type
to the same dispatcher. Its proof shows that core rules leave extension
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

1. Validate the row against Pi, Univ, Ind, W and WData. A dependency needs
   a subset of the importing row. W includes WData in either order.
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
   earlier private annotations. It rechecks them with the proposed proof through
   `check_mod`. A standalone function guard can establish both signatures itself.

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

### Recursion through ordinary functions

`H_ELIM` combines the base stack with `Cap.WData`. It accepts formation,
constructors and already typed W-trees. It rejects raw induction, W unpacking
and recursive calls that depend on descent facts. Full W and data-only W
share a single step function and evaluate a goal once.

[The library](lib/theories/elim.disp) supplies two ordinary programs.
`TreeRec(P)` gives each branch delayed results for its children, so a
branch can skip either one. `WRec(A, B, P)` gives the step a function from
child positions to results. Both specialize to the supplied result family
`P`, which can depend on the input.

[The executable example](lib/theories/elim.test.disp) checks three pieces.

1. Prove the desired recursor signature using tree induction or W induction.
2. Check a client under `ROW_ELIM` with the recursor as a function argument.
   Its proof uses ordinary function application, with no recursion guards.
3. In a module with both capabilities, import the two checked signatures
   and apply the client to the recursor. Removing either signature makes
   replay of the example fail.

Both proof systems establish `H_BASE ⊆ H_ELIM ⊆ H_FULL`. Here inclusion
means the same proof tree succeeds under the larger stack. The plain tree
client can use `ROW_BASE` and link under `ROW_IND`. The W example uses
`ROW_ELIM` and links under `ROW_FULL`.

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

The linked program still relies on induction to justify the implementation.
No new primitive or exemption from dependency checking is needed.

## 4. Verification boundary

The [Lean proofs](core/lean/Proofs.lean) and [Rocq proofs](core/rocq/Proofs.v)
establish `check_mod_sound` on the exported checker. `proofSize` is tree height.
A common upper bound covers the entire finite module tree, including its
dependencies. The proof of the module walk establishes the closed entry
invariant at that height before selected entries are added to the next
context. The directional lower-to-upper semantic bridge thus needs no
runtime height argument. Check the generated lifts and the assumption
reports with `./core/verify.sh --strict` and `./core/verify_ext.sh --strict`.

An earlier prototype used a flat list with a separate indexed interpreter.
On the previous evaluator the projection law alone took 544,383,663 cold-equivalent steps and
123,830,263 live nodes. Its soundness wrapper still replayed the parent
checker. Moving the buckets into the verified interpreter removes this second
checker, the projection proof and the redundant replay. The native evaluator,
arena and compiler remain outside the formal proof.

## 5. Costs

Physical lines, including comments and blank lines, from `wc -l` on the four
reference sources. These counts exclude proof scripts, search and the loader.

| Source | Before checked imports | Checked imports | With eliminators |
| --- | ---: | ---: | ---: |
| primitives.disp | 79 | 79 | 79 |
| eff.disp | 175 | 175 | 175 |
| sym_machine.disp | 483 | 482 | 482 |
| kernel.disp | 493 | 569 | 579 |
| **Total** | **1,230** | **1,305** | **1,315** |
| Optional power_kernels.disp | 608 | 600 | 600 |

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

### Checked import measurements before the eliminator changes

Each timing below starts a fresh native process and includes startup.
Both revisions ran the same 86 core cases, adapted to the checker arity
of each revision, and three one-line checked imports through
`bin/disp-native test`. Peak resident memory covers the entire child process.
The native runner has no equivalent of the retired evaluator's `cold_equiv`.
Its optional ELF profile measures live arena nodes at collection boundaries.
A run without a collection has no live sample.

The baseline is [main at the merge base](https://github.com/libdither/disp/commit/4e1c06b993cb3bec3fc7ab8d6d3eaadf97d04db9).
Each cell is the median of three cold runs. Each workload started both revisions
together, with the four pairs running in parallel after the test suites had
finished. The checked imports load `lib/nat.opt.disp`, `lib/x86/verify_laws.disp`
and `lib/io.disp`.

| Workload | Main seconds | Main peak MiB | This branch seconds | This branch peak MiB |
| --- | ---: | ---: | ---: | ---: |
| Common core tests | 1.52 | 99.4 | 1.52 | 99.6 |
| Arithmetic rewrites | 11.29 | 193.0 | 12.14 | 174.1 |
| x86 verification laws | 29.64 | 694.4 | 29.24 | 434.6 |
| IO library | 19.67 | 275.2 | 31.99 | 242.9 |

Before the runtime and loader changes, arithmetic took 28.74 seconds and
538.1 MiB on this branch. IO took 56.99 seconds and 660.8 MiB. Compared
with main, core time is flat, x86 uses 37% less peak memory and arithmetic
takes 7.5% longer. IO still takes 63% longer. In a traced build the loader
and guards used the same checker tree, but some later calls for the same
dependency had a different argument handle. The table only reuses exact
live keys. A miss runs the checker again.

A separate run with `DISP_ELF_PROFILE=1` measured the largest live set
after collection. Core ran without a collection. These samples exclude
temporary nodes between IO boundaries, which contribute to peak RSS.

| Workload | Main collections | Main live nodes | Branch collections | Branch live nodes |
| --- | ---: | ---: | ---: | ---: |
| Arithmetic rewrites | 3 | 530,996 | 3 | 542,337 |
| x86 verification laws | 2 | 619,360 | 3 | 624,060 |
| IO library | 4 | 655,733 | 7 | 641,818 |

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
