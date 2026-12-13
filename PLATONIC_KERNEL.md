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
indices. The driver constructs the entries and edges. Only proof proposals come
from the synthesizer or an explicit proof script.

1. Validate the row against Pi, Univ, Ind and W. For each edge check that the
   dependency row is a subset of the importing row.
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

Checked fields carry their module certificate and entry index through opens,
qualified projections and graph snapshots. For each transparent export the
driver also records the indices of earlier public bindings referenced directly
by the declaration in that certificate. This lets a caller unfold a wrapper
such as `Trees.cat` and apply the recursive laws it contains. Neither private
bindings nor unrelated exports are added. A receipt hit can reconstruct the
certificate on demand. The graph cache keys entries by the source and its
transitive imports. Edits during elaboration prevent a deferred save from
publishing stale evidence under the new dependency hashes. A raw load
contributes no checked fields. The driver omits automatic cuts on checked
functions, so `Nat.le`, `Nat.add` and
`Nat.mul` retain their raw trees. Explicit ascriptions remain available.
A cut checks its premise in the current context, so it can use earlier lemmas.
A closed ascription gets the initial case-split depth for its own proof.
It inherits the remaining search fuel and the verified facts in scope.
Search unfolds ordinary definitions, uses signatures for recursive or symbolic
calls and honors explicit ascriptions. It accumulates preceding declarations
once and reports the failed entry even when a receipt deferred synthesis.
For a worker outside that certificate the caller can reference the worker
directly or use an explicit ascription. For example,
[cube composition](lib/presheaf/cubical.disp) ascribes `Cube.subst_f` so
downstream proofs can apply it to symbolic formulas without splitting them.
This change covers the host driver. The independent self-hosted frontend
still constructs explicit cuts and calls the standalone checker.

[The extension kernels](core/power_kernels.disp) have a different entry point.
They erase extension assumptions with `strip_ext_env` before core delegation.
A classical witness cannot be imported as a core fact by claiming a stronger
row or by placing a foreign operation in a core proof.

## 4. Verification boundary

The [Lean proofs](core/lean/Proofs.lean) and [Rocq proofs](core/rocq/Proofs.v)
establish `check_mod_sound` on the exported checker. `proofSize` is tree height.
A common upper bound covers the entire finite module tree, including its
dependencies. The proof of the module walk establishes the closed entry
invariant at that height before selected entries are added to the next
context. The directional lower-to-upper semantic bridge thus needs no
runtime height argument. Check the generated lifts and the assumption
reports with `./core/verify.sh --strict` and `./core/verify_ext.sh --strict`.

The first implementation used a flat list with a separate indexed interpreter.
Proving the projection law alone took 544,383,663 cold-equivalent steps and
123,830,263 live nodes. Its soundness wrapper still replayed the parent
checker. Moving the buckets into the verified interpreter removes this second
checker, the projection proof and the redundant replay. The native evaluator,
arena and compiler remain outside the formal proof.

## 5. Costs

Physical lines, including comments and blank lines, from `wc -l` on the four
reference sources. These counts exclude proof scripts, search and host code.

| Source | Before | After |
| --- | ---: | ---: |
| primitives.disp | 79 | 79 |
| eff.disp | 175 | 175 |
| sym_machine.disp | 483 | 482 |
| kernel.disp | 493 | 569 |
| **Total** | **1,230** | **1,305** |
| Optional power_kernels.disp | 608 | 600 |

The same 86 core tests and two checked-import workloads were run with each
revision's native evaluator. Each measurement used a fresh session with
`DISP_MEMO_CACHE=0`, `DISP_VERIFY_CACHE=0`, `DISP_GRAPH_CACHE=0`,
`DISP_FAST_BUNDLE=0` and `DISP_OPT_OBJECTIVE=none`. In this setup `cold_equiv`
is exact. Peak live nodes are the maximum of node count minus free slots
before each collection and at exit. Timings in seconds include startup and
vary with machine load. Compare work using the cold counts.

| Workload | Version | cold_equiv | Peak live nodes | Seconds |
| --- | --- | ---: | ---: | ---: |
| Common core tests | main | 2,099,845 | 1,334,165 | 4.44 |
| | Flat | 2,564,225 | 1,643,185 | 6.56 |
| | Six fields | 1,960,322 | 1,323,058 | 3.69 |
| nat.opt | main | 38,111,020 | 4,799,499 | 22.61 |
| | Flat | 122,572,400 | 10,710,403 | 78.94 |
| | Six fields | 37,382,471 | 4,180,908 | 25.41 |
| x86 verification laws | main | 97,438,344 | 31,034,722 | 60.21 |
| | Flat | 122,254,464 | 36,321,489 | 85.67 |
| | Six fields | 92,516,613 | 23,781,043 | 49.12 |

Additional cold runs on the six-field checker used the same settings. The two
overlays and the separation algebra were loaded by checked import.

| Workload | cold_equiv | Peak live nodes | Seconds |
| --- | ---: | ---: | ---: |
| Full core (112 tests) | 2,178,722 | 1,463,955 | 3.22 |
| Extensions (76 tests) | 428,072 | 294,628 | 2.50 |
| Binary naturals (37 tests) | 478,782,837 | 43,776,126 | 215.42 |
| Scorer (70 tests) | 120,710,708 | 27,499,967 | 51.24 |
| growth.opt | 192,957,329 | 10,877,896 | 82.65 |
| list.opt | 120,022,073 | 10,856,731 | 55.86 |
| presheaf/pcm | 336,354,962 | 38,608,700 | 148.21 |

A separate warm run of the common 86 tests dispatched 1,879,304 steps.
Its `cold_equiv` was 1,961,830, 1,508 above the cache-disabled count. The
snapshot came from a cost-recording run of the same file with
`DISP_MEMO_MIN_COST=0`. That run used 1,932,740 steps with an unbounded
memo table. The tables above use the bounded evaluator with no snapshot.

Cold work fell by 6.6% on the common core tests, 1.9% on arithmetic and
5.1% on the x86 laws. Peak live nodes fell by 0.8%, 12.9% and 23.4%,
respectively. The increase in trusted code comes mainly from checking module
dependencies. The previous flat version had 1,333 trusted lines. The six-field
version saves 28 lines there and removes the separate 202-line indexing
experiment, including its tests.

The evaluator reclaims search traces in batches, including allocations that
reused holes below a scope marker. The driver keeps the proofs for replay.
A 4,096-slot second table protects expensive outer applications from collisions
with intermediate calls. Both tables drop entries that mention reclaimed nodes.
Any cached verdict can be evicted, and a miss runs the same checker again.

The fast bundle certifies 24 views. The builder releases the temporary trees
for each compiler harness and each subsequent emission. It retains the harness
functions, compiler constants, tree-builder roots and transferred trees.
A cold `--check-lock` run with the compiler bootstrap, graph, receipt and
evaluation memo caches disabled certified all views in 468.92 s. It peaked at
7.14 GiB under an 8 GiB cap, used no swap and matched the lock byte for byte. The
separate `--verify-only` path checks integrity and runs smoke tests without
building the compiler again.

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
- [Checked imports](test/checked-dag.test.ts) exercise arithmetic across
  modules, a private helper, shared dependencies, raw identity and replay
  after memo eviction. The same suite accepts a guarded identity rewrite,
  rejects its false successor variant and checks graph snapshot invalidation.
- [Contextual worlds](test/contextual-worlds.test.ts) check closed wrapper
  certificates, including a conjunction of two recursive type predicates.
  The wrapper ascribes the predicates when calling them so their signatures
  are available during independent verification.
- [Binary transport](lib/tests/bridge_ua_binnat.test.disp) checks the recursive
  successor and conversion workers in a standalone module before proving the
  same transport equality at an arbitrary natural number.
- [Arithmetic rewrites](lib/nat.opt.disp) and [x86 laws](lib/x86/verify_laws.disp)
  must be loaded via a checked import. Running a file as an unchecked root
  alone does not discharge its annotations.
