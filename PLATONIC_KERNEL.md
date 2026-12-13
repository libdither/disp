# The reference kernel and checked imports

Candidate C+ separates a small proof interpreter from search, module loading and the
optional indexed interpreter. The executable specification is in
[the symbolic machine](core/sym_machine.disp) and [the checker](core/kernel.disp).
The lockfile pins both `check_module_eff` and `check_mod`. The former remains the
entry point for standalone handler stacks and the root of the provenance chain.

## 1. Termination and evaluation

A proof is a finite tree. `eff_engine` follows strict subtrees of its current
branch, including operation payloads for cuts and function applications, and
first-order continuations for branches. A closed branch needs an operation or
a contradiction in the context. A bare effect return cannot prove a goal.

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

The reference context is one list of facts, newest first.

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

Resolution folds the older tail before a new refinement. Chasing a selected
right-hand side can only use the older tail. Structural traversal of the
boxed value handles nested substitutions, equality, scope and strict subterms.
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
   The application key is independent of the importer. A warm evaluator can
   reuse a verdict in a diamond. Eviction causes replay.
3. Reject malformed or out-of-range indices. Add only the selected closed
   facts using `Ty.assume_verified`. The dependency's internal context stays
   private.
4. Check the module's complete entry and proof lists in lockstep. Each success
   makes a fact available to later entries. Filled givens precede the other
   obligations. Private annotations keep their declaration order. Guards
   retain ownership of rebindings and independently check any proposed helper
   facts before a rewrite.

Checked fields carry their module certificate and entry index through opens,
qualified projections and graph snapshots. A receipt hit can reconstruct the
certificate on demand. The graph cache keys entries by the source and its
transitive imports. Edits during elaboration prevent a deferred save from
publishing stale evidence under the new dependency hashes. A raw load
contributes no checked fields. The driver
does not wrap checked functions in automatic cuts, so `Nat.le`, `Nat.add` and
`Nat.mul` retain their raw trees. Explicit ascriptions remain available.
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

[The indexed evaluator](lib/opt/env_kernel.disp) projects the list into six
order-preserving buckets for substitutions, memoized calls, predicates,
equalities, contradictions and structural facts. Search uses the projections.
`K_env` specializes the StepGoal handler, dispatches other proof operations to
the reference handlers and consumes the same proof format. Memoized calls
still use the complete context when their keys require semantic comparison.

[The projection proof](lib/opt/env_projection.disp) checks the signatures of
the actual lookup, projection and bucket selector. It proves that adding one
fact preserves lookup, then proves by induction on `List(Tree)` that
`bucket_lookup(xs, tag, key)` agrees with the flat lookup for arbitrary
lists, tags and keys. The shrinking list is the first argument to the
projection, so the induction can refer to a symbolic tail.

[The other checked laws](lib/opt/env_laws.disp) cover bucket insertion and
exclusion, shadowing, memo priority over predicates, predicate delivery and
completed machines. The `seed_cert` wrapper first tests a candidate with the
indexed checker. The parametric soundness theorem requires parent acceptance
for the exact candidate entry list. The indexed checker alone cannot grant a
trusted receipt. Equivalence of arbitrary machine steps and of entire
interpreters remains open. Native compiler and arena correctness remain
outside the Disp proof.

## 5. Costs

Physical lines, including comments and blank lines, from `wc -l` on the four
reference sources. These counts exclude proof scripts, search and host code.

| Source | Before | After |
| --- | ---: | ---: |
| primitives.disp | 79 | 79 |
| eff.disp | 175 | 175 |
| sym_machine.disp | 483 | 513 |
| kernel.disp | 493 | 566 |
| **Total** | **1,230** | **1,333** |
| Optional power_kernels.disp | 608 | 597 |

The same 86 core tests and two checked-import workloads were run with each
revision's native evaluator. Each measurement used a fresh session with
`DISP_MEMO_CACHE=0`, `DISP_VERIFY_CACHE=0`, `DISP_GRAPH_CACHE=0` and
`DISP_OPT_OBJECTIVE=none`. In this setup `cold_equiv` is exact. Peak live nodes
are the maximum of node count minus free slots before each collection and at
exit. Timings in seconds include startup and vary with machine load. Compare
work using the cold counts.

| Workload | Before cold_equiv | After cold_equiv | Before peak | After peak | Before s | After s |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Common core tests | 2,099,845 | 2,564,225 | 1,334,165 | 1,643,185 | 4.44 | 6.56 |
| nat.opt | 38,111,020 | 122,572,400 | 4,799,499 | 10,710,403 | 22.61 | 78.94 |
| x86 verification laws | 97,438,344 | 122,254,464 | 31,034,722 | 36,321,489 | 60.21 | 85.67 |

The full 107-test core run used 2,752,634 cold-equivalent steps and
1,765,186 nodes. The 76 extension tests used 277,348 and 217,751 respectively.
Checking the standalone projection proof without native acceleration used
544,383,663 cold-equivalent steps and peaked at 123,830,263 live nodes in
326.81 s. This is a separate proof workload. Ordinary checked imports do
not load the projection proof.

The arithmetic overlay now discharges explicit helper obligations, as well
as the rewrite proofs. Full replay and repeated search in a flat context add
work. The evaluator reclaims per-entry search traces, including recycled
slots, while the driver retains certificates needed for replay. The
direct-mapped application memo can evict any result.

## 6. Regression coverage

- [Core tests](core/kernel.test.disp) cover negative recursion, divergence
  under Any, projection and S-rule evaluation order, induction argument
  mismatch, child-map labels, future atoms, universe resizing, malformed
  imports, row escalation, diamonds, lexicographic Ackermann and W recursion.
- [Extension tests](core/power_kernels.test.disp) check the classical witness
  boundary.
- [Checked imports](test/checked-dag.test.ts) exercise arithmetic across
  modules, a private helper, shared dependencies, raw identity and replay
  after memo eviction. The same suite verifies the indexed laws and uses
  the certified wrapper.
- [Arithmetic rewrites](lib/nat.opt.disp) and [x86 laws](lib/x86/verify_laws.disp)
  must be loaded via a checked import. Running a file as an unchecked root
  alone does not discharge its annotations.
