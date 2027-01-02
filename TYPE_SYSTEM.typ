#set document(title: "Disp Type System — Verified Algebraic-Effect Core")
#set page(margin: 2cm, numbering: "1")
#set text(font: "New Computer Modern", size: 10.5pt)
#set heading(numbering: "1.")
#show heading.where(level: 1): set text(size: 18pt, weight: "bold")
#show heading.where(level: 2): set text(size: 14pt)
#show heading.where(level: 3): set text(size: 11.5pt, style: "italic")
#show link: set text(fill: rgb("#0b63b0"))

#let note(body) = block(
  breakable: false,
  above: 0.8em,
  below: 0.8em,
  stroke: (left: 2pt + rgb("#cccccc")),
  inset: (left: 1em, y: 0.35em),
  body,
)

#let invariant(title, body) = block(
  breakable: false,
  above: 0.8em,
  below: 0.8em,
  stroke: (left: 2.5pt + rgb("#0b63b0")),
  inset: (left: 1em, y: 0.35em),
  text(weight: "bold")[#title: ] + body,
)

#align(center, text(22pt, weight: "bold")[Disp Type System])
#v(0.3em)
#align(center, text(13pt)[Verified Algebraic-Effect Core & Modular Proof-Power Extensions])
#v(0.5em)
#align(center)[
  Disp checks dependent types by evaluating programs on symbolic inputs.
  The kernel replays finite proofs. Lean 4 and Rocq 9 establish soundness
  for its exported Tree Calculus definitions.
]
#v(1em)

#note[
  *Entry points.* The production lock in `core/kernel.lock.json` pins `check_cert`
  from `core/kernel.disp`. Start there to follow a checked import.
  `check_eff` checks one claim with a supplied handler. A standalone minimal
  flat-store reference kernel (`M_sym`) lives in `core/min_kernel.disp` (pinned
  by `core/min_kernel.lock.json`), backed by two standalone C11 checkers in
  `core/chk/`. The ten optional extension tiers in `core/power_kernels.disp`
  have a separate root, `check_power_cert`, pinned by `core/power_kernels.lock.json`.
]

= From an annotation to a checked claim

1. *Elaborate.* For a checked import, the frontend resolves a declaration's
   value, its `:` annotation and the bindings it reads. A `::` annotation
   supplies elaboration information only. The distinction matters even
   when the resulting program trees are identical.
2. *Propose.* The loader can request a proof from `auto_cert_module_imports`
   in `lib/prover/auto.disp`. The synthesizer builds a tree of `ProofOp`
   instructions. If the author supplied an explicit proof, that proof
   occupies its own slot. Search cannot replace it on failure.
3. *Replay.* The loader assembles the certificate. The kernel checks its
   dependencies and runs the type on the value. Predicates such as `Nat`
   return Booleans. `Eq` requires equal sides and a leaf witness. `Sigma`
   sequences two checks through `and_then`. Applying `Pi`, `Universe` or `W`
   emits a request for the checker to discharge before resuming.
4. *Publish.* After the batch passes, the loader attaches checked claims
   to the bindings that established them. Clients can use those claims
   under compatible capability rows.

#invariant("Requests and evidence")[
  A type can request `TyOp.Forall`, `TyOp.InUniv` or `TyOp.InW` (tags 0, 1 and 2).
  A proof proposes steps for justifying such a request. The checker chooses
  which steps are allowed. A failed search leaves the claim open.
]

== Core judgments & type formers at a glance

Disp separates *type formation* (`Formed k T`, defined in `Realizability.lean` / `Realizability.v`)
from *membership* (`Realizes` / `ExactIn`, written $v in T$) so vacuous interpretations are ruled
out. `check_cert_sound` proves unconditional `SemInhabits` for any accepted certificate; combined
with a formation proof `Formed k T`, `RealizabilitySpec.certified` yields non-vacuous membership
`ExactIn T v` under the certificate's capability row $rho$ and dependency list.

#figure(
  table(
    columns: 4,
    stroke: 0.4pt + gray,
    align: left,
    inset: 5.5pt,
    [*Form*], [*Surface syntax*], [*Kernel request / check*], [*Realizability meaning ($v in T$)*],
    [Predicate / refinement], [`Nat`, `Bool`, `Refine(A, p)`], [`PureOp.Check` on $T(v)$ (`Refine` sequences $A(v)$ and $p(v)$ via `and_then` / `PureOp.AndThen`)], [$T(v) arrow.b.double t$ (`true`); for `Refine(A, p)`, $v in A$ and $v in p$],
    [Equality], [`Eq(a, b)`], [`PureOp.Check` on sides + leaf witness], [$v = t$ (`qed`) and $a = b$ under valuation],
    [Dependent pair], [`Sigma(A, {x} => B)`], [Sealed `Sigma`; `PureOp.AndThen` (`v.fst : A`, `v.snd : B(v.fst)`)], [$v = t(a, b)$, $a in A$, $b in B(a)$],
    [Dependent function], [`{x : A} -> B` / `A -> B`], [`TyOp.Forall` → `PiOp.Check` / `IndOp.Check` / `TreeRecOp.Check` / `WRecOp.Check` (on `W` domain)], [$forall x in A, exists y, v(x) arrow.b.double y and y in B(x)$],
    [Well-founded tree], [`W(A, B)`], [`TyOp.InW` → `WOp.Check` (`sup` intro / formation); `WOp.Unpack`], [$v = t(a, f)$, $a in A$, $forall i in B(a), exists y, f(i) arrow.b.double y and y in W(A, B)$ (least such predicate)],
    [Cumulative universe], [`Universe(l)` (aliases `Type` = `Type_0`, `Type_1`, `Type_2`)], [`TyOp.InUniv` → `UnivOp.Check`], [$T$ is a formed type code at level $<= l$],
  ),
  caption: [Core type formers and their realizability semantics over untyped Tree Calculus values.],
)

#figure(
  table(
    columns: 3,
    stroke: 0.4pt + gray,
    align: left,
    inset: 5.5pt,
    [*Row*], [*Capabilities enabled*], [*Intended profile*],
    [`ROW_PURE`], [`PureOp` only], [Concrete predicates, `Eq`, `Sigma`, closed cuts],
    [`ROW_BASE`], [`+ Pi, Univ`], [Dependent functions and stratified universes],
    [`ROW_DATA`], [`+ W`], [W-type data portable across recursion/fold profiles],
    [`ROW_IND` / `ROW_FULL`], [`+ Ind` (and `+ W` in `ROW_FULL` = `ROW_FIX`)], [Structural/lexicographic induction (`ROW_FULL` is the stdlib default)],
    [`ROW_ELIM`], [`ROW_DATA + TreeRec, WRec`], [Eliminator-only folds without general `IndOp`],
    [`ROW_HYBRID`], [`ROW_FULL + TreeRec, WRec`], [Combined direct induction and fold eliminators],
    [`ROW_INTENSIONAL`], [`+ Intensional` (`Split`, `SplitEq`)], [Opt-in untyped tree splitting (blocked from importing into weaker rows)],
  ),
  caption: [Capability rows controlling which `ProofOp` handlers `check_cert` admits; `import_policy` enforces row monotonicity across all dependencies.],
)

= Values and symbolic evaluation

All Disp values are built from the leaf `t`, stems `t(x)`, and forks `t(x, y)` (`pair(x, y)`).
`core/primitives.disp` defines the minimal substrate (booleans, pairs, `triage`, `select`,
`cond`, `wait`, `fix`, `Nat`, `tree_eq`, `nat_lt`). `core/eff.disp` defines `and_then`,
`and_call`, `delayed`, and the recursive first-order predicate `Tree`. The `List` predicate
is defined in `lib/surface_core.disp`.

== Boxed Symbolic Values (`Val`)

`v_conc(x)` boxes a concrete tree `x` as the stem `t(x)`. The four variants of
`Val` are tagged forks.

- `Val.VStem(c)` and `Val.VFork(l, r)` hold symbolic children. The smart
  constructors box the whole tree whenever all its children are concrete.
- `Val.VSym(u)` refers to a fresh variable at index `u` in the valuation.
- `Val.VEq1(x)` holds the first argument of a partially applied equality test.

#invariant("Structural Unforgeability")[
  The machine checks the outer fork before interpreting a symbolic tag.
  A program returning a tree shaped like `Val.VSym(u)` produces a boxed
  concrete tree, so it cannot introduce a variable into the valuation.
]

== Logical views of the environment (`Env`)

The checker and search share a contradiction flag and five newest-first views
for substitutions, memoized calls, predicate applications, comparisons and
structural facts. The default store in `core/store_buckets.disp` gives each
view its own list. The alternative in `core/store_flat.disp` aliases all
five views to one log.
Each view filters by tag. The symbolic machine owns `LSubst`,
`LMemo`, `LPred`, `LEq` and `LNeq`. The kernel records function signatures
(`LPi`), universe bounds (`LUniv`), recursive calls (`LRec`), W data (`LW`),
type assumptions (`LTyped`) and formation hypotheses (`LValid`).
The `pruned` flag closes a contradictory branch. When checking the second
field of a pair, the checker can use facts established by the first field.

=== Store invariants

The `Store` parameter supplies an empty environment and the record operations
used at elaboration. The symbolic machine imports the raw definitions for
bootstrap and the checked interface for the record type. Each store declares
its layout under `ROW_PURE`. A checked layout gives no typing guarantee for
a helper imported only in raw mode.

The order of facts matters. `env_lookup_tagged` returns the newest entry for
a key. `env_has_pair` can find an older exact signature for that same key.
Keeping only the latest signature would invalidate proofs that use both.

`SoundStore` in the Lean and Rocq Store modules specifies initialization,
the contradiction flag and which views a write updates. `StoreSat` in Model
requires the stored facts to hold under the current valuation and semantic
index. A contradictory branch has no satisfying valuation. The
`store_partition` theorem lets two groups of tags cover the log while
sharing that invariant.

For the same history of correctly routed writes, `store_observations` in
Proofs establishes agreement on the flag, tagged lookup, exact membership,
head and deep substitution, and memo lookup with a common equality context.
Cross-checker soundness transfer now goes through `TransferCore` / `Transfer` /
`MinTransfer` (`CertifiedTransfer`) and the in-Disp VDC refinement witnesses.

=== When a hypothesis permits inspection

- `Any` accepts every value without running `triage`. Values typed
  only by `Any`, a universe, a function type or an abstract parameter gain
  no general right to inspect the underlying tree. A W hypothesis permits
  the specific decomposition checked by `WOp.Unpack`.
- `Tree` is a recursive `triage` predicate using `and_call` (`core/eff.disp`),
  separating inspectable first-order trees from `Any`. In `m_step_env`, concrete
  boxed literals `v_is_conc(x)` satisfy `Tree` in $O(1)$ steps (sound because
  every finite tree satisfies `Tree`).
- `PureOp.StepHyp(u, P, steps)` refines a hypothesis `P(u)` by inverting
  `and_then` sequences, 3-way `triage` stalls on `u` or its structural
  descendants (stepping `m_step_core_go` and pruning `false` arms immediately),
  and 2-way `FRes` (`decode_branch_fn`) branches whose operands contain only
  concrete values and descendants of `u`. `Ops.invert_base` also learns positive
  and negated equalities from `[FRes(sf)]` equality branches.
- `PureOp.SplitValid(steps)` operates only on `Goal.Valid(lvl, root, m)` and
  restricts `triage`, `VEq1`, and symbolic-result splits to descendants of the
  fresh formation subject `root`. `UnivOp.Check` and `Ops.ind_valid` assume
  `Tree` on `root` so recursive decidable predicates can be applied to it
  without exposing outer binders.
- `TreeRecOp.Check` checks `Ops.triage_domain`, requiring the domain predicate
  to pause on `triage` applied to its fresh argument.
- Untyped structural splitting (`IntensionalOp.Split`) and untyped equality
  case analysis (`IntensionalOp.SplitEq`) live behind `Cap.Intensional`
  (`ROW_INTENSIONAL`, `H_INTENSIONAL`). Standard rows (`ROW_PURE` through
  `ROW_HYBRID`) omit `Cap.Intensional`, and `check_cert`'s `row_subset`
  prevents non-intensional modules from importing intensional certificates.
- For ordinary decidable equality without `Cap.Intensional`, user space
  (`lib/prover/auto.disp`, re-exported by `lib/surface_core.disp`) defines
  `EqBool` and `DecEq`. `tree_eq` itself proves `DecEq` on data types (`Bool`
  in `ROW_BASE`; `Nat`, `Tree`, `List(Nat)`, etc. in `ROW_IND`/`ROW_FULL`),
  keeping $O(1)$ native `==` without hardcoding `EqBool`/`DecEq` or equality
  decision rules in the kernel (beyond `decides`'s fast checks for built-in
  predicates and `m_step_env`'s concrete `Tree` fast-path).

The soundness theorems in `Spec.lean` and `Spec.v` concern realizability over
untyped trees and make no claim of relational parametricity.

Both recursive calls of `resolve_head` are on the older substitution tail.
Substitution, scope checks, subterm checks and comparisons recurse directly on
the boxed tree. Concrete subtrees need no intermediate copy. A machine step only needs
head resolution. Equality insertion normalizes both sides before storing a
substitution. Splits use fresh atoms. This lets `deep_resolve` fold the list
once without recursively normalizing each stored replacement.

== The symbolic machine in `core/sym_machine.disp`

`Mach.MRun(f, x, stack)` evaluates an application. It finishes at `MDone(v)` or
pauses at `MStuck(f, x, stack)` when a decision depends on a symbolic value.
`Ops.step_hyp` can refine a paused Boolean branch using `decode_branch_fn`.

`Goal.Eff` requires a successful computation. `Goal.Valid(lvl, root, m)` checks
that a predicate forms a type at universe level `lvl` for fresh subject `root`.
For example, a Boolean predicate may return false and still be a valid type. Both
modes carry one machine. To check a function body at `x`, the machine
evaluates the function first, with `MFrame.FFam` holding the family and
`x`. When the value arrives, the machine calls the family at `x` and
saves the value in `MFrame.FTo`. It then applies the resulting type to
that value.

This order implements `ForallSem` in `core/lean/Spec.lean` and `core/rocq/Spec.v`.
For each semantic member of the domain, the function must return a value
in the corresponding result type. Choosing `Any` as the result still requires
a value. The S rule also has a lazy case. When its left application returns
a K-shaped constant function, `MFrame.FS` delivers the constant without
evaluating the right application. A compiler must preserve which
computations are demanded.

`StepGoal` may advance through these frames up to the first application with
an empty stack. It stops there so an extension can check the original type
before any reduction might expose a different constructor.

= Proof replay and recursion

`core/eff.disp` defines free-monad proof trees. The structural interpreter
`eff_engine(handler, branch, req)` in `core/kernel.disp` requires an operation
for every unpruned goal. Its frame carries the context, goal, operation and
continuation. All premises live in the continuation `k`, either directly or in
a right-associated tuple. Recursive checks descend through strict subtrees
of the current proof branch. A bare `eff_pure` cannot serve as a proof,
although a type can return `eff_pure(true)` successfully.

Three bounds play different roles. Search has a depth and work budget.
Replay follows the finite proof tree, and individual rules bound symbolic
evaluation locally. A rule that exhausts its allowance without establishing
the required evidence fails. The metatheory uses tree height to justify
induction over replay. There is no global replay fuel argument. This
reasoning applies to the pinned rules. Arbitrary programs and user-supplied
handlers can diverge.

== Composable effect handlers (`ProofOp`)

The checker combines eight independent effect signatures in the `ProofOp`
union. `dispatch_row` always admits the pure family and checks the
corresponding capability for each of the other seven families.

#figure(
  table(
    columns: 3,
    stroke: 0.4pt + gray,
    align: left,
    inset: 6pt,
    [*Handler*], [*Operations (`ProofOp`)*], [*Rules Verified*],
    [`PureOp`], [`Check`, `AndThen`, `StepHyp`, `SplitValid`, `Cut`, `StepGoal`], [Predicates, sequencing, hypothesis refinement (`triage` / `FRes`), `Goal.Valid` splitting, closed cuts and operand evaluation],
    [`PiOp`], [`Check`, `App`], [Dependent function introduction and formation, application using an exact `LPi` signature],
    [`UnivOp`], [`Check`, `Transfer`], [Cumulative universes and type formation. Transfer reuses an assumption `v : T` given a bound or a proof that `T : Universe(lvl)`.],
    [`IndOp`], [`Check`, `App`, `MemoEval`], [Structural induction, strict-subterm recursion and evaluation of a shared call],
    [`WOp`], [`Check`, `Unpack`], [W formation, `sup` introduction and unpacking into a shape and an ordinary child function],
    [`TreeRecOp`], [`Check`], [Tree induction on `triage`-pausing domains with delayed child calls guarded by domain evidence],
    [`WRecOp`], [`Check`], [W elimination via one dependent step function],
    [`IntensionalOp`], [`Split`, `SplitEq`], [Untyped 3-way structural splitting and untyped 2-way equality case analysis (opt-in via `Cap.Intensional`)],
  ),
  caption: [The core proof operations. `Cap.W` covers data, `Cap.WRec` enables the W eliminator, and `Cap.Intensional` gates untyped intensional case splits.],
)

Both profiles start from `ROW_BASE` with functions and universes.
`ROW_DATA` adds W formation, constructors and unpacking. For direct
recursion, `ROW_IND` extends the base with induction and `ROW_FULL` adds W.
For folds, `ROW_ELIM` extends `ROW_DATA` with both recursors. A client
using only W data can choose `ROW_DATA` and remain importable by either
profile. `ROW_HYBRID` combines both profiles. `ROW_INTENSIONAL` also permits
untyped inspection. `ROW_FIX` aliases the default `ROW_FULL`.

A tree fold checks its actual application at each of the three shapes of the
input. An induction hypothesis for child `x` accepts an argument of type
`Sigma(A, {y} => Eq(y, x))`. For instance, list recursion can use the result
on the tail after establishing its membership in the list type. The W fold
checks its step by introducing the shape, the child function and a function
mapping each position to the result on that child. Neither fold creates
recursion guards or records descent facts.

The W fold `w_rec(step)` uses one dependent step function.
The step receives the shape, the child function and the results on
children indexed by position. `WRecOp.Check` requires the actual domain
to equal the reconstructed `W(A, B)`. For a wrapper that emits the same
request, search can instead introduce the function with `PiOp.Check`
and expose the shape and child function with `WOp.Unpack`.

For example, the addition fold in `lib/prover/recursor_cases.disp` returns
the second operand on a leaf. A natural cannot be a stem. In the fork arm
the proof refines the parent first, learns that the right child is a natural
and supplies that child with a reflexivity witness to the delayed call.
It can leave the other child unevaluated. The tests in
`lib/prover/recursors.test.disp` exercise nested folds, including Ackermann.
`lib/search/refine.test.disp` uses pointwise equality to select a directly
recursive implementation of the same addition.

== Structural and lexicographic induction <sec:termination>

`IndOp.Check` introduces a fresh argument `u : A` and records the current
function, signature and argument in `LRec`. The body checks the actual
application. `IndOp.App` permits a recursive call only on a strict subterm
of the original argument after resolution. A symbolic variable has no
visible children.

For lexicographic recursion, `IndOp.MemoEval` evaluates a partially
applied function and names the result. A nested `IndOp.Check` then
establishes a fresh induction hypothesis on the next argument. Each
hypothesis still requires a strict decrease in its own argument.

= Checked imports and rewrites

== What the kernel accepts

A `Cert` contains a capability row, a list of dependency certificates,
a type, a value and a proof. The same format represents a single statement
or a product of statements. The kernel sees no file paths, binding names
or declaration indices.

`check_cert` starts `cert_walk` in its closed state. It checks the row
against `ROW_INTENSIONAL` and begins with an empty environment. For each
dependency, it checks that the dependency's row is a subset of the current
row and recursively verifies the dependency in its own closed state.
Only then may `Ty.assume_verified` introduce the verified claim. The
dependency's private environment stays local. Finally, `eff_engine` checks
the proposed proof with the handler selected by `dispatch_row`.

The walk itself is `cert_walk_th`, which leaves four questions to a theory:
whether a mode is allowed, whether one mode may import another, whether a
claim checks, and how a checked import extends the environment. `core_theory`
gives the answers above. `power_theory` (`core/power_kernels.disp`) adds the
tier modes, and `check_power_cert` is the same walk with those answers.

#invariant("Shared imports")[
  Suppose two modules import the same lemma. Its closed check takes the
  same certificate on both paths, even if the callers have different
  assumptions. Each caller still checks its own row restriction. A memo
  hit can reuse the verdict. Evicting the entry causes the same check to
  run again.
]

The `import_policy` theorem in `core/lean/Proofs.lean` and `core/rocq/Proofs.v`
propagates a capability restriction through every reachable dependency.
For example, `elim_import` keeps the entire dependency tree of an accepted
`ROW_ELIM` certificate within the fold profile. The dispatcher rejects the
three `IndOp` rules there. A proof using ordinary function introduction
still needs `Cap.Pi` even when a different rule could establish the goal.

== How the native loader constructs certificates

The frontend in `lib/frontend/module.disp` records reads per declaration.
The loader in `lib/frontend/loader.disp` owns the claims, dependencies and
allowed row. It checks the configured checker roots and capability row
before using a proof generator. The standard surface sets both roots to
`check_cert` and selects `ROW_FULL`.

1. Process the batch in declaration order. Resolve pending references to
   earlier declarations against their verified certificates. Imported
   references already carry certificates. Raw imports contribute no facts.
2. Build one certificate for each claim. Include the required reads and
   combine their rows with the capabilities of the proof. This union must
   fit the configured row. An individual certificate can therefore require
   fewer capabilities than the module that produced it.
3. Look for exact function signatures used by `PiOp.App`. If additional
   premises are needed, the loader may try compatible imports and earlier
   certificates and shrink that set. These probes guide selection. The
   resulting certificate must pass `check_cert` with its actual dependencies.
4. Check the imported edges and require the claims and proofs to end
   together. Only a successful batch can replace pending references with
   verified certificates through `cli_seal_batch`. Diagnostics can keep
   checking later entries using the successful prefix after an error.

`PiOp.App` names the domain and family of a particular `LPi` assumption.
The kernel checks that whole signature for the resolved function. Two
typings of the same runtime tree can coexist. Search may try a different
signature when the argument or continuation fails. A cut proves its premise
in the current context. For a closed ascription, search resets the case-split
depth while retaining the remaining work budget and earlier facts.

== Which claims a read carries

The frontend tracks the owner of each certificate alongside its value.
Equal runtime values can come from different declarations. A fresh binding
gains no premises merely by matching a tree. The frontend can follow aliases
through local bindings, inline lambdas, pipes and annotations. An opaque
call retains its reads for checking without inheriting its arguments'
field certificates.

Exported records preserve field references across opens, qualified access
and re-exports. The first occurrence of a name wins at every level. A
whole-record read uses all its fields. A projection selects the named field
when no method, accessor, hook or function takes precedence. Defaults for
`given` parameters can use pending proofs in the same batch. An explicit
fill carries only verified field references into the child and its cache key.

== Packed proofs and guards

`pack_claims` in `lib/prover/auto.disp` builds a right-nested product ending
in `Unit` for callers that check several obligations together. Each
`PureOp.AndThen` makes the first claim available while checking the rest.
On import, `Ty.assume_verified` projects the right spine of constant-family
products. A mismatched number of claims and proofs fails before replay.

The typed function guards in `lib/guards.disp` check earlier local obligations,
the original and proposed functions at the guard's type, and the required
relation in one such product. A carried proof must match the reconstructed
obligations and pass replay. A separate certificate for the new binding
must check on its own before being attached to that value.

The guard uses the row in scope when the replacement is proposed. Later
settings cannot authorize it retroactively. A module with no settings uses
`ROW_PURE`. A standalone request that omits the settings field retains the
legacy `ROW_FULL` default. A local `let` remains private. A `test` compares
results and supplies no proof of a general claim.

= Optional proof extensions

The module `core/power_kernels.disp` imports `core/kernel.disp` and uses
`dispatch_tier` to select rules up to the requested tier. Strength labels
name reference theories from the literature. Lean and Rocq check strict
separation of accepted judgments and the soundness statements below.
These results leave equivalence in consistency strength open.

- *Tiers 1–4 (unconditionally sound in Lean 4 and Rocq 9):*
  `H_SUPER` (Palmgren predicative super-universe, $> Gamma_0$),
  `H_MAHLO` (Setzer predicative Mahlo universe, KPM),
  `H_PI3` (Rathjen $Pi_3$-reflecting universe), and
  `H_IMPRED` (impredicative `IProp`). For an `IProp` domain, the `IPropSem.pi`
  premise ranges over `SmallType` codes, a restriction on the model.
- *Tiers 5–10 (sound relative to explicit classical / large-cardinal assumptions):*
  `H_CLASSICAL` (`SetUniv` and excluded middle, assuming `OmegaInaccModel`),
  `H_TG` (Tarski–Grothendieck universes),
  `H_LC_MAHLO` (ZFC + Mahlo),
  `H_MEAS` (ZFC + Measurable),
  `H_WOODIN` (ZFC + Woodin), and
  `H_VOPENKA` (ZFC + Vopěnka's Principle).

The `ExtTyOp` encoding in `ext_ty` wraps each extension tag in a stem.
This keeps extension requests distinct from the natural-number tags of
`TyOp`. `ext_decode` checks that reconstructing the observed
constructor yields the original type. `ext_rank` then validates its payload
before a universe rule can use it. The extension environment uses stem-tagged
entries. Structural steps such as `StepHyp`, `SplitValid` or `StepGoal` keep the extension
facts and pass their subgoals back to the same tier. For a core fallback,
`dispatch_tier` reconstructs the operation and its continuation and invokes
`eff_engine` with `H_FULL`. The core row dispatcher has no extension tags.
Raising a module's row cannot turn a tier-specific witness into a core proof.

= Surface Syntax, Theories & Libraries

Disp decouples surface syntax from the kernel through `lib/surface_core.disp` (re-exported
by `lib/surface.disp`):
- *Untrusted proof synthesis:* `lib/prover/auto.disp` (`auto_cert_module_imports`, `auto_cert_module_row`, `synth_goal`)
  searches for `ProofOp` certificates, and `lib/prover/tactics.disp` provides
  manual proof combinators (`reify_eff`, `ind_app`, `memo_eval`).
- *Observational equality, erased quantification & presheaf libraries:* `lib/surface_core.disp`
  defines `Equiv`, `ErasedForall`/`ErasedPi`, and type-directed `Path`. It recognizes
  constructor trees directly, giving pointwise paths on `Pi`, componentwise paths on
  `Sigma` and `Equiv` on `Universe` with a natural level. Other types use `Eq`.
  Classification never applies a candidate type to a test value.
  `lib/hott/presheaf.disp`, `lib/hott/per.disp`, and
  `lib/presheaf/{trees,setoid,enriched,sierpinski,metric,kripke,linear,sep,cubical,cubical_kan,kan_core,cart_ua,glue_core,cubical_s1}.disp`
  build guarded recursion (Löb induction), setoids, partial PERs, enriched presheaves,
  non-interference, 1-Lipschitz causal transducers, linear/separation logic, and De Morgan
  (`cubical_kan`) and Cartesian (`kan_core`/`cart_ua`) cubical `Kan` operations directly on
  top of `core/kernel.disp`.
- *Toy logics:* `lib/logics/{stlc,cubical,linear}.disp` and `lib/prover/{bidir,refinement}.disp` demonstrate embedded logics and elaboration passes.
- *Laws about functions:* `lib/meta/keeps.disp` states extra properties, such as "the public output does not depend on
  the secret input", as ordinary theorems about an unchanged function. `Keeps(A, B, R, S, f)` says that `f` sends
  `R`-related inputs to `S`-related outputs. The declaration form `f : A -> B keeps R => S := v` states the law and
  asks `lib/prover/keeps_auto.disp` to propose a proof. That proposal is untrusted: the kernel checks it like any
  other proof, and the module is rejected if it fails. Nothing here restricts code that states no law.
- *Declaration guards, VDC proof combinators & verified `.opt.disp` rewrites:* `lib/guards.disp`
  provides relation-generic rewrite guards (`rel_guard`, `fn_equiv_guard`, `path_guard`, `iso_guard`),
  and `lib/virtual_double/` supplies reusable relational simulation cells (`RelCell`, `RelPaste`,
  `ObserveCell`, `ScanCell`, `HashMap`, `MemoCell`, `ReprCell`, `DedupCell`).
  Verified overlays (`lib/nat.opt.disp`, `lib/list.opt.disp`, `lib/meta/growth.opt.disp`,
  `lib/frontend/*.opt.disp`) and whole-library refinements (`lib/search/refine.disp`,
  `lib/wasm/proofs.disp`) swap fast implementations in place once `check_cert` accepts
  the rewrite and its dependencies.

= Soundness in Lean 4 and Rocq 9

== Scope of the theorems

`check_eff_sound` covers a single claim under a handler produced by the
row dispatcher. `check_cert_sound` covers the pinned closed checker.
Both conclude `SemInhabits`. `Realizability.lean` and `Realizability.v`
(`ReflectivePCA`, `Formed`, `Realizes`, `exact_iff`, `RealizabilitySpec`)
separate type formation from membership so vacuous interpretations are
explicitly ruled out.

`cert_walk_th_sound` proves the walk sound for any `TheoryModel`: an
environment invariant and a meaning for accepted claims that the theory's
answers preserve. `cert_walk_th_policy` proves that a property of modes
passes along every import path if each single import preserves it.
`cert_walk_ok` and `import_policy` are the core instances. The tier
certificates use the same two theorems (`power_cert_sound_uncond`,
`power_cert_sound_rel`, `power_import_policy`). `check_cert_entries_sound`
then gives semantic membership for each claim of a correctly packed product.
`TransferCore` / `Transfer` / `MinTransfer` prove `CertifiedChecker`,
`certified_transfer`, and transitive `certified_chain`, while `Witness` /
`MinWitness` independently verify 2-hop `EvalsTo` acceptance witness chains
so untrusted faster Layer 2 checkers can be certified inside Disp without
expanding the Lean 4 or Rocq 9 proof base (see `CATEGORICAL_SOUNDNESS_PLAN.md`).

The theorems concern the exported trees under Tree Calculus evaluation.
The frontend's mapping from source to claims, native compiler, evaluator,
arena, cache and hardware are outside this proof. A caller must establish
that the checked type and value correspond to the intended claim.
Native lowering and binary-extraction proofs live separately in `lib/x86/`,
`lib/wasm/`, `lib/gpu/`, and `lib/wire/` (see `CONTINUOUS_RSI.md`).

== Reproducing the checks

1. *Core soundness (`./core/verify.sh --strict`):*
   - *Export and runtime.* `./core/verify.sh --export` checks `core/kernel.lock.json`
     and generates the Lean and Rocq trees and lifts. `./core/verify.sh --test`
     runs the kernel and both store suites.
   - In `core/lean/Proofs.lean`, `DispCore.bProofs` establishes `BSpec`.
     The corresponding Rocq module `BProofs` in `core/rocq/Proofs.v`
     implements `B_SPEC`. Both include soundness, consistency checks,
     universe stratification and monotonicity under adding capabilities.
   - Both builds also audit `check_cert_entries_sound`, `reject_rogue_univ`,
     `reject_curry_type` and `reject_curry_inhabitant`. The strict scripts
     inspect Lean's axiom reports and Rocq's global assumptions.
2. *Minimal reference kernel & standalone C checkers (`./core/verify_min.sh --strict`, `python core/chk/test.py`):*
   - *Minimal Layer 1 kernel:* `core/min_kernel.disp` (~770 LOC + ~70 LOC `core/primitives.disp`,
     pinned in `core/min_kernel.lock.json` via `core/export.py --min`) drops bucket specialization
     and eliminable ops (`PureOp.StepGoal`, `IndOp.MemoEval`) to shrink the audited Layer 1 TCB
     by 39%. `core/lean/Min*.lean` and `core/rocq/Min*.v` prove `BSpec`, `RealizabilitySpec`,
     `MinTransfer`, and a 2-hop `MinWitness` chain with zero `sorry`/`Admitted`.
   - *Standalone C11 checkers:* `core/chk/ref_eval.c` (~70 LOC, runs the locked `min_kernel`
     `check_cert` tree) and `core/chk/disp_chk.c` (~950 LOC, directly implements the 17 rules in C)
     re-check `.dcert` certificates with zero Disp tools (`core/chk/README.md`; verified by
     `python core/chk/test.py`).
3. *Extension soundness (`./core/verify_ext.sh --strict`):*
   - *Export and runtime.* `./core/verify_ext.sh --export` checks `core/power_kernels.lock.json`.
     `./core/verify_ext.sh --test` runs `core/power_kernels.test.disp` across all 10 tiers.
   - *Lean 4 (`core/lean/{ExtTree,ExtLift,ExtSpec,ExtProofs}.lean`) & Rocq 9
     (`core/rocq/{ExtTree,ExtLift,ExtSpec,ExtProofs}.v`):* prove unconditional soundness
     (`extUncondProofs`, Tiers 1–4), strict tier monotonicity and strict separation across
     all 10 tiers (`H_FULL ⊊ H_SUPER ⊊ ... ⊊ H_VOPENKA`), and relative soundness
     (`extRelProofs`, Tiers 5–10) — zero `sorry`/`Admitted`, `[propext, Quot.sound]` only in
     Lean 4 and 23/23 `Closed under the global context` in Rocq 9.
4. *Compiled trees.* `lib/tools/core_trees.disp` exports shared definitions.
   `core/export.py` reconstructs and hashes the trees (core, `--min`, `--ext`), checks the
   committed locks and generates the proof inputs. `scripts/verify-proofs.sh` runs core and
   extension strict checks; run `./core/verify_min.sh --strict` and `python core/chk/test.py`
   for minimal-kernel and C-checker verification.

== Regression coverage and cost

- `core/kernel.test.disp` covers divergence under `Any`, evaluation order,
  scope, recursion, alternate signatures, universe levels and row escalation.
  `core/store.test.disp` and `core/store_flat.test.disp` check store updates,
  aliasing and replay. `core/power_kernels.test.disp` exercises the extension
  boundary.
- `lib/frontend/loader.test.disp` checks root provenance, per-claim rows
  and private premises. `scripts/test-native-cli.py` exercises a shared
  import diamond, guarded rewrites and cache reclamation. Use checked
  imports when testing annotations. Raw evaluation alone skips them.
- The loader passes the certificate through `checkpoint_cert` before
  replay so collection can release search temporaries. The native runtime
  in `lib/x86/elf64.disp` keeps weak cache entries only while their dynamic
  handles survive collection. The bootstrap tests in `boot/disp-boot/src/lib.rs`
  check reuse of a shared dependency before and after eviction.
- To compare recursion and store-refinement profiles, the bootstrap tests
  `recursor_profiles` and `refinement_profiles` start with fresh memoization
  per case, record search work and packed proof size, and check replay.
  `bench/recursors.disp` measures execution of the programs themselves. For
  cold import costs, `scripts/bench-kernel.py` reports CPU time, elapsed time
  and peak memory in fresh processes. Keep the compiler and library on the
  same store specialization.
