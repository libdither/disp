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
  A small, machine-checked dependent type kernel over Disp's binary-tree calculus:
  an algebraic-effect proof-tree checker (`core/kernel.disp`), an untrusted proof
  synthesizer (`lib/theories/auto.disp`), and a separate 10-tier proof-power hierarchy
  (`core/power_kernels.disp`), directly verified in Lean 4 and Rocq 9 on the compiled trees.
]
#v(1em)

#note[
  *Status.* Specification of Disp's verified algebraic-effect kernel across
  #raw("core/primitives.disp"), #raw("core/eff.disp"), #raw("core/sym_machine.disp")
  and #raw("core/kernel.disp"). The store is selected at elaboration from
  #raw("core/store_buckets.disp") or #raw("core/store_flat.disp").
  The optional extension checker lives in #raw("core/power_kernels.disp").
  Untrusted proof synthesis and user-facing
  tactics live in #raw("lib/theories/{auto,tactics,bidir,cubical,linear,refinement,stlc}.disp");
  surface wiring (`check_cert`, `:` hooks, declaration guards, `Path`/`Equiv`) lives in
  #raw("lib/surface_core.disp") and #raw("lib/surface.disp"). Higher-level libraries (presheaf
  toposes, cubical Kan coercion, contextual worlds, and verified `.opt.disp` rewrites) live
  in #raw("lib/presheaf/"), #raw("lib/worlds/"), #raw("lib/guards.disp"), and #raw("lib/search/").
  Every compiled tree of #raw("core/kernel.disp") and #raw("core/power_kernels.disp") is
  exported to Lean 4 (#raw("core/lean/")) and Rocq 9 (#raw("core/rocq/")), pinned in
  #raw("core/kernel.lock.json") and #raw("core/power_kernels.lock.json"), and audited with zero
  #raw("sorry")/#raw("Admitted") and zero extra axioms via #raw("./core/verify.sh --strict")
  and #raw("./core/verify_ext.sh --strict").
]

= Overview & Design Principles

Disp programs are pure binary trees evaluated by Barry Jay's deterministic, Turing-complete
tree calculus (`core/primitives.disp`, `lib/machine.disp`). The kernel separates *proof
verification* (tiny, trusted, machine-checked) from *proof search* (arbitrarily clever,
untrusted):

1. *Types as callable predicates.* The checker runs `T(v)`. Ordinary predicates
   such as `Nat` return a Boolean. `Eq` compares trees and `Sigma` sequences two
   checks with `and_then`. Applying `Pi`, `Universe` or `W` emits a `TyOp` request.
   The requests are `TyOp.Forall`, `TyOp.InUniv` and `TyOp.InW`, with tags
   0, 1 and 2 respectively. A handler verifies the premises before resuming.
2. *Untrusted search, tiny trusted checker (LCF split).* Surface `:` annotations invoke the
   untrusted synthesizer `auto_cert_imports` (`lib/theories/auto.disp`), which emits
   first-order `ProofOp` proof trees (`Eff` trees). The native loader
   (`lib/frontend/loader.disp`) owns declarations and selects the import edges
   from resolved reads. It checks the provenance of the roots and handlers,
   then calls the pinned `check_cert` with generated or explicit proofs.
   A faulty synthesizer can fail to find a proof but cannot authorize a false claim.
3. *Algebraic-effect handler stack.* Proof checking is an open-recursive engine
   `eff_engine(handler, branch, req)` (`core/kernel.disp`) dispatching seven operation
   families over a flat union `ProofOp`. Capability rows select the available handlers.
   Stacking extension handlers (`core/power_kernels.disp`) extends proof power without touching
   `core/kernel.disp`.
4. *Boxed symbolic values.* The machine wraps concrete trees in stems and
   uses tagged forks for symbolic data. A concrete program cannot construct
   a symbolic variable by returning a tree with a matching tag.
5. *Direct compiled-tree soundness.* Lean 4 (`core/lean/`) and Rocq 9 (`core/rocq/`) prove
   soundness directly against the *actual* compiled binary trees of `core/kernel.disp` and
   `core/power_kernels.disp`. The Disp exporter (`lib/tools/core_trees.disp`) writes the
   definition trees. The proof build checks their hashes against the committed locks.

= Substrate, `Val`, and Symbolic Machine (`core/sym_machine.disp`)

All Disp values are built from the leaf `t`, stems `t(x)`, and forks `t(x, y)` (`pair(x, y)`).
`core/primitives.disp` defines the minimal substrate (booleans, pairs, `triage`, `select`,
`cond`, `wait`, `fix`, `Nat`, `tree_eq`, `nat_lt`). The `List` predicate is defined in
`lib/surface_core.disp`.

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
structural facts. The default store gives each view its own list. The flat
store aliases them to one log. Lean and Rocq check the same proofs for both.
Each view filters by tag. The symbolic machine owns `LSubst`,
`LMemo`, `LPred`, `LEq` and `LNeq`. The kernel records function signatures
(`LPi`), universe bounds (`LUniv`), recursive calls (`LRec`), W data (`LW`),
type assumptions (`LTyped`) and formation hypotheses (`LValid`).
The `pruned` flag closes a contradictory branch. When checking the second
field of a pair, the checker can use facts established by the first field.

`ENV_OPAQUE` restricts case analysis on function, universe and abstract
binders, including those introduced by extension requests. For a fresh
binder the checker follows both calls of a recognized `and_then` sequence
with 64 steps per inspection and up to eight nested sequences. It unfolds
fixed points during this inspection. Reaching the step limit while still
running or encountering another sequence at the nesting limit protects
the binder. A traversal may still inspect a data constructor whose type
captures an abstract index. A predicate with an opaque parameter that
stalls with pending frames protects the binder unless the checker
recognizes a `Sigma` constructor.

A structural split scans typed assumptions with a 512-step budget per
scan and follows up to eight further sequence tails. The checker accepts
outer frames around a sequence only when they return a fresh symbol
unchanged. If a delayed second field still has work pending, the checker
stores its thunk with the payload symbol. An attempt to inspect that
symbol replays the thunk in the refined environment, allowing up to 2048
steps to reach its first tail call and 128 more to inspect the predicate.
A tail call of a known `Sigma` on the payload allows a split so the checker
can learn facts about its fields. Otherwise a pending frame, an abstract
predicate, an unresolved result, a type request or exhausted fuel keeps
the payload opaque. A concrete predicate blocked at its final call allows
inspection.
For a known W value, `WOp.Unpack` exposes the label and protects the
child function even when its position family cannot yet be evaluated.

A structural split can reveal a package's outer constructor while keeping
its abstract fields protected. Before `SplitEq` compares whole values,
`Ops.input_env` protects an unsplit binder whose type depends on an
opaque symbol. Even a closed package type can hide an abstract payload.
The checker probes symbolic stems and forks, follows payload calls and
explores constructor and tag branches, including forks with fresh children.
It revisits affected typed facts after equality substitution and
`ProofOp.W_Unpack`. These bounded probes cannot classify arbitrary
recursive predicates; internal sequence callers scan with `sequence_at`
before invoking `Ops.invert`. Two-way hypothesis refinement applies the same protection to both
sides of a paused call. An established equation can still be inverted.

For an effect goal the checker first evaluates the value and its type
family. On a successful predicate check, `Ops.close` uses `ignores_opaque`
to replace each protected symbol in the value with a fresh one, one at
a time. If any replacement still succeeds, the proof fails. For a
sequence, `keeps_opaque` requires each protected symbol to occur in the
first predicate, its argument or the delayed second check. For a type
request, `Ops.on_op` requires it to survive in the tag, parameters, value
or continuation. A constant request that discards the argument fails.
The same rules apply to arguments of verified calls.

When a call takes an opaque argument, `Ops.call_env` probes the return
type with a fresh symbol, a stem with a fresh child and a fork with two
fresh children. It also tries a fork with either child fixed to a leaf.
For two checks on the same value, including `Refine(A, P)`, both must
leave it unrestricted for `exposes_input` to report exposure. For
distinct components, either can expose an input. The checker follows
both outcomes of tag comparisons and Boolean branches to their payload
predicates, avoiding a recursive tail of the same type. If a probe finds
an unrestricted result or runs out of fuel, the checker protects the result.

`ENV_OPAQUE` is a bounded operational restriction on proofs. These probes
cannot decide relational parametricity for arbitrary untyped predicates.
The soundness theorems in `Spec.lean` and `Spec.v` concern realizability
over untyped trees. They make no claim of relational parametricity.

Both recursive calls of `resolve_head` are on the older substitution tail.
Substitution, scope checks, subterm checks and comparisons recurse directly on
the boxed tree. Concrete subtrees need no intermediate copy. A machine step only needs
head resolution. Equality insertion normalizes both sides before storing a
substitution. Splits use fresh atoms. This lets `deep_resolve` fold the list
once without recursively normalizing each stored replacement.

== Symbolic Machine (`Mach` & `MFrame`)

`Mach.MRun(f, x, stack)` evaluates an application. It finishes at `MDone(v)` or
pauses at `MStuck(f, x, stack)` when a decision depends on a symbolic value.
`Ops.step_hyp` can refine a paused Boolean branch using `decode_branch_fn`.

`Goal.Eff` requires a successful computation. `Goal.Valid` checks that
a predicate forms a type at the specified universe level. For example,
a Boolean predicate may return false and still be a valid type. Both
modes carry one machine. To check a function body at `x`, the machine
evaluates the function first, with `MFrame.FFam` holding the family and
`x`. When the value arrives, the machine calls the family at `x` and
saves the value in `MFrame.FTo`. It then applies the resulting type to
that value. Even a constant result type requires the body to terminate.

`StepGoal` may advance through these frames up to the first application with
an empty stack. It stops there so an extension can check the original type
before any reduction might expose a different constructor.

= Algebraic-Effect Kernel (`core/eff.disp` & `core/kernel.disp`)

`core/eff.disp` defines free-monad proof trees. The structural interpreter
`eff_engine(handler, branch, req)` in `core/kernel.disp` requires an operation
for every unpruned goal. Its frame carries the context, goal, operation and
continuation. All premises live in the continuation `k`, either directly or in
a right-associated tuple. Recursive checks descend through strict subtrees
of `k`. Each operation supplies its own machine step bound. The search
budget only bounds the untrusted synthesizer.

== Composable effect handlers (`ProofOp`)

The checker combines seven independent effect signatures in the `ProofOp`
union. `dispatch_row` checks the selected capability before invoking each rule.

#figure(
  table(
    columns: 3,
    stroke: 0.4pt + gray,
    align: left,
    inset: 6pt,
    [*Handler*], [*Operations (`ProofOp`)*], [*Rules Verified*],
    [`PureOp`], [`Check`, `AndThen`, `StepGoal`, `Split`, `SplitEq`, `StepHyp`, `Cut`], [Predicates, sequencing, operand evaluation, branching, hypothesis refinement and closed cuts],
    [`PiOp`], [`Check`, `App`], [Dependent function introduction and formation, application using an exact `LPi` signature],
    [`UnivOp`], [`Check`, `Transfer`], [Cumulative universes and type formation. Transfer reuses an assumption `v : T` given a bound or a proof that `T : Universe(lvl)`.],
    [`IndOp`], [`Check`, `App`, `MemoEval`], [Structural induction, strict-subterm recursion and evaluation of a shared call],
    [`WOp`], [`Check`, `Unpack`], [W formation, `sup` introduction and unpacking into a shape and an ordinary child function],
    [`TreeRecOp`], [`Check`], [Tree induction with delayed child calls guarded by domain evidence],
    [`WRecOp`], [`Check`], [W elimination via one dependent step function],
  ),
  caption: [The core proof operations. `Cap.W` covers data and `Cap.WRec` enables the W eliminator.],
)

The direct profile follows `H_PURE ⊆ H_BASE ⊆ H_IND ⊆ H_FULL`.
The fold profile follows `H_BASE ⊆ H_DATA ⊆ H_ELIM`.
`H_DATA` adds W formation, constructors and variables. Both profiles include
it, and both embed into `H_HYBRID`. The default `H_FIX` aliases `H_FULL`.

A tree fold checks its actual application at each of the three shapes of the
input. An induction hypothesis for child `x` accepts an argument of type
`Sigma(A, {y} => Eq(y, x))`. For instance, list recursion can use the result
on the tail after establishing its membership in the list type. The W fold
checks its step by introducing the shape, the child function and a function
mapping each position to the result on that child. Neither fold creates
recursion guards or records descent facts.

The stateless fold `w_rec(step)` replaces the stateful `WOp.App` rule.
The step receives the shape, the child function and the results on
children indexed by position. `WRecOp.Check` requires the actual domain
to equal the reconstructed `W(A, B)`. For a wrapper that emits the same
request, search can instead introduce the function with `PiOp.Check`
and expose the shape and child function with `WOp.Unpack`.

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

== Checked module dependencies

`Cert` contains a capability row, a list of dependency certificates, a type,
a value and a proof. `check_cert` runs `cert_walk` in its closed state.
It checks the row against `ROW_HYBRID` and visits the dependencies with
the importing row and an initially empty environment. Each dependency
must have a subset of the importing row. The checker recursively verifies
it in the closed state before adding its claim with `Ty.assume_verified`.
Two importers can reuse the same memoized verdict. Eviction causes replay.

The loader packs declarations in order into a single nested product.
Pair introduction makes each first component available while checking the
rest. On import, the checker projects the right spine of constant-family
products. Raw imports supply no facts. The frontend tracks each checked
signature by its zero-based position in the source certificate. Local
checks and givens occupy positions in the same product. Aliases and
re-exports retain the source certificate and positions, even when two
proofs establish the same type and value. For a field read the loader
looks up the named import and its field certificates. Equal runtime
records can come from different imports. A fresh binding inherits no
certificates just because its value matches. A new binding supersedes
signatures under the same name for that value.
Additional checked annotations of the same export accumulate. Block-local
annotations are checked separately from exported signatures.

For scalar aliases and record fields the frontend follows the result
through inline lambdas, pipes, local `let` bindings and annotations.
A simple local builder can return a parameter or a record of parameters.
A local projection forwards a field only when no accessor, method, hook
or function takes precedence. Fresh values and opaque calls inherit no
field certificates. Unused arguments of an unguarded, untyped alias
supply no premises, though their closed annotations still need proofs.

Exported records keep field certificates across opens, aliases and
qualified access. The first occurrence of a name wins at every level.
A whole record uses all its fields. A projection uses only the selected field.
Scalar and record `given` defaults can use pending proofs in their own
batch. Only verified field references cross into a child module through
a fill. They form part of its cache key.

Even without import proof search, the loader keeps the original slots
and upstream selections for each proof. To use a weaker row it replays
the selected slots recursively, even across repacked dependencies.
An equal claim in another slot cannot replace a pinned proof.

An explicit proof can use a private premise without naming it. If direct
replay fails, the loader tries earlier proofs in order. Each optional
slot must bring its own upstream selections under the importing row.
The verified prefix keeps those dependencies only if the slot succeeds.
A failed required slot rejects the view. Every narrowed certificate must
pass independent replay.

The kernel's `Cert` format carries no slot metadata. For a standalone
`Cert` the loader can use any fitting, verified upstream claims. A legacy
request by type and value can try a later occurrence if replay fails.

`PiOp.App` supplies the domain and family of an exact `LPi` assumption.
The kernel checks membership of the whole signature for the resolved function.
Two theorems with the same runtime tree can therefore coexist. Search can try
another signature when the argument or continuation fails, while an explicit
ascription selects one. A cut proves its premise in the current context.
The loader collects closed ascriptions from the type, value and explicit
proof into the declaration's verification batch. For each closed ascription,
search resets the case-split depth and continues with its remaining work budget.
Search unfolds ordinary definitions and can use a function signature for an
explicit ascription. Typed rewrite guards check the selected imports, preceding
local obligations, both values at the guard’s type and the rewrite proof
together through `check_cert`.
`check_eff` checks an individual claim with a supplied handler.

= Modular Proof-Power Extensions (`core/power_kernels.disp`)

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
entries. Structural steps such as `Split` or `StepGoal` keep the extension
facts and pass their subgoals back to the same tier. Type-specific core
proofs can still use `H_FULL`.

= Surface Syntax, Theories & Libraries

Disp decouples surface syntax from the kernel through `lib/surface_core.disp` (re-exported
by `lib/surface.disp`):
- *Untrusted proof synthesis:* `lib/theories/auto.disp` (`auto_cert_imports`, `auto_cert_module_row`, `synth_goal`)
  searches for `ProofOp` certificates, and `lib/theories/tactics.disp` provides
  manual proof combinators (`reify_eff`, `ind_app`, `memo_eval`).
- *Observational equality & presheaf libraries:* `lib/surface_core.disp` defines `Equiv` and
  type-directed `Path`. It recognizes constructor trees directly, giving pointwise paths on
  `Pi`, componentwise paths on `Sigma` and `Equiv` on `Universe` with a natural level.
  Other types use `Eq`. Classification never applies a candidate type to a test value.
  `lib/presheaf.disp` and `lib/presheaf/{trees,setoid,sierpinski,metric,kripke,linear,sep,cubical,cubical_kan,cubical_s1}.disp`
  build guarded recursion (Löb induction), setoids, non-interference, 1-Lipschitz causal
  transducers, linear/separation logic, and Cartesian cubical `Kan` operations directly on
  top of `core/kernel.disp`.
- *Contextual worlds & toy theories:* `lib/worlds/{data,level0,metered,pure,sierpinski}.disp`
  and `lib/theories/{stlc,bidir,cubical,linear,refinement}.disp` demonstrate embedded logics
  and world discipline.
- *Declaration guards & verified `.opt.disp` rewrites:* `lib/guards.disp` provides
  relation-generic rewrite guards (`rel_guard`, `fn_equiv_guard`, `path_guard`, `iso_guard`);
  verified overlays (`lib/nat.opt.disp`, `lib/list.opt.disp`, `lib/growth.opt.disp`) and
  whole-library refinements (`lib/search/refine.disp`, `lib/wasm/proofs.disp`) swap fast
  implementations in place once `check_cert` accepts the rewrite and its dependencies.

= Direct Machine-Checked Soundness (Lean 4 & Rocq 9)

The native compiler exports shared binary trees. The proof build reconstructs
the definitions in Lean and Rocq, where the proof checkers verify the generated
equations. The strict checks reject unfinished proofs and custom axioms.

1. *Core soundness (`./core/verify.sh --strict`):*
   - *Export & runtime:* `./core/verify.sh --export` checks `core/kernel.lock.json`
     against `core/lean/{KernelTree,KernelLift}.lean` and `core/rocq/{KernelTree,KernelLift}.v`,
     and `core/kernel.test.disp` exercises positive proofs and anti-cheat exploits.
   - *Lean 4 (`core/lean/{Tree,KernelTree,Lift,KernelLift,Spec,Sem,Store,Model,Recursors,Sound,Proofs}.lean`):*
     proves `B_SPEC` (`DispCore.bProofs`, depending only on `[propext, Quot.sound]`):
     `valid_stacks`, `check_eff_sound`, `check_cert_sound`,
     `no_empty`, `no_unit_to_empty`, `no_false_eq`, `no_type_in_type`, `no_inf_w`,
     `no_eff_pure`, and `stack_monotone`. Both strict runs also audit the
     rejection theorems `reject_rogue_univ`, `reject_curry_type` and
     `reject_curry_inhabitant`.
   - *Rocq 9 (`core/rocq/{Tree,KernelTree,Lift,KernelLift,Spec,Sem,Store,Model,Recursors,Sound,Proofs}.v`):*
     100% constructive mirror — all `B_SPEC` theorems print
     `Closed under the global context` (zero axioms).
2. *Extension soundness (`./core/verify_ext.sh --strict`):*
   - *Export and runtime.* `./core/verify_ext.sh --export` checks `core/power_kernels.lock.json`.
     `./core/verify_ext.sh --test` runs `core/power_kernels.test.disp` across all 10 tiers.
   - *Lean 4 (`core/lean/{ExtTree,ExtLift,ExtSpec,ExtProofs}.lean`) & Rocq 9
     (`core/rocq/{ExtTree,ExtLift,ExtSpec,ExtProofs}.v`):* prove unconditional soundness
     (`extUncondProofs`, Tiers 1–4), strict tier monotonicity and strict separation across
     all 10 tiers (`H_FULL ⊊ H_SUPER ⊊ ... ⊊ H_VOPENKA`), and relative soundness
     (`extRelProofs`, Tiers 5–10) — zero `sorry`/`Admitted`, `[propext, Quot.sound]` only in
     Lean 4 and 22/22 `Closed under the global context` in Rocq 9.
3. *Compiled-tree checks.* Both export checks run `core/export.py` with the native
   compiler. It reads the tree table, recomputes the hashes and renders the lockfiles,
   Lean definitions and Rocq definitions. The build fails if any generated file differs
   from its committed contents. `scripts/verify-proofs.sh` runs both strict checks.
