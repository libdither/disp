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
  surface wiring (`check_module`, `:` hooks, declaration guards, `Path`/`Equiv`) lives in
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

1. *Types as callable predicates & wait-closures.* A raw boolean predicate `P` (such as
   `Nat`, `Bool`, `Unit`, `Empty`, `Tree`, or any user tree-grammar recognizer) is a type
   directly: `P(v) == true` means `v : P`. Built-in dependent formers (`Eq`, `Sigma`, `Pi`,
   `Universe`, `W`) are callable *wait-closures* `wait(hd, dat) := t(t(hd), t(t, dat))` with
   distinct heads (`Eq_h`, `Sigma_h`, `Pi_h`, `Univ_h`, `W_h`) that are disjoint from raw
   predicates (`Ty.is_pred`).
2. *Untrusted search, tiny trusted checker (LCF split).* Surface `:` annotations invoke the
   untrusted synthesizer `auto_cert_imports` (`lib/theories/auto.disp`), which emits
   first-order `ProofOp` proof trees (`Eff` trees). The native loader
   (`lib/frontend/loader.disp`) owns declarations and selects the import edges
   from resolved reads. It checks the provenance of the roots and handlers,
   then calls the pinned `check_mod` with generated or explicit proofs.
   A faulty synthesizer can fail to find a proof but cannot authorize a false claim.
3. *Algebraic-effect handler stack.* Proof checking is an open-recursive engine
   `eff_engine(handler, branch, req)` (`core/kernel.disp`) dispatching seven operation
   families over a flat union `ProofOp`. Capability rows select the available handlers.
   Stacking extension handlers (`core/power_kernels.disp`) extends proof power without touching
   `core/kernel.disp`.
4. *Unforgeable boxed symbolic values (`Val`).* Symbolic execution wraps every runtime
   value in a disjoint `Val` algebra (`VConc`, `VStem`, `VFork`, `VSym`, `VCall`).
   Combinator reduction can never mint `VSym` handles, eliminating sentinel scans and
   anti-forging guards.
5. *Direct compiled-tree soundness.* Lean 4 (`core/lean/`) and Rocq 9 (`core/rocq/`) prove
   soundness directly against the *actual* compiled binary trees of `core/kernel.disp` and
   `core/power_kernels.disp`. The Disp exporter (`lib/tools/core_trees.disp`) writes the
   definition trees. The proof build checks their hashes against the committed locks.

= Substrate, `Val`, and Symbolic Machine (`core/sym_machine.disp`)

All Disp values are built from the leaf `t`, stems `t(x)`, and forks `t(x, y)` (`pair(x, y)`).
`core/primitives.disp` defines the minimal substrate (booleans, pairs, `triage`, `select`,
`cond`, `wait`, `fix`, `Nat`, `List`, `tree_eq`, `nat_lt`).

== Boxed Symbolic Values (`Val`)

`core/sym_machine.disp` represents symbolic values as an indexed enum `Val`:
- `Val.VConc(x)` — concrete raw tree `x` (`v_conc(x)`).
- `Val.VStem(c)` — symbolic stem (collapses to `VConc(t(x))` when `c = VConc(x)`).
- `Val.VFork(l, r)` — symbolic fork (collapses to `VConc(pair(a, b))` when both are `VConc`).
- `Val.VSym(u)` — unforgeable symbolic variable `u : Nat` (grounding `rho[u]`).
- `Val.VCall(f, x)` — stuck partial `tree_eq(x)` call (`v_call(v_conc(tree_eq), x)`).

#invariant("Structural Unforgeability")[
  Tree-calculus reduction (`m_step_core`) only constructs `VConc`, `VStem`, `VFork`, and
  `VCall(v_conc(tree_eq), _)`. Arbitrary user trees pass through `VConc` unchanged and can
  never forge a `VSym` handle.
]

== Logical views of the environment (`Env`)

The checker and search share a contradiction flag and five newest-first views
for substitutions, memoized calls, predicate applications, comparisons and
structural facts. The default store gives each view its own list. The flat
store aliases them to one log. Lean and Rocq check the same proofs for both.
Each view filters by tag. An `ENV_OPAQUE` marker blocks case analysis of
function, universe and abstract variables. W descent and its barriers
remain in one ordered log.
The `pruned` flag closes a contradictory branch. `LSubst` refines an atom and `LMemo` names
a call result. `LPred` records a predicate application. `LEq` and `LNeq` retain
both outcomes of a symbolic comparison. `LSigma`, `LSigSnd`, `LPi`, `LUniv`, `LAbs`,
`LRec`, `LW`, `LWRec`, `LWF` and `LWSub` carry structural assumptions and recursion guards.
Resolution folds older facts first. A selected substitution can only chase its tail.
The equality checker compares the resulting values by structural descent. A sealed
predicate must be provably disjoint from all five former heads. Universe levels are
concrete natural numbers.

Both recursive calls of `resolve_head` are on the older substitution tail.
`val_shape` exposes the branching of boxed values for structural descent.
Concrete subtrees already have the required shape. A machine step only needs
head resolution. Equality insertion normalizes both sides before storing a
substitution. Splits use fresh atoms. This lets `deep_resolve` fold the list
once without recursively normalizing each stored replacement.

== Symbolic Machine (`Mach` & `MFrame`)

`Mach` steps either to `MDone(v)` or pauses at `MStuck(f, x, stack)` on symbolic heads,
`tree_eq` comparisons, or opaque triages. Search also recognizes explicit ascriptions. `decode_branch_fn`
decodes any boolean triage `triage(then_v, K(else_v), K(K(else_v)))` (unifying `cond` and
`select`) for branch refinement in `Ops.hyp_branch`.

= Algebraic-Effect Kernel (`core/eff.disp` & `core/kernel.disp`)

`core/eff.disp` defines free-monad proof trees `Eff` (`Eff.Pure(v)` / `Eff.Op(op, k)`),
first-order proof continuations (`leaf_k`, `branch2`, `branch3` — zero closure payloads in
`ProofOp`), prism-lifted open handlers (`handle_prism`, `dispatch_h`). The structural
interpreter `eff_engine(handler, branch, req)` lives in `core/kernel.disp`. An unpruned goal requires an effect
operation. Its frame carries the context, goal, operation and continuation.
The extension bridge reconstructs the proof from the operation and continuation
when delegating to the core. The handler can recurse only on strict subtrees of the
current proof. A continuation is either the operation’s `k` or a member of its
pair or triple. A premise stored in the operation must be a left child on its
right spine. Induction on proof height covers both continuations and premises
embedded in an operation. Each operation supplies the number of machine steps to
take. The search budget only bounds the untrusted synthesizer.

== Composable effect handlers (`ProofOp`)

The checker combines seven independent effect signatures in the `ProofOp`
union. The operation tags range from 0 to 17.

#figure(
  table(
    columns: 3,
    stroke: 0.4pt + gray,
    align: left,
    inset: 6pt,
    [*Handler*], [*Operations (`ProofOp`)*], [*Rules Verified*],
    [`h_pure` (`PureOp`)], [`Check`, `StepGoal`, `Split`, `Unpack`, `SplitEq`, `StepHyp`, `Cut`], [Raw predicates `P(v)`, `Eq` refl, `Sigma` intro/unpack (`LSigSnd`), 3-way structural split, `tree_eq` case split, hypothesis stepping & branch refinement, closed lemma cut],
    [`h_pi` (`PiOp`)], [`Check`, `App`], [Dependent `Pi` introduction, `Pi` universe formation, verified `LPi` callback/lemma application],
    [`h_univ` (`UnivOp`)], [`Check`], [Stratified cumulative universes `Universe(i) : Universe(j)` ($i < j$), `Eq`/`Sigma`/predicate formation in `Universe(k)`, abstract variable rule `LAbs`],
    [`h_ind` (`IndOp`)], [`Check`, `App`, `Lex`], [Structural fixpoint induction (`LRec`), strict-subterm guarded recursive calls, and arbitrary-arity lexicographic induction (`IndOp.Lex`)],
    [`h_w` (`WOp`)], [`Check(steps, lvl)`, `Unpack`, `App`], [Well-founded `W(A, B)` formation at any `Universe(lvl)`, `sup(a, f)` intro, `W`-variable hit at explicit `lvl : Nat`, `W`-unpack (`LWF`), and `W`-induction (`LWRec`)],
    [`h_tree_rec` (`TreeRecOp`)], [`Check`], [Tree induction with delayed child calls guarded by domain evidence],
    [`h_w_rec` (`WRecOp`)], [`Check`], [W elimination via one dependent step function],
  ),
  caption: [The core proof operations. The data-only W handler shares the W checker with induction disabled.],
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

== Arbitrary-Arity Lexicographic Induction (`IndOp.Lex`) <sec:termination>

`IndOp.Check(steps)` checks a recursive `fix` function `f` on its first argument `u : A`
by installing `LRec(f, (A, fam), v_sym(u))` and unfolding `unfold_fix_app(f, v_sym(u))`.
Recursive calls `IndOp.App(f, x, steps, pf)` are permitted only when
`v_strict_subterm(env.deep_val(x), env.deep_val(orig))`
holds — descending strictly through real constructors (`VConc`, `VStem`, `VFork`), never
into `VSym` nodes.

For multi-argument lexicographic recursion (2nd-argument recursion, natural Ackermann
`ack(m, n)` where `if (is_zero(m))` is hoisted outside `{n} => ...`, 3rd-argument recursion,
or recursion after interleaved splits/refinements), `IndOp.Lex(handle, steps)` arms an
additional `LRec` on the current `Pi` goal without adding any new `Layer` tags:
1. Looks up an active `LRec(handle, _, orig)` in `env.facts` and resolves `impl_v` via
   `LEq` in `env.eqs` (defaulting to `handle`).
2. Checks in `ctx.env` (where `eval_mach` never uses `LRec`) that
   `unfold_fix_app(impl_v, orig)` evaluates to a value equal to the current goal's `vv`.
3. Allocates fresh symbols `r` and `u2`, assumes `u2 : A`, records `LMemo((handle, orig), r)`
   and `LEq(v_sym(r), vv)`, and pushes `LRec(v_sym(r), (A, fam), v_sym(u2))`.

Because `LEq(v_sym(r), vv)` chains `v_conc(f) -> v_sym(r0) -> v_sym(r1) -> ...`, `IndOp.Lex`
supports arbitrary arity $N$ while preserving well-foundedness by nested induction on the
outer and inner argument sizes.

== Checked module dependencies

`check_mod` takes a row, import edges, entries and proofs. Each edge contains a
dependency and a list of entry indices. The row must contain only core capabilities,
and include every capability in each dependency. Each recursive check starts with
only the dependency tree as input, so two importers can reuse a cached verdict.
A missing memo entry causes ordinary replay. An invalid index rejects the module.

`check_module_go` starts with just the selected closed facts. The native loader owns
the obligations for filled givens, checked private definitions and exports.
After each successful proof, `Ty.assume_verified` adds the closed fact for later
entries. Raw imports supply no facts. A checked function has the same runtime
tree as its raw definition. When unfolding a checked export, the importer can
also use earlier public definitions referenced directly by that export in
the same module. Private entries stay inside their module.

`PiOp.App` supplies the domain and family of an exact `LPi` assumption.
The kernel checks membership of the whole signature for the resolved function.
Two theorems with the same runtime tree can therefore coexist. Search can try
another signature when the argument or continuation fails, while an explicit
ascription selects one. A cut proves its premise in the current context.
For a closed ascription, search resets the case-split depth and continues
with its remaining work budget.
Search unfolds ordinary definitions and can use a function signature for an
explicit ascription. Rewrite guards check the selected imports, preceding
private annotations and rewrite proof together through `check_mod`.
`check_module_eff` remains the standalone entry point for handler stacks.

= Modular Proof-Power Extensions (`core/power_kernels.disp`)

Higher proof-theoretic strength lives in a
separate module `core/power_kernels.disp` that imports `core/kernel.disp` (never the reverse)
and stacks 10 extension handlers on top of `H_FULL` using `eff_engine` unchanged:

- *Tiers 1–4 (unconditionally sound in Lean 4 and Rocq 9):*
  `H_SUPER` (Palmgren predicative super-universe, $> Gamma_0$),
  `H_MAHLO` (Setzer predicative Mahlo universe, KPM),
  `H_PI3` (Rathjen $Pi_3$-reflecting universe), and
  `H_IMPRED` (impredicative `IProp`, CoC / System F-$omega$).
- *Tiers 5–10 (sound relative to explicit classical / large-cardinal assumptions):*
  `H_CLASSICAL` (`SetUniv` + LEM on `IProp`, ZFC),
  `H_TG` (Tarski–Grothendieck universes),
  `H_LC_MAHLO` (ZFC + Mahlo),
  `H_MEAS` (ZFC + Measurable),
  `H_WOODIN` (ZFC + Woodin), and
  `H_VOPENKA` (ZFC + Vopěnka's Principle).

Extension type codes use `tExtTy(tag, dat) := wait(Univ_h, pair(t(tag), dat))` (disjoint
from `Universe(k)` whose payload is a `Nat`), and extension `Env` layers use stem-tagged
entries stripped by `strip_ext_env` before delegating to `H_FULL`.

= Surface Syntax, Theories & Libraries

Disp decouples surface syntax from the kernel through `lib/surface_core.disp` (re-exported
by `lib/surface.disp`):
- *Untrusted proof synthesis:* `lib/theories/auto.disp` (`auto_cert_imports`, `auto_cert_module_row`, `synth_goal`)
  searches for `ProofOp` certificates (including `find_lex_rec` for `IndOp.Lex` and
  `find_w_univ` for arbitrary `WOp.Check(steps, lvl)`), and `lib/theories/tactics.disp` provides
  manual proof combinators (`reify_eff`, `ind_lex`, etc.).
- *Observational equality & presheaf libraries:* `lib/surface_core.disp` defines `Equiv` and
  type-directed `Path` (pointwise on `Pi`, componentwise on `Sigma`, `Equiv` on `Universe`);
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
  implementations in place once `check_mod` accepts the rewrite and its dependencies.

= Direct Machine-Checked Soundness (Lean 4 & Rocq 9)

The native compiler exports shared binary trees. The proof build reconstructs
the definitions in Lean and Rocq, where the proof checkers verify the generated
equations. The strict checks reject unfinished proofs and custom axioms.

1. *Core soundness (`./core/verify.sh --strict`):*
   - *Export & runtime:* `./core/verify.sh --export` checks `core/kernel.lock.json`
     against `core/lean/{KernelTree,KernelLift}.lean` and `core/rocq/{KernelTree,KernelLift}.v`,
     and `core/kernel.test.disp` (112 tests) exercises positive proofs and anti-cheat exploits.
   - *Lean 4 (`core/lean/{Tree,KernelTree,Lift,KernelLift,Spec,Sem,Model,Sound,Proofs}.lean`):*
     proves `B_SPEC` (`DispCore.bProofs`, depending only on `[propext, Quot.sound]`):
     `b_as_identity`, `valid_stacks`, `check_eff_sound`, `check_module_eff_sound`, `check_mod_sound`,
     `no_empty`, `no_unit_to_empty`, `no_false_eq`, `no_type_in_type`, `no_inf_w`,
     `no_eff_pure`, and `stack_mono`.
   - *Rocq 9 (`core/rocq/{Tree,KernelTree,Lift,KernelLift,Spec,Sem,Model,Sound,Proofs}.v`):*
     100% constructive mirror — all 12 `B_SPEC` theorems print
     `Closed under the global context` (zero axioms).
2. *Extension soundness (`./core/verify_ext.sh --strict`):*
   - *Export and runtime.* `./core/verify_ext.sh --export` checks `core/power_kernels.lock.json`.
     `./core/verify_ext.sh --test` runs `core/power_kernels.test.disp` (76 tests across all 10 tiers).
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
