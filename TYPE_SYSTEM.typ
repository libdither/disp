#set document(title: "Disp Type System — Evaluator-Map Type Theory")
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
#align(center, text(13pt)[Evaluator-Map Type Theory])
#v(0.5em)
#align(center)[
  A compositional type system over Disp's binary-tree calculus where every type is a
  callable `(check, assume)` pair and every assumption is a map `Eval -> Eval`.
]
#v(1em)

#note[
  *Status.* Specification of Disp's evaluator-map kernel modularized across
  #raw("lib/kernel/engine/{val,eval,cases,base_steps,layers,protocol}.disp") (barrel #raw("lib/kernel/engine.disp")),
  #raw("lib/kernel/formers/{core,data,universes,path}.disp") (barrel #raw("lib/kernel/formers.disp")),
  #raw("lib/kernel/plugin_api.disp"), #raw("lib/kernel/kernel.disp"), and
  #raw("lib/kernel/surface.disp") (opened via #raw("lib/kernel/prelude.disp")), plus extensions in
  #raw("lib/ext/{extensions,resources,worlds,guarded,cubical,stream_refute}.disp") and world presets in
  #raw("lib/worlds/{total,pure,linear,finite}.disp"). Validated across
  #raw("lib/kernel/tests/{bootstrap,callable,exploits,guards,kernel,pts,resources,selfcheck,soundness,std,theories,universes,worlds}.test.disp"),
  checked base soundness laws (#raw("lib/kernel/tests/soundness_laws.disp")), the checked standard
  & domain libraries (#raw("lib/std.disp"), #raw("lib/domain.test.disp"), and verified
  #raw("lib/*.opt.disp") overlays), #raw("test/checked.test.ts"), and #raw("test/guards.test.ts").
  Core evaluator-map soundness (including `ext` ledgers, cumulative universes, and `drive_type`)
  is independently machine-checked in Disp, Lean 4 (#raw("proofs/lean/SoundEval.lean")), and
  Rocq 9 (#raw("proofs/rocq/SoundEval.v")), anchored via the 3-link bootstrap chain
  `T_0` (#raw("seed/seed.disp")) #sym.arrow.r `T_0.5` (#raw("seed/t05/soundness.disp")) #sym.arrow.r
  `T_1` (#raw("lib/kernel/soundness_cert.disp")). Cartesian cubical coercion (#raw("Kan.coe") /
  #raw("Kan.hcom") in #raw("lib/ext/cubical.disp")) covers `Record`, curried `Pi`, `Path`, `ADT`,
  and `Sigma`, exercised in #raw("lib/tests/cubical.test.disp") and #raw("lib/search/repr_cubical.disp").
]

= Overview & Design Principles

Disp programs are pure binary trees evaluated by a deterministic, Turing-complete tree
calculus (`lib/prelude.disp`, `lib/machine.disp`). Following `TYPE_SYSTEM_GOALS.md`, the
type system adheres to five principles:

1. *Meaning is operational refutation.* A type's semantic meaning is defined by running a
   candidate program on concrete trees looking for a counterexample (`Why.fault(...)`).
   Members are programs that never fault.
2. *Checking is sound abstract evaluation.* A type checker runs the *same* program inside
   the *same* evaluator upgraded with sound shortcuts over symbolic unknowns. Every
   acceptance (`"Yes"`) must never be refutable by any bounded concrete run.
3. *Types are evaluator maps, not syntax ASTs.* There is no closed grammar of types and no
   custom runtime opcodes. Every type is a self-contained callable carrying `(check, assume)`
   where `assume : Eval -> Eval` installs the approved eliminators for an unknown of that
   type; a trusted-former registry in `lib/kernel/kernel.disp` ensures only vetted former
   bundles execute as `(check, assume)` pairs while unrecognized trees fall back to plain
   boolean predicates.
4. *One former serves both checking and refuting.* Type formers (`Data`, `PiRaw`,
   `Sigma`, `Eq`, `Path`, `List`, `RecordT`, `ADT`, `ForallIn`, `QuotPi`, `BoundedPi`,
   `Opaque`, `UsagePi`, `EffectPi`, `SensitiveNatOf`, `CostOf`, `Later`/`Nu`, `S1`/`Glue`)
   share the same 4-field `Eval` representation, with checking (`E_trusted_base`), guarded
   refutation (`with_refute`), and raw execution (`with_concrete`) installed as pure
   `Eval -> Eval` mode morphisms.
5. *Unforgeable boxed symbolic values (`Val`).* Symbolic execution wraps every runtime
   value in a disjoint `Val` representation (`Conc`, `StemV`, `ForkV`, `Sym`). User
   combinator rules can only construct `Conc`/`StemV`/`ForkV` and can never forge a `Sym`
   handle — eliminating sentinel tags, O(N) token scans, and runtime anti-forging guards.

= Substrate & Boxed Symbolic Values (`Val`)

All Disp values are built from the leaf `t`, stems `t(x)`, and forks `t(x, y)` (written
`pair(x, y)`). Execution is modeled explicitly in `lib/machine.disp` via small-step
machine states `Machine.run(f, x, stack)` and `Machine.Done(v)` with continuation frames
`MFrame.To`, `MFrame.S`, and `MFrame.Res`, accelerated natively by `Machine.advance`.

== The `Val` Representation

Inside `Eval.run`, every runtime value is a tagged `Val` discriminated by 1--2 triages with
zero string tags on concrete paths:

- `Val.conc(x) := t(x)` — a stem wrapping a guaranteed 100% concrete raw tree (`Val.is_conc` is O(1)).
- `Val.stem(c) := pair(t, c)` (collapsing to `Val.conc(t(x))` when `c` is `Conc(x)`).
- `Val.fork(l, r) := pair(t(t), pair(l, r))` (collapsing to `Val.conc(pair(a, b))` when both are `Conc`).
- `Val.sym(kind, val) := pair(pair(t, kind), val)` — unforgeable symbolic handle:
  - `Val.unk(label) := Val.sym("U", label)` — unknown value (argument, split child, abstract parameter).
  - `Val.call(f, x) := Val.sym("C", pair(f, x))` — neutral call (recursive function, callback, or stuck equality).
  - `Val.teq(a) := Val.sym("TeqP", a)` — partially applied `tree_eq(a)`.

#invariant("Structural Unforgeability")[
  User programs execute strictly through tree-calculus combinator rules (`leaf`, `stem`, `K`,
  `S`, `triage`), which only ever invoke `Val.stem` and `Val.fork`. Neither constructor can
  produce `Val.sym(...)`, so arbitrary user trees (including first-class types and arbitrary
  data containing any string) pass through `Val.conc` with zero scanning and zero possibility
  of forging symbolic handles.
]

`Val.conc` is a verified homomorphism from raw trees into `Val` (`lib/kernel/tests/soundness_laws.disp`)
with left inverse `Val.to_raw`. Both `Eval.{deliver_m, settle_m}` and `Derive.{deliver, settle}`
step the same `Machine` / `MFrame` states (returning `pair("Lazy", pair(v, stack))` on a symbolic
`S`-frame head, with `Derive` keeping `cases.disp` independent of `eval.disp` so `bootstrap.test.disp`
verifies `Derive.{deliver, settle, go}` directly with `:`).

= The Layered Evaluator Architecture

An evaluator `Eval` is a minimal 4-field record separating *unified Val-dispatched semantic
rules* (stacked by `assume` morphisms via `Eval.on_val` / `on_app` / `Eval.wrap_eq`),
*head substitutions* (`resolve`), *relational equality* (`eq`), and *per-run state* (`ext`,
holding threaded resource ledgers and lexically-scoped slots):

```disp
export Record.new("Eval") {
  app     : Tree // t | t(t) (pruned) | t(sym_map) | pair(sym_map, fn_map)
  resolve : Tree // t | (v) -> Val (head-resolve `Sym` only)
  eq      : Tree // (self, a, b) -> "True" | "False" | "Stuck" | Wall
  ext     : Tree // t (all defaults) | pair(user_ext, scope)
}
```

Each type installs a single unified handler `(self, fuel, next, f, x, stack, k)` on its
value handle (`Sym` -> `sym_map`, concrete -> `fn_map`), distinguishing normal calls,
triage inspection (`Val.is_triage(f)`), tag checks (`Val.tag_ask(tag)`), single-handle
equality walls (`Val.eq_ask(other)`), unboxing stand-ins (`Val.unbox_ask`), and lazy `S`-tail
forcing (`Val.lazy_arg(b, x)`). When two symbolic `Val`s are applied (`f(x)` with `x != f`),
a targeted argument rule on `x` (e.g. a quotient normalizer or custom eliminator) runs first
and defers (`"Defer"`) to the symbolic head `f`. Guards that narrow an already-assumed handle
(such as `with_lex_guard` / `with_rtl_guard`) also install `block_tags` so the guarded handle
cannot bypass the guard via a `Pi` tag fast-path.

== Why `ext` Is Separate from Stacked Rules

Most assumptions are *monotonic rule extensions*: once installed on `E`, handlers in
`E.app`, `E.resolve`, and `E.eq` delegate downward via open recursion (`self` always
points to the outermost evaluator). However, state that *changes across steps* — threaded
resource ledgers (`user_ext`, via `Eval.get` / `Eval.put` / `Eval.upd`, used by usage ledgers,
sensitivity grades, and stateful effect capabilities) and lexically-scoped slots (`scope`,
holding `Cap`, `Depth`, `Sure`, `RecCtx`, `ArgTys`, `Mode`, `Diag`, `Trusted`, plus extension
slots like guarded recursion's `Tick`/`Clock`/`AlwaysOpen`) — cannot be updated by rebuilding
an inner layer without discarding newer layers stacked above it. Keeping `ext` on the outermost
`Eval` lets layers update counters or protocol states in place while preserving every installed
assumption layer, and branching (`each`) gives each branch an independent snapshot.

== Pure Mode Morphisms (`with_refute`, `with_concrete`, `with_step_cap`)

Symbolic checking (`E_check_base = Eval.new(t, t, base_eq, t)`, upgraded with the trusted-former
registry in `E_trusted_base`), guarded refutation (`E_refute_base(n) = with_refute(n, with_diag(E_check_base))`),
direct concrete evaluation (`E_concrete_base = with_concrete(E_check_base)`), and step-capped
checking (`with_step_cap`, installing `run_capped`) all share the exact same 4-field `Eval`
representation and `Eval -> Eval` morphism algebra. Check mode is the zero-overhead default
(`Eval.mode(E) == t`).

== Core Execution Loop (`Eval.run`)

`Eval.run` is a continuation-passing loop over `Val`-boxed machine states:
1. Settle via `settle_entry`: if `m0` is `Eval.ret(v, stack)`, deliver `v` onto `stack` via
   `Eval.deliver_m`; settle free leaf/stem builds via `Eval.settle_m`.
2. If finished, invoke continuation `k(E, fuel, next, result)`.
3. If `E.app` is pruned (`t(t)`), succeed immediately (or return `Why.unsure(Why.stuck("Family"))`
   under `sure`); if `fuel == 0`, return `Why.unsure(Why.out_of("Fuel"))`.
4. If `Lazy` (an S-combinator's first result is a symbolic `Val` that may discard its
   argument if K-shaped), query `v`'s unified handler with `Val.lazy_arg(fb, fx)`
   (allowing `with_split` to split before forcing).
5. Otherwise dispatch via `run_step`: symbolic heads via `sym_map` (arg tiebreak before head),
   concrete `K`/`S`/`shape_id`/triage via `fn_map` only when `is_fork(E.app)`, and
   triage-on-sym via `sym_map`. When `BoundedPi` installs `with_step_cap`, `run_capped`
   decrements `Cap` on each step and faults with `Why.step_cap("Slow")` at 0.

In refutation mode, `refute_run` accelerates any top-level concrete call (`Machine.stack(m0).is_nil`
and both resolved `rf` and `rx` satisfy O(1) `Val.is_conc`) directly through Rust-native
`Machine.advance`.

== Result Outcomes: `done`, `Why.fault`, `Why.wall`, and `Why.unsure`

Structured outcomes in `Why` (`lib/kernel/engine/val.disp`) keep checking conservative without
causing false refutations:
- `done(fuel) := pair("Yes", fuel)` — branch succeeded.
- `Why.fault(cause)` — a definite type violation (returned as a counterexample by `refute_at`
  and rejected by `why`).
- `Why.wall(cause)` / `Why.type_wall(cause)` — opacity/capability barriers (`Inspect`, `Apply`,
  `Compare`, `Check` on `Abstract`, `AbsType`, `Callback`, `Quot`, `NonData`); `Why.wall` counts
  as a fault in refutation, while `Why.type_wall` (type-parameter opacity) is non-refuting.
- `Why.unsure(cause)` — inconclusive limits (`OutOf("Fuel"|"Depth")`, `NonDec`, `Stuck(...)`),
  rejected by `why`/`accepts` and treated as `nothing` by `refute_at` so valid members are never
  falsely refuted.

= Callable Types & Stratified Universes

Every built-in type is a self-contained callable tree (Goal 4 of `TYPE_SYSTEM_GOALS.md`)
carrying its universe level `lvl`, `data`, and former bundle `fns = pair(chk, pair(asm, meta))`
via tree calculus's S-combinator rule:
```disp
Former.at(lvl, data, fns) := t(drive_stem, t(t, pair(lvl, pair(data, fns))))
```
- *Direct invocation `T(v) -> Bool`:* Applying `T` to any value `v` reduces in two steps to
  `drive_type(v, pair(lvl, pair(data, fns)))`, running `T`'s checker on `Val.conc(v)` and
  returning `true` or `false` (`Nat(3) = true`, `(Nat -> Nat)(succ) = true`). Inside `Eval.run`,
  `s_type_step` only shortcuts symbolic `T(x)` to `Val.true` when both `x` and `T` are plain data
  (matching empty-context runtime `drive_type`), otherwise preserving `Val.call(f, x)` for
  `if (T(x))` narrowing or raising a `NonData` wall on non-data inputs.
- *Trusted-former registry & unrecognized predicate fallback (`check_of` / `assume_of`):*
  `E_trusted_base` (`lib/kernel/kernel.disp`) installs `is_trusted_fns` (O(1) pointer checks
  against all core and `lib/ext/*` former bundles). Only trusted `TypeVal`s dispatch directly to
  `(chk, asm)`; any forged `drive_stem` tree or unrecognized predicate `P` (such as raw `NatP`,
  `is_leaf`, or a tree-grammar recognizer) falls back to `pred_check_r` / `pred_assume_r`
  (Goal 4: called as a plain boolean predicate with case derivation via `with_data`).
- *Stratified cumulative universes (`Universe(i)` / `Type_0 : Type_1 : Type_2`) & `SetType_i`:*
  `Type_i` lives at level `i + 1`, recursively validates trusted formers, honest header levels
  (`honest_level_ok`), and strict positivity across direct and mutual `ADT` recursion, and
  rejects `Type_i : Type_i` and forged types. Because higher types (`S1`, `Glue`) inhabit
  `Type_0`, 0-truncated types where proof-irrelevant `t`-witnessed `Path` and UIP hold live in
  the sub-universe `SetType_0` (`lib/ext/worlds.disp`, re-exported by `lib/kernel/surface.disp`).
  `Pi` routes `{A : Type_i} -> ...` and `{A : SetType_i} -> ...` to `ForallIn`.

The `backing` parameter unifies checking and refuting:
- `backing == "None"` (*symbolic mode*): `u` stands for an arbitrary member of `T`.
  `assume` installs symbolic elimination layers (case splitting, abstract barriers,
  equality rules, callback contracts).
- `backing == pair("Some", c_v)` (*concrete refuting mode*): `u` wraps a concrete candidate
  `c_v` drawn from `Trees.tried(n)`. First-order data formers check membership with fueled
  `try_call` and either substitute `u -> c_v` or `prune_ev(E)`; higher-order formers
  (`PiRaw`, `Sigma`, `List`, `ADT`, `RecordT`) wrap `c_v` in a contract layer that validates
  inputs and prunes bad outputs on demand.

= Core `Eval -> Eval` Assumption Layers & Cut (`as`)

Every assumption layer is a standalone `Eval -> Eval` combinator (with Ring-2 plug-ins in
`lib/ext/{extensions,resources}.disp` using the restricted `ObsEval` combinators exported by
`lib/kernel/plugin_api.disp`):

- *`with_subst(u, val, E)`* — extends `E.resolve` to map `u -> E.resolve(val)`.
- *`with_fact(cf, cx, ans, E)`* — intercepts `cf(cx)` and delivers `ans` (used by `Refine`
  and `if`-branch path sensitivity in `base_tri_r`).
- *`with_eq(a, b, E)`* — extends `E.eq` with symmetric, acyclic downward transitivity for
  `a == b` (short-circuiting direct hits before transitive lookups); when either resolved side
  is a bare unknown `"U"` passing the occurs check, also installs `with_subst`.
- *`with_data(pred_v, u, E)`* — intercepts `pred_v(u)` to return `Val.true`, and intercepts
  any non-identity `triage` (or lazy S-frame) touching `u`: calls `Derive.for(pred_v, u)`
  to derive constructor shapes, decrements `depth`, and forks evaluation across every branch
  via `each`, installing `with_subst(u, shape)` and recursive `with_data` on sub-unknowns.
- *`with_tree_sym(u, E)`* — direct 3-way structural split (`leaf | stem(c) | fork(l, r)`)
  for `Tree`, avoiding `Derive.cases`.
- *`with_abstract(tag, u, E)`* / *`with_abs_type(u, real_v, E)`* / *`with_sealed(tag, u, E)`* —
  parametricity barriers built on `with_barrier`: blocking triage, application, and (except
  `with_sealed`) equality on sealed handles, while `with_abs_type` answers `UnboxQ` for
  polymorphic instantiation.
- *`ObsEval.{seal, expose_op, expose_cap, guard_call, seal_call, seal_binop, meter_val}`* —
  soundness-preserving observation/sealing combinators in `lib/kernel/plugin_api.disp` backing
  `Quotient`, `Opaque`, `BoundedPi`, `UsagePi`, `EffectPi`, and `SensitiveNatOf`.
- *`with_sigma_sym` / `with_list_sym` / `record_sym` / `adt_asm`* — lazy pair/list/record/ADT
  elimination (with `adt_asm` enforcing `adt_positive` + `adt_small` before splitting).
- *`with_rec(subj, T_v, orig0, mode, E)`* — arms a `fix` function after unfolding its first
  call, guarding recursive calls lexicographically (with `block_tags` on `with_lex_guard` /
  `with_rtl_guard` so guarded partial calls cannot bypass termination via `as`). See
  @sec:termination.
- *Cut combinator `as(T, f)` & dual-mode primitives `mk_prim`:*
  `as(T, f) := t(t(as_apply), t(t, pair(T, f)))` (`as_apply := {x, p} => p.snd(x)`) reduces
  cleanly to `f(x)` at runtime. Inside `s_as_step`, `as(T, f)(arg)` verifies `f : T` via
  `E_trusted_base`'s memoized `fast_accept(T, f)` and abstracts `f` at `T` for the call.
  `mk_prim(rt_fn, chk_step, payload)` provides the same dual-mode pattern for extension
  primitives (`gfix`, `Kan.coe`, `Kan.hcom`, `Glue`, `S1.loop`, `S1.elim`, `as_in_world`).

= Composable Type Formers & Recreated Type Theories

All type formers declare uniform `(tag, caps, shape_fn, facets)` metadata (`Shape`, `Facets`,
`PathFacet`, `KanFacet`) shared by positivity checking, truncation (`is_set_type_v`),
implicit instantiation, universe formation, and world policies:

#figure(
  table(
    columns: 3,
    stroke: 0.4pt + gray,
    align: left,
    inset: 6pt,
    [*Former*], [*Semantics (`check` / `assume`)*], [*Type Theory / Capability*],
    [`Any`, `Tree`, `Empty`, `Unit`], [Trivial accept/reject; `Tree` splits 3-way (plain data only); `Empty` prunes], [Top, Raw Trees, Bottom, Unit],
    [`Data(p)`], [Check `p(v) == true` & `raw_safe`; assume via `with_data(p)` / fueled `try_call`], [Inductive base types (`Nat`, `Bool`)],
    [`PiRaw(A, fam)`, `Fn(A, B)`], [Quantify `arg : A`, run `f(arg) : fam(arg)`; tail-call typing; assume checks domain & mints `Val.call(g, rx)`], [STLC, LF, dependent functions, higher-order callbacks],
    [`PartialPi`, `PartialFn`, `FnLazy`], [Scott/step-indexed induction for general recursion; K-skip-preserving functions], [Partial correctness & lazy functions],
    [`Sigma(A, fam)`, `Pair(A, B)`], [Checks fork `(a, b)` with `a : A`, `b : fam(a)`; splits pair lazily], [Dependent pairs, existential specs],
    [`Refine(A, p)`, `The(A, target)`], [Refinement predicate + `with_fact`; singleton equality + `with_subst`/`with_eq`], [Refinement & singleton types],
    [`Eq(a, b)`], [Inhabited by `t` when `Eval.check_eq(E, a, b) == "True"`; assumes `with_eq(a, b)`], [Proof-irrelevant intensional equality],
    [`Path(T, a, b)`, `Equiv(A, B)`], [Type-directed observational equality (pointwise on `Pi`, componentwise on `Sigma`/`Record`/`List`, normal-form on `Quotient`, `Equiv` on `Type_l`, `t`-paths on `SetType_0`, line paths on `S1`/`Glue`)], [OTT, funext, computational univalence, cubical paths],
    [`List(A)`, `RecordT(fs)`, `ADT(ctors)`], [Container lists; lazy positional records; strictly-positive ADTs (checked across mutual recursion)], [Containers, records, first-class ADTs],
    [`Abs`, `ForallIn`, `Implicit`], [Abstract type params (`Univ`/`UnivOp`/`SubUniv`); Shape-driven implicit `∀`], [System F, System F-$omega$, predicative CoC],
    [`Universe(i)`, `UnivOp`, `SubUniverse`], [Stratified cumulative `Type_i`, type operators, and worlds (`TotalType`, `PureType`, `LinearType`, `FinType`, `SetType`)], [Cumulative universes & sub-universe worlds],
    [`Quotient`, `QuotPi`, `Opaque`], [Normalizer-only barrier via `ObsEval.expose_op`; custom verified eliminators], [Set-level quotients & abstract types],
    [`BoundedPi`, `CostOf`], [Disables `with_rec`; runs under `run_capped` with oracle-step debiting], [Step-bounded totality & cost specs],
    [`UsagePi` (`AffineFn`, `LinearFn`, `GradedFn`)], [Tracks eliminations + stack/result occurrences via `Eval.ext` (`min..max`)], [Substructural, affine, linear & graded types],
    [`EffectPi`, `SensitiveNatOf`], [Stateful capability protocols (`ObsEval.expose_cap`); Fuzz Lipschitz grades], [Effect protocols & graded sensitivity],
    [`Later`, `Always`, `Nu`, `gfix`], [Clock/tick-scoped later modality, global clock-closure, guarded coinduction, Löb fixpoint], [Guarded recursion & coinductive streams],
    [`Interval`, `PathOver`, `Glue`, `S1`, `Kan`], [Sealed Cartesian interval, dependent paths, computational univalence `ua_line`, circle HIT & Kan `coe`/`hcom`], [Cartesian cubical type theory & HITs],
  ),
  caption: [Composable type formers in `lib/kernel/formers/*` and `lib/ext/*`.],
)

From the core formers alone, `lib/kernel/tests/pts.test.disp` reconstructs without extra primitives:
- *Lambda Cube:* STLC (`compose`, rejecting `{x} => x(x)`), System F (`church_nat`,
  `church_plus`, `church_bool`), type operators (`twice_op`), LF (`PiRaw` over families),
  System F-$omega$ (`pair_op`, `poly_op`), $lambda P 2$ (`eq_base`, `trans_base`),
  $lambda P underline(omega)$, and a predicative Calculus of Constructions (Leibniz
  symmetry `sym_any`, from a hypothesis over level-1 predicates, and its negative converse;
  the impredicative statement is rejected).
- *System T:* `nat_iter`, `plus_t`, `times_t`, and higher-order Ackermann `ack_t`.
- *MLTT:* `nat_ind`, `transport_nat`, inductive proofs (`plus_zero_direct`, `append_empty`,
  `flip_twice`), existential specs (`double_proof`), and generic algebraic data types via
  a `data_desc` compiler (`BoolD`, `ListD`, `TreeD`, `len_d`, `append_d`, `size_d`).

= Termination & Totality <sec:termination>

Under `PartialPi`, `with_rec` is sound for *partial correctness* (any terminating
concrete run finishes its recursive call in strictly fewer steps), so an infinite loop
`spin` passes `PartialPi(Nat, {_n} => Empty)`. For total type theories (MLTT / CoC
proofs), `PiRaw` rejects non-terminating recursion while accepting structurally recursive
definitions.

== Lexicographic Strict-Subtree Termination

Because `with_data`, `with_list_sym`, `with_tree_sym`, `with_sigma_sym`, and `adt_asm`
rewrite split unknowns via `with_subst`, `Eval.deep_resolve(self, orig)` holds the exact
constructor tree into which an initial argument `orig` has been refined (e.g. `pair(t, n')`
for `Nat`, `pair(hd, tl)` for `List`).

Define `strict_subterm(x, y)` to hold iff `x` appears strictly inside `y` by descending
*only* through real constructors (`Conc` / `StemV` / `ForkV`), *never* into `Sym` nodes.

#invariant("Subtree Well-Foundedness")[
  Because `strict_subterm` never descends through `Sym`, if `strict_subterm(x, y)` holds
  symbolically then for *every* concrete grounding $rho$, $rho(x)$ is a strict subtree of
  $rho(y)$, so $"size"(rho(x)) < "size"(rho(y))$ in $NN$. Both LTR and RTL lexicographic
  orders `lex_lt` over fixed-length argument tuples are proved well-founded in Lean 4
  (`lexLt_wf`, `lexLt_rtl_wf`) and Rocq 9 (`lexLt_wf`, `lexLt_rtl_wf`).
]

When checking a `fix` function under total `PiRaw`, the evaluator tracks the active
quantified argument list `(orig_1, orig_2, ...)` and guards recursive calls
lexicographically (LTR first, falling back to RTL if needed), blocking `TagQ` on guarded
partial applications (`with_lex_guard` / `with_rtl_guard`) and rejecting non-decreasing or
oscillating recursion with `Why.unsure(Why.non_dec)`. Explicitly partial functions remain
available via `PartialPi` / `PartialFn`, and fixed cost bounds via `BoundedPi` / `Bounded`.

= Surface Syntax Integration & Verified Rewrites

Disp's module driver (`src/elab/driver.ts`, `src/elab/vocab.ts`) decouples surface syntax
from any particular kernel through a small scope protocol implemented in
`lib/kernel/surface.disp` and `lib/kernel/formers.disp` (re-exported by `lib/kernel/prelude.disp`):

- *Binder desugaring (`Pi`):* `{x : A} -> B` desugars to `Pi(A, {x} => B)` and `A -> B`
  to `Pi(A, {_} => B)`. Currying `Pi` on `A` lets closed domains fold at compile time,
  routing `Pi(Type_i, fam)`, `Pi(SetType_i, fam)`, and `Pi(TypeFam, fam)` to `ForallIn`.
- *Memoized module verification (`check_module` / `check_all`):* Whenever a non-`raw` `use`d
  module has `check_module`, `make_record`, `list_const`, and `true` in scope, the driver
  invokes `check_module([(name, typ), ...], make_record(names, vals))`. `check_all` checks
  every annotated export independently via `fast_accept(T, v)` under `E_trusted_base`,
  sharing apply-memo entries directly with `as(T, f)`, N-argument tail calls, and `accepts`.
- *Declaration guard protocol & verified `.opt.disp` rewrites:* `lib/kernel/surface.disp`
  provides the declaration protocol (`default_guard`, `freeze`, `base`, `let`, `sig`,
  `guard`, `given`) and `lib/guards.disp` provides relation-generic rewrite guards
  (`rel_guard`, `equiv_guard`, `fn_equiv_guard`, `fn2_equiv_guard`, `path_guard`,
  `iso_guard`). A guarded export can only be rebound by supplying `{ new := fast; proof := pf }`
  that passes `check_all` against `rel(old, new)`. Verified overlays (`lib/nat.opt.disp`,
  `lib/list.opt.disp`, `lib/growth.opt.disp`, `lib/kernel/tests/verified_opt.opt.disp`,
  `lib/tests/path_opt_demo.opt.disp`) upgrade specs in place.

= Mechanized Soundness & Stream Types

Soundness states that checking never contradicts refutation:
$
  "why"(T, v) = "Yes" quad ==> quad forall n in NN, "refute_at"(T, v, n) = "Nothing".
$

== Three-Way Mechanized Verification (Disp, Lean 4, Rocq 9)

Because every type builds on the same base machine via stacked `Eval -> Eval` layers,
soundness factors modularly into one local validity theorem per layer (`SoundEval n E -> SoundEval n (M E)`),
proved by induction on fuel `n` with a CPS grounding simulation relation (`SoundEval`) and
stack-composition theorem (`reaches_append_iff`). Run all three verifiers via
`npm run verify:proofs` (`scripts/verify-proofs.sh`):

1. *Disp (`lib/kernel/tests/soundness_laws.disp` + `lib/kernel/tests/soundness.test.disp` + `lib/kernel/tests/exploits.test.disp`):*
   Checked `:` laws verified by Disp's own kernel (`Val` homomorphisms, `as_apply` identity,
   1-step base dispatch, `with_subst`/`with_eq`/`with_abstract`/`with_quot_sym`/`Later`/`S1`
   walls, `RecordT`/`ADT`/world/`Path` laws), exhaustive `Claim.over = "Proved"` checks of
   3-way base agreement (`E_check_base` / `E_refute_base` / `E_concrete_base`), and adversarial
   regression suites pinning every closed soundness exploit.
2. *Lean 4 (`proofs/lean/SoundEval.lean`):* Init-only (zero Mathlib, zero `sorry`, zero
   custom axioms) proof of concrete machine & `reaches_append_iff`, `asComb_evals_iff`,
   `Val` unforgeability & grounding homomorphism, `strictSubterm_wf` / `lexLt_wf` /
   `lexLt_rtl_wf`, `Derive.cases` covering preservation + Unit/Bool/Nat/List coverings,
   fuel-indexed `sound_eval_all`, validity of every core `Eval -> Eval` map & composition
   (`valid_map_comp`), wall enforcement, total/partial `with_rec`, `valid_as_cut`,
   `global_soundness_pi`, `ext` layers (`valid_usage_ho_comp`, `valid_effect_protocol`,
   `lipschitz_comp`, `valid_bounded_comp`), `no_self_universe`, `drive_type_iff`,
   `check_implies_refute_sweep_none`, worlds, parametricity, and Ring-2 `ObsEval` combinators.
   (Note: the mechanized Lean/Rocq models cover a closed `CoreTy` core; extended features such
   as `Path`/`S1`/`Glue`, mutual `ADT` positivity, and the trusted-former registry are pinned
   in Disp's own test suites.)
3. *Rocq 9 (`proofs/rocq/SoundEval.v`):* Corelib-only, 100% constructive
   (`Closed under the global context` — zero axioms, zero `Admitted`) parallel proof of the
   exact same theorem suite.

== Relationship to Stream Types

Disp's stream layer (`lib/stream.disp`, `lib/claim.disp`) is the dual half of this
architecture: `refute_fn_items` and `refute_stream` (`lib/ext/stream_refute.disp`)
connect refutation to `lib/stream.disp` and `lib/verdict.disp`, separating
`exhausted` (`"Proved"` on finite domains such as `Bool -> Bool` or `FiniteDesc.fn`) from
`spent` (`"Open"` on infinite domains) from a yielded counterexample (`"Refuted"`).

= Open Extensions

Remaining milestones toward `GOALS.md`:
1. *Mechanize extended formers in Lean 4 / Rocq 9:* extend `SoundEval` beyond the closed
   `CoreTy` core to cover `Path`/`S1`/`Glue`, trusted-former dispatch, and mutual `ADT`
   positivity.
2. *Purely operational refuters:* replace `refute_if_yes` fallbacks on higher-order/universe
   formers with independent bounded counterexample searches.
3. *Scoring functions, metered foreign execution, and external optimizer/synthesizer loop*
   generating verified faster `.opt.disp` rewrites from callable specs `T(prog) -> Bool`.
