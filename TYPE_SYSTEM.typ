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
  #raw("lib/kernel/engine/{val,cases,eval,layers,base_steps,protocol}.disp") (barrel #raw("lib/kernel/engine.disp")),
  #raw("lib/kernel/formers/{core,data,universes,extensions}.disp") (barrel #raw("lib/kernel/formers.disp")),
  #raw("lib/kernel/resources.disp"), #raw("lib/kernel/worlds.disp"),
  #raw("lib/kernel/stream_refute.disp"), #raw("lib/kernel/kernel.disp"), and
  #raw("lib/kernel/surface.disp") (opened via #raw("lib/kernel/prelude.disp")), plus
  #raw("lib/worlds/{total,pure,linear,finite}.disp"). Validated across
  #raw("lib/kernel/tests/{bootstrap,callable,guards,kernel,pts,resources,selfcheck,soundness,std,theories,universes,worlds}.test.disp"),
  double-import self-checking (#raw("lib/kernel/tests/selfcheck_types.disp")),
  checked base soundness laws (#raw("lib/kernel/tests/soundness_laws.disp")), the checked standard
  & domain libraries (#raw("lib/std.disp"), #raw("lib/domain.test.disp"), and verified
  #raw("lib/*.opt.disp") overlays), #raw("test/checked.test.ts"), and #raw("test/guards.test.ts").
  Core evaluator-map soundness (including `meta.ext` layers, cumulative universes, and `drive_type`)
  is independently machine-checked in Disp, Lean 4 (#raw("proofs/lean/SoundEval.lean")), and
  Rocq 9 (#raw("proofs/rocq/SoundEval.v")).
]

= Overview & Design Principles

Disp programs are pure binary trees evaluated by a deterministic, Turing-complete tree
calculus (`lib/prelude.disp`, `lib/core/machine.disp`). Following `TYPE_SYSTEM_GOALS.md`, the
type system adheres to five principles:

1. *Meaning is operational refutation.* A type's semantic meaning is defined by running a
   candidate program on concrete trees looking for a counterexample (`pair("Fault", ...)`).
   Members are programs that never fault.
2. *Checking is sound abstract evaluation.* A type checker runs the *same* program inside
   the *same* evaluator upgraded with sound shortcuts over symbolic unknowns. Every
   acceptance (`yes`) must never be refutable by any bounded concrete run.
3. *Types are evaluator maps, not syntax ASTs.* There is no closed grammar of types, no
   central `switch` over type codes, and no custom runtime opcodes. Every type is a
   self-contained callable carrying `(check, assume)` where `assume : Eval -> Eval`
   installs the approved eliminators for an unknown of that type.
4. *One former serves both checking and refuting.* Type formers (`data_t`, `pi_t`,
   `sigma_t`, `eq_t`, `forall_k`, `quot_pi`, `bounded_pi`, `opaque_with_elim`, `usage_pi`,
   `effect_pi`, `sensitive_nat`, `cost_t`) are written once with zero `if (is_refute)`
   branching. Checking (`check_kit`), guarded refuting (`refute_kit`), and the raw machine
   (`concrete_kit`) are instances of the same `Kit` / `ValOps` interface.
5. *Unforgeable boxed symbolic values (`Val`).* Symbolic execution wraps every runtime
   value in a disjoint `Val` representation (`Conc`, `StemV`, `ForkV`, `Sym`). User
   combinator rules can only construct `Conc`/`StemV`/`ForkV` and can never forge a `Sym`
   handle — eliminating sentinel tags, O(N) token scans, and runtime anti-forging guards.

= Substrate & Boxed Symbolic Values (`Val`)

All Disp values are built from the leaf `t`, stems `t(x)`, and forks `t(x, y)` (written
`pair(x, y)`). Execution is modeled explicitly in `lib/core/machine.disp` via small-step
machine states `machine_run(f, x, stack)` and `machine_done(v)` with continuation frames
`fr_to`, `fr_s`, and `fr_res`, accelerated natively by `m_advance`.

== The `Val` Representation & `ValOps` Algebra

Inside `run_ev`, every runtime value is a tagged `Val` discriminated by 1--2 triages with
zero string tags on concrete paths:

- `v_conc(x) := t(x)` — a stem wrapping a guaranteed 100% concrete raw tree (`is_conc` is O(1)).
- `v_stem(c) := pair(t, c)` (collapsing to `v_conc(t(x))` when `c` is `Conc(x)`).
- `v_fork(l, r) := pair(t(t), pair(l, r))` (collapsing to `v_conc(pair(a, b))` when both are `Conc`).
- `v_sym(kind, val) := pair(pair(t, kind), val)` — unforgeable symbolic handle:
  - `v_unk(label) := v_sym("U", label)` — unknown value (argument, split child, abstract parameter).
  - `v_call(f, x) := v_sym("C", pair(f, x))` — neutral call (recursive function, callback, or stuck equality).
  - `v_teq(a) := v_sym("TeqP", a)` — partially applied `tree_eq(a)`.

#invariant("Structural Unforgeability")[
  User programs execute strictly through tree-calculus combinator rules (`leaf`, `stem`, `K`,
  `S`, `triage`), which only ever invoke `v_stem` and `v_fork`. Neither constructor can
  produce `v_sym(...)`, so arbitrary user trees (including first-class types and arbitrary
  data containing any string) pass through `v_conc` with zero scanning and zero possibility
  of forging symbolic handles.
]

The `ValOps` record (`mk_val_ops`) packages the 11 value-representation operations
(`conc`, `to_raw`, `is_conc`, `is_leaf`, `is_stem`, `is_fork`, `stem`, `fork`, `fst`, `snd`,
`child`) with two instances: `boxed_val_ops` (shared by `check_kit` and `refute_kit`) and
`raw_val_ops` (unboxed identity algebra for `concrete_kit` / `E_concrete_base`). `v_conc`
is a verified homomorphism from `raw_val_ops` into `boxed_val_ops` with left inverse
`val_to_raw`.

= The Layered Evaluator Architecture

An evaluator `Eval` is a minimal 4-field record separating *unified Val-dispatched semantic
rules* (stacked by `assume` morphisms via `Eval.on_val` / `on_app` / `Eval.wrap_eq`),
*head substitutions* (`resolve`), *relational equality* (`eq`), and *per-run state* (`ext`,
holding the step cap, threaded resource ledgers, lexically-scoped context, and optional
refute/concrete mode overrides):

```disp
export Record.new("Eval") {
  app     : Tree, // t | t(t) (pruned) | t(sym_map) | pair(sym_map, fn_map)
  resolve : Tree, // t | (v) -> Val (head-resolve `Sym` only)
  eq      : Tree, // (self, a, b) -> "True" | "False" | "Stuck" | Err | Refuse
  ext     : Tree  // t (all defaults) | pair(cap, pair(user_ext, scope))
}
```

Each type installs a single unified handler `(self, fuel, next, f, x, stack, k)` on its
value handle (`Sym` -> `sym_map`, concrete -> `fn_map`), distinguishing normal calls,
triage inspection (`Val.is_triage(f)`), tag checks (`Val.tag_ask(tag)`), single-handle
equality walls (`Val.eq_ask(other)`), unboxing stand-ins (`Val.unbox_ask`), and lazy `S`-tail
forcing (`Val.lazy_arg(b, x)`). When two symbolic `Val`s are applied (`f(x)` with `x != f`),
a targeted argument rule on `x` (e.g. a quotient normalizer or custom eliminator) runs first
and defers (`"Defer"`) to the symbolic head `f`.

== Why `ext` Is Separate from Stacked Rules

Most assumptions are *monotonic rule extensions*: once installed on `E`, handlers in
`E.app`, `E.resolve`, and `E.eq` delegate downward via open recursion (`self` always
points to the outermost evaluator). However, state that *changes across steps* — the hot
step cap (`cap`), threaded resource ledgers (`user_ext`, via `Eval.get` / `Eval.put` /
`Eval.upd`, used by usage ledgers, sensitivity grades, and stateful effect capabilities),
and lexically-scoped slots (`depth`, `sure`, `rec_ctx`, `arg_tys`, and optional `mode`) —
cannot be updated by rebuilding an inner layer without discarding newer layers stacked above
it. Keeping `ext` on the outermost `Eval` lets layers update counters or protocol states in
place while preserving every installed assumption layer, and branching (`each`) gives each
branch an independent snapshot.

== Pure Mode Morphisms (`with_refute`, `with_concrete`)

Symbolic checking (`E_check_base = Eval.new(t, t, base_eq, t)`), guarded refutation
(`E_refute_base(n) = with_refute(n, E_check_base)`), and direct concrete evaluation
(`E_concrete_base = with_concrete(E_check_base)`) all share the exact same 4-field `Eval`
representation and `Eval -> Eval` morphism algebra. Check mode is the zero-overhead default
(`Eval.mode(E) == t`), while `with_refute(n)` and `with_concrete` install `refute_run` /
`refute_quantify(n)` and `concrete_run` as pure `Eval -> Eval` morphisms.

== Core Execution Loop (`Eval.run`)

`Eval.run` is a continuation-passing loop over `Val`-boxed machine states:
1. If `m0` is `Eval.ret(v, stack)`, deliver `v` onto `stack` via `Eval.deliver_m`; otherwise
   settle free leaf/stem builds via `Eval.settle_m`.
2. If finished, invoke continuation `k(E, fuel, next, result)`.
3. If `E.app` is pruned (`t(t)`), succeed immediately (or reject in a `sure` family check);
   if `fuel == 0`, return `"Out of fuel"`.
4. If `Lazy` (an S-combinator's first result is a symbolic `Val` that may discard its
   argument if K-shaped), query `v`'s unified handler with `Val.lazy_arg(fb, fx)`
   (allowing `with_split` to split before forcing).
5. Otherwise, if `Eval.cap(E)` is `pair("Cap", n)`, abort with `pair("Fault", "slow")` at
   `n == 0` or decrement `n` in `meta`, and dispatch through `E.app`: symbolic heads via
   `sym_map` (arg tiebreak before head), concrete `K`/`S`/`shape_id`/triage via `fn_map`
   only when `is_fork(E.app)` (otherwise direct fast path), and triage-on-sym via `sym_map`.

In `refute_kit`, `refute_run` accelerates any top-level concrete call (`m_stack.is_nil`
and both resolved `rf` and `rx` satisfy O(1) `is_conc`) directly through Rust-native
`m_advance`.

== Result Outcomes: `yes`, `"Fault"`, and Non-Fault Refusals

A crucial distinction makes checking conservative without causing false refutations:
- `done(fuel) := pair("Yes", fuel)` — branch succeeded.
- `pair("Fault", witness)` — a definite type violation (returned as a counterexample by
  `refute_at` and rejected by `why`).
- Plain string messages (`"Out of fuel"`, `"Out of depth"`, `"Inspects abstract type"`,
  `"Compares abstract type"`, `"Non-decreasing recursive call"`) — rejected by
  `why`/`accepts`, treated as *inconclusive* (`nothing`) by `refute_at` so a valid member
  is never falsely refuted.

= Callable Types & Stratified Universes

Every built-in type is a self-contained callable tree (Goal 4 of `TYPE_SYSTEM_GOALS.md`)
carrying its universe level `lvl`, `data`, and `(chk_fn, asm_fn)` payload via tree
calculus's S-combinator rule:
```disp
mk_type_v_at(lvl, data, chk_fn, asm_fn) :=
  t(drive_stem, t(t, pair(lvl, pair(data, pair(chk_fn, asm_fn)))))
```
- *Direct invocation `T(v) -> Bool`:* Applying `T` to any value `v` reduces in two steps to
  `drive_type(v, pair(lvl, pair(data, pair(chk_fn, asm_fn))))`, running `T`'s checker on
  `v_conc(v)` and returning `true` or `false` (`Nat(3) = true`, `(Nat -> Nat)(succ) = true`).
  Inside `run_ev`, `mk_base_s_step` intercepts `drive_type` to run checks inside the active
  symbolic `Eval` while enforcing parametricity walls (`wall_check`) and enabling
  path-sensitive `if (T(x))` narrowing in `mk_base_tri_tok_step`.
- *O(1) shortcut & unrecognized predicate fallback (`check_of` / `assume_of`):* Enclosing
  formers recognize `T.fst == drive_stem && k_shaped(T.snd)` in O(1) to extract
  `(check, assume)`. Any unrecognized plain predicate `P` (such as raw `NatP`, `is_leaf`,
  or a tree-grammar recognizer) still works automatically by calling `P(v)` and deriving
  cases via `with_data` (falling back to `with_fact`).
- *Stratified cumulative universes (`universe_t(i)` / `Type_0 : Type_1 : Type_2`):*
  `Type_i` lives at level `i + 1`, accepts any well-formed `mk_type` at level `<= i`
  (cumulativity), and rejects `Type_i : Type_i` and non-type values (`Type_0(42) = false`).
  `Pi` routes `{A : Type_i} -> ...` to `forall_at(i, ...)` (level `i + 1`), tagging `A`
  with cumulative `Univ(i)` and answering `type_level(A) = i` cleanly.

The `backing` parameter unifies checking and refuting without mode flags:
- `backing == "None"` (*symbolic mode*): `u` stands for an arbitrary member of `T`.
  `assume` installs symbolic elimination layers (case splitting, abstract barriers,
  equality rules, callback contracts).
- `backing == pair("Some", c_v)` (*concrete refuting mode*): `u` wraps a concrete candidate
  `c_v` drawn from `tried(n)`. First-order data formers check membership with fueled
  `try_call` and either substitute `u -> c_v` or `prune_ev(E)`; higher-order formers
  (`pi_t`, `sigma_t`, `ListT`) wrap `c_v` in a contract layer that validates inputs and
  prunes bad outputs on demand.

= Core `Eval -> Eval` Assumption Layers & Cut (`as`)

Every assumption layer is a standalone `Eval -> Eval` combinator:

- *`with_subst(u, val, E)`* — extends `E.resolve` to map `u -> E.resolve(val)`.
- *`with_fact(cf, cx, ans, E)`* — intercepts `cf(cx)` and delivers `ans` (used by
  `refine_t` and `if`-branch path sensitivity in `mk_base_tri_tok_step`).
- *`with_eq(a, b, E)`* — extends `E.eq` with symmetric, acyclic downward transitivity for
  `a == b`; when either resolved side is a bare unknown `"U"` passing the occurs check,
  also installs `with_subst` so downstream evaluation rewrites it automatically. Together
  with `base_eq`'s O(1) `Conc` fast-path and `v_call` congruence rules, this provides
  reflexivity, symmetry, transitivity, and congruence for concrete and abstract functions.
- *`with_data(pred_v, u, E)`* — intercepts `pred_v(u)` to return `v_true`, and intercepts
  any non-identity `triage` (or lazy S-frame) touching `u`: calls `Derive.for(pred_v, u)`
  to derive constructor shapes by symbolically running `pred_v` on a fresh probe,
  decrements `depth`, and forks evaluation across every constructor branch via `each`,
  installing `with_subst(u, shape)` and recursive `with_data` on every sub-unknown.
- *`with_tree_sym(u, E)`* — direct 3-way structural split (`leaf | stem(c) | fork(l, r)`)
  for `TreeT`, avoiding `derive_cases`.
- *`with_abstract(tag, u, E)`* — seals `u` behind a parametricity wall: applying `u` or
  triaging `u` produces `pair("Fault", ...)`, comparing `u` via `==` returns `Err`, and
  `E.has_tag(tag, u)` answers `true` when tags match under `E.eq`.
- *`with_abs_type(u, real_v, E)`* — seals a universally quantified *type parameter* `X` in
  `forall_k`: blocks applying, triaging, and comparing `X` in user code (via non-fault
  refusals), while registering `u -> real_v` in `ev_unbox` for polymorphic instantiation.
- *`with_elim(elim_fn, elim_ty, R, u, E)`* — approves calling `elim_fn(u)` on an opaque
  handle only after verifying `elim_fn : elim_ty` (with step cap paused), then returning a
  fresh unknown assumed at `R`.
- *`with_sigma_sym` / `with_list_sym`* — lazily split unknown pairs `(a, b)` (evaluating
  dependent family `fam(a)` under `sure = true`) and container lists `[] | hd :: tl`.
- *`with_quot_sym(A, norm, q, E)`* — approves *only* `norm(q)` (returning a fresh `r : A`)
  and faults on raw triage or direct `==` on `q`, enforcing representation independence
  modulo `norm`.
- *`with_rec(subj, T_v, orig0, mode, E)`* — arms a `fix` function after unfolding its first
  call, answering recursive calls via an unknown of `T_v` (outside `sure` contexts). See
  @sec:termination for the structural decrease guard.
- *Cut combinator `as(T, f)` (replacing lemma tables & certificates):*
  `as(T, f) := t(t(as_apply), t(t, pair(T, f)))` (`as_apply := {x, p} => p.snd(x)`) is a
  pure tree-calculus normal form whose runtime application `as(T, f)(x)` reduces cleanly to
  `f(x)` with zero sentinels. Inside `mk_base_s_step` (checking mode), `as(T, f)(arg)`
  verifies `f : T` via the canonical callable `T(f)` (sharing the exact `(T, f)` hash-consed
  apply-memo entry with `check_all`, `accepts`, and N-argument tail calls) and abstracts `f`
  at `T` for the call, falling back to regular subtree typechecking when `T`/`f` are
  symbolic or non-callable.

= Composable Type Formers & Recreated Type Theories

All type formers compose purely from their sub-types' `(check, assume)` pairs:

#figure(
  table(
    columns: 3,
    stroke: 0.4pt + gray,
    align: left,
    inset: 6pt,
    [*Former*], [*Semantics (`check` / `assume`)*], [*Type Theory / Capability*],
    [`AnyT`, `TreeT`, `EmptyT`, `UnitT`], [Trivial accept/reject; `TreeT` splits 3-way; `EmptyT.assume` prunes], [Top, Raw Trees, Bottom, Unit],
    [`data_t(p)`], [Check `p(v) == true`; assume via `with_data(p)` / fueled `try_call`], [Inductive base types (`Nat`, `Bool`, `data_desc`)],
    [`pi_t(A, fam)`, `fn_t(A, B)`], [Quantify `arg : A`, run `f(arg) : fam(arg)`; N-arg tail-call memo; assume checks domain & mints `v_call(g, rx)`], [STLC, LF, dependent functions, higher-order callbacks],
    [`partial_pi`, `partial_fn`, `fn_lazy_t`], [Scott/step-indexed induction for general recursion; K-shaped skip-preserving functions], [Partial correctness & lazy functions],
    [`sigma_t(A, fam)`, `pair_t(A, B)`], [Checks fork `(a, b)` with `a : A`, `b : fam(a)`; splits pair lazily], [Dependent pairs, existential specs],
    [`refine_t(A, p)`], [Checks `A` then `p(v) == true`; assumes `A` + `with_fact(p, u, true)`], [Refinement / Liquid-style types],
    [`the_t(A, target)`], [Checks `A` and `E.eq(v, target) == "True"`; assumes `with_eq`], [Singleton types],
    [`eq_t(a, b)`], [Inhabited by `t` when `E.eq(a, b) == "True"`; assumes `with_eq(a, b)`], [Proof-irrelevant propositional equality],
    [`ListT(A)`], [Container list checking elementwise `A`; splits `[]` / `hd :: tl`], [Higher-order containers (`ListT(NN)`)],
    [`abs_t(tag)`, `forall_k_at`, `erased_forall`], [Mints `k`-ary abstract type operator `X_real` behind opaque `X_unk`; erased implicit `∀`], [System F (`k=0`), System F-$omega$ / CoC (`k >= 1`), implicit `∀`],
    [`quot_t`, `quot_pi`, `quot_fn`], [Check: `with_quot_sym` barrier; Refute: `f(q) == f(norm(q))` or searches `q2` with `norm(q2) == norm(q)`], [Set-level quotients modulo arbitrary normalizers],
    [`opaque_with_elim(A, fn, R)`], [Verifies `fn : fn_t(A, R)` before approving `fn(u)` on opaque `A`], [Abstract data types with verified eliminators],
    [`bounded_pi(A, fam, bound)`], [Disables `with_rec`; runs `f(arg)` under `Cap(lim)` with oracle-step accounting], [Step-bounded totality & complexity bounds],
    [`usage_pi` (`affine_fn`, `linear_fn`, `graded_fn`)], [Tracks eliminations + stack/result occurrences via `meta.ext` (`min..max`)], [Substructural, affine, linear & graded types],
    [`effect_pi` / `effect_fn`], [Runs protocol transitions & postconditions in `meta.ext` in both checking & refuting], [Stateful capabilities, linear protocols, effect budgets],
    [`sensitive_nat(r, Nat, add)`], [Tracks per-value sensitivity grades in `meta.ext`; refutes concrete `(x, y)` pairs], [Reed & Pierce Fuzz sensitivity types],
    [`cost_t(Nat, A, B)`], [Pairs `bound : A -> Nat` with `f : bounded_t(A, B, bound)`], [Self-carrying step-bounded functions],
    [`universe_t(i)` (`Type_0`, `Type_1`, ...)], [Validates `is_type_val` with `type_level <= i`; cumulative `Univ(i)` tags], [Stratified cumulative universe hierarchy],
  ),
  caption: [Complete set of composable type formers in `lib/kernel/{formers,resources}.disp`.],
)

From these formers alone, `lib/kernel/pts.test.disp` reconstructs without extra primitives:
- *Lambda Cube:* STLC (`compose`, rejecting `{x} => x(x)`), System F (`church_nat`,
  `church_plus`, `church_bool`), type operators (`twice_op`), LF (`pi_t` over families),
  System F-$omega$ (`pair_op`, `poly_op`), $lambda P 2$ (`eq_base`, `trans_base`),
  $lambda P underline(omega)$, and a predicative Calculus of Constructions (Leibniz
  symmetry `sym_any`, from a hypothesis over level-1 predicates, and its negative converse;
  the impredicative statement is rejected).
- *System T:* `nat_iter`, `plus_t`, `times_t`, and higher-order Ackermann `ack_t`.
- *MLTT:* `nat_ind`, `transport_nat`, inductive proofs (`plus_zero_direct`, `append_empty`,
  `flip_twice`), existential specs (`double_proof`), and generic algebraic data types via
  an 18-line `data_desc` compiler (`BoolD`, `ListD`, `TreeD`, `len_d`, `append_d`, `size_d`).

= Termination & Totality <sec:termination>

Under partial `partial_pi`, `with_rec` is sound for *partial correctness* (any terminating
concrete run finishes its recursive call in strictly fewer steps), so an infinite loop
`spin` passes `partial_pi(Nat, {_n} => EmptyT)`. For total type theories (MLTT / CoC
proofs), `pi_t` must also reject non-terminating recursion while still accepting
structurally recursive definitions.

== Lexicographic Strict-Subtree Termination

Because `with_data`, `with_list_sym`, `with_tree_sym`, and `with_sigma_sym` rewrite split
unknowns via `with_subst`, `deep_resolve(self, orig)` already holds the exact constructor
tree into which an initial argument `orig` has been refined (e.g. `pair(t, n')` for `Nat`,
`pair(hd, tl)` for `ListT`, `pair(1, [l, r])` for `TreeD`).

Define `strict_subterm(x, y)` to hold iff `x` appears strictly inside `y` by descending
*only* through real constructors (`Conc` / `StemV` / `ForkV`), *never* into `Sym` nodes.

#invariant("Subtree Well-Foundedness")[
  Because `strict_subterm` never descends through `Sym`, if `strict_subterm(x, y)` holds
  symbolically then for *every* concrete grounding $rho$, $rho(x)$ is a strict subtree of
  $rho(y)$, so $"size"(rho(x)) < "size"(rho(y))$ in $NN$. Both LTR and RTL lexicographic
  orders `lex_lt` over fixed-length argument tuples are proved well-founded in Lean 4
  (`lexLt_wf`, `lexLt_rtl_wf`) and Rocq 9 (`lexLt_wf`, `lexLt_rtl_wf`).
]

When checking a `fix` function under total `pi_t`, the evaluator tracks the active
quantified argument list `(orig_1, orig_2, ...)` and guards recursive calls
lexicographically (LTR first, falling back to RTL if needed), rejecting non-decreasing or
oscillating recursion with `"Non-decreasing recursive call"`. Explicitly partial functions
remain available via `partial_pi` / `partial_fn`, and fixed cost bounds remain available via
`bounded_pi` / `bounded_t`.

= Surface Syntax Integration & Verified Rewrites

Disp's module driver (`src/elab/driver.ts`, `src/elab/vocab.ts`) decouples surface syntax
from any particular kernel through a small scope protocol implemented in
`lib/kernel/surface.disp` (re-exported by `lib/kernel/prelude.disp`):

- *Binder desugaring (`Pi`):* `{x : A} -> B` desugars to `Pi(A, {x} => B)` and `A -> B`
  to `Pi(A, {_} => B)`. Currying `Pi` on `A` lets closed domains fold at compile time,
  routing `Pi(Type_i, fam)` to `forall_at(i, fam)` and `Pi(TypeFam, fam)` to
  `forall_k_at(0, 1, fam)`.
- *Memoized module verification (`check_module` / `check_all`):* Whenever a non-`raw` `use`d
  module has `check_module`, `make_record`, `list_const`, and `true` in scope, the driver
  invokes `check_module([(name, typ), ...], make_record(names, vals))`. `check_all` checks
  every annotated export independently via canonical `T(v)`, sharing apply-memo entries
  directly with `as(T, f)`, N-argument tail calls, and barrel re-exports with zero
  certificate plumbing.
- *Declaration guard protocol & verified `.opt.disp` rewrites:* `lib/kernel/surface.disp`
  provides the declaration protocol (`default_guard`, `freeze`, `base`, `let`, `sig`,
  `guard`, `given`) and relation-generic rewrite guards (`rel_guard`, `equiv_guard`,
  `fn_equiv_guard`, `fn2_equiv_guard`, `fn3_equiv_guard`). A guarded export can only be
  rebound by supplying `{ new := fast; proof := pf }` that passes `check_all` against
  `rel(old, new)`. Verified overlays (`lib/nat.opt.disp`, `lib/list.opt.disp`,
  `lib/growth.opt.disp`, `lib/kernel/verified_opt.opt.disp`) upgrade specs in place.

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

1. *Disp (`lib/kernel/tests/soundness_laws.disp` + `lib/kernel/tests/soundness.test.disp`):*
   35 checked `:` laws verified by Disp's own kernel (`ValOps` homomorphisms, `as_apply`
   identity, 1-step base dispatch, `with_subst`/`with_eq`/`with_abstract`/`with_quot_sym`
   walls) plus exhaustive `Claim.over = "Proved"` checks of 3-way base agreement
   (`E_check_base` / `E_refute_base` / `E_concrete_base`), `as` concrete identity,
   fuel-indexed `sound_eval_at` across all evaluator maps, and `raw_strict_subterm` size
   monotonicity.
2. *Lean 4 (`proofs/lean/SoundEval.lean`):* Init-only (zero Mathlib, zero `sorry`, zero
   custom axioms) proof of concrete machine & `reaches_append_iff`, `asComb_evals_iff`,
   `Val` unforgeability & grounding homomorphism, `strictSubterm_wf` / `lexLt_wf` /
   `lexLt_rtl_wf`, `derive_cases` covering preservation + Unit/Bool/Nat/List coverings,
   fuel-indexed `sound_eval_all`, validity of every core `Eval -> Eval` map & composition
   (`valid_map_comp`), wall enforcement, total/partial `with_rec`, `valid_as_cut`,
   `global_soundness_pi`, `meta.ext` layers (`valid_usage_ho_comp`, `valid_effect_protocol`,
   `lipschitz_comp`, `valid_bounded_comp`), `no_self_universe`, `drive_type_iff`, and
   `check_implies_refute_sweep_none`.
3. *Rocq 9 (`proofs/rocq/SoundEval.v`):* Corelib-only, 100% constructive
   (`Closed under the global context` — zero axioms, zero `Admitted`) parallel proof of the
   exact same theorem suite.

== Relationship to Stream Types

Disp's stream layer (`lib/stream.disp`, `lib/claim.disp`) is the dual half of this
architecture: `refute_fn_items` and `refute_stream` (`lib/kernel/stream_refute.disp`)
connect refutation to `lib/core/stream.disp` and `lib/core/verdict.disp`, separating
`exhausted` (`"Proved"` on finite domains such as `Bool -> Bool` or `finite_fn`) from
`spent` (`"Open"` on infinite domains) from a yielded counterexample (`"Refuted"`).

= Open Extensions

Remaining milestones toward `GOALS.md`:
1. *Higher-order `assume` for resource, cost, and implicit formers* (`usage_pi`,
   `sensitive_nat`, `bounded_pi`, `cost_t`, `erased_forall`), plus first-class `CheckM`
   effect handlers and composable world policies (`lib/kernel/worlds.disp`).
2. *First-class algebraic data declarations (`data`)* generating constructors, predicates,
   eliminators, and pre-proved covering cases directly, plus inline ascription sugar and
   structured `why` failure diagnostics.
3. *Higher-dimensional equality (HoTT):* proof-relevant `Path(A, a, b)` alongside set-level
   `Eq`, computational transport along equivalences, function extensionality, and higher
   inductive types generalizing `quot_t`.
4. *Scoring functions, metered foreign execution, and external optimizer/synthesizer loop*
   generating verified faster `.opt.disp` rewrites from callable specs `T(prog) -> Bool`.
