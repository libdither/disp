# Final Type System: Next Steps

**Status:** The evaluator-map type system is Disp's sole live kernel at [`lib/kernel/`](lib/kernel/):
- [`lib/kernel/engine.disp`](lib/kernel/engine.disp) — core layered 11-field `Eval` / 16-field `Kit` engine with extensible keyed `meta.ext` state, structural & lexicographic termination (LTR + RTL fallback), Scott induction for `PartialFn`, `ev_on_*` layer combinators, and Goal-4 callable types (`T(v) -> Bool` with O(1) `drive_stem` recognition and plain-predicate fallback).
- [`lib/kernel/formers.disp`](lib/kernel/formers.disp) — composable type formers (`data_t`, `pi_t`, `sigma_t`, `refine_t`, `the_t`, `eq_t`, `ListT`, `forall_k_at`, `quot_t`, `opaque_with_elim`, `bounded_pi`, `erased_forall`) and stratified cumulative universes (`Type_0 : Type_1 : Type_2 : ...`, preventing Girard-style self-membership).
- [`lib/kernel/resources.disp`](lib/kernel/resources.disp) — `meta.ext`-based substructural, sensitivity, stateful effect protocol, and self-carrying cost formers (`AffineFn`, `LinearFn`, `GradedFn`, `SensitiveNat`, `EffectFn`, `Cost`).
- [`lib/kernel/stream_refute.disp`](lib/kernel/stream_refute.disp) — stream-backed refutation (`refute_stream`, `refute_verdict`, `refute_fn_verdict`, `eq_finite_verdict`, `finite_t`, `finite_fn`) separating `"Proved"` (finite domain exhausted) from `Refuted(c)` from `"Open"` (budget spent).
- [`lib/kernel/kernel.disp`](lib/kernel/kernel.disp), [`lib/kernel/surface.disp`](lib/kernel/surface.disp), & [`lib/kernel/prelude.disp`](lib/kernel/prelude.disp) — public entrypoints (`why`, `accepts`, `certify`, `check_certified`, `refute_at`), surface `:` vocabulary, `check_module`, declaration guards, and verified `.opt.disp` rewrite guards.
- Checked standard & domain libraries (`lib/std.disp`, `lib/cmp.disp`, `lib/option.disp`, `lib/result.disp`, `lib/nat.disp`, `lib/list.disp`, `lib/verdict.disp`, `lib/machine.disp`, `lib/trees.disp`, `lib/growth.disp`, `lib/stream.disp`, `lib/claim.disp`, plus verified `*.opt.disp` overlays) and kernel suites (`lib/kernel/{kernel,pts,resources,callable,universes,soundness,theories,guards,std}.test.disp` + `test/checked.test.ts` + `test/guards.test.ts`).
- Legacy prototypes and the older `judge` / `confirm.disp` stack are retired under [`archive/live-kernel/`](archive/live-kernel/), [`archive/provenance-kernel/`](archive/provenance-kernel/), [`archive/type-system-goals/`](archive/type-system-goals/), and [`archive/judge/`](archive/judge/).

See [`TYPE_SYSTEM.typ`](TYPE_SYSTEM.typ) for the full specification. Remaining milestones:

---

## 1. Higher-dimensional equality (HoTT / computational paths)

**Why it matters:** Today `eq_t(a, b)` is proof-irrelevant: every inhabitant is just the leaf `t`, and transport is the identity `{_e, d} => d`. To reach [`GOALS.md`](GOALS.md)'s target ("dependently typed or strictly more powerful, i.e. HoTT"), equality proofs must carry computational content (distinct paths between the same endpoints, groupoid laws, function extensionality, and univalence / transport along equivalences).

**Design:**
- Allow `eq_t` (or a sibling `path_t(A, a, b)`) to carry real witness terms instead of forcing `UnitT` (`t`).
- Upgrade `with_eq` / `transport` so rewriting along a path witness records or applies its computational action (equivalence forward/backward maps) rather than silently aliasing terms.
- Add higher inductive type (HIT) descriptions where a data former carries both point constructors and path constructors (generalizing `quot_t` from set-level quotients to higher quotients).

---

## 2. Full mechanized step-indexed soundness simulation

**Why it matters:** Base combinator dispatch agreement (`K`, `S`, `triage`, `tree_eq`) and finite-domain covering laws are now proved exhaustively inside disp (`lib/kernel/soundness.test.disp`). Lifting soundness to all infinite trees and arbitrary run lengths still requires a full step-indexed simulation proof.

**Design:**
- Formalize the branching, multi-step covering relation for each `Eval -> Eval` layer (`with_subst`, `with_fact`, `with_eq`, `with_data`, `with_abstract`, `with_abs_type`, `with_elim`, `with_rec`, `with_quot_sym`, `with_usage`, `effect_pi`, `bounded_pi`, `drive_type`) against concrete `m_advance` runs by outer induction on step budget `k` (initially on paper / external proof assistant, and ultimately bootstrapped inside disp).
