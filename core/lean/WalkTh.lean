/-
  Disp Verified Core: Shared Parameterized Certificate Walker Proofs (Lean 4)
  ===========================================================================
  Generic soundness and transitive import-policy proofs for `cert_walk_th`,
  shared by `Proofs.lean` (`core/kernel.disp`), `ExtProofs.lean`
  (`core/power_kernels.disp`), and `MinProofs.lean` (`core/min_kernel.disp`),
  with zero dependency on `KernelTree`, `MinTree`, or `Store`.
-/
import Tree
import Lift

namespace DispCore
namespace WalkTh

abbrev askAllowed : Tree := .leaf
abbrev askLe : Tree := .fork .leaf askAllowed
abbrev askCheck : Tree := .fork .leaf askLe
abbrev askAssume : Tree := .fork .leaf askCheck

abbrev fst (p : Tree) : Tree := triT Tree.leaf (fun x => x) (fun l _ => l) p
abbrev snd (p : Tree) : Tree := triT Tree.leaf (fun x => x) (fun _ r => r) p
abbrev isStem (v : Tree) : Tree :=
  triT (Tree.stem Tree.leaf) (fun _ => Tree.leaf) (fun _ _ => Tree.stem Tree.leaf) v
abbrev certTy (c : Tree) : Tree := fst (snd (snd c))
abbrev certVal (c : Tree) : Tree := fst (snd (snd (snd c)))

theorem when_true {c a : Tree} (h : selT c a (Tree.stem Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ a = Tree.leaf := by
  cases c with
  | leaf => exact ⟨rfl, h⟩
  | stem | fork => exact Tree.noConfusion h

theorem when_some {c a : Tree} (h : isStem (selT c a Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ isStem a = Tree.leaf ∧ selT c a Tree.leaf = a := by
  cases c with
  | leaf => exact ⟨rfl, h, rfl⟩
  | stem | fork => exact Tree.noConfusion h

/-- What environments and accepted claims mean, as preserved by a theory's answers. -/
structure TheoryModel (emptyEnv : Tree) (ask : Tree → Tree → Tree) where
  Inv : Tree → Prop
  ClaimOk : Tree → Tree → Tree → Prop
  empty : Inv emptyEnv
  check : ∀ {mode env T v pf}, ask askAllowed mode = .leaf → Inv env →
    ask askCheck (.fork mode (.fork env (.fork T (.fork v pf)))) = .leaf → ClaimOk mode T v
  assume : ∀ {mode env dep}, ask askLe (.fork (fst dep) mode) = .leaf → Inv env →
    ClaimOk (fst dep) (certTy dep) (certVal dep) → Inv (ask askAssume (.fork env dep))

/-- Transitive dependency path through certificate import lists. -/
inductive ImportPath (rowHas : Tree → Tree → Tree) : Tree → Tree → Prop where
  | here (m) : ImportPath rowHas m m
  | step {row deps T v pf dep dst}
      (edge : rowHas deps dep = Tree.leaf)
      (path : ImportPath rowHas dep dst) :
      ImportPath rowHas (.fork row (.fork deps (.fork T (.fork v pf)))) dst

/-- Structural unfolding equations satisfied by `cert_walk_th_m` in both kernels. -/
structure WalkSpec (emptyEnv : Tree) (ask : Tree → Tree → Tree) (walk : Tree → Tree → Tree) : Prop where
  dep_leaf : ∀ mode env, isStem (walk (.stem (.fork mode env)) .leaf) = .leaf →
    fst (walk (.stem (.fork mode env)) .leaf) = env
  dep_stem : ∀ mode env x, isStem (walk (.stem (.fork mode env)) (.stem x)) ≠ .leaf
  cert_shape : ∀ c, walk .leaf c = .leaf →
    ∃ mode deps T v pf, c = .fork mode (.fork deps (.fork T (.fork v pf)))
  on_cert : ∀ mode deps T v pf,
    let list := walk (.stem (.fork mode emptyEnv)) deps
    walk .leaf (.fork mode (.fork deps (.fork T (.fork v pf)))) =
      selT (ask askAllowed mode) (selT (isStem list)
        (ask askCheck (.fork mode (.fork (fst list) (.fork T (.fork v pf)))))
        (.stem .leaf)) (.stem .leaf)
  on_cons : ∀ mode env dep rest,
    walk (.stem (.fork mode env)) (.fork dep rest) =
      selT (selT (ask askLe (.fork (fst dep) mode)) (walk .leaf dep) (.stem .leaf))
        (walk (.stem (.fork mode (ask askAssume (.fork env dep)))) rest) .leaf

section Walk
variable {emptyEnv : Tree} {ask : Tree → Tree → Tree} {walk : Tree → Tree → Tree}

/-- An accepted certificate has five fields, an allowed mode, checked imports, and a checked claim. -/
theorem walk_cert (ws : WalkSpec emptyEnv ask walk) {c} (ok : walk .leaf c = .leaf) :
    ∃ mode deps T v pf, c = .fork mode (.fork deps (.fork T (.fork v pf))) ∧
      ask askAllowed mode = .leaf ∧
      isStem (walk (.stem (.fork mode emptyEnv)) deps) = .leaf ∧
      ask askCheck (.fork mode (.fork
        (fst (walk (.stem (.fork mode emptyEnv)) deps))
        (.fork T (.fork v pf)))) = .leaf := by
  obtain ⟨mode, deps, T, v, pf, e⟩ := ws.cert_shape c ok
  subst e
  rw [ws.on_cert] at ok
  obtain ⟨allowed, rest⟩ := when_true ok
  obtain ⟨imports, checked⟩ := when_true rest
  exact ⟨mode, deps, T, v, pf, rfl, allowed, imports, checked⟩

/-- An accepted import list admits its head, checks it, and extends the environment by it. -/
theorem walk_import (ws : WalkSpec emptyEnv ask walk) {mode env dep rest}
    (ok : isStem (walk (.stem (.fork mode env)) (.fork dep rest)) = .leaf) :
    let next := walk (.stem (.fork mode (ask askAssume (.fork env dep)))) rest
    ask askLe (.fork (fst dep) mode) = .leaf ∧ walk .leaf dep = .leaf ∧
      isStem next = .leaf ∧
      walk (.stem (.fork mode env)) (.fork dep rest) = next := by
  rw [ws.on_cons] at ok ⊢
  obtain ⟨hc, ht, e⟩ := when_some ok
  exact ⟨(when_true hc).1, (when_true hc).2, ht, e⟩

/-- Soundness of `cert_walk_th` for any model of its theory. -/
theorem cert_walk_th_sound (ws : WalkSpec emptyEnv ask walk)
    (M : TheoryModel emptyEnv ask) (node : Tree) :
    (walk .leaf node = .leaf →
      M.ClaimOk (fst node) (certTy node) (certVal node)) ∧
    ∀ mode env, M.Inv env →
      isStem (walk (.stem (.fork mode env)) node) = .leaf →
      M.Inv (fst (walk (.stem (.fork mode env)) node)) := by
  induction node using payloadInd with
  | leaf =>
    refine ⟨fun h => ?_, fun mode env he h => ?_⟩
    · obtain ⟨_, _, _, _, _, e⟩ := ws.cert_shape .leaf h
      exact Tree.noConfusion e
    · rw [ws.dep_leaf mode env h]
      exact he
  | stem x _ =>
    refine ⟨fun h => ?_, fun mode env _ h => absurd h (ws.dep_stem mode env x)⟩
    obtain ⟨_, _, _, _, _, e⟩ := ws.cert_shape (.stem x) h
    exact Tree.noConfusion e
  | fork l r il ir ideps _ =>
    constructor
    · intro h
      obtain ⟨_, _, _, _, _, e, allowed, imports, checked⟩ := walk_cert ws h
      cases e
      exact M.check allowed (ideps.2 _ _ M.empty imports) checked
    · intro mode env he h
      obtain ⟨le, checked, rest, e⟩ := walk_import ws h
      rw [e]
      exact ir.2 _ _ (M.assume le he (il.1 checked)) rest

/-- Every listed import is admitted by the importer's mode and is itself accepted. -/
theorem walk_dep (ws : WalkSpec emptyEnv ask walk) {rowHas : Tree → Tree → Tree}
    (rowHas_mem : ∀ deps dep, rowHas deps dep = .leaf →
      match deps with | .fork hd tl => hd = dep ∨ rowHas tl dep = .leaf | _ => False)
    {mode deps dep} (edge : rowHas deps dep = .leaf) : ∀ {env},
    isStem (walk (.stem (.fork mode env)) deps) = .leaf →
    ask askLe (.fork (fst dep) mode) = .leaf ∧ walk .leaf dep = .leaf := by
  induction deps with
  | leaf | stem => exact False.elim (rowHas_mem _ dep edge)
  | fork hd tl _ ih =>
    intro env ok
    obtain ⟨le, checked, rest, _⟩ := walk_import ws ok
    rcases rowHas_mem (.fork hd tl) dep edge with rfl | tail
    · exact ⟨le, checked⟩
    · exact ih tail rest

/-- A property of modes that imports inherit holds along every import path. -/
theorem cert_walk_th_policy (ws : WalkSpec emptyEnv ask walk) {rowHas : Tree → Tree → Tree}
    (rowHas_mem : ∀ deps dep, rowHas deps dep = .leaf →
      match deps with | .fork hd tl => hd = dep ∨ rowHas tl dep = .leaf | _ => False)
    {Safe : Tree → Prop}
    (inherit : ∀ {dep mode}, ask askLe (.fork dep mode) = .leaf → Safe mode → Safe dep) {m dst}
    (path : ImportPath rowHas m dst) (ok : walk .leaf m = .leaf)
    (safe : Safe (fst m)) : Safe (fst dst) := by
  induction path with
  | here => exact safe
  | step edge _ ih =>
    obtain ⟨_, _, _, _, _, e, _, imports, _⟩ := walk_cert ws ok
    cases e
    obtain ⟨le, checked⟩ := walk_dep ws rowHas_mem edge imports
    exact ih checked (inherit le safe)

end Walk
end WalkTh
end DispCore
