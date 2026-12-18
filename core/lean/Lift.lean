/-
  Disp Verified Seed (`T_0`): rules used by the generated lifting (`SeedLift.lean`)
  ================================================================================
  `selT` and `triT` are the host-side readings of a triage node; the `evals_*` rules
  below, with the ones in `Tree.lean`, are every step the generated derivations take.
-/
import Tree

namespace DispCore

/-- `if c is leaf then a else b`: a triage whose stem and fork arms ignore their arguments. -/
def selT (c a b : Tree) : Tree :=
  match c with
  | Tree.leaf => a
  | _ => b

/-- General triage on `x`. -/
def triT (l : Tree) (s : Tree → Tree) (b : Tree → Tree → Tree) (x : Tree) : Tree :=
  match x with
  | Tree.leaf => l
  | Tree.stem c => s c
  | Tree.fork u w => b u w

theorem evals_I (x : Tree) :
    EvalsTo (Tree.fork (Tree.fork Tree.leaf Tree.leaf) Tree.leaf) x x := by
  cases x with
  | leaf => exact evals_triage_leaf _ _ _
  | stem c => exact evals_triage_stem (evals_leaf c)
  | fork u v => exact evals_triage_fork (evals_leaf u) (evals_stem u v)

theorem evals_sel (l e x : Tree) :
    EvalsTo (Tree.fork (Tree.fork l (Tree.fork Tree.leaf e))
      (Tree.fork Tree.leaf (Tree.fork Tree.leaf e))) x (selT x l e) := by
  cases x with
  | leaf => exact evals_triage_leaf _ _ _
  | stem c => exact evals_triage_stem (evals_K e c)
  | fork u v => exact evals_triage_fork (evals_K _ u) (evals_K e v)

theorem evals_sel_app {c a b x ra rb : Tree}
    (ha : EvalsTo a x ra) (hb : EvalsTo b x rb) :
    EvalsTo (selT c a b) x (selT c ra rb) := by
  cases c with
  | leaf => exact ha
  | stem _ => exact hb
  | fork _ _ => exact hb

theorem evals_triT {l s b x : Tree} {sf bf1 : Tree → Tree} {bf : Tree → Tree → Tree}
    (hs : ∀ c, EvalsTo s c (sf c))
    (hb1 : ∀ u, EvalsTo b u (bf1 u))
    (hb2 : ∀ u w, EvalsTo (bf1 u) w (bf u w)) :
    EvalsTo (Tree.fork (Tree.fork l s) b) x (triT l sf bf x) := by
  cases x with
  | leaf => exact evals_triage_leaf _ _ _
  | stem c => exact evals_triage_stem (hs c)
  | fork u w => exact evals_triage_fork (hb1 u) (hb2 u w)

/-- A fork payload and both its projections are smaller than the enclosing node. -/
theorem payloadInd {motive : Tree → Prop} (leaf : motive .leaf)
    (stem : ∀ x, motive x → motive (.stem x))
    (fork : ∀ l r, motive l → motive r →
      motive (triT .leaf id (fun x _ => x) r) →
      motive (triT .leaf id (fun _ y => y) r) → motive (.fork l r))
    (x : Tree) : motive x := by
  suffices ∀ t, motive t ∧ motive (triT .leaf id (fun x _ => x) t) ∧
      motive (triT .leaf id (fun _ y => y) t) from (this x).1
  intro t
  induction t with
  | leaf => exact ⟨leaf, leaf, leaf⟩
  | stem c ih => exact ⟨stem c ih.1, ih.1, ih.1⟩
  | fork l r il ir => exact ⟨fork l r il.1 ir.1 ir.2.1 ir.2.2, il.1, ir.1⟩

end DispCore
