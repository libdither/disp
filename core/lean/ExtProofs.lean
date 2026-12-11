/-
  Disp Power-Hierarchy Extension Kernels (`core/power_kernels.disp`): Proofs (Lean 4)
  ===================================================================================
  Proves EVERY field of `ExtUncondSpec` (unconditional soundness of `H_SUPER`,
  `H_MAHLO`, `H_PI3`, `H_IMPRED`) AND `ExtRelSpec` (`H_FULL ⊆ H_SUPER`, 10-tier
  monotonicity, fuel/proof-independent strict separation across all 10 tiers, and
  relative soundness of `H_CLASSICAL .. H_VOPENKA`) DIRECTLY on the exported
  compiled binary trees in `ExtTree.lean` running inside `core/kernel.disp`'s
  `check_eff` (`eff_engine`), with ZERO `sorry` and ZERO extra axioms beyond
  Lean's `propext` / `Quot.sound`.
-/
import Tree
import KernelTree
import Lift
import KernelLift
import ExtTree
import ExtLift
import Spec
import Sem
import Model
import Sound
import Proofs
import ExtSpec

namespace DispCore
open KernelTree KernelLift ExtTree ExtLift

set_option maxRecDepth 100000
set_option maxHeartbeats 4000000
set_option linter.unusedSimpArgs false
set_option linter.unusedVariables false

local notation "N1" => Tree.fork Tree.leaf Tree.leaf
local notation "N2" => Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)
local notation "N3" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))
local notation "N4" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))
local notation "N5" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))
local notation "N6" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))
local notation "N7" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))
local notation "N8" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))
local notation "N9" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))))
local notation "N10" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))))
local notation "N11" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))))))
local notation "N12" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))))))
local notation "N13" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))))))))
local notation "N14" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))))))))
local notation "N15" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))))))))))

private theorem selT_ne' {c a b : Tree} (h : c ≠ Tree.leaf) : selT c a b = b := by
  cases c <;> first | exact absurd rfl h | rfl

-- ================================================================
-- 1. Exact Disjointness & Stratification Lemmas
-- ================================================================

theorem extTy_not_pred (tag : Nat) (dat : Tree) : ¬ IsPredShape (tExtTy tag dat) := by
  intro hp
  exact hp.2.2.2.1 (Tree.fork (Tree.stem (natToTree tag)) dat) rfl

theorem extTy_ne_univ (tag : Nat) (dat : Tree) (k : Nat) : tExtTy tag dat ≠ tUniv k := by
  intro h
  unfold tExtTy tUniv at h
  injection h with _ hR
  injection hR with _ hP
  cases k with
  | zero => exact Tree.noConfusion hP
  | succ k' =>
    unfold natToTree at hP
    injection hP with hL _
    exact Tree.noConfusion hL

theorem extTy_inj {t1 t2 : Nat} {d1 d2 : Tree} (h : tExtTy t1 d1 = tExtTy t2 d2) :
    t1 = t2 ∧ d1 = d2 := by
  unfold tExtTy at h
  injection h with _ hR
  injection hR with _ hP
  injection hP with hS hD
  injection hS with hN
  exact ⟨natToTree_inj hN, hD⟩

theorem extTy_ne_of_tag {t1 t2 : Nat} {d1 d2 : Tree} (hne : t1 ≠ t2) :
    tExtTy t1 d1 ≠ tExtTy t2 d2 :=
  fun h => hne (extTy_inj h).1

theorem extTy_ne_eq (tag : Nat) (dat a b : Tree) : tExtTy tag dat ≠ tEq a b := by
  intro h; unfold tExtTy tEq at h; injection h with hL _; injection hL with hH
  exact t_Eq_h_ne_t_Univ_h hH.symm

theorem extTy_ne_sigma (tag : Nat) (dat A F : Tree) : tExtTy tag dat ≠ tSigma A F := by
  intro h; unfold tExtTy tSigma at h; injection h with hL _; injection hL with hH
  exact t_Sigma_h_ne_t_Univ_h hH.symm

theorem extTy_ne_pi (tag : Nat) (dat A F : Tree) : tExtTy tag dat ≠ tPi A F := by
  intro h; unfold tExtTy tPi at h; injection h with hL _; injection hL with hH
  exact t_Pi_h_ne_t_Univ_h hH.symm

theorem extTy_ne_w (tag : Nat) (dat A F : Tree) : tExtTy tag dat ≠ tW A F := by
  intro h; unfold tExtTy tW at h; injection h with hL _; injection hL with hH
  exact t_Univ_h_ne_t_W_h hH

theorem tEmpty_isPred : IsPredShape tEmpty := by
  refine ⟨?_, ?_, ?_, ?_, ?_⟩ <;> (intro _ e; cases e)

theorem tUnit_isPred : IsPredShape tUnit := by
  refine ⟨?_, ?_, ?_, ?_, ?_⟩ <;> (intro _ e; cases e)

theorem extTy_ne_tEmpty (tag : Nat) (dat : Tree) : tExtTy tag dat ≠ tEmpty :=
  fun h => extTy_not_pred tag dat (h ▸ tEmpty_isPred)

theorem extTy_not_tySem (tag : Nat) (dat : Tree) {lvl : Nat} {P : Tree → Prop}
    (h : TySem lvl (tExtTy tag dat) P) : False := by
  unfold TySem at h
  generalize heq : tExtTy tag dat = T at h
  induction h with
  | pred _ hp => exact extTy_not_pred tag dat (heq ▸ hp)
  | eq a b => exact extTy_ne_eq tag dat a b heq
  | sigma A F _ _ _ _ _ _ _ => exact extTy_ne_sigma tag dat A F heq
  | pi A F _ _ _ _ _ _ _ => exact extTy_ne_pi tag dat A F heq
  | univ j _ => exact extTy_ne_univ tag dat j heq
  | w A F _ _ _ _ _ _ _ => exact extTy_ne_w tag dat A F heq
  | ext _ _ _ _ _ ih => exact ih heq

theorem extTy_not_BLo {n tag dat v} (h : BLo n (tExtTy tag dat) v) : False := by
  cases n with
  | zero =>
    obtain ⟨_, _, hTy, _⟩ := h
    exact extTy_not_tySem tag dat hTy
  | succ n' =>
    rw [BLo_succ] at h
    rcases h with hlo | ⟨_, _, hTy, _⟩
    · have hk : tyKind (tExtTy tag dat) = TyK.junk := by
        unfold tyKind tExtTy
        simp only [natOfTree, t_Eq_h_ne_t_Univ_h.symm, t_Sigma_h_ne_t_Univ_h.symm,
          t_Pi_h_ne_t_Univ_h.symm, ite_false, ite_true]
      rw [hk] at hlo
      exact hlo
    · exact extTy_not_tySem tag dat hTy

theorem H_FULL_never_extTy {fl tag dat v pf}
    (hev : EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fl) (tExtTy tag dat) v pf tTrue) : False := by
  obtain ⟨hC1, hM, hh1, hh2, hsound⟩ := validStack_lifted_sound valid_H_FULL
  have hchk : check_eff_m KernelTree.t_H_FULL hC1 hM (natToTree fl) (tExtTy tag dat) v pf = Tree.leaf :=
    (check_eff_eval hh1 hh2 hev).symm
  have hg := eff_engine_sound KernelTree.t_H_FULL hC1 hM hsound (natToTree fl) [] Tree.leaf
    (Tree.fork (Tree.fork Tree.leaf (Tree.stem (tExtTy tag dat))) (Tree.fork Tree.leaf (Tree.stem v))) pf hchk
    (Machine.done (tExtTy tag dat)) (Machine.done v) EnvSat.nil
    (sim_den (DenMach.done (Den.conc (tExtTy tag dat)))) (sim_den (DenMach.done (Den.conc v)))
  obtain ⟨T', v', hT', hv', hlo⟩ := hg
  have e1 : T' = tExtTy tag dat := mAdvance_det hT' (reaches_done _)
  subst e1
  exact extTy_not_BLo hlo

theorem superSem_no_self : ¬ SuperSem tSuperUniv := by
  intro h; generalize he : tSuperUniv = T at h
  cases h with
  | univ k => exact extTy_ne_univ 1 Tree.leaf k he
  | pred _ hp => rw [← he] at hp; exact extTy_not_pred 1 Tree.leaf hp
  | eq a b => exact extTy_ne_eq 1 Tree.leaf a b he
  | sigma A F _ _ => exact extTy_ne_sigma 1 Tree.leaf A F he
  | pi A F _ _ => exact extTy_ne_pi 1 Tree.leaf A F he
  | w A F _ _ => exact extTy_ne_w 1 Tree.leaf A F he
  | subuniv A B _ _ => exact extTy_ne_of_tag (by decide) he

theorem mahloSem_no_self : ¬ MahloSem tMahlo := by
  intro h; generalize he : tMahlo = T at h
  cases h with
  | lower X hl =>
    rcases hl with ⟨k, rfl⟩ | rfl
    · exact extTy_ne_univ 3 Tree.leaf k he
    · exact extTy_ne_of_tag (by decide) he
  | pred _ hp => rw [← he] at hp; exact extTy_not_pred 3 Tree.leaf hp
  | eq a b => exact extTy_ne_eq 3 Tree.leaf a b he
  | sigma A F _ _ => exact extTy_ne_sigma 3 Tree.leaf A F he
  | pi A F _ _ => exact extTy_ne_pi 3 Tree.leaf A F he
  | w A F _ _ => exact extTy_ne_w 3 Tree.leaf A F he
  | subuniv A B _ _ => exact extTy_ne_of_tag (by decide) he
  | submahlo F => exact extTy_ne_of_tag (by decide) he

theorem pi3Sem_no_self : ¬ Pi3Sem tPi3Univ := by
  intro h; generalize he : tPi3Univ = T at h
  cases h with
  | lower X hl =>
    rcases hl with (⟨k, rfl⟩ | rfl) | rfl
    · exact extTy_ne_univ 4 Tree.leaf k he
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
  | pred _ hp => rw [← he] at hp; exact extTy_not_pred 4 Tree.leaf hp
  | eq a b => exact extTy_ne_eq 4 Tree.leaf a b he
  | sigma A F _ _ => exact extTy_ne_sigma 4 Tree.leaf A F he
  | pi A F _ _ => exact extTy_ne_pi 4 Tree.leaf A F he
  | w A F _ _ => exact extTy_ne_w 4 Tree.leaf A F he
  | subuniv A B _ _ => exact extTy_ne_of_tag (by decide) he
  | submahlo F => exact extTy_ne_of_tag (by decide) he

theorem ipropSem_no_self : ¬ IPropSem tIProp := by
  intro h; generalize he : tIProp = T at h
  cases h with
  | pred _ hp => rw [← he] at hp; exact extTy_not_pred 5 Tree.leaf hp
  | eq a b => exact extTy_ne_eq 5 Tree.leaf a b he
  | sigma A F _ _ => exact extTy_ne_sigma 5 Tree.leaf A F he
  | pi A F _ => exact extTy_ne_pi 5 Tree.leaf A F he

private theorem tFn_unit_empty_ne_lem (P : Tree) :
    tFn (tFn (tFn P tEmpty) tEmpty) P ≠ tFn tUnit tEmpty := by
  intro h; unfold tFn tPi at h
  injection h with _ hR; injection hR with _ hP; injection hP with hDom _
  cases hDom

private theorem tPi_not_tySem_of_ext {lvl tag dat} {F : Tree} {P : Tree → Prop}
    (h : TySem lvl (tPi (tExtTy tag dat) F) P) : False := by
  unfold TySem at h
  generalize heq : tPi (tExtTy tag dat) F = T at h
  induction h with
  | pred _ hp => rw [← heq] at hp; exact hp.2.2.1 _ rfl
  | eq a b =>
    unfold tPi tEq at heq; injection heq with hL _; injection hL with hH
    exact t_Eq_h_ne_t_Pi_h hH.symm
  | sigma A G _ _ _ _ _ _ _ =>
    unfold tPi tSigma at heq; injection heq with hL _; injection hL with hH
    exact t_Sigma_h_ne_t_Pi_h hH.symm
  | pi A G _ _ hA _ _ _ _ =>
    unfold tPi at heq; injection heq with _ hR; injection hR with _ hP; injection hP with h1 _
    subst h1; exact extTy_not_tySem tag dat hA
  | univ j _ =>
    unfold tPi tUniv at heq; injection heq with hL _; injection hL with hH
    exact t_Pi_h_ne_t_Univ_h hH
  | w A G _ _ _ _ _ _ _ =>
    unfold tPi tW at heq; injection heq with hL _; injection hL with hH
    exact t_Pi_h_ne_t_W_h hH
  | ext _ _ _ _ _ ih => exact ih heq

-- ================================================================
-- 2. `strip_ext_env_m` Congruence with Core Environment Operations
-- ================================================================

inductive IsEnvList : Tree → Prop where
  | nil  : IsEnvList Tree.leaf
  | cons : ∀ hd tl, IsEnvList tl → IsEnvList (Tree.fork hd tl)

private theorem not_stem_of_leaf : ∀ s, Tree.leaf ≠ Tree.stem s := fun _ e => Tree.noConfusion e
private theorem not_stem_of_fork (a b : Tree) : ∀ s, Tree.fork a b ≠ Tree.stem s := fun _ e => Tree.noConfusion e

theorem strip_ext_env_cons_nonstem {a b tl : Tree} (h : ∀ s, a ≠ Tree.stem s) :
    strip_ext_env_m (Tree.fork (Tree.fork a b) tl) = Tree.fork (Tree.fork a b) (strip_ext_env_m tl) := by
  cases a with
  | leaf => rfl
  | stem s => exact absurd rfl (h s)
  | fork _ _ => rfl

theorem strip_ext_env_cons_stem (s b tl : Tree) :
    strip_ext_env_m (Tree.fork (Tree.fork (Tree.stem s) b) tl) = strip_ext_env_m tl := rfl

theorem strip_ext_env_cons_leaf (tl : Tree) :
    strip_ext_env_m (Tree.fork Tree.leaf tl) = Tree.fork Tree.leaf (strip_ext_env_m tl) := rfl

theorem strip_ext_env_cons_stem_hd (s tl : Tree) :
    strip_ext_env_m (Tree.fork (Tree.stem s) tl) = Tree.fork (Tree.stem s) (strip_ext_env_m tl) := rfl

theorem env_pruned_strip : ∀ {env}, IsEnvList env → env_pruned_m env = env_pruned_m (strip_ext_env_m env) := by
  intro env hl
  induction hl with
  | nil => rfl
  | cons hd tl _ ih =>
    cases hd with
    | leaf => rfl
    | stem s =>
      rw [strip_ext_env_cons_stem_hd]
      show selT (tree_eq_m s Tree.leaf) Tree.leaf (env_pruned_m tl) =
           selT (tree_eq_m s Tree.leaf) Tree.leaf (env_pruned_m (strip_ext_env_m tl))
      rw [ih]
    | fork a b =>
      cases a with
      | leaf => rw [strip_ext_env_cons_nonstem not_stem_of_leaf]; rfl
      | stem s => rw [strip_ext_env_cons_stem]; exact ih
      | fork _ _ => rw [strip_ext_env_cons_nonstem (not_stem_of_fork _ _)]; exact ih

theorem env_lookup_tagged_strip : ∀ {env} tag key, IsEnvList env → (∀ s, tag ≠ Tree.stem s) →
    env_lookup_tagged_m env tag key = env_lookup_tagged_m (strip_ext_env_m env) tag key := by
  intro env tag key hl hns
  induction hl with
  | nil => rfl
  | cons hd tl _ ih =>
    cases hd with
    | leaf =>
      rw [strip_ext_env_cons_leaf]
      show selT (selT (tree_eq_m Tree.leaf tag) _ _) _ (env_lookup_tagged_m tl tag key) =
           selT (selT (tree_eq_m Tree.leaf tag) _ _) _ (env_lookup_tagged_m (strip_ext_env_m tl) tag key)
      rw [ih]
    | stem s =>
      rw [strip_ext_env_cons_stem_hd]
      show selT (selT (tree_eq_m s tag) _ _) _ (env_lookup_tagged_m tl tag key) =
           selT (selT (tree_eq_m s tag) _ _) _ (env_lookup_tagged_m (strip_ext_env_m tl) tag key)
      rw [ih]
    | fork a b =>
      cases a with
      | stem s =>
        rw [strip_ext_env_cons_stem]
        have hne : tree_eq_m (Tree.stem s) tag = Tree.stem Tree.leaf :=
          tree_eq_ne (fun e => hns s e.symm)
        show selT (selT (tree_eq_m (Tree.stem s) tag) _ _) _ (env_lookup_tagged_m tl tag key) = _
        rw [hne]; exact ih
      | leaf =>
        rw [strip_ext_env_cons_nonstem not_stem_of_leaf]
        show selT (selT (tree_eq_m Tree.leaf tag) _ _) _ (env_lookup_tagged_m tl tag key) =
             selT (selT (tree_eq_m Tree.leaf tag) _ _) _ (env_lookup_tagged_m (strip_ext_env_m tl) tag key)
        rw [ih]
      | fork a1 a2 =>
        rw [strip_ext_env_cons_nonstem (not_stem_of_fork a1 a2)]
        show selT (selT (tree_eq_m (Tree.fork a1 a2) tag) _ _) _ (env_lookup_tagged_m tl tag key) =
             selT (selT (tree_eq_m (Tree.fork a1 a2) tag) _ _) _ (env_lookup_tagged_m (strip_ext_env_m tl) tag key)
        rw [ih]

theorem env_has_pair_strip : ∀ {env} tag k1 k2, IsEnvList env → (∀ s, tag ≠ Tree.stem s) →
    env_has_pair_m env tag k1 k2 = env_has_pair_m (strip_ext_env_m env) tag k1 k2 := by
  intro env tag k1 k2 hl hns
  induction hl with
  | nil => rfl
  | cons hd tl _ ih =>
    cases hd with
    | leaf =>
      rw [strip_ext_env_cons_leaf]
      show selT (selT (tree_eq_m Tree.leaf tag) _ _) Tree.leaf (env_has_pair_m tl tag k1 k2) =
           selT (selT (tree_eq_m Tree.leaf tag) _ _) Tree.leaf (env_has_pair_m (strip_ext_env_m tl) tag k1 k2)
      rw [ih]
    | stem s =>
      rw [strip_ext_env_cons_stem_hd]
      show selT (selT (tree_eq_m s tag) _ _) Tree.leaf (env_has_pair_m tl tag k1 k2) =
           selT (selT (tree_eq_m s tag) _ _) Tree.leaf (env_has_pair_m (strip_ext_env_m tl) tag k1 k2)
      rw [ih]
    | fork a b =>
      cases a with
      | stem s =>
        rw [strip_ext_env_cons_stem]
        have hne : tree_eq_m (Tree.stem s) tag = Tree.stem Tree.leaf :=
          tree_eq_ne (fun e => hns s e.symm)
        show selT (selT (tree_eq_m (Tree.stem s) tag) _ _) Tree.leaf (env_has_pair_m tl tag k1 k2) = _
        rw [hne]; exact ih
      | leaf =>
        rw [strip_ext_env_cons_nonstem not_stem_of_leaf]
        show selT (selT (tree_eq_m Tree.leaf tag) _ _) Tree.leaf (env_has_pair_m tl tag k1 k2) =
             selT (selT (tree_eq_m Tree.leaf tag) _ _) Tree.leaf (env_has_pair_m (strip_ext_env_m tl) tag k1 k2)
        rw [ih]
      | fork a1 a2 =>
        rw [strip_ext_env_cons_nonstem (not_stem_of_fork a1 a2)]
        show selT (selT (tree_eq_m (Tree.fork a1 a2) tag) _ _) Tree.leaf (env_has_pair_m tl tag k1 k2) =
             selT (selT (tree_eq_m (Tree.fork a1 a2) tag) _ _) Tree.leaf (env_has_pair_m (strip_ext_env_m tl) tag k1 k2)
        rw [ih]

theorem env_has_eq_strip : ∀ {env} a b, IsEnvList env → env_has_eq_m env a b = env_has_eq_m (strip_ext_env_m env) a b := by
  intro env a b hl
  induction hl with
  | nil => rfl
  | cons hd tl _ ih =>
    cases hd with
    | leaf => rw [strip_ext_env_cons_leaf]; exact ih
    | stem s => rw [strip_ext_env_cons_stem_hd]; exact ih
    | fork x y =>
      cases x with
      | stem _ => rw [strip_ext_env_cons_stem]; exact ih
      | leaf => rw [strip_ext_env_cons_nonstem not_stem_of_leaf]; exact ih
      | fork x1 x2 =>
        rw [strip_ext_env_cons_nonstem (not_stem_of_fork x1 x2)]
        show selT _ (selT _ Tree.leaf (env_has_eq_m tl a b)) (env_has_eq_m tl a b) =
             selT _ (selT _ Tree.leaf (env_has_eq_m (strip_ext_env_m tl) a b)) (env_has_eq_m (strip_ext_env_m tl) a b)
        rw [ih]

theorem env_has_neq_strip : ∀ {env} a b, IsEnvList env → env_has_neq_m env a b = env_has_neq_m (strip_ext_env_m env) a b := by
  intro env a b hl
  induction hl with
  | nil => rfl
  | cons hd tl _ ih =>
    cases hd with
    | leaf => rw [strip_ext_env_cons_leaf]; exact ih
    | stem s => rw [strip_ext_env_cons_stem_hd]; exact ih
    | fork x y =>
      cases x with
      | stem _ => rw [strip_ext_env_cons_stem]; exact ih
      | leaf => rw [strip_ext_env_cons_nonstem not_stem_of_leaf]; exact ih
      | fork x1 x2 =>
        rw [strip_ext_env_cons_nonstem (not_stem_of_fork x1 x2)]
        show selT _ (selT _ Tree.leaf (env_has_neq_m tl a b)) (env_has_neq_m tl a b) =
             selT _ (selT _ Tree.leaf (env_has_neq_m (strip_ext_env_m tl) a b)) (env_has_neq_m (strip_ext_env_m tl) a b)
        rw [ih]

theorem resolve_head_strip : ∀ fl {env} v, IsEnvList env →
    resolve_head_m fl env v = resolve_head_m fl (strip_ext_env_m env) v := by
  intro fl
  induction fl with
  | leaf => intro _ _ _; rfl
  | stem fl1 ih =>
    intro env v hl; unfold resolve_head_m
    rw [env_lookup_tagged_strip N1 _ hl (not_stem_of_fork _ _)]
    cases v_is_sym_m v <;> try rfl
    cases env_lookup_tagged_m (strip_ext_env_m env) N1 (pair_snd_m v) <;> try rfl
    exact ih _ hl
  | fork _ fl1 _ ih =>
    intro env v hl; unfold resolve_head_m
    rw [env_lookup_tagged_strip N1 _ hl (not_stem_of_fork _ _)]
    cases v_is_sym_m v <;> try rfl
    cases env_lookup_tagged_m (strip_ext_env_m env) N1 (pair_snd_m v) <;> try rfl
    exact ih _ hl

theorem check_eq_go_strip : ∀ fl {env} a b, IsEnvList env →
    check_eq_go_m fl env a b = check_eq_go_m fl (strip_ext_env_m env) a b := by
  intro fl
  induction fl with
  | leaf => intro _ _ _ _; rfl
  | stem fl1 ih =>
    intro env a b hl; unfold check_eq_go_m
    rw [resolve_head_strip _ a hl, resolve_head_strip _ b hl,
        env_has_eq_strip _ _ hl, env_has_neq_strip _ _ hl]
    simp only [ih _ _ hl]
  | fork _ fl1 _ ih =>
    intro env a b hl; unfold check_eq_go_m
    rw [resolve_head_strip _ a hl, resolve_head_strip _ b hl,
        env_has_eq_strip _ _ hl, env_has_neq_strip _ _ hl]
    simp only [ih _ _ hl]

theorem env_lookup_memo_strip : ∀ {cur} fl {full_env} f x, IsEnvList cur → IsEnvList full_env →
    env_lookup_memo_m cur fl full_env f x =
    env_lookup_memo_m (strip_ext_env_m cur) fl (strip_ext_env_m full_env) f x := by
  intro cur fl full_env f x hlc hlf
  induction hlc with
  | nil => rfl
  | cons hd tl _ ih =>
    cases hd with
    | leaf => rw [strip_ext_env_cons_leaf]; exact ih
    | stem s => rw [strip_ext_env_cons_stem_hd]; exact ih
    | fork a b =>
      cases a with
      | stem _ => rw [strip_ext_env_cons_stem]; exact ih
      | leaf => rw [strip_ext_env_cons_nonstem not_stem_of_leaf]; exact ih
      | fork a1 a2 =>
        rw [strip_ext_env_cons_nonstem (not_stem_of_fork a1 a2)]
        show selT (tree_eq_m (Tree.fork a1 a2) (natToTree 9))
               (selT (selT _ Tree.leaf (selT (tree_eq_m (check_eq_go_m fl full_env _ f) Tree.leaf) (tree_eq_m (check_eq_go_m fl full_env _ x) Tree.leaf) (Tree.stem Tree.leaf))) _ (env_lookup_memo_m tl fl full_env f x))
               (env_lookup_memo_m tl fl full_env f x) =
             selT (tree_eq_m (Tree.fork a1 a2) (natToTree 9))
               (selT (selT _ Tree.leaf (selT (tree_eq_m (check_eq_go_m fl (strip_ext_env_m full_env) _ f) Tree.leaf) (tree_eq_m (check_eq_go_m fl (strip_ext_env_m full_env) _ x) Tree.leaf) (Tree.stem Tree.leaf))) _ (env_lookup_memo_m (strip_ext_env_m tl) fl (strip_ext_env_m full_env) f x))
               (env_lookup_memo_m (strip_ext_env_m tl) fl (strip_ext_env_m full_env) f x)
        rw [check_eq_go_strip _ _ _ hlf, check_eq_go_strip _ _ _ hlf, ih]

theorem m_step_env_strip {env} (hl : IsEnvList env) (fl pf m : Tree) :
    m_step_env_m fl env pf m = m_step_env_m fl (strip_ext_env_m env) pf m := by
  unfold m_step_env_m
  simp only [resolve_head_strip _ _ hl, env_lookup_memo_strip fl _ _ hl hl,
    env_has_pair_strip N3 _ _ hl (not_stem_of_fork _ _), check_eq_go_strip _ _ _ hl]

theorem m_steps_env_go_strip : ∀ n {env}, IsEnvList env → ∀ fl pf m,
    m_steps_env_go_m n fl env pf m = m_steps_env_go_m n fl (strip_ext_env_m env) pf m := by
  intro n
  induction n with
  | leaf => intro _ _ _ _ _; rfl
  | stem n1 ih => intro env hl fl pf m; unfold m_steps_env_go_m; rw [m_step_env_strip hl, ih hl]
  | fork _ n1 _ ih => intro env hl fl pf m; unfold m_steps_env_go_m; rw [m_step_env_strip hl, ih hl]

theorem eval_mach_strip {env} (hl : IsEnvList env) (fl steps m : Tree) :
    eval_mach_m fl env steps m = eval_mach_m fl (strip_ext_env_m env) steps m := by
  unfold eval_mach_m
  simp only [m_steps_env_m, m_steps_env_go_strip _ hl, resolve_head_strip _ _ hl]

theorem eval_goal_strip {env} (hl : IsEnvList env) (fl goal steps : Tree) :
    eval_goal_m fl env goal steps = eval_goal_m fl (strip_ext_env_m env) goal steps := by
  unfold eval_goal_m; simp only [eval_mach_strip hl]

theorem Ty_wait_dat_strip {env} (hl : IsEnvList env) (tv : Tree) :
    Ty_wait_dat_m env tv = Ty_wait_dat_m (strip_ext_env_m env) tv := by
  unfold Ty_wait_dat_m; exact resolve_head_strip _ _ hl

theorem Ty_wait_pair_strip {env} (hl : IsEnvList env) (h tv : Tree) :
    Ty_wait_pair_m env h tv = Ty_wait_pair_m (strip_ext_env_m env) h tv := by
  unfold Ty_wait_pair_m; rw [Ty_wait_dat_strip hl]

theorem Ty_univ_level_strip {env} (hl : IsEnvList env) (tv : Tree) :
    Ty_univ_level_m env tv = Ty_univ_level_m (strip_ext_env_m env) tv := by
  unfold Ty_univ_level_m; rw [Ty_wait_dat_strip hl]

private theorem selT_congr {f : Tree → Tree} {c a b a' b' : Tree}
    (ht : c = Tree.leaf → f a = a') (hf : c ≠ Tree.leaf → f b = b') :
    f (selT c a b) = selT c a' b' := by
  cases c with
  | leaf => exact ht rfl
  | stem _ => exact hf (fun e => Tree.noConfusion e)
  | fork _ _ => exact hf (fun e => Tree.noConfusion e)

theorem strip_ext_env_assume_eq_pair {env} (hl : IsEnvList env) (a b : Tree) :
    strip_ext_env_m (assume_eq_pair_m env a b) = assume_eq_pair_m (strip_ext_env_m env) a b := by
  unfold assume_eq_pair_m
  rw [resolve_head_strip _ a hl, resolve_head_strip _ b hl, check_eq_go_strip _ _ _ hl]
  have hnL := not_stem_of_leaf
  have hnF : ∀ u w s, Tree.fork u w ≠ Tree.stem s := fun _ _ _ e => Tree.noConfusion e
  refine selT_congr (fun _ => strip_ext_env_cons_nonstem hnL) (fun _ => ?_)
  refine selT_congr (fun _ => rfl) (fun _ => ?_)
  refine selT_congr
    (fun _ => selT_congr
      (fun _ => by rw [strip_ext_env_cons_nonstem (hnF _ _), strip_ext_env_cons_nonstem (hnF _ _)])
      (fun _ => strip_ext_env_cons_nonstem (hnF _ _)))
    (fun _ => ?_)
  exact selT_congr
    (fun _ => selT_congr
      (fun _ => by rw [strip_ext_env_cons_nonstem (hnF _ _), strip_ext_env_cons_nonstem (hnF _ _)])
      (fun _ => strip_ext_env_cons_nonstem (hnF _ _)))
    (fun _ => strip_ext_env_cons_nonstem (hnF _ _))

theorem isEnvList_assume_eq_pair {env} (hl : IsEnvList env) (a b : Tree) :
    IsEnvList (assume_eq_pair_m env a b) := by
  unfold assume_eq_pair_m
  refine selT_ind (P := IsEnvList) (fun _ => IsEnvList.cons _ _ hl) (fun _ => ?_)
  refine selT_ind (P := IsEnvList) (fun _ => hl) (fun _ => ?_)
  refine selT_ind (P := IsEnvList) (fun _ => selT_ind (fun _ => IsEnvList.cons _ _ (IsEnvList.cons _ _ hl)) (fun _ => IsEnvList.cons _ _ hl)) (fun _ => ?_)
  exact selT_ind (P := IsEnvList) (fun _ => selT_ind (fun _ => IsEnvList.cons _ _ (IsEnvList.cons _ _ hl)) (fun _ => IsEnvList.cons _ _ hl)) (fun _ => IsEnvList.cons _ _ hl)

theorem isEnvList_Ty_assume {env} (hl : IsEnvList env) (tv u : Tree) :
    IsEnvList (Ty_assume_m env tv u) := by
  unfold Ty_assume_m
  refine selT_ind (P := IsEnvList) (fun _ => hl) (fun _ => ?_)
  refine selT_ind (P := IsEnvList) (fun _ => selT_ind (fun _ => IsEnvList.cons _ _ hl) (fun _ => hl)) (fun _ => ?_)
  refine selT_ind (P := IsEnvList) (fun _ => IsEnvList.cons _ _ (isEnvList_assume_eq_pair hl _ _)) (fun _ => ?_)
  refine selT_ind (P := IsEnvList) (fun _ => IsEnvList.cons _ _ hl) (fun _ => ?_)
  refine selT_ind (P := IsEnvList) (fun _ => IsEnvList.cons _ _ hl) (fun _ => ?_)
  refine selT_ind (P := IsEnvList) (fun _ => IsEnvList.cons _ _ hl) (fun _ => ?_)
  refine selT_ind (P := IsEnvList) (fun _ => IsEnvList.cons _ _ hl) (fun _ => ?_)
  exact selT_ind (P := IsEnvList)
    (fun _ => selT_ind (P := IsEnvList) (fun _ => IsEnvList.cons _ _ hl)
      (fun _ => selT_ind (P := IsEnvList) (fun _ => hl) (fun _ => IsEnvList.cons _ _ hl)))
    (fun _ => hl)

theorem Ty_assume_strip {env} (hl : IsEnvList env) (tv u : Tree) :
    strip_ext_env_m (Ty_assume_m env tv u) = Ty_assume_m (strip_ext_env_m env) tv u := by
  unfold Ty_assume_m
  rw [env_pruned_strip hl, resolve_head_strip _ tv hl]
  generalize resolve_head_m (natToTree 16) (strip_ext_env_m env) tv = r
  rw [env_lookup_tagged_strip N7 _ hl (not_stem_of_fork _ _),
      Ty_wait_pair_strip hl t_Eq_h r,
      Ty_wait_pair_strip hl t_Sigma_h r,
      Ty_wait_pair_strip hl t_Pi_h r,
      Ty_univ_level_strip hl r,
      Ty_wait_pair_strip hl t_W_h r]
  have hnL := not_stem_of_leaf
  have hnF : ∀ u w s, Tree.fork u w ≠ Tree.stem s := fun _ _ _ e => Tree.noConfusion e
  refine selT_congr (fun _ => rfl) (fun _ => ?_)
  refine selT_congr (fun _ => selT_congr (fun _ => strip_ext_env_cons_nonstem (hnF _ _)) (fun _ => rfl)) (fun _ => ?_)
  refine selT_congr (fun _ => by rw [strip_ext_env_cons_nonstem (hnF _ _), strip_ext_env_assume_eq_pair hl]) (fun _ => ?_)
  refine selT_congr (fun _ => strip_ext_env_cons_nonstem (hnF _ _)) (fun _ => ?_)
  refine selT_congr (fun _ => strip_ext_env_cons_nonstem (hnF _ _)) (fun _ => ?_)
  refine selT_congr (fun _ => strip_ext_env_cons_nonstem (hnF _ _)) (fun _ => ?_)
  refine selT_congr (fun _ => strip_ext_env_cons_nonstem (hnF _ _)) (fun _ => ?_)
  exact selT_congr
    (fun _ => selT_congr (fun _ => strip_ext_env_cons_nonstem hnL)
      (fun _ => selT_congr (fun _ => rfl) (fun _ => strip_ext_env_cons_nonstem (hnF _ _))))
    (fun _ => rfl)

-- ================================================================
-- 3. `H_FULL_m` Soundness & `run_full_m` Equivalence
-- ================================================================

theorem H_FULL_m_sound : SoundHandler H_FULL_m :=
  dispatch_h_sound Ops_pure_step_sound
    (dispatch_h_sound Ops_pi_step_sound
      (dispatch_h_sound Ops_univ_step_sound
        (dispatch_h_sound Ops_ind_step_sound
          (dispatch_h_sound Ops_w_step_sound h_fail_sound))))

theorem H_FULL_m_eq_eff : ∀ fl req,
    run_full_m fl req = eff_engine_m KernelTree.t_H_FULL H_FULL_c1 H_FULL_m fl req := by
  intro fl
  induction fl with
  | leaf => intro _; rfl
  | stem fl1 ih =>
    intro req
    have hfun : run_full_m fl1 = eff_engine_m KernelTree.t_H_FULL H_FULL_c1 H_FULL_m fl1 := funext ih
    unfold run_full_m eff_engine_m; rw [hfun]; rfl
  | fork _ fl1 _ ih =>
    intro req
    have hfun : run_full_m fl1 = eff_engine_m KernelTree.t_H_FULL H_FULL_c1 H_FULL_m fl1 := funext ih
    unfold run_full_m eff_engine_m; rw [hfun]; rfl

theorem run_full_goOk : ∀ fl, GoOk (flen fl) (run_full_m fl) := by
  intro fl ρ env goal pf h
  rw [H_FULL_m_eq_eff] at h
  exact eff_engine_sound KernelTree.t_H_FULL H_FULL_c1 H_FULL_m H_FULL_m_sound fl ρ env goal pf h

-- ================================================================
-- 4. Unified Extension Semantics & Modular `ExtSoundHandler`
-- ================================================================

def BaseElem (U : Tree → Tree → Prop) (allowLem : Prop) (N : Nat) (T v : Tree) : Prop :=
  BLo (N + 1) T v ∨
  U T v ∨
  (allowLem ∧ ∃ P, IPropSem P ∧ T = tFn (tFn (tFn P tEmpty) tEmpty) P ∧ v = tLemWitness)

inductive ExtElem (U : Tree → Tree → Prop) (allowLem : Prop) (N : Nat) : Tree → Tree → Prop where
  | base    : ∀ T v, BaseElem U allowLem N T v → ExtElem U allowLem N T v
  | pi_univ : ∀ A F v,
      (∃ tag dat, A = tExtTy tag dat) →
      (∀ a, U A a → ∃ B, EvalsTo F a B) →
      (∀ a, U A a → ∃ y, EvalsTo v a y) →
      (∀ a B y, U A a → EvalsTo F a B → EvalsTo v a y → ExtElem U allowLem N B y) →
      ExtElem U allowLem N (tPi A F) v
  | pi_abs  : ∀ A F v,
      (∀ a, BaseElem U allowLem N A a → ∃ B, EvalsTo F a B) →
      (∀ a, BaseElem U allowLem N A a → ∃ y, EvalsTo v a y) →
      (∀ a B y, BaseElem U allowLem N A a → EvalsTo F a B → EvalsTo v a y → ExtElem U allowLem N B y) →
      ExtElem U allowLem N (tPi A F) v

theorem extElem_extTy_inv {U : Tree → Tree → Prop} {allowLem : Prop} {N tag : Nat} {dat v : Tree}
    (h : ExtElem U allowLem N (tExtTy tag dat) v) : U (tExtTy tag dat) v := by
  generalize hT : tExtTy tag dat = T at h
  cases h with
  | base _ _ hb =>
    subst hT
    rcases hb with hlo | hu | ⟨_, _, _, heq, _⟩
    · exact False.elim (extTy_not_BLo hlo)
    · exact hu
    · exact False.elim (extTy_ne_pi tag dat _ _ heq)
  | pi_univ A F _ _ _ _ _ => exact False.elim (extTy_ne_pi tag dat A F hT)
  | pi_abs A F _ _ _ _ => exact False.elim (extTy_ne_pi tag dat A F hT)

theorem extElem_semInhabits {U : Tree → Tree → Prop} {N : Nat}
    (hU_ext : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat)
    {T v : Tree} (h : ExtElem U False N T v) : SemInhabits T v := by
  induction h with
  | base T v hb =>
    rcases hb with hlo | hu | ⟨hf, _⟩
    · intro lvl P hP; exact (bridge (N + 1) hP v).1 hlo
    · obtain ⟨tag, dat, rfl⟩ := hU_ext T v hu
      intro lvl P hP; exact False.elim (extTy_not_tySem tag dat hP)
    · exact False.elim hf
  | pi_univ A F v hA _ _ _ _ =>
    obtain ⟨tag, dat, rfl⟩ := hA
    intro lvl P hP; exact False.elim (tPi_not_tySem_of_ext hP)
  | pi_abs A F v hFtot hvtot _ ih =>
    intro lvl P hP
    unfold TySem at hP
    generalize heq : tPi A F = T0 at hP
    induction hP with
    | pred _ hp => rw [← heq] at hp; exact False.elim (hp.2.2.1 _ rfl)
    | eq a b =>
      unfold tPi tEq at heq; injection heq with hL _; injection hL with hH
      exact False.elim (t_Eq_h_ne_t_Pi_h hH.symm)
    | sigma A1 G1 _ _ _ _ _ _ _ =>
      unfold tPi tSigma at heq; injection heq with hL _; injection hL with hH
      exact False.elim (t_Sigma_h_ne_t_Pi_h hH.symm)
    | univ j _ =>
      unfold tPi tUniv at heq; injection heq with hL _; injection hL with hH
      exact False.elim (t_Pi_h_ne_t_Univ_h hH)
    | w A1 G1 _ _ _ _ _ _ _ =>
      unfold tPi tW at heq; injection heq with hL _; injection hL with hH
      exact False.elim (t_Pi_h_ne_t_W_h hH)
    | ext _ _ _ _ hext ihP => exact (hext v).1 (ihP heq)
    | pi A1 F1 PA Q hPA htot hQ _ _ =>
      unfold tPi at heq; injection heq with _ hR; injection hR with _ hPr; injection hPr with h1 h2
      subst h1; subst h2
      intro a ha
      have hba : BaseElem U False N A a := Or.inl (by rw [BLo_succ]; exact Or.inr ⟨lvl, PA, hPA, ha⟩)
      obtain ⟨B, hFB⟩ := hFtot a hba
      obtain ⟨y, hvy⟩ := hvtot a hba
      exact ⟨y, hvy, ih a B y hba hFB hvy lvl (Q a) (hQ a B ha hFB)⟩

theorem extElem_no_empty {U : Tree → Tree → Prop} {allowLem : Prop} {N : Nat}
    (hU_ext : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat)
    {v : Tree} (h : ExtElem U allowLem N tEmpty v) : False := by
  generalize hT : tEmpty = T at h
  cases h with
  | base _ _ hb =>
    subst hT
    rcases hb with hlo | hu | ⟨_, _, _, heq, _⟩
    · exact K_eval_false_absurd ((bridge (N + 1) tEmpty_tySem v).1 hlo)
    · obtain ⟨tag, dat, he⟩ := hU_ext tEmpty v hu
      exact extTy_ne_tEmpty tag dat he.symm
    · cases heq
  | pi_univ _ _ _ _ _ _ _ => cases hT
  | pi_abs _ _ _ _ _ _ => cases hT

theorem extElem_no_unit_to_empty {U : Tree → Tree → Prop} {allowLem : Prop} {N : Nat}
    (hU_ext : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat)
    {f : Tree} (h : ExtElem U allowLem N (tFn tUnit tEmpty) f) : False := by
  generalize hT : tFn tUnit tEmpty = T at h
  cases h with
  | base _ _ hb =>
    subst hT
    rcases hb with hlo | hu | ⟨_, P, _, heq, _⟩
    · have hTy : TySem 0 (tFn tUnit tEmpty)
          (fun g => ∀ a, EvalsTo tUnit a tTrue → ∃ y, EvalsTo g a y ∧ EvalsTo tEmpty y tTrue) :=
        TySemLevel.pi tUnit (Tree.fork Tree.leaf tEmpty) _ (fun _ y => EvalsTo tEmpty y tTrue)
          tUnit_tySem (fun a _ => ⟨tEmpty, evals_K tEmpty a⟩)
          (fun a B _ he => by rw [evalsTo_det he (evals_K tEmpty a)]; exact tEmpty_tySem)
      have hf := (bridge (N + 1) hTy f).1 hlo
      obtain ⟨y, _, hy⟩ := hf Tree.leaf (is_leaf_l1 Tree.leaf)
      exact K_eval_false_absurd hy
    · obtain ⟨tag, dat, he⟩ := hU_ext _ f hu
      exact extTy_ne_pi tag dat _ _ he.symm
    · exact tFn_unit_empty_ne_lem P heq.symm
  | pi_univ A F _ hA _ _ _ =>
    unfold tFn tPi at hT; injection hT with _ hR; injection hR with _ hP; injection hP with h1 _
    subst h1; obtain ⟨tag, dat, he⟩ := hA
    exact extTy_not_pred tag dat (he ▸ tUnit_isPred)
  | pi_abs A F _ _ hvtot hfn =>
    unfold tFn tPi at hT; injection hT with _ hR; injection hR with _ hP; injection hP with h1 h2
    subst h1; subst h2
    have hu : BaseElem U allowLem N tUnit Tree.leaf :=
      Or.inl (by rw [BLo_succ]; exact Or.inr ⟨0, _, tUnit_tySem, is_leaf_l1 Tree.leaf⟩)
    obtain ⟨y, hvy⟩ := hvtot Tree.leaf hu
    exact extElem_no_empty hU_ext (hfn Tree.leaf tEmpty y hu (evals_K tEmpty Tree.leaf) hvy)

theorem extElem_no_false_eq {U : Tree → Tree → Prop} {allowLem : Prop} {N : Nat}
    (hU_ext : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat)
    {v : Tree} (h : ExtElem U allowLem N (tEq (natToTree 0) (natToTree 1)) v) : False := by
  generalize hT : tEq (natToTree 0) (natToTree 1) = T at h
  cases h with
  | base _ _ hb =>
    subst hT
    rcases hb with hlo | hu | ⟨_, _, _, heq, _⟩
    · exact Tree.noConfusion ((bridge (N + 1) (@TySemLevel.eq (IsTyUpto 0) 0 (natToTree 0) (natToTree 1)) v).1 hlo).2
    · obtain ⟨tag, dat, he⟩ := hU_ext _ v hu
      exact extTy_ne_eq tag dat _ _ he.symm
    · unfold tFn tPi tEq at heq; injection heq with hL _; injection hL with hH
      exact t_Eq_h_ne_t_Pi_h hH
  | pi_univ _ _ _ _ _ _ _ =>
    unfold tPi tEq at hT; injection hT with hL _; injection hL with hH
    exact t_Eq_h_ne_t_Pi_h hH
  | pi_abs _ _ _ _ _ _ =>
    unfold tPi tEq at hT; injection hT with hL _; injection hL with hH
    exact t_Eq_h_ne_t_Pi_h hH

structure ExtEnvSat (U : Tree → Tree → Prop) (allowLem : Prop) (ρ : List Tree) (N : Nat) (env : Tree) : Prop where
  is_list  : IsEnvList env
  core     : EnvSat ρ N (strip_ext_env_m env)
  ext_univ : ∀ u U_v, env_has_pair_m env (Tree.stem Tree.leaf) u U_v = Tree.leaf →
      ∃ tU TU, symAt ρ u = some tU ∧ Den ρ U_v TU ∧ U TU tU
  ext_abs  : ∀ u x, env_has_pair_m env (Tree.stem N1) u x = Tree.leaf →
      ∃ tu tx, symAt ρ u = some tu ∧ symAt ρ x = some tx ∧ BaseElem U allowLem N tx tu
  ext_u_in : ∀ u U_v, env_lookup_tagged_m env (Tree.stem Tree.leaf) u = Tree.stem U_v →
      ∃ tU TU, symAt ρ u = some tU ∧ Den ρ U_v TU ∧ U TU tU

theorem extEnvSat_nil {U allowLem ρ N} : ExtEnvSat U allowLem ρ N Tree.leaf where
  is_list  := IsEnvList.nil
  core     := EnvSat.nil
  ext_univ := fun _ _ h => Tree.noConfusion h
  ext_abs  := fun _ _ h => Tree.noConfusion h
  ext_u_in := fun _ _ h => Tree.noConfusion h

theorem extEnvSat_ext {U allowLem ρ ρ' N env} (he : Ext ρ ρ') (hE : ExtEnvSat U allowLem ρ N env) :
    ExtEnvSat U allowLem ρ' N env where
  is_list  := hE.is_list
  core     := envSat_ext he hE.core
  ext_univ := fun u U_v hp => by
    obtain ⟨tU, TU, hu, hUv, hU⟩ := hE.ext_univ u U_v hp
    exact ⟨tU, TU, symAt_ext he hu, den_ext he hUv, hU⟩
  ext_abs := fun u x hp => by
    obtain ⟨tu, tx, hu, hx, hb⟩ := hE.ext_abs u x hp
    exact ⟨tu, tx, symAt_ext he hu, symAt_ext he hx, hb⟩
  ext_u_in := fun u U_v hp => by
    obtain ⟨tU, TU, hu, hUv, hU⟩ := hE.ext_u_in u U_v hp
    exact ⟨tU, TU, symAt_ext he hu, den_ext he hUv, hU⟩

theorem extEnvSat_cons_univ {U allowLem ρ N env u U_v tU TU}
    (hE : ExtEnvSat U allowLem ρ N env)
    (hu : symAt ρ u = some tU) (hUv : Den ρ U_v TU) (hU : U TU tU) :
    ExtEnvSat U allowLem ρ N (Tree.fork (Tree.fork (Tree.stem Tree.leaf) (Tree.fork u U_v)) env) where
  is_list := IsEnvList.cons _ _ hE.is_list
  core := by rw [strip_ext_env_cons_stem]; exact hE.core
  ext_univ := fun u' U_v' hp => by
    change selT (selT (tree_eq_m (Tree.stem Tree.leaf) (Tree.stem Tree.leaf)) (selT (tree_eq_m u u') (tree_eq_m U_v U_v') (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf)) Tree.leaf (env_has_pair_m env (Tree.stem Tree.leaf) u' U_v') = Tree.leaf at hp
    rw [tree_eq_refl] at hp; simp only [selT] at hp
    rcases selT_cases hp with ⟨heq, _⟩ | ⟨_, htl⟩
    · obtain ⟨e1, e2⟩ := and_inv heq
      rw [tree_eq_inv _ _ e1] at hu; rw [tree_eq_inv _ _ e2] at hUv
      exact ⟨tU, TU, hu, hUv, hU⟩
    · exact hE.ext_univ u' U_v' htl
  ext_abs := fun u' x' hp => by
    unfold env_has_pair_m at hp; simp only [is_fork_m, pair_fst_m, pair_snd_m, triT] at hp
    have hne : tree_eq_m (Tree.stem Tree.leaf) (Tree.stem N1) = Tree.stem Tree.leaf := rfl
    rw [hne] at hp; exact hE.ext_abs u' x' hp
  ext_u_in := fun u' U_v' hp => by
    unfold env_lookup_tagged_m at hp; simp only [is_fork_m, pair_fst_m, pair_snd_m, triT, tree_eq_refl] at hp
    rcases selT_cases hp with ⟨heq, hst⟩ | ⟨_, htl⟩
    · rw [tree_eq_inv _ _ heq] at hu
      have e2 : U_v = U_v' := Tree.stem.inj hst; subst e2
      exact ⟨tU, TU, hu, hUv, hU⟩
    · exact hE.ext_u_in u' U_v' htl

theorem extEnvSat_cons_abs {U allowLem ρ N env u x tu tx}
    (hE : ExtEnvSat U allowLem ρ N env)
    (hu : symAt ρ u = some tu) (hx : symAt ρ x = some tx) (hb : BaseElem U allowLem N tx tu) :
    ExtEnvSat U allowLem ρ N (Tree.fork (Tree.fork (Tree.stem N1) (Tree.fork u x)) env) where
  is_list := IsEnvList.cons _ _ hE.is_list
  core := by rw [strip_ext_env_cons_stem]; exact hE.core
  ext_univ := fun u' U_v' hp => by
    unfold env_has_pair_m at hp; simp only [is_fork_m, pair_fst_m, pair_snd_m, triT] at hp
    have hne : tree_eq_m (Tree.stem N1) (Tree.stem Tree.leaf) = Tree.stem Tree.leaf := rfl
    rw [hne] at hp; exact hE.ext_univ u' U_v' hp
  ext_abs := fun u' x' hp => by
    change selT (selT (tree_eq_m (Tree.stem N1) (Tree.stem N1)) (selT (tree_eq_m u u') (tree_eq_m x x') (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf)) Tree.leaf (env_has_pair_m env (Tree.stem N1) u' x') = Tree.leaf at hp
    rw [tree_eq_refl] at hp; simp only [selT] at hp
    rcases selT_cases hp with ⟨heq, _⟩ | ⟨_, htl⟩
    · obtain ⟨e1, e2⟩ := and_inv heq
      rw [tree_eq_inv _ _ e1] at hu; rw [tree_eq_inv _ _ e2] at hx
      exact ⟨tu, tx, hu, hx, hb⟩
    · exact hE.ext_abs u' x' htl
  ext_u_in := fun u' U_v' hp => by
    unfold env_lookup_tagged_m at hp; simp only [is_fork_m, pair_fst_m, pair_snd_m, triT] at hp
    have hne : tree_eq_m (Tree.stem N1) (Tree.stem Tree.leaf) = Tree.stem Tree.leaf := rfl
    rw [hne] at hp; exact hE.ext_u_in u' U_v' hp

private theorem env_has_pair_stem_cons_nonstem {s a b tl u v : Tree} (hns : ∀ s', a ≠ Tree.stem s') :
    env_has_pair_m (Tree.fork (Tree.fork a b) tl) (Tree.stem s) u v = env_has_pair_m tl (Tree.stem s) u v := by
  show selT (selT (tree_eq_m a (Tree.stem s)) _ _) _ (env_has_pair_m tl (Tree.stem s) u v) = _
  rw [tree_eq_ne (hns s)]; rfl

private theorem env_lookup_stem_cons_nonstem {s a b tl u : Tree} (hns : ∀ s', a ≠ Tree.stem s') :
    env_lookup_tagged_m (Tree.fork (Tree.fork a b) tl) (Tree.stem s) u = env_lookup_tagged_m tl (Tree.stem s) u := by
  show selT (selT (tree_eq_m a (Tree.stem s)) _ _) _ (env_lookup_tagged_m tl (Tree.stem s) u) = _
  rw [tree_eq_ne (hns s)]; rfl

private theorem env_has_pair_stem_cons_leaf {s tl u v : Tree} :
    env_has_pair_m (Tree.fork Tree.leaf tl) (Tree.stem s) u v = env_has_pair_m tl (Tree.stem s) u v := rfl

private theorem env_lookup_stem_cons_leaf {s tl u : Tree} :
    env_lookup_tagged_m (Tree.fork Tree.leaf tl) (Tree.stem s) u = env_lookup_tagged_m tl (Tree.stem s) u := rfl

private theorem env_has_pair_stem_assume_eq_pair {s env a b u v : Tree} :
    env_has_pair_m (assume_eq_pair_m env a b) (Tree.stem s) u v = env_has_pair_m env (Tree.stem s) u v := by
  let P := fun x => env_has_pair_m x (Tree.stem s) u v = env_has_pair_m env (Tree.stem s) u v
  unfold assume_eq_pair_m
  refine selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem not_stem_of_leaf) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => rfl) (fun _ => ?_)
  refine selT_ind (P := P)
    (fun _ => selT_ind (P := P)
      (fun _ => by change env_has_pair_m (Tree.fork (Tree.fork _ _) (Tree.fork (Tree.fork _ _) env)) _ _ _ = _; rw [env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _), env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)])
      (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _))) (fun _ => ?_)
  exact selT_ind (P := P)
    (fun _ => selT_ind (P := P)
      (fun _ => by change env_has_pair_m (Tree.fork (Tree.fork _ _) (Tree.fork (Tree.fork _ _) env)) _ _ _ = _; rw [env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _), env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)])
      (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)))
    (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _))

private theorem env_lookup_stem_assume_eq_pair {s env a b u : Tree} :
    env_lookup_tagged_m (assume_eq_pair_m env a b) (Tree.stem s) u = env_lookup_tagged_m env (Tree.stem s) u := by
  let P := fun x => env_lookup_tagged_m x (Tree.stem s) u = env_lookup_tagged_m env (Tree.stem s) u
  unfold assume_eq_pair_m
  refine selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem not_stem_of_leaf) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => rfl) (fun _ => ?_)
  refine selT_ind (P := P)
    (fun _ => selT_ind (P := P)
      (fun _ => by change env_lookup_tagged_m (Tree.fork (Tree.fork _ _) (Tree.fork (Tree.fork _ _) env)) _ _ = _; rw [env_lookup_stem_cons_nonstem (not_stem_of_fork _ _), env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)])
      (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _))) (fun _ => ?_)
  exact selT_ind (P := P)
    (fun _ => selT_ind (P := P)
      (fun _ => by change env_lookup_tagged_m (Tree.fork (Tree.fork _ _) (Tree.fork (Tree.fork _ _) env)) _ _ = _; rw [env_lookup_stem_cons_nonstem (not_stem_of_fork _ _), env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)])
      (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)))
    (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _))

private theorem env_has_pair_stem_Ty_assume {s env tv u k1 k2 : Tree} :
    env_has_pair_m (Ty_assume_m env tv u) (Tree.stem s) k1 k2 = env_has_pair_m env (Tree.stem s) k1 k2 := by
  let P := fun x => env_has_pair_m x (Tree.stem s) k1 k2 = env_has_pair_m env (Tree.stem s) k1 k2
  unfold Ty_assume_m
  refine selT_ind (P := P) (fun _ => rfl) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => rfl)) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => by change env_has_pair_m (Tree.fork (Tree.fork _ _) _) _ _ _ = _; rw [env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _), env_has_pair_stem_assume_eq_pair]) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => ?_)
  exact selT_ind (P := P)
    (fun _ => selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem not_stem_of_leaf)
      (fun _ => selT_ind (P := P) (fun _ => rfl) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _))))
    (fun _ => rfl)

private theorem env_lookup_stem_Ty_assume {s env tv u k : Tree} :
    env_lookup_tagged_m (Ty_assume_m env tv u) (Tree.stem s) k = env_lookup_tagged_m env (Tree.stem s) k := by
  let P := fun x => env_lookup_tagged_m x (Tree.stem s) k = env_lookup_tagged_m env (Tree.stem s) k
  unfold Ty_assume_m
  refine selT_ind (P := P) (fun _ => rfl) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => rfl)) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => by change env_lookup_tagged_m (Tree.fork (Tree.fork _ _) _) _ _ = _; rw [env_lookup_stem_cons_nonstem (not_stem_of_fork _ _), env_lookup_stem_assume_eq_pair]) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => ?_)
  refine selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => ?_)
  exact selT_ind (P := P)
    (fun _ => selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem not_stem_of_leaf)
      (fun _ => selT_ind (P := P) (fun _ => rfl) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _))))
    (fun _ => rfl)

theorem extEnvSat_Ty_assume_core {U allowLem ρ N env tv u a T}
    (hE : ExtEnvSat U allowLem ρ N env) (hu : symAt ρ u = some a)
    (hT : Den ρ tv T) (hB : BUp (N + 1) T a) :
    ExtEnvSat U allowLem ρ N (Ty_assume_m env tv u) where
  is_list  := isEnvList_Ty_assume hE.is_list tv u
  core     := by rw [Ty_assume_strip hE.is_list]; exact Ty_assume_sound hE.core hu hT hB
  ext_univ := fun u' U' hp => by rw [env_has_pair_stem_Ty_assume] at hp; exact hE.ext_univ u' U' hp
  ext_abs  := fun u' x' hp => by rw [env_has_pair_stem_Ty_assume] at hp; exact hE.ext_abs u' x' hp
  ext_u_in := fun u' U' hp => by rw [env_lookup_stem_Ty_assume] at hp; exact hE.ext_u_in u' U' hp

theorem Ty_assume_extTy_noop {ρ N env tv u tag dat}
    (hE : EnvSat ρ N env) (hT : Den ρ tv (tExtTy tag dat)) :
    Ty_assume_m env tv u = env := by
  unfold Ty_assume_m
  refine selT_ind (P := fun r => r = env) (fun _ => rfl) (fun _ => ?_)
  have hT' := resolve_sound hE (natToTree 16) hT
  generalize resolve_head_m (natToTree 16) env tv = r at hT' ⊢
  refine selT_ind (P := fun x => x = env) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨X, rfl⟩ := v_is_sym_inv h1
    refine selT_ind (P := fun x => x = env) (fun hu => ?_) (fun _ => rfl)
    obtain ⟨kv, hkv⟩ := is_stem_inv hu
    obtain ⟨l, hls, htag, hkey, _⟩ := lookup_tagged_sat hE hkv
    obtain ⟨u0, T0, k, rl, hu0, ⟨P0, hP0⟩⟩ := layer_inv7 hls htag
    rw [rl] at hkey; simp only [pair_fst_m, pair_snd_m, triT] at hkey; subst hkey
    have e1 := den_sym_inv hT'; rw [hu0] at e1; injection e1 with e2
    subst e2; exact False.elim (extTy_not_tySem tag dat hP0)
  refine selT_ind (P := fun x => x = env) (fun hwe => ?_) (fun _ => ?_)
  · obtain ⟨p, hp⟩ := is_stem_inv hwe
    obtain ⟨_, _, ta, tb, _, he, _, _⟩ := Ty_wait_pair_sound hE hp hT'
    exact False.elim (extTy_ne_eq tag dat ta tb he)
  refine selT_ind (P := fun x => x = env) (fun hws => ?_) (fun _ => ?_)
  · obtain ⟨p, hp⟩ := is_stem_inv hws
    obtain ⟨_, _, ta, tb, _, he, _, _⟩ := Ty_wait_pair_sound hE hp hT'
    exact False.elim (extTy_ne_sigma tag dat ta tb he)
  refine selT_ind (P := fun x => x = env) (fun hwp => ?_) (fun _ => ?_)
  · obtain ⟨p, hp⟩ := is_stem_inv hwp
    obtain ⟨_, _, ta, tb, _, he, _, _⟩ := Ty_wait_pair_sound hE hp hT'
    exact False.elim (extTy_ne_pi tag dat ta tb he)
  refine selT_ind (P := fun x => x = env) (fun hwu => ?_) (fun _ => ?_)
  · obtain ⟨kv, hkv⟩ := is_stem_inv hwu
    obtain ⟨k, _, he⟩ := Ty_univ_level_sound hE hkv hT'
    exact False.elim (extTy_ne_univ tag dat k he)
  refine selT_ind (P := fun x => x = env) (fun hww => ?_) (fun _ => ?_)
  · obtain ⟨p, hp⟩ := is_stem_inv hww
    obtain ⟨_, _, ta, tb, _, he, _, _⟩ := Ty_wait_pair_sound hE hp hT'
    exact False.elim (extTy_ne_w tag dat ta tb he)
  · refine selT_ind (P := fun x => x = env) (fun hp => ?_) (fun _ => rfl)
    exact False.elim (extTy_not_pred tag dat (Ty_is_pred_sound hp hT'))

theorem extEnvSat_Ty_assume_extTy {U allowLem ρ N env tv u tag dat}
    (hE : ExtEnvSat U allowLem ρ N env) (hT : Den ρ tv (tExtTy tag dat)) :
    ExtEnvSat U allowLem ρ N (Ty_assume_m env tv u) where
  is_list  := isEnvList_Ty_assume hE.is_list tv u
  core     := by rw [Ty_assume_strip hE.is_list, Ty_assume_extTy_noop hE.core hT]; exact hE.core
  ext_univ := fun u' U' hp => by rw [env_has_pair_stem_Ty_assume] at hp; exact hE.ext_univ u' U' hp
  ext_abs  := fun u' x' hp => by rw [env_has_pair_stem_Ty_assume] at hp; exact hE.ext_abs u' x' hp
  ext_u_in := fun u' U' hp => by rw [env_lookup_stem_Ty_assume] at hp; exact hE.ext_u_in u' U' hp

def ExtGoalOk (U : Tree → Tree → Prop) (allowLem : Prop) (N : Nat)
    (ρ : List Tree) (env : Tree) (goal : Tree) : Prop :=
  ∀ M_T M_v,
    ExtEnvSat U allowLem ρ N env →
    Sim ρ (pair_fst_m goal) M_T →
    Sim ρ (pair_snd_m goal) M_v →
    ∃ T t, Reaches M_T T ∧ Reaches M_v t ∧ ExtElem U allowLem N T t

def ExtGoOk (U : Tree → Tree → Prop) (allowLem : Prop) (N : Nat) (goM : Tree → Tree) : Prop :=
  ∀ ρ env goal pf,
    goM (Tree.fork (Tree.fork env (lenT ρ)) (Tree.fork goal pf)) = Tree.leaf →
    ExtGoalOk U allowLem N ρ env goal

def ExtSoundHandler (U : Tree → Tree → Prop) (allowLem : Prop)
    (hM : Tree → (Tree → Tree) → Tree → Tree) : Prop :=
  ∀ N go goM fl1 ρ env goal op k,
    flen fl1 < N →
    ExtGoOk U allowLem N goM →
    hM go goM (Tree.fork fl1 (Tree.fork (Tree.fork env (lenT ρ)) (Tree.fork goal (Tree.fork op k)))) = Tree.leaf →
    ExtGoalOk U allowLem N ρ env goal

private theorem eff_engine_ext_step_sound {U allowLem}
    {hM : Tree → (Tree → Tree) → Tree → Tree} (hs : ExtSoundHandler U allowLem hM)
    {N : Nat} {go : Tree} {goM : Tree → Tree} {fl1 : Tree}
    (hflt : flen fl1 < N) (ih : ExtGoOk U allowLem N goM)
    {env goal pf : Tree} {ρ : List Tree}
    (hr : selT (env_pruned_m env) Tree.leaf
      (selT (is_eff_op_m pf)
        (hM go goM (Tree.fork fl1 (Tree.fork (Tree.fork env (lenT ρ))
          (Tree.fork goal (Tree.fork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf))))))
        (Tree.stem Tree.leaf)) = Tree.leaf) :
    ExtGoalOk U allowLem N ρ env goal := by
  rcases selT_cases hr with ⟨hp, _⟩ | ⟨_, hr1⟩
  · intro M_T M_v hE _ _
    rw [env_pruned_strip hE.is_list] at hp
    exact absurd hp (env_not_pruned hE.core)
  · rcases selT_cases hr1 with ⟨_, hh⟩ | ⟨_, hf⟩
    · exact hs N go goM fl1 ρ env goal _ _ hflt ih hh
    · exact Tree.noConfusion hf

theorem eff_engine_ext_sound {U allowLem} (h : Tree) (hC1 : Tree → (Tree → Tree) → Tree)
    (hM : Tree → (Tree → Tree) → Tree → Tree) (hs : ExtSoundHandler U allowLem hM) (N : Nat) :
    ∀ fl, flen fl ≤ N → ExtGoOk U allowLem N (eff_engine_m h hC1 hM fl) := by
  intro fl
  induction fl with
  | leaf => intro _ _ _ _ _ hr; exact Tree.noConfusion hr
  | stem fl1 ih =>
    intro hle ρ env goal pf hr
    have hflt : flen fl1 < N := hle
    exact eff_engine_ext_step_sound hs hflt (ih (Nat.le_of_lt hflt)) hr
  | fork _ fl1 _ ih =>
    intro hle ρ env goal pf hr
    have hflt : flen fl1 < N := hle
    exact eff_engine_ext_step_sound hs hflt (ih (Nat.le_of_lt hflt)) hr

theorem check_eff_ext_m_sound {U allowLem} {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree} (hs : ExtSoundHandler U allowLem hM)
    {fuel T v pf : Tree} (hchk : check_eff_m h hC1 hM fuel T v pf = Tree.leaf) :
    ExtElem U allowLem (flen fuel) T v := by
  have hg := eff_engine_ext_sound h hC1 hM hs (flen fuel) fuel (Nat.le_refl _) [] Tree.leaf
    (Tree.fork (Tree.fork Tree.leaf (Tree.stem T)) (Tree.fork Tree.leaf (Tree.stem v))) pf hchk
    (Machine.done T) (Machine.done v) extEnvSat_nil
    (sim_den (DenMach.done (Den.conc T))) (sim_den (DenMach.done (Den.conc v)))
  obtain ⟨T', v', hT', hv', hel⟩ := hg
  have e1 : T' = T := mAdvance_det hT' (reaches_done T); subst e1
  have e2 : v' = v := mAdvance_det hv' (reaches_done v); subst e2
  exact hel

theorem handle_ext_sound {U allowLem tag}
    {stepM nextM : Tree → (Tree → Tree) → Tree → Tree}
    (hs : ExtSoundHandler U allowLem stepM) (hn : ExtSoundHandler U allowLem nextM) :
    ExtSoundHandler U allowLem (fun go goM fr =>
      selT (selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
             (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
               (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) tag)
               (Tree.stem Tree.leaf))
             (Tree.stem Tree.leaf))
        (stepM go goM (Tree.fork (pair_fst_m fr) (Tree.fork (pair_fst_m (pair_snd_m fr))
          (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m fr)))
            (Tree.fork (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
              (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))))))
        (nextM go goM fr)) := by
  intro N go goM fl1 ρ env goal op k hflt hgo h
  rcases selT_cases h with ⟨_, h1⟩ | ⟨_, h2⟩
  · simp only [pair_fst_m, pair_snd_m, triT] at h1
    exact hs N go goM fl1 ρ env goal _ k hflt hgo h1
  · exact hn N go goM fl1 ρ env goal op k hflt hgo h2

theorem h_ext_core_sound {U allowLem} :
    ExtSoundHandler U allowLem (fun _ _ fr =>
      H_FULL_m (run_full_c1 (pair_fst_m fr)) (run_full_m (pair_fst_m fr))
        (Tree.fork (pair_fst_m fr)
          (Tree.fork (Tree.fork (strip_ext_env_m (pair_fst_m (pair_fst_m (pair_snd_m fr))))
            (pair_snd_m (pair_fst_m (pair_snd_m fr))))
            (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m fr)))
              (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))
                (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))))) := by
  intro N go goM fl1 ρ env goal op k hflt _ h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  intro M_T M_v hE hST hSv
  have hg := H_FULL_m_sound (flen fl1) N (run_full_c1 fl1) (run_full_m fl1)
    fl1 ρ (strip_ext_env_m env) goal op k hflt (run_full_goOk fl1) h M_T M_v hE.core hST hSv
  obtain ⟨T, t, hRT, hRt, hlo⟩ := hg
  exact ⟨T, t, hRT, hRt, ExtElem.base T t (Or.inl hlo)⟩

-- ================================================================
-- 5. Shared Extension Helper Soundness
-- ================================================================

theorem Ops_call_k_ext_sound {U allowLem N} {go : Tree} {goM : Tree → Tree}
    {fl env goal k arg : Tree} {ρ : List Tree}
    (hgo : ExtGoOk U allowLem N goM)
    (h : Ops_call_k_m go goM fl (Tree.fork env (lenT ρ)) goal k arg = Tree.leaf) :
    ExtGoalOk U allowLem N ρ env goal := by
  unfold Ops_call_k_m at h
  rcases selT_cases h with ⟨_, hreq⟩ | ⟨_, hf⟩
  · exact hgo ρ env goal _ hreq
  · exact Tree.noConfusion hf

theorem ext_ty_dat_sound {ρ : List Tree} {n tag : Nat} {env tv T dat_v : Tree}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : ext_ty_dat_m env (natToTree tag) tv = Tree.stem dat_v)
    (hT : Den ρ tv T) :
    ∃ d, Den ρ dat_v d ∧ T = tExtTy tag d := by
  unfold ext_ty_dat_m at h
  rcases selT_cases h with ⟨hiw, h1⟩ | ⟨_, hf⟩
  · have hiw' : is_wait_of_m KernelTree.t_Univ_h tv = Tree.leaf := hiw
    rw [Ty_wait_dat_strip hl] at h1
    obtain ⟨dp, rfl, hdp⟩ := Ty_wait_dat_sound hE hiw' hT
    rcases selT_cases h1 with ⟨hc, hst⟩ | ⟨_, hf⟩
    · obtain ⟨hfk, hc1⟩ := and_inv hc
      obtain ⟨hstL, hteq⟩ := and_inv hc1
      obtain ⟨tl, tr, rfl, hdl, hdr⟩ := v_is_fork_sound hfk hdp
      obtain ⟨ts, rfl, hds⟩ := v_is_stem_sound hstL hdl
      have es := tree_eq_inv _ _ hteq
      rw [es] at hds
      have ets := den_conc_inv hds; subst ets
      have ed := Tree.stem.inj hst; subst ed
      exact ⟨tr, hdr, rfl⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem is_ext_val_sound {ρ : List Tree} {n tag : Nat} {env tv T : Tree}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_ext_val_m env (natToTree tag) tv = Tree.leaf)
    (hT : Den ρ tv T) :
    ∃ d, T = tExtTy tag d := by
  unfold is_ext_val_m at h
  obtain ⟨dv, hdv⟩ := is_stem_inv h
  obtain ⟨d, _, he⟩ := ext_ty_dat_sound hl hE hdv hT
  exact ⟨d, he⟩

theorem is_ext_unit_sound {ρ : List Tree} {n tag : Nat} {env tv T : Tree}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_ext_unit_m env (natToTree tag) tv = Tree.leaf)
    (hT : Den ρ tv T) :
    T = tExtTy tag Tree.leaf := by
  unfold is_ext_unit_m at h
  rcases selT_cases h with ⟨hs, hleaf⟩ | ⟨_, hf⟩
  · obtain ⟨dv, hdv⟩ := is_stem_inv hs
    obtain ⟨d, hd, rfl⟩ := ext_ty_dat_sound hl hE hdv hT
    rw [hdv] at hleaf; simp only [pair_fst_m, triT] at hleaf
    have ed := v_is_leaf_sound hleaf hd
    subst ed; rfl
  · exact Tree.noConfusion hf

theorem ext_set_level_sound {ρ : List Tree} {n : Nat} {env tv T kv : Tree}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : ext_set_level_m env tv = Tree.stem kv)
    (hT : Den ρ tv T) :
    ∃ k : Nat, kv = natToTree k ∧ T = tSetUniv k := by
  unfold ext_set_level_m at h
  rcases selT_cases h with ⟨hs, h1⟩ | ⟨_, hf⟩
  · obtain ⟨dv, hdv⟩ := is_stem_inv hs
    obtain ⟨d, hd, rfl⟩ := ext_ty_dat_sound (tag := 6) hl hE hdv hT
    rw [hdv] at h1; simp only [pair_fst_m, triT] at h1
    rcases selT_cases h1 with ⟨hc, hst⟩ | ⟨_, hf⟩
    · obtain ⟨hconc, hnat⟩ := and_inv hc
      obtain ⟨kv0, rfl⟩ := is_stem_inv hconc
      simp only [pair_fst_m, triT] at hnat hst
      have ed := den_conc_inv hd; subst ed
      obtain ⟨k, rfl⟩ := Nat_inv hnat
      exact ⟨k, (Tree.stem.inj hst).symm, rfl⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem is_core_univ_v_sound {ρ : List Tree} {n : Nat} {env tv T : Tree}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_core_univ_v_m env tv = Tree.leaf)
    (hT : Den ρ tv T) : ∃ k, T = tUniv k := by
  unfold is_core_univ_v_m at h; rw [Ty_univ_level_strip hl] at h
  obtain ⟨kv, hkv⟩ := is_stem_inv h
  obtain ⟨k, _, he⟩ := Ty_univ_level_sound hE hkv hT
  exact ⟨k, he⟩

theorem is_small_or_sup_v_sound {ρ n env tv T}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_small_or_sup_v_m env tv = Tree.leaf) (hT : Den ρ tv T) : IsLowerPredic T := by
  unfold is_small_or_sup_v_m at h
  rcases or_inv h with hc | hs
  · exact Or.inl (is_core_univ_v_sound hl hE hc hT)
  · exact Or.inr (is_ext_unit_sound hl hE hs hT)

theorem is_upto_mahlo_v_sound {ρ n env tv T}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_upto_mahlo_v_m env tv = Tree.leaf) (hT : Den ρ tv T) : IsUptoMahlo T := by
  unfold is_upto_mahlo_v_m at h
  rcases or_inv h with h1 | h2
  · exact Or.inl (is_small_or_sup_v_sound hl hE h1 hT)
  · exact Or.inr (is_ext_unit_sound hl hE h2 hT)

theorem is_upto_pi3_v_sound {ρ n env tv T}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_upto_pi3_v_m env tv = Tree.leaf) (hT : Den ρ tv T) : IsUptoPi3 T := by
  unfold is_upto_pi3_v_m at h
  rcases or_inv h with h1 | h2
  · exact Or.inl (is_upto_mahlo_v_sound hl hE h1 hT)
  · exact Or.inr (is_ext_unit_sound hl hE h2 hT)

theorem is_upto_iprop_v_sound {ρ n env tv T}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_upto_iprop_v_m env tv = Tree.leaf) (hT : Den ρ tv T) : IsUptoIProp T := by
  unfold is_upto_iprop_v_m at h
  rcases or_inv h with h1 | h2
  · exact Or.inl (is_upto_pi3_v_sound hl hE h1 hT)
  · exact Or.inr (is_ext_unit_sound hl hE h2 hT)

theorem is_set_univ_v_sound {ρ n env tv T}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_set_univ_v_m env tv = Tree.leaf) (hT : Den ρ tv T) : ∃ k, T = tSetUniv k := by
  unfold is_set_univ_v_m at h
  obtain ⟨kv, hkv⟩ := is_stem_inv h
  obtain ⟨k, _, he⟩ := ext_set_level_sound hl hE hkv hT
  exact ⟨k, he⟩

theorem is_upto_set_v_sound {ρ n env tv T}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_upto_set_v_m env tv = Tree.leaf) (hT : Den ρ tv T) : IsUptoSet T := by
  unfold is_upto_set_v_m at h
  rcases or_inv h with h1 | h2
  · exact Or.inl (is_upto_iprop_v_sound hl hE h1 hT)
  · exact Or.inr (is_set_univ_v_sound hl hE h2 hT)

theorem is_upto_bm_v_sound {ρ n env tv T}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_upto_bm_v_m env tv = Tree.leaf) (hT : Den ρ tv T) : IsUptoBigMahlo T := by
  unfold is_upto_bm_v_m at h
  rcases or_inv h with h1 | h2
  · exact Or.inl (is_upto_set_v_sound hl hE h1 hT)
  · exact Or.inr (is_ext_unit_sound hl hE h2 hT)

theorem is_upto_meas_v_sound {ρ n env tv T}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_upto_meas_v_m env tv = Tree.leaf) (hT : Den ρ tv T) : IsUptoMeas T := by
  unfold is_upto_meas_v_m at h
  rcases or_inv h with h1 | h2
  · exact Or.inl (is_upto_bm_v_sound hl hE h1 hT)
  · exact Or.inr (is_ext_unit_sound hl hE h2 hT)

theorem is_upto_woodin_v_sound {ρ n env tv T}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_upto_woodin_v_m env tv = Tree.leaf) (hT : Den ρ tv T) : IsUptoWoodin T := by
  unfold is_upto_woodin_v_m at h
  rcases or_inv h with h1 | h2
  · exact Or.inl (is_upto_meas_v_sound hl hE h1 hT)
  · exact Or.inr (is_ext_unit_sound hl hE h2 hT)

theorem is_ext_self_univ_sound {ρ n env tv T}
    (hl : IsEnvList env) (hE : EnvSat ρ n (strip_ext_env_m env))
    (h : is_ext_self_univ_m env tv = Tree.leaf) (hT : Den ρ tv T) :
    ∃ tag dat, T = tExtTy tag dat := by
  unfold is_ext_self_univ_m at h
  rcases or_inv h with h1 | h
  · exact ⟨1, Tree.leaf, is_ext_unit_sound hl hE h1 hT⟩
  rcases or_inv h with h1 | h
  · exact ⟨3, Tree.leaf, is_ext_unit_sound hl hE h1 hT⟩
  rcases or_inv h with h1 | h
  · exact ⟨4, Tree.leaf, is_ext_unit_sound hl hE h1 hT⟩
  rcases or_inv h with h1 | h
  · exact ⟨5, Tree.leaf, is_ext_unit_sound hl hE h1 hT⟩
  rcases or_inv h with h1 | h
  · obtain ⟨k, hk⟩ := is_set_univ_v_sound hl hE h1 hT; exact ⟨6, natToTree k, hk⟩
  rcases or_inv h with h1 | h
  · obtain ⟨d, hd⟩ := is_ext_val_sound (tag := 7) hl hE h1 hT; exact ⟨7, d, hd⟩
  rcases or_inv h with h1 | h
  · exact ⟨8, Tree.leaf, is_ext_unit_sound hl hE h1 hT⟩
  rcases or_inv h with h1 | h
  · exact ⟨9, Tree.leaf, is_ext_unit_sound hl hE h1 hT⟩
  rcases or_inv h with h1 | h2
  · exact ⟨10, Tree.leaf, is_ext_unit_sound hl hE h1 hT⟩
  · exact ⟨11, Tree.leaf, is_ext_unit_sound hl hE h2 hT⟩

theorem ext_assume_sound {U allowLem ρ N env tv u a TA}
    (hU_ext : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat)
    (hE : ExtEnvSat U allowLem ρ N env) (hu : symAt ρ u = some a)
    (hA : Den ρ tv TA) (hdom : CoreElem TA a ∨ U TA a) :
    ExtEnvSat U allowLem ρ N (ext_assume_m env tv u) := by
  unfold ext_assume_m
  refine selT_ind (P := ExtEnvSat U allowLem ρ N) (fun _ => hE) (fun _ => ?_)
  have hAr : Den ρ (resolve_head_m (natToTree 16) env tv) TA := by
    rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hA
  generalize resolve_head_m (natToTree 16) env tv = r at hAr ⊢
  refine selT_ind (P := ExtEnvSat U allowLem ρ N) (fun hsym => ?_) (fun _ => ?_)
  · obtain ⟨x, rfl⟩ := v_is_sym_inv hsym
    refine selT_ind (P := ExtEnvSat U allowLem ρ N) (fun _ => ?_) (fun _ => ?_)
    · have hbase : BaseElem U allowLem N TA a := by
        rcases hdom with ⟨lvl, P, hP, hPa⟩ | hUa
        · exact Or.inl (by rw [BLo_succ]; exact Or.inr ⟨lvl, P, hP, hPa⟩)
        · exact Or.inr (Or.inl hUa)
      exact extEnvSat_cons_abs hE hu (den_sym_inv hAr) hbase
    · rcases hdom with ⟨lvl, P, hP, hPa⟩ | hUa
      · exact extEnvSat_Ty_assume_core hE hu hAr ((bridge (N + 1) hP a).2 hPa)
      · obtain ⟨tag, dat, rfl⟩ := hU_ext TA a hUa
        exact extEnvSat_Ty_assume_extTy hE hAr
  · refine selT_ind (P := ExtEnvSat U allowLem ρ N) (fun hsu => ?_) (fun _ => ?_)
    · rcases hdom with ⟨lvl, P, hP, _⟩ | hUa
      · obtain ⟨tag, dat, rfl⟩ := is_ext_self_univ_sound hE.is_list hE.core hsu hAr
        exact False.elim (extTy_not_tySem tag dat hP)
      · exact extEnvSat_cons_univ hE hu hAr hUa
    · rcases hdom with ⟨lvl, P, hP, hPa⟩ | hUa
      · exact extEnvSat_Ty_assume_core hE hu hAr ((bridge (N + 1) hP a).2 hPa)
      · obtain ⟨tag, dat, rfl⟩ := hU_ext TA a hUa
        exact extEnvSat_Ty_assume_extTy hE hAr

theorem ext_univ_fam_sound {U allowLem N tag} {go : Tree} {goM : Tree → Tree}
    {fl env U_v A fam k dat TA TF : Tree} {ρ : List Tree}
    (hU_ext : ∀ T v, U T v → ∃ tg d, T = tExtTy tg d)
    (hgo : ExtGoOk U allowLem N goM) (hE : ExtEnvSat U allowLem ρ N env)
    (hU : Den ρ U_v (tExtTy tag dat)) (hA : Den ρ A TA) (hF : Den ρ fam TF)
    (h : ext_univ_fam_m go goM fl (Tree.fork env (lenT ρ)) U_v A fam k = Tree.leaf) :
    U (tExtTy tag dat) TA ∧
    (∀ a B, (CoreElem TA a ∨ U TA a) → EvalsTo TF a B → U (tExtTy tag dat) B) := by
  unfold ext_univ_fam_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  obtain ⟨h1, h2⟩ := and_inv h
  have hGA := Ops_call_k_ext_sound hgo h1 (Machine.done (tExtTy tag dat)) (Machine.done TA)
    hE (sim_den (DenMach.done hU)) (sim_den (DenMach.done hA))
  obtain ⟨Tu, TA', hTu, hTA', helA⟩ := hGA
  have e1 : Tu = tExtTy tag dat := mAdvance_det hTu (reaches_done _); subst e1
  have e2 : TA' = TA := mAdvance_det hTA' (reaches_done _); subst e2
  refine ⟨extElem_extTy_inv helA, fun a B hdom hFB => ?_⟩
  rcases selT_cases h2 with ⟨hk, hgoB⟩ | ⟨_, hgoB⟩
  · obtain ⟨TB, rfl, hTB⟩ := v_k_shaped_sound hk hF
    have eB : B = TB := evalsTo_det hFB (evals_K TB a); subst eB
    have hGB := Ops_call_k_ext_sound hgo hgoB (Machine.done (tExtTy tag dat)) (Machine.done B)
      hE (sim_den (DenMach.done hU)) (sim_den (DenMach.done hTB))
    obtain ⟨Tu, TB', hTu, hTB', helB⟩ := hGB
    have e1 : Tu = tExtTy tag dat := mAdvance_det hTu (reaches_done _); subst e1
    have e2 : TB' = B := mAdvance_det hTB' (reaches_done _); subst e2
    exact extElem_extTy_inv helB
  · have hE1 : ExtEnvSat U allowLem (ρ ++ [a]) N (ext_assume_m env A (lenT ρ)) :=
      ext_assume_sound hU_ext (extEnvSat_ext (ext_app ρ [a]) hE) (symAt_len ρ a [])
        (den_ext (ext_app ρ [a]) hA) hdom
    rw [← lenT_snoc ρ a] at hgoB
    have hGB := Ops_call_k_ext_sound hgo hgoB (Machine.done (tExtTy tag dat)) (Machine.run TF a [])
      hE1 (sim_den (DenMach.done (den_ext (ext_app ρ [a]) hU)))
      (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hF) (Den.sym (symAt_len ρ a [])) DenStack.nil))
    obtain ⟨Tu, B', hTu, hB', helB⟩ := hGB
    have e1 : Tu = tExtTy tag dat := mAdvance_det hTu (reaches_done _); subst e1
    have e2 : B' = B := evalsTo_det hB' hFB; subst e2
    exact extElem_extTy_inv helB

theorem ext_pi_intro_step_sound {U allowLem N} {go : Tree} {goM : Tree → Tree}
    {fl env tv vv u_ok k T t : Tree} {ρ : List Tree}
    (hgo : ExtGoOk U allowLem N goM) (hE : ExtEnvSat U allowLem ρ N env)
    (hDT : Den ρ tv T) (hDt : Den ρ vv t)
    (hu_ok : u_ok = Tree.leaf → ∀ A F, T = tPi A F → ∃ tag dat, A = tExtTy tag dat)
    (h : ext_pi_intro_step_m go goM fl (Tree.fork env (lenT ρ)) tv vv u_ok k = Tree.leaf) :
    ExtElem U allowLem N T t := by
  unfold ext_pi_intro_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hpi, h1⟩ | ⟨_, hf⟩
  · obtain ⟨p, hp⟩ := is_stem_inv hpi
    have hp' : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem p := by
      rw [← Ty_wait_pair_strip hE.is_list]; exact hp
    obtain ⟨va, vf, TA, TF, rfl, rfl, hda, hdf⟩ := Ty_wait_pair_sound hE.core hp' hDT
    rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
    have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
      rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
    rcases selT_cases h1 with ⟨huok, hgo1⟩ | ⟨_, h2⟩
    · have hstep : ∀ a, U TA a → ∃ B y, EvalsTo TF a B ∧ EvalsTo t a y ∧ ExtElem U allowLem N B y := fun a ha => by
        have hE1 := extEnvSat_cons_univ (extEnvSat_ext (ext_app ρ [a]) hE)
          (symAt_len ρ a []) (den_ext (ext_app ρ [a]) hdar) ha
        rw [← lenT_snoc ρ a] at hgo1
        exact Ops_call_k_ext_sound hgo hgo1 (Machine.run TF a []) (Machine.run t a [])
          hE1 (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hdf) (Den.sym (symAt_len ρ a [])) DenStack.nil))
          (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hDt) (Den.sym (symAt_len ρ a [])) DenStack.nil))
      exact ExtElem.pi_univ TA TF t (hu_ok huok TA TF rfl)
        (fun a ha => let ⟨B, _, hB, _, _⟩ := hstep a ha; ⟨B, hB⟩)
        (fun a ha => let ⟨_, y, _, hy, _⟩ := hstep a ha; ⟨y, hy⟩)
        (fun a B y ha hFB hvy => let ⟨B0, y0, hB0, hy0, hel⟩ := hstep a ha
          (evalsTo_det hB0 hFB ▸ evalsTo_det hy0 hvy ▸ hel))
    · rcases selT_cases h2 with ⟨hsym, h3⟩ | ⟨_, hf⟩
      · obtain ⟨x, hx⟩ := v_is_sym_inv hsym
        rw [hx] at h3 hdar; simp only [pair_fst_m, pair_snd_m, triT] at h3
        rcases selT_cases h3 with ⟨_, hgo2⟩ | ⟨_, hf⟩
        · have hstep : ∀ a, BaseElem U allowLem N TA a → ∃ B y, EvalsTo TF a B ∧ EvalsTo t a y ∧ ExtElem U allowLem N B y := fun a ha => by
            have hE1 := extEnvSat_cons_abs (extEnvSat_ext (ext_app ρ [a]) hE)
              (symAt_len ρ a []) (symAt_ext (ext_app ρ [a]) (den_sym_inv hdar)) ha
            rw [← lenT_snoc ρ a] at hgo2
            exact Ops_call_k_ext_sound hgo hgo2 (Machine.run TF a []) (Machine.run t a [])
              hE1 (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hdf) (Den.sym (symAt_len ρ a [])) DenStack.nil))
              (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hDt) (Den.sym (symAt_len ρ a [])) DenStack.nil))
          exact ExtElem.pi_abs TA TF t
            (fun a ha => let ⟨B, _, hB, _, _⟩ := hstep a ha; ⟨B, hB⟩)
            (fun a ha => let ⟨_, y, _, hy, _⟩ := hstep a ha; ⟨y, hy⟩)
            (fun a B y ha hFB hvy => let ⟨B0, y0, hB0, hy0, hel⟩ := hstep a ha
              (evalsTo_det hB0 hFB ▸ evalsTo_det hy0 hvy ▸ hel))
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem ext_abs_var_sound {U allowLem N} {env tv vv T t : Tree} {ρ : List Tree}
    (hE : ExtEnvSat U allowLem ρ N env) (hDT : Den ρ tv T) (hDt : Den ρ vv t)
    (h : ext_abs_var_m (Tree.fork env (lenT ρ)) tv vv = Tree.leaf) :
    ExtElem U allowLem N T t := by
  unfold ext_abs_var_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hx, h1⟩ | ⟨_, hf⟩
  · obtain ⟨x, rfl⟩ := v_is_sym_inv hx
    simp only [pair_snd_m, triT] at h1
    rcases selT_cases h1 with ⟨_, h2⟩ | ⟨_, hf⟩
    · rcases selT_cases h2 with ⟨hy, hhas⟩ | ⟨_, hf⟩
      · obtain ⟨y, rfl⟩ := v_is_sym_inv hy
        simp only [pair_snd_m, triT] at hhas
        obtain ⟨tu, tx, htu, htx, hb⟩ := hE.ext_abs y x hhas
        have e1 : T = tx := by have := den_sym_inv hDT; rw [htx] at this; exact (Option.some.inj this).symm
        have e2 : t = tu := by have := den_sym_inv hDt; rw [htu] at this; exact (Option.some.inj this).symm
        subst e1; subst e2
        exact ExtElem.base T t hb
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

/-- Closure contract for `ext_univ_closure_m` on a specific extension universe `TU = tExtTy tag dat`. -/
structure UnivClosed (U : Tree → Tree → Prop) (TU : Tree) : Prop where
  pred  : ∀ P, IsPredShape P → U TU P
  eq    : ∀ a b, U TU (tEq a b)
  sigma : ∀ A F, U TU A → (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U TU B) → U TU (tSigma A F)
  pi    : ∀ A F, U TU A → (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U TU B) → U TU (tPi A F)
  w     : ∀ A F, U TU A → (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U TU B) → U TU (tW A F)

theorem ext_univ_closure_sound {U allowLem N tag} {go : Tree} {goM : Tree → Tree}
    {fl env U_v vv sub k dat t : Tree} {ρ : List Tree}
    (hU_ext : ∀ T v, U T v → ∃ tg d, T = tExtTy tg d)
    (hC : UnivClosed U (tExtTy tag dat))
    (hgo : ExtGoOk U allowLem N goM) (hE : ExtEnvSat U allowLem ρ N env)
    (hDU : Den ρ U_v (tExtTy tag dat)) (hDt : Den ρ vv t)
    (h : ext_univ_closure_m go goM fl (Tree.fork env (lenT ρ)) U_v vv sub k = Tree.leaf) :
    U (tExtTy tag dat) t := by
  unfold ext_univ_closure_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, hp⟩ | ⟨_, h1⟩
  · exact hC.pred t (Ty_is_pred_sound hp hDt)
  rcases selT_cases h1 with ⟨_, heq⟩ | ⟨_, h2⟩
  · obtain ⟨p, hp⟩ := is_stem_inv heq
    rw [Ty_wait_pair_strip hE.is_list] at hp
    obtain ⟨_, _, ta, tb, _, rfl, _, _⟩ := Ty_wait_pair_sound hE.core hp hDt
    exact hC.eq ta tb
  rcases selT_cases h2 with ⟨_, hsig⟩ | ⟨_, h3⟩
  · rcases selT_cases hsig with ⟨hp, hfam⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp'⟩ := is_stem_inv hp
      have hp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Sigma_h vv = Tree.stem p := by
        rw [← Ty_wait_pair_strip hE.is_list]; exact hp'
      obtain ⟨va, vf, TA, TF, rfl, rfl, hda, hdf⟩ := Ty_wait_pair_sound hE.core hp0 hDt
      rw [hp'] at hfam; simp only [pair_fst_m, pair_snd_m, triT] at hfam
      obtain ⟨hA, hB⟩ := ext_univ_fam_sound hU_ext hgo hE hDU hda hdf hfam
      exact hC.sigma TA TF hA hB
    · exact Tree.noConfusion hf
  rcases selT_cases h3 with ⟨_, hpi⟩ | ⟨_, h4⟩
  · rcases selT_cases hpi with ⟨hp, hfam⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp'⟩ := is_stem_inv hp
      have hp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h vv = Tree.stem p := by
        rw [← Ty_wait_pair_strip hE.is_list]; exact hp'
      obtain ⟨va, vf, TA, TF, rfl, rfl, hda, hdf⟩ := Ty_wait_pair_sound hE.core hp0 hDt
      rw [hp'] at hfam; simp only [pair_fst_m, pair_snd_m, triT] at hfam
      obtain ⟨hA, hB⟩ := ext_univ_fam_sound hU_ext hgo hE hDU hda hdf hfam
      exact hC.pi TA TF hA hB
    · exact Tree.noConfusion hf
  rcases selT_cases h4 with ⟨_, hw⟩ | ⟨_, h5⟩
  · rcases selT_cases hw with ⟨hp, hfam⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp'⟩ := is_stem_inv hp
      have hp0 : Ty_wait_pair_m (strip_ext_env_m env) t_W_h vv = Tree.stem p := by
        rw [← Ty_wait_pair_strip hE.is_list]; exact hp'
      obtain ⟨va, vf, TA, TF, rfl, rfl, hda, hdf⟩ := Ty_wait_pair_sound hE.core hp0 hDt
      rw [hp'] at hfam; simp only [pair_fst_m, pair_snd_m, triT] at hfam
      obtain ⟨hA, hB⟩ := ext_univ_fam_sound hU_ext hgo hE hDU hda hdf hfam
      exact hC.w TA TF hA hB
    · exact Tree.noConfusion hf
  rcases selT_cases h5 with ⟨_, hvar⟩ | ⟨_, hf⟩
  · rcases selT_cases hvar with ⟨hsym, hhas⟩ | ⟨_, hf⟩
    · obtain ⟨y, rfl⟩ := v_is_sym_inv hsym
      simp only [pair_snd_m, triT] at hhas
      obtain ⟨tU, TU, hy, hUv, hU⟩ := hE.ext_univ y U_v hhas
      have e1 : t = tU := by have := den_sym_inv hDt; rw [hy] at this; exact (Option.some.inj this).symm
      have e2 : TU = tExtTy tag dat := den_det hUv hDU
      subst e1; subst e2; exact hU
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem ext_subuniv_form_sound {U allowLem N tag} {go : Tree} {goM : Tree → Tree}
    {fl env U_v vv k dat t : Tree} {ρ : List Tree}
    (hgo : ExtGoOk U allowLem N goM) (hE : ExtEnvSat U allowLem ρ N env)
    (hDU : Den ρ U_v (tExtTy tag dat)) (hDt : Den ρ vv t)
    (h : ext_subuniv_form_m go goM fl (Tree.fork env (lenT ρ)) U_v vv k = Tree.leaf) :
    ∃ A B, t = tSubUniv A B ∧ U (tExtTy tag dat) A ∧ U (tExtTy tag dat) B := by
  unfold ext_subuniv_form_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hs, h1⟩ | ⟨_, hf⟩
  · obtain ⟨ab, hab⟩ := is_stem_inv hs
    obtain ⟨dab, hdab, rfl⟩ := ext_ty_dat_sound (tag := 0) hE.is_list hE.core hab hDt
    rw [hab] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
    obtain ⟨hfk, h2⟩ := and_inv h1
    obtain ⟨hgo1, hgo2⟩ := and_inv h2
    obtain ⟨A, B, rfl, hA, hB⟩ := v_is_fork_sound hfk hdab
    have hG1 := Ops_call_k_ext_sound hgo hgo1 (Machine.done (tExtTy tag dat)) (Machine.done A)
      hE (sim_den (DenMach.done hDU)) (sim_den (DenMach.done hA))
    obtain ⟨Tu1, A', h1a, h1b, helA⟩ := hG1
    have e1 := mAdvance_det h1a (reaches_done _); rw [e1] at helA
    have e2 := mAdvance_det h1b (reaches_done _); rw [e2] at helA
    have hG2 := Ops_call_k_ext_sound hgo hgo2 (Machine.done (tExtTy tag dat)) (Machine.done B)
      hE (sim_den (DenMach.done hDU)) (sim_den (DenMach.done hB))
    obtain ⟨Tu2, B', h2a, h2b, helB⟩ := hG2
    have e3 := mAdvance_det h2a (reaches_done _); rw [e3] at helB
    have e4 := mAdvance_det h2b (reaches_done _); rw [e4] at helB
    exact ⟨A, B, rfl, extElem_extTy_inv helA, extElem_extTy_inv helB⟩
  · exact Tree.noConfusion hf

theorem ext_groth_form_sound {U allowLem N tag} {go : Tree} {goM : Tree → Tree}
    {fl env U_v vv k dat t : Tree} {ρ : List Tree}
    (hgo : ExtGoOk U allowLem N goM) (hE : ExtEnvSat U allowLem ρ N env)
    (hDU : Den ρ U_v (tExtTy tag dat)) (hDt : Den ρ vv t)
    (h : ext_groth_form_m go goM fl (Tree.fork env (lenT ρ)) U_v vv k = Tree.leaf) :
    ∃ X, t = tGrothUniv X ∧ U (tExtTy tag dat) X := by
  unfold ext_groth_form_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hs, h1⟩ | ⟨_, hf⟩
  · obtain ⟨Xv, hXv⟩ := is_stem_inv hs
    obtain ⟨X, hX, rfl⟩ := ext_ty_dat_sound (tag := 7) hE.is_list hE.core hXv hDt
    rw [hXv] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
    have hG := Ops_call_k_ext_sound hgo h1 (Machine.done (tExtTy tag dat)) (Machine.done X)
      hE (sim_den (DenMach.done hDU)) (sim_den (DenMach.done hX))
    obtain ⟨Tu, X', h1a, h1b, helX⟩ := hG
    have e1 := mAdvance_det h1a (reaches_done _); rw [e1] at helX
    have e2 := mAdvance_det h1b (reaches_done _); rw [e2] at helX
    exact ⟨X, rfl, extElem_extTy_inv helX⟩
  · exact Tree.noConfusion hf

-- ================================================================
-- 6. Modular Soundness of Each of the 10 Extension Steps
-- ================================================================

structure SuperClosed (U : Tree → Tree → Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat
  sup_cl   : UnivClosed U tSuperUniv
  sup_univ : ∀ k, U tSuperUniv (tUniv k)
  sup_sub  : ∀ A B, U tSuperUniv A → U tSuperUniv B → U tSuperUniv (tSubUniv A B)
  sub_cl   : ∀ A B, UnivClosed U (tSubUniv A B)
  sub_l    : ∀ A B, U (tSubUniv A B) A
  sub_r    : ∀ A B, U (tSubUniv A B) B

theorem step_super_sound {U allowLem} (hS : SuperClosed U) : ExtSoundHandler U allowLem step_super_m := by
  intro N go goM fl1 ρ env goal op k _ hgo h M_T M_v hE hST hSv
  unfold step_super_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨heg, h1⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv heg
      have hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = Tree.stem p := by
        rw [← eval_goal_strip hE.is_list]; exact hp
      obtain ⟨tv, vv, T, t, rfl, hRT, hDT, hRt, hDt⟩ := eval_goal_sim hE.core hST hSv hp0
      rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
      refine ⟨T, t, hRT, hRt, ?_⟩
      rcases selT_cases h1 with ⟨_, hpi⟩ | ⟨_, h2⟩
      · rcases selT_cases hpi with ⟨hwp, hstep⟩ | ⟨_, hf⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv hwp
          have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem pp := by
            rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
          obtain ⟨va, vf, TA, TF, rfl, rfl, hda, _⟩ := Ty_wait_pair_sound hE.core hpp0 hDT
          rw [hpp] at hstep; simp only [pair_fst_m, pair_snd_m, triT] at hstep
          exact ext_pi_intro_step_sound hgo hE hDT hDt (fun huok A F hEq => by
            unfold tPi at hEq; injection hEq with _ hR; injection hR with _ hP; injection hP with eA _
            subst eA
            have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
              rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
            exact ⟨1, Tree.leaf, is_ext_unit_sound hE.is_list hE.core huok hdar⟩) hstep
        · exact Tree.noConfusion hf
      rcases selT_cases h2 with ⟨_, habs⟩ | ⟨_, h3⟩
      · exact ext_abs_var_sound hE hDT hDt habs
      rcases selT_cases h3 with ⟨hsup, h4⟩ | ⟨_, h5⟩
      · have eT : T = tSuperUniv := is_ext_unit_sound hE.is_list hE.core hsup hDT; subst eT
        refine ExtElem.base tSuperUniv t (Or.inr (Or.inl ?_))
        rcases selT_cases h4 with ⟨_, hcu⟩ | ⟨_, h4a⟩
        · obtain ⟨k0, rfl⟩ := is_core_univ_v_sound hE.is_list hE.core hcu hDt; exact hS.sup_univ k0
        rcases selT_cases h4a with ⟨_, hsub⟩ | ⟨_, hcl⟩
        · obtain ⟨A, B, rfl, hA, hB⟩ := ext_subuniv_form_sound hgo hE hDT hDt hsub
          exact hS.sup_sub A B hA hB
        · exact ext_univ_closure_sound hS.ext_only hS.sup_cl hgo hE hDT hDt hcl
      rcases selT_cases h5 with ⟨hsub, h6⟩ | ⟨_, hf⟩
      · obtain ⟨ab, hab⟩ := is_stem_inv hsub
        obtain ⟨dab, hdab, rfl⟩ := ext_ty_dat_sound (tag := 0) hE.is_list hE.core hab hDT
        rw [hab] at h6; simp only [pair_fst_m, pair_snd_m, triT] at h6
        rcases selT_cases h6 with ⟨hfk, h7⟩ | ⟨_, hf⟩
        · obtain ⟨A, B, rfl, hA, hB⟩ := v_is_fork_sound hfk hdab
          refine ExtElem.base (tSubUniv A B) t (Or.inr (Or.inl ?_))
          rcases selT_cases h7 with ⟨_, hseed⟩ | ⟨_, hcl⟩
          · rcases or_inv hseed with hl | hr
            · have heq := tree_eq_inv _ _ hl; rw [check_eq_go_strip _ _ _ hE.is_list] at heq
              have e := (check_eq_sound hE.core fl1 hDt hA).1 heq; rw [e]; exact hS.sub_l A B
            · have heq := tree_eq_inv _ _ hr; rw [check_eq_go_strip _ _ _ hE.is_list] at heq
              have e := (check_eq_sound hE.core fl1 hDt hB).1 heq; rw [e]; exact hS.sub_r A B
          · exact ext_univ_closure_sound hS.ext_only (hS.sub_cl A B) hgo hE hDT hDt hcl
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

structure MahloClosed (U : Tree → Tree → Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat
  m_cl     : UnivClosed U tMahlo
  m_lower  : ∀ X, IsLowerPredic X → U tMahlo X
  m_sub    : ∀ A B, U tMahlo A → U tMahlo B → U tMahlo (tSubUniv A B)
  m_sm     : ∀ F, U tMahlo (tSubMahlo F)
  sm_cl    : ∀ F, UnivClosed U (tSubMahlo F)
  sm_lower : ∀ F X, IsLowerPredic X → U (tSubMahlo F) X
  sm_refl  : ∀ F X Y, U (tSubMahlo F) X → EvalsTo F X Y → U (tSubMahlo F) Y

theorem step_mahlo_sound {U allowLem} (hM : MahloClosed U) : ExtSoundHandler U allowLem step_mahlo_m := by
  intro N go goM fl1 ρ env goal op k _ hgo h M_T M_v hE hST hSv
  unfold step_mahlo_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨heg, h1⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv heg
      have hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (selT (selT (tree_eq_m (pair_fst_m op) (natToTree 9)) (is_fork_m (pair_snd_m op)) (Tree.stem Tree.leaf)) (pair_fst_m (pair_snd_m op)) (pair_snd_m op)) = Tree.stem p := by
        rw [← eval_goal_strip hE.is_list]; exact hp
      obtain ⟨tv, vv, T, t, rfl, hRT, hDT, hRt, hDt⟩ := eval_goal_sim hE.core hST hSv hp0
      rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
      refine ⟨T, t, hRT, hRt, ?_⟩
      rcases selT_cases h1 with ⟨_, hpi⟩ | ⟨_, h2⟩
      · rcases selT_cases hpi with ⟨hwp, hstep⟩ | ⟨_, hf⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv hwp
          have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem pp := by
            rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
          obtain ⟨va, vf, TA, TF, rfl, rfl, hda, _⟩ := Ty_wait_pair_sound hE.core hpp0 hDT
          rw [hpp] at hstep; simp only [pair_fst_m, pair_snd_m, triT] at hstep
          exact ext_pi_intro_step_sound hgo hE hDT hDt (fun huok A F hEq => by
            unfold tPi at hEq; injection hEq with _ hR; injection hR with _ hP; injection hP with eA _
            subst eA
            have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
              rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
            exact ⟨3, Tree.leaf, is_ext_unit_sound hE.is_list hE.core huok hdar⟩) hstep
        · exact Tree.noConfusion hf
      rcases selT_cases h2 with ⟨_, habs⟩ | ⟨_, h3⟩
      · exact ext_abs_var_sound hE hDT hDt habs
      rcases selT_cases h3 with ⟨hm, h4⟩ | ⟨_, h5⟩
      · have eT : T = tMahlo := is_ext_unit_sound hE.is_list hE.core hm hDT; subst eT
        refine ExtElem.base tMahlo t (Or.inr (Or.inl ?_))
        rcases selT_cases h4 with ⟨_, hlow⟩ | ⟨_, h4a⟩
        · exact hM.m_lower t (is_small_or_sup_v_sound hE.is_list hE.core hlow hDt)
        rcases selT_cases h4a with ⟨_, hsub⟩ | ⟨_, h4b⟩
        · obtain ⟨A, B, rfl, hA, hB⟩ := ext_subuniv_form_sound hgo hE hDT hDt hsub
          exact hM.m_sub A B hA hB
        rcases selT_cases h4b with ⟨_, hsm⟩ | ⟨_, hcl⟩
        · rcases selT_cases hsm with ⟨hs, _⟩ | ⟨_, hf⟩
          · obtain ⟨Fv, hFv⟩ := is_stem_inv hs
            obtain ⟨F, _, rfl⟩ := ext_ty_dat_sound (tag := 2) hE.is_list hE.core hFv hDt
            exact hM.m_sm F
          · exact Tree.noConfusion hf
        · exact ext_univ_closure_sound hM.ext_only hM.m_cl hgo hE hDT hDt hcl
      rcases selT_cases h5 with ⟨hsm, h6⟩ | ⟨_, hf⟩
      · obtain ⟨Fv, hFv⟩ := is_stem_inv hsm
        obtain ⟨F, hF, rfl⟩ := ext_ty_dat_sound (tag := 2) hE.is_list hE.core hFv hDT
        rw [hFv] at h6; simp only [pair_fst_m, pair_snd_m, triT] at h6
        refine ExtElem.base (tSubMahlo F) t (Or.inr (Or.inl ?_))
        rcases selT_cases h6 with ⟨_, hlow⟩ | ⟨_, h6a⟩
        · exact hM.sm_lower F t (is_small_or_sup_v_sound hE.is_list hE.core hlow hDt)
        rcases selT_cases h6a with ⟨_, hclop⟩ | ⟨_, hcl⟩
        · rcases selT_cases hclop with ⟨hem, hrest⟩ | ⟨_, hf⟩
          · obtain ⟨fx, hfx⟩ := is_stem_inv hem
            rw [eval_mach_strip hE.is_list] at hfx
            obtain ⟨Y, hFY, hDfx⟩ := eval_mach_sim hE.core
              (sim_den (DenMach.run hF (Den.conc (pair_snd_m (pair_snd_m op))) DenStack.nil)) hfx
            rw [← eval_mach_strip hE.is_list] at hfx
            rw [hfx] at hrest; simp only [pair_fst_m, pair_snd_m, triT] at hrest
            obtain ⟨heqc, hgoX⟩ := and_inv hrest
            have heq := tree_eq_inv _ _ heqc; rw [check_eq_go_strip _ _ _ hE.is_list] at heq
            have eY := (check_eq_sound hE.core fl1 hDt hDfx).1 heq; rw [eY]
            have hGX := Ops_call_k_ext_sound hgo hgoX (Machine.done (tSubMahlo F))
              (Machine.done (pair_snd_m (pair_snd_m op))) hE
              (sim_den (DenMach.done hDT)) (sim_den (DenMach.done (Den.conc _)))
            obtain ⟨Tu, X', h1a, h1b, helX⟩ := hGX
            have e1 := mAdvance_det h1a (reaches_done _); rw [e1] at helX
            have e2 := mAdvance_det h1b (reaches_done _); rw [e2] at helX
            exact hM.sm_refl F _ Y (extElem_extTy_inv helX) hFY
          · exact Tree.noConfusion hf
        · exact ext_univ_closure_sound hM.ext_only (hM.sm_cl F) hgo hE hDT hDt hcl
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

structure Pi3Closed (U : Tree → Tree → Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat
  p_cl     : UnivClosed U tPi3Univ
  p_lower  : ∀ X, IsUptoMahlo X → U tPi3Univ X
  p_sub    : ∀ A B, U tPi3Univ A → U tPi3Univ B → U tPi3Univ (tSubUniv A B)
  p_sm     : ∀ F, U tPi3Univ (tSubMahlo F)

theorem step_pi3_sound {U allowLem} (hP : Pi3Closed U) : ExtSoundHandler U allowLem step_pi3_m := by
  intro N go goM fl1 ρ env goal op k _ hgo h M_T M_v hE hST hSv
  unfold step_pi3_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨heg, h1⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv heg
      have hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = Tree.stem p := by
        rw [← eval_goal_strip hE.is_list]; exact hp
      obtain ⟨tv, vv, T, t, rfl, hRT, hDT, hRt, hDt⟩ := eval_goal_sim hE.core hST hSv hp0
      rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
      refine ⟨T, t, hRT, hRt, ?_⟩
      rcases selT_cases h1 with ⟨_, hpi⟩ | ⟨_, h2⟩
      · rcases selT_cases hpi with ⟨hwp, hstep⟩ | ⟨_, hf⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv hwp
          have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem pp := by
            rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
          obtain ⟨va, vf, TA, TF, rfl, rfl, hda, _⟩ := Ty_wait_pair_sound hE.core hpp0 hDT
          rw [hpp] at hstep; simp only [pair_fst_m, pair_snd_m, triT] at hstep
          exact ext_pi_intro_step_sound hgo hE hDT hDt (fun huok A F hEq => by
            unfold tPi at hEq; injection hEq with _ hR; injection hR with _ hP0; injection hP0 with eA _
            subst eA
            have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
              rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
            exact ⟨4, Tree.leaf, is_ext_unit_sound hE.is_list hE.core huok hdar⟩) hstep
        · exact Tree.noConfusion hf
      rcases selT_cases h2 with ⟨_, habs⟩ | ⟨_, h3⟩
      · exact ext_abs_var_sound hE hDT hDt habs
      rcases selT_cases h3 with ⟨hp3, h4⟩ | ⟨_, hf⟩
      · have eT : T = tPi3Univ := is_ext_unit_sound hE.is_list hE.core hp3 hDT; subst eT
        refine ExtElem.base tPi3Univ t (Or.inr (Or.inl ?_))
        rcases selT_cases h4 with ⟨_, hlow⟩ | ⟨_, h4a⟩
        · exact hP.p_lower t (is_upto_mahlo_v_sound hE.is_list hE.core hlow hDt)
        rcases selT_cases h4a with ⟨_, hsub⟩ | ⟨_, h4b⟩
        · obtain ⟨A, B, rfl, hA, hB⟩ := ext_subuniv_form_sound hgo hE hDT hDt hsub
          exact hP.p_sub A B hA hB
        rcases selT_cases h4b with ⟨_, hsm⟩ | ⟨_, hcl⟩
        · rcases selT_cases hsm with ⟨hs, _⟩ | ⟨_, hf⟩
          · obtain ⟨Fv, hFv⟩ := is_stem_inv hs
            obtain ⟨F, _, rfl⟩ := ext_ty_dat_sound (tag := 2) hE.is_list hE.core hFv hDt
            exact hP.p_sm F
          · exact Tree.noConfusion hf
        · exact ext_univ_closure_sound hP.ext_only hP.p_cl hgo hE hDT hDt hcl
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

structure ImpredClosed (U : Tree → Tree → Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat
  ip_pred  : ∀ P, IsPredShape P → U tIProp P
  ip_eq    : ∀ a b, U tIProp (tEq a b)
  ip_sigma : ∀ A F, U tIProp A → (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U tIProp B) → U tIProp (tSigma A F)
  ip_pi    : ∀ A F, (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U tIProp B) → U tIProp (tPi A F)

theorem step_impred_sound {U allowLem} (hI : ImpredClosed U) : ExtSoundHandler U allowLem step_impred_m := by
  intro N go goM fl1 ρ env goal op k _ hgo h M_T M_v hE hST hSv
  unfold step_impred_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨heg, h1⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv heg
      have hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = Tree.stem p := by
        rw [← eval_goal_strip hE.is_list]; exact hp
      obtain ⟨tv, vv, T, t, rfl, hRT, hDT, hRt, hDt⟩ := eval_goal_sim hE.core hST hSv hp0
      rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
      refine ⟨T, t, hRT, hRt, ?_⟩
      rcases selT_cases h1 with ⟨_, hpi⟩ | ⟨_, h2⟩
      · rcases selT_cases hpi with ⟨hwp, hstep⟩ | ⟨_, hf⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv hwp
          have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem pp := by
            rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
          obtain ⟨va, vf, TA, TF, rfl, rfl, hda, _⟩ := Ty_wait_pair_sound hE.core hpp0 hDT
          rw [hpp] at hstep; simp only [pair_fst_m, pair_snd_m, triT] at hstep
          exact ext_pi_intro_step_sound hgo hE hDT hDt (fun huok A F hEq => by
            unfold tPi at hEq; injection hEq with _ hR; injection hR with _ hP0; injection hP0 with eA _
            subst eA
            have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
              rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
            exact ⟨5, Tree.leaf, is_ext_unit_sound hE.is_list hE.core huok hdar⟩) hstep
        · exact Tree.noConfusion hf
      rcases selT_cases h2 with ⟨_, habs⟩ | ⟨_, h3⟩
      · exact ext_abs_var_sound hE hDT hDt habs
      rcases selT_cases h3 with ⟨hip, h4⟩ | ⟨_, hf⟩
      · have eT : T = tIProp := is_ext_unit_sound hE.is_list hE.core hip hDT; subst eT
        refine ExtElem.base tIProp t (Or.inr (Or.inl ?_))
        rcases selT_cases h4 with ⟨_, hpr⟩ | ⟨_, h4a⟩
        · exact hI.ip_pred t (Ty_is_pred_sound hpr hDt)
        rcases selT_cases h4a with ⟨_, heq⟩ | ⟨_, h4b⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv heq
          rw [Ty_wait_pair_strip hE.is_list] at hpp
          obtain ⟨_, _, ta, tb, _, rfl, _, _⟩ := Ty_wait_pair_sound hE.core hpp hDt
          exact hI.ip_eq ta tb
        rcases selT_cases h4b with ⟨_, hsig⟩ | ⟨_, h4c⟩
        · rcases selT_cases hsig with ⟨hp1, hfam⟩ | ⟨_, hf⟩
          · obtain ⟨pp, hpp⟩ := is_stem_inv hp1
            have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Sigma_h vv = Tree.stem pp := by
              rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
            obtain ⟨va, vf, TA, TF, rfl, rfl, hda, hdf⟩ := Ty_wait_pair_sound hE.core hpp0 hDt
            rw [hpp] at hfam; simp only [pair_fst_m, pair_snd_m, triT] at hfam
            obtain ⟨hA, hB⟩ := ext_univ_fam_sound hI.ext_only hgo hE hDT hda hdf hfam
            exact hI.ip_sigma TA TF hA hB
          · exact Tree.noConfusion hf
        rcases selT_cases h4c with ⟨_, hvar⟩ | ⟨_, h4d⟩
        · rcases selT_cases hvar with ⟨hsym, hhas⟩ | ⟨_, hf⟩
          · obtain ⟨y, rfl⟩ := v_is_sym_inv hsym; simp only [pair_snd_m, triT] at hhas
            obtain ⟨tU, TU, hy, hUv, hU⟩ := hE.ext_univ y tv hhas
            have e1 : t = tU := by have := den_sym_inv hDt; rw [hy] at this; exact (Option.some.inj this).symm
            have e2 : TU = tIProp := den_det hUv hDT
            subst e1; subst e2; exact hU
          · exact Tree.noConfusion hf
        rcases selT_cases h4d with ⟨_, hfa⟩ | ⟨_, hf⟩
        · rcases selT_cases hfa with ⟨hp1, hbody⟩ | ⟨_, hf⟩
          · obtain ⟨pp, hpp⟩ := is_stem_inv hp1
            have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h vv = Tree.stem pp := by
              rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
            obtain ⟨va, vf, TA, TF, rfl, rfl, hda, hdf⟩ := Ty_wait_pair_sound hE.core hpp0 hDt
            rw [hpp] at hbody; simp only [pair_fst_m, pair_snd_m, triT] at hbody
            obtain ⟨_, hgo_body⟩ := and_inv hbody
            have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
              rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
            refine hI.ip_pi TA TF (fun a B hdom hFB => ?_)
            rcases selT_cases hgo_body with ⟨hk, hgoB⟩ | ⟨_, hgoB⟩
            · obtain ⟨TB, rfl, hTB⟩ := v_k_shaped_sound hk hdf
              have eB : B = TB := evalsTo_det hFB (evals_K TB a); subst eB
              have hGB := Ops_call_k_ext_sound hgo hgoB (Machine.done tIProp) (Machine.done B)
                hE (sim_den (DenMach.done hDT)) (sim_den (DenMach.done hTB))
              obtain ⟨Tu, TB', h1a, h1b, helB⟩ := hGB
              have e1 := mAdvance_det h1a (reaches_done _); subst e1
              have e2 := mAdvance_det h1b (reaches_done _); subst e2
              exact extElem_extTy_inv helB
            · have hE1 := ext_assume_sound hI.ext_only (extEnvSat_ext (ext_app ρ [a]) hE)
                (symAt_len ρ a []) (den_ext (ext_app ρ [a]) hdar) hdom
              rw [← lenT_snoc ρ a] at hgoB
              have hGB := Ops_call_k_ext_sound hgo hgoB (Machine.done tIProp) (Machine.run TF a [])
                hE1 (sim_den (DenMach.done (den_ext (ext_app ρ [a]) hDT)))
                (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hdf) (Den.sym (symAt_len ρ a [])) DenStack.nil))
              obtain ⟨Tu, B', h1a, h1b, helB⟩ := hGB
              have e1 := mAdvance_det h1a (reaches_done _); subst e1
              have e2 := mAdvance_det h1b hFB; subst e2
              exact extElem_extTy_inv helB
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

structure ClassicalClosed (U : Tree → Tree → Prop) (allowLem : Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat
  s_cl     : ∀ j, UnivClosed U (tSetUniv j)
  s_lower  : ∀ j X, IsUptoIProp X → U (tSetUniv j) X
  s_cumul  : ∀ i j, i < j → U (tSetUniv j) (tSetUniv i)
  lem_ok   : allowLem
  ip_sound : ∀ P, U tIProp P → IPropSem P

theorem step_classical_sound {U allowLem} (hC : ClassicalClosed U allowLem) :
    ExtSoundHandler U allowLem step_classical_m := by
  intro N go goM fl1 ρ env goal op k _ hgo h M_T M_v hE hST hSv
  unfold step_classical_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨heg, h1⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv heg
      have hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = Tree.stem p := by
        rw [← eval_goal_strip hE.is_list]; exact hp
      obtain ⟨tv, vv, T, t, rfl, hRT, hDT, hRt, hDt⟩ := eval_goal_sim hE.core hST hSv hp0
      rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
      refine ⟨T, t, hRT, hRt, ?_⟩
      rcases selT_cases h1 with ⟨_, hpi⟩ | ⟨_, h2⟩
      · rcases selT_cases hpi with ⟨hwp, hstep⟩ | ⟨_, hf⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv hwp
          have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem pp := by
            rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
          obtain ⟨va, vf, TA, TF, rfl, rfl, hda, _⟩ := Ty_wait_pair_sound hE.core hpp0 hDT
          rw [hpp] at hstep; simp only [pair_fst_m, pair_snd_m, triT] at hstep
          exact ext_pi_intro_step_sound hgo hE hDT hDt (fun huok A F hEq => by
            unfold tPi at hEq; injection hEq with _ hR; injection hR with _ hP0; injection hP0 with eA _
            subst eA
            have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
              rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
            obtain ⟨j, hj⟩ := is_set_univ_v_sound hE.is_list hE.core huok hdar
            exact ⟨6, natToTree j, hj⟩) hstep
        · exact Tree.noConfusion hf
      rcases selT_cases h2 with ⟨_, habs⟩ | ⟨_, h3⟩
      · exact ext_abs_var_sound hE hDT hDt habs
      rcases selT_cases h3 with ⟨hsl, h4⟩ | ⟨_, h5⟩
      · obtain ⟨lv, hlv⟩ := is_stem_inv hsl
        obtain ⟨lvl, rfl, rfl⟩ := ext_set_level_sound hE.is_list hE.core hlv hDT
        rw [hlv] at h4; simp only [pair_fst_m, pair_snd_m, triT] at h4
        refine ExtElem.base (tSetUniv lvl) t (Or.inr (Or.inl ?_))
        rcases selT_cases h4 with ⟨_, hlow⟩ | ⟨_, h4a⟩
        · exact hC.s_lower lvl t (is_upto_iprop_v_sound hE.is_list hE.core hlow hDt)
        rcases selT_cases h4a with ⟨_, hcum⟩ | ⟨_, hcl⟩
        · rcases selT_cases hcum with ⟨hsj, hlt⟩ | ⟨_, hf⟩
          · obtain ⟨jv, hjv⟩ := is_stem_inv hsj
            obtain ⟨j, rfl, rfl⟩ := ext_set_level_sound hE.is_list hE.core hjv hDt
            rw [hjv] at hlt; simp only [pair_fst_m, pair_snd_m, triT] at hlt
            exact hC.s_cumul j lvl (nat_lt_sound hlt)
          · exact Tree.noConfusion hf
        · exact ext_univ_closure_sound hC.ext_only (hC.s_cl lvl) hgo hE hDT hDt hcl
      rcases selT_cases h5 with ⟨_, hlem⟩ | ⟨_, hf⟩
      · rcases selT_cases hlem with ⟨hwp, h6⟩ | ⟨_, hf⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv hwp
          have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem pp := by
            rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
          obtain ⟨vdom, vfam, Tdom, Tfam, rfl, rfl, hddom, hdfam⟩ := Ty_wait_pair_sound hE.core hpp0 hDT
          rw [hpp] at h6; simp only [pair_fst_m, pair_snd_m, triT] at h6
          obtain ⟨hk, h7⟩ := and_inv h6
          obtain ⟨TP, hTf, hDP⟩ := v_k_shaped_sound hk hdfam; subst hTf
          obtain ⟨heq1, h8⟩ := and_inv h7
          obtain ⟨heq2, hgoP⟩ := and_inv h8
          have e1 := tree_eq_inv _ _ heq1; rw [check_eq_go_strip _ _ _ hE.is_list] at e1
          have mkFn : ∀ {a b ta tb}, Den ρ a ta → Den ρ b tb → Den ρ (Ty_v_fn_m a b) (tFn ta tb) := by
            intro a b ta tb ha hb
            have hk_den : ∀ {x tx}, Den ρ x tx → Den ρ (selT (is_stem_m x) (Tree.stem (Tree.fork Tree.leaf (pair_fst_m x))) (Tree.fork N1 (Tree.fork (Tree.stem Tree.leaf) x))) (Tree.fork Tree.leaf tx) := by
              intro x tx hx
              refine selT_ind (P := fun r => Den ρ r (Tree.fork Tree.leaf tx)) (fun hs => ?_) (fun _ => Den.forkv (Den.conc Tree.leaf) hx)
              obtain ⟨c, rfl⟩ := is_stem_inv hs; have ec := den_conc_inv hx; subst ec; exact Den.conc _
            have h1 := den_v_fork ha (hk_den hb)
            have h2 := hk_den h1
            unfold Ty_v_fn_m
            refine selT_ind (P := fun r => Den ρ r (tFn ta tb)) (fun hs => ?_) (fun _ => Den.forkv (Den.conc (Tree.stem t_Pi_h)) h2)
            obtain ⟨c, hc⟩ := is_stem_inv hs
            rw [hc] at h2 ⊢; have ec := den_conc_inv h2; subst ec; exact Den.conc _
          have hDexp : Den ρ (Ty_v_fn_m (Ty_v_fn_m (v_right_m vfam) (Tree.stem tEmpty)) (Tree.stem tEmpty))
              (tFn (tFn TP tEmpty) tEmpty) :=
            mkFn (mkFn hDP (Den.conc tEmpty)) (Den.conc tEmpty)
          have eDom : Tdom = tFn (tFn TP tEmpty) tEmpty := (check_eq_sound hE.core fl1 hddom hDexp).1 e1
          subst eDom
          have e2 := tree_eq_inv _ _ heq2; rw [check_eq_go_strip _ _ _ hE.is_list] at e2
          have eWit : t = tLemWitness := (check_eq_sound hE.core fl1 hDt (Den.conc tLemWitness)).1 e2
          subst eWit
          have hGP := Ops_call_k_ext_sound hgo hgoP (Machine.done tIProp) (Machine.done TP)
            hE (sim_den (DenMach.done (Den.conc tIProp))) (sim_den (DenMach.done hDP))
          obtain ⟨Tu, TP', h1a, h1b, helP⟩ := hGP
          have ea := mAdvance_det h1a (reaches_done _); rw [ea] at helP
          have eb := mAdvance_det h1b (reaches_done _); rw [eb] at helP
          exact ExtElem.base _ _ (Or.inr (Or.inr ⟨hC.lem_ok, TP, hC.ip_sound TP (extElem_extTy_inv helP), rfl, rfl⟩))
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

structure TGClosed (U : Tree → Tree → Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat
  g_cl     : ∀ X, UnivClosed U (tGrothUniv X)
  g_seed   : ∀ X, (IsUptoSet X ∨ ∃ Y, X = tGrothUniv Y) → U (tGrothUniv X) X
  g_lower  : ∀ X v, IsUptoSet v → U (tGrothUniv X) v
  g_cumul  : ∀ Y v, U (tGrothUniv Y) v → U (tGrothUniv (tGrothUniv Y)) v

theorem step_tg_sound {U allowLem} (hG : TGClosed U) : ExtSoundHandler U allowLem step_tg_m := by
  intro N go goM fl1 ρ env goal op k _ hgo h M_T M_v hE hST hSv
  unfold step_tg_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨heg, h1⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv heg
      have hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = Tree.stem p := by
        rw [← eval_goal_strip hE.is_list]; exact hp
      obtain ⟨tv, vv, T, t, rfl, hRT, hDT, hRt, hDt⟩ := eval_goal_sim hE.core hST hSv hp0
      rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
      refine ⟨T, t, hRT, hRt, ?_⟩
      rcases selT_cases h1 with ⟨_, hpi⟩ | ⟨_, h2⟩
      · rcases selT_cases hpi with ⟨hwp, hstep⟩ | ⟨_, hf⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv hwp
          have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem pp := by
            rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
          obtain ⟨va, vf, TA, TF, rfl, rfl, hda, _⟩ := Ty_wait_pair_sound hE.core hpp0 hDT
          rw [hpp] at hstep; simp only [pair_fst_m, pair_snd_m, triT] at hstep
          exact ext_pi_intro_step_sound hgo hE hDT hDt (fun huok A F hEq => by
            unfold tPi at hEq; injection hEq with _ hR; injection hR with _ hP0; injection hP0 with eA _
            subst eA
            have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
              rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
            obtain ⟨d, hd⟩ := is_ext_val_sound (tag := 7) hE.is_list hE.core huok hdar
            exact ⟨7, d, hd⟩) hstep
        · exact Tree.noConfusion hf
      rcases selT_cases h2 with ⟨_, habs⟩ | ⟨_, h3⟩
      · exact ext_abs_var_sound hE hDT hDt habs
      rcases selT_cases h3 with ⟨hg, h4⟩ | ⟨_, hf⟩
      · obtain ⟨sv, hsv⟩ := is_stem_inv hg
        obtain ⟨X, hX, rfl⟩ := ext_ty_dat_sound (tag := 7) hE.is_list hE.core hsv hDT
        rw [hsv] at h4; simp only [pair_fst_m, pair_snd_m, triT] at h4
        refine ExtElem.base (tGrothUniv X) t (Or.inr (Or.inl ?_))
        rcases selT_cases h4 with ⟨_, hseed⟩ | ⟨_, h4a⟩
        · obtain ⟨heqc, hor⟩ := and_inv hseed
          have heq := tree_eq_inv _ _ heqc; rw [check_eq_go_strip _ _ _ hE.is_list] at heq
          have e := (check_eq_sound hE.core fl1 hDt hX).1 heq; subst e
          rcases or_inv hor with hs1 | hs2
          · exact hG.g_seed t (Or.inl (is_upto_set_v_sound hE.is_list hE.core hs1 hX))
          · obtain ⟨Y, hY⟩ := is_ext_val_sound (tag := 7) hE.is_list hE.core hs2 hX
            exact hG.g_seed t (Or.inr ⟨Y, hY⟩)
        rcases selT_cases h4a with ⟨_, hlow⟩ | ⟨_, h4b⟩
        · exact hG.g_lower X t (is_upto_set_v_sound hE.is_list hE.core hlow hDt)
        rcases selT_cases h4b with ⟨_, hcum⟩ | ⟨_, hcl⟩
        · obtain ⟨hgX, hgo1⟩ := and_inv hcum
          obtain ⟨Y, rfl⟩ := is_ext_val_sound (tag := 7) hE.is_list hE.core hgX hX
          have hGY := Ops_call_k_ext_sound hgo hgo1 (Machine.done (tGrothUniv Y)) (Machine.done t)
            hE (sim_den (DenMach.done hX)) (sim_den (DenMach.done hDt))
          obtain ⟨Tu, t', h1a, h1b, helt⟩ := hGY
          have e1 := mAdvance_det h1a (reaches_done _); rw [e1] at helt
          have e2 := mAdvance_det h1b (reaches_done _); rw [e2] at helt
          exact hG.g_cumul Y t (extElem_extTy_inv helt)
        · exact ext_univ_closure_sound hG.ext_only (hG.g_cl X) hgo hE hDT hDt hcl
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

structure LCUnivClosed (U : Tree → Tree → Prop) (tag : Nat) (Lower : Tree → Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tg d, T = tExtTy tg d
  u_cl     : UnivClosed U (tExtTy tag Tree.leaf)
  u_lower  : ∀ X, Lower X → U (tExtTy tag Tree.leaf) X
  u_groth  : ∀ X, U (tExtTy tag Tree.leaf) X → U (tExtTy tag Tree.leaf) (tGrothUniv X)

theorem step_lc_mahlo_sound {U allowLem} (hL : LCUnivClosed U 8 IsUptoSet) :
    ExtSoundHandler U allowLem step_lc_mahlo_m := by
  intro N go goM fl1 ρ env goal op k _ hgo h M_T M_v hE hST hSv
  unfold step_lc_mahlo_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨heg, h1⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv heg
      have hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = Tree.stem p := by
        rw [← eval_goal_strip hE.is_list]; exact hp
      obtain ⟨tv, vv, T, t, rfl, hRT, hDT, hRt, hDt⟩ := eval_goal_sim hE.core hST hSv hp0
      rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
      refine ⟨T, t, hRT, hRt, ?_⟩
      rcases selT_cases h1 with ⟨_, hpi⟩ | ⟨_, h2⟩
      · rcases selT_cases hpi with ⟨hwp, hstep⟩ | ⟨_, hf⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv hwp
          have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem pp := by
            rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
          obtain ⟨va, vf, TA, TF, rfl, rfl, hda, _⟩ := Ty_wait_pair_sound hE.core hpp0 hDT
          rw [hpp] at hstep; simp only [pair_fst_m, pair_snd_m, triT] at hstep
          exact ext_pi_intro_step_sound hgo hE hDT hDt (fun huok A F hEq => by
            unfold tPi at hEq; injection hEq with _ hR; injection hR with _ hP0; injection hP0 with eA _
            subst eA
            have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
              rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
            exact ⟨8, Tree.leaf, is_ext_unit_sound hE.is_list hE.core huok hdar⟩) hstep
        · exact Tree.noConfusion hf
      rcases selT_cases h2 with ⟨_, habs⟩ | ⟨_, h3⟩
      · exact ext_abs_var_sound hE hDT hDt habs
      rcases selT_cases h3 with ⟨hu, h4⟩ | ⟨_, hf⟩
      · have eT : T = tBigMahlo := is_ext_unit_sound hE.is_list hE.core hu hDT; subst eT
        refine ExtElem.base tBigMahlo t (Or.inr (Or.inl ?_))
        rcases selT_cases h4 with ⟨_, hlow⟩ | ⟨_, h4a⟩
        · exact hL.u_lower t (is_upto_set_v_sound hE.is_list hE.core hlow hDt)
        rcases selT_cases h4a with ⟨_, hgr⟩ | ⟨_, hcl⟩
        · obtain ⟨X, rfl, hX⟩ := ext_groth_form_sound hgo hE hDT hDt hgr
          exact hL.u_groth X hX
        · exact ext_univ_closure_sound hL.ext_only hL.u_cl hgo hE hDT hDt hcl
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem step_meas_sound {U allowLem} (hL : LCUnivClosed U 9 IsUptoBigMahlo) :
    ExtSoundHandler U allowLem step_meas_m := by
  intro N go goM fl1 ρ env goal op k _ hgo h M_T M_v hE hST hSv
  unfold step_meas_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨heg, h1⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv heg
      have hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = Tree.stem p := by
        rw [← eval_goal_strip hE.is_list]; exact hp
      obtain ⟨tv, vv, T, t, rfl, hRT, hDT, hRt, hDt⟩ := eval_goal_sim hE.core hST hSv hp0
      rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
      refine ⟨T, t, hRT, hRt, ?_⟩
      rcases selT_cases h1 with ⟨_, hpi⟩ | ⟨_, h2⟩
      · rcases selT_cases hpi with ⟨hwp, hstep⟩ | ⟨_, hf⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv hwp
          have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem pp := by
            rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
          obtain ⟨va, vf, TA, TF, rfl, rfl, hda, _⟩ := Ty_wait_pair_sound hE.core hpp0 hDT
          rw [hpp] at hstep; simp only [pair_fst_m, pair_snd_m, triT] at hstep
          exact ext_pi_intro_step_sound hgo hE hDT hDt (fun huok A F hEq => by
            unfold tPi at hEq; injection hEq with _ hR; injection hR with _ hP0; injection hP0 with eA _
            subst eA
            have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
              rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
            exact ⟨9, Tree.leaf, is_ext_unit_sound hE.is_list hE.core huok hdar⟩) hstep
        · exact Tree.noConfusion hf
      rcases selT_cases h2 with ⟨_, habs⟩ | ⟨_, h3⟩
      · exact ext_abs_var_sound hE hDT hDt habs
      rcases selT_cases h3 with ⟨hu, h4⟩ | ⟨_, hf⟩
      · have eT : T = tMeasUniv := is_ext_unit_sound hE.is_list hE.core hu hDT; subst eT
        refine ExtElem.base tMeasUniv t (Or.inr (Or.inl ?_))
        rcases selT_cases h4 with ⟨_, hlow⟩ | ⟨_, h4a⟩
        · exact hL.u_lower t (is_upto_bm_v_sound hE.is_list hE.core hlow hDt)
        rcases selT_cases h4a with ⟨_, hgr⟩ | ⟨_, hcl⟩
        · obtain ⟨X, rfl, hX⟩ := ext_groth_form_sound hgo hE hDT hDt hgr
          exact hL.u_groth X hX
        · exact ext_univ_closure_sound hL.ext_only hL.u_cl hgo hE hDT hDt hcl
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem step_woodin_sound {U allowLem} (hL : LCUnivClosed U 10 IsUptoMeas) :
    ExtSoundHandler U allowLem step_woodin_m := by
  intro N go goM fl1 ρ env goal op k _ hgo h M_T M_v hE hST hSv
  unfold step_woodin_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨heg, h1⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv heg
      have hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = Tree.stem p := by
        rw [← eval_goal_strip hE.is_list]; exact hp
      obtain ⟨tv, vv, T, t, rfl, hRT, hDT, hRt, hDt⟩ := eval_goal_sim hE.core hST hSv hp0
      rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
      refine ⟨T, t, hRT, hRt, ?_⟩
      rcases selT_cases h1 with ⟨_, hpi⟩ | ⟨_, h2⟩
      · rcases selT_cases hpi with ⟨hwp, hstep⟩ | ⟨_, hf⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv hwp
          have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem pp := by
            rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
          obtain ⟨va, vf, TA, TF, rfl, rfl, hda, _⟩ := Ty_wait_pair_sound hE.core hpp0 hDT
          rw [hpp] at hstep; simp only [pair_fst_m, pair_snd_m, triT] at hstep
          exact ext_pi_intro_step_sound hgo hE hDT hDt (fun huok A F hEq => by
            unfold tPi at hEq; injection hEq with _ hR; injection hR with _ hP0; injection hP0 with eA _
            subst eA
            have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
              rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
            exact ⟨10, Tree.leaf, is_ext_unit_sound hE.is_list hE.core huok hdar⟩) hstep
        · exact Tree.noConfusion hf
      rcases selT_cases h2 with ⟨_, habs⟩ | ⟨_, h3⟩
      · exact ext_abs_var_sound hE hDT hDt habs
      rcases selT_cases h3 with ⟨hu, h4⟩ | ⟨_, hf⟩
      · have eT : T = tWoodinUniv := is_ext_unit_sound hE.is_list hE.core hu hDT; subst eT
        refine ExtElem.base tWoodinUniv t (Or.inr (Or.inl ?_))
        rcases selT_cases h4 with ⟨_, hlow⟩ | ⟨_, h4a⟩
        · exact hL.u_lower t (is_upto_meas_v_sound hE.is_list hE.core hlow hDt)
        rcases selT_cases h4a with ⟨_, hgr⟩ | ⟨_, hcl⟩
        · obtain ⟨X, rfl, hX⟩ := ext_groth_form_sound hgo hE hDT hDt hgr
          exact hL.u_groth X hX
        · exact ext_univ_closure_sound hL.ext_only hL.u_cl hgo hE hDT hDt hcl
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem step_vopenka_sound {U allowLem} (hL : LCUnivClosed U 11 IsUptoWoodin) :
    ExtSoundHandler U allowLem step_vopenka_m := by
  intro N go goM fl1 ρ env goal op k _ hgo h M_T M_v hE hST hSv
  unfold step_vopenka_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨heg, h1⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv heg
      have hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = Tree.stem p := by
        rw [← eval_goal_strip hE.is_list]; exact hp
      obtain ⟨tv, vv, T, t, rfl, hRT, hDT, hRt, hDt⟩ := eval_goal_sim hE.core hST hSv hp0
      rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
      refine ⟨T, t, hRT, hRt, ?_⟩
      rcases selT_cases h1 with ⟨_, hpi⟩ | ⟨_, h2⟩
      · rcases selT_cases hpi with ⟨hwp, hstep⟩ | ⟨_, hf⟩
        · obtain ⟨pp, hpp⟩ := is_stem_inv hwp
          have hpp0 : Ty_wait_pair_m (strip_ext_env_m env) t_Pi_h tv = Tree.stem pp := by
            rw [← Ty_wait_pair_strip hE.is_list]; exact hpp
          obtain ⟨va, vf, TA, TF, rfl, rfl, hda, _⟩ := Ty_wait_pair_sound hE.core hpp0 hDT
          rw [hpp] at hstep; simp only [pair_fst_m, pair_snd_m, triT] at hstep
          exact ext_pi_intro_step_sound hgo hE hDT hDt (fun huok A F hEq => by
            unfold tPi at hEq; injection hEq with _ hR; injection hR with _ hP0; injection hP0 with eA _
            subst eA
            have hdar : Den ρ (resolve_head_m (natToTree 16) env va) TA := by
              rw [resolve_head_strip _ _ hE.is_list]; exact resolve_sound hE.core (natToTree 16) hda
            exact ⟨11, Tree.leaf, is_ext_unit_sound hE.is_list hE.core huok hdar⟩) hstep
        · exact Tree.noConfusion hf
      rcases selT_cases h2 with ⟨_, habs⟩ | ⟨_, h3⟩
      · exact ext_abs_var_sound hE hDT hDt habs
      rcases selT_cases h3 with ⟨hu, h4⟩ | ⟨_, hf⟩
      · have eT : T = tVopenkaUniv := is_ext_unit_sound hE.is_list hE.core hu hDT; subst eT
        refine ExtElem.base tVopenkaUniv t (Or.inr (Or.inl ?_))
        rcases selT_cases h4 with ⟨_, hlow⟩ | ⟨_, h4a⟩
        · exact hL.u_lower t (is_upto_woodin_v_sound hE.is_list hE.core hlow hDt)
        rcases selT_cases h4a with ⟨_, hgr⟩ | ⟨_, hcl⟩
        · obtain ⟨X, rfl, hX⟩ := ext_groth_form_sound hgo hE hDT hDt hgr
          exact hL.u_groth X hX
        · exact ext_univ_closure_sound hL.ext_only hL.u_cl hgo hE hDT hDt hcl
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- ================================================================
-- 7. Unconditional Soundness (`H_SUPER .. H_IMPRED`, 0 Extra Axioms)
-- ================================================================

def UncondUniv (T v : Tree) : Prop :=
  (T = tSuperUniv ∧ SuperSem v) ∨
  (∃ A B, T = tSubUniv A B ∧ SubUnivSem A B v) ∨
  (T = tMahlo ∧ MahloSem v) ∨
  (∃ F, T = tSubMahlo F ∧ SubMahloSem F v) ∨
  (T = tPi3Univ ∧ Pi3Sem v) ∨
  (T = tIProp ∧ IPropSem v)

theorem uncondUniv_ext_only : ∀ T v, UncondUniv T v → ∃ tag dat, T = tExtTy tag dat := by
  intro T v h
  rcases h with ⟨rfl, _⟩ | ⟨A, B, rfl, _⟩ | ⟨rfl, _⟩ | ⟨F, rfl, _⟩ | ⟨rfl, _⟩ | ⟨rfl, _⟩
  · exact ⟨1, Tree.leaf, rfl⟩
  · exact ⟨0, Tree.fork A B, rfl⟩
  · exact ⟨3, Tree.leaf, rfl⟩
  · exact ⟨2, F, rfl⟩
  · exact ⟨4, Tree.leaf, rfl⟩
  · exact ⟨5, Tree.leaf, rfl⟩

private theorem uncond_super_inv {v} (h : UncondUniv tSuperUniv v) : SuperSem v := by
  rcases h with ⟨_, h⟩ | ⟨_, _, e, _⟩ | ⟨e, _⟩ | ⟨_, e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩
  · exact h
  all_goals exact False.elim (extTy_ne_of_tag (by decide) e)

private theorem uncond_subuniv_inv {A B v} (h : UncondUniv (tSubUniv A B) v) : SubUnivSem A B v := by
  rcases h with ⟨e, _⟩ | ⟨A', B', e, h⟩ | ⟨e, _⟩ | ⟨_, e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · have ⟨_, hd⟩ := extTy_inj e; injection hd with h1 h2; subst h1; subst h2; exact h
  all_goals exact False.elim (extTy_ne_of_tag (by decide) e)

private theorem uncond_mahlo_inv {v} (h : UncondUniv tMahlo v) : MahloSem v := by
  rcases h with ⟨e, _⟩ | ⟨_, _, e, _⟩ | ⟨_, h⟩ | ⟨_, e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact h
  all_goals exact False.elim (extTy_ne_of_tag (by decide) e)

private theorem uncond_submahlo_inv {F v} (h : UncondUniv (tSubMahlo F) v) : SubMahloSem F v := by
  rcases h with ⟨e, _⟩ | ⟨_, _, e, _⟩ | ⟨e, _⟩ | ⟨F', e, h⟩ | ⟨e, _⟩ | ⟨e, _⟩
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · have ⟨_, h1⟩ := extTy_inj e; subst h1; exact h
  all_goals exact False.elim (extTy_ne_of_tag (by decide) e)

private theorem uncond_pi3_inv {v} (h : UncondUniv tPi3Univ v) : Pi3Sem v := by
  rcases h with ⟨e, _⟩ | ⟨_, _, e, _⟩ | ⟨e, _⟩ | ⟨_, e, _⟩ | ⟨_, h⟩ | ⟨e, _⟩
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact h
  · exact False.elim (extTy_ne_of_tag (by decide) e)

private theorem uncond_iprop_inv {v} (h : UncondUniv tIProp v) : IPropSem v := by
  rcases h with ⟨e, _⟩ | ⟨_, _, e, _⟩ | ⟨e, _⟩ | ⟨_, e, _⟩ | ⟨e, _⟩ | ⟨_, h⟩
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact False.elim (extTy_ne_of_tag (by decide) e)
  · exact h

private theorem uncond_superClosed : SuperClosed UncondUniv where
  ext_only := uncondUniv_ext_only
  sup_cl :=
    { pred  := fun P hp => Or.inl ⟨rfl, SuperSem.pred P hp⟩
      eq    := fun a b => Or.inl ⟨rfl, SuperSem.eq a b⟩
      sigma := fun A F hA hB => Or.inl ⟨rfl, SuperSem.sigma A F (uncond_super_inv hA)
        (fun a B hc hFB => uncond_super_inv (hB a B (Or.inl hc) hFB))⟩
      pi    := fun A F hA hB => Or.inl ⟨rfl, SuperSem.pi A F (uncond_super_inv hA)
        (fun a B hc hFB => uncond_super_inv (hB a B (Or.inl hc) hFB))⟩
      w     := fun A F hA hB => Or.inl ⟨rfl, SuperSem.w A F (uncond_super_inv hA)
        (fun a B hc hFB => uncond_super_inv (hB a B (Or.inl hc) hFB))⟩ }
  sup_univ := fun k => Or.inl ⟨rfl, SuperSem.univ k⟩
  sup_sub  := fun A B hA hB => Or.inl ⟨rfl, SuperSem.subuniv A B (uncond_super_inv hA) (uncond_super_inv hB)⟩
  sub_cl := fun X Y =>
    { pred  := fun P hp => Or.inr (Or.inl ⟨X, Y, rfl, SubUnivSem.pred P hp⟩)
      eq    := fun a b => Or.inr (Or.inl ⟨X, Y, rfl, SubUnivSem.eq a b⟩)
      sigma := fun A F hA hB => Or.inr (Or.inl ⟨X, Y, rfl, SubUnivSem.sigma A F (uncond_subuniv_inv hA)
        (fun a B hc hFB => uncond_subuniv_inv (hB a B (Or.inl hc) hFB))⟩)
      pi    := fun A F hA hB => Or.inr (Or.inl ⟨X, Y, rfl, SubUnivSem.pi A F (uncond_subuniv_inv hA)
        (fun a B hc hFB => uncond_subuniv_inv (hB a B (Or.inl hc) hFB))⟩)
      w     := fun A F hA hB => Or.inr (Or.inl ⟨X, Y, rfl, SubUnivSem.w A F (uncond_subuniv_inv hA)
        (fun a B hc hFB => uncond_subuniv_inv (hB a B (Or.inl hc) hFB))⟩) }
  sub_l := fun A B => Or.inr (Or.inl ⟨A, B, rfl, SubUnivSem.seedL⟩)
  sub_r := fun A B => Or.inr (Or.inl ⟨A, B, rfl, SubUnivSem.seedR⟩)

private theorem uncond_mahloClosed : MahloClosed UncondUniv where
  ext_only := uncondUniv_ext_only
  m_cl :=
    { pred  := fun P hp => Or.inr (Or.inr (Or.inl ⟨rfl, MahloSem.pred P hp⟩))
      eq    := fun a b => Or.inr (Or.inr (Or.inl ⟨rfl, MahloSem.eq a b⟩))
      sigma := fun A F hA hB => Or.inr (Or.inr (Or.inl ⟨rfl, MahloSem.sigma A F (uncond_mahlo_inv hA)
        (fun a B hd hFB => uncond_mahlo_inv (hB a B (by
          rcases hd with hc | ⟨rfl, hs⟩
          · exact Or.inl hc
          · exact Or.inr (Or.inl ⟨rfl, hs⟩)) hFB))⟩))
      pi    := fun A F hA hB => Or.inr (Or.inr (Or.inl ⟨rfl, MahloSem.pi A F (uncond_mahlo_inv hA)
        (fun a B hd hFB => uncond_mahlo_inv (hB a B (by
          rcases hd with hc | ⟨rfl, hs⟩
          · exact Or.inl hc
          · exact Or.inr (Or.inl ⟨rfl, hs⟩)) hFB))⟩))
      w     := fun A F hA hB => Or.inr (Or.inr (Or.inl ⟨rfl, MahloSem.w A F (uncond_mahlo_inv hA)
        (fun a B hd hFB => uncond_mahlo_inv (hB a B (by
          rcases hd with hc | ⟨rfl, hs⟩
          · exact Or.inl hc
          · exact Or.inr (Or.inl ⟨rfl, hs⟩)) hFB))⟩)) }
  m_lower  := fun X hX => Or.inr (Or.inr (Or.inl ⟨rfl, MahloSem.lower X hX⟩))
  m_sub    := fun A B hA hB => Or.inr (Or.inr (Or.inl ⟨rfl, MahloSem.subuniv A B (uncond_mahlo_inv hA) (uncond_mahlo_inv hB)⟩))
  m_sm     := fun F => Or.inr (Or.inr (Or.inl ⟨rfl, MahloSem.submahlo F⟩))
  sm_cl := fun F =>
    { pred  := fun P hp => Or.inr (Or.inr (Or.inr (Or.inl ⟨F, rfl, SubMahloSem.pred P hp⟩)))
      eq    := fun a b => Or.inr (Or.inr (Or.inr (Or.inl ⟨F, rfl, SubMahloSem.eq a b⟩)))
      sigma := fun A G hA hB => Or.inr (Or.inr (Or.inr (Or.inl ⟨F, rfl, SubMahloSem.sigma A G (uncond_submahlo_inv hA)
        (fun a B hd hFB => uncond_submahlo_inv (hB a B (by
          rcases hd with hc | ⟨rfl, hs⟩
          · exact Or.inl hc
          · exact Or.inr (Or.inl ⟨rfl, hs⟩)) hFB))⟩)))
      pi    := fun A G hA hB => Or.inr (Or.inr (Or.inr (Or.inl ⟨F, rfl, SubMahloSem.pi A G (uncond_submahlo_inv hA)
        (fun a B hd hFB => uncond_submahlo_inv (hB a B (by
          rcases hd with hc | ⟨rfl, hs⟩
          · exact Or.inl hc
          · exact Or.inr (Or.inl ⟨rfl, hs⟩)) hFB))⟩)))
      w     := fun A G hA hB => Or.inr (Or.inr (Or.inr (Or.inl ⟨F, rfl, SubMahloSem.w A G (uncond_submahlo_inv hA)
        (fun a B hd hFB => uncond_submahlo_inv (hB a B (by
          rcases hd with hc | ⟨rfl, hs⟩
          · exact Or.inl hc
          · exact Or.inr (Or.inl ⟨rfl, hs⟩)) hFB))⟩))) }
  sm_lower := fun F X hX => Or.inr (Or.inr (Or.inr (Or.inl ⟨F, rfl, SubMahloSem.lower X hX⟩)))
  sm_refl  := fun F X Y hX hFY => Or.inr (Or.inr (Or.inr (Or.inl ⟨F, rfl, SubMahloSem.reflect X Y (uncond_submahlo_inv hX) hFY⟩)))

private theorem uncond_pi3Closed : Pi3Closed UncondUniv where
  ext_only := uncondUniv_ext_only
  p_cl :=
    { pred  := fun P hp => Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, Pi3Sem.pred P hp⟩))))
      eq    := fun a b => Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, Pi3Sem.eq a b⟩))))
      sigma := fun A F hA hB => Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, Pi3Sem.sigma A F (uncond_pi3_inv hA)
        (fun a B hd hFB => uncond_pi3_inv (hB a B (by
          rcases hd with hc | ⟨rfl, hs⟩ | ⟨rfl, hm⟩
          · exact Or.inl hc
          · exact Or.inr (Or.inl ⟨rfl, hs⟩)
          · exact Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, hm⟩)))) hFB))⟩))))
      pi    := fun A F hA hB => Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, Pi3Sem.pi A F (uncond_pi3_inv hA)
        (fun a B hd hFB => uncond_pi3_inv (hB a B (by
          rcases hd with hc | ⟨rfl, hs⟩ | ⟨rfl, hm⟩
          · exact Or.inl hc
          · exact Or.inr (Or.inl ⟨rfl, hs⟩)
          · exact Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, hm⟩)))) hFB))⟩))))
      w     := fun A F hA hB => Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, Pi3Sem.w A F (uncond_pi3_inv hA)
        (fun a B hd hFB => uncond_pi3_inv (hB a B (by
          rcases hd with hc | ⟨rfl, hs⟩ | ⟨rfl, hm⟩
          · exact Or.inl hc
          · exact Or.inr (Or.inl ⟨rfl, hs⟩)
          · exact Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, hm⟩)))) hFB))⟩)))) }
  p_lower := fun X hX => Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, Pi3Sem.lower X hX⟩))))
  p_sub   := fun A B hA hB => Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, Pi3Sem.subuniv A B (uncond_pi3_inv hA) (uncond_pi3_inv hB)⟩))))
  p_sm    := fun F => Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, Pi3Sem.submahlo F⟩))))

private theorem uncond_impredClosed : ImpredClosed UncondUniv where
  ext_only := uncondUniv_ext_only
  ip_pred  := fun P hp => Or.inr (Or.inr (Or.inr (Or.inr (Or.inr ⟨rfl, IPropSem.pred P hp⟩))))
  ip_eq    := fun a b => Or.inr (Or.inr (Or.inr (Or.inr (Or.inr ⟨rfl, IPropSem.eq a b⟩))))
  ip_sigma := fun A F hA hB => Or.inr (Or.inr (Or.inr (Or.inr (Or.inr ⟨rfl, IPropSem.sigma A F (uncond_iprop_inv hA)
    (fun a B hc hFB => uncond_iprop_inv (hB a B (Or.inl hc) hFB))⟩))))
  ip_pi    := fun A F hB => Or.inr (Or.inr (Or.inr (Or.inr (Or.inr ⟨rfl, IPropSem.pi A F
    (fun a B hd hFB => uncond_iprop_inv (hB a B (by
      rcases hd with hc | ⟨rfl, hs⟩ | ⟨rfl, hm⟩ | ⟨rfl, hp⟩ | ⟨rfl, hpr⟩
      · exact Or.inl hc
      · exact Or.inr (Or.inl ⟨rfl, hs⟩)
      · exact Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, hm⟩)))
      · exact Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, hp⟩)))))
      · exact Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr ⟨rfl, IPropSem.pred a hpr⟩)))))) hFB))⟩))))

theorem H_SUPER_uncond_sound : ExtSoundHandler UncondUniv False H_SUPER_m :=
  handle_ext_sound (step_super_sound uncond_superClosed) h_ext_core_sound

theorem H_MAHLO_uncond_sound : ExtSoundHandler UncondUniv False H_MAHLO_m :=
  handle_ext_sound (step_mahlo_sound uncond_mahloClosed) H_SUPER_uncond_sound

theorem H_PI3_uncond_sound : ExtSoundHandler UncondUniv False H_PI3_m :=
  handle_ext_sound (step_pi3_sound uncond_pi3Closed) H_MAHLO_uncond_sound

theorem H_IMPRED_uncond_sound : ExtSoundHandler UncondUniv False H_IMPRED_m :=
  handle_ext_sound (step_impred_sound uncond_impredClosed) H_PI3_uncond_sound

theorem power_uncond_elem {tier fuel T v pf} (hle : PowerTier.le tier .pImpred)
    (h : PowerChecks tier fuel T v pf) : ExtElem UncondUniv False (flen (natToTree fuel)) T v := by
  cases tier with
  | pSuper => exact check_eff_ext_m_sound H_SUPER_uncond_sound (check_eff_eval H_SUPER_l1 H_SUPER_l2 h).symm
  | pMahlo => exact check_eff_ext_m_sound H_MAHLO_uncond_sound (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h).symm
  | pPi3 => exact check_eff_ext_m_sound H_PI3_uncond_sound (check_eff_eval H_PI3_l1 H_PI3_l2 h).symm
  | pImpred => exact check_eff_ext_m_sound H_IMPRED_uncond_sound (check_eff_eval H_IMPRED_l1 H_IMPRED_l2 h).symm
  | pClassical => exact False.elim (Nat.not_le_of_gt (by decide) hle)
  | pTG => exact False.elim (Nat.not_le_of_gt (by decide) hle)
  | pLCMahlo => exact False.elim (Nat.not_le_of_gt (by decide) hle)
  | pMeas => exact False.elim (Nat.not_le_of_gt (by decide) hle)
  | pWoodin => exact False.elim (Nat.not_le_of_gt (by decide) hle)
  | pVopenka => exact False.elim (Nat.not_le_of_gt (by decide) hle)

theorem power_uncond_sound : ∀ tier fuel T v pf,
    PowerTier.le tier .pImpred → PowerChecks tier fuel T v pf → ExtUncondInhabits T v := by
  intro tier fuel T v pf hle h
  have hel := power_uncond_elem hle h
  refine ⟨extElem_semInhabits uncondUniv_ext_only hel, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · intro hT; subst hT; exact uncond_super_inv (extElem_extTy_inv hel)
  · intro A B hT; subst hT; exact uncond_subuniv_inv (extElem_extTy_inv hel)
  · intro hT; subst hT; exact uncond_mahlo_inv (extElem_extTy_inv hel)
  · intro F hT; subst hT; exact uncond_submahlo_inv (extElem_extTy_inv hel)
  · intro hT; subst hT; exact uncond_pi3_inv (extElem_extTy_inv hel)
  · intro hT; subst hT; exact uncond_iprop_inv (extElem_extTy_inv hel)

private theorem tier_no_eff_pure (tier : PowerTier) (fuel : Nat) (T v x : Tree)
    (h : PowerChecks tier fuel T v (tEffPure x)) : False := by
  cases tier with
  | pSuper => have hm := (check_eff_eval H_SUPER_l1 H_SUPER_l2 h).symm; cases fuel <;> exact Tree.noConfusion hm
  | pMahlo => have hm := (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h).symm; cases fuel <;> exact Tree.noConfusion hm
  | pPi3 => have hm := (check_eff_eval H_PI3_l1 H_PI3_l2 h).symm; cases fuel <;> exact Tree.noConfusion hm
  | pImpred => have hm := (check_eff_eval H_IMPRED_l1 H_IMPRED_l2 h).symm; cases fuel <;> exact Tree.noConfusion hm
  | pClassical => have hm := (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h).symm; cases fuel <;> exact Tree.noConfusion hm
  | pTG => have hm := (check_eff_eval H_TG_l1 H_TG_l2 h).symm; cases fuel <;> exact Tree.noConfusion hm
  | pLCMahlo => have hm := (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h).symm; cases fuel <;> exact Tree.noConfusion hm
  | pMeas => have hm := (check_eff_eval H_MEAS_l1 H_MEAS_l2 h).symm; cases fuel <;> exact Tree.noConfusion hm
  | pWoodin => have hm := (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h).symm; cases fuel <;> exact Tree.noConfusion hm
  | pVopenka => have hm := (check_eff_eval H_VOPENKA_l1 H_VOPENKA_l2 h).symm; cases fuel <;> exact Tree.noConfusion hm

theorem extUncondProofs : ExtUncondSpec where
  ext_not_pred       := extTy_not_pred
  ext_ne_univ        := extTy_ne_univ
  sound_uncond       := power_uncond_sound
  no_empty_uncond    := fun _ _ _ _ hle h => extElem_no_empty uncondUniv_ext_only (power_uncond_elem hle h)
  no_unit_to_empty   := fun _ _ _ _ hle h => extElem_no_unit_to_empty uncondUniv_ext_only (power_uncond_elem hle h)
  no_false_eq        := fun _ _ _ _ hle h => extElem_no_false_eq uncondUniv_ext_only (power_uncond_elem hle h)
  no_eff_pure_uncond := fun tier fuel T v x _ h => tier_no_eff_pure tier fuel T v x h
  no_self_super      := fun _ _ _ hle h => superSem_no_self ((power_uncond_sound _ _ _ _ _ hle h).2.1 rfl)
  no_self_mahlo      := fun _ _ _ hle h => mahloSem_no_self ((power_uncond_sound _ _ _ _ _ hle h).2.2.2.1 rfl)
  no_self_pi3        := fun _ _ _ hle h => pi3Sem_no_self ((power_uncond_sound _ _ _ _ _ hle h).2.2.2.2.2.1 rfl)
  no_self_iprop      := fun _ _ _ hle h => ipropSem_no_self ((power_uncond_sound _ _ _ _ _ hle h).2.2.2.2.2.2 rfl)
  no_super_in_type0  := fun _ _ _ hle h => by
    have h1 := (power_uncond_sound _ _ _ _ _ hle h).1 1 _ (TySemLevel.univ 0 (Nat.lt_succ_self 0))
    obtain ⟨P, hP⟩ := (isTyUpto_lt (Nat.lt_succ_self 0)).1 h1
    exact extTy_not_tySem 1 Tree.leaf hP

-- ================================================================
-- 8. 10-Tier Monotonicity (`H_FULL ⊆ H_SUPER ⊆ ... ⊆ H_VOPENKA`)
-- ================================================================

private theorem ext_univ_fam_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    (fl ctx U_v A fam k : Tree) :
    ext_univ_fam_m g1 m1 fl ctx U_v A fam k = Tree.leaf →
    ext_univ_fam_m g2 m2 fl ctx U_v A fam k = Tree.leaf := by
  intro h; unfold ext_univ_fam_m at h ⊢
  obtain ⟨h1, h2⟩ := and_inv h
  rw [Ops_call_k_mono (g2 := g2) hle h1]
  rcases selT_cases h2 with ⟨hk, hb⟩ | ⟨hk, hb⟩
  · rw [hk]; exact Ops_call_k_mono (g2 := g2) hle hb
  · rw [selT_ne' hk]; exact Ops_call_k_mono (g2 := g2) hle hb

private theorem ext_univ_closure_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    (fl ctx U_v vv sub k : Tree) :
    ext_univ_closure_m g1 m1 fl ctx U_v vv sub k = Tree.leaf →
    ext_univ_closure_m g2 m2 fl ctx U_v vv sub k = Tree.leaf := by
  intro h; unfold ext_univ_closure_m at h ⊢
  rcases selT_cases h with ⟨c1, r⟩ | ⟨c1, h1⟩; · rw [c1]; exact r
  rw [selT_ne' c1]; rcases selT_cases h1 with ⟨c2, r⟩ | ⟨c2, h2⟩; · rw [c2]; exact r
  rw [selT_ne' c2]; rcases selT_cases h2 with ⟨c3, r⟩ | ⟨c3, h3⟩
  · rw [c3]; rcases selT_cases r with ⟨cs, rf⟩ | ⟨_, hf⟩
    · rw [cs]; exact ext_univ_fam_mono hle _ _ _ _ _ _ rf
    · exact Tree.noConfusion hf
  rw [selT_ne' c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨c4, h4⟩
  · rw [c4]; rcases selT_cases r with ⟨cs, rf⟩ | ⟨_, hf⟩
    · rw [cs]; exact ext_univ_fam_mono hle _ _ _ _ _ _ rf
    · exact Tree.noConfusion hf
  rw [selT_ne' c4]; rcases selT_cases h4 with ⟨c5, r⟩ | ⟨c5, h5⟩
  · rw [c5]; rcases selT_cases r with ⟨cs, rf⟩ | ⟨_, hf⟩
    · rw [cs]; exact ext_univ_fam_mono hle _ _ _ _ _ _ rf
    · exact Tree.noConfusion hf
  rw [selT_ne' c5]; exact h5

private theorem ext_pi_intro_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    (fl ctx tv vv u_ok k : Tree) :
    ext_pi_intro_step_m g1 m1 fl ctx tv vv u_ok k = Tree.leaf →
    ext_pi_intro_step_m g2 m2 fl ctx tv vv u_ok k = Tree.leaf := by
  intro h; unfold ext_pi_intro_step_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]; rcases selT_cases h1 with ⟨c2, r⟩ | ⟨c2, h2⟩
    · rw [c2]; exact Ops_call_k_mono (g2 := g2) hle r
    · rw [selT_ne' c2]; rcases selT_cases h2 with ⟨c3, h3⟩ | ⟨_, hf⟩
      · rw [c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨_, hf⟩
        · rw [c4]; exact Ops_call_k_mono (g2 := g2) hle r
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem ext_subuniv_form_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    (fl ctx U_v vv k : Tree) :
    ext_subuniv_form_m g1 m1 fl ctx U_v vv k = Tree.leaf →
    ext_subuniv_form_m g2 m2 fl ctx U_v vv k = Tree.leaf := by
  intro h; unfold ext_subuniv_form_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]; obtain ⟨hfk, h2⟩ := and_inv h1; obtain ⟨ha, hb⟩ := and_inv h2
    rw [hfk, Ops_call_k_mono (g2 := g2) hle ha, Ops_call_k_mono (g2 := g2) hle hb]; rfl
  · exact Tree.noConfusion hf

private theorem ext_groth_form_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    (fl ctx U_v vv k : Tree) :
    ext_groth_form_m g1 m1 fl ctx U_v vv k = Tree.leaf →
    ext_groth_form_m g2 m2 fl ctx U_v vv k = Tree.leaf := by
  intro h; unfold ext_groth_form_m at h ⊢
  rcases selT_cases h with ⟨c1, r⟩ | ⟨_, hf⟩
  · rw [c1]; exact Ops_call_k_mono (g2 := g2) hle r
  · exact Tree.noConfusion hf

private theorem step_super_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    step_super_m g1 m1 fr = Tree.leaf → step_super_m g2 m2 fr = Tree.leaf := by
  intro h; unfold step_super_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]
    rcases selT_cases h1 with ⟨c2, h2⟩ | ⟨_, hf⟩
    · rw [c2]
      rcases selT_cases h2 with ⟨c3, h3⟩ | ⟨c3, h2a⟩
      · rw [c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨_, hf⟩
        · rw [c4]; exact ext_pi_intro_step_mono hle _ _ _ _ _ _ r
        · exact Tree.noConfusion hf
      rw [selT_ne' c3]; rcases selT_cases h2a with ⟨c4, r⟩ | ⟨c4, h2b⟩; · rw [c4]; exact r
      rw [selT_ne' c4]; rcases selT_cases h2b with ⟨c5, h3⟩ | ⟨c5, h2c⟩
      · rw [c5]; rcases selT_cases h3 with ⟨c6, r⟩ | ⟨c6, h3a⟩; · rw [c6]; exact r
        rw [selT_ne' c6]; rcases selT_cases h3a with ⟨c7, r⟩ | ⟨c7, r⟩
        · rw [c7]; exact ext_subuniv_form_mono hle _ _ _ _ _ r
        · rw [selT_ne' c7]; exact ext_univ_closure_mono hle _ _ _ _ _ _ r
      rw [selT_ne' c5]; rcases selT_cases h2c with ⟨c6, h3⟩ | ⟨_, hf⟩
      · rw [c6]; rcases selT_cases h3 with ⟨c7, h4⟩ | ⟨_, hf⟩
        · rw [c7]; rcases selT_cases h4 with ⟨c8, r⟩ | ⟨c8, r⟩; · rw [c8]; exact r
          rw [selT_ne' c8]; exact ext_univ_closure_mono hle _ _ _ _ _ _ r
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem step_mahlo_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    step_mahlo_m g1 m1 fr = Tree.leaf → step_mahlo_m g2 m2 fr = Tree.leaf := by
  intro h; unfold step_mahlo_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]
    rcases selT_cases h1 with ⟨c2, h2⟩ | ⟨_, hf⟩
    · rw [c2]
      rcases selT_cases h2 with ⟨c3, h3⟩ | ⟨c3, h2a⟩
      · rw [c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨_, hf⟩
        · rw [c4]; exact ext_pi_intro_step_mono hle _ _ _ _ _ _ r
        · exact Tree.noConfusion hf
      rw [selT_ne' c3]; rcases selT_cases h2a with ⟨c4, r⟩ | ⟨c4, h2b⟩; · rw [c4]; exact r
      rw [selT_ne' c4]; rcases selT_cases h2b with ⟨c5, h3⟩ | ⟨c5, h2c⟩
      · rw [c5]; rcases selT_cases h3 with ⟨c6, r⟩ | ⟨c6, h3a⟩; · rw [c6]; exact r
        rw [selT_ne' c6]; rcases selT_cases h3a with ⟨c7, r⟩ | ⟨c7, h3b⟩
        · rw [c7]; exact ext_subuniv_form_mono hle _ _ _ _ _ r
        rw [selT_ne' c7]; rcases selT_cases h3b with ⟨c8, h4⟩ | ⟨c8, r⟩
        · rw [c8]; rcases selT_cases h4 with ⟨c9, r⟩ | ⟨_, hf⟩
          · rw [c9]; exact Ops_call_k_mono (g2 := g2) hle r
          · exact Tree.noConfusion hf
        · rw [selT_ne' c8]; exact ext_univ_closure_mono hle _ _ _ _ _ _ r
      rw [selT_ne' c5]; rcases selT_cases h2c with ⟨c6, h3⟩ | ⟨_, hf⟩
      · rw [c6]; rcases selT_cases h3 with ⟨c7, r⟩ | ⟨c7, h3a⟩; · rw [c7]; exact r
        rw [selT_ne' c7]; rcases selT_cases h3a with ⟨c8, h4⟩ | ⟨c8, r⟩
        · rw [c8] at h4 ⊢; rcases selT_cases h4 with ⟨c9, h5⟩ | ⟨_, hf⟩
          · rw [c9]; obtain ⟨ha, hb⟩ := and_inv h5; rw [selT_pos ha]; exact Ops_call_k_mono (g2 := g2) hle hb
          · exact Tree.noConfusion hf
        · rw [selT_ne' c8]; exact ext_univ_closure_mono hle _ _ _ _ _ _ r
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem step_pi3_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    step_pi3_m g1 m1 fr = Tree.leaf → step_pi3_m g2 m2 fr = Tree.leaf := by
  intro h; unfold step_pi3_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]
    rcases selT_cases h1 with ⟨c2, h2⟩ | ⟨_, hf⟩
    · rw [c2]
      rcases selT_cases h2 with ⟨c3, h3⟩ | ⟨c3, h2a⟩
      · rw [c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨_, hf⟩
        · rw [c4]; exact ext_pi_intro_step_mono hle _ _ _ _ _ _ r
        · exact Tree.noConfusion hf
      rw [selT_ne' c3]; rcases selT_cases h2a with ⟨c4, r⟩ | ⟨c4, h2b⟩; · rw [c4]; exact r
      rw [selT_ne' c4]; rcases selT_cases h2b with ⟨c5, h3⟩ | ⟨_, hf⟩
      · rw [c5]; rcases selT_cases h3 with ⟨c6, r⟩ | ⟨c6, h3a⟩; · rw [c6]; exact r
        rw [selT_ne' c6]; rcases selT_cases h3a with ⟨c7, r⟩ | ⟨c7, h3b⟩
        · rw [c7]; exact ext_subuniv_form_mono hle _ _ _ _ _ r
        rw [selT_ne' c7]; rcases selT_cases h3b with ⟨c8, h4⟩ | ⟨c8, r⟩
        · rw [c8]; rcases selT_cases h4 with ⟨c9, r⟩ | ⟨_, hf⟩
          · rw [c9]; exact Ops_call_k_mono (g2 := g2) hle r
          · exact Tree.noConfusion hf
        · rw [selT_ne' c8]; exact ext_univ_closure_mono hle _ _ _ _ _ _ r
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem step_impred_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    step_impred_m g1 m1 fr = Tree.leaf → step_impred_m g2 m2 fr = Tree.leaf := by
  intro h; unfold step_impred_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]
    rcases selT_cases h1 with ⟨c2, h2⟩ | ⟨_, hf⟩
    · rw [c2]
      rcases selT_cases h2 with ⟨c3, h3⟩ | ⟨c3, h2a⟩
      · rw [c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨_, hf⟩
        · rw [c4]; exact ext_pi_intro_step_mono hle _ _ _ _ _ _ r
        · exact Tree.noConfusion hf
      rw [selT_ne' c3]; rcases selT_cases h2a with ⟨c4, r⟩ | ⟨c4, h2b⟩; · rw [c4]; exact r
      rw [selT_ne' c4]; rcases selT_cases h2b with ⟨c5, h3⟩ | ⟨_, hf⟩
      · rw [c5]; rcases selT_cases h3 with ⟨c6, r⟩ | ⟨c6, h3a⟩; · rw [c6]; exact r
        rw [selT_ne' c6]; rcases selT_cases h3a with ⟨c7, r⟩ | ⟨c7, h3b⟩; · rw [c7]; exact r
        rw [selT_ne' c7]; rcases selT_cases h3b with ⟨c8, h4⟩ | ⟨c8, h3c⟩
        · rw [c8]; rcases selT_cases h4 with ⟨c9, r⟩ | ⟨_, hf⟩
          · rw [c9]; exact ext_univ_fam_mono hle _ _ _ _ _ _ r
          · exact Tree.noConfusion hf
        rw [selT_ne' c8]; rcases selT_cases h3c with ⟨c9, r⟩ | ⟨c9, h3d⟩; · rw [c9]; exact r
        rw [selT_ne' c9]; rcases selT_cases h3d with ⟨c10, h4⟩ | ⟨_, hf⟩
        · rw [c10]; rcases selT_cases h4 with ⟨c11, h5⟩ | ⟨_, hf⟩
          · rw [c11]; obtain ⟨hd, hb⟩ := and_inv h5; rw [hd]
            rcases selT_cases hb with ⟨hk, r⟩ | ⟨hk, r⟩
            · rw [hk]; exact Ops_call_k_mono (g2 := g2) hle r
            · rw [selT_ne' hk]; exact Ops_call_k_mono (g2 := g2) hle r
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem step_classical_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    step_classical_m g1 m1 fr = Tree.leaf → step_classical_m g2 m2 fr = Tree.leaf := by
  intro h; unfold step_classical_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]
    rcases selT_cases h1 with ⟨c2, h2⟩ | ⟨_, hf⟩
    · rw [c2]
      rcases selT_cases h2 with ⟨c3, h3⟩ | ⟨c3, h2a⟩
      · rw [c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨_, hf⟩
        · rw [c4]; exact ext_pi_intro_step_mono hle _ _ _ _ _ _ r
        · exact Tree.noConfusion hf
      rw [selT_ne' c3]; rcases selT_cases h2a with ⟨c4, r⟩ | ⟨c4, h2b⟩; · rw [c4]; exact r
      rw [selT_ne' c4]; rcases selT_cases h2b with ⟨c5, h3⟩ | ⟨c5, h2c⟩
      · rw [c5]; rcases selT_cases h3 with ⟨c6, r⟩ | ⟨c6, h3a⟩; · rw [c6]; exact r
        rw [selT_ne' c6]; rcases selT_cases h3a with ⟨c7, r⟩ | ⟨c7, r⟩; · rw [c7]; exact r
        rw [selT_ne' c7]; exact ext_univ_closure_mono hle _ _ _ _ _ _ r
      rw [selT_ne' c5]; rcases selT_cases h2c with ⟨c6, h3⟩ | ⟨_, hf⟩
      · rw [c6]; rcases selT_cases h3 with ⟨c7, h4⟩ | ⟨_, hf⟩
        · rw [c7]; obtain ⟨ha, h5⟩ := and_inv h4; obtain ⟨hb, h6⟩ := and_inv h5; obtain ⟨hc, hd⟩ := and_inv h6
          rw [ha, hb, hc]; exact Ops_call_k_mono (g2 := g2) hle hd
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem step_tg_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    step_tg_m g1 m1 fr = Tree.leaf → step_tg_m g2 m2 fr = Tree.leaf := by
  intro h; unfold step_tg_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]
    rcases selT_cases h1 with ⟨c2, h2⟩ | ⟨_, hf⟩
    · rw [c2]
      rcases selT_cases h2 with ⟨c3, h3⟩ | ⟨c3, h2a⟩
      · rw [c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨_, hf⟩
        · rw [c4]; exact ext_pi_intro_step_mono hle _ _ _ _ _ _ r
        · exact Tree.noConfusion hf
      rw [selT_ne' c3]; rcases selT_cases h2a with ⟨c4, r⟩ | ⟨c4, h2b⟩; · rw [c4]; exact r
      rw [selT_ne' c4]; rcases selT_cases h2b with ⟨c5, h3⟩ | ⟨_, hf⟩
      · rw [c5]; rcases selT_cases h3 with ⟨c6, r⟩ | ⟨c6, h3a⟩; · rw [c6]; exact r
        rw [selT_ne' c6]; rcases selT_cases h3a with ⟨c7, r⟩ | ⟨c7, h3b⟩; · rw [c7]; exact r
        rw [selT_ne' c7]; rcases selT_cases h3b with ⟨c8, h4⟩ | ⟨c8, r⟩
        · rw [c8]; obtain ⟨ha, hb⟩ := and_inv h4; rw [ha]; exact Ops_call_k_mono (g2 := g2) hle hb
        · rw [selT_ne' c8]; exact ext_univ_closure_mono hle _ _ _ _ _ _ r
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem step_lc_mahlo_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    step_lc_mahlo_m g1 m1 fr = Tree.leaf → step_lc_mahlo_m g2 m2 fr = Tree.leaf := by
  intro h; unfold step_lc_mahlo_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]
    rcases selT_cases h1 with ⟨c2, h2⟩ | ⟨_, hf⟩
    · rw [c2]
      rcases selT_cases h2 with ⟨c3, h3⟩ | ⟨c3, h2a⟩
      · rw [c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨_, hf⟩
        · rw [c4]; exact ext_pi_intro_step_mono hle _ _ _ _ _ _ r
        · exact Tree.noConfusion hf
      rw [selT_ne' c3]; rcases selT_cases h2a with ⟨c4, r⟩ | ⟨c4, h2b⟩; · rw [c4]; exact r
      rw [selT_ne' c4]; rcases selT_cases h2b with ⟨c5, h3⟩ | ⟨_, hf⟩
      · rw [c5]; rcases selT_cases h3 with ⟨c6, r⟩ | ⟨c6, h3a⟩; · rw [c6]; exact r
        rw [selT_ne' c6]; rcases selT_cases h3a with ⟨c7, r⟩ | ⟨c7, r⟩
        · rw [c7]; exact ext_groth_form_mono hle _ _ _ _ _ r
        · rw [selT_ne' c7]; exact ext_univ_closure_mono hle _ _ _ _ _ _ r
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem step_meas_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    step_meas_m g1 m1 fr = Tree.leaf → step_meas_m g2 m2 fr = Tree.leaf := by
  intro h; unfold step_meas_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]
    rcases selT_cases h1 with ⟨c2, h2⟩ | ⟨_, hf⟩
    · rw [c2]
      rcases selT_cases h2 with ⟨c3, h3⟩ | ⟨c3, h2a⟩
      · rw [c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨_, hf⟩
        · rw [c4]; exact ext_pi_intro_step_mono hle _ _ _ _ _ _ r
        · exact Tree.noConfusion hf
      rw [selT_ne' c3]; rcases selT_cases h2a with ⟨c4, r⟩ | ⟨c4, h2b⟩; · rw [c4]; exact r
      rw [selT_ne' c4]; rcases selT_cases h2b with ⟨c5, h3⟩ | ⟨_, hf⟩
      · rw [c5]; rcases selT_cases h3 with ⟨c6, r⟩ | ⟨c6, h3a⟩; · rw [c6]; exact r
        rw [selT_ne' c6]; rcases selT_cases h3a with ⟨c7, r⟩ | ⟨c7, r⟩
        · rw [c7]; exact ext_groth_form_mono hle _ _ _ _ _ r
        · rw [selT_ne' c7]; exact ext_univ_closure_mono hle _ _ _ _ _ _ r
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem step_woodin_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    step_woodin_m g1 m1 fr = Tree.leaf → step_woodin_m g2 m2 fr = Tree.leaf := by
  intro h; unfold step_woodin_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]
    rcases selT_cases h1 with ⟨c2, h2⟩ | ⟨_, hf⟩
    · rw [c2]
      rcases selT_cases h2 with ⟨c3, h3⟩ | ⟨c3, h2a⟩
      · rw [c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨_, hf⟩
        · rw [c4]; exact ext_pi_intro_step_mono hle _ _ _ _ _ _ r
        · exact Tree.noConfusion hf
      rw [selT_ne' c3]; rcases selT_cases h2a with ⟨c4, r⟩ | ⟨c4, h2b⟩; · rw [c4]; exact r
      rw [selT_ne' c4]; rcases selT_cases h2b with ⟨c5, h3⟩ | ⟨_, hf⟩
      · rw [c5]; rcases selT_cases h3 with ⟨c6, r⟩ | ⟨c6, h3a⟩; · rw [c6]; exact r
        rw [selT_ne' c6]; rcases selT_cases h3a with ⟨c7, r⟩ | ⟨c7, r⟩
        · rw [c7]; exact ext_groth_form_mono hle _ _ _ _ _ r
        · rw [selT_ne' c7]; exact ext_univ_closure_mono hle _ _ _ _ _ _ r
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem step_vopenka_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    step_vopenka_m g1 m1 fr = Tree.leaf → step_vopenka_m g2 m2 fr = Tree.leaf := by
  intro h; unfold step_vopenka_m at h ⊢
  rcases selT_cases h with ⟨c1, h1⟩ | ⟨_, hf⟩
  · rw [c1]
    rcases selT_cases h1 with ⟨c2, h2⟩ | ⟨_, hf⟩
    · rw [c2]
      rcases selT_cases h2 with ⟨c3, h3⟩ | ⟨c3, h2a⟩
      · rw [c3]; rcases selT_cases h3 with ⟨c4, r⟩ | ⟨_, hf⟩
        · rw [c4]; exact ext_pi_intro_step_mono hle _ _ _ _ _ _ r
        · exact Tree.noConfusion hf
      rw [selT_ne' c3]; rcases selT_cases h2a with ⟨c4, r⟩ | ⟨c4, h2b⟩; · rw [c4]; exact r
      rw [selT_ne' c4]; rcases selT_cases h2b with ⟨c5, h3⟩ | ⟨_, hf⟩
      · rw [c5]; rcases selT_cases h3 with ⟨c6, r⟩ | ⟨c6, h3a⟩; · rw [c6]; exact r
        rw [selT_ne' c6]; rcases selT_cases h3a with ⟨c7, r⟩ | ⟨c7, r⟩
        · rw [c7]; exact ext_groth_form_mono hle _ _ _ _ _ r
        · rw [selT_ne' c7]; exact ext_univ_closure_mono hle _ _ _ _ _ _ r
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem H_FULL_m_rejects_stem_op {g : Tree} {f : Tree → Tree} {fr : Tree}
    (hs : is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = Tree.leaf)
    (hst : is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))) = Tree.leaf)
    (h : H_FULL_m g f fr = Tree.leaf) : False := by
  obtain ⟨op1, op2, hop⟩ := is_fork_inv hs
  obtain ⟨tg, htg⟩ := is_stem_inv hst
  unfold H_FULL_m at h
  rw [hop] at htg h; simp only [pair_fst_m, pair_snd_m, triT] at htg h
  rw [htg] at h
  simp only [proj_pure_m, proj_pi_m, proj_univ_m, proj_ind_m, proj_w_m,
    is_fork_m, is_stem_m, pair_fst_m, pair_snd_m, triT, tree_eq_m, selT] at h
  exact Tree.noConfusion h

private theorem op_tag_disjoint {a b : Nat} (hne : a ≠ b) {op : Tree}
    (h1 : selT (is_fork_m op) (selT (is_stem_m (pair_fst_m op)) (tree_eq_m (pair_fst_m (pair_fst_m op)) (natToTree a)) (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf) = Tree.leaf) :
    selT (is_fork_m op) (selT (is_stem_m (pair_fst_m op)) (tree_eq_m (pair_fst_m (pair_fst_m op)) (natToTree b)) (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf) ≠ Tree.leaf := by
  intro h2
  obtain ⟨_, h1'⟩ := and_inv h1; obtain ⟨_, eq1⟩ := and_inv h1'
  obtain ⟨_, h2'⟩ := and_inv h2; obtain ⟨_, eq2⟩ := and_inv h2'
  have e1 := tree_eq_inv _ _ eq1; have e2 := tree_eq_inv _ _ eq2
  exact hne (natToTree_inj (e1.symm.trans e2))

private theorem handle_ext_self_mono {tag : Nat}
    {stepM nextM : Tree → (Tree → Tree) → Tree → Tree}
    (hs : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr, stepM g1 f1 fr = Tree.leaf → stepM g2 f2 fr = Tree.leaf)
    (hn : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr, nextM g1 f1 fr = Tree.leaf → nextM g2 f2 fr = Tree.leaf) :
    ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr,
      selT (selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
             (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
               (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree tag))
               (Tree.stem Tree.leaf))
             (Tree.stem Tree.leaf))
        (stepM g1 f1 (Tree.fork (pair_fst_m fr) (Tree.fork (pair_fst_m (pair_snd_m fr))
          (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m fr)))
            (Tree.fork (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
              (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))))))
        (nextM g1 f1 fr) = Tree.leaf →
      selT (selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
             (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
               (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree tag))
               (Tree.stem Tree.leaf))
             (Tree.stem Tree.leaf))
        (stepM g2 f2 (Tree.fork (pair_fst_m fr) (Tree.fork (pair_fst_m (pair_snd_m fr))
          (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m fr)))
            (Tree.fork (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
              (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))))))
        (nextM g2 f2 fr) = Tree.leaf := by
  intro g1 g2 f1 f2 hle fr h
  rcases selT_cases h with ⟨hc, h1⟩ | ⟨hc, h2⟩
  · rw [hc]; exact hs g1 g2 f1 f2 hle _ h1
  · rw [selT_ne' hc]; exact hn g1 g2 f1 f2 hle fr h2

private theorem handle_ext_lift_mono {tag : Nat}
    {stepM nextM : Tree → (Tree → Tree) → Tree → Tree}
    (hnext_mono : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr, nextM g1 f1 fr = Tree.leaf → nextM g2 f2 fr = Tree.leaf)
    (hnext_rej : ∀ g f fr,
      selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
        (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
          (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree tag))
          (Tree.stem Tree.leaf))
        (Tree.stem Tree.leaf) = Tree.leaf →
      nextM g f fr = Tree.leaf → False) :
    ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr,
      nextM g1 f1 fr = Tree.leaf →
      selT (selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
             (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
               (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree tag))
               (Tree.stem Tree.leaf))
             (Tree.stem Tree.leaf))
        (stepM g2 f2 (Tree.fork (pair_fst_m fr) (Tree.fork (pair_fst_m (pair_snd_m fr))
          (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m fr)))
            (Tree.fork (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
              (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))))))
        (nextM g2 f2 fr) = Tree.leaf := by
  intro g1 g2 f1 f2 hle fr h
  refine selT_ind (P := fun r => r = Tree.leaf) (fun hc => False.elim (hnext_rej g1 f1 fr hc h)) (fun _ => ?_)
  exact hnext_mono g1 g2 f1 f2 hle fr h

private theorem H_SUPER_self_mono : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr,
    H_SUPER_m g1 f1 fr = Tree.leaf → H_SUPER_m g2 f2 fr = Tree.leaf :=
  handle_ext_self_mono (tag := 0) (fun _ _ _ _ hle fr => step_super_mono hle fr) (fun _ _ _ _ _ _ h => h)

private theorem H_SUPER_rej {k : Nat} (hk : k > 0) : ∀ g f fr,
    selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
      (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
        (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
        (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf) = Tree.leaf →
    H_SUPER_m g f fr = Tree.leaf → False := by
  intro g f fr hc h
  unfold H_SUPER_m at h
  rcases selT_cases h with ⟨hc2, _⟩ | ⟨_, h2⟩
  · exact op_tag_disjoint (a := k) (b := 0) (Nat.ne_of_gt hk) hc hc2
  · obtain ⟨hf, h1⟩ := and_inv hc; obtain ⟨hs, _⟩ := and_inv h1
    exact H_FULL_m_rejects_stem_op
      (fr := Tree.fork (pair_fst_m fr) (Tree.fork (Tree.fork (strip_ext_env_m (pair_fst_m (pair_fst_m (pair_snd_m fr)))) (pair_snd_m (pair_fst_m (pair_snd_m fr)))) (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m fr))) (Tree.fork (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))))
      hf hs h2

private theorem H_MAHLO_self_mono : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr,
    H_MAHLO_m g1 f1 fr = Tree.leaf → H_MAHLO_m g2 f2 fr = Tree.leaf :=
  handle_ext_self_mono (tag := 1) (fun _ _ _ _ hle fr => step_mahlo_mono hle fr) H_SUPER_self_mono

private theorem H_MAHLO_rej {k : Nat} (hk : k > 1) : ∀ g f fr,
    selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
      (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
        (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
        (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf) = Tree.leaf →
    H_MAHLO_m g f fr = Tree.leaf → False := by
  intro g f fr hc h; unfold H_MAHLO_m at h
  rcases selT_cases h with ⟨hc2, _⟩ | ⟨_, h2⟩
  · exact op_tag_disjoint (a := k) (b := 1) (Nat.ne_of_gt hk) hc hc2
  · exact H_SUPER_rej (Nat.lt_trans (by decide) hk) g f fr hc h2

private theorem H_PI3_self_mono : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr,
    H_PI3_m g1 f1 fr = Tree.leaf → H_PI3_m g2 f2 fr = Tree.leaf :=
  handle_ext_self_mono (tag := 2) (fun _ _ _ _ hle fr => step_pi3_mono hle fr) H_MAHLO_self_mono

private theorem H_PI3_rej {k : Nat} (hk : k > 2) : ∀ g f fr,
    selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
      (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
        (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
        (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf) = Tree.leaf →
    H_PI3_m g f fr = Tree.leaf → False := by
  intro g f fr hc h; unfold H_PI3_m at h
  rcases selT_cases h with ⟨hc2, _⟩ | ⟨_, h2⟩
  · exact op_tag_disjoint (a := k) (b := 2) (Nat.ne_of_gt hk) hc hc2
  · exact H_MAHLO_rej (Nat.lt_trans (by decide) hk) g f fr hc h2

private theorem H_IMPRED_self_mono : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr,
    H_IMPRED_m g1 f1 fr = Tree.leaf → H_IMPRED_m g2 f2 fr = Tree.leaf :=
  handle_ext_self_mono (tag := 3) (fun _ _ _ _ hle fr => step_impred_mono hle fr) H_PI3_self_mono

private theorem H_IMPRED_rej {k : Nat} (hk : k > 3) : ∀ g f fr,
    selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
      (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
        (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
        (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf) = Tree.leaf →
    H_IMPRED_m g f fr = Tree.leaf → False := by
  intro g f fr hc h; unfold H_IMPRED_m at h
  rcases selT_cases h with ⟨hc2, _⟩ | ⟨_, h2⟩
  · exact op_tag_disjoint (a := k) (b := 3) (Nat.ne_of_gt hk) hc hc2
  · exact H_PI3_rej (Nat.lt_trans (by decide) hk) g f fr hc h2

private theorem H_CLASSICAL_self_mono : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr,
    H_CLASSICAL_m g1 f1 fr = Tree.leaf → H_CLASSICAL_m g2 f2 fr = Tree.leaf :=
  handle_ext_self_mono (tag := 4) (fun _ _ _ _ hle fr => step_classical_mono hle fr) H_IMPRED_self_mono

private theorem H_CLASSICAL_rej {k : Nat} (hk : k > 4) : ∀ g f fr,
    selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
      (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
        (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
        (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf) = Tree.leaf →
    H_CLASSICAL_m g f fr = Tree.leaf → False := by
  intro g f fr hc h; unfold H_CLASSICAL_m at h
  rcases selT_cases h with ⟨hc2, _⟩ | ⟨_, h2⟩
  · exact op_tag_disjoint (a := k) (b := 4) (Nat.ne_of_gt hk) hc hc2
  · exact H_IMPRED_rej (Nat.lt_trans (by decide) hk) g f fr hc h2

private theorem H_TG_self_mono : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr,
    H_TG_m g1 f1 fr = Tree.leaf → H_TG_m g2 f2 fr = Tree.leaf :=
  handle_ext_self_mono (tag := 5) (fun _ _ _ _ hle fr => step_tg_mono hle fr) H_CLASSICAL_self_mono

private theorem H_TG_rej {k : Nat} (hk : k > 5) : ∀ g f fr,
    selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
      (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
        (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
        (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf) = Tree.leaf →
    H_TG_m g f fr = Tree.leaf → False := by
  intro g f fr hc h; unfold H_TG_m at h
  rcases selT_cases h with ⟨hc2, _⟩ | ⟨_, h2⟩
  · exact op_tag_disjoint (a := k) (b := 5) (Nat.ne_of_gt hk) hc hc2
  · exact H_CLASSICAL_rej (Nat.lt_trans (by decide) hk) g f fr hc h2

private theorem H_LC_MAHLO_self_mono : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr,
    H_LC_MAHLO_m g1 f1 fr = Tree.leaf → H_LC_MAHLO_m g2 f2 fr = Tree.leaf :=
  handle_ext_self_mono (tag := 6) (fun _ _ _ _ hle fr => step_lc_mahlo_mono hle fr) H_TG_self_mono

private theorem H_LC_MAHLO_rej {k : Nat} (hk : k > 6) : ∀ g f fr,
    selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
      (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
        (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
        (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf) = Tree.leaf →
    H_LC_MAHLO_m g f fr = Tree.leaf → False := by
  intro g f fr hc h; unfold H_LC_MAHLO_m at h
  rcases selT_cases h with ⟨hc2, _⟩ | ⟨_, h2⟩
  · exact op_tag_disjoint (a := k) (b := 6) (Nat.ne_of_gt hk) hc hc2
  · exact H_TG_rej (Nat.lt_trans (by decide) hk) g f fr hc h2

private theorem H_MEAS_self_mono : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr,
    H_MEAS_m g1 f1 fr = Tree.leaf → H_MEAS_m g2 f2 fr = Tree.leaf :=
  handle_ext_self_mono (tag := 7) (fun _ _ _ _ hle fr => step_meas_mono hle fr) H_LC_MAHLO_self_mono

private theorem H_MEAS_rej {k : Nat} (hk : k > 7) : ∀ g f fr,
    selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
      (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
        (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
        (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf) = Tree.leaf →
    H_MEAS_m g f fr = Tree.leaf → False := by
  intro g f fr hc h; unfold H_MEAS_m at h
  rcases selT_cases h with ⟨hc2, _⟩ | ⟨_, h2⟩
  · exact op_tag_disjoint (a := k) (b := 7) (Nat.ne_of_gt hk) hc hc2
  · exact H_LC_MAHLO_rej (Nat.lt_trans (by decide) hk) g f fr hc h2

private theorem H_WOODIN_self_mono : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 → ∀ fr,
    H_WOODIN_m g1 f1 fr = Tree.leaf → H_WOODIN_m g2 f2 fr = Tree.leaf :=
  handle_ext_self_mono (tag := 8) (fun _ _ _ _ hle fr => step_woodin_mono hle fr) H_MEAS_self_mono

private theorem H_WOODIN_rej {k : Nat} (hk : k > 8) : ∀ g f fr,
    selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
      (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
        (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
        (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf) = Tree.leaf →
    H_WOODIN_m g f fr = Tree.leaf → False := by
  intro g f fr hc h; unfold H_WOODIN_m at h
  rcases selT_cases h with ⟨hc2, _⟩ | ⟨_, h2⟩
  · exact op_tag_disjoint (a := k) (b := 8) (Nat.ne_of_gt hk) hc hc2
  · exact H_MEAS_rej (Nat.lt_trans (by decide) hk) g f fr hc h2

theorem core_le_super_proved : ∀ fuel T v pf,
    EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel) T v pf tTrue →
    PowerChecks .pSuper fuel T v pf := by
  intro fuel T v pf h
  have hm := (check_eff_eval H_FULL_l1 H_FULL_l2 h).symm
  unfold PowerChecks tierHandler
  suffices hsup : check_eff_m t_H_SUPER H_SUPER_c1 H_SUPER_m (natToTree fuel) T v pf = Tree.leaf by
    unfold tTrue; rw [← hsup]; exact check_eff_run H_SUPER_l1 H_SUPER_l2 (natToTree fuel) T v pf
  cases fuel with
  | zero => exact Tree.noConfusion hm
  | succ fl1 =>
    unfold check_eff_m eff_engine_m at hm ⊢
    simp only [pair_fst_m, pair_snd_m, triT, env_pruned_m, selT] at hm ⊢
    rcases selT_cases hm with ⟨hop, hfull⟩ | ⟨_, hf⟩
    · rw [hop]
      unfold H_SUPER_m; simp only [pair_fst_m, pair_snd_m, triT, strip_ext_env_m]
      refine selT_ind (P := fun r => r = Tree.leaf) (fun hc => ?_) (fun _ => ?_)
      · obtain ⟨hf0, h1⟩ := and_inv hc; obtain ⟨hs0, _⟩ := and_inv h1
        exact False.elim (H_FULL_m_rejects_stem_op
          (fr := Tree.fork (natToTree fl1) (Tree.fork (Tree.fork Tree.leaf Tree.leaf)
            (Tree.fork (Tree.fork (Tree.fork Tree.leaf (Tree.stem T)) (Tree.fork Tree.leaf (Tree.stem v)))
              (Tree.fork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf)))))
          hf0 hs0 hfull)
      · have heq : run_full_m (natToTree fl1) = eff_engine_m t_H_FULL H_FULL_c1 H_FULL_m (natToTree fl1) :=
          funext (H_FULL_m_eq_eff (natToTree fl1))
        rw [heq]; exact hfull
    · exact Tree.noConfusion hf

private theorem step_mono_adj (t1 t2 : PowerTier) (hnext : tierRank t2 = tierRank t1 + 1) :
    ∀ fuel T v pf, PowerChecks t1 fuel T v pf → PowerChecks t2 fuel T v pf := by
  intro fuel T v pf h
  cases t1 <;> cases t2 <;> simp [tierRank] at hnext
  · have hm := (check_eff_eval H_SUPER_l1 H_SUPER_l2 h).symm
    have hm2 := eff_engine_mono t_H_SUPER t_H_MAHLO H_SUPER_c1 H_MAHLO_c1 H_SUPER_m H_MAHLO_m
      (handle_ext_lift_mono (tag := 1) H_SUPER_self_mono (H_SUPER_rej (k := 1) (by decide))) (natToTree fuel) _ hm
    unfold PowerChecks tierHandler tTrue; rw [← hm2]; exact check_eff_run H_MAHLO_l1 H_MAHLO_l2 _ T v pf
  · have hm := (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h).symm
    have hm2 := eff_engine_mono t_H_MAHLO t_H_PI3 H_MAHLO_c1 H_PI3_c1 H_MAHLO_m H_PI3_m
      (handle_ext_lift_mono (tag := 2) H_MAHLO_self_mono (H_MAHLO_rej (k := 2) (by decide))) (natToTree fuel) _ hm
    unfold PowerChecks tierHandler tTrue; rw [← hm2]; exact check_eff_run H_PI3_l1 H_PI3_l2 _ T v pf
  · have hm := (check_eff_eval H_PI3_l1 H_PI3_l2 h).symm
    have hm2 := eff_engine_mono t_H_PI3 t_H_IMPRED H_PI3_c1 H_IMPRED_c1 H_PI3_m H_IMPRED_m
      (handle_ext_lift_mono (tag := 3) H_PI3_self_mono (H_PI3_rej (k := 3) (by decide))) (natToTree fuel) _ hm
    unfold PowerChecks tierHandler tTrue; rw [← hm2]; exact check_eff_run H_IMPRED_l1 H_IMPRED_l2 _ T v pf
  · have hm := (check_eff_eval H_IMPRED_l1 H_IMPRED_l2 h).symm
    have hm2 := eff_engine_mono t_H_IMPRED t_H_CLASSICAL H_IMPRED_c1 H_CLASSICAL_c1 H_IMPRED_m H_CLASSICAL_m
      (handle_ext_lift_mono (tag := 4) H_IMPRED_self_mono (H_IMPRED_rej (k := 4) (by decide))) (natToTree fuel) _ hm
    unfold PowerChecks tierHandler tTrue; rw [← hm2]; exact check_eff_run H_CLASSICAL_l1 H_CLASSICAL_l2 _ T v pf
  · have hm := (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h).symm
    have hm2 := eff_engine_mono t_H_CLASSICAL t_H_TG H_CLASSICAL_c1 H_TG_c1 H_CLASSICAL_m H_TG_m
      (handle_ext_lift_mono (tag := 5) H_CLASSICAL_self_mono (H_CLASSICAL_rej (k := 5) (by decide))) (natToTree fuel) _ hm
    unfold PowerChecks tierHandler tTrue; rw [← hm2]; exact check_eff_run H_TG_l1 H_TG_l2 _ T v pf
  · have hm := (check_eff_eval H_TG_l1 H_TG_l2 h).symm
    have hm2 := eff_engine_mono t_H_TG t_H_LC_MAHLO H_TG_c1 H_LC_MAHLO_c1 H_TG_m H_LC_MAHLO_m
      (handle_ext_lift_mono (tag := 6) H_TG_self_mono (H_TG_rej (k := 6) (by decide))) (natToTree fuel) _ hm
    unfold PowerChecks tierHandler tTrue; rw [← hm2]; exact check_eff_run H_LC_MAHLO_l1 H_LC_MAHLO_l2 _ T v pf
  · have hm := (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h).symm
    have hm2 := eff_engine_mono t_H_LC_MAHLO t_H_MEAS H_LC_MAHLO_c1 H_MEAS_c1 H_LC_MAHLO_m H_MEAS_m
      (handle_ext_lift_mono (tag := 7) H_LC_MAHLO_self_mono (H_LC_MAHLO_rej (k := 7) (by decide))) (natToTree fuel) _ hm
    unfold PowerChecks tierHandler tTrue; rw [← hm2]; exact check_eff_run H_MEAS_l1 H_MEAS_l2 _ T v pf
  · have hm := (check_eff_eval H_MEAS_l1 H_MEAS_l2 h).symm
    have hm2 := eff_engine_mono t_H_MEAS t_H_WOODIN H_MEAS_c1 H_WOODIN_c1 H_MEAS_m H_WOODIN_m
      (handle_ext_lift_mono (tag := 8) H_MEAS_self_mono (H_MEAS_rej (k := 8) (by decide))) (natToTree fuel) _ hm
    unfold PowerChecks tierHandler tTrue; rw [← hm2]; exact check_eff_run H_WOODIN_l1 H_WOODIN_l2 _ T v pf
  · have hm := (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h).symm
    have hm2 := eff_engine_mono t_H_WOODIN t_H_VOPENKA H_WOODIN_c1 H_VOPENKA_c1 H_WOODIN_m H_VOPENKA_m
      (handle_ext_lift_mono (tag := 9) H_WOODIN_self_mono (H_WOODIN_rej (k := 9) (by decide))) (natToTree fuel) _ hm
    unfold PowerChecks tierHandler tTrue; rw [← hm2]; exact check_eff_run H_VOPENKA_l1 H_VOPENKA_l2 _ T v pf

private def tierOfRank : Nat → PowerTier
  | 0 => .pSuper | 1 => .pMahlo | 2 => .pPi3 | 3 => .pImpred | 4 => .pClassical
  | 5 => .pTG | 6 => .pLCMahlo | 7 => .pMeas | 8 => .pWoodin | _ => .pVopenka

private theorem tierOfRank_rank (t : PowerTier) : tierOfRank (tierRank t) = t := by
  cases t <;> rfl

private theorem tierRank_ofRank {n : Nat} (h : n ≤ 9) : tierRank (tierOfRank n) = n := by
  match n, h with
  | 0, _ | 1, _ | 2, _ | 3, _ | 4, _ | 5, _ | 6, _ | 7, _ | 8, _ | 9, _ => rfl

theorem power_monotone : ∀ t1 t2 fuel T v pf,
    PowerTier.le t1 t2 → PowerChecks t1 fuel T v pf → PowerChecks t2 fuel T v pf := by
  intro t1 t2 fuel T v pf hle h
  obtain ⟨d, hd⟩ := Nat.exists_eq_add_of_le hle
  have hgo : ∀ k, tierRank t1 + k ≤ 9 → PowerChecks (tierOfRank (tierRank t1 + k)) fuel T v pf := by
    intro k
    induction k with
    | zero => intro _; rw [Nat.add_zero, tierOfRank_rank]; exact h
    | succ k' ih =>
      intro hbd
      have hprev := ih (Nat.le_of_succ_le hbd)
      have h1 : tierRank (tierOfRank (tierRank t1 + k')) = tierRank t1 + k' :=
        tierRank_ofRank (Nat.le_of_succ_le hbd)
      have h2 : tierRank (tierOfRank (tierRank t1 + (k' + 1))) = tierRank t1 + (k' + 1) :=
        tierRank_ofRank hbd
      exact step_mono_adj _ _ (by rw [h1, h2, Nat.add_assoc]) fuel T v pf hprev
  have hbd2 : tierRank t2 ≤ 9 := by cases t2 <;> decide
  have hr := hgo d (hd ▸ hbd2)
  rw [← hd, tierOfRank_rank] at hr
  exact hr

-- ================================================================
-- 9. Generic Upper-Tier Combinator (`WithUpper`), Strict Separation & Relative Soundness
-- ================================================================

def WithUpper (Upper : Tree → Tree → Prop) (T v : Tree) : Prop :=
  UncondUniv T v ∨ Upper T v

private theorem withUpper_ext_only {Upper : Tree → Tree → Prop}
    (hUp : ∀ T v, Upper T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag) :
    ∀ T v, WithUpper Upper T v → ∃ tag dat, T = tExtTy tag dat := by
  intro T v h
  rcases h with hu | hup
  · exact uncondUniv_ext_only T v hu
  · obtain ⟨tag, dat, he, _⟩ := hUp T v hup; exact ⟨tag, dat, he⟩

private theorem withUpper_low_inv {Upper : Tree → Tree → Prop}
    (hUp : ∀ T v, Upper T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag)
    {tg : Nat} (hlt : tg < 6) {dat v : Tree}
    (h : WithUpper Upper (tExtTy tg dat) v) : UncondUniv (tExtTy tg dat) v := by
  rcases h with hu | hup
  · exact hu
  · obtain ⟨tag, d, he, hge⟩ := hUp _ v hup
    have e := (extTy_inj he).1; subst e
    exact False.elim (Nat.not_le_of_gt hlt hge)

private theorem withUpper_high_inv {Upper : Tree → Tree → Prop}
    {tg : Nat} (hge : 6 ≤ tg) {dat v : Tree}
    (h : WithUpper Upper (tExtTy tg dat) v) : Upper (tExtTy tg dat) v := by
  rcases h with hu | hup
  · rcases hu with ⟨e, _⟩ | ⟨_, _, e, _⟩ | ⟨e, _⟩ | ⟨_, e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩
    all_goals exact False.elim (Nat.not_le_of_gt (by have := (extTy_inj e).1; subst this; decide) hge)
  · exact hup

private theorem withUpper_univClosed_low {Upper : Tree → Tree → Prop}
    (hUp : ∀ T v, Upper T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag)
    {tg : Nat} (hlt : tg < 6) {dat : Tree} (hC : UnivClosed UncondUniv (tExtTy tg dat)) :
    UnivClosed (WithUpper Upper) (tExtTy tg dat) where
  pred  := fun P hp => Or.inl (hC.pred P hp)
  eq    := fun a b => Or.inl (hC.eq a b)
  sigma := fun A F hA hB => Or.inl (hC.sigma A F (withUpper_low_inv hUp hlt hA)
    (fun a B hd hFB => withUpper_low_inv hUp hlt (hB a B (by rcases hd with hc | hu; exact Or.inl hc; exact Or.inr (Or.inl hu)) hFB)))
  pi    := fun A F hA hB => Or.inl (hC.pi A F (withUpper_low_inv hUp hlt hA)
    (fun a B hd hFB => withUpper_low_inv hUp hlt (hB a B (by rcases hd with hc | hu; exact Or.inl hc; exact Or.inr (Or.inl hu)) hFB)))
  w     := fun A F hA hB => Or.inl (hC.w A F (withUpper_low_inv hUp hlt hA)
    (fun a B hd hFB => withUpper_low_inv hUp hlt (hB a B (by rcases hd with hc | hu; exact Or.inl hc; exact Or.inr (Or.inl hu)) hFB)))

private theorem withUpper_H_IMPRED_sound {Upper : Tree → Tree → Prop} {allowLem : Prop}
    (hUp : ∀ T v, Upper T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag) :
    ExtSoundHandler (WithUpper Upper) allowLem H_IMPRED_m := by
  have hS : SuperClosed (WithUpper Upper) :=
    { ext_only := withUpper_ext_only hUp
      sup_cl   := withUpper_univClosed_low hUp (by decide) uncond_superClosed.sup_cl
      sup_univ := fun k => Or.inl (uncond_superClosed.sup_univ k)
      sup_sub  := fun A B hA hB => Or.inl (uncond_superClosed.sup_sub A B (withUpper_low_inv hUp (by decide) hA) (withUpper_low_inv hUp (by decide) hB))
      sub_cl   := fun A B => withUpper_univClosed_low hUp (by decide) (uncond_superClosed.sub_cl A B)
      sub_l    := fun A B => Or.inl (uncond_superClosed.sub_l A B)
      sub_r    := fun A B => Or.inl (uncond_superClosed.sub_r A B) }
  have hM : MahloClosed (WithUpper Upper) :=
    { ext_only := withUpper_ext_only hUp
      m_cl     := withUpper_univClosed_low hUp (by decide) uncond_mahloClosed.m_cl
      m_lower  := fun X hX => Or.inl (uncond_mahloClosed.m_lower X hX)
      m_sub    := fun A B hA hB => Or.inl (uncond_mahloClosed.m_sub A B (withUpper_low_inv hUp (by decide) hA) (withUpper_low_inv hUp (by decide) hB))
      m_sm     := fun F => Or.inl (uncond_mahloClosed.m_sm F)
      sm_cl    := fun F => withUpper_univClosed_low hUp (by decide) (uncond_mahloClosed.sm_cl F)
      sm_lower := fun F X hX => Or.inl (uncond_mahloClosed.sm_lower F X hX)
      sm_refl  := fun F X Y hX hFY => Or.inl (uncond_mahloClosed.sm_refl F X Y (withUpper_low_inv hUp (by decide) hX) hFY) }
  have hP : Pi3Closed (WithUpper Upper) :=
    { ext_only := withUpper_ext_only hUp
      p_cl     := withUpper_univClosed_low hUp (by decide) uncond_pi3Closed.p_cl
      p_lower  := fun X hX => Or.inl (uncond_pi3Closed.p_lower X hX)
      p_sub    := fun A B hA hB => Or.inl (uncond_pi3Closed.p_sub A B (withUpper_low_inv hUp (by decide) hA) (withUpper_low_inv hUp (by decide) hB))
      p_sm     := fun F => Or.inl (uncond_pi3Closed.p_sm F) }
  have hI : ImpredClosed (WithUpper Upper) :=
    { ext_only := withUpper_ext_only hUp
      ip_pred  := fun P hp => Or.inl (uncond_impredClosed.ip_pred P hp)
      ip_eq    := fun a b => Or.inl (uncond_impredClosed.ip_eq a b)
      ip_sigma := fun A F hA hB => Or.inl (uncond_impredClosed.ip_sigma A F (withUpper_low_inv hUp (by decide) hA)
        (fun a B hd hFB => withUpper_low_inv hUp (by decide) (hB a B (by rcases hd with hc | hu; exact Or.inl hc; exact Or.inr (Or.inl hu)) hFB)))
      ip_pi    := fun A F hB => Or.inl (uncond_impredClosed.ip_pi A F
        (fun a B hd hFB => withUpper_low_inv hUp (by decide) (hB a B (by rcases hd with hc | hu; exact Or.inl hc; exact Or.inr (Or.inl hu)) hFB))) }
  exact handle_ext_sound (step_impred_sound hI)
    (handle_ext_sound (step_pi3_sound hP)
      (handle_ext_sound (step_mahlo_sound hM)
        (handle_ext_sound (step_super_sound hS) h_ext_core_sound)))

-- ---- 9a. Unconditional Fuel/Proof-Independent Strict Separation (All 10 Tiers) ----

private def HighMask (bound : Nat) (T _v : Tree) : Prop :=
  ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag ∧ tag ≤ bound

private theorem highMask_ext (b : Nat) : ∀ T v, HighMask b T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag :=
  fun _ _ ⟨tag, dat, h, h6, _⟩ => ⟨tag, dat, h, h6⟩

private theorem mask_cl (b tg : Nat) (h6 : 6 ≤ tg) (hle : tg ≤ b) (dat : Tree) :
    UnivClosed (WithUpper (HighMask b)) (tExtTy tg dat) where
  pred  := fun _ _ => Or.inr ⟨tg, dat, rfl, h6, hle⟩
  eq    := fun _ _ => Or.inr ⟨tg, dat, rfl, h6, hle⟩
  sigma := fun _ _ _ _ => Or.inr ⟨tg, dat, rfl, h6, hle⟩
  pi    := fun _ _ _ _ => Or.inr ⟨tg, dat, rfl, h6, hle⟩
  w     := fun _ _ _ _ => Or.inr ⟨tg, dat, rfl, h6, hle⟩

private theorem mask_H_CLASSICAL (b : Nat) (h6 : 6 ≤ b) :
    ExtSoundHandler (WithUpper (HighMask b)) True H_CLASSICAL_m :=
  handle_ext_sound (step_classical_sound
    { ext_only := withUpper_ext_only (highMask_ext b)
      s_cl     := fun j => mask_cl b 6 (by decide) h6 (natToTree j)
      s_lower  := fun j _ _ => Or.inr ⟨6, natToTree j, rfl, by decide, h6⟩
      s_cumul  := fun _ j _ => Or.inr ⟨6, natToTree j, rfl, by decide, h6⟩
      lem_ok   := trivial
      ip_sound := fun P hP => uncond_iprop_inv (withUpper_low_inv (highMask_ext b) (by decide) hP) })
    (withUpper_H_IMPRED_sound (highMask_ext b))

private theorem mask_H_TG (b : Nat) (h7 : 7 ≤ b) :
    ExtSoundHandler (WithUpper (HighMask b)) True H_TG_m :=
  handle_ext_sound (step_tg_sound
    { ext_only := withUpper_ext_only (highMask_ext b)
      g_cl     := fun X => mask_cl b 7 (by decide) h7 X
      g_seed   := fun X _ => Or.inr ⟨7, X, rfl, by decide, h7⟩
      g_lower  := fun X _ _ => Or.inr ⟨7, X, rfl, by decide, h7⟩
      g_cumul  := fun Y _ _ => Or.inr ⟨7, tGrothUniv Y, rfl, by decide, h7⟩ })
    (mask_H_CLASSICAL b (Nat.le_trans (by decide) h7))

private theorem mask_H_LC_MAHLO (b : Nat) (h8 : 8 ≤ b) :
    ExtSoundHandler (WithUpper (HighMask b)) True H_LC_MAHLO_m :=
  handle_ext_sound (step_lc_mahlo_sound
    { ext_only := withUpper_ext_only (highMask_ext b)
      u_cl     := mask_cl b 8 (by decide) h8 Tree.leaf
      u_lower  := fun _ _ => Or.inr ⟨8, Tree.leaf, rfl, by decide, h8⟩
      u_groth  := fun _ _ => Or.inr ⟨8, Tree.leaf, rfl, by decide, h8⟩ })
    (mask_H_TG b (Nat.le_trans (by decide) h8))

private theorem mask_H_MEAS (b : Nat) (h9 : 9 ≤ b) :
    ExtSoundHandler (WithUpper (HighMask b)) True H_MEAS_m :=
  handle_ext_sound (step_meas_sound
    { ext_only := withUpper_ext_only (highMask_ext b)
      u_cl     := mask_cl b 9 (by decide) h9 Tree.leaf
      u_lower  := fun _ _ => Or.inr ⟨9, Tree.leaf, rfl, by decide, h9⟩
      u_groth  := fun _ _ => Or.inr ⟨9, Tree.leaf, rfl, by decide, h9⟩ })
    (mask_H_LC_MAHLO b (Nat.le_trans (by decide) h9))

private theorem mask_H_WOODIN (b : Nat) (h10 : 10 ≤ b) :
    ExtSoundHandler (WithUpper (HighMask b)) True H_WOODIN_m :=
  handle_ext_sound (step_woodin_sound
    { ext_only := withUpper_ext_only (highMask_ext b)
      u_cl     := mask_cl b 10 (by decide) h10 Tree.leaf
      u_lower  := fun _ _ => Or.inr ⟨10, Tree.leaf, rfl, by decide, h10⟩
      u_groth  := fun _ _ => Or.inr ⟨10, Tree.leaf, rfl, by decide, h10⟩ })
    (mask_H_MEAS b (Nat.le_trans (by decide) h10))

private theorem mask_H_VOPENKA (b : Nat) (h11 : 11 ≤ b) :
    ExtSoundHandler (WithUpper (HighMask b)) True H_VOPENKA_m :=
  handle_ext_sound (step_vopenka_sound
    { ext_only := withUpper_ext_only (highMask_ext b)
      u_cl     := mask_cl b 11 (by decide) h11 Tree.leaf
      u_lower  := fun _ _ => Or.inr ⟨11, Tree.leaf, rfl, by decide, h11⟩
      u_groth  := fun _ _ => Or.inr ⟨11, Tree.leaf, rfl, by decide, h11⟩ })
    (mask_H_WOODIN b (Nat.le_trans (by decide) h11))

private def LowMask (bound : Nat) (T _v : Tree) : Prop :=
  ∃ t d, T = tExtTy t d ∧ t ≤ bound

private theorem lowMask_cl (b tg : Nat) (hle : tg ≤ b) (dat : Tree) :
    UnivClosed (LowMask b) (tExtTy tg dat) where
  pred  := fun _ _ => ⟨tg, dat, rfl, hle⟩
  eq    := fun _ _ => ⟨tg, dat, rfl, hle⟩
  sigma := fun _ _ _ _ => ⟨tg, dat, rfl, hle⟩
  pi    := fun _ _ _ _ => ⟨tg, dat, rfl, hle⟩
  w     := fun _ _ _ _ => ⟨tg, dat, rfl, hle⟩

private theorem lowMask_H_SUPER (b : Nat) (h1 : 1 ≤ b) :
    ExtSoundHandler (LowMask b) False H_SUPER_m :=
  handle_ext_sound (step_super_sound
    { ext_only := fun _ _ ⟨t, d, e, _⟩ => ⟨t, d, e⟩
      sup_cl   := lowMask_cl b 1 h1 Tree.leaf
      sup_univ := fun _ => ⟨1, Tree.leaf, rfl, h1⟩
      sup_sub  := fun _ _ _ _ => ⟨1, Tree.leaf, rfl, h1⟩
      sub_cl   := fun A B => lowMask_cl b 0 (Nat.zero_le _) (Tree.fork A B)
      sub_l    := fun A B => ⟨0, Tree.fork A B, rfl, Nat.zero_le _⟩
      sub_r    := fun A B => ⟨0, Tree.fork A B, rfl, Nat.zero_le _⟩ })
    h_ext_core_sound

private theorem lowMask_H_MAHLO (b : Nat) (h3 : 3 ≤ b) :
    ExtSoundHandler (LowMask b) False H_MAHLO_m :=
  handle_ext_sound (step_mahlo_sound
    { ext_only := fun _ _ ⟨t, d, e, _⟩ => ⟨t, d, e⟩
      m_cl     := lowMask_cl b 3 h3 Tree.leaf
      m_lower  := fun _ _ => ⟨3, Tree.leaf, rfl, h3⟩
      m_sub    := fun _ _ _ _ => ⟨3, Tree.leaf, rfl, h3⟩
      m_sm     := fun _ => ⟨3, Tree.leaf, rfl, h3⟩
      sm_cl    := fun F => lowMask_cl b 2 (Nat.le_trans (by decide) h3) F
      sm_lower := fun F _ _ => ⟨2, F, rfl, Nat.le_trans (by decide) h3⟩
      sm_refl  := fun F _ _ _ _ => ⟨2, F, rfl, Nat.le_trans (by decide) h3⟩ })
    (lowMask_H_SUPER b (Nat.le_trans (by decide) h3))

private theorem lowMask_H_PI3 (b : Nat) (h4 : 4 ≤ b) :
    ExtSoundHandler (LowMask b) False H_PI3_m :=
  handle_ext_sound (step_pi3_sound
    { ext_only := fun _ _ ⟨t, d, e, _⟩ => ⟨t, d, e⟩
      p_cl     := lowMask_cl b 4 h4 Tree.leaf
      p_lower  := fun _ _ => ⟨4, Tree.leaf, rfl, h4⟩
      p_sub    := fun _ _ _ _ => ⟨4, Tree.leaf, rfl, h4⟩
      p_sm     := fun _ => ⟨4, Tree.leaf, rfl, h4⟩ })
    (lowMask_H_MAHLO b (Nat.le_trans (by decide) h4))

private theorem tier_rejects_high_tag {tier : PowerTier} {tg : Nat} {dat v pf : Tree} {fuel : Nat}
    (h : PowerChecks tier fuel (tExtTy tg dat) v pf)
    (hgt : match tier with
      | .pSuper => 1 < tg | .pMahlo => 3 < tg | .pPi3 => 4 < tg | .pImpred => 5 < tg
      | .pClassical => 6 < tg | .pTG => 7 < tg | .pLCMahlo => 8 < tg
      | .pMeas => 9 < tg | .pWoodin => 10 < tg | .pVopenka => 11 < tg) : False := by
  cases tier with
  | pSuper =>
    obtain ⟨t, _, he, hle⟩ := extElem_extTy_inv (check_eff_ext_m_sound
      (lowMask_H_SUPER 1 (Nat.le_refl _)) (check_eff_eval H_SUPER_l1 H_SUPER_l2 h).symm)
    have e := (extTy_inj he).1; subst e; exact Nat.not_le_of_gt hgt hle
  | pMahlo =>
    obtain ⟨t, _, he, hle⟩ := extElem_extTy_inv (check_eff_ext_m_sound
      (lowMask_H_MAHLO 3 (Nat.le_refl _)) (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h).symm)
    have e := (extTy_inj he).1; subst e; exact Nat.not_le_of_gt hgt hle
  | pPi3 =>
    obtain ⟨t, _, he, hle⟩ := extElem_extTy_inv (check_eff_ext_m_sound
      (lowMask_H_PI3 4 (Nat.le_refl _)) (check_eff_eval H_PI3_l1 H_PI3_l2 h).symm)
    have e := (extTy_inj he).1; subst e; exact Nat.not_le_of_gt hgt hle
  | pImpred =>
    have hu := extElem_extTy_inv (power_uncond_elem (Nat.le_refl _) h)
    rcases hu with ⟨e, _⟩ | ⟨_, _, e, _⟩ | ⟨e, _⟩ | ⟨_, e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩
    all_goals exact Nat.not_le_of_gt hgt (by have := (extTy_inj e).1; subst this; decide)
  | pClassical =>
    have hu := withUpper_high_inv (Nat.le_of_lt hgt) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_CLASSICAL 6 (Nat.le_refl _)) (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle
  | pTG =>
    have hu := withUpper_high_inv (Nat.le_trans (by decide) (Nat.le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_TG 7 (Nat.le_refl _)) (check_eff_eval H_TG_l1 H_TG_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle
  | pLCMahlo =>
    have hu := withUpper_high_inv (Nat.le_trans (by decide) (Nat.le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_LC_MAHLO 8 (Nat.le_refl _)) (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle
  | pMeas =>
    have hu := withUpper_high_inv (Nat.le_trans (by decide) (Nat.le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_MEAS 9 (Nat.le_refl _)) (check_eff_eval H_MEAS_l1 H_MEAS_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle
  | pWoodin =>
    have hu := withUpper_high_inv (Nat.le_trans (by decide) (Nat.le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_WOODIN 10 (Nat.le_refl _)) (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle
  | pVopenka =>
    have hu := withUpper_high_inv (Nat.le_trans (by decide) (Nat.le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_VOPENKA 11 (Nat.le_refl _)) (check_eff_eval H_VOPENKA_l1 H_VOPENKA_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle

private def mkExtPf0 (opTag subTag : Nat) : Tree :=
  Tree.fork (Tree.fork Tree.leaf
    (Tree.fork (Tree.stem (natToTree opTag)) (Tree.fork (natToTree subTag) (natToTree 2))))
    Tree.leaf

theorem strict_sep_core_proved : ∃ fuel T v pf,
    PowerChecks .pSuper fuel T v pf ∧
    ∀ fuel' pf', ¬ EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel') T v pf' tTrue := by
  refine ⟨2, tSuperUniv, tUniv 0, mkExtPf0 0 0, ?_, fun _ _ h => H_FULL_never_extTy h⟩
  have hchk : check_eff_m t_H_SUPER H_SUPER_c1 H_SUPER_m (natToTree 2) tSuperUniv (tUniv 0) (mkExtPf0 0 0) = Tree.leaf := rfl
  unfold PowerChecks tierHandler tTrue; rw [← hchk]
  exact check_eff_run H_SUPER_l1 H_SUPER_l2 (natToTree 2) tSuperUniv (tUniv 0) (mkExtPf0 0 0)

theorem power_strict_sep : ∀ t1 t2,
    tierRank t1 < tierRank t2 →
    ∃ fuel T v pf, PowerChecks t2 fuel T v pf ∧ ∀ fuel' pf', ¬ PowerChecks t1 fuel' T v pf' := by
  intro t1 t2 hlt
  cases t2 with
  | pSuper => exact False.elim (Nat.not_lt_zero _ hlt)
  | pMahlo =>
    refine ⟨2, tMahlo, tSuperUniv, mkExtPf0 1 16, ?_, fun _ _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_MAHLO H_MAHLO_c1 H_MAHLO_m (natToTree 2) tMahlo tSuperUniv (mkExtPf0 1 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_MAHLO_l1 H_MAHLO_l2 (natToTree 2) tMahlo tSuperUniv (mkExtPf0 1 16)
  | pPi3 =>
    refine ⟨2, tPi3Univ, tMahlo, mkExtPf0 2 16, ?_, fun _ _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_PI3 H_PI3_c1 H_PI3_m (natToTree 2) tPi3Univ tMahlo (mkExtPf0 2 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_PI3_l1 H_PI3_l2 (natToTree 2) tPi3Univ tMahlo (mkExtPf0 2 16)
  | pImpred =>
    refine ⟨2, tIProp, tEmpty, mkExtPf0 3 1, ?_, fun _ _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_IMPRED H_IMPRED_c1 H_IMPRED_m (natToTree 2) tIProp tEmpty (mkExtPf0 3 1) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_IMPRED_l1 H_IMPRED_l2 (natToTree 2) tIProp tEmpty (mkExtPf0 3 1)
  | pClassical =>
    refine ⟨2, tSetUniv 0, tIProp, mkExtPf0 4 16, ?_, fun _ _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_CLASSICAL H_CLASSICAL_c1 H_CLASSICAL_m (natToTree 2) (tSetUniv 0) tIProp (mkExtPf0 4 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_CLASSICAL_l1 H_CLASSICAL_l2 (natToTree 2) (tSetUniv 0) tIProp (mkExtPf0 4 16)
  | pTG =>
    refine ⟨2, tGrothUniv (tSetUniv 0), tSetUniv 0, mkExtPf0 5 14, ?_, fun _ _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_TG H_TG_c1 H_TG_m (natToTree 2) (tGrothUniv (tSetUniv 0)) (tSetUniv 0) (mkExtPf0 5 14) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_TG_l1 H_TG_l2 (natToTree 2) (tGrothUniv (tSetUniv 0)) (tSetUniv 0) (mkExtPf0 5 14)
  | pLCMahlo =>
    refine ⟨2, tBigMahlo, tSetUniv 0, mkExtPf0 6 16, ?_, fun _ _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_LC_MAHLO H_LC_MAHLO_c1 H_LC_MAHLO_m (natToTree 2) tBigMahlo (tSetUniv 0) (mkExtPf0 6 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_LC_MAHLO_l1 H_LC_MAHLO_l2 (natToTree 2) tBigMahlo (tSetUniv 0) (mkExtPf0 6 16)
  | pMeas =>
    refine ⟨2, tMeasUniv, tBigMahlo, mkExtPf0 7 16, ?_, fun _ _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_MEAS H_MEAS_c1 H_MEAS_m (natToTree 2) tMeasUniv tBigMahlo (mkExtPf0 7 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_MEAS_l1 H_MEAS_l2 (natToTree 2) tMeasUniv tBigMahlo (mkExtPf0 7 16)
  | pWoodin =>
    refine ⟨2, tWoodinUniv, tMeasUniv, mkExtPf0 8 16, ?_, fun _ _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_WOODIN H_WOODIN_c1 H_WOODIN_m (natToTree 2) tWoodinUniv tMeasUniv (mkExtPf0 8 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_WOODIN_l1 H_WOODIN_l2 (natToTree 2) tWoodinUniv tMeasUniv (mkExtPf0 8 16)
  | pVopenka =>
    refine ⟨2, tVopenkaUniv, tWoodinUniv, mkExtPf0 9 16, ?_, fun _ _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_VOPENKA H_VOPENKA_c1 H_VOPENKA_m (natToTree 2) tVopenkaUniv tWoodinUniv (mkExtPf0 9 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_VOPENKA_l1 H_VOPENKA_l2 (natToTree 2) tVopenkaUniv tWoodinUniv (mkExtPf0 9 16)

-- ================================================================
-- 10. Relative Soundness of Classical & Large-Cardinal Tiers (0 Axioms)
-- ================================================================

private theorem mkRelSound {tier : PowerTier} {U : Tree → Tree → Prop} {allowLem : Prop}
    (hU_ext : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat)
    (helem : ∀ fuel T v pf, PowerChecks tier fuel T v pf → ExtElem U allowLem (flen (natToTree fuel)) T v) :
    RelSound tier where
  no_empty         := fun _ _ _ h => extElem_no_empty hU_ext (helem _ _ _ _ h)
  no_unit_to_empty := fun _ _ _ h => extElem_no_unit_to_empty hU_ext (helem _ _ _ _ h)
  no_false_eq      := fun _ _ _ h => extElem_no_false_eq hU_ext (helem _ _ _ _ h)
  no_eff_pure      := fun fuel T v x h => tier_no_eff_pure tier fuel T v x h

private def ClassicalUp (M : OmegaInaccModel) (T v : Tree) : Prop :=
  ∃ j, T = tSetUniv j ∧ M.SetUnivIn j v

private def TGUp (M : TGModel) (T v : Tree) : Prop :=
  ClassicalUp M.toOmegaInaccModel T v ∨ (∃ X, T = tGrothUniv X ∧ M.GrothIn X v)

private def LCMahloUp (M : ClassicalMahloModel) (T v : Tree) : Prop :=
  TGUp M.toTGModel T v ∨ (T = tBigMahlo ∧ M.BigMahloIn v)

private def MeasUp (M : MeasurableModel) (T v : Tree) : Prop :=
  LCMahloUp M.toClassicalMahloModel T v ∨ (T = tMeasUniv ∧ M.MeasIn v)

private def WoodinUp (M : WoodinModel) (T v : Tree) : Prop :=
  MeasUp M.toMeasurableModel T v ∨ (T = tWoodinUniv ∧ M.WoodinIn v)

private def VopenkaUp (M : VopenkaModel) (T v : Tree) : Prop :=
  WoodinUp M.toWoodinModel T v ∨ (T = tVopenkaUniv ∧ M.VopenkaIn v)

private theorem classicalUp_ext (M : OmegaInaccModel) : ∀ T v, ClassicalUp M T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag :=
  fun _ _ ⟨j, h, _⟩ => ⟨6, natToTree j, h, by decide⟩

private theorem tgUp_ext (M : TGModel) : ∀ T v, TGUp M T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag := by
  intro T v h; rcases h with h1 | ⟨X, rfl, _⟩; exact classicalUp_ext _ _ _ h1; exact ⟨7, X, rfl, by decide⟩

private theorem lcMahloUp_ext (M : ClassicalMahloModel) : ∀ T v, LCMahloUp M T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag := by
  intro T v h; rcases h with h1 | ⟨rfl, _⟩; exact tgUp_ext _ _ _ h1; exact ⟨8, Tree.leaf, rfl, by decide⟩

private theorem measUp_ext (M : MeasurableModel) : ∀ T v, MeasUp M T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag := by
  intro T v h; rcases h with h1 | ⟨rfl, _⟩; exact lcMahloUp_ext _ _ _ h1; exact ⟨9, Tree.leaf, rfl, by decide⟩

private theorem woodinUp_ext (M : WoodinModel) : ∀ T v, WoodinUp M T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag := by
  intro T v h; rcases h with h1 | ⟨rfl, _⟩; exact measUp_ext _ _ _ h1; exact ⟨10, Tree.leaf, rfl, by decide⟩

private theorem vopenkaUp_ext (M : VopenkaModel) : ∀ T v, VopenkaUp M T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag := by
  intro T v h; rcases h with h1 | ⟨rfl, _⟩; exact woodinUp_ext _ _ _ h1; exact ⟨11, Tree.leaf, rfl, by decide⟩

private theorem classicalClosed_of {Upper : Tree → Tree → Prop} (M : OmegaInaccModel)
    (hUp : ∀ T v, Upper T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag)
    (hin : ∀ j v, M.SetUnivIn j v → Upper (tSetUniv j) v)
    (hout : ∀ j v, Upper (tSetUniv j) v → M.SetUnivIn j v) :
    ClassicalClosed (WithUpper Upper) (∀ Q : Prop, Q ∨ ¬ Q) where
  ext_only := withUpper_ext_only hUp
  s_cl := fun j =>
    { pred  := fun P hp => Or.inr (hin j P (M.set_pred j P hp))
      eq    := fun a b => Or.inr (hin j (tEq a b) (M.set_eq j a b))
      sigma := fun A F hA hB => Or.inr (hin j _ (M.set_sigma j A F (hout j A (withUpper_high_inv (by decide) hA))
        (fun a B hc hFB => hout j B (withUpper_high_inv (by decide) (hB a B (Or.inl hc) hFB)))))
      pi    := fun A F hA hB => Or.inr (hin j _ (M.set_pi j A F (hout j A (withUpper_high_inv (by decide) hA))
        (fun a B hc hFB => hout j B (withUpper_high_inv (by decide) (hB a B (Or.inl hc) hFB)))))
      w     := fun A F hA hB => Or.inr (hin j _ (M.set_w j A F (hout j A (withUpper_high_inv (by decide) hA))
        (fun a B hc hFB => hout j B (withUpper_high_inv (by decide) (hB a B (Or.inl hc) hFB))))) }
  s_lower  := fun j X hX => Or.inr (hin j X (M.set_lower j X hX))
  s_cumul  := fun i j hij => Or.inr (hin j (tSetUniv i) (M.set_cumul i j hij))
  lem_ok   := M.em
  ip_sound := fun P hP => uncond_iprop_inv (withUpper_low_inv hUp (by decide) hP)

private theorem tgClosed_of {Upper : Tree → Tree → Prop} (M : TGModel)
    (hUp : ∀ T v, Upper T v → ∃ tag dat, T = tExtTy tag dat ∧ 6 ≤ tag)
    (hin : ∀ X v, M.GrothIn X v → Upper (tGrothUniv X) v)
    (hout : ∀ X v, Upper (tGrothUniv X) v → M.GrothIn X v) :
    TGClosed (WithUpper Upper) where
  ext_only := withUpper_ext_only hUp
  g_cl := fun X =>
    { pred  := fun P hp => Or.inr (hin X P (M.groth_pred X P hp))
      eq    := fun a b => Or.inr (hin X (tEq a b) (M.groth_eq X a b))
      sigma := fun A F hA hB => Or.inr (hin X _ (M.groth_sigma X A F (hout X A (withUpper_high_inv (by decide) hA))
        (fun a B hc hFB => hout X B (withUpper_high_inv (by decide) (hB a B (Or.inl hc) hFB)))))
      pi    := fun A F hA hB => Or.inr (hin X _ (M.groth_pi X A F (hout X A (withUpper_high_inv (by decide) hA))
        (fun a B hc hFB => hout X B (withUpper_high_inv (by decide) (hB a B (Or.inl hc) hFB)))))
      w     := fun A F hA hB => Or.inr (hin X _ (M.groth_w X A F (hout X A (withUpper_high_inv (by decide) hA))
        (fun a B hc hFB => hout X B (withUpper_high_inv (by decide) (hB a B (Or.inl hc) hFB))))) }
  g_seed  := fun X hX => Or.inr (hin X X (M.groth_seed X hX))
  g_lower := fun X v hv => Or.inr (hin X v (M.groth_lower X v hv))
  g_cumul := fun Y v hv => Or.inr (hin (tGrothUniv Y) v (M.groth_cumul Y v (hout Y v (withUpper_high_inv (by decide) hv))))

private theorem lcUnivClosed_of {Upper : Tree → Tree → Prop} {tag : Nat} {Lower : Tree → Prop}
    {InU : Tree → Prop} (h6 : 6 ≤ tag)
    (hUp : ∀ T v, Upper T v → ∃ tg d, T = tExtTy tg d ∧ 6 ≤ tg)
    (hin : ∀ v, InU v → Upper (tExtTy tag Tree.leaf) v)
    (hout : ∀ v, Upper (tExtTy tag Tree.leaf) v → InU v)
    (hlow : ∀ X, Lower X → InU X) (hgr : ∀ X, InU X → InU (tGrothUniv X))
    (hpr : ∀ P, IsPredShape P → InU P) (heq : ∀ a b, InU (tEq a b))
    (hsig : ∀ A F, InU A → (∀ a B, CoreElem A a → EvalsTo F a B → InU B) → InU (tSigma A F))
    (hpi  : ∀ A F, InU A → (∀ a B, CoreElem A a → EvalsTo F a B → InU B) → InU (tPi A F))
    (hw   : ∀ A F, InU A → (∀ a B, CoreElem A a → EvalsTo F a B → InU B) → InU (tW A F)) :
    LCUnivClosed (WithUpper Upper) tag Lower where
  ext_only := withUpper_ext_only hUp
  u_cl :=
    { pred  := fun P hp => Or.inr (hin P (hpr P hp))
      eq    := fun a b => Or.inr (hin (tEq a b) (heq a b))
      sigma := fun A F hA hB => Or.inr (hin _ (hsig A F (hout A (withUpper_high_inv h6 hA))
        (fun a B hc hFB => hout B (withUpper_high_inv h6 (hB a B (Or.inl hc) hFB)))))
      pi    := fun A F hA hB => Or.inr (hin _ (hpi A F (hout A (withUpper_high_inv h6 hA))
        (fun a B hc hFB => hout B (withUpper_high_inv h6 (hB a B (Or.inl hc) hFB)))))
      w     := fun A F hA hB => Or.inr (hin _ (hw A F (hout A (withUpper_high_inv h6 hA))
        (fun a B hc hFB => hout B (withUpper_high_inv h6 (hB a B (Or.inl hc) hFB))))) }
  u_lower := fun X hX => Or.inr (hin X (hlow X hX))
  u_groth := fun X hX => Or.inr (hin _ (hgr X (hout X (withUpper_high_inv h6 hX))))

theorem sound_classical_proved (M : OmegaInaccModel) :
    RelSound .pClassical ∧
    (∀ fuel k pf, ¬ PowerChecks .pClassical fuel (tSetUniv k) (tSetUniv k) pf) ∧
    (∀ fuel P v pf, PowerChecks .pClassical fuel (tFn (tFn (tFn P tEmpty) tEmpty) P) v pf →
      ∀ Q, TySem 0 P Q → ¬ (¬ ∃ x, Q x) → ∃ x, Q x) := by
  have hs : ExtSoundHandler (WithUpper (ClassicalUp M)) (∀ Q : Prop, Q ∨ ¬ Q) H_CLASSICAL_m :=
    handle_ext_sound (step_classical_sound (classicalClosed_of M (classicalUp_ext M)
      (fun j v hv => ⟨j, rfl, hv⟩)
      (fun j v ⟨j', he, hv⟩ => by have ⟨_, hd⟩ := extTy_inj he; have ej := natToTree_inj hd; subst ej; exact hv)))
      (withUpper_H_IMPRED_sound (classicalUp_ext M))
  have helem : ∀ fuel T v pf, PowerChecks .pClassical fuel T v pf →
      ExtElem (WithUpper (ClassicalUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (flen (natToTree fuel)) T v :=
    fun _ _ _ _ h => check_eff_ext_m_sound hs (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (classicalUp_ext M)) helem, ?_, ?_⟩
  · intro fuel k pf h
    obtain ⟨j, he, hj⟩ := withUpper_high_inv (by decide) (extElem_extTy_inv (helem fuel _ _ pf h))
    have ⟨_, hd⟩ := extTy_inj he; have ej := natToTree_inj hd; subst ej
    exact M.no_self k hj
  · intro _ _ _ _ _ Q _ hnn
    rcases M.em (∃ x, Q x) with hex | hnex
    · exact hex
    · exact False.elim (hnn hnex)

theorem sound_tg_proved (M : TGModel) :
    RelSound .pTG ∧ (∀ fuel X pf, ¬ PowerChecks .pTG fuel (tGrothUniv X) (tGrothUniv X) pf) := by
  have hcl := classicalClosed_of M.toOmegaInaccModel (tgUp_ext M)
    (fun j v hv => Or.inl ⟨j, rfl, hv⟩)
    (fun j v h => by rcases h with ⟨j', he, hv⟩ | ⟨_, he, _⟩
                     · have ⟨_, hd⟩ := extTy_inj he; have ej := natToTree_inj hd; subst ej; exact hv
                     · exact False.elim (extTy_ne_of_tag (by decide) he))
  have htg := tgClosed_of M (tgUp_ext M)
    (fun X v hv => Or.inr ⟨X, rfl, hv⟩)
    (fun X v h => by rcases h with ⟨_, he, _⟩ | ⟨X', he, hv⟩
                     · exact False.elim (extTy_ne_of_tag (by decide) he)
                     · have ⟨_, hd⟩ := extTy_inj he; subst hd; exact hv)
  have hs : ExtSoundHandler (WithUpper (TGUp M)) (∀ Q : Prop, Q ∨ ¬ Q) H_TG_m :=
    handle_ext_sound (step_tg_sound htg)
      (handle_ext_sound (step_classical_sound hcl) (withUpper_H_IMPRED_sound (tgUp_ext M)))
  have helem : ∀ fuel T v pf, PowerChecks .pTG fuel T v pf →
      ExtElem (WithUpper (TGUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (flen (natToTree fuel)) T v :=
    fun _ _ _ _ h => check_eff_ext_m_sound hs (check_eff_eval H_TG_l1 H_TG_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (tgUp_ext M)) helem, fun fuel X pf h => ?_⟩
  rcases withUpper_high_inv (by decide) (extElem_extTy_inv (helem fuel _ _ pf h)) with ⟨_, he, _⟩ | ⟨X', he, hG⟩
  · exact extTy_ne_of_tag (by decide) he
  · have ⟨_, hd⟩ := extTy_inj he; subst hd; exact M.no_groth_self X hG

theorem sound_lc_mahlo_proved (M : ClassicalMahloModel) :
    RelSound .pLCMahlo ∧ (∀ fuel pf, ¬ PowerChecks .pLCMahlo fuel tBigMahlo tBigMahlo pf) := by
  have hcl := classicalClosed_of M.toOmegaInaccModel (lcMahloUp_ext M)
    (fun j v hv => Or.inl (Or.inl ⟨j, rfl, hv⟩))
    (fun j v h => by rcases h with (⟨j', he, hv⟩ | ⟨_, he, _⟩) | ⟨he, _⟩
                     · have ⟨_, hd⟩ := extTy_inj he; have ej := natToTree_inj hd; subst ej; exact hv
                     all_goals exact False.elim (extTy_ne_of_tag (by decide) he))
  have htg := tgClosed_of M.toTGModel (lcMahloUp_ext M)
    (fun X v hv => Or.inl (Or.inr ⟨X, rfl, hv⟩))
    (fun X v h => by rcases h with (⟨_, he, _⟩ | ⟨X', he, hv⟩) | ⟨he, _⟩
                     · exact False.elim (extTy_ne_of_tag (by decide) he)
                     · have ⟨_, hd⟩ := extTy_inj he; subst hd; exact hv
                     · exact False.elim (extTy_ne_of_tag (by decide) he))
  have hbm := lcUnivClosed_of (tag := 8) (Lower := IsUptoSet) (InU := M.BigMahloIn) (by decide) (lcMahloUp_ext M)
    (fun v hv => Or.inr ⟨rfl, hv⟩)
    (fun v h => by rcases h with (⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨_, hv⟩
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact hv)
    M.bm_lower M.bm_groth M.bm_pred M.bm_eq M.bm_sigma M.bm_pi M.bm_w
  have hs : ExtSoundHandler (WithUpper (LCMahloUp M)) (∀ Q : Prop, Q ∨ ¬ Q) H_LC_MAHLO_m :=
    handle_ext_sound (step_lc_mahlo_sound hbm)
      (handle_ext_sound (step_tg_sound htg)
        (handle_ext_sound (step_classical_sound hcl) (withUpper_H_IMPRED_sound (lcMahloUp_ext M))))
  have helem : ∀ fuel T v pf, PowerChecks .pLCMahlo fuel T v pf →
      ExtElem (WithUpper (LCMahloUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (flen (natToTree fuel)) T v :=
    fun _ _ _ _ h => check_eff_ext_m_sound hs (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (lcMahloUp_ext M)) helem, fun fuel pf h => ?_⟩
  rcases withUpper_high_inv (by decide) (extElem_extTy_inv (helem fuel _ _ pf h)) with (⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨_, hB⟩
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact M.no_bm_self hB

theorem sound_meas_proved (M : MeasurableModel) :
    RelSound .pMeas ∧ (∀ fuel pf, ¬ PowerChecks .pMeas fuel tMeasUniv tMeasUniv pf) := by
  have hcl := classicalClosed_of M.toOmegaInaccModel (measUp_ext M)
    (fun j v hv => Or.inl (Or.inl (Or.inl ⟨j, rfl, hv⟩)))
    (fun j v h => by rcases h with ((⟨j', he, hv⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩
                     · have ⟨_, hd⟩ := extTy_inj he; have ej := natToTree_inj hd; subst ej; exact hv
                     all_goals exact False.elim (extTy_ne_of_tag (by decide) he))
  have htg := tgClosed_of M.toTGModel (measUp_ext M)
    (fun X v hv => Or.inl (Or.inl (Or.inr ⟨X, rfl, hv⟩)))
    (fun X v h => by rcases h with ((⟨_, he, _⟩ | ⟨X', he, hv⟩) | ⟨he, _⟩) | ⟨he, _⟩
                     · exact False.elim (extTy_ne_of_tag (by decide) he)
                     · have ⟨_, hd⟩ := extTy_inj he; subst hd; exact hv
                     all_goals exact False.elim (extTy_ne_of_tag (by decide) he))
  have hbm := lcUnivClosed_of (tag := 8) (Lower := IsUptoSet) (InU := M.BigMahloIn) (by decide) (measUp_ext M)
    (fun v hv => Or.inl (Or.inr ⟨rfl, hv⟩))
    (fun v h => by rcases h with ((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨_, hv⟩) | ⟨he, _⟩
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact hv
                   · exact False.elim (extTy_ne_of_tag (by decide) he))
    M.bm_lower M.bm_groth M.bm_pred M.bm_eq M.bm_sigma M.bm_pi M.bm_w
  have hme := lcUnivClosed_of (tag := 9) (Lower := IsUptoBigMahlo) (InU := M.MeasIn) (by decide) (measUp_ext M)
    (fun v hv => Or.inr ⟨rfl, hv⟩)
    (fun v h => by rcases h with ((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨_, hv⟩
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact hv)
    M.meas_lower M.meas_groth M.meas_pred M.meas_eq M.meas_sigma M.meas_pi M.meas_w
  have hs : ExtSoundHandler (WithUpper (MeasUp M)) (∀ Q : Prop, Q ∨ ¬ Q) H_MEAS_m :=
    handle_ext_sound (step_meas_sound hme)
      (handle_ext_sound (step_lc_mahlo_sound hbm)
        (handle_ext_sound (step_tg_sound htg)
          (handle_ext_sound (step_classical_sound hcl) (withUpper_H_IMPRED_sound (measUp_ext M)))))
  have helem : ∀ fuel T v pf, PowerChecks .pMeas fuel T v pf →
      ExtElem (WithUpper (MeasUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (flen (natToTree fuel)) T v :=
    fun _ _ _ _ h => check_eff_ext_m_sound hs (check_eff_eval H_MEAS_l1 H_MEAS_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (measUp_ext M)) helem, fun fuel pf h => ?_⟩
  rcases withUpper_high_inv (by decide) (extElem_extTy_inv (helem fuel _ _ pf h)) with ((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨_, hM⟩
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact M.no_meas_self hM

theorem sound_woodin_proved (M : WoodinModel) :
    RelSound .pWoodin ∧ (∀ fuel pf, ¬ PowerChecks .pWoodin fuel tWoodinUniv tWoodinUniv pf) := by
  have hcl := classicalClosed_of M.toOmegaInaccModel (woodinUp_ext M)
    (fun j v hv => Or.inl (Or.inl (Or.inl (Or.inl ⟨j, rfl, hv⟩))))
    (fun j v h => by rcases h with (((⟨j', he, hv⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩
                     · have ⟨_, hd⟩ := extTy_inj he; have ej := natToTree_inj hd; subst ej; exact hv
                     all_goals exact False.elim (extTy_ne_of_tag (by decide) he))
  have htg := tgClosed_of M.toTGModel (woodinUp_ext M)
    (fun X v hv => Or.inl (Or.inl (Or.inl (Or.inr ⟨X, rfl, hv⟩))))
    (fun X v h => by rcases h with (((⟨_, he, _⟩ | ⟨X', he, hv⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩
                     · exact False.elim (extTy_ne_of_tag (by decide) he)
                     · have ⟨_, hd⟩ := extTy_inj he; subst hd; exact hv
                     all_goals exact False.elim (extTy_ne_of_tag (by decide) he))
  have hbm := lcUnivClosed_of (tag := 8) (Lower := IsUptoSet) (InU := M.BigMahloIn) (by decide) (woodinUp_ext M)
    (fun v hv => Or.inl (Or.inl (Or.inr ⟨rfl, hv⟩)))
    (fun v h => by rcases h with (((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨_, hv⟩) | ⟨he, _⟩) | ⟨he, _⟩
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact hv
                   all_goals exact False.elim (extTy_ne_of_tag (by decide) he))
    M.bm_lower M.bm_groth M.bm_pred M.bm_eq M.bm_sigma M.bm_pi M.bm_w
  have hme := lcUnivClosed_of (tag := 9) (Lower := IsUptoBigMahlo) (InU := M.MeasIn) (by decide) (woodinUp_ext M)
    (fun v hv => Or.inl (Or.inr ⟨rfl, hv⟩))
    (fun v h => by rcases h with (((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨_, hv⟩) | ⟨he, _⟩
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact hv
                   · exact False.elim (extTy_ne_of_tag (by decide) he))
    M.meas_lower M.meas_groth M.meas_pred M.meas_eq M.meas_sigma M.meas_pi M.meas_w
  have hwo := lcUnivClosed_of (tag := 10) (Lower := IsUptoMeas) (InU := M.WoodinIn) (by decide) (woodinUp_ext M)
    (fun v hv => Or.inr ⟨rfl, hv⟩)
    (fun v h => by rcases h with (((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨_, hv⟩
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact hv)
    M.woodin_lower M.woodin_groth M.woodin_pred M.woodin_eq M.woodin_sigma M.woodin_pi M.woodin_w
  have hs : ExtSoundHandler (WithUpper (WoodinUp M)) (∀ Q : Prop, Q ∨ ¬ Q) H_WOODIN_m :=
    handle_ext_sound (step_woodin_sound hwo)
      (handle_ext_sound (step_meas_sound hme)
        (handle_ext_sound (step_lc_mahlo_sound hbm)
          (handle_ext_sound (step_tg_sound htg)
            (handle_ext_sound (step_classical_sound hcl) (withUpper_H_IMPRED_sound (woodinUp_ext M))))))
  have helem : ∀ fuel T v pf, PowerChecks .pWoodin fuel T v pf →
      ExtElem (WithUpper (WoodinUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (flen (natToTree fuel)) T v :=
    fun _ _ _ _ h => check_eff_ext_m_sound hs (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (woodinUp_ext M)) helem, fun fuel pf h => ?_⟩
  rcases withUpper_high_inv (by decide) (extElem_extTy_inv (helem fuel _ _ pf h)) with (((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨_, hW⟩
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact M.no_woodin_self hW

theorem sound_vopenka_proved (M : VopenkaModel) :
    RelSound .pVopenka ∧ (∀ fuel pf, ¬ PowerChecks .pVopenka fuel tVopenkaUniv tVopenkaUniv pf) := by
  have hcl := classicalClosed_of M.toOmegaInaccModel (vopenkaUp_ext M)
    (fun j v hv => Or.inl (Or.inl (Or.inl (Or.inl (Or.inl ⟨j, rfl, hv⟩)))))
    (fun j v h => by rcases h with ((((⟨j', he, hv⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩
                     · have ⟨_, hd⟩ := extTy_inj he; have ej := natToTree_inj hd; subst ej; exact hv
                     all_goals exact False.elim (extTy_ne_of_tag (by decide) he))
  have htg := tgClosed_of M.toTGModel (vopenkaUp_ext M)
    (fun X v hv => Or.inl (Or.inl (Or.inl (Or.inl (Or.inr ⟨X, rfl, hv⟩)))))
    (fun X v h => by rcases h with ((((⟨_, he, _⟩ | ⟨X', he, hv⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩
                     · exact False.elim (extTy_ne_of_tag (by decide) he)
                     · have ⟨_, hd⟩ := extTy_inj he; subst hd; exact hv
                     all_goals exact False.elim (extTy_ne_of_tag (by decide) he))
  have hbm := lcUnivClosed_of (tag := 8) (Lower := IsUptoSet) (InU := M.BigMahloIn) (by decide) (vopenkaUp_ext M)
    (fun v hv => Or.inl (Or.inl (Or.inl (Or.inr ⟨rfl, hv⟩))))
    (fun v h => by rcases h with ((((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨_, hv⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact hv
                   all_goals exact False.elim (extTy_ne_of_tag (by decide) he))
    M.bm_lower M.bm_groth M.bm_pred M.bm_eq M.bm_sigma M.bm_pi M.bm_w
  have hme := lcUnivClosed_of (tag := 9) (Lower := IsUptoBigMahlo) (InU := M.MeasIn) (by decide) (vopenkaUp_ext M)
    (fun v hv => Or.inl (Or.inl (Or.inr ⟨rfl, hv⟩)))
    (fun v h => by rcases h with ((((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨_, hv⟩) | ⟨he, _⟩) | ⟨he, _⟩
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact hv
                   all_goals exact False.elim (extTy_ne_of_tag (by decide) he))
    M.meas_lower M.meas_groth M.meas_pred M.meas_eq M.meas_sigma M.meas_pi M.meas_w
  have hwo := lcUnivClosed_of (tag := 10) (Lower := IsUptoMeas) (InU := M.WoodinIn) (by decide) (vopenkaUp_ext M)
    (fun v hv => Or.inl (Or.inr ⟨rfl, hv⟩))
    (fun v h => by rcases h with ((((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨_, hv⟩) | ⟨he, _⟩
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact hv
                   · exact False.elim (extTy_ne_of_tag (by decide) he))
    M.woodin_lower M.woodin_groth M.woodin_pred M.woodin_eq M.woodin_sigma M.woodin_pi M.woodin_w
  have hvo := lcUnivClosed_of (tag := 11) (Lower := IsUptoWoodin) (InU := M.VopenkaIn) (by decide) (vopenkaUp_ext M)
    (fun v hv => Or.inr ⟨rfl, hv⟩)
    (fun v h => by rcases h with ((((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨_, hv⟩
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact False.elim (extTy_ne_of_tag (by decide) he)
                   · exact hv)
    M.vopenka_lower M.vopenka_groth M.vopenka_pred M.vopenka_eq M.vopenka_sigma M.vopenka_pi M.vopenka_w
  have hs : ExtSoundHandler (WithUpper (VopenkaUp M)) (∀ Q : Prop, Q ∨ ¬ Q) H_VOPENKA_m :=
    handle_ext_sound (step_vopenka_sound hvo)
      (handle_ext_sound (step_woodin_sound hwo)
        (handle_ext_sound (step_meas_sound hme)
          (handle_ext_sound (step_lc_mahlo_sound hbm)
            (handle_ext_sound (step_tg_sound htg)
              (handle_ext_sound (step_classical_sound hcl) (withUpper_H_IMPRED_sound (vopenkaUp_ext M)))))))
  have helem : ∀ fuel T v pf, PowerChecks .pVopenka fuel T v pf →
      ExtElem (WithUpper (VopenkaUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (flen (natToTree fuel)) T v :=
    fun _ _ _ _ h => check_eff_ext_m_sound hs (check_eff_eval H_VOPENKA_l1 H_VOPENKA_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (vopenkaUp_ext M)) helem, fun fuel pf h => ?_⟩
  rcases withUpper_high_inv (by decide) (extElem_extTy_inv (helem fuel _ _ pf h)) with ((((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨_, hV⟩
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact M.no_vopenka_self hV

theorem extRelProofs : ExtRelSpec where
  core_le_super   := core_le_super_proved
  monotone        := power_monotone
  strict_sep_core := strict_sep_core_proved
  strict_sep      := power_strict_sep
  sound_classical := sound_classical_proved
  sound_tg        := sound_tg_proved
  sound_lc_mahlo  := sound_lc_mahlo_proved
  sound_meas      := sound_meas_proved
  sound_woodin    := sound_woodin_proved
  sound_vopenka   := sound_vopenka_proved

#print axioms extUncondProofs
#print axioms extRelProofs

end DispCore

