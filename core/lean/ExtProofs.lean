/-
  Disp Power-Hierarchy Extension Kernels (`core/power_kernels.disp`): Proofs (Lean 4)
  ===================================================================================
  Proves EVERY field of `ExtUncondSpec` (unconditional soundness of `H_SUPER`,
  `H_MAHLO`, `H_PI3`, `H_IMPRED`) AND `ExtRelSpec` (`H_FULL ⊆ H_SUPER`, 10-tier
  monotonicity, proof-independent strict separation across all 10 tiers, and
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
open KernelTree KernelLift ExtTree ExtLift Effects

set_option maxRecDepth 100000
set_option maxHeartbeats 4000000
set_option linter.unusedSimpArgs false
set_option linter.unusedVariables false

local notation "N1" => Tree.fork Tree.leaf Tree.leaf
local notation "N2" => Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)

-- ================================================================
-- 1. Exact Disjointness & Stratification Lemmas
-- ================================================================

theorem extTy_eval (tag : Nat) (dat v : Tree) :
    EvalsTo (tExtTy tag dat) v
      (tEffOp (.fork (.stem (natToTree (extCode tag))) (.fork dat v)) t_eff_pure) :=
  ext_ty_l3 _ _ _

theorem extTy_not_tySem (tag : Nat) (dat : Tree) {lvl : Nat} {P : Tree → Prop}
    (h : TySem lvl (tExtTy tag dat) P) : False := by
  obtain ⟨_, sem⟩ := h
  cases sem _ _ (extTy_eval tag dat .leaf) with
  | other _ _ no => exact no ⟨_, _, rfl⟩
  | op op => cases op

theorem extTy_not_BLo {n tag dat v} (h : BLo n (tExtTy tag dat) v) : False := by
  obtain ⟨_, e, ok⟩ := BLo_effLoK (BLo_le (Nat.le_succ n) _ _ h)
  rw [evalsTo_det e (extTy_eval tag dat v)] at ok
  cases ok

theorem extTy_not_pred (tag : Nat) (dat : Tree) : ¬ SmallType (tExtTy tag dat) :=
  fun ⟨_, ht⟩ => extTy_not_tySem tag dat ht

theorem extTy_ne_univ (tag : Nat) (dat : Tree) (k : Nat) : tExtTy tag dat ≠ tUniv k := by
  intro h
  have e := extTy_eval tag dat .leaf
  rw [h] at e
  cases evalsTo_det e (Universe_l2 (natToTree k) .leaf)

private theorem extCode_inj {a b : Nat} (h : extCode a = extCode b) : a = b := by
  unfold extCode at h
  repeat' first | omega | split at h

theorem extTy_inj {t1 t2 : Nat} {d1 d2 : Tree} (h : tExtTy t1 d1 = tExtTy t2 d2) :
    t1 = t2 ∧ d1 = d2 := by
  have e := extTy_eval t1 d1 .leaf
  rw [h] at e
  have same := evalsTo_det e (extTy_eval t2 d2 .leaf)
  simp only [tEffOp, Tree.fork.injEq, Tree.stem.injEq, and_true, true_and] at same
  exact ⟨extCode_inj (natToTree_inj same.1), same.2⟩

theorem extTy_ne_of_tag {t1 t2 : Nat} {d1 d2 : Tree} (hne : t1 ≠ t2) :
    tExtTy t1 d1 ≠ tExtTy t2 d2 :=
  fun h => hne (extTy_inj h).1

theorem extTy_ne_eq (tag : Nat) (dat a b : Tree) : tExtTy tag dat ≠ tEq a b := by
  intro h
  have e := extTy_eval tag dat (.stem .leaf)
  rw [h] at e
  cases evalsTo_det e (Eq_l3 a b (.stem .leaf))

theorem extTy_ne_sigma (tag : Nat) (dat A F : Tree) : tExtTy tag dat ≠ tSigma A F := by
  intro h
  cases h

theorem extTy_ne_pi (tag : Nat) (dat A F : Tree) : tExtTy tag dat ≠ tPi A F := by
  intro h
  have e := extTy_eval tag dat .leaf
  rw [h] at e
  cases evalsTo_det e (pi_eval A F .leaf)

theorem extTy_ne_w (tag : Nat) (dat A F : Tree) : tExtTy tag dat ≠ tW A F := by
  intro h
  have e := extTy_eval tag dat .leaf
  rw [h] at e
  cases evalsTo_det e (w_eval A F .leaf)

theorem tEmpty_isPred : SmallType tEmpty := ⟨_, tEmpty_tySem⟩
theorem tUnit_isPred : SmallType tUnit := ⟨_, tUnit_tySem⟩

theorem extTy_ne_tEmpty (tag : Nat) (dat : Tree) : tExtTy tag dat ≠ tEmpty :=
  fun h => extTy_not_pred tag dat (h ▸ tEmpty_isPred)

theorem H_FULL_never_extTy {tag dat v pf}
    (hev : EvalsTo4 KernelTree.t_check_eff KernelTree.t_H_FULL (tExtTy tag dat) v pf tTrue) : False := by
  obtain ⟨hC1, hM, hh1, hh2, hsound⟩ := row_handler_sound valid_H_FULL
  have hchk : check_eff_m KernelTree.t_H_FULL hC1 hM (tExtTy tag dat) v pf = Tree.leaf :=
    (check_eff_eval hh1 hh2 hev).symm
  exact extTy_not_BLo (check_eff_m_bound hsound hchk)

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

private theorem tPi_inj {A F B G} (e : tPi A F = tPi B G) : A = B ∧ F = G := by
  have ev := pi_eval A F .leaf
  rw [e] at ev
  cases evalsTo_det ev (pi_eval B G .leaf)
  exact ⟨rfl,rfl⟩

private theorem tFn_unit_empty_ne_lem (P : Tree) :
    tFn (tFn (tFn P tEmpty) tEmpty) P ≠ tFn tUnit tEmpty := by
  intro h
  cases (tPi_inj h).1

private theorem eq_ne_pi {a b A F} : tEq a b ≠ tPi A F := by
  intro h
  have ev := Eq_l3 a b (.stem .leaf)
  change EvalsTo (tEq a b) _ _ at ev
  rw [h] at ev
  cases evalsTo_det ev (pi_eval A F _)

private theorem tPi_not_tySem_of_ext {lvl tag dat} {F : Tree} {P : Tree → Prop}
    (h : TySem lvl (tPi (tExtTy tag dat) F) P) : False := by
  obtain ⟨_, sem⟩ := h
  cases sem _ _ (pi_eval _ _ .leaf) with
  | other _ _ no => exact no ⟨_, _, rfl⟩
  | op op =>
    cases op with
    | op_forall ha => exact extTy_not_tySem tag dat ha

theorem H_FULL_m_sound : SoundHandler H_FULL_m :=
  dispatch_row_sound t_ROW_FULL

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
    obtain ⟨_,sem⟩ := hP
    cases sem _ _ (pi_eval A F v) with
    | other _ _ no => exact False.elim (no ⟨_,_,rfl⟩)
    | op head _ _ tail =>
      cases head with
      | @op_forall _ _ _ PA Q hPA _ hQ =>
        have good : ForallSem PA Q v := by
          intro a ha
          have base : BaseElem U False N A a := .inl (.inr ⟨lvl,PA,hPA,ha⟩)
          obtain ⟨B,hFB⟩ := hFtot a base
          obtain ⟨y,hvy⟩ := hvtot a base
          exact ⟨y,hvy,ih a B y base hFB hvy lvl (Q a) (hQ a B ha hFB)⟩
        cases tail good _ (eff_pure_eval _) with
        | eff_t p => exact p
        | other _ no => exact False.elim (no rfl)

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
        tySemEff_pi (F := .fork .leaf tEmpty) (Q := fun _ y => EvalsTo tEmpty y tTrue)
          tUnit_tySem (fun a _ => ⟨tEmpty, evals_K tEmpty a⟩)
          (fun a B _ he => by rw [evalsTo_det he (evals_K tEmpty a)]; exact tEmpty_tySem)
      have hf := (bridge (N + 1) hTy f).1 hlo
      obtain ⟨y, _, hy⟩ := hf Tree.leaf (is_leaf_l1 Tree.leaf)
      exact K_eval_false_absurd hy
    · obtain ⟨tag, dat, he⟩ := hU_ext _ f hu
      exact extTy_ne_pi tag dat _ _ he.symm
    · exact tFn_unit_empty_ne_lem P heq.symm
  | pi_univ A F _ hA _ _ _ =>
    have h1 := (tPi_inj hT).1
    subst h1; obtain ⟨tag, dat, he⟩ := hA
    exact extTy_not_pred tag dat (he ▸ tUnit_isPred)
  | pi_abs A F _ _ hvtot hfn =>
    obtain ⟨h1,h2⟩ := tPi_inj hT
    subst h1; subst h2
    have hu : BaseElem U allowLem N tUnit Tree.leaf :=
      Or.inl (by exact Or.inr ⟨0, _, tUnit_tySem, is_leaf_l1 Tree.leaf⟩)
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
    · exact Tree.noConfusion (tEq_eval_true_inv ((bridge (N + 1) (tEq_tySem _ _) v).1 hlo)).2
    · obtain ⟨tag, dat, he⟩ := hU_ext _ v hu
      exact extTy_ne_eq tag dat _ _ he.symm
    · exact eq_ne_pi heq
  | pi_univ _ _ _ _ _ _ _ => exact eq_ne_pi hT
  | pi_abs _ _ _ _ _ _ => exact eq_ne_pi hT

abbrev extFacts (env : Tree) := (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env)))))

structure ExtEnvSat (U : Tree → Tree → Prop) (allowLem : Prop) (ρ : List Tree) (N : Nat) (env : Tree) : Prop where
  allCore : ∀ n, EnvSat ρ n env
  ext_univ : ∀ u U_v, env_has_pair_m (extFacts env) (Tree.stem Tree.leaf) u U_v = Tree.leaf →
      ∃ tU TU, symAt ρ u = some tU ∧ Den ρ U_v TU ∧ U TU tU
  ext_abs  : ∀ u x, env_has_pair_m (extFacts env) (Tree.stem N1) u x = Tree.leaf →
      ∃ tu tx, symAt ρ u = some tu ∧ symAt ρ x = some tx ∧ BaseElem U allowLem N tx tu
  ext_u_in : ∀ u U_v, env_lookup_tagged_m (extFacts env) (Tree.stem Tree.leaf) u = Tree.stem U_v →
      ∃ tU TU, symAt ρ u = some tU ∧ Den ρ U_v TU ∧ U TU tU

theorem ExtEnvSat.core {U L ρ N env} (h : ExtEnvSat U L ρ N env) : EnvSat ρ N env := h.allCore N

theorem extEnvSat_nil {U allowLem ρ N} : ExtEnvSat U allowLem ρ N t_empty_env where
  allCore := fun _ => EnvSat.empty
  ext_univ := fun _ _ h => Tree.noConfusion h
  ext_abs  := fun _ _ h => Tree.noConfusion h
  ext_u_in := fun _ _ h => Tree.noConfusion h

theorem extEnvSat_ext {U allowLem ρ ρ' N env} (he : Ext ρ ρ') (hE : ExtEnvSat U allowLem ρ N env) :
    ExtEnvSat U allowLem ρ' N env where
  allCore := fun n => envSat_ext he (hE.allCore n)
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
    ExtEnvSat U allowLem ρ N
      (pushFact env (Tree.fork (Tree.stem Tree.leaf) (Tree.fork u U_v))) where
  allCore := fun n => envSat_push_facts (hE.allCore n) (.foreign _ _)
  ext_univ := fun u' U_v' hp => by
    change selT (selT (tree_eq_m (Tree.stem Tree.leaf) (Tree.stem Tree.leaf)) (selT (tree_eq_m u u') (tree_eq_m U_v U_v') (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf)) Tree.leaf (env_has_pair_m (extFacts env) (Tree.stem Tree.leaf) u' U_v') = Tree.leaf at hp
    rw [tree_eq_refl] at hp; simp only [selT] at hp
    rcases selT_cases hp with ⟨heq, _⟩ | ⟨_, htl⟩
    · obtain ⟨e1, e2⟩ := and_inv heq
      rw [tree_eq_inv _ _ e1] at hu; rw [tree_eq_inv _ _ e2] at hUv
      exact ⟨tU, TU, hu, hUv, hU⟩
    · exact hE.ext_univ u' U_v' htl
  ext_abs := fun u' x' hp => by
    change selT (selT (tree_eq_m (Tree.stem Tree.leaf) (Tree.stem N1)) _ _) _ (env_has_pair_m (extFacts env) (Tree.stem N1) u' x') = Tree.leaf at hp
    have hne : tree_eq_m (Tree.stem Tree.leaf) (Tree.stem N1) = Tree.stem Tree.leaf := rfl
    rw [hne] at hp; exact hE.ext_abs u' x' hp
  ext_u_in := fun u' U_v' hp => by
    change selT (selT (tree_eq_m (Tree.stem Tree.leaf) (Tree.stem Tree.leaf)) (tree_eq_m u u') (Tree.stem Tree.leaf)) (Tree.stem U_v) (env_lookup_tagged_m (extFacts env) (Tree.stem Tree.leaf) u') = Tree.stem U_v' at hp
    rw [tree_eq_refl] at hp; simp only [selT] at hp
    rcases selT_cases hp with ⟨heq, hst⟩ | ⟨_, htl⟩
    · rw [tree_eq_inv _ _ heq] at hu
      have e2 : U_v = U_v' := Tree.stem.inj hst; subst e2
      exact ⟨tU, TU, hu, hUv, hU⟩
    · exact hE.ext_u_in u' U_v' htl

theorem extEnvSat_cons_abs {U allowLem ρ N env u x tu tx}
    (hE : ExtEnvSat U allowLem ρ N env)
    (hu : symAt ρ u = some tu) (hx : symAt ρ x = some tx) (hb : BaseElem U allowLem N tx tu) :
    ExtEnvSat U allowLem ρ N
      (pushFact env (Tree.fork (Tree.stem N1) (Tree.fork u x))) where
  allCore := fun n => envSat_push_facts (hE.allCore n) (.foreign _ _)
  ext_univ := fun u' U_v' hp => by
    change selT (selT (tree_eq_m (Tree.stem N1) (Tree.stem Tree.leaf)) _ _) _ (env_has_pair_m (extFacts env) (Tree.stem Tree.leaf) u' U_v') = Tree.leaf at hp
    have hne : tree_eq_m (Tree.stem N1) (Tree.stem Tree.leaf) = Tree.stem Tree.leaf := rfl
    rw [hne] at hp; exact hE.ext_univ u' U_v' hp
  ext_abs := fun u' x' hp => by
    change selT (selT (tree_eq_m (Tree.stem N1) (Tree.stem N1)) (selT (tree_eq_m u u') (tree_eq_m x x') (Tree.stem Tree.leaf)) (Tree.stem Tree.leaf)) Tree.leaf (env_has_pair_m (extFacts env) (Tree.stem N1) u' x') = Tree.leaf at hp
    rw [tree_eq_refl] at hp; simp only [selT] at hp
    rcases selT_cases hp with ⟨heq, _⟩ | ⟨_, htl⟩
    · obtain ⟨e1, e2⟩ := and_inv heq
      rw [tree_eq_inv _ _ e1] at hu; rw [tree_eq_inv _ _ e2] at hx
      exact ⟨tu, tx, hu, hx, hb⟩
    · exact hE.ext_abs u' x' htl
  ext_u_in := fun u' U_v' hp => by
    change selT (selT (tree_eq_m (Tree.stem N1) (Tree.stem Tree.leaf)) _ _) _ (env_lookup_tagged_m (extFacts env) (Tree.stem Tree.leaf) u') = Tree.stem U_v' at hp
    have hne : tree_eq_m (Tree.stem N1) (Tree.stem Tree.leaf) = Tree.stem Tree.leaf := rfl
    rw [hne] at hp; exact hE.ext_u_in u' U_v' hp

theorem ctor_sound {ρ tv T a b A B ctor mid out}
    (ht : Den ρ tv T) (ha : Den ρ a A) (hb : Den ρ b B)
    (l : EvalsTo ctor A mid) (r : EvalsTo mid B out)
    (run : run_ctor_m ctor a b = .stem tv) : T = out := by
  obtain ⟨R, reach, hR⟩ := eval_mach_sim (n := 0) (steps := natToTree 512) EnvSat.empty
    (sim_den (.run (.conc ctor) ha (.to hb .nil))) run
  have actual := reaches_of_evalsTo ctor A _ [.to B] _ l (show Reaches (mDeliver mid [.to B]) out from by cases mid <;> exact r)
  exact (den_det ht hR).trans (mAdvance_det reach actual)

theorem core_family_sound {ρ env tv p T tag} {mid : Tree → Tree} {ty : Tree → Tree → Tree}
    (l : ∀ A, EvalsTo (selT (is_leaf_m tag) t_Pi t_W) A (mid A))
    (r : ∀ A B, EvalsTo (mid A) B (ty A B))
    (h : core_family_m (.fork env (lenT ρ)) tag tv = .stem p)
    (ht : Den ρ tv T) :
    ∃ a b A B, p = .fork a b ∧ T = ty A B ∧ Den ρ a A ∧ Den ρ b B := by
  unfold core_family_m at h
  rcases selT_cases h with ⟨_,h⟩ | ⟨_,bad⟩
  · rcases selT_cases h with ⟨test,out⟩ | ⟨_,bad⟩
    · obtain ⟨wa,test⟩ := and_inv test
      obtain ⟨wb,eq⟩ := and_inv test
      obtain ⟨A,ha⟩ := v_wf_den (ρ := ρ) wa
      obtain ⟨B,hb⟩ := v_wf_den (ρ := ρ) wb
      exact ⟨_,_,A,B,(Tree.stem.inj out).symm,ctor_sound ht ha hb (l A) (r A B)
        (tree_eq_inv _ _ eq),ha,hb⟩
    · cases bad
  · cases bad

private theorem decode_sound {ρ env tv T p}
    (h : ext_decode_m (.fork env (lenT ρ)) tv = .stem p) (ht : Den ρ tv T) :
    ∃ r d, p = .fork r d ∧ ((r = .leaf ∧ ∃ k, T = tUniv k) ∨
      ∃ i x, r = natToTree (i+1) ∧ Den ρ d x ∧ T = ext_ty_c2 r x) := by
  unfold ext_decode_m at h
  rcases selT_cases h with ⟨_,h⟩ | ⟨_,bad⟩
  · rcases selT_cases h with ⟨core,out⟩ | ⟨_,h⟩
    · obtain ⟨nat,eq⟩ := and_inv (and_inv (and_inv core).2).2
      obtain ⟨k,hk⟩ := Nat_inv nat
      have e := tree_eq_inv _ _ eq
      rw [hk] at e
      rw [e] at ht
      exact ⟨_,_,(Tree.stem.inj out).symm,.inl ⟨rfl,k,den_conc_inv ht⟩⟩
    rcases selT_cases h with ⟨test,out⟩ | ⟨_,bad⟩
    · obtain ⟨nat,test⟩ := and_inv (and_inv (and_inv test).2).2
      obtain ⟨nz,test⟩ := and_inv test
      obtain ⟨wf,eq⟩ := and_inv test
      obtain ⟨i,hi⟩ := Nat_inv nat
      cases i with
      | zero => rw [hi] at nz; cases nz
      | succ i =>
        obtain ⟨x,hx⟩ := v_wf_den (ρ := ρ) wf
        exact ⟨_,_,(Tree.stem.inj out).symm,.inr ⟨i,x,hi,hx,
          ctor_sound ht (.conc _) hx (ext_ty_l1 _) (ext_ty_l2 _ x) (tree_eq_inv _ _ eq)⟩⟩
    · cases bad
  · cases bad

private theorem extCode_pos (tag : Nat) : natToTree (extCode tag) ≠ .leaf := by
  have pos : 0 < extCode tag := by
    unfold extCode
    repeat' first | omega | split
  cases e : extCode tag with
  | zero => exact False.elim ((Nat.ne_of_gt pos) e)
  | succ _ => intro h; cases h

private theorem decode_tag {ρ env tv T tag p}
    (h : ext_decode_m (.fork env (lenT ρ)) tv = .stem p)
    (code : pair_fst_m p = natToTree (extCode tag)) (ht : Den ρ tv T) :
    ∃ x, Den ρ (pair_snd_m p) x ∧ T = tExtTy tag x := by
  have dec := decode_sound h ht
  clear h
  obtain ⟨r,d,rfl,h⟩ := dec
  change r = natToTree (extCode tag) at code
  rcases h with ⟨rfl,_⟩ | ⟨_,x,_,hx,eq⟩
  · exact False.elim (extCode_pos tag code.symm)
  · rw [code] at eq
    exact ⟨x,hx,eq⟩

theorem ext_ty_dat_sound {ρ tag env tv T dat_v}
    (h : ext_ty_dat_m (.fork env (lenT ρ)) (natToTree (extCode tag)) tv = Tree.stem dat_v)
    (hT : Den ρ tv T) : ∃ d, Den ρ dat_v d ∧ T = tExtTy tag d := by
  unfold ext_ty_dat_m at h
  rcases selT_cases h with ⟨hit,h⟩ | ⟨_,bad⟩
  · obtain ⟨p,e⟩ := is_stem_inv hit
    rw [e] at h
    rcases selT_cases h with ⟨code,out⟩ | ⟨_,bad⟩
    · cases Tree.stem.inj out
      exact decode_tag e (tree_eq_inv _ _ code) hT
    · cases bad
  · cases bad

private inductive Ranked : Tree → Tree → Prop where
  | core (k : Nat) : Ranked (natToTree 0) (tUniv k)
  | sup : Ranked (natToTree 1) tSuperUniv
  | mahlo : Ranked (natToTree 2) tMahlo
  | pi3 : Ranked (natToTree 3) tPi3Univ
  | iprop : Ranked (natToTree 4) tIProp
  | set (k : Nat) : Ranked (natToTree 5) (tSetUniv k)
  | groth (X : Tree) : Ranked (natToTree 6) (tGrothUniv X)
  | big : Ranked (natToTree 7) tBigMahlo
  | meas : Ranked (natToTree 8) tMeasUniv
  | woodin : Ranked (natToTree 9) tWoodinUniv
  | vopenka : Ranked (natToTree 10) tVopenkaUniv

private theorem rank_sound {ρ env tv T r}
    (h : ext_rank_m (ext_decode_m (.fork env (lenT ρ)) tv) = .stem r)
    (ht : Den ρ tv T) : Ranked r T := by
  unfold ext_rank_m at h
  rcases selT_cases h with ⟨hit,h⟩ | ⟨_,bad⟩
  · obtain ⟨p,e⟩ := is_stem_inv hit
    obtain ⟨i,d,rfl,view⟩ := decode_sound e ht
    rw [e] at h
    simp only [pair_fst_m,pair_snd_m,triT] at h
    rcases view with ⟨rfl,k,rfl⟩ | ⟨j,x,rfl,hx,rfl⟩
    · cases Tree.stem.inj (show Tree.stem .leaf = .stem r from h)
      exact .core k
    rcases selT_cases h with ⟨set,h⟩ | ⟨_,h⟩
    · rcases selT_cases h with ⟨valid,out⟩ | ⟨_,bad⟩
      · cases Tree.stem.inj out
        rw [tree_eq_inv _ _ set]
        obtain ⟨box,nat⟩ := and_inv valid
        obtain ⟨v,rfl⟩ := is_stem_inv box
        obtain ⟨k,ek⟩ := Nat_inv nat
        change v = natToTree k at ek
        rw [den_conc_inv hx,ek]
        exact .set k
      · cases bad
    rcases selT_cases h with ⟨valid,out⟩ | ⟨_,bad⟩
    · cases Tree.stem.inj out
      rcases or_inv valid with zero | valid
      · cases zero
      rcases or_inv valid with groth | both
      · rw [tree_eq_inv _ _ groth]
        exact .groth x
      obtain ⟨lt,unit⟩ := and_inv both
      have ed : d = .stem .leaf := tree_eq_inv _ _ unit
      subst d
      rw [den_conc_inv hx]
      match j with
      | 0 => exact .sup
      | 1 => exact .mahlo
      | 2 => exact .pi3
      | 3 => exact .iprop
      | 4 => exact .set 0
      | 5 => exact .groth .leaf
      | 6 => exact .big
      | 7 => exact .meas
      | 8 => exact .woodin
      | 9 => exact .vopenka
      | j+10 => exact Tree.noConfusion lt
    · cases bad
  · cases bad

private theorem rank_ext {r T} (h : Ranked r T) (ne : r ≠ Tree.leaf) :
    ∃ tag dat, T = tExtTy tag dat := by
  cases h <;> first | exact absurd rfl ne | exact ⟨_, _, rfl⟩

private def Below (limit : Nat) (T : Tree) :=
  ∃ r, Ranked r T ∧ r ≠ natToTree 6 ∧ nat_le_m r (natToTree limit) = Tree.leaf

private theorem lower_sound {ρ n env tv T limit} (hE : EnvSat ρ n env)
    (h : is_lower_univ_m (.fork env (lenT ρ)) (natToTree limit) tv = Tree.leaf) (hT : Den ρ tv T) :
    Below limit T := by
  unfold is_lower_univ_m at h
  obtain ⟨hs, h⟩ := and_inv h
  obtain ⟨r, hr⟩ := is_stem_inv hs
  rw [hr] at h
  obtain ⟨hne, le⟩ := and_inv h
  refine ⟨r, rank_sound hr hT, ?_, le⟩
  intro eq
  subst r
  exact not_inv hne (tree_eq_refl _)

local macro "lower_cases" : tactic => `(tactic|
  (rintro ⟨r, hr, ne, le⟩
   cases hr <;> first
     | exact absurd rfl ne
     | exact Tree.noConfusion le
     | repeat' first | exact Or.inr rfl | exact Or.inr ⟨_, rfl⟩ | exact ⟨_, rfl⟩ | apply Or.inl))

private theorem below_1 {T} : Below 1 T → IsLowerPredic T := by lower_cases
private theorem below_2 {T} : Below 2 T → IsUptoMahlo T := by lower_cases
private theorem below_4 {T} : Below 4 T → IsUptoIProp T := by lower_cases
private theorem below_5 {T} : Below 5 T → IsUptoSet T := by lower_cases
private theorem below_6 {T} : Below 6 T → IsUptoSet T := by lower_cases
private theorem below_7 {T} : Below 7 T → IsUptoBigMahlo T := by lower_cases
private theorem below_8 {T} : Below 8 T → IsUptoMeas T := by lower_cases
private theorem below_9 {T} : Below 9 T → IsUptoWoodin T := by lower_cases

-- Core facts have natural number tags. Adding them preserves every stem-tagged lookup.
private def Preserves (env out : Tree) :=
  ∀ P : Tree → Prop, P (extFacts env) →
    (∀ xs tag body, P xs → P (.fork (.fork (.fork .leaf tag) body) xs)) → P (extFacts out)

private theorem preserves_subst (env key value : Tree) : Preserves env (try_subst_m env key value) := by
  intro P base _
  unfold try_subst_m
  repeat' first | exact base | refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => ?_)

private theorem preserves_equation (env a b : Tree) : Preserves env (assume_eq_m env a b) := by
  intro P base push
  unfold assume_eq_m
  refine selT_ind (P := fun e => P (extFacts e)) (fun _ => base) (fun _ => ?_)
  refine selT_ind (P := fun e => P (extFacts e)) (fun _ => base) (fun _ => ?_)
  refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => ?_)
  all_goals exact preserves_subst _ _ _ P base push

private theorem preserves_eq (env a b : Tree) : Preserves env (assume_eq_pair_m env a b) := by
  intro P base push
  unfold assume_eq_pair_m
  refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => preserves_equation _ _ _ P base push)
  exact preserves_equation _ _ _ P (preserves_equation _ _ _ P base push) push

private theorem preserves_fact (env tag a b : Tree) : Preserves env (Ty_fact_m env tag a b) := by
  intro P base push
  unfold Ty_fact_m
  repeat' first | exact base | exact push _ _ _ base |
    refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => ?_)

private theorem preserves_result (env r : Tree) : Preserves env (Ty_result_m env r) := by
  intro P base push
  unfold Ty_result_m
  refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => ?_)
  · refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => ?_)
    · exact preserves_fact _ _ _ _ P base push
    · exact push _ _ _ (preserves_fact _ _ _ _ P base push)
  · exact selT_ind (P := fun e => P (extFacts e)) (fun _ => base) (fun _ => base)

private theorem preserves_base (env tv v u : Tree) : Preserves env (Ty_assume_base_m (.fork env u) tv v) := by
  intro P base push
  let e := pushFact env (.fork (natToTree 8) (.fork v (resolved env tv)))
  have typed : P (extFacts e) := push _ _ _ base
  unfold Ty_assume_base_m
  refine selT_ind (P := fun x => P (extFacts x)) (fun _ => ?_) (fun _ => ?_)
  · exact typed
  refine selT_ind (P := fun x => P (extFacts x)) (fun _ => preserves_result e _ P typed push) (fun _ => ?_)
  refine selT_ind (P := fun x => P (extFacts x)) (fun _ => preserves_eq e _ _ P typed push) (fun _ => ?_)
  exact selT_ind (P := fun x => P (extFacts x)) (fun _ => typed) (fun _ => typed)

private theorem keep_invert (env i steps m tail : Tree) :
    Preserves env (Ops_invert_base_m steps (.fork env i) m tail) := by
  induction steps generalizing env m tail with
  | leaf | stem _ ih | fork _ _ _ ih =>
    intro P base push
    rw [Ops_invert_base_m]
    refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => ?_)
    · try refine ih _ _ _ P ?_ push
      exact selT_ind (P := fun e => P (extFacts e)) (fun _ => preserves_base _ _ _ _ P base push) (fun _ => base)
    refine selT_ind (P := fun e => P (extFacts e)) (fun _ => preserves_result _ _ P base push) (fun _ => ?_)
    refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => ?_)
    · exact selT_ind (P := fun e => P (extFacts e))
        (fun _ => preserves_eq _ _ _ P base push) (fun _ => preserves_base _ _ _ _ P base push)
    refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => base)
    refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => base)
    refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => base)
    refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => ?_)
    · exact selT_ind (P := fun e => P (extFacts e)) (fun _ => base) (fun _ => base)
    · exact selT_ind (P := fun e => P (extFacts e)) (fun _ => preserves_eq _ _ _ P base push) (fun _ => base)

private theorem keep_decompose {env i steps f v go goM}
    (learn : ∀ p, Preserves env (goM p)) :
    Preserves env (Ops_decompose_m go goM (.fork env i) steps f v) := by
  intro P base push
  unfold Ops_decompose_m
  exact selT_ind (P := fun e => P (extFacts e)) (fun _ => learn _ P base push)
    (fun _ => selT_ind (P := fun e => P (extFacts e)) (fun _ => base)
      (fun _ => keep_invert _ _ _ _ _ P base push))

private theorem keep_sequence (fuel env i steps parts : Tree) :
    Preserves env (Ops_learn_sequence_base_m fuel (.fork env i) steps parts) := by
  induction fuel generalizing env parts with
  | leaf | stem fuel ih | fork _ fuel _ ih =>
    intro P base push
    let f := pair_fst_m parts
    let v := pair_fst_m (pair_snd_m parts)
    let e := Ty_assume_base_m (.fork env i) f v
    have head : P (extFacts e) := preserves_base _ _ _ _ P base push
    have next := head
    try
      have nested := keep_decompose (go := Ops_learn_sequence_base_c3 fuel (.fork e i) steps)
        (goM := Ops_learn_sequence_base_m fuel (.fork e i) steps)
        (i := i) (steps := steps) (f := f) (v := v) (ih e)
      have next := selT_ind (c := Ops_composite_m v) (P := fun x => P (extFacts x))
        (fun _ => nested P head push) (fun _ => head)
    rw [Ops_learn_sequence_base_m]
    try
      refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => ?_)
      exact ih _ _ P next push
    exact keep_invert _ _ _ _ _ P next push

private theorem keep_invert_step (env i steps m : Tree) :
    Preserves env (Ops_invert_step_m (.fork env i) steps m) := by
  intro P base push
  unfold Ops_invert_step_m
  exact selT_ind (P := fun e => P (extFacts e))
    (fun _ => keep_sequence _ _ _ _ _ P base push) (fun _ => keep_invert _ _ _ _ _ P base push)

private theorem keep_split (facts env i u : Tree) :
    Preserves env (Ops_split_facts_m facts (.fork env i) u) := by
  induction facts generalizing env with
  | leaf | stem => exact fun _ base _ => base
  | fork _ _ _ ih =>
    intro P base push
    rw [Ops_split_facts_m]
    refine ih _ P ?_ push
    refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => base)
    exact keep_decompose (keep_sequence (natToTree 8) _ _ (natToTree 512)) P base push

private theorem keep_after_subst {env next i} (keep : Preserves env next) :
    Preserves env (Ops_after_subst_m (.fork env i) next) := by
  intro P base push
  have he := keep P base push
  unfold Ops_after_subst_m
  exact selT_ind (P := fun e => P (extFacts e)) (fun _ => he)
    (fun _ => keep_split _ _ _ _ P he push)

private theorem preserves_assume (env tv v u : Tree) : Preserves env (Ty_assume_val_m (.fork env u) tv v) :=
  keep_after_subst (preserves_base _ _ _ _)

private theorem ExtEnvSat.replace {U L ρ N env e}
    (h : ExtEnvSat U L ρ N env) (sat : ∀ n, EnvSat ρ n e) (keep : Preserves env e) :
    ExtEnvSat U L ρ N e := by
  have hp (s a b) := keep (fun xs => env_has_pair_m xs (.stem s) a b =
    env_has_pair_m (extFacts env) (.stem s) a b) rfl (fun _ _ _ h => h)
  have ht (s a) := keep (fun xs => env_lookup_tagged_m xs (.stem s) a =
    env_lookup_tagged_m (extFacts env) (.stem s) a) rfl (fun _ _ _ h => h)
  exact ⟨sat,fun u v p => h.ext_univ u v (hp _ _ _ ▸ p),
    fun u v p => h.ext_abs u v (hp _ _ _ ▸ p),fun u v p => h.ext_u_in u v (ht _ _ ▸ p)⟩

theorem ext_assume_sound {U L ρ N env tv a T}
    (only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat)
    (he : ExtEnvSat U L ρ N env) (ht : Den ρ tv T) (dom : CoreElem T a ∨ U T a) :
    ExtEnvSat U L (ρ ++ [a]) N (ext_assume_m env tv (lenT ρ)) := by
  have ex := ext_app ρ [a]
  have next := extEnvSat_ext ex he
  have hu := symAt_len ρ a []
  unfold ext_assume_m
  refine selT_ind (P := ExtEnvSat U L (ρ ++ [a]) N) (fun _ => next) (fun _ => ?_)
  have hd : Den ρ (resolve_head_m (pair_fst_m (pair_snd_m env)) tv) T := resolve_env_sound he.core ht
  generalize resolve_head_m (pair_fst_m (pair_snd_m env)) tv = r at hd ⊢
  refine selT_ind (P := ExtEnvSat U L (ρ ++ [a]) N) (fun sym => ?_) (fun _ => ?_)
  · obtain ⟨x,rfl⟩ := v_is_sym_inv (and_inv sym).1
    apply extEnvSat_cons_abs next hu (den_sym_inv (den_ext ex hd))
    rcases dom with core | mem
    · exact .inl (.inr core)
    · exact .inr (.inl mem)
  refine selT_ind (P := ExtEnvSat U L (ρ ++ [a]) N) (fun hit => ?_) (fun _ => ?_)
  · rcases dom with ⟨j,P,ty,_⟩ | mem
    · obtain ⟨hs,hn⟩ := and_inv hit
      obtain ⟨rank,hr⟩ := is_stem_inv hs
      rw [hr] at hn
      obtain ⟨tag,dat,rfl⟩ := rank_ext (rank_sound hr hd) (fun e => by subst rank; cases hn)
      exact False.elim (extTy_not_tySem tag dat ty)
    · exact extEnvSat_cons_univ next hu (den_ext ex hd) mem
  have ht := hd
  refine selT_ind (P := ExtEnvSat U L (ρ ++ [a]) N) (fun good => ?_) (fun _ => ?_)
  · rcases dom with ⟨j,P,ty,p⟩ | mem
    · exact next.replace (fun n => Ty_assume_sound (he.allCore (n+1)) ht ((bridge (n+1) ty a).2 p))
        (preserves_assume _ _ _ _)
    obtain ⟨tag,d,rfl⟩ := only T a mem
    exfalso
    rcases or_inv good with dec | tests
    · exact extTy_not_tySem tag d (decides_sound he.core ht dec)
    rcases or_inv tests with known | tests
    · obtain ⟨v,eq⟩ := is_stem_inv known
      obtain ⟨_,hl,code,key,_⟩ := lookup_tagged_sat (envSat_facts he.core) eq
      obtain ⟨_,_,_,rfl,dt,_,ty⟩ := layer_inv7 hl code
      simp only [pair_fst_m,pair_snd_m,triT] at key
      rw [key] at dt
      rw [den_det dt ht] at ty
      exact extTy_not_tySem tag d ty
    rcases or_inv tests with pi | w
    · obtain ⟨_,eq⟩ := is_stem_inv pi
      obtain ⟨_,_,_,_,_,e,_⟩ := core_family_sound (tag := .leaf) Pi_l1 Pi_l2 eq ht
      exact extTy_ne_pi tag d _ _ e
    · obtain ⟨_,eq⟩ := is_stem_inv w
      obtain ⟨_,_,_,_,_,e,_⟩ := core_family_sound (tag := N2) W_l1 W_l2 eq ht
      exact extTy_ne_w tag d _ _ e
  · exact next

-- A pending argument frame is invisible to evaluation until its operand returns.
private def snocFrame (fr : Tree) : Tree → Tree
  | .leaf => .fork fr .leaf
  | .stem s => .fork s (snocFrame fr s)
  | .fork f s => .fork f (snocFrame fr s)

private def attachFrame (fr : Tree) : Tree → Tree
  | .fork .leaf v => m_deliver_go_m (.fork fr .leaf) tFalse v
  | .fork tag (.fork f (.fork x s)) => .fork tag (.fork f (.fork x (snocFrame fr s)))
  | m => m

private theorem attach_sel (fr c a b : Tree) :
    attachFrame fr (selT c a b) = selT c (attachFrame fr a) (attachFrame fr b) := by
  cases c <;> rfl

private theorem deliver_snoc (fr s v : Tree) :
    attachFrame fr (m_deliver_go_m s tFalse v) = m_deliver_go_m (snocFrame fr s) tFalse v := by
  induction s generalizing v with
  | leaf => rfl
  | stem _ ih | fork _ _ _ ih =>
    rw [snocFrame, m_deliver_go_m, m_deliver_go_m]
    simp only [attach_sel, ih]
    rfl

private theorem core_snoc (fr f x s : Tree) :
    attachFrame fr (m_step_core_go_m tFalse f x s) = m_step_core_go_m tFalse f x (snocFrame fr s) := by
  unfold m_step_core_go_m
  simp only [attach_sel, deliver_snoc]
  rfl

private theorem step_snoc (env fr f x s : Tree) :
    attachFrame fr (m_step_env_m env tFalse (.fork N1 (.fork f (.fork x s)))) =
      m_step_env_m env tFalse (.fork N1 (.fork f (.fork x (snocFrame fr s)))) := by
  unfold m_step_env_m
  simp only [pair_fst_m,pair_snd_m,triT,attach_sel,deliver_snoc,core_snoc]
  rfl

/-- The extension rules may inspect only the original type application. During
    evaluation, each outstanding operand owns its final frame. -/
private inductive Before : List Tree → Tree → Machine → Machine → Prop where
  | call {ρ tv vv T x mt mv} : Den ρ tv T → Den ρ vv x → Reaches mt T → Reaches mv x →
      Before ρ (.fork N1 (.fork tv (.fork vv .leaf))) mt mv
  | wait {ρ fr m M mt mv} : Sim ρ m M →
      (∀ ρ' v x, Ext ρ ρ' → Den ρ' v x → Reaches M x →
        Before ρ' (m_deliver_go_m (.fork fr .leaf) tFalse v) mt mv) →
      Before ρ (attachFrame fr m) mt mv

private theorem Before.weaken {ρ σ m mt mv} (ex : Ext ρ σ) (h : Before ρ m mt mv) :
    Before σ m mt mv := by
  cases h with
  | call ht hv rt rv => exact .call (den_ext ex ht) (den_ext ex hv) rt rv
  | wait sm cont =>
    exact .wait (sim_ext ex sm) (fun τ v x e => cont τ v x (ext_trans ex e))

private theorem Before.resume {ρ m mt mv} (h : Before ρ m mt mv) :
    Before ρ (m_resume_m m) mt mv := by
  induction h with
  | call ht hv rt rv => exact .call ht hv rt rv
  | @wait ρ fr m M mt mv sm cont ih =>
    obtain ⟨_,hd,hr⟩ := sm
    cases hd with
    | done hv => exact ih _ _ _ (ext_refl _) hv (hr _ (reaches_done _))
    | run hf hx hs | stuck hf hx hs => exact .wait ⟨_,.run hf hx hs,hr⟩ cont

private theorem Before.step {ρ n env m mt mv} (he : EnvSat ρ n env) (h : Before ρ m mt mv)
    (run : tree_eq_m (pair_fst_m m) N1 = .leaf)
    (nonempty : is_leaf_m (pair_snd_m (pair_snd_m (pair_snd_m m))) ≠ .leaf) :
    Before ρ (m_step_env_m env tFalse m) mt mv := by
  induction h with
  | call => exact absurd rfl nonempty
  | @wait ρ fr m M mt mv sm cont ih =>
    obtain ⟨_,hd,hr⟩ := sm
    cases hd with
    | done hv => exact ih _ _ _ (ext_refl _) hv (hr _ (reaches_done _)) he run nonempty
    | stuck => cases run
    | @run f x s F X fs hf hx hs =>
      change Before ρ (m_step_env_m env tFalse (.fork N1 (.fork f (.fork x (snocFrame fr s))))) mt mv
      rw [← step_snoc]
      exact .wait (m_step_env_sim he ⟨_,.run hf hx hs,hr⟩) cont

private theorem Before.advance {ρ n env m mt mv} (he : EnvSat ρ n env) (steps : Tree)
    (h : Before ρ m mt mv) : Before ρ (to_call_m steps env m) mt mv := by
  induction steps generalizing m with
  | leaf => exact h.resume
  | stem _ ih | fork _ _ _ ih =>
    rw [to_call_m]
    refine selT_ind (P := fun m => Before ρ m mt mv) (fun test => ?_) (fun _ => h.resume)
    obtain ⟨run,ne⟩ := and_inv test
    exact ih (h.step he run (not_inv ne))

private theorem Before.atCall {ρ m mt mv} (h : Before ρ m mt mv)
    (run : valid_goal_m m = .leaf) (empty : is_leaf_m (pair_snd_m (pair_snd_m (pair_snd_m m))) = .leaf) :
    ∃ T x, Reaches mt T ∧ Den ρ (pair_fst_m (pair_snd_m m)) T ∧
      Reaches mv x ∧ Den ρ (pair_fst_m (pair_snd_m (pair_snd_m m))) x := by
  induction h with
  | call ht hv rt rv => exact ⟨_,_,rt,ht,rv,hv⟩
  | @wait ρ fr m M mt mv sm cont ih =>
    obtain ⟨_,hd,hr⟩ := sm
    cases hd with
    | done hv => exact ih _ _ _ (ext_refl _) hv (hr _ (reaches_done _)) run empty
    | stuck => cases run
    | @run f x s => cases s <;> cases empty

private theorem call_at_sound {ρ n env m mt mv steps p} (he : EnvSat ρ n env)
    (h : Before ρ m mt mv) (test : call_at_m steps env m = .stem p) :
    ∃ tv vv T x, p = .fork tv vv ∧ Reaches mt T ∧ Den ρ tv T ∧ Reaches mv x ∧ Den ρ vv x := by
  unfold call_at_m at test
  rcases selT_cases test with ⟨run,test⟩ | ⟨_,bad⟩
  · rcases selT_cases test with ⟨empty,e⟩ | ⟨_,bad⟩
    · obtain ⟨T,x,rt,ht,rv,hv⟩ := (Before.advance he steps h).atCall run empty
      exact ⟨_,_,T,x,(Tree.stem.inj e).symm,rt,resolve_env_sound he ht,rv,resolve_env_sound he hv⟩
    · cases bad
  · cases bad

private def CoreCall (ρ : List Tree) (m : Tree) (mt mv : Machine) : Prop :=
  ∀ n, GoalResult n ρ (.fork .leaf m) → ∃ T v, Reaches mt T ∧ Reaches mv v ∧ BLo (n+1) T v

private theorem CoreCall.weaken {ρ σ m mt mv} (ex : Ext ρ σ) (h : CoreCall ρ m mt mv) :
    CoreCall σ m mt mv := fun n ok => h n (GoalResult.weaken ex (Nat.le_refl n) ok)

private theorem CoreCall.advance {ρ n env m mt mv} (he : EnvSat ρ n env) (steps : Tree)
    (h : CoreCall ρ m mt mv) : CoreCall ρ (to_call_m steps env m) mt mv :=
  fun j ok => h j (fun M sm => ok M (to_call_sim he steps sm))

def ExtGoalOk (U : Tree → Tree → Prop) (allowLem : Prop) (N : Nat)
    (ρ : List Tree) (env : Tree) (goal : Tree) : Prop :=
  ∀ M_T M_v,
    ExtEnvSat U allowLem ρ N env →
    CoreCall ρ goal M_T M_v → Before ρ goal M_T M_v →
    ∃ T t, Reaches M_T T ∧ Reaches M_v t ∧ ExtElem U allowLem N T t

private theorem ExtGoalOk.call {U L N ρ env tv vv T x}
    (h : ExtGoalOk U L N ρ env (pair_snd_m (goal_call_m tv vv))) (he : ExtEnvSat U L ρ N env)
    (ht : Den ρ tv T) (hv : Den ρ vv x) : ExtElem U L N T x := by
  obtain ⟨_,_,rt,rv,ok⟩ := h (.done T) (.done x) he
    (fun _ good => ⟨_,_,reaches_done _,reaches_done _,goal_call_sound good ht hv⟩)
    (.call ht hv (reaches_done _) (reaches_done _))
  rwa [mAdvance_det rt (reaches_done _),mAdvance_det rv (reaches_done _)] at ok

private theorem ExtGoalOk.result {U L N ρ env tv fn arg T f x}
    (h : ExtGoalOk U L N ρ env (pair_snd_m (goal_result_m tv fn arg))) (he : ExtEnvSat U L ρ N env)
    (ht : Den ρ tv T) (hf : Den ρ fn f) (hx : Den ρ arg x) :
    ∃ y, EvalsTo f x y ∧ ExtElem U L N T y := by
  have core : CoreCall ρ (pair_snd_m (goal_result_m tv fn arg)) (.done T) (.run f x []) := by
    intro n good
    obtain ⟨y,e,ok⟩ := goal_result_sound good ht hf hx
    exact ⟨_,_,reaches_done _,e,ok⟩
  obtain ⟨_,y,rt,rv,ok⟩ := h _ _ he core (.wait (fr := .fork N1 tv) (sim_den (.run hf hx .nil))
    (fun _ _ _ ex hy ey => .call (den_ext ex ht) hy (reaches_done _) ey))
  rw [mAdvance_det rt (reaches_done _)] at ok
  exact ⟨y,rv,ok⟩

private theorem ExtGoalOk.body {U L N ρ env fam fn arg F f x}
    (h : ExtGoalOk U L N ρ env (pair_snd_m (goal_body_m fam fn arg))) (he : ExtEnvSat U L ρ N env)
    (hF : Den ρ fam F) (hf : Den ρ fn f) (hx : Den ρ arg x) :
    ∃ D y, EvalsTo F x D ∧ EvalsTo f x y ∧ ExtElem U L N D y := by
  refine h (.run F x []) (.run f x []) he (fun _ good => goal_body_sound good hF hf hx) ?_
  refine .wait (fr := .fork (.fork .leaf N2) (.fork fam arg)) (sim_den (.run hf hx .nil)) ?_
  intro σ v y ex hy ey
  refine .wait (fr := .fork .leaf v) (sim_den (.run (den_ext ex hF) (den_ext ex hx) .nil)) ?_
  exact fun _ _ _ e hd ed => .call hd (den_ext e hy) ed ey

def ExtGoOk (U : Tree → Tree → Prop) (allowLem : Prop) (N : Nat) (goM : Tree → Tree) : Prop :=
  ∀ ρ env goal pf,
    goM (Tree.fork (Tree.fork env (lenT ρ)) (Tree.fork (.fork .leaf goal) pf)) = Tree.leaf →
    ExtGoalOk U allowLem N ρ env goal

def ExtSoundHandler (U : Tree → Tree → Prop) (allowLem : Prop)
    (hM : Tree → (Tree → Tree) → Tree → Tree) : Prop :=
  ∀ N go goM ρ env goal op k,
    proofSize (Tree.fork (Tree.fork Tree.leaf op) k) ≤ N →
    ExtGoOk U allowLem N goM →
    hM go goM (Tree.fork (Tree.fork env (lenT ρ)) (Tree.fork (.fork .leaf goal) (Tree.fork op k))) = Tree.leaf →
    ExtGoalOk U allowLem N ρ env goal

theorem eff_engine_ext_sound {U allowLem} (h : Tree) (hC1 : Tree → (Tree → Tree) → Tree)
    (hM : Tree → (Tree → Tree) → Tree → Tree) (hs : ExtSoundHandler U allowLem hM) (N : Nat) :
    ∀ pf, proofSize pf ≤ N → ExtGoOk U allowLem N (eff_engine_m h hC1 hM pf) := by
  intro branch
  induction branch with
  | leaf | stem =>
    intro _ ρ env goal pf hr _ _ he
    rcases selT_cases hr with ⟨hp, _⟩ | ⟨_, hf⟩
    · exact absurd hp (env_not_pruned he.core)
    · exact Tree.noConfusion hf
  | fork l r il ir =>
    intro hn ρ env goal pf hr
    rcases selT_cases hr with ⟨hp, _⟩ | ⟨_, h1⟩
    · intro _ _ he; exact absurd hp (env_not_pruned he.core)
    rcases selT_cases h1 with ⟨eq, h2⟩ | ⟨_, h2⟩
    · have ep : Tree.fork l r = pf := tree_eq_inv _ _ eq
      subst pf
      rcases selT_cases h2 with ⟨hop, hh⟩ | ⟨_, hf⟩
      · have shape : Tree.fork Tree.leaf (pair_snd_m l) = l := by
          cases l with
          | fork tag op => cases tag <;> first | rfl | contradiction
          | _ => contradiction
        exact hs N _ _ ρ env goal (pair_snd_m l) r (by rw [shape]; exact hn)
          (ir (size_r hn)) hh
      · exact Tree.noConfusion hf
    · rcases selT_cases h2 with ⟨_, hh⟩ | ⟨_, hh⟩
      · exact il (size_l hn) ρ env goal pf hh
      · exact ir (size_r hn) ρ env goal pf hh

theorem check_eff_ext_m_sound {U allowLem} {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree} (hs : ExtSoundHandler U allowLem hM)
    {T v pf : Tree} (hchk : check_eff_m h hC1 hM T v pf = Tree.leaf) :
    ExtElem U allowLem (proofSize pf) T v := by
  have hg := eff_engine_ext_sound h hC1 hM hs (proofSize pf) pf (Nat.le_refl _) [] t_empty_env
    (pair_snd_m (goal_call_m (.stem T) (.stem v))) pf hchk
  exact hg.call extEnvSat_nil (.conc _) (.conc _)

private theorem keep_yes (env a b : Tree) : Preserves env (learn_stuck_m env a b) := by
  intro P base push
  unfold learn_stuck_m
  refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_) (fun _ => ?_)
  · exact preserves_eq _ _ _ P base push
  exact selT_ind (P := fun e => P (extFacts e)) (fun _ => base) (fun _ => base)

private theorem keep_no (env a b : Tree) : Preserves env (learn_negative_m env a b) := by
  intro P base push
  unfold learn_negative_m
  exact selT_ind (P := fun e => P (extFacts e)) (fun _ => base) (fun _ => base)

private theorem both_inv {c a : Tree} (h : selT c a (Tree.stem Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ a = Tree.leaf := by
  rcases selT_cases h with ⟨hc, ha⟩ | ⟨_, hf⟩
  · exact ⟨hc, ha⟩
  · cases hf

private theorem ext_hyp {U L N go goM ρ env goal u P steps k}
    (ok : ExtGoOk U L N goM)
    (h : Ops_step_hyp_m go goM (.fork env (lenT ρ)) (.fork .leaf goal) u P steps k = .leaf) :
    ExtGoalOk U L N ρ env goal := by
  intro mt mv sat stCore sv
  have he := sat.core
  have cont : ∀ {e pf}, goM (.fork (.fork (Ops_after_subst_m (.fork env (lenT ρ)) e) (lenT ρ)) (.fork (.fork .leaf goal) pf)) = .leaf →
      (∀ n, EnvSat ρ n e) → Preserves env e →
      ∃ T v, Reaches mt T ∧ Reaches mv v ∧ ExtElem U L N T v :=
    fun yes core keep => ok ρ _ _ _ yes _ _
      (sat.replace (fun n => after_subst_sound (sat.allCore (n+1)) (core n)) (keep_after_subst keep)) stCore sv
  unfold Ops_step_hyp_m at h
  obtain ⟨has,check⟩ := and_inv h
  have source (n : Nat) : ∃ x T, Den ρ (.fork N2 u) x ∧ Den ρ P T ∧ BUp (n+1) T x := by
    rcases or_inv has with typed | has
    · exact env_has_type_sound (sat.allCore (n+1)) typed
    rcases or_inv has with typed | pred
    · obtain ⟨x,T,hx,ht,up⟩ := env_has_type_sound (sat.allCore (n+1)) typed
      exact ⟨x,T,resolve_inv (envSat_subst he) hx,ht,up⟩
    · obtain ⟨_,hl,tag,key,val⟩ := has_pair_sat (envSat_pred he) pred
      obtain ⟨_,_,x,T,rfl,hx,ht,e⟩ := layer_inv3 hl tag
      exact ⟨x,T,key ▸ hx,val ▸ ht,BUp_of_effUpK e .pure_t⟩
  obtain ⟨x,T,hx,ht,⟨r,e,_⟩,_⟩ := source 0
  have good (n : Nat) : EffUpK (BLo n) (BUp n) r := by
    obtain ⟨y,S,hy,hs,⟨r',e',g⟩,_⟩ := source n
    cases den_det hx hy
    cases den_det ht hs
    cases evalsTo_det e e'
    exact g
  have inv : InvSim r ρ (start_hyp_m env P u) :=
    m_step_core_inv (resolve_env_sound he ht) (resolve_env_sound he hx) .nil e
  rcases selT_cases check with ⟨some,call⟩ | ⟨miss,test⟩
  · obtain ⟨p,parts⟩ := is_stem_inv some
    rw [parts] at call
    exact cont call (fun n => learn_sequence_sound (natToTree 8) (sat.allCore n) inv (good n) parts)
      (keep_sequence (natToTree 8) _ _ _ _)
  have hi := sequence_at_miss steps he inv miss
  change InvSim r ρ (pair_snd_m (sequence_at_m steps (.fork env (lenT ρ)) .leaf
    (start_hyp_m (pair_fst_m (.fork env (lenT ρ))) P u))) at hi
  generalize pair_snd_m (sequence_at_m steps _ .leaf _) = cur at hi test
  rcases selT_cases test with ⟨tri,arms⟩ | ⟨_,test⟩
  · obtain ⟨stuck,tests⟩ := and_inv tri
    obtain ⟨_,desc⟩ := and_inv tests
    obtain ⟨_,arms⟩ := and_inv (and_inv arms).2
    obtain ⟨zero,arms⟩ := and_inv arms
    obtain ⟨one,two⟩ := and_inv arms
    rcases hi with rfl | ⟨_,hd,hr⟩
    · cases desc
    cases hd with
    | @stuck q w st Q W fs hq hw hs =>
      have hu := descendant_symbol desc hw
      have arm : ∀ {ρ' val pf}, Ext ρ ρ' → Den ρ' val W →
          goM (.fork (Ops_refine_ctx_m env
            (Ops_invert_step_m (.fork (pushSubst env (.fork N1 (.fork (pair_snd_m w) val))) (lenT ρ'))
              steps (m_step_core_go_m .leaf q val st)) (lenT ρ')) (.fork (.fork .leaf goal) pf)) = .leaf →
          ∃ T v, Reaches mt T ∧ Reaches mv v ∧ ExtElem U L N T v := by
        intro ρ' val pf ex hv call
        unfold Ops_refine_ctx_m at call
        refine ok _ _ _ _ call _ _ ((extEnvSat_ext ex sat).replace ?_ ?_) (stCore.weaken ex) (sv.weaken ex)
        · intro n
          refine split_facts_sound (listSat_ext ex (envSat_facts (sat.allCore (n+1)))) ?_
          exact Ops_invert_step_sound steps
            (envSat_push_subst (envSat_ext ex (sat.allCore n)) (.subst (symAt_ext ex hu) hv))
            (m_step_core_inv (den_ext ex hq) hv (denStack_ext ex hs) hr) (good n)
        · exact fun P base push => keep_split _ _ _ _ P (keep_invert_step _ _ _ _ P base push) push
      rw [show pair_snd_m (.fork env (lenT ρ)) = lenT ρ from rfl] at one two
      cases W with
      | leaf => exact arm (ext_refl _) (.conc .leaf) zero
      | stem c =>
        rw [← lenT_snoc ρ c] at one
        exact arm (ext_app ρ [c]) (den_v_stem (.sym (symAt_len ρ c []))) one
      | fork a b =>
        rw [← lenT_snoc2 ρ a b] at two
        exact arm (ext_app ρ [a,b])
          (den_v_fork (.sym (symAt_len ρ a [b])) (.sym (symAt_len1 ρ a b []))) two
    | _ => cases stuck
  rcases selT_cases test with ⟨_,rest⟩ | ⟨branch,test⟩
  · exact cont rest (fun n => Ops_invert_sound .leaf tFalse (sat.allCore n) hi (good n)) (keep_invert env (lenT ρ) .leaf cur tFalse)
  · have stuck := not_false_inv (show selT _ tFalse tTrue ≠ .leaf from
      fun no => branch (selT_pos no |>.trans rfl))
    obtain ⟨frame,check⟩ := both_inv test
    obtain ⟨_,decode⟩ := and_inv check
    obtain ⟨some,branches⟩ := both_inv decode
    obtain ⟨_,both⟩ := and_inv branches
    obtain ⟨yes,no⟩ := and_inv both
    rcases hi with rfl | ⟨_,hd,hr⟩
    · cases frame
    cases hd with
    | @stuck q w st Q W fs hq hw hs =>
      cases hs with
      | @res sf sf' st' fs' hfn hs' =>
        simp only [pair_fst_m,pair_snd_m,triT] at some yes no
        obtain ⟨p,hp⟩ := is_stem_inv some
        obtain ⟨a,b,rfl⟩ := decoded_pair hp
        rw [hp] at yes no
        obtain ⟨t,f,hdt,hdf,et,ef⟩ := decode_branch_fn_sound hp hfn
        obtain ⟨z,ez,hz⟩ := reaches_evals_inv hr
        rw [mDeliver_res] at hz
        obtain ⟨y,ey,hy⟩ := reaches_evals_inv hz
        by_cases ht : z = tTrue
        · subst z
          cases evalsTo_det ey et
          exact cont yes (fun n => Ops_invert_step_sound steps (learn_stuck_sound (sat.allCore n) hq hw ez)
            (inv_deliver hs' hdt hy) (good n))
            (fun P base push => keep_invert_step _ _ _ _ P (keep_yes _ _ _ P base push) push)
        · cases evalsTo_det ey (ef z ht)
          exact cont no (fun n => Ops_invert_step_sound steps (learn_negative_sound (sat.allCore n) hq hw ez ht)
            (inv_deliver hs' hdf hy) (good n))
            (fun P base push => keep_invert_step _ _ _ _ P (keep_no _ _ _ P base push) push)
      | _ => cases frame
    | _ => cases stuck

private theorem ext_struct {U L N go goM ρ env goal op k}
    (ok : ExtGoOk U L N goM)
    (h : Ops_struct_step_m go goM (.fork (.fork env (lenT ρ)) (.fork (.fork .leaf goal) (.fork op k))) = .leaf) :
    ExtGoalOk U L N ρ env goal := by
  intro mt mv sat st sv
  unfold Ops_struct_step_m at h
  simp only [pair_fst_m,pair_snd_m,triT] at h
  obtain ⟨_,h⟩ := both_inv h
  rcases selT_cases h with ⟨_,hyp⟩ | ⟨_,h⟩
  · exact ext_hyp ok hyp mt mv sat st sv
  rcases selT_cases h with ⟨_,split⟩ | ⟨_,h⟩
  · cases split
  obtain ⟨_,step⟩ := both_inv h
  obtain ⟨_,call⟩ := and_inv step
  exact ok ρ env _ k call mt mv sat (CoreCall.advance sat.core _ st) (Before.advance sat.core _ sv)

private theorem ext_memo {U L N go goM ρ env goal op k}
    (ok : ExtGoOk U L N goM)
    (h : Ops_memo_step_m go goM (.fork (.fork env (lenT ρ)) (.fork (.fork .leaf goal) (.fork op k))) = .leaf) :
    ExtGoalOk U L N ρ env goal := by
  intro mt mv sat st sv
  unfold Ops_memo_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, hm⟩ | ⟨_, hf⟩
  · have hE := sat.core
    obtain ⟨hfw, hrest⟩ := and_inv hm
    obtain ⟨hxw, hbody⟩ := and_inv hrest
    obtain ⟨tf, hf⟩ := v_wf_den hfw
    obtain ⟨tx, hx⟩ := v_wf_den hxw
    rcases selT_cases hbody with ⟨hev, hck⟩ | ⟨_, fail⟩
    · obtain ⟨y, hy⟩ := is_stem_inv hev
      obtain ⟨ty, hfy, hDy⟩ := eval_mach_sim hE (sim_den (DenMach.run hf hx DenStack.nil)) hy
      have hex := ext_app ρ [ty]
      have hr := symAt_len ρ ty []
      have hE0 n := envSat_ext hex (sat.allCore n)
      have hE1 n := envSat_push_memo (hE0 n) (LayerSat.memo (den_ext hex hf) (den_ext hex hx) hr hfy)
      have hE2 n := envSat_push_eqs (hE1 n) (LayerSat.eq (Den.sym hr) (den_ext hex hDy))
      have hE3 n := envSat_push_subst (hE2 n) (LayerSat.subst hr (den_ext hex hDy))
      rw [hy, ← lenT_snoc ρ ty] at hck
      exact ok (ρ ++ [ty]) _ goal k hck mt mv
        ((extEnvSat_ext hex sat).replace hE3 (fun _ h _ => h)) (st.weaken hex) (sv.weaken hex)
    · exact Tree.noConfusion fail
  · exact Tree.noConfusion hf

private theorem family_body_sound {U allowLem N tag} {go : Tree} {goM : Tree → Tree}
    {env U_v A fam k dat TA TF : Tree} {ρ : List Tree}
    (hU_ext : ∀ T v, U T v → ∃ tg d, T = tExtTy tg d)
    (hgo : ExtGoOk U allowLem N goM) (hE : ExtEnvSat U allowLem ρ N env)
    (hU : Den ρ U_v (tExtTy tag dat)) (hA : Den ρ A TA) (hF : Den ρ fam TF)
    (h : family_body_m go goM (Tree.fork env (lenT ρ)) U_v A fam k = Tree.leaf) :
    ∀ a B, (CoreElem TA a ∨ U TA a) → EvalsTo TF a B → U (tExtTy tag dat) B := by
  intro a B hdom hFB
  unfold family_body_m at h
  simp only [pair_fst_m,pair_snd_m,triT] at h
  rcases selT_cases h with ⟨hk,call⟩ | ⟨_,call⟩
  · obtain ⟨TB,rfl,hTB⟩ := v_k_shaped_sound hk hF
    rw [evalsTo_det hFB (evals_K TB a)]
    exact extElem_extTy_inv ((hgo ρ env _ k call).call hE hU hTB)
  · have next := ext_assume_sound hU_ext hE hA hdom
    rw [← lenT_snoc ρ a] at call
    have ex := ext_app ρ [a]
    obtain ⟨D,ed,ok⟩ := (hgo (ρ ++ [a]) _ _ k call).result next
      (den_ext ex hU) (den_ext ex hF) (.sym (symAt_len ρ a []))
    rw [evalsTo_det hFB ed]
    exact extElem_extTy_inv ok

theorem ext_abs_var_sound {U allowLem N} {env tv vv T t : Tree} {ρ : List Tree}
    (hE : ExtEnvSat U allowLem ρ N env) (hDT : Den ρ tv T) (hDt : Den ρ vv t)
    (h : ext_abs_var_m (Tree.fork env (lenT ρ)) tv vv = Tree.leaf) :
    ExtElem U allowLem N T t := by
  unfold ext_abs_var_m at h; simp only [pair_fst_m, pair_snd_m, triT] at h
  obtain ⟨hx,h⟩ := and_inv h
  obtain ⟨hy,h⟩ := and_inv h
  obtain ⟨_,has⟩ := and_inv h
  obtain ⟨x,rfl⟩ := v_is_sym_inv hx
  obtain ⟨y,rfl⟩ := v_is_sym_inv hy
  obtain ⟨tu,tx,htu,htx,hb⟩ := hE.ext_abs y x has
  rw [den_det hDT (.sym htx),den_det hDt (.sym htu)]
  exact .base _ _ hb

/-- Closure contract for `ext_closure_m` on a specific extension universe `TU = tExtTy tag dat`. -/
structure UnivClosed (U : Tree → Tree → Prop) (TU : Tree) : Prop where
  pred  : ∀ P, SmallType P → U TU P
  eq    : ∀ a b, U TU (tEq a b)
  sigma : ∀ A F, U TU A → (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U TU B) → U TU (tSigma A F)
  pi    : ∀ A F, U TU A → (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U TU B) → U TU (tPi A F)
  w     : ∀ A F, U TU A → (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U TU B) → U TU (tW A F)

private theorem ext_pred_sound {ρ env vv t pf} (he : ∀ n, EnvSat ρ n env) (hd : Den ρ vv t)
    (h : eff_engine_m t_H_FULL H_FULL_c1 H_FULL_m pf
      (.fork (.fork env (lenT ρ)) (.fork (goal_call_m (.stem t_Type_0) vv) pf)) = .leaf) : SmallType t := by
  have test := eff_engine_sound t_H_FULL H_FULL_c1 _ H_FULL_m_sound pf (proofSize pf) (Nat.le_refl _)
    ρ env (goal_call_m (.stem t_Type_0) vv) pf h (he _)
  exact BLo_univ_inv (lvl := 0) (goal_call_sound test (.conc _) hd)

private theorem closure_sound {U L N tag go goM env tv vv sub k dat t impred ρ}
    (only : ∀ T v, U T v → ∃ tg d, T = tExtTy tg d)
    (pred : ∀ P, SmallType P → U (tExtTy tag dat) P)
    (sigma : ∀ A F, U (tExtTy tag dat) A →
      (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U (tExtTy tag dat) B) → U (tExtTy tag dat) (tSigma A F))
    (forallIP : impred = tTrue → ∀ A F,
      (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U (tExtTy tag dat) B) → U (tExtTy tag dat) (tPi A F))
    (usual : impred ≠ tTrue → UnivClosed U (tExtTy tag dat))
    (ok : ExtGoOk U L N goM) (he : ExtEnvSat U L ρ N env) (ht : Den ρ tv (tExtTy tag dat)) (hv : Den ρ vv t)
    (h : ext_closure_m go goM (.fork env (lenT ρ)) tv vv sub k impred = .leaf) : U (tExtTy tag dat) t := by
  unfold ext_closure_m at h
  rcases selT_cases h with ⟨_,hp⟩ | ⟨_,h⟩
  · generalize selT (is_leaf_m k) _ k = pf at hp
    refine pred t (ext_pred_sound (pf := pf) he.allCore hv ?_)
    cases pf <;> exact hp
  rcases selT_cases h with ⟨_,var⟩ | ⟨_,h⟩
  · obtain ⟨sym,has⟩ := and_inv var
    obtain ⟨y,rfl⟩ := v_is_sym_inv sym
    obtain ⟨u,T,hu,hT,mem⟩ := he.ext_univ y tv has
    rw [den_det hv (.sym hu),← den_det hT ht]
    exact mem
  have family : ∀ {va vf A F}, Den ρ va A → Den ρ vf F →
      selT (is_fork_m k) (selT (goM (.fork (.fork env (lenT ρ)) (.fork (goal_call_m tv va) (pair_fst_m k))))
        (family_body_m go goM (.fork env (lenT ρ)) tv va vf (pair_snd_m k)) tFalse) tFalse = .leaf →
      U (tExtTy tag dat) A ∧ (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U (tExtTy tag dat) B) := by
    intro va vf A F ha hf both
    obtain ⟨left,right⟩ := and_inv (and_inv both).2
    exact ⟨extElem_extTy_inv ((ok ρ env _ _ left).call he ht ha),family_body_sound only ok he ht ha hf right⟩
  rcases selT_cases h with ⟨_,sig⟩ | ⟨_,h⟩
  · obtain ⟨_,tests⟩ := and_inv sig
    obtain ⟨wa,tests⟩ := and_inv tests
    obtain ⟨wf,tests⟩ := and_inv tests
    obtain ⟨run,both⟩ := and_inv tests
    obtain ⟨A,ha⟩ := v_wf_den (ρ := ρ) wa
    obtain ⟨F,hf⟩ := v_wf_den (ρ := ρ) wf
    rw [ctor_sound hv ha hf (Sigma_l1 A) (Sigma_l2 A F) (tree_eq_inv _ _ run)]
    exact (family ha hf both).elim (sigma A F)
  rcases selT_cases h with ⟨imp,pi⟩ | ⟨_,h⟩
  · obtain ⟨hit,body⟩ := and_inv pi
    obtain ⟨p,e⟩ := is_stem_inv hit
    obtain ⟨va,vf,A,F,rfl,rfl,ha,hf⟩ := core_family_sound (tag := .leaf) Pi_l1 Pi_l2 e hv
    rw [e] at body
    exact forallIP (and_inv imp).1 A F (family_body_sound only ok he ht (resolve_env_sound he.core ha) hf (and_inv body).2)
  obtain ⟨test,h⟩ := and_inv h
  have cl := usual (not_inv (and_inv test).1)
  obtain ⟨hit,both⟩ := and_inv h
  obtain ⟨p,e⟩ := is_stem_inv hit
  rw [e] at both
  by_cases fn : tree_eq_m sub (.fork .leaf (.fork .leaf N2)) = .leaf
  · rw [selT_pos fn] at e
    obtain ⟨va,vf,A,F,rfl,rfl,ha,hf⟩ := core_family_sound (tag := .leaf) Pi_l1 Pi_l2 e hv
    exact (family ha hf both).elim (cl.pi A F)
  · rw [selT_neg fn] at e
    obtain ⟨va,vf,A,F,rfl,rfl,ha,hf⟩ := core_family_sound (tag := N2) W_l1 W_l2 e hv
    exact (family ha hf both).elim (cl.w A F)

private theorem ext_univ_closure_sound {U L N tag go goM env tv vv sub k dat t ρ}
    (only : ∀ T v, U T v → ∃ tg d, T = tExtTy tg d) (cl : UnivClosed U (tExtTy tag dat))
    (ok : ExtGoOk U L N goM) (he : ExtEnvSat U L ρ N env) (ht : Den ρ tv (tExtTy tag dat)) (hv : Den ρ vv t)
    (h : ext_closure_m go goM (.fork env (lenT ρ)) tv vv sub k tFalse = .leaf) : U (tExtTy tag dat) t :=
  closure_sound only cl.pred cl.sigma (by intro h; cases h) (fun _ => cl) ok he ht hv h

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

structure MahloClosed (U : Tree → Tree → Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat
  m_cl     : UnivClosed U tMahlo
  m_lower  : ∀ X, IsLowerPredic X → U tMahlo X
  m_sub    : ∀ A B, U tMahlo A → U tMahlo B → U tMahlo (tSubUniv A B)
  m_sm     : ∀ F, U tMahlo (tSubMahlo F)
  sm_cl    : ∀ F, UnivClosed U (tSubMahlo F)
  sm_lower : ∀ F X, IsLowerPredic X → U (tSubMahlo F) X
  sm_refl  : ∀ F X Y, U (tSubMahlo F) X → EvalsTo F X Y → U (tSubMahlo F) Y


structure Pi3Closed (U : Tree → Tree → Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat
  p_cl     : UnivClosed U tPi3Univ
  p_lower  : ∀ X, IsUptoMahlo X → U tPi3Univ X
  p_sub    : ∀ A B, U tPi3Univ A → U tPi3Univ B → U tPi3Univ (tSubUniv A B)
  p_sm     : ∀ F, U tPi3Univ (tSubMahlo F)


structure ImpredClosed (U : Tree → Tree → Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat
  ip_pred  : ∀ P, SmallType P → U tIProp P
  ip_eq    : ∀ a b, U tIProp (tEq a b)
  ip_sigma : ∀ A F, U tIProp A → (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U tIProp B) → U tIProp (tSigma A F)
  ip_pi    : ∀ A F, (∀ a B, (CoreElem A a ∨ U A a) → EvalsTo F a B → U tIProp B) → U tIProp (tPi A F)


structure ClassicalClosed (U : Tree → Tree → Prop) (allowLem : Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat
  s_cl     : ∀ j, UnivClosed U (tSetUniv j)
  s_lower  : ∀ j X, IsUptoIProp X → U (tSetUniv j) X
  s_cumul  : ∀ i j, i < j → U (tSetUniv j) (tSetUniv i)
  lem_ok   : allowLem
  ip_sound : ∀ P, U tIProp P → IPropSem P


structure TGClosed (U : Tree → Tree → Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat
  g_cl     : ∀ X, UnivClosed U (tGrothUniv X)
  g_seed   : ∀ X, (IsUptoSet X ∨ ∃ Y, X = tGrothUniv Y) → U (tGrothUniv X) X
  g_lower  : ∀ X v, IsUptoSet v → U (tGrothUniv X) v
  g_cumul  : ∀ Y v, U (tGrothUniv Y) v → U (tGrothUniv (tGrothUniv Y)) v


structure LCUnivClosed (U : Tree → Tree → Prop) (tag : Nat) (Lower : Tree → Prop) : Prop where
  ext_only : ∀ T v, U T v → ∃ tg d, T = tExtTy tg d
  u_cl     : UnivClosed U (tExtTy tag Tree.leaf)
  u_lower  : ∀ X, Lower X → U (tExtTy tag Tree.leaf) X
  u_groth  : ∀ X, U (tExtTy tag Tree.leaf) X → U (tExtTy tag Tree.leaf) (tGrothUniv X)

private def RuleSound (U : Tree → Tree → Prop) (L : Prop) (i : Nat) :=
  ∀ {N go goM ρ env tv vv T t sub arg k steps}, ExtGoOk U L N goM → ExtEnvSat U L ρ N env →
    Den ρ tv T → Den ρ vv t →
    tier_rule_m (natToTree i) go goM (.fork env (lenT ρ)) tv vv sub arg k steps = Tree.leaf →
    ExtElem U L N T t

private def ValidTiers (U : Tree → Tree → Prop) (L : Prop) (n : Nat) :=
  ∀ i, i < n → RuleSound U L i

private theorem valid_none {U L} : ValidTiers U L 0 := fun i h => False.elim (Nat.not_lt_zero i h)

private theorem add_tier {U L n} (rule : RuleSound U L n) (prev : ValidTiers U L n) :
    ValidTiers U L (n + 1) := by
  intro i hi
  rcases Nat.lt_or_eq_of_le (Nat.le_of_lt_succ hi) with lt | rfl
  · exact prev i lt
  · exact rule

private theorem le_tree {i j : Nat} : nat_le_m (natToTree i) (natToTree j) = Tree.leaf ↔ i ≤ j := by
  induction i generalizing j with
  | zero => exact ⟨fun _ => Nat.zero_le _, fun _ => rfl⟩
  | succ i ih =>
    cases j with
    | zero => exact ⟨fun h => Tree.noConfusion h, fun h => False.elim (Nat.not_succ_le_zero _ h)⟩
    | succ j => exact (ih (j := j)).trans Nat.succ_le_succ_iff.symm

private theorem dispatch_tier_sound {U L n} (tiers : ValidTiers U L (n + 1)) :
    ExtSoundHandler U L (dispatch_tier_m (natToTree n)) := by
  intro N go goM ρ env goal op k bound hgo h
  unfold dispatch_tier_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h⟩ | ⟨_, h⟩
  · obtain ⟨hn, h⟩ := and_inv h
    obtain ⟨i, hi⟩ := Nat_inv hn
    rw [hi] at h
    obtain ⟨hle, h⟩ := and_inv h
    obtain ⟨_,h⟩ := and_inv h
    obtain ⟨_,h⟩ := and_inv h
    obtain ⟨some,h⟩ := and_inv h
    obtain ⟨p,eq⟩ := is_stem_inv some
    intro mt mv he _ pre
    obtain ⟨tv,vv,T,x,rfl,rt,ht,rv,hv⟩ := call_at_sound he.core pre eq
    rw [eq] at h
    exact ⟨_,_,rt,rv,tiers i (Nat.lt_succ_of_le (le_tree.mp hle)) hgo he ht hv h⟩
  rcases or_inv h with h | h
  · rcases selT_cases h with ⟨_,pure⟩ | ⟨_,h⟩
    · exact ext_struct hgo pure
    rcases selT_cases h with ⟨_,memo⟩ | ⟨_,bad⟩
    · exact ext_memo hgo memo
    · cases bad
  intro mt mv he core _
  have sound := eff_engine_sound _ _ _ H_FULL_m_sound _ N bound
    ρ env (.fork .leaf goal) (Tree.fork (Tree.fork .leaf op) k) h he.core
  obtain ⟨T,t,rt,rv,lo⟩ := core N sound
  exact ⟨_,_,rt,rv,.base T t (.inl lo)⟩

-- Select only on a fixed rank. Leave the symbolic recognizers opaque.
private theorem rank_yes {c x y : Tree} (h : selT c x y = .leaf) (test : c = .leaf) : x = .leaf := by
  rw [test] at h
  exact h

private theorem rank_no {c x y : Tree} (h : selT c x y = .leaf) (test : c = .stem .leaf) : y = .leaf := by
  rw [test] at h
  exact h

private theorem view_tag {ρ env tv T tag} (hd : Den ρ tv T)
    (code : pair_fst_m (pair_fst_m (ext_decode_m (.fork env (lenT ρ)) tv)) = natToTree (extCode tag)) :
    ∃ d, Den ρ (pair_snd_m (pair_fst_m (ext_decode_m (.fork env (lenT ρ)) tv))) d ∧ T = tExtTy tag d := by
  have shape : ext_decode_m (.fork env (lenT ρ)) tv = .leaf ∨
      ∃ p, ext_decode_m (.fork env (lenT ρ)) tv = .stem p := by
    unfold ext_decode_m
    let P : Tree → Prop := fun v => v = .leaf ∨ ∃ p, v = .stem p
    refine selT_ind (P := P) (fun _ => ?_) (fun _ => .inl rfl)
    refine selT_ind (P := P) (fun _ => .inr ⟨_,rfl⟩) (fun _ => ?_)
    exact selT_ind (P := P) (fun _ => .inr ⟨_,rfl⟩) (fun _ => .inl rfl)
  rcases shape with e | ⟨p,e⟩
  · rw [e] at code
    exact False.elim (extCode_pos tag code.symm)
  · rw [e] at code ⊢
    exact decode_tag e code hd

private theorem rank_code {view r} (h : ext_rank_m view = .stem r) : pair_fst_m (pair_fst_m view) = r := by
  unfold ext_rank_m at h
  rcases selT_cases h with ⟨_,h⟩ | ⟨_,bad⟩
  · rcases selT_cases h with ⟨_,h⟩ | ⟨_,h⟩ <;>
      rcases selT_cases h with ⟨_,e⟩ | ⟨_,bad⟩ <;> first | exact Tree.stem.inj e | cases bad
  · cases bad

private def MemberSound (U : Tree → Tree → Prop) (L : Prop) (i : Nat) :=
  ∀ {N go goM ρ env tv vv T t sub k}, ExtGoOk U L N goM → ExtEnvSat U L ρ N env →
    Den ρ tv T → Den ρ vv t →
    ext_rank_m (ext_decode_m (.fork env (lenT ρ)) tv) = .stem (natToTree (i+1)) →
    univ_member_m (natToTree i) go goM (.fork env (lenT ρ)) tv vv sub k
      (pair_snd_m (pair_fst_m (ext_decode_m (.fork env (lenT ρ)) tv))) = .leaf → U T t

private theorem subuniv_sound {U L N tag goM env tv vv k dat t ρ}
    (ok : ExtGoOk U L N goM) (he : ExtEnvSat U L ρ N env)
    (ht : Den ρ tv (tExtTy tag dat)) (hv : Den ρ vv t)
    (h : let hit := ext_ty_dat_m (.fork env (lenT ρ)) (natToTree 11) vv
         let ab := pair_fst_m hit
         let call := fun a p => goM (.fork (.fork env (lenT ρ)) (.fork (goal_call_m tv a) p))
         selT (is_stem_m hit) (selT (v_is_fork_m ab) (selT (is_fork_m k)
           (selT (call (v_left_m ab) (pair_fst_m k)) (call (v_right_m ab) (pair_snd_m k)) tFalse) tFalse) tFalse) tFalse = .leaf) :
    ∃ A B, t = tSubUniv A B ∧ U (tExtTy tag dat) A ∧ U (tExtTy tag dat) B := by
  obtain ⟨hit,h⟩ := and_inv h
  obtain ⟨ab,e⟩ := is_stem_inv hit
  obtain ⟨_,hd,rfl⟩ := ext_ty_dat_sound (tag := 0) e hv
  rw [e] at h
  obtain ⟨fork,h⟩ := and_inv h
  obtain ⟨A,B,rfl,ha,hb⟩ := v_is_fork_sound fork hd
  obtain ⟨l,r⟩ := and_inv (and_inv h).2
  exact ⟨A,B,rfl,extElem_extTy_inv ((ok ρ env _ _ l).call he ht ha),
    extElem_extTy_inv ((ok ρ env _ _ r).call he ht hb)⟩

private theorem rule_sound {U L i} (sup : i = 0 → SuperClosed U) (mahlo : i = 1 → MahloClosed U)
    (classical : i = 4 → ClassicalClosed U L) (member : MemberSound U L i) : RuleSound U L i := by
  intro N go goM ρ env tv vv T t sub arg k steps hgo hE hDT hDt h
  unfold tier_rule_m at h
  rcases selT_cases h with ⟨_,var⟩ | ⟨_,h⟩
  · exact ext_abs_var_sound hE hDT hDt var
  rcases selT_cases h with ⟨introRule,pi⟩ | ⟨_,h⟩
  · obtain ⟨hit,body⟩ := and_inv pi
    obtain ⟨p,e⟩ := is_stem_inv hit
    obtain ⟨va,vf,TA,TF,rfl,rfl,hda,hdf⟩ := core_family_sound (tag := .leaf) Pi_l1 Pi_l2 e hDT
    rw [e] at body
    have fst : ∀ a b, pair_fst_m (.fork a b) = a := fun _ _ => rfl
    have snd : ∀ a b, pair_snd_m (.fork a b) = b := fun _ _ => rfl
    have unbox : ∀ x, pair_fst_m (.stem x) = x := fun _ => rfl
    simp only [fst,snd,unbox] at body
    rcases selT_cases body with ⟨lem,h6⟩ | ⟨_,introPf⟩
    · have hC : ClassicalClosed U L := by
        rcases or_inv introRule with a | b
        · cases tree_eq_inv _ _ a
          cases lem
        exact classical (natToTree_inj (tree_eq_inv _ _ (and_inv b).1))
      obtain ⟨hk, h7⟩ := and_inv h6
      obtain ⟨TP, hTf, hDP⟩ := v_k_shaped_sound hk hdf; subst hTf
      obtain ⟨heq1, h8⟩ := and_inv h7
      obtain ⟨heq2, hgoP⟩ := and_inv h8
      have e1 := tree_eq_inv _ _ heq1
      have foldFn := Eq.refl (construct_ty_m t_Fn (v_right_m vf) (.stem (.fork .leaf (.stem .leaf))))
      conv at foldFn => lhs; unfold construct_ty_m run_ctor_m
      simp only [foldFn] at e1
      have mkFn : ∀ {a b ta tb}, Den ρ a ta → Den ρ b tb → Den ρ (construct_ty_m t_Fn a b) (tFn ta tb) := by
        intro a b ta tb ha hb
        rw [buildFn, ← buildPi]
        exact den_Pi ha (den_v_fork (.conc .leaf) hb)
      have hDexp : Den ρ (construct_ty_m t_Fn (construct_ty_m t_Fn (v_right_m vf) (Tree.stem tEmpty)) (Tree.stem tEmpty))
          (tFn (tFn TP tEmpty) tEmpty) :=
        mkFn (mkFn hDP (Den.conc tEmpty)) (Den.conc tEmpty)
      have eDom : TA = tFn (tFn TP tEmpty) tEmpty := (check_eq_sound hE.core hda hDexp).1 e1
      subst eDom
      have e2 := tree_eq_inv _ _ heq2
      have eWit : t = tLemWitness := (check_eq_sound hE.core hDt (Den.conc tLemWitness)).1 e2
      subst eWit
      have helP := (hgo ρ env _ k hgoP).call hE (.conc tIProp) hDP
      exact .base _ _ (.inr (.inr ⟨hC.lem_ok,TP,hC.ip_sound TP (extElem_extTy_inv helP),rfl,rfl⟩))
    have hdar : Den ρ (resolve_head_m (pair_fst_m (pair_snd_m env)) va) TA :=
      resolve_env_sound hE.core hda
    rcases selT_cases introPf with ⟨huok, hgo1⟩ | ⟨_, h2⟩
    · have hstep : ∀ a, U TA a → ∃ B y, EvalsTo TF a B ∧ EvalsTo t a y ∧ ExtElem U L N B y := fun a ha => by
        have hE1 := extEnvSat_cons_univ (extEnvSat_ext (ext_app ρ [a]) hE)
          (symAt_len ρ a []) (den_ext (ext_app ρ [a]) hdar) ha
        rw [← lenT_snoc ρ a] at hgo1
        exact (hgo (ρ ++ [a]) _ _ k hgo1).body hE1 (den_ext (ext_app ρ [a]) hdf)
          (den_ext (ext_app ρ [a]) hDt) (.sym (symAt_len ρ a []))
      exact ExtElem.pi_univ TA TF t (rank_ext (rank_sound (tree_eq_inv _ _ huok) hdar) (by intro h; cases h))
        (fun a ha => let ⟨B, _, hB, _, _⟩ := hstep a ha; ⟨B, hB⟩)
        (fun a ha => let ⟨_, y, _, hy, _⟩ := hstep a ha; ⟨y, hy⟩)
        (fun a B y ha hFB hvy => let ⟨B0, y0, hB0, hy0, hel⟩ := hstep a ha
          (evalsTo_det hB0 hFB ▸ evalsTo_det hy0 hvy ▸ hel))
    · rcases selT_cases h2 with ⟨hsym, h3⟩ | ⟨_, hf⟩
      · obtain ⟨x, hx⟩ := v_is_sym_inv hsym
        have hx' : resolve_head_m (pair_fst_m (pair_snd_m env)) va = Tree.fork N2 x := hx
        rw [hx'] at hdar
        rw [hx] at h3; simp only [pair_fst_m, pair_snd_m, triT] at h3
        rcases selT_cases h3 with ⟨_, hgo2⟩ | ⟨_, hf⟩
        · have hstep : ∀ a, BaseElem U L N TA a → ∃ B y, EvalsTo TF a B ∧ EvalsTo t a y ∧ ExtElem U L N B y := fun a ha => by
            have hE1 := extEnvSat_cons_abs (extEnvSat_ext (ext_app ρ [a]) hE)
              (symAt_len ρ a []) (symAt_ext (ext_app ρ [a]) (den_sym_inv hdar)) ha
            rw [← lenT_snoc ρ a] at hgo2
            exact (hgo (ρ ++ [a]) _ _ k hgo2).body hE1 (den_ext (ext_app ρ [a]) hdf)
              (den_ext (ext_app ρ [a]) hDt) (.sym (symAt_len ρ a []))
          exact ExtElem.pi_abs TA TF t
            (fun a ha => let ⟨B, _, hB, _, _⟩ := hstep a ha; ⟨B, hB⟩)
            (fun a ha => let ⟨_, y, _, hy, _⟩ := hstep a ha; ⟨y, hy⟩)
            (fun a B y ha hFB hvy => let ⟨B0, y0, hB0, hy0, hel⟩ := hstep a ha
              (evalsTo_det hB0 hFB ▸ evalsTo_det hy0 hvy ▸ hel))
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
  obtain ⟨_,h⟩ := and_inv h
  rcases selT_cases h with ⟨rank,check⟩ | ⟨_,h⟩
  · exact .base _ _ (.inr (.inl (member hgo hE hDT hDt (tree_eq_inv _ _ rank) check)))
  rcases selT_cases h with ⟨test,h⟩ | ⟨_,h⟩
  · obtain ⟨tier,test⟩ := and_inv test
    have hS := sup (natToTree_inj (tree_eq_inv _ _ tier))
    obtain ⟨code,fork⟩ := and_inv test
    obtain ⟨_,hd,rfl⟩ := view_tag (tag := 0) hDT (tree_eq_inv _ _ code)
    obtain ⟨A,B,rfl,ha,hb⟩ := v_is_fork_sound fork hd
    refine .base _ _ (.inr (.inl ?_))
    rcases selT_cases h with ⟨_,seed⟩ | ⟨_,cl⟩
    · rcases or_inv seed with l | r
      · rw [(check_eq_sound hE.core hDt ha).1 (tree_eq_inv _ _ l)]
        exact hS.sub_l A B
      · rw [(check_eq_sound hE.core hDt hb).1 (tree_eq_inv _ _ r)]
        exact hS.sub_r A B
    exact ext_univ_closure_sound hS.ext_only (hS.sub_cl A B) hgo hE hDT hDt cl
  obtain ⟨test,h⟩ := and_inv h
  obtain ⟨tier,code⟩ := and_inv test
  have eq : i = 1 := natToTree_inj (tree_eq_inv _ _ tier)
  subst i
  have hM := mahlo rfl
  obtain ⟨F,hF,rfl⟩ := view_tag (tag := 2) hDT (tree_eq_inv _ _ code)
  refine .base _ _ (.inr (.inl ?_))
  rcases selT_cases h with ⟨_,low⟩ | ⟨_,h⟩
  · exact hM.sm_lower F t (below_1 (lower_sound hE.core low hDt))
  rcases selT_cases h with ⟨_,h⟩ | ⟨_,cl⟩
  · obtain ⟨hit,h⟩ := and_inv h
    obtain ⟨fx,ev⟩ := is_stem_inv hit
    obtain ⟨Y,ef,hy⟩ := eval_mach_sim hE.core (sim_den (.run hF (.conc (pair_snd_m arg)) .nil)) ev
    rw [ev] at h
    obtain ⟨same,call⟩ := and_inv h
    rw [(check_eq_sound hE.core hDt hy).1 (tree_eq_inv _ _ same)]
    exact hM.sm_refl F _ Y (extElem_extTy_inv ((hgo ρ env _ k call).call hE hDT (.conc _))) ef
  exact ext_univ_closure_sound hM.ext_only (hM.sm_cl F) hgo hE hDT hDt cl


private theorem step_super_sound {U L} (hS : SuperClosed U) : RuleSound U L 0 := by
  refine rule_sound (fun _ => hS) (by intro h; cases h) (by intro h; cases h) ?_
  intro N go goM ρ env tv vv T t sub k ok he ht hv rank h
  have eq : T = tSuperUniv := by have h := rank_sound rank ht; cases h; rfl
  subst T
  rw [univ_member_m] at h
  rcases selT_cases (rank_no h rfl) with ⟨_,core⟩ | ⟨_,h⟩
  · have r := rank_sound (tree_eq_inv _ _ core) hv
    cases r with | core k => exact hS.sup_univ k
  rcases selT_cases (rank_no (rank_no h rfl) rfl) with ⟨_,pair⟩ | ⟨_,cl⟩
  · obtain ⟨A,B,rfl,ha,hb⟩ := subuniv_sound ok he ht hv pair
    exact hS.sup_sub A B ha hb
  exact ext_univ_closure_sound hS.ext_only hS.sup_cl ok he ht hv
    (rank_no (rank_no (rank_no (rank_no cl rfl) rfl) rfl) rfl)

private theorem step_mahlo_sound {U L} (cl : MahloClosed U) : RuleSound U L 1 := by
  refine rule_sound (by intro h; cases h) (fun _ => cl) (by intro h; cases h) ?_
  intro N go goM ρ env tv vv T t sub k ok he ht hv rank h
  have eq : T = tMahlo := by have h := rank_sound rank ht; cases h; rfl
  subst T
  rw [univ_member_m] at h
  rcases selT_cases (rank_no (rank_no (rank_no h rfl) rfl) rfl) with ⟨_,low⟩ | ⟨_,h⟩
  · exact cl.m_lower t (below_1 (lower_sound he.core low hv))
  rcases selT_cases h with ⟨_,pair⟩ | ⟨_,h⟩
  · obtain ⟨A,B,rfl,ha,hb⟩ := subuniv_sound ok he ht hv pair
    exact cl.m_sub A B ha hb
  rcases selT_cases h with ⟨_,sm⟩ | ⟨_,h⟩
  · obtain ⟨fv,e⟩ := is_stem_inv (and_inv sm).1
    obtain ⟨F,_,rfl⟩ := ext_ty_dat_sound (tag := 2) e hv
    exact cl.m_sm F
  exact ext_univ_closure_sound cl.ext_only cl.m_cl ok he ht hv (rank_no (rank_no (rank_no h rfl) rfl) rfl)

private theorem step_pi3_sound {U L} (cl : Pi3Closed U) : RuleSound U L 2 := by
  refine rule_sound (by intro h; cases h) (by intro h; cases h) (by intro h; cases h) ?_
  intro N go goM ρ env tv vv T t sub k ok he ht hv rank h
  have eq : T = tPi3Univ := by have h := rank_sound rank ht; cases h; rfl
  subst T
  rw [univ_member_m] at h
  rcases selT_cases (rank_no (rank_no (rank_no h rfl) rfl) rfl) with ⟨_,low⟩ | ⟨_,h⟩
  · exact cl.p_lower t (below_2 (lower_sound he.core low hv))
  rcases selT_cases h with ⟨_,pair⟩ | ⟨_,h⟩
  · obtain ⟨A,B,rfl,ha,hb⟩ := subuniv_sound ok he ht hv pair
    exact cl.p_sub A B ha hb
  rcases selT_cases h with ⟨_,sm⟩ | ⟨_,h⟩
  · obtain ⟨fv,e⟩ := is_stem_inv (and_inv sm).1
    obtain ⟨F,_,rfl⟩ := ext_ty_dat_sound (tag := 2) e hv
    exact cl.p_sm F
  exact ext_univ_closure_sound cl.ext_only cl.p_cl ok he ht hv (rank_no (rank_no (rank_no h rfl) rfl) rfl)

private theorem step_impred_sound {U L} (cl : ImpredClosed U) : RuleSound U L 3 := by
  refine rule_sound (by intro h; cases h) (by intro h; cases h) (by intro h; cases h) ?_
  intro N go goM ρ env tv vv T t sub k ok he ht hv rank h
  have eq : T = tIProp := by have h := rank_sound rank ht; cases h; rfl
  subst T
  rw [univ_member_m] at h
  exact closure_sound cl.ext_only cl.ip_pred cl.ip_sigma (fun _ => cl.ip_pi)
    (fun ne => False.elim (ne rfl)) ok he ht hv (rank_yes h rfl)

private theorem both_inv_stem {c a v} (h : selT c a .leaf = .stem v) : c = .leaf ∧ a = .stem v := by
  rcases selT_cases h with h | ⟨_,bad⟩
  · exact h
  · cases bad

private theorem rank_yes_stem {c x y r} (h : selT c x y = .stem r) (test : c = .leaf) : x = .stem r := by
  rw [selT_pos test] at h
  exact h

private theorem step_classical_sound {U L} (cl : ClassicalClosed U L) : RuleSound U L 4 := by
  refine rule_sound (by intro h; cases h) (by intro h; cases h) (fun _ => cl) ?_
  intro N go goM ρ env tv vv T t sub k ok he ht hv rank h
  obtain ⟨level,hd,rfl⟩ := view_tag (tag := 6) ht (rank_code rank)
  have valid := rank
  unfold ext_rank_m at valid
  obtain ⟨_,valid⟩ := both_inv_stem valid
  have code := rank_code rank
  rw [code] at valid
  have valid := rank_yes_stem valid rfl
  obtain ⟨box,nat⟩ := and_inv (both_inv_stem valid).1
  obtain ⟨d,ed⟩ := is_stem_inv box
  obtain ⟨j,ej⟩ := Nat_inv nat
  rw [ed] at hd
  rw [ed] at h
  rw [ed] at ej
  change d = natToTree j at ej
  subst d
  cases den_conc_inv hd
  rw [univ_member_m] at h
  rcases selT_cases (rank_no (rank_no (rank_no h rfl) rfl) rfl) with ⟨_,low⟩ | ⟨_,h⟩
  · exact cl.s_lower j t (below_4 (lower_sound he.core low hv))
  rcases selT_cases (rank_no (rank_no h rfl) rfl) with ⟨_,cum⟩ | ⟨_,h⟩
  · obtain ⟨hit,cum⟩ := and_inv cum
    obtain ⟨v,e⟩ := is_stem_inv hit
    obtain ⟨_,hd,rfl⟩ := ext_ty_dat_sound (tag := 6) e hv
    rw [e] at cum
    obtain ⟨box,cum⟩ := and_inv cum
    obtain ⟨v',ev⟩ := is_stem_inv box
    change v = _ at ev
    subst v
    obtain ⟨nat,lt⟩ := and_inv cum
    obtain ⟨i,ei⟩ := Nat_inv nat
    change v' = _ at ei
    subst v'
    cases den_conc_inv hd
    exact cl.s_cumul i j (nat_lt_sound lt)
  exact ext_univ_closure_sound cl.ext_only (cl.s_cl j) ok he ht hv (rank_no (rank_no h rfl) rfl)

private theorem groth_sound {ρ env tv T} (ht : Den ρ tv T)
    (h : is_stem_m (ext_ty_dat_m (.fork env (lenT ρ)) (natToTree 6) tv) = .leaf) :
    ∃ X, T = tGrothUniv X := by
  obtain ⟨_,e⟩ := is_stem_inv h
  obtain ⟨X,_,eq⟩ := ext_ty_dat_sound (tag := 7) e ht
  exact ⟨X,eq⟩

private theorem step_tg_sound {U L} (cl : TGClosed U) : RuleSound U L 5 := by
  refine rule_sound (by intro h; cases h) (by intro h; cases h) (by intro h; cases h) ?_
  intro N go goM ρ env tv vv T t sub k ok he ht hv rank h
  obtain ⟨X,hX,rfl⟩ := view_tag (tag := 7) ht (rank_code rank)
  rw [univ_member_m] at h
  rcases selT_cases (rank_no (rank_no h rfl) rfl) with ⟨_,seed⟩ | ⟨_,h⟩
  · obtain ⟨same,choices⟩ := and_inv seed
    rw [(check_eq_sound he.core hv hX).1 (tree_eq_inv _ _ same)]
    apply cl.g_seed
    rcases or_inv choices with low | g
    · exact .inl (below_5 (lower_sound he.core low hX))
    · exact .inr (groth_sound hX g)
  rcases selT_cases h with ⟨_,low⟩ | ⟨_,h⟩
  · exact cl.g_lower X t (below_5 (lower_sound he.core low hv))
  rcases selT_cases (rank_no (rank_no (rank_no h rfl) rfl) rfl) with ⟨_,cum⟩ | ⟨_,h⟩
  · obtain ⟨g,call⟩ := and_inv cum
    obtain ⟨Y,rfl⟩ := groth_sound hX g
    exact cl.g_cumul Y t (extElem_extTy_inv ((ok ρ env _ k call).call he hX hv))
  exact ext_univ_closure_sound cl.ext_only (cl.g_cl X) ok he ht hv (rank_no h rfl)

private theorem step_upper_sound {U L i} {Lower : Tree → Prop}
    (below : ∀ {T}, Below i T → Lower T) (cl : LCUnivClosed U (i+2) Lower)
    (high : 6 ≤ i) (unit : ∀ {T}, Ranked (natToTree (i+1)) T → T = tExtTy (i+2) .leaf) :
    RuleSound U L i := by
  obtain ⟨j,rfl⟩ : ∃ j, i = j + 6 := ⟨i - 6, (Nat.sub_add_cancel high).symm⟩
  refine rule_sound (by intro h; cases h) (by intro h; cases h) (by intro h; cases h) ?_
  intro N go goM ρ env tv vv T t sub k ok he ht hv rank h
  cases unit (rank_sound rank ht)
  rw [univ_member_m] at h
  rcases selT_cases (rank_no (rank_no (rank_no h rfl) rfl) rfl) with ⟨_,low⟩ | ⟨_,h⟩
  · exact cl.u_lower t (below (lower_sound he.core low hv))
  rcases selT_cases (rank_no (rank_no (rank_no (rank_no h rfl) rfl) rfl) rfl) with ⟨_,gr⟩ | ⟨_,h⟩
  · obtain ⟨hit,call⟩ := and_inv gr
    obtain ⟨v,e⟩ := is_stem_inv hit
    obtain ⟨X,hX,rfl⟩ := ext_ty_dat_sound (tag := 7) e hv
    rw [e] at call
    exact cl.u_groth X (extElem_extTy_inv ((ok ρ env _ k call).call he ht hX))
  exact ext_univ_closure_sound cl.ext_only cl.u_cl ok he ht hv h

private theorem step_lc_mahlo_sound {U L} (h : LCUnivClosed U 8 IsUptoSet) : RuleSound U L 6 :=
  step_upper_sound below_6 h (by decide) (by intro T r; cases r; rfl)

private theorem step_meas_sound {U L} (h : LCUnivClosed U 9 IsUptoBigMahlo) : RuleSound U L 7 :=
  step_upper_sound below_7 h (by decide) (by intro T r; cases r; rfl)

private theorem step_woodin_sound {U L} (h : LCUnivClosed U 10 IsUptoMeas) : RuleSound U L 8 :=
  step_upper_sound below_8 h (by decide) (by intro T r; cases r; rfl)

private theorem step_vopenka_sound {U L} (h : LCUnivClosed U 11 IsUptoWoodin) : RuleSound U L 9 :=
  step_upper_sound below_9 h (by decide) (by intro T r; cases r; rfl)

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

theorem H_SUPER_uncond_sound : ValidTiers UncondUniv False 1 :=
  add_tier (step_super_sound uncond_superClosed) valid_none

theorem H_MAHLO_uncond_sound : ValidTiers UncondUniv False 2 :=
  add_tier (step_mahlo_sound uncond_mahloClosed) H_SUPER_uncond_sound

theorem H_PI3_uncond_sound : ValidTiers UncondUniv False 3 :=
  add_tier (step_pi3_sound uncond_pi3Closed) H_MAHLO_uncond_sound

theorem H_IMPRED_uncond_sound : ValidTiers UncondUniv False 4 :=
  add_tier (step_impred_sound uncond_impredClosed) H_PI3_uncond_sound

theorem power_uncond_elem {tier T v pf} (hle : PowerTier.le tier .pImpred)
    (h : PowerChecks tier T v pf) : ExtElem UncondUniv False (proofSize pf) T v := by
  cases tier with
  | pSuper => exact check_eff_ext_m_sound (dispatch_tier_sound H_SUPER_uncond_sound) (check_eff_eval H_SUPER_l1 H_SUPER_l2 h).symm
  | pMahlo => exact check_eff_ext_m_sound (dispatch_tier_sound H_MAHLO_uncond_sound) (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h).symm
  | pPi3 => exact check_eff_ext_m_sound (dispatch_tier_sound H_PI3_uncond_sound) (check_eff_eval H_PI3_l1 H_PI3_l2 h).symm
  | pImpred => exact check_eff_ext_m_sound (dispatch_tier_sound H_IMPRED_uncond_sound) (check_eff_eval H_IMPRED_l1 H_IMPRED_l2 h).symm
  | pClassical => exact False.elim (Nat.not_le_of_gt (by decide) hle)
  | pTG => exact False.elim (Nat.not_le_of_gt (by decide) hle)
  | pLCMahlo => exact False.elim (Nat.not_le_of_gt (by decide) hle)
  | pMeas => exact False.elim (Nat.not_le_of_gt (by decide) hle)
  | pWoodin => exact False.elim (Nat.not_le_of_gt (by decide) hle)
  | pVopenka => exact False.elim (Nat.not_le_of_gt (by decide) hle)

private theorem uncond_inhabits {N T v} (hel : ExtElem UncondUniv False N T v) : ExtUncondInhabits T v := by
  refine ⟨extElem_semInhabits uncondUniv_ext_only hel, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · intro hT; subst hT; exact uncond_super_inv (extElem_extTy_inv hel)
  · intro A B hT; subst hT; exact uncond_subuniv_inv (extElem_extTy_inv hel)
  · intro hT; subst hT; exact uncond_mahlo_inv (extElem_extTy_inv hel)
  · intro F hT; subst hT; exact uncond_submahlo_inv (extElem_extTy_inv hel)
  · intro hT; subst hT; exact uncond_pi3_inv (extElem_extTy_inv hel)
  · intro hT; subst hT; exact uncond_iprop_inv (extElem_extTy_inv hel)

theorem power_uncond_sound : ∀ tier T v pf,
    PowerTier.le tier .pImpred → PowerChecks tier T v pf → ExtUncondInhabits T v := by
  intro tier T v pf hle h
  exact uncond_inhabits (power_uncond_elem hle h)

private theorem no_eff_pure_m {h hc hm T v x} (e : check_eff_m h hc hm T v (tEffPure x) = Tree.leaf) : False := by
  unfold check_eff_m tEffPure at e
  rw [eff_engine_m] at e
  simp only [pair_fst_m, pair_snd_m, triT, tree_eq_refl, t_empty_env, selT] at e
  exact Tree.noConfusion e

private theorem tier_no_eff_pure (tier : PowerTier) (T v x : Tree)
    (h : PowerChecks tier T v (tEffPure x)) : False := by
  cases tier with
  | pSuper => have hm := (check_eff_eval H_SUPER_l1 H_SUPER_l2 h).symm; exact no_eff_pure_m hm
  | pMahlo => have hm := (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h).symm; exact no_eff_pure_m hm
  | pPi3 => have hm := (check_eff_eval H_PI3_l1 H_PI3_l2 h).symm; exact no_eff_pure_m hm
  | pImpred => have hm := (check_eff_eval H_IMPRED_l1 H_IMPRED_l2 h).symm; exact no_eff_pure_m hm
  | pClassical => have hm := (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h).symm; exact no_eff_pure_m hm
  | pTG => have hm := (check_eff_eval H_TG_l1 H_TG_l2 h).symm; exact no_eff_pure_m hm
  | pLCMahlo => have hm := (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h).symm; exact no_eff_pure_m hm
  | pMeas => have hm := (check_eff_eval H_MEAS_l1 H_MEAS_l2 h).symm; exact no_eff_pure_m hm
  | pWoodin => have hm := (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h).symm; exact no_eff_pure_m hm
  | pVopenka => have hm := (check_eff_eval H_VOPENKA_l1 H_VOPENKA_l2 h).symm; exact no_eff_pure_m hm

theorem extUncondProofs : ExtUncondSpec where
  ext_not_pred       := extTy_not_pred
  ext_ne_univ        := extTy_ne_univ
  sound_uncond       := power_uncond_sound
  no_empty_uncond    := fun _ _ _ hle h => extElem_no_empty uncondUniv_ext_only (power_uncond_elem hle h)
  no_unit_to_empty   := fun _ _ _ hle h => extElem_no_unit_to_empty uncondUniv_ext_only (power_uncond_elem hle h)
  no_false_eq        := fun _ _ _ hle h => extElem_no_false_eq uncondUniv_ext_only (power_uncond_elem hle h)
  no_eff_pure_uncond := fun tier T v x _ h => tier_no_eff_pure tier T v x h
  no_self_super      := fun _ _ hle h => superSem_no_self ((power_uncond_sound _ _ _ _ hle h).2.1 rfl)
  no_self_mahlo      := fun _ _ hle h => mahloSem_no_self ((power_uncond_sound _ _ _ _ hle h).2.2.2.1 rfl)
  no_self_pi3        := fun _ _ hle h => pi3Sem_no_self ((power_uncond_sound _ _ _ _ hle h).2.2.2.2.2.1 rfl)
  no_self_iprop      := fun _ _ hle h => ipropSem_no_self ((power_uncond_sound _ _ _ _ hle h).2.2.2.2.2.2 rfl)
  no_super_in_type0  := fun _ _ hle h => by
    have h1 := (power_uncond_sound _ _ _ _ hle h).1 1 _ (tySemEff_univ (Nat.lt_succ_self 0))
    obtain ⟨P, hP⟩ := (effTyUpto_lt (Nat.lt_succ_self 0)).1 h1
    exact extTy_not_tySem 1 Tree.leaf hP

-- ================================================================
-- 8. 10-Tier Monotonicity (`H_FULL ⊆ H_SUPER ⊆ ... ⊆ H_VOPENKA`)
-- ================================================================

private theorem dispatch_mono {i j : Nat} (le : i ≤ j) (g1 g2 : Tree) (m1 m2 : Tree → Tree)
    (hle : GoLe m1 m2) (fr : Tree) :
    dispatch_tier_m (natToTree i) g1 m1 fr = Tree.leaf →
    dispatch_tier_m (natToTree j) g2 m2 fr = Tree.leaf := by
  unfold dispatch_tier_m
  apply branch_mono
  · intro h
    obtain ⟨hn, h⟩ := and_inv h
    obtain ⟨k, hk⟩ := Nat_inv hn
    rw [selT_pos hn, hk]
    rw [hk] at h
    obtain ⟨hl, h⟩ := and_inv h
    rw [selT_pos (le_tree.mpr (Nat.le_trans (le_tree.mp hl) le))]
    revert h
    unfold tier_rule_m univ_member_m ext_closure_m family_body_m
    unfold GoLe at hle
    with_reducible mono_step hle
  · intro h
    rcases or_inv h with hs | hf
    · apply selT_ind (P := fun v => v = .leaf) (fun _ => rfl)
      intro no
      exfalso; apply no
      revert hs
      unfold Ops_struct_step_m Ops_step_hyp_m Ops_split_valid_m Ops_memo_step_m
      mono_step hle
    · exact selT_ind (P := fun x => x = Tree.leaf) (fun _ => rfl) (fun _ => hf)

private theorem H_FULL_m_rejects_stem_op {g : Tree} {f : Tree → Tree} {fr : Tree}
    (hs : is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m fr))) = Tree.leaf)
    (hst : is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m fr)))) = Tree.leaf)
    (h : H_FULL_m g f fr = Tree.leaf) : False := by
  obtain ⟨op1, op2, hop⟩ := is_fork_inv hs
  obtain ⟨tg, htg⟩ := is_stem_inv hst
  unfold H_FULL_m at h
  rw [hop] at htg h; simp only [pair_fst_m, pair_snd_m, triT] at htg h
  rw [htg] at h
  simp only [proj_pure_m, proj_pi_m, proj_univ_m, proj_ind_m, proj_w_m, proj_tree_rec_m, proj_w_rec_m,
    is_fork_m, is_stem_m, pair_fst_m, pair_snd_m, triT, tree_eq_m, selT] at h
  exact Tree.noConfusion h

theorem core_le_super_proved : ∀ T v pf,
    EvalsTo4 KernelTree.t_check_eff KernelTree.t_H_FULL T v pf tTrue →
    PowerChecks .pSuper T v pf := by
  intro T v pf h
  have hm := (check_eff_eval H_FULL_l1 H_FULL_l2 h).symm
  unfold PowerChecks tierHandler
  suffices hsup : check_eff_m t_H_SUPER H_SUPER_c1 H_SUPER_m T v pf = Tree.leaf by
    unfold tTrue; rw [← hsup]; exact check_eff_run H_SUPER_l1 H_SUPER_l2 T v pf
  cases pf with
  | leaf | stem => exact Tree.noConfusion hm
  | fork l r =>
    unfold check_eff_m at hm ⊢
    rw [eff_engine_m] at hm ⊢
    simp only [pair_fst_m, pair_snd_m, triT, t_empty_env, tree_eq_refl, selT] at hm ⊢
    rcases selT_cases hm with ⟨hop, hfull⟩ | ⟨_, hf⟩
    · have hl := (and_inv (show is_eff_op_m (Tree.fork l r) = Tree.leaf from hop)).2
      obtain ⟨hf, hz⟩ := and_inv hl
      obtain ⟨z, op, rfl⟩ := is_fork_inv hf
      have ez : z = Tree.leaf := is_leaf_inv hz
      subst z
      have bad : selT (is_fork_m op) (is_stem_m (pair_fst_m op)) (Tree.stem Tree.leaf) ≠ Tree.leaf := by
        intro hc
        obtain ⟨ha, hb⟩ := and_inv hc
        exact H_FULL_m_rejects_stem_op
          (fr := Tree.fork (Tree.fork t_empty_env Tree.leaf)
              (Tree.fork (goal_call_m (.stem T) (.stem v))
                (Tree.fork op r))) ha hb hfull
      rw [hop]
      change H_SUPER_m _ _ _ = Tree.leaf
      unfold H_SUPER_m
      simp only [pair_fst_m, pair_snd_m, triT, t_empty_env, tree_eq_refl,
        is_eff_op_m, is_fork_m, is_leaf_m, selT]
      refine selT_ind (P := fun x => x = Tree.leaf) (fun h => False.elim (bad h)) (fun _ => ?_)
      exact selT_ind (P := fun x => x = Tree.leaf) (fun _ => rfl) (fun _ => hfull)
    · exact Tree.noConfusion hf

private theorem tier_handler_eq (t : PowerTier) :
    tierHandler t = dispatch_tier_c1 (natToTree (tierRank t)) := by cases t <;> rfl

theorem power_monotone : ∀ t1 t2 T v pf,
    PowerTier.le t1 t2 → PowerChecks t1 T v pf → PowerChecks t2 T v pf := by
  intro t1 t2 T v pf hle h
  unfold PowerChecks at h ⊢
  rw [tier_handler_eq] at h ⊢
  have hm := (check_eff_eval (dispatch_tier_l2 _) (dispatch_tier_l3 _) h).symm
  have hn := eff_engine_mono _ (dispatch_tier_c1 (natToTree (tierRank t2))) _
    (dispatch_tier_c2 (natToTree (tierRank t2))) _ _ (dispatch_mono hle) pf _ hm
  unfold tTrue
  rw [← hn]
  exact check_eff_run (dispatch_tier_l2 _) (dispatch_tier_l3 _) T v pf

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
    ValidTiers (WithUpper Upper) allowLem 4 := by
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
  exact add_tier (step_impred_sound hI)
    (add_tier (step_pi3_sound hP)
      (add_tier (step_mahlo_sound hM)
        (add_tier (step_super_sound hS) valid_none)))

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
    ValidTiers (WithUpper (HighMask b)) True 5 :=
  add_tier (step_classical_sound
    { ext_only := withUpper_ext_only (highMask_ext b)
      s_cl     := fun j => mask_cl b 6 (by decide) h6 (natToTree j)
      s_lower  := fun j _ _ => Or.inr ⟨6, natToTree j, rfl, by decide, h6⟩
      s_cumul  := fun _ j _ => Or.inr ⟨6, natToTree j, rfl, by decide, h6⟩
      lem_ok   := trivial
      ip_sound := fun P hP => uncond_iprop_inv (withUpper_low_inv (highMask_ext b) (by decide) hP) })
    (withUpper_H_IMPRED_sound (highMask_ext b))

private theorem mask_H_TG (b : Nat) (h7 : 7 ≤ b) :
    ValidTiers (WithUpper (HighMask b)) True 6 :=
  add_tier (step_tg_sound
    { ext_only := withUpper_ext_only (highMask_ext b)
      g_cl     := fun X => mask_cl b 7 (by decide) h7 X
      g_seed   := fun X _ => Or.inr ⟨7, X, rfl, by decide, h7⟩
      g_lower  := fun X _ _ => Or.inr ⟨7, X, rfl, by decide, h7⟩
      g_cumul  := fun Y _ _ => Or.inr ⟨7, tGrothUniv Y, rfl, by decide, h7⟩ })
    (mask_H_CLASSICAL b (Nat.le_trans (by decide) h7))

private theorem mask_H_LC_MAHLO (b : Nat) (h8 : 8 ≤ b) :
    ValidTiers (WithUpper (HighMask b)) True 7 :=
  add_tier (step_lc_mahlo_sound
    { ext_only := withUpper_ext_only (highMask_ext b)
      u_cl     := mask_cl b 8 (by decide) h8 Tree.leaf
      u_lower  := fun _ _ => Or.inr ⟨8, Tree.leaf, rfl, by decide, h8⟩
      u_groth  := fun _ _ => Or.inr ⟨8, Tree.leaf, rfl, by decide, h8⟩ })
    (mask_H_TG b (Nat.le_trans (by decide) h8))

private theorem mask_H_MEAS (b : Nat) (h9 : 9 ≤ b) :
    ValidTiers (WithUpper (HighMask b)) True 8 :=
  add_tier (step_meas_sound
    { ext_only := withUpper_ext_only (highMask_ext b)
      u_cl     := mask_cl b 9 (by decide) h9 Tree.leaf
      u_lower  := fun _ _ => Or.inr ⟨9, Tree.leaf, rfl, by decide, h9⟩
      u_groth  := fun _ _ => Or.inr ⟨9, Tree.leaf, rfl, by decide, h9⟩ })
    (mask_H_LC_MAHLO b (Nat.le_trans (by decide) h9))

private theorem mask_H_WOODIN (b : Nat) (h10 : 10 ≤ b) :
    ValidTiers (WithUpper (HighMask b)) True 9 :=
  add_tier (step_woodin_sound
    { ext_only := withUpper_ext_only (highMask_ext b)
      u_cl     := mask_cl b 10 (by decide) h10 Tree.leaf
      u_lower  := fun _ _ => Or.inr ⟨10, Tree.leaf, rfl, by decide, h10⟩
      u_groth  := fun _ _ => Or.inr ⟨10, Tree.leaf, rfl, by decide, h10⟩ })
    (mask_H_MEAS b (Nat.le_trans (by decide) h10))

private theorem mask_H_VOPENKA (b : Nat) (h11 : 11 ≤ b) :
    ValidTiers (WithUpper (HighMask b)) True 10 :=
  add_tier (step_vopenka_sound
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
    ValidTiers (LowMask b) False 1 :=
  add_tier (step_super_sound
    { ext_only := fun _ _ ⟨t, d, e, _⟩ => ⟨t, d, e⟩
      sup_cl   := lowMask_cl b 1 h1 Tree.leaf
      sup_univ := fun _ => ⟨1, Tree.leaf, rfl, h1⟩
      sup_sub  := fun _ _ _ _ => ⟨1, Tree.leaf, rfl, h1⟩
      sub_cl   := fun A B => lowMask_cl b 0 (Nat.zero_le _) (Tree.fork A B)
      sub_l    := fun A B => ⟨0, Tree.fork A B, rfl, Nat.zero_le _⟩
      sub_r    := fun A B => ⟨0, Tree.fork A B, rfl, Nat.zero_le _⟩ })
    valid_none

private theorem lowMask_H_MAHLO (b : Nat) (h3 : 3 ≤ b) :
    ValidTiers (LowMask b) False 2 :=
  add_tier (step_mahlo_sound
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
    ValidTiers (LowMask b) False 3 :=
  add_tier (step_pi3_sound
    { ext_only := fun _ _ ⟨t, d, e, _⟩ => ⟨t, d, e⟩
      p_cl     := lowMask_cl b 4 h4 Tree.leaf
      p_lower  := fun _ _ => ⟨4, Tree.leaf, rfl, h4⟩
      p_sub    := fun _ _ _ _ => ⟨4, Tree.leaf, rfl, h4⟩
      p_sm     := fun _ => ⟨4, Tree.leaf, rfl, h4⟩ })
    (lowMask_H_MAHLO b (Nat.le_trans (by decide) h4))

private theorem tier_rejects_high_tag {tier : PowerTier} {tg : Nat} {dat v pf : Tree}
    (h : PowerChecks tier (tExtTy tg dat) v pf)
    (hgt : match tier with
      | .pSuper => 1 < tg | .pMahlo => 3 < tg | .pPi3 => 4 < tg | .pImpred => 5 < tg
      | .pClassical => 6 < tg | .pTG => 7 < tg | .pLCMahlo => 8 < tg
      | .pMeas => 9 < tg | .pWoodin => 10 < tg | .pVopenka => 11 < tg) : False := by
  cases tier with
  | pSuper =>
    obtain ⟨t, _, he, hle⟩ := extElem_extTy_inv (check_eff_ext_m_sound
      (dispatch_tier_sound (lowMask_H_SUPER 1 (Nat.le_refl _))) (check_eff_eval H_SUPER_l1 H_SUPER_l2 h).symm)
    have e := (extTy_inj he).1; subst e; exact Nat.not_le_of_gt hgt hle
  | pMahlo =>
    obtain ⟨t, _, he, hle⟩ := extElem_extTy_inv (check_eff_ext_m_sound
      (dispatch_tier_sound (lowMask_H_MAHLO 3 (Nat.le_refl _))) (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h).symm)
    have e := (extTy_inj he).1; subst e; exact Nat.not_le_of_gt hgt hle
  | pPi3 =>
    obtain ⟨t, _, he, hle⟩ := extElem_extTy_inv (check_eff_ext_m_sound
      (dispatch_tier_sound (lowMask_H_PI3 4 (Nat.le_refl _))) (check_eff_eval H_PI3_l1 H_PI3_l2 h).symm)
    have e := (extTy_inj he).1; subst e; exact Nat.not_le_of_gt hgt hle
  | pImpred =>
    have hu := extElem_extTy_inv (power_uncond_elem (Nat.le_refl _) h)
    rcases hu with ⟨e, _⟩ | ⟨_, _, e, _⟩ | ⟨e, _⟩ | ⟨_, e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩
    all_goals exact Nat.not_le_of_gt hgt (by have := (extTy_inj e).1; subst this; decide)
  | pClassical =>
    have hu := withUpper_high_inv (Nat.le_of_lt hgt) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_CLASSICAL 6 (Nat.le_refl _))) (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle
  | pTG =>
    have hu := withUpper_high_inv (Nat.le_trans (by decide) (Nat.le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_TG 7 (Nat.le_refl _))) (check_eff_eval H_TG_l1 H_TG_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle
  | pLCMahlo =>
    have hu := withUpper_high_inv (Nat.le_trans (by decide) (Nat.le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_LC_MAHLO 8 (Nat.le_refl _))) (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle
  | pMeas =>
    have hu := withUpper_high_inv (Nat.le_trans (by decide) (Nat.le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_MEAS 9 (Nat.le_refl _))) (check_eff_eval H_MEAS_l1 H_MEAS_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle
  | pWoodin =>
    have hu := withUpper_high_inv (Nat.le_trans (by decide) (Nat.le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_WOODIN 10 (Nat.le_refl _))) (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle
  | pVopenka =>
    have hu := withUpper_high_inv (Nat.le_trans (by decide) (Nat.le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_VOPENKA 11 (Nat.le_refl _))) (check_eff_eval H_VOPENKA_l1 H_VOPENKA_l2 h).symm))
    obtain ⟨t, _, he, _, hle⟩ := hu; have e := (extTy_inj he).1; subst e
    exact Nat.not_le_of_gt hgt hle

private def mkExtPf0 (opTag subTag : Nat) : Tree :=
  Tree.fork (Tree.fork Tree.leaf
    (Tree.fork (Tree.stem (natToTree opTag)) (Tree.fork (natToTree subTag) (natToTree 2))))
    Tree.leaf

theorem strict_sep_core_proved : ∃ T v pf,
    PowerChecks .pSuper T v pf ∧
    ∀ pf', ¬ EvalsTo4 KernelTree.t_check_eff KernelTree.t_H_FULL T v pf' tTrue := by
  refine ⟨tSuperUniv, tUniv 0, mkExtPf0 0 0, ?_, fun _ h => H_FULL_never_extTy h⟩
  have hchk : check_eff_m t_H_SUPER H_SUPER_c1 H_SUPER_m tSuperUniv (tUniv 0) (mkExtPf0 0 0) = Tree.leaf := rfl
  unfold PowerChecks tierHandler tTrue; rw [← hchk]
  exact check_eff_run H_SUPER_l1 H_SUPER_l2 tSuperUniv (tUniv 0) (mkExtPf0 0 0)

theorem power_strict_sep : ∀ t1 t2,
    tierRank t1 < tierRank t2 →
    ∃ T v pf, PowerChecks t2 T v pf ∧ ∀ pf', ¬ PowerChecks t1 T v pf' := by
  intro t1 t2 hlt
  cases t2 with
  | pSuper => exact False.elim (Nat.not_lt_zero _ hlt)
  | pMahlo =>
    refine ⟨tMahlo, tSuperUniv, mkExtPf0 1 16, ?_, fun _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_MAHLO H_MAHLO_c1 H_MAHLO_m tMahlo tSuperUniv (mkExtPf0 1 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_MAHLO_l1 H_MAHLO_l2 tMahlo tSuperUniv (mkExtPf0 1 16)
  | pPi3 =>
    refine ⟨tPi3Univ, tMahlo, mkExtPf0 2 16, ?_, fun _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_PI3 H_PI3_c1 H_PI3_m tPi3Univ tMahlo (mkExtPf0 2 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_PI3_l1 H_PI3_l2 tPi3Univ tMahlo (mkExtPf0 2 16)
  | pImpred =>
    refine ⟨tIProp, tEmpty, mkExtPf0 3 1, ?_, fun _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_IMPRED H_IMPRED_c1 H_IMPRED_m tIProp tEmpty (mkExtPf0 3 1) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_IMPRED_l1 H_IMPRED_l2 tIProp tEmpty (mkExtPf0 3 1)
  | pClassical =>
    refine ⟨tSetUniv 0, tIProp, mkExtPf0 4 16, ?_, fun _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_CLASSICAL H_CLASSICAL_c1 H_CLASSICAL_m (tSetUniv 0) tIProp (mkExtPf0 4 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_CLASSICAL_l1 H_CLASSICAL_l2 (tSetUniv 0) tIProp (mkExtPf0 4 16)
  | pTG =>
    refine ⟨tGrothUniv (tSetUniv 0), tSetUniv 0, mkExtPf0 5 14, ?_, fun _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_TG H_TG_c1 H_TG_m (tGrothUniv (tSetUniv 0)) (tSetUniv 0) (mkExtPf0 5 14) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_TG_l1 H_TG_l2 (tGrothUniv (tSetUniv 0)) (tSetUniv 0) (mkExtPf0 5 14)
  | pLCMahlo =>
    refine ⟨tBigMahlo, tSetUniv 0, mkExtPf0 6 16, ?_, fun _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_LC_MAHLO H_LC_MAHLO_c1 H_LC_MAHLO_m tBigMahlo (tSetUniv 0) (mkExtPf0 6 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_LC_MAHLO_l1 H_LC_MAHLO_l2 tBigMahlo (tSetUniv 0) (mkExtPf0 6 16)
  | pMeas =>
    refine ⟨tMeasUniv, tBigMahlo, mkExtPf0 7 16, ?_, fun _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_MEAS H_MEAS_c1 H_MEAS_m tMeasUniv tBigMahlo (mkExtPf0 7 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_MEAS_l1 H_MEAS_l2 tMeasUniv tBigMahlo (mkExtPf0 7 16)
  | pWoodin =>
    refine ⟨tWoodinUniv, tMeasUniv, mkExtPf0 8 16, ?_, fun _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_WOODIN H_WOODIN_c1 H_WOODIN_m tWoodinUniv tMeasUniv (mkExtPf0 8 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_WOODIN_l1 H_WOODIN_l2 tWoodinUniv tMeasUniv (mkExtPf0 8 16)
  | pVopenka =>
    refine ⟨tVopenkaUniv, tWoodinUniv, mkExtPf0 9 16, ?_, fun _ h => tier_rejects_high_tag h (by cases t1 <;> simp [tierRank] at hlt ⊢)⟩
    have hchk : check_eff_m t_H_VOPENKA H_VOPENKA_c1 H_VOPENKA_m tVopenkaUniv tWoodinUniv (mkExtPf0 9 16) = Tree.leaf := rfl
    unfold PowerChecks tierHandler tTrue; rw [← hchk]
    exact check_eff_run H_VOPENKA_l1 H_VOPENKA_l2 tVopenkaUniv tWoodinUniv (mkExtPf0 9 16)

-- ================================================================
-- 10. Relative Soundness of Classical & Large-Cardinal Tiers (0 Axioms)
-- ================================================================

private theorem mkRelSound {tier : PowerTier} {U : Tree → Tree → Prop} {allowLem : Prop}
    (hU_ext : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat)
    (helem : ∀ T v pf, PowerChecks tier T v pf → ExtElem U allowLem (proofSize pf) T v) :
    RelSound tier where
  no_empty         := fun _ _ h => extElem_no_empty hU_ext (helem _ _ _ h)
  no_unit_to_empty := fun _ _ h => extElem_no_unit_to_empty hU_ext (helem _ _ _ h)
  no_false_eq      := fun _ _ h => extElem_no_false_eq hU_ext (helem _ _ _ h)
  no_eff_pure      := fun T v x h => tier_no_eff_pure tier T v x h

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
    (hpr : ∀ P, SmallType P → InU P) (heq : ∀ a b, InU (tEq a b))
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

private theorem valid_classical (M : OmegaInaccModel) :
    ValidTiers (WithUpper (ClassicalUp M)) (∀ Q : Prop, Q ∨ ¬ Q) 5 :=
  add_tier (step_classical_sound (classicalClosed_of M (classicalUp_ext M)
    (fun j v hv => ⟨j, rfl, hv⟩)
    (fun j v ⟨j', he, hv⟩ => by have ⟨_, hd⟩ := extTy_inj he; have ej := natToTree_inj hd; subst ej; exact hv)))
    (withUpper_H_IMPRED_sound (classicalUp_ext M))

theorem sound_classical_proved (M : OmegaInaccModel) :
    RelSound .pClassical ∧
    (∀ k pf, ¬ PowerChecks .pClassical (tSetUniv k) (tSetUniv k) pf) ∧
    (∀ P v pf, PowerChecks .pClassical (tFn (tFn (tFn P tEmpty) tEmpty) P) v pf →
      ∀ Q, TySem 0 P Q → ¬ (¬ ∃ x, Q x) → ∃ x, Q x) := by
  have helem : ∀ T v pf, PowerChecks .pClassical T v pf →
      ExtElem (WithUpper (ClassicalUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (proofSize pf) T v :=
    fun _ _ _ h => check_eff_ext_m_sound (dispatch_tier_sound (valid_classical M)) (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (classicalUp_ext M)) helem, ?_, ?_⟩
  · intro k pf h
    obtain ⟨j, he, hj⟩ := withUpper_high_inv (by decide) (extElem_extTy_inv (helem _ _ pf h))
    have ⟨_, hd⟩ := extTy_inj he; have ej := natToTree_inj hd; subst ej
    exact M.no_self k hj
  · intro _ _ _ _ Q _ hnn
    rcases M.em (∃ x, Q x) with hex | hnex
    · exact hex
    · exact False.elim (hnn hnex)

private theorem valid_tg (M : TGModel) :
    ValidTiers (WithUpper (TGUp M)) (∀ Q : Prop, Q ∨ ¬ Q) 6 := by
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
  exact add_tier (step_tg_sound htg)
    (add_tier (step_classical_sound hcl) (withUpper_H_IMPRED_sound (tgUp_ext M)))

theorem sound_tg_proved (M : TGModel) :
    RelSound .pTG ∧ (∀ X pf, ¬ PowerChecks .pTG (tGrothUniv X) (tGrothUniv X) pf) := by
  have helem : ∀ T v pf, PowerChecks .pTG T v pf →
      ExtElem (WithUpper (TGUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (proofSize pf) T v :=
    fun _ _ _ h => check_eff_ext_m_sound (dispatch_tier_sound (valid_tg M)) (check_eff_eval H_TG_l1 H_TG_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (tgUp_ext M)) helem, fun X pf h => ?_⟩
  rcases withUpper_high_inv (by decide) (extElem_extTy_inv (helem _ _ pf h)) with ⟨_, he, _⟩ | ⟨X', he, hG⟩
  · exact extTy_ne_of_tag (by decide) he
  · have ⟨_, hd⟩ := extTy_inj he; subst hd; exact M.no_groth_self X hG

private theorem valid_lc_mahlo (M : ClassicalMahloModel) :
    ValidTiers (WithUpper (LCMahloUp M)) (∀ Q : Prop, Q ∨ ¬ Q) 7 := by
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
  exact add_tier (step_lc_mahlo_sound hbm)
    (add_tier (step_tg_sound htg)
      (add_tier (step_classical_sound hcl) (withUpper_H_IMPRED_sound (lcMahloUp_ext M))))

theorem sound_lc_mahlo_proved (M : ClassicalMahloModel) :
    RelSound .pLCMahlo ∧ (∀ pf, ¬ PowerChecks .pLCMahlo tBigMahlo tBigMahlo pf) := by
  have helem : ∀ T v pf, PowerChecks .pLCMahlo T v pf →
      ExtElem (WithUpper (LCMahloUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (proofSize pf) T v :=
    fun _ _ _ h => check_eff_ext_m_sound (dispatch_tier_sound (valid_lc_mahlo M)) (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (lcMahloUp_ext M)) helem, fun pf h => ?_⟩
  rcases withUpper_high_inv (by decide) (extElem_extTy_inv (helem _ _ pf h)) with (⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨_, hB⟩
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact M.no_bm_self hB

private theorem valid_meas (M : MeasurableModel) :
    ValidTiers (WithUpper (MeasUp M)) (∀ Q : Prop, Q ∨ ¬ Q) 8 := by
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
  exact add_tier (step_meas_sound hme)
    (add_tier (step_lc_mahlo_sound hbm)
      (add_tier (step_tg_sound htg)
        (add_tier (step_classical_sound hcl) (withUpper_H_IMPRED_sound (measUp_ext M)))))

theorem sound_meas_proved (M : MeasurableModel) :
    RelSound .pMeas ∧ (∀ pf, ¬ PowerChecks .pMeas tMeasUniv tMeasUniv pf) := by
  have helem : ∀ T v pf, PowerChecks .pMeas T v pf →
      ExtElem (WithUpper (MeasUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (proofSize pf) T v :=
    fun _ _ _ h => check_eff_ext_m_sound (dispatch_tier_sound (valid_meas M)) (check_eff_eval H_MEAS_l1 H_MEAS_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (measUp_ext M)) helem, fun pf h => ?_⟩
  rcases withUpper_high_inv (by decide) (extElem_extTy_inv (helem _ _ pf h)) with ((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨_, hM⟩
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact M.no_meas_self hM

private theorem valid_woodin (M : WoodinModel) :
    ValidTiers (WithUpper (WoodinUp M)) (∀ Q : Prop, Q ∨ ¬ Q) 9 := by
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
  exact add_tier (step_woodin_sound hwo)
    (add_tier (step_meas_sound hme)
      (add_tier (step_lc_mahlo_sound hbm)
        (add_tier (step_tg_sound htg)
          (add_tier (step_classical_sound hcl) (withUpper_H_IMPRED_sound (woodinUp_ext M))))))

theorem sound_woodin_proved (M : WoodinModel) :
    RelSound .pWoodin ∧ (∀ pf, ¬ PowerChecks .pWoodin tWoodinUniv tWoodinUniv pf) := by
  have helem : ∀ T v pf, PowerChecks .pWoodin T v pf →
      ExtElem (WithUpper (WoodinUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (proofSize pf) T v :=
    fun _ _ _ h => check_eff_ext_m_sound (dispatch_tier_sound (valid_woodin M)) (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (woodinUp_ext M)) helem, fun pf h => ?_⟩
  rcases withUpper_high_inv (by decide) (extElem_extTy_inv (helem _ _ pf h)) with (((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨_, hW⟩
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact extTy_ne_of_tag (by decide) he
  · exact M.no_woodin_self hW

private theorem valid_vopenka (M : VopenkaModel) :
    ValidTiers (WithUpper (VopenkaUp M)) (∀ Q : Prop, Q ∨ ¬ Q) 10 := by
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
  exact add_tier (step_vopenka_sound hvo)
    (add_tier (step_woodin_sound hwo)
      (add_tier (step_meas_sound hme)
        (add_tier (step_lc_mahlo_sound hbm)
          (add_tier (step_tg_sound htg)
            (add_tier (step_classical_sound hcl) (withUpper_H_IMPRED_sound (vopenkaUp_ext M)))))))

theorem sound_vopenka_proved (M : VopenkaModel) :
    RelSound .pVopenka ∧ (∀ pf, ¬ PowerChecks .pVopenka tVopenkaUniv tVopenkaUniv pf) := by
  have helem : ∀ T v pf, PowerChecks .pVopenka T v pf →
      ExtElem (WithUpper (VopenkaUp M)) (∀ Q : Prop, Q ∨ ¬ Q) (proofSize pf) T v :=
    fun _ _ _ h => check_eff_ext_m_sound (dispatch_tier_sound (valid_vopenka M)) (check_eff_eval H_VOPENKA_l1 H_VOPENKA_l2 h).symm
  refine ⟨mkRelSound (withUpper_ext_only (vopenkaUp_ext M)) helem, fun pf h => ?_⟩
  rcases withUpper_high_inv (by decide) (extElem_extTy_inv (helem _ _ pf h)) with ((((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨_, hV⟩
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

-- ================================================================
-- 11. Tier Certificates (`check_power_cert`)
-- ================================================================

private theorem preserves_import (v : Tree) :
    ∀ env T, Preserves env (Ty_assume_verified_m env T v) := by
  induction v with
  | leaf | stem => exact fun _ _ => preserves_base _ _ _ _
  | fork x y _ ih =>
    intro env T P base push
    unfold Ty_assume_verified_m
    rw [Ty_import_product_m]
    refine selT_ind (P := fun e => P (extFacts e)) (fun _ => ?_)
      (fun _ => preserves_base _ _ _ _ P base push)
    exact ih _ _ P (preserves_base _ _ _ _ P base push) push

/-- The row an importer's mode allows: any tier may import whatever fits in `ROW_FULL`. -/
def modeRow : Tree → Tree
  | .stem _ => t_ROW_FULL
  | row => row

private abbrev Plain (mode : Tree) := ∀ m, mode ≠ .stem m

private theorem modeRow_plain {mode} (h : Plain mode) : modeRow mode = mode := by
  cases mode with
  | stem m => exact absurd rfl (h m)
  | leaf | fork => rfl

/-- No mode imports a tier certificate, so tier claims never become assumptions. -/
private theorem power_le {dep mode} (h : power_theory_m askLe (.fork dep mode) = Tree.leaf) :
    Plain dep ∧ row_subset_m dep (modeRow mode) = Tree.leaf := by
  have sub : row_subset_m dep (modeRow mode) = Tree.leaf := by cases mode <;> exact h
  exact ⟨fun _ e => by subst e; exact Tree.noConfusion sub, sub⟩

/-- At a row, the power theory asks the core theory. -/
private theorem plain_ask {mode} (h : Plain mode) :
    power_theory_m askAllowed mode = core_theory_m askAllowed mode ∧
    (∀ dep, power_theory_m askLe (.fork dep mode) = core_theory_m askLe (.fork dep mode)) ∧
    ∀ claim, power_theory_m askCheck (.fork mode claim) = core_theory_m askCheck (.fork mode claim) := by
  cases mode with
  | stem m => exact absurd rfl (h m)
  | leaf | fork => exact ⟨rfl, fun _ => rfl, fun _ => rfl⟩

private theorem plain_assume {env dep} (h : Plain (pair_fst_m dep)) :
    power_theory_m askAssume (.fork env dep) = core_theory_m askAssume (.fork env dep) := by
  refine selT_neg (a := env) (fun e => ?_)
  cases r : pair_fst_m dep with
  | stem m => exact h m r
  | leaf | fork => exact Tree.noConfusion ((congrArg is_stem_m r).symm.trans e)

/-- One model for every mode: a row's claims mean what they mean in the core, and a tier's claims
    hold in each model of that tier. -/
private def powerModel (U : Tree → Tree → Prop) (L : Prop) : TheoryModel power_theory_m where
  Inv env := ∀ N, ExtEnvSat U L [] N env
  ClaimOk
    | .stem m, T, v => ∀ tier, m = natToTree (tierRank tier) → ValidTiers U L (tierRank tier + 1) →
        ∃ N, ExtElem U L N T v
    | _, T, v => ∃ n, BLo n T v
  empty := fun _ => extEnvSat_nil
  check := by
    intro mode env T v pf _ he ok
    cases mode with
    | stem m =>
      rintro tier rfl hs
      have hg := eff_engine_ext_sound _ _ _ (dispatch_tier_sound hs) (proofSize pf) pf (Nat.le_refl _) []
        env (pair_snd_m (goal_call_m (.stem T) (.stem v))) pf ok
      exact ⟨_, hg.call (he _) (.conc _) (.conc _)⟩
    | leaf => exact ⟨_, check_claim_sound (row := .leaf) (fun N => (he N).core) ok⟩
    | fork a b => exact ⟨_, check_claim_sound (row := .fork a b) (fun N => (he N).core) ok⟩
  assume := by
    intro mode env dep le he ok N
    have plain := (power_le le).1
    rw [plain_assume plain]
    have claim : ∃ n, BLo n (Cert.ty dep) (Cert.val dep) := by
      cases r : pair_fst_m dep with
      | stem m => exact absurd r (plain m)
      | leaf | fork => rw [r] at ok; exact ok
    obtain ⟨_, claim⟩ := claim
    exact (he N).replace (fun n => import_product_sound ((he N).allCore n) (BLo_BUp_all claim _))
      (preserves_import _ _ _)

private theorem power_cert_eval {c : Tree} :
    EvalsTo ExtTree.t_check_power_cert c tTrue ↔ check_power_cert_m c = Tree.leaf :=
  ⟨fun h => evalsTo_det (check_power_cert_l1 c) h, fun h => Eq.mp (congrArg _ h) (check_power_cert_l1 c)⟩

private theorem core_cert_eval {c : Tree} :
    EvalsTo KernelTree.t_check_cert c tTrue ↔ cert_walk_m Tree.leaf c = Tree.leaf :=
  ⟨fun h => evalsTo_det (check_cert_l1 c) h, fun h => Eq.mp (congrArg _ h) (check_cert_l1 c)⟩

/-- The imports of a tier certificate, and the tier check they feed. -/
private abbrev tierImports (m env deps : Tree) := power_cert_walk_m (.stem (.fork (.stem m) env)) deps
private abbrev tierRun (m deps T v pf : Tree) := power_theory_m askCheck
  (.fork (.stem m) (.fork (pair_fst_m (tierImports m t_empty_env deps)) (.fork T (.fork v pf))))

private theorem power_cert_parts {m body : Tree}
    (h : check_power_cert_m (.fork (.stem m) body) = Tree.leaf) :
    ∃ deps T v pf, body = .fork deps (.fork T (.fork v pf)) ∧
      Nat_m m = Tree.leaf ∧ nat_le_m m (natToTree 9) = Tree.leaf ∧
      is_stem_m (tierImports m t_empty_env deps) = Tree.leaf ∧ tierRun m deps T v pf = Tree.leaf := by
  obtain ⟨_, deps, T, v, pf, e, allowed, imports, checked⟩ := walk_cert h
  cases e
  obtain ⟨hn, hle⟩ := when_true (c := Nat_m m) allowed
  exact ⟨deps, T, v, pf, rfl, hn, hle, imports, checked⟩

private theorem tier_nat (tier : PowerTier) :
    Nat_m (natToTree (tierRank tier)) = Tree.leaf ∧
    nat_le_m (natToTree (tierRank tier)) (natToTree 9) = Tree.leaf := by
  cases tier <;> exact ⟨rfl, rfl⟩

private theorem tier_of_rank {n : Nat} (h : n ≤ 9) : ∃ tier, tierRank tier = n :=
  match n, h with
  | 0, _ => ⟨.pSuper, rfl⟩ | 1, _ => ⟨.pMahlo, rfl⟩ | 2, _ => ⟨.pPi3, rfl⟩ | 3, _ => ⟨.pImpred, rfl⟩
  | 4, _ => ⟨.pClassical, rfl⟩ | 5, _ => ⟨.pTG, rfl⟩ | 6, _ => ⟨.pLCMahlo, rfl⟩ | 7, _ => ⟨.pMeas, rfl⟩
  | 8, _ => ⟨.pWoodin, rfl⟩ | 9, _ => ⟨.pVopenka, rfl⟩
  | n + 10, h => absurd h (Nat.not_le_of_gt (Nat.le_add_left 10 n))

private theorem power_cert_iff {tier deps T v pf} : PowerCertChecks tier deps T v pf ↔
    is_stem_m (tierImports (natToTree (tierRank tier)) t_empty_env deps) = Tree.leaf ∧
    tierRun (natToTree (tierRank tier)) deps T v pf = Tree.leaf := by
  refine ⟨fun h => ?_, fun ⟨hs, hr⟩ => power_cert_eval.mpr ?_⟩
  · obtain ⟨_, _, _, _, e, _, _, hs, hr⟩ := power_cert_parts (power_cert_eval.mp h)
    cases e
    exact ⟨hs, hr⟩
  · refine (walk_fields _ _ _ _ _).trans ?_
    rw [show power_theory_m askAllowed (.stem (natToTree (tierRank tier))) = Tree.leaf by cases tier <;> rfl]
    exact (selT_pos hs).trans hr

/-- An import list means the same at every tier. -/
private theorem tier_imports_eq (m k deps : Tree) : ∀ env, tierImports m env deps = tierImports k env deps := by
  induction deps with
  | leaf | stem => exact fun _ => rfl
  | fork dep rest _ ih =>
    intro env
    have le : power_theory_m askLe (.fork (pair_fst_m dep) (.stem m)) =
      power_theory_m askLe (.fork (pair_fst_m dep) (.stem k)) := rfl
    unfold tierImports power_cert_walk_m at ih ⊢
    rw [walk_cons, walk_cons, le, ih]

/-- Where no tier is named, the power walk is the core walk. -/
private theorem plain_walk (node : Tree) :
    (Plain (pair_fst_m node) → power_cert_walk_m .leaf node = cert_walk_m .leaf node) ∧
    ∀ row env, Plain row → power_cert_walk_m (.stem (.fork row env)) node = cert_walk_m (.stem (.fork row env)) node := by
  unfold power_cert_walk_m cert_walk_m
  induction node using payloadInd with
  | leaf | stem => exact ⟨fun _ => rfl, fun _ _ _ => rfl⟩
  | fork l r il ir ideps _ =>
    constructor
    · intro plain
      rcases r with _ | _ | ⟨deps, _ | _ | ⟨T, _ | _ | ⟨v, pf⟩⟩⟩ <;> try rfl
      obtain ⟨allowed, _, check⟩ := plain_ask plain
      have list := ideps.2 l t_empty_env plain
      dsimp only [pair_fst_m, triT] at list allowed check
      rw [walk_fields, walk_fields, allowed, list, check]
    · intro row env plain
      rw [walk_cons, walk_cons, (plain_ask plain).2.1]
      cases le : core_theory_m askLe (.fork (pair_fst_m l) row) with
      | leaf =>
        have dep := (power_le ((plain_ask plain).2.1 _ |>.trans le)).1
        rw [il.1 dep, plain_assume dep, ir.2 _ _ plain]
      | stem | fork => rfl

private theorem dep_edge {dep deps : Tree} (h : DepIn dep deps) : row_has_m deps dep = Tree.leaf := by
  induction h with
  | head rest => rw [row_has_m, tree_eq_refl]; rfl
  | tail hd _ ih =>
    rw [row_has_m]
    exact selT_ind (P := (· = Tree.leaf)) (fun _ => rfl) (fun _ => ih)

/-- Along every import path, capabilities only shrink. Counting a tier as `ROW_FULL`, an import never
    gains a capability its importer lacks. -/
theorem power_import_policy {P : Tree → Prop} {m dst : Tree} (path : ImportPath m dst)
    (ok : power_cert_walk_m .leaf m = Tree.leaf) (safe : RowPolicy P (modeRow (pair_fst_m m))) :
    RowPolicy P (modeRow (pair_fst_m dst)) := by
  refine cert_walk_th_policy (Safe := fun mode => RowPolicy P (modeRow mode)) (fun le safe cap has => ?_) path ok safe
  obtain ⟨plain, sub⟩ := power_le le
  rw [modeRow_plain plain] at has
  exact safe cap (row_has_allowed sub has)

theorem powerCertPolicy : PowerCertPolicy where
  core_mode := by
    intro row body hm
    rw [power_cert_eval, core_cert_eval]
    exact Eq.to_iff (congrArg (· = Tree.leaf) ((plain_walk (.fork row body)).1 hm))
  tier_mode := by
    intro m body h
    have hc := power_cert_eval.mp h
    obtain ⟨deps, T, v, pf, rfl, hn, hle, _⟩ := power_cert_parts hc
    obtain ⟨n, rfl⟩ := Nat_inv hn
    obtain ⟨tier, rfl⟩ := tier_of_rank (le_tree.mp hle)
    exact ⟨tier, deps, T, v, pf, rfl, rfl, h⟩
  core_rejects := by
    intro m body h
    have hc := core_cert_eval.mp h
    cases body with
    | leaf | stem => exact Tree.noConfusion hc
    | fork _ rest =>
      cases rest with
      | leaf | stem => exact Tree.noConfusion hc
      | fork _ rest => cases rest <;> exact Tree.noConfusion hc
  imports := by
    intro tier deps T v pf dep h hin
    obtain ⟨le, checked⟩ := walk_dep (dep_edge hin) (power_cert_iff.mp h).1
    obtain ⟨plain, sub⟩ := power_le le
    exact ⟨⟨_, row_subset_l1 _, Eq.mp (congrArg _ sub) (row_subset_l2 _ _)⟩,
      core_cert_eval.mpr (((plain_walk dep).1 plain).symm.trans checked), plain⟩
  no_imports := by
    intro tier T v pf
    unfold PowerChecks
    rw [tier_handler_eq]
    constructor
    · intro h
      exact Eq.mp (congrArg _ (power_cert_iff.mp h).2) (check_eff_run (dispatch_tier_l2 _) (dispatch_tier_l3 _) T v pf)
    · intro h
      exact power_cert_iff.mpr ⟨rfl, (check_eff_eval (dispatch_tier_l2 _) (dispatch_tier_l3 _) h).symm⟩
  monotone := by
    intro t1 t2 deps T v pf hle h
    obtain ⟨hs, hr⟩ := power_cert_iff.mp h
    unfold tierRun at hr
    rw [tier_imports_eq _ (natToTree (tierRank t2))] at hs hr
    exact power_cert_iff.mpr ⟨hs, eff_engine_mono _ _ _ _ _ _ (dispatch_mono hle) pf _ hr⟩

/-- A tier certificate's claim holds in every model of its tier, whatever it imports. -/
theorem power_cert_sound_rel {U : Tree → Tree → Prop} {L : Prop} {tier deps T v pf}
    (hs : ValidTiers U L (tierRank tier + 1)) (h : PowerCertChecks tier deps T v pf) :
    ∃ N, ExtElem U L N T v :=
  (cert_walk_th_sound (powerModel U L) _).1 (power_cert_eval.mp h) tier rfl hs

private theorem mkCertSound {tier : PowerTier} {U : Tree → Tree → Prop} {L : Prop}
    (only : ∀ T v, U T v → ∃ tag dat, T = tExtTy tag dat)
    (hs : ValidTiers U L (tierRank tier + 1)) : CertSound tier where
  no_empty         := fun _ _ _ h => have ⟨_, e⟩ := power_cert_sound_rel hs h; extElem_no_empty only e
  no_unit_to_empty := fun _ _ _ h => have ⟨_, e⟩ := power_cert_sound_rel hs h; extElem_no_unit_to_empty only e
  no_false_eq      := fun _ _ _ h => have ⟨_, e⟩ := power_cert_sound_rel hs h; extElem_no_false_eq only e
  no_eff_pure      := fun deps T v x h => by
    obtain ⟨hs, e⟩ := power_cert_iff.mp h
    have env := (cert_walk_th_sound (powerModel U L) deps).2 _ _ (powerModel U L).empty hs 0
    change eff_engine_m _ _ _ (tEffPure x) _ = Tree.leaf at e
    unfold tEffPure at e
    rw [eff_engine_m] at e
    rcases selT_cases e with ⟨hp, _⟩ | ⟨_, hf⟩
    · exact env_not_pruned env.core hp
    · simp only [pair_snd_m, triT, tree_eq_refl, selT] at hf
      exact Tree.noConfusion hf

private theorem valid_uncond : ∀ tier, PowerTier.le tier .pImpred →
    ValidTiers UncondUniv False (tierRank tier + 1) := by
  intro tier hle i hi
  exact H_IMPRED_uncond_sound i (Nat.lt_of_lt_of_le hi (Nat.succ_le_succ hle))

theorem power_cert_sound_uncond {tier deps T v pf} (hle : PowerTier.le tier .pImpred)
    (h : PowerCertChecks tier deps T v pf) : ExtUncondInhabits T v :=
  have ⟨_, e⟩ := power_cert_sound_rel (valid_uncond tier hle) h
  uncond_inhabits e

theorem extCertUncondProofs : ExtCertUncondSpec where
  policy          := powerCertPolicy
  cert_sound      := fun _ _ _ _ _ hle h => power_cert_sound_uncond hle h
  cert_consistent := fun tier hle => mkCertSound uncondUniv_ext_only (valid_uncond tier hle)
  no_self_super   := fun _ _ _ hle h => superSem_no_self ((power_cert_sound_uncond hle h).2.1 rfl)
  no_self_mahlo   := fun _ _ _ hle h => mahloSem_no_self ((power_cert_sound_uncond hle h).2.2.2.1 rfl)
  no_self_pi3     := fun _ _ _ hle h => pi3Sem_no_self ((power_cert_sound_uncond hle h).2.2.2.2.2.1 rfl)
  no_self_iprop   := fun _ _ _ hle h => ipropSem_no_self ((power_cert_sound_uncond hle h).2.2.2.2.2.2 rfl)

private theorem upper_inv {U : Tree → Tree → Prop} {L : Prop} {N tg : Nat} {dat v : Tree} (h6 : 6 ≤ tg)
    (h : ExtElem (WithUpper U) L N (tExtTy tg dat) v) : U (tExtTy tg dat) v :=
  withUpper_high_inv h6 (extElem_extTy_inv h)

private theorem cert_inv {U : Tree → Tree → Prop} {L : Prop} {tier : PowerTier} {tg : Nat} {deps dat v pf : Tree}
    (h6 : 6 ≤ tg) (hs : ValidTiers (WithUpper U) L (tierRank tier + 1))
    (h : PowerCertChecks tier deps (tExtTy tg dat) v pf) : U (tExtTy tg dat) v :=
  have ⟨_, e⟩ := power_cert_sound_rel hs h
  upper_inv h6 e

theorem extCertRelProofs : ExtCertRelSpec where
  sound_classical := fun M => by
    have hs := valid_classical M
    refine ⟨mkCertSound (withUpper_ext_only (classicalUp_ext M)) hs, fun k deps pf h => ?_⟩
    obtain ⟨j, he, hj⟩ := cert_inv (by decide) hs h
    have ⟨_, hd⟩ := extTy_inj he; have ej := natToTree_inj hd; subst ej
    exact M.no_self k hj
  sound_tg := fun M => by
    have hs := valid_tg M
    refine ⟨mkCertSound (withUpper_ext_only (tgUp_ext M)) hs, fun X deps pf h => ?_⟩
    rcases cert_inv (by decide) hs h with ⟨_, he, _⟩ | ⟨X', he, hG⟩
    · exact extTy_ne_of_tag (by decide) he
    · have ⟨_, hd⟩ := extTy_inj he; subst hd; exact M.no_groth_self X hG
  sound_lc_mahlo := fun M => by
    have hs := valid_lc_mahlo M
    refine ⟨mkCertSound (withUpper_ext_only (lcMahloUp_ext M)) hs, fun deps pf h => ?_⟩
    rcases cert_inv (by decide) hs h with (⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨_, hB⟩
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
    · exact M.no_bm_self hB
  sound_meas := fun M => by
    have hs := valid_meas M
    refine ⟨mkCertSound (withUpper_ext_only (measUp_ext M)) hs, fun deps pf h => ?_⟩
    rcases cert_inv (by decide) hs h with ((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨_, hM⟩
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
    · exact M.no_meas_self hM
  sound_woodin := fun M => by
    have hs := valid_woodin M
    refine ⟨mkCertSound (withUpper_ext_only (woodinUp_ext M)) hs, fun deps pf h => ?_⟩
    rcases cert_inv (by decide) hs h with
      (((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨_, hW⟩
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
    · exact M.no_woodin_self hW
  sound_vopenka := fun M => by
    have hs := valid_vopenka M
    refine ⟨mkCertSound (withUpper_ext_only (vopenkaUp_ext M)) hs, fun deps pf h => ?_⟩
    rcases cert_inv (by decide) hs h with
      ((((⟨_, he, _⟩ | ⟨_, he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨he, _⟩) | ⟨_, hV⟩
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
    · exact M.no_vopenka_self hV

#print axioms extUncondProofs
#print axioms extRelProofs
#print axioms power_cert_sound_uncond
#print axioms power_cert_sound_rel
#print axioms power_import_policy
#print axioms extCertUncondProofs
#print axioms extCertRelProofs

end DispCore

