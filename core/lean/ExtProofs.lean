/-
  Disp Power-Hierarchy Extension Kernels (`core/power_kernels.disp`): Proofs (Lean 4)
  ===================================================================================
  Proves EVERY field of `ExtUncondSpec` (unconditional soundness of `H_SUPER`,
  `H_MAHLO`, `H_PI3`, `H_IMPRED`) AND `ExtRelSpec` (10-tier monotonicity, strict
  separation across all 10 tiers, and relative soundness of `H_CLASSICAL`, `H_TG`,
  `H_LC_MAHLO`, `H_MEAS`, `H_WOODIN`, `H_VOPENKA`) with ZERO `sorry` and ZERO
  extra axioms beyond Lean's `propext` / `Quot.sound`.
-/
import Tree
import KernelTree
import Lift
import KernelLift
import Spec
import Sem
import Model
import Sound
import Proofs
import ExtSpec

namespace DispCore
open KernelTree KernelLift

-- ================================================================
-- 1. Exact Disjointness of Extension Type Formers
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
  intro h
  unfold tExtTy tEq at h
  injection h with hL _
  injection hL with hH
  exact t_Eq_h_ne_t_Univ_h hH.symm

theorem extTy_ne_sigma (tag : Nat) (dat A F : Tree) : tExtTy tag dat ≠ tSigma A F := by
  intro h
  unfold tExtTy tSigma at h
  injection h with hL _
  injection hL with hH
  exact t_Sigma_h_ne_t_Univ_h hH.symm

theorem extTy_ne_pi (tag : Nat) (dat A F : Tree) : tExtTy tag dat ≠ tPi A F := by
  intro h
  unfold tExtTy tPi at h
  injection h with hL _
  injection hL with hH
  exact t_Pi_h_ne_t_Univ_h hH.symm

theorem extTy_ne_w (tag : Nat) (dat A F : Tree) : tExtTy tag dat ≠ tW A F := by
  intro h
  unfold tExtTy tW at h
  injection h with hL _
  injection hL with hH
  exact t_Univ_h_ne_t_W_h hH

theorem tEmpty_isPred : IsPredShape tEmpty := by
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

theorem extUnivFor_is_extTy {U : Tree} {req : PowerTier} (h : ExtUnivFor U req) :
    ∃ tag dat, U = tExtTy tag dat := by
  rcases h with ⟨rfl, _⟩ | ⟨A, B, rfl, _⟩ | ⟨rfl, _⟩ | ⟨F, rfl, _⟩ |
    ⟨rfl, _⟩ | ⟨rfl, _⟩ | ⟨j, rfl, _⟩ | ⟨X, rfl, _⟩ |
    ⟨rfl, _⟩ | ⟨rfl, _⟩ | ⟨rfl, _⟩ | ⟨rfl, _⟩
  · exact ⟨1, Tree.leaf, rfl⟩
  · exact ⟨0, Tree.fork A B, rfl⟩
  · exact ⟨3, Tree.leaf, rfl⟩
  · exact ⟨2, F, rfl⟩
  · exact ⟨4, Tree.leaf, rfl⟩
  · exact ⟨5, Tree.leaf, rfl⟩
  · exact ⟨6, natToTree j, rfl⟩
  · exact ⟨7, X, rfl⟩
  · exact ⟨8, Tree.leaf, rfl⟩
  · exact ⟨9, Tree.leaf, rfl⟩
  · exact ⟨10, Tree.leaf, rfl⟩
  · exact ⟨11, Tree.leaf, rfl⟩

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

-- ================================================================
-- 2. Stratification Lemmas for Unconditional Universes
-- ================================================================

theorem superSem_no_self : ¬ SuperSem tSuperUniv := by
  intro h
  generalize he : tSuperUniv = T at h
  cases h with
  | univ k => exact extTy_ne_univ 1 Tree.leaf k he
  | pred _ hp => rw [← he] at hp; exact extTy_not_pred 1 Tree.leaf hp
  | eq a b => exact extTy_ne_eq 1 Tree.leaf a b he
  | pair A B _ _ => exact extTy_ne_sigma 1 Tree.leaf A _ he
  | fn A B _ _ => exact extTy_ne_pi 1 Tree.leaf A _ he
  | w A B _ _ => exact extTy_ne_w 1 Tree.leaf A _ he
  | subuniv A B _ _ => exact extTy_ne_of_tag (by decide) he

theorem mahloSem_no_self : ¬ MahloSem tMahlo := by
  intro h
  generalize he : tMahlo = T at h
  cases h with
  | lower X hl =>
    rcases hl with ⟨k, rfl⟩ | rfl
    · exact extTy_ne_univ 3 Tree.leaf k he
    · exact extTy_ne_of_tag (by decide) he
  | pred _ hp => rw [← he] at hp; exact extTy_not_pred 3 Tree.leaf hp
  | eq a b => exact extTy_ne_eq 3 Tree.leaf a b he
  | pair A B _ _ => exact extTy_ne_sigma 3 Tree.leaf A _ he
  | fn A B _ _ => exact extTy_ne_pi 3 Tree.leaf A _ he
  | w A B _ _ => exact extTy_ne_w 3 Tree.leaf A _ he
  | subuniv A B _ _ => exact extTy_ne_of_tag (by decide) he
  | submahlo F => exact extTy_ne_of_tag (by decide) he

theorem pi3Sem_no_self : ¬ Pi3Sem tPi3Univ := by
  intro h
  generalize he : tPi3Univ = T at h
  cases h with
  | lower X hl =>
    rcases hl with (⟨k, rfl⟩ | rfl) | rfl
    · exact extTy_ne_univ 4 Tree.leaf k he
    · exact extTy_ne_of_tag (by decide) he
    · exact extTy_ne_of_tag (by decide) he
  | pred _ hp => rw [← he] at hp; exact extTy_not_pred 4 Tree.leaf hp
  | eq a b => exact extTy_ne_eq 4 Tree.leaf a b he
  | pair A B _ _ => exact extTy_ne_sigma 4 Tree.leaf A _ he
  | fn A B _ _ => exact extTy_ne_pi 4 Tree.leaf A _ he
  | w A B _ _ => exact extTy_ne_w 4 Tree.leaf A _ he
  | subuniv A B _ _ => exact extTy_ne_of_tag (by decide) he
  | submahlo F => exact extTy_ne_of_tag (by decide) he

theorem ipropSem_no_self : ¬ IPropSem tIProp := by
  intro h
  generalize he : tIProp = T at h
  cases h with
  | pred _ hp => rw [← he] at hp; exact extTy_not_pred 5 Tree.leaf hp
  | eq a b => exact extTy_ne_eq 5 Tree.leaf a b he
  | pair A B _ _ => exact extTy_ne_sigma 5 Tree.leaf A _ he
  | fn A B _ _ => exact extTy_ne_pi 5 Tree.leaf A _ he
  | polyId => exact extTy_ne_pi 5 Tree.leaf _ _ he

-- ================================================================
-- 3. Unconditional Soundness (`H_SUPER .. H_IMPRED`, 0 Extra Axioms)
-- ================================================================

private theorem ext_inhab_of_extTy {tag : Nat} {dat v : Tree}
    (h1 : tExtTy tag dat = tSuperUniv → SuperSem v)
    (h2 : ∀ A B, tExtTy tag dat = tSubUniv A B → SubUnivSem A B v)
    (h3 : tExtTy tag dat = tMahlo → MahloSem v)
    (h4 : ∀ F, tExtTy tag dat = tSubMahlo F → SubMahloSem F v)
    (h5 : tExtTy tag dat = tPi3Univ → Pi3Sem v)
    (h6 : tExtTy tag dat = tIProp → IPropSem v) :
    ExtUncondInhabits (tExtTy tag dat) v :=
  ⟨fun _ _ hTy => False.elim (extTy_not_tySem tag dat hTy), h1, h2, h3, h4, h5, h6⟩

theorem power_uncond_sound : ∀ tier fuel T v pf,
    PowerTier.le tier .pImpred →
    PowerAccepts tier fuel T v pf →
    ExtUncondInhabits T v := by
  intro tier fuel T v pf hle hacc
  induction hacc with
  | core fl T v pf hev =>
    have hs := check_eff_sound_proved KernelTree.t_H_FULL fl T v pf valid_H_FULL hev
    refine ⟨hs, ?_, ?_, ?_, ?_, ?_, ?_⟩
    · intro hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
    · intro A B hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
    · intro hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
    · intro F hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
    · intro hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
    · intro hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
  | univ_pred fl req U v k hreq hp hU =>
    rcases hU with ⟨rfl, rfl⟩ | ⟨A, B, rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨F, rfl, rfl⟩ |
      ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨j, rfl, rfl⟩ | ⟨X, rfl, rfl⟩ |
      ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
    · exact ext_inhab_of_extTy (fun _ => SuperSem.pred v hp)
        (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
    · exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun A' B' e => by
          have ⟨_, hd⟩ := extTy_inj e; injection hd with hA hB; subst hA; subst hB
          exact SubUnivSem.pred v hp)
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
    · exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ => MahloSem.pred v hp)
        (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
    · exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun F' e => by have ⟨_, hF⟩ := extTy_inj e; subst hF; exact SubMahloSem.pred v hp)
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
    · exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ => Pi3Sem.pred v hp)
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
    · exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ => IPropSem.pred v hp)
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | univ_eq fl req U a b k hreq hU =>
    rcases hU with ⟨rfl, rfl⟩ | ⟨A, B, rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨F, rfl, rfl⟩ |
      ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨j, rfl, rfl⟩ | ⟨X, rfl, rfl⟩ |
      ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩ | ⟨rfl, rfl⟩
    · exact ext_inhab_of_extTy (fun _ => SuperSem.eq a b)
        (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
    · exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun A' B' e => by
          have ⟨_, hd⟩ := extTy_inj e; injection hd with hA hB; subst hA; subst hB
          exact SubUnivSem.eq a b)
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
    · exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ => MahloSem.eq a b)
        (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
    · exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun F' e => by have ⟨_, hF⟩ := extTy_inj e; subst hF; exact SubMahloSem.eq a b)
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
    · exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ => Pi3Sem.eq a b)
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
    · exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun e => False.elim (extTy_ne_of_tag (by decide) e))
        (fun _ => IPropSem.eq a b)
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
    · exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | univ_pair fl req U A B k p1 p2 _ hU _ _ _ _ ih1 ih2 =>
    obtain ⟨tag, dat, rfl⟩ := extUnivFor_is_extTy hU
    exact ext_inhab_of_extTy
      (fun h => SuperSem.pair A B (ih1.2.1 h) (ih2.2.1 h))
      (fun X Y h => SubUnivSem.pair A B (ih1.2.2.1 X Y h) (ih2.2.2.1 X Y h))
      (fun h => MahloSem.pair A B (ih1.2.2.2.1 h) (ih2.2.2.2.1 h))
      (fun F h => SubMahloSem.pair A B (ih1.2.2.2.2.1 F h) (ih2.2.2.2.2.1 F h))
      (fun h => Pi3Sem.pair A B (ih1.2.2.2.2.2.1 h) (ih2.2.2.2.2.2.1 h))
      (fun h => IPropSem.pair A B (ih1.2.2.2.2.2.2 h) (ih2.2.2.2.2.2.2 h))
  | univ_fn fl req U A B k p1 p2 _ hU hne _ _ _ _ ih1 ih2 =>
    obtain ⟨tag, dat, rfl⟩ := extUnivFor_is_extTy hU
    exact ext_inhab_of_extTy
      (fun h => SuperSem.fn A B (ih1.2.1 h) (ih2.2.1 h))
      (fun X Y h => SubUnivSem.fn A B (ih1.2.2.1 X Y h) (ih2.2.2.1 X Y h))
      (fun h => MahloSem.fn A B (ih1.2.2.2.1 h) (ih2.2.2.2.1 h))
      (fun F h => SubMahloSem.fn A B (ih1.2.2.2.2.1 F h) (ih2.2.2.2.2.1 F h))
      (fun h => Pi3Sem.fn A B (ih1.2.2.2.2.2.1 h) (ih2.2.2.2.2.2.1 h))
      (fun h => by
        rcases hU with ⟨e, _⟩ | ⟨_, _, e, _⟩ | ⟨e, _⟩ | ⟨_, e, _⟩ | ⟨e, _⟩ | ⟨_, rfl⟩ |
          ⟨_, e, _⟩ | ⟨_, e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩
        all_goals first | exact absurd rfl hne | exact False.elim (extTy_ne_of_tag (by decide) (e.symm.trans h)))
  | univ_w fl req U A B k p1 p2 _ hU hne _ _ _ _ ih1 ih2 =>
    obtain ⟨tag, dat, rfl⟩ := extUnivFor_is_extTy hU
    exact ext_inhab_of_extTy
      (fun h => SuperSem.w A B (ih1.2.1 h) (ih2.2.1 h))
      (fun X Y h => SubUnivSem.w A B (ih1.2.2.1 X Y h) (ih2.2.2.1 X Y h))
      (fun h => MahloSem.w A B (ih1.2.2.2.1 h) (ih2.2.2.2.1 h))
      (fun F h => SubMahloSem.w A B (ih1.2.2.2.2.1 F h) (ih2.2.2.2.2.1 F h))
      (fun h => Pi3Sem.w A B (ih1.2.2.2.2.2.1 h) (ih2.2.2.2.2.2.1 h))
      (fun h => by
        rcases hU with ⟨e, _⟩ | ⟨_, _, e, _⟩ | ⟨e, _⟩ | ⟨_, e, _⟩ | ⟨e, _⟩ | ⟨_, rfl⟩ |
          ⟨_, e, _⟩ | ⟨_, e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩ | ⟨e, _⟩
        all_goals first | exact absurd rfl hne | exact False.elim (extTy_ne_of_tag (by decide) (e.symm.trans h)))
  | super_univ fl j k _ =>
    exact ext_inhab_of_extTy (fun _ => SuperSem.univ j)
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | super_subuniv fl A B k p1 p2 _ _ _ _ _ ih1 ih2 =>
    exact ext_inhab_of_extTy (fun _ => SuperSem.subuniv A B (ih1.2.1 rfl) (ih2.2.1 rfl))
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | subuniv_seed_l fl A B k _ =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun A' B' e => by
        have ⟨_, hd⟩ := extTy_inj e; injection hd with hA hB; subst hA; subst hB
        exact SubUnivSem.seedL)
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | subuniv_seed_r fl A B k _ =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun A' B' e => by
        have ⟨_, hd⟩ := extTy_inj e; injection hd with hA hB; subst hA; subst hB
        exact SubUnivSem.seedR)
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | mahlo_lower fl X k _ hl =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ => MahloSem.lower X hl)
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | mahlo_subuniv fl A B k p1 p2 _ _ _ _ _ ih1 ih2 =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ => MahloSem.subuniv A B (ih1.2.2.2.1 rfl) (ih2.2.2.2.1 rfl))
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | mahlo_submahlo fl F k p1 _ _ _ _ =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ => MahloSem.submahlo F)
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | submahlo_lower fl F X k _ hl =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun F' e => by have ⟨_, hF⟩ := extTy_inj e; subst hF; exact SubMahloSem.lower X hl)
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | submahlo_reflect fl F X Y k p1 _ hev _ _ ih =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun F' e => by
        have ⟨_, hF⟩ := extTy_inj e; subst hF
        exact SubMahloSem.reflect X Y (ih.2.2.2.2.1 F rfl) hev)
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | pi3_lower fl X k _ hl =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ => Pi3Sem.lower X hl)
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | pi3_subuniv fl A B k p1 p2 _ _ _ _ _ ih1 ih2 =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ => Pi3Sem.subuniv A B (ih1.2.2.2.2.2.1 rfl) (ih2.2.2.2.2.2.1 rfl))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | pi3_submahlo fl F k p1 _ _ _ _ =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ => Pi3Sem.submahlo F)
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
  | impred_forall fl A B k p1 _ hA _ _ ih =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ => IPropSem.fn A B hA (ih.2.2.2.2.2.2 rfl))
  | impred_poly_ty fl k _ =>
    exact ext_inhab_of_extTy (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun e => False.elim (extTy_ne_of_tag (by decide) e))
      (fun _ => IPropSem.polyId)
  | classical_lower _ _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | classical_cumul _ _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | classical_lem _ _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | tg_seed _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | tg_lower _ _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | tg_cumul _ _ _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | lc_mahlo_lower _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | lc_mahlo_groth _ _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | meas_lower _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | meas_groth _ _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | woodin_lower _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | woodin_groth _ _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | vopenka_lower _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))
  | vopenka_groth _ _ _ _ hreq => exact False.elim (Nat.not_le_of_gt (by decide) (Nat.le_trans hreq hle))

theorem extUncondProofs : ExtUncondSpec where
  ext_not_pred := extTy_not_pred
  ext_ne_univ  := extTy_ne_univ
  sound_uncond := power_uncond_sound
  no_empty_uncond := fun tier fuel v pf hle hacc =>
    K_eval_false_absurd ((power_uncond_sound tier fuel tEmpty v pf hle hacc).1 0 _ tEmpty_tySem)
  no_unit_to_empty := fun tier fuel f pf hle hacc => by
    have hTy : TySem 0 (tFn tUnit tEmpty)
        (fun g => ∀ a, EvalsTo tUnit a tTrue → ∃ y, EvalsTo g a y ∧ EvalsTo tEmpty y tTrue) :=
      TySemLevel.pi tUnit (Tree.fork Tree.leaf tEmpty) _ (fun _ y => EvalsTo tEmpty y tTrue)
        tUnit_tySem (fun a _ => ⟨tEmpty, evals_K tEmpty a⟩)
        (fun a B _ he => by rw [evalsTo_det he (evals_K tEmpty a)]; exact tEmpty_tySem)
    have hf := (power_uncond_sound tier fuel (tFn tUnit tEmpty) f pf hle hacc).1 0 _ hTy
    obtain ⟨y, _, hy⟩ := hf Tree.leaf (is_leaf_l1 Tree.leaf)
    exact K_eval_false_absurd hy
  no_false_eq := fun tier fuel v pf hle hacc =>
    Tree.noConfusion ((power_uncond_sound tier fuel _ v pf hle hacc).1 0 _ (TySemLevel.eq (natToTree 0) (natToTree 1))).2
  no_self_super := fun tier fuel pf hle hacc =>
    superSem_no_self ((power_uncond_sound tier fuel tSuperUniv tSuperUniv pf hle hacc).2.1 rfl)
  no_self_mahlo := fun tier fuel pf hle hacc =>
    mahloSem_no_self ((power_uncond_sound tier fuel tMahlo tMahlo pf hle hacc).2.2.2.1 rfl)
  no_self_pi3 := fun tier fuel pf hle hacc =>
    pi3Sem_no_self ((power_uncond_sound tier fuel tPi3Univ tPi3Univ pf hle hacc).2.2.2.2.2.1 rfl)
  no_self_iprop := fun tier fuel pf hle hacc =>
    ipropSem_no_self ((power_uncond_sound tier fuel tIProp tIProp pf hle hacc).2.2.2.2.2.2 rfl)
  no_super_in_type0 := fun tier fuel pf hle hacc => by
    have hTy : TySem 1 (tUniv 0) (IsTyUpto 1 0) := TySemLevel.univ 0 (Nat.lt_succ_self 0)
    have h1 := (power_uncond_sound tier fuel (tUniv 0) tSuperUniv pf hle hacc).1 1 _ hTy
    obtain ⟨P, hP⟩ := (isTyUpto_lt (Nat.lt_succ_self 0)).1 h1
    exact extTy_not_tySem 1 Tree.leaf hP

-- ================================================================
-- 4. Full 10-Tier Monotonicity & Strict Separation
-- ================================================================

theorem power_monotone : ∀ t1 t2 fuel T v pf,
    PowerTier.le t1 t2 → PowerAccepts t1 fuel T v pf → PowerAccepts t2 fuel T v pf := by
  intro t1 t2 fuel T v pf hle hacc
  induction hacc with
  | core fl T v pf hev => exact PowerAccepts.core fl T v pf hev
  | univ_pred fl req U v k hreq hp hU => exact PowerAccepts.univ_pred fl req U v k (Nat.le_trans hreq hle) hp hU
  | univ_eq fl req U a b k hreq hU => exact PowerAccepts.univ_eq fl req U a b k (Nat.le_trans hreq hle) hU
  | univ_pair fl req U A B k p1 p2 hreq hU h1 h2 _ _ ih1 ih2 =>
    exact PowerAccepts.univ_pair fl req U A B k p1 p2 (Nat.le_trans hreq hle) hU h1 h2 ih1 ih2
  | univ_fn fl req U A B k p1 p2 hreq hU hne h1 h2 _ _ ih1 ih2 =>
    exact PowerAccepts.univ_fn fl req U A B k p1 p2 (Nat.le_trans hreq hle) hU hne h1 h2 ih1 ih2
  | univ_w fl req U A B k p1 p2 hreq hU hne h1 h2 _ _ ih1 ih2 =>
    exact PowerAccepts.univ_w fl req U A B k p1 p2 (Nat.le_trans hreq hle) hU hne h1 h2 ih1 ih2
  | super_univ fl j k hreq => exact PowerAccepts.super_univ fl j k (Nat.le_trans hreq hle)
  | super_subuniv fl A B k p1 p2 hreq h1 h2 _ _ ih1 ih2 =>
    exact PowerAccepts.super_subuniv fl A B k p1 p2 (Nat.le_trans hreq hle) h1 h2 ih1 ih2
  | subuniv_seed_l fl A B k hreq => exact PowerAccepts.subuniv_seed_l fl A B k (Nat.le_trans hreq hle)
  | subuniv_seed_r fl A B k hreq => exact PowerAccepts.subuniv_seed_r fl A B k (Nat.le_trans hreq hle)
  | mahlo_lower fl X k hreq hl => exact PowerAccepts.mahlo_lower fl X k (Nat.le_trans hreq hle) hl
  | mahlo_subuniv fl A B k p1 p2 hreq h1 h2 _ _ ih1 ih2 =>
    exact PowerAccepts.mahlo_subuniv fl A B k p1 p2 (Nat.le_trans hreq hle) h1 h2 ih1 ih2
  | mahlo_submahlo fl F k p1 hreq h1 _ ih1 =>
    exact PowerAccepts.mahlo_submahlo fl F k p1 (Nat.le_trans hreq hle) h1 ih1
  | submahlo_lower fl F X k hreq hl => exact PowerAccepts.submahlo_lower fl F X k (Nat.le_trans hreq hle) hl
  | submahlo_reflect fl F X Y k p1 hreq hev h1 _ ih1 =>
    exact PowerAccepts.submahlo_reflect fl F X Y k p1 (Nat.le_trans hreq hle) hev h1 ih1
  | pi3_lower fl X k hreq hl => exact PowerAccepts.pi3_lower fl X k (Nat.le_trans hreq hle) hl
  | pi3_subuniv fl A B k p1 p2 hreq h1 h2 _ _ ih1 ih2 =>
    exact PowerAccepts.pi3_subuniv fl A B k p1 p2 (Nat.le_trans hreq hle) h1 h2 ih1 ih2
  | pi3_submahlo fl F k p1 hreq h1 _ ih1 =>
    exact PowerAccepts.pi3_submahlo fl F k p1 (Nat.le_trans hreq hle) h1 ih1
  | impred_forall fl A B k p1 hreq hA h1 _ ih1 =>
    exact PowerAccepts.impred_forall fl A B k p1 (Nat.le_trans hreq hle) hA h1 ih1
  | impred_poly_ty fl k hreq => exact PowerAccepts.impred_poly_ty fl k (Nat.le_trans hreq hle)
  | classical_lower fl j X k hreq hl => exact PowerAccepts.classical_lower fl j X k (Nat.le_trans hreq hle) hl
  | classical_cumul fl i j k hreq hij => exact PowerAccepts.classical_cumul fl i j k (Nat.le_trans hreq hle) hij
  | classical_lem fl P k p1 hreq h1 _ ih1 => exact PowerAccepts.classical_lem fl P k p1 (Nat.le_trans hreq hle) h1 ih1
  | tg_seed fl X k hreq hX => exact PowerAccepts.tg_seed fl X k (Nat.le_trans hreq hle) hX
  | tg_lower fl X v k hreq hl => exact PowerAccepts.tg_lower fl X v k (Nat.le_trans hreq hle) hl
  | tg_cumul fl Y v k p1 hreq h1 _ ih1 => exact PowerAccepts.tg_cumul fl Y v k p1 (Nat.le_trans hreq hle) h1 ih1
  | lc_mahlo_lower fl X k hreq hl => exact PowerAccepts.lc_mahlo_lower fl X k (Nat.le_trans hreq hle) hl
  | lc_mahlo_groth fl X k p1 hreq h1 _ ih1 => exact PowerAccepts.lc_mahlo_groth fl X k p1 (Nat.le_trans hreq hle) h1 ih1
  | meas_lower fl X k hreq hl => exact PowerAccepts.meas_lower fl X k (Nat.le_trans hreq hle) hl
  | meas_groth fl X k p1 hreq h1 _ ih1 => exact PowerAccepts.meas_groth fl X k p1 (Nat.le_trans hreq hle) h1 ih1
  | woodin_lower fl X k hreq hl => exact PowerAccepts.woodin_lower fl X k (Nat.le_trans hreq hle) hl
  | woodin_groth fl X k p1 hreq h1 _ ih1 => exact PowerAccepts.woodin_groth fl X k p1 (Nat.le_trans hreq hle) h1 ih1
  | vopenka_lower fl X k hreq hl => exact PowerAccepts.vopenka_lower fl X k (Nat.le_trans hreq hle) hl
  | vopenka_groth fl X k p1 hreq h1 _ ih1 => exact PowerAccepts.vopenka_groth fl X k p1 (Nat.le_trans hreq hle) h1 ih1

private theorem extOp_inj_tag {a b : Nat} {d1 d2 k1 k2 : Tree}
    (h : tExtOp a d1 k1 = tExtOp b d2 k2) : a = b := by
  unfold tExtOp at h
  injection h with _ hR
  injection hR with hO _
  injection hO with hS _
  injection hS with hN
  exact natToTree_inj hN

theorem power_accepts_extOp_ge {tier : PowerTier} {T v : Tree} {n opTag : Nat} {dat k : Tree}
    (hacc : PowerAccepts tier n T v (tExtOp opTag dat k))
    (hExt : ∃ tag d, T = tExtTy tag d) : opTag ≤ tierRank tier := by
  generalize hpf : tExtOp opTag dat k = pf at hacc
  cases hacc with
  | core _ _ _ _ hev =>
    obtain ⟨tag, d, rfl⟩ := hExt
    exact False.elim (H_FULL_never_extTy hev)
  | univ_pred _ req _ _ _ hreq _ _ => exact extOp_inj_tag hpf ▸ hreq
  | univ_eq _ req _ _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | univ_pair _ req _ _ _ _ _ _ hreq _ _ _ _ _ => exact extOp_inj_tag hpf ▸ hreq
  | univ_fn _ req _ _ _ _ _ _ hreq _ _ _ _ _ _ => exact extOp_inj_tag hpf ▸ hreq
  | univ_w _ req _ _ _ _ _ _ hreq _ _ _ _ _ _ => exact extOp_inj_tag hpf ▸ hreq
  | super_univ _ _ _ hreq => exact extOp_inj_tag hpf ▸ hreq
  | super_subuniv _ _ _ _ _ _ hreq _ _ _ _ => exact extOp_inj_tag hpf ▸ hreq
  | subuniv_seed_l _ _ _ _ hreq => exact extOp_inj_tag hpf ▸ hreq
  | subuniv_seed_r _ _ _ _ hreq => exact extOp_inj_tag hpf ▸ hreq
  | mahlo_lower _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | mahlo_subuniv _ _ _ _ _ _ hreq _ _ _ _ => exact extOp_inj_tag hpf ▸ hreq
  | mahlo_submahlo _ _ _ _ hreq _ _ => exact extOp_inj_tag hpf ▸ hreq
  | submahlo_lower _ _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | submahlo_reflect _ _ _ _ _ _ hreq _ _ _ => exact extOp_inj_tag hpf ▸ hreq
  | pi3_lower _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | pi3_subuniv _ _ _ _ _ _ hreq _ _ _ _ => exact extOp_inj_tag hpf ▸ hreq
  | pi3_submahlo _ _ _ _ hreq _ _ => exact extOp_inj_tag hpf ▸ hreq
  | impred_forall _ _ _ _ _ hreq _ _ _ => exact extOp_inj_tag hpf ▸ hreq
  | impred_poly_ty _ _ hreq => exact extOp_inj_tag hpf ▸ hreq
  | classical_lower _ _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | classical_cumul _ _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | classical_lem _ _ _ _ hreq _ _ => exact extOp_inj_tag hpf ▸ hreq
  | tg_seed _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | tg_lower _ _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | tg_cumul _ _ _ _ _ hreq _ _ => exact extOp_inj_tag hpf ▸ hreq
  | lc_mahlo_lower _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | lc_mahlo_groth _ _ _ _ hreq _ _ => exact extOp_inj_tag hpf ▸ hreq
  | meas_lower _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | meas_groth _ _ _ _ hreq _ _ => exact extOp_inj_tag hpf ▸ hreq
  | woodin_lower _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | woodin_groth _ _ _ _ hreq _ _ => exact extOp_inj_tag hpf ▸ hreq
  | vopenka_lower _ _ _ hreq _ => exact extOp_inj_tag hpf ▸ hreq
  | vopenka_groth _ _ _ _ hreq _ _ => exact extOp_inj_tag hpf ▸ hreq

theorem power_strict_sep : ∀ t1 t2,
    tierRank t1 < tierRank t2 →
    ∃ fuel T v pf, PowerAccepts t2 fuel T v pf ∧ ¬ PowerAccepts t1 fuel T v pf := by
  intro t1 t2 hlt
  cases t2 with
  | pSuper => exact False.elim (Nat.not_lt_zero _ hlt)
  | pMahlo =>
    refine ⟨1, tMahlo, tSuperUniv, tExtOp 1 (natToTree 16) Tree.leaf,
      PowerAccepts.mahlo_lower 0 tSuperUniv Tree.leaf (Nat.le_refl _) (Or.inr rfl), ?_⟩
    intro h1; exact Nat.not_le_of_gt hlt (power_accepts_extOp_ge h1 ⟨3, Tree.leaf, rfl⟩)
  | pPi3 =>
    refine ⟨1, tPi3Univ, tMahlo, tExtOp 2 (natToTree 16) Tree.leaf,
      PowerAccepts.pi3_lower 0 tMahlo Tree.leaf (Nat.le_refl _) (Or.inr rfl), ?_⟩
    intro h1; exact Nat.not_le_of_gt hlt (power_accepts_extOp_ge h1 ⟨4, Tree.leaf, rfl⟩)
  | pImpred =>
    refine ⟨1, tIProp, tPolyIdTy, tExtOp 3 (natToTree 11) Tree.leaf,
      PowerAccepts.impred_poly_ty 0 Tree.leaf (Nat.le_refl _), ?_⟩
    intro h1; exact Nat.not_le_of_gt hlt (power_accepts_extOp_ge h1 ⟨5, Tree.leaf, rfl⟩)
  | pClassical =>
    refine ⟨1, tSetUniv 0, tIProp, tExtOp 4 (natToTree 16) Tree.leaf,
      PowerAccepts.classical_lower 0 0 tIProp Tree.leaf (Nat.le_refl _) (Or.inr rfl), ?_⟩
    intro h1; exact Nat.not_le_of_gt hlt (power_accepts_extOp_ge h1 ⟨6, natToTree 0, rfl⟩)
  | pTG =>
    refine ⟨1, tGrothUniv (tSetUniv 0), tSetUniv 0, tExtOp 5 (natToTree 14) Tree.leaf,
      PowerAccepts.tg_seed 0 (tSetUniv 0) Tree.leaf (Nat.le_refl _) (Or.inl (Or.inr ⟨0, rfl⟩)), ?_⟩
    intro h1; exact Nat.not_le_of_gt hlt (power_accepts_extOp_ge h1 ⟨7, tSetUniv 0, rfl⟩)
  | pLCMahlo =>
    refine ⟨1, tBigMahlo, tSetUniv 0, tExtOp 6 (natToTree 16) Tree.leaf,
      PowerAccepts.lc_mahlo_lower 0 (tSetUniv 0) Tree.leaf (Nat.le_refl _) (Or.inr ⟨0, rfl⟩), ?_⟩
    intro h1; exact Nat.not_le_of_gt hlt (power_accepts_extOp_ge h1 ⟨8, Tree.leaf, rfl⟩)
  | pMeas =>
    refine ⟨1, tMeasUniv, tBigMahlo, tExtOp 7 (natToTree 16) Tree.leaf,
      PowerAccepts.meas_lower 0 tBigMahlo Tree.leaf (Nat.le_refl _) (Or.inr rfl), ?_⟩
    intro h1; exact Nat.not_le_of_gt hlt (power_accepts_extOp_ge h1 ⟨9, Tree.leaf, rfl⟩)
  | pWoodin =>
    refine ⟨1, tWoodinUniv, tMeasUniv, tExtOp 8 (natToTree 16) Tree.leaf,
      PowerAccepts.woodin_lower 0 tMeasUniv Tree.leaf (Nat.le_refl _) (Or.inr rfl), ?_⟩
    intro h1; exact Nat.not_le_of_gt hlt (power_accepts_extOp_ge h1 ⟨10, Tree.leaf, rfl⟩)
  | pVopenka =>
    refine ⟨1, tVopenkaUniv, tWoodinUniv, tExtOp 9 (natToTree 16) Tree.leaf,
      PowerAccepts.vopenka_lower 0 tWoodinUniv Tree.leaf (Nat.le_refl _) (Or.inr rfl), ?_⟩
    intro h1; exact Nat.not_le_of_gt hlt (power_accepts_extOp_ge h1 ⟨11, Tree.leaf, rfl⟩)

-- ================================================================
-- 5. Relative Soundness of Classical & Large-Cardinal Tiers (0 Axioms)
-- ================================================================

private theorem tFn_unit_empty_ne_lem (P : Tree) :
    tFn (tFn (tFn P tEmpty) tEmpty) P ≠ tFn tUnit tEmpty := by
  intro h
  unfold tFn tPi at h
  injection h with _ hR
  injection hR with _ hP
  injection hP with hDom _
  cases hDom

theorem relSound_all (tier : PowerTier) : RelSound tier where
  no_empty := by
    intro fuel v pf hacc
    generalize hT : tEmpty = T at hacc
    cases hacc with
    | core _ _ _ _ hev => subst hT; exact no_empty_proved KernelTree.t_H_FULL fuel v pf valid_H_FULL hev
    | univ_pred _ _ U _ _ _ _ hU =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_tEmpty tag dat (hE.symm.trans hT.symm)
    | univ_eq _ _ U _ _ _ _ hU =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_tEmpty tag dat (hE.symm.trans hT.symm)
    | univ_pair _ _ U _ _ _ _ _ _ hU _ _ _ _ =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_tEmpty tag dat (hE.symm.trans hT.symm)
    | univ_fn _ _ U _ _ _ _ _ _ hU _ _ _ _ _ =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_tEmpty tag dat (hE.symm.trans hT.symm)
    | univ_w _ _ U _ _ _ _ _ _ hU _ _ _ _ _ =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_tEmpty tag dat (hE.symm.trans hT.symm)
    | classical_lem _ P _ _ _ _ _ => cases hT
    | _ => exact extTy_ne_tEmpty _ _ hT.symm
  no_unit_to_empty := by
    intro fuel f pf hacc
    generalize hT : tFn tUnit tEmpty = T at hacc
    cases hacc with
    | core _ _ _ _ hev => subst hT; exact no_unit_to_empty_proved KernelTree.t_H_FULL fuel f pf valid_H_FULL hev
    | univ_pred _ _ U _ _ _ _ hU =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_pi tag dat _ _ (hE.symm.trans hT.symm)
    | univ_eq _ _ U _ _ _ _ hU =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_pi tag dat _ _ (hE.symm.trans hT.symm)
    | univ_pair _ _ U _ _ _ _ _ _ hU _ _ _ _ =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_pi tag dat _ _ (hE.symm.trans hT.symm)
    | univ_fn _ _ U _ _ _ _ _ _ hU _ _ _ _ _ =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_pi tag dat _ _ (hE.symm.trans hT.symm)
    | univ_w _ _ U _ _ _ _ _ _ hU _ _ _ _ _ =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_pi tag dat _ _ (hE.symm.trans hT.symm)
    | classical_lem _ P _ _ _ _ _ => exact tFn_unit_empty_ne_lem P hT.symm
    | _ => exact extTy_ne_pi _ _ _ _ hT.symm
  no_false_eq := by
    intro fuel v pf hacc
    generalize hT : tEq (natToTree 0) (natToTree 1) = T at hacc
    cases hacc with
    | core _ _ _ _ hev => subst hT; exact no_false_eq_proved KernelTree.t_H_FULL fuel v pf valid_H_FULL hev
    | univ_pred _ _ U _ _ _ _ hU =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_eq tag dat _ _ (hE.symm.trans hT.symm)
    | univ_eq _ _ U _ _ _ _ hU =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_eq tag dat _ _ (hE.symm.trans hT.symm)
    | univ_pair _ _ U _ _ _ _ _ _ hU _ _ _ _ =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_eq tag dat _ _ (hE.symm.trans hT.symm)
    | univ_fn _ _ U _ _ _ _ _ _ hU _ _ _ _ _ =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_eq tag dat _ _ (hE.symm.trans hT.symm)
    | univ_w _ _ U _ _ _ _ _ _ hU _ _ _ _ _ =>
      obtain ⟨tag, dat, hE⟩ := extUnivFor_is_extTy hU
      exact extTy_ne_eq tag dat _ _ (hE.symm.trans hT.symm)
    | classical_lem _ P _ _ _ _ _ =>
      unfold tFn tPi tEq at hT; injection hT with hL _; injection hL with hH
      exact t_Eq_h_ne_t_Pi_h hH
    | _ => exact extTy_ne_eq _ _ _ _ hT.symm

/-- Relative semantic interpretation of `H_CLASSICAL` inside any `OmegaInaccModel`. -/
theorem classical_set_in (M : OmegaInaccModel) {fuel T v pf}
    (hacc : PowerAccepts .pClassical fuel T v pf) :
    ∀ j, T = tSetUniv j → M.SetUnivIn j v := by
  induction hacc with
  | core _ _ _ _ hev => intro j hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
  | univ_pred _ _ U v _ _ hp _ => intro j hU; subst hU; exact M.set_pred j v hp
  | univ_eq _ _ U a b _ _ _ => intro j hU; subst hU; exact M.set_eq j a b
  | univ_pair _ _ U A B _ _ _ _ _ _ _ _ _ ih1 ih2 => intro j hU; exact M.set_pair j A B (ih1 j hU) (ih2 j hU)
  | univ_fn _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro j hU; exact M.set_fn j A B (ih1 j hU) (ih2 j hU)
  | univ_w _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro j hU; exact M.set_w j A B (ih1 j hU) (ih2 j hU)
  | classical_lower _ j X _ _ hl =>
    intro j' hU; have ⟨_, hd⟩ := extTy_inj hU; have ej := natToTree_inj hd; subst ej; exact M.set_lower j X hl
  | classical_cumul _ i j _ _ hij =>
    intro j' hU; have ⟨_, hd⟩ := extTy_inj hU; have ej := natToTree_inj hd; subst ej; exact M.set_cumul i j hij
  | classical_lem _ P _ _ _ _ _ => intro j hU; exact False.elim (extTy_ne_pi 6 (natToTree j) _ _ hU.symm)
  | _ =>
    intro j hU
    first
      | exact False.elim (extTy_ne_of_tag (by decide) hU)
      | exact False.elim (Nat.not_le_of_gt (by decide) (by assumption))

/-- Relative semantic interpretation of `H_TG` inside any `TGModel`. -/
theorem tg_groth_in (M : TGModel) {fuel T v pf}
    (hacc : PowerAccepts .pTG fuel T v pf) :
    ∀ X, T = tGrothUniv X → M.GrothIn X v := by
  induction hacc with
  | core _ _ _ _ hev => intro X hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
  | univ_pred _ _ U v _ _ hp _ => intro X hU; subst hU; exact M.groth_pred X v hp
  | univ_eq _ _ U a b _ _ _ => intro X hU; subst hU; exact M.groth_eq X a b
  | univ_pair _ _ U A B _ _ _ _ _ _ _ _ _ ih1 ih2 => intro X hU; exact M.groth_pair X A B (ih1 X hU) (ih2 X hU)
  | univ_fn _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro X hU; exact M.groth_fn X A B (ih1 X hU) (ih2 X hU)
  | univ_w _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro X hU; exact M.groth_w X A B (ih1 X hU) (ih2 X hU)
  | tg_seed _ X _ _ hX => intro X' hU; have ⟨_, e⟩ := extTy_inj hU; subst e; exact M.groth_seed X hX
  | tg_lower _ X v _ _ hl => intro X' hU; have ⟨_, e⟩ := extTy_inj hU; subst e; exact M.groth_lower X v hl
  | tg_cumul _ Y v _ _ _ _ _ ih =>
    intro X' hU; have ⟨_, e⟩ := extTy_inj hU; subst e; exact M.groth_cumul Y v (ih Y rfl)
  | classical_lem _ P _ _ _ _ _ => intro X hU; exact False.elim (extTy_ne_pi 7 X _ _ hU.symm)
  | _ =>
    intro X hU
    first
      | exact False.elim (extTy_ne_of_tag (by decide) hU)
      | exact False.elim (Nat.not_le_of_gt (by decide) (by assumption))

/-- Relative semantic interpretation of `H_LC_MAHLO` inside any `ClassicalMahloModel`. -/
theorem lc_mahlo_in (M : ClassicalMahloModel) {fuel T v pf}
    (hacc : PowerAccepts .pLCMahlo fuel T v pf) :
    T = tBigMahlo → M.BigMahloIn v := by
  induction hacc with
  | core _ _ _ _ hev => intro hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
  | univ_pred _ _ U v _ _ hp _ => intro hU; subst hU; exact M.bm_pred v hp
  | univ_eq _ _ U a b _ _ _ => intro hU; subst hU; exact M.bm_eq a b
  | univ_pair _ _ U A B _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.bm_pair A B (ih1 hU) (ih2 hU)
  | univ_fn _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.bm_fn A B (ih1 hU) (ih2 hU)
  | univ_w _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.bm_w A B (ih1 hU) (ih2 hU)
  | lc_mahlo_lower _ X _ _ hl => intro _; exact M.bm_lower X hl
  | lc_mahlo_groth _ X _ _ _ _ _ ih => intro _; exact M.bm_groth X (ih rfl)
  | classical_lem _ P _ _ _ _ _ => intro hU; exact False.elim (extTy_ne_pi 8 Tree.leaf _ _ hU.symm)
  | _ =>
    intro hU
    first
      | exact False.elim (extTy_ne_of_tag (by decide) hU)
      | exact False.elim (Nat.not_le_of_gt (by decide) (by assumption))

/-- Relative semantic interpretation of `H_MEAS` inside any `MeasurableModel`. -/
theorem meas_in (M : MeasurableModel) {fuel T v pf}
    (hacc : PowerAccepts .pMeas fuel T v pf) :
    T = tMeasUniv → M.MeasIn v := by
  induction hacc with
  | core _ _ _ _ hev => intro hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
  | univ_pred _ _ U v _ _ hp _ => intro hU; subst hU; exact M.meas_pred v hp
  | univ_eq _ _ U a b _ _ _ => intro hU; subst hU; exact M.meas_eq a b
  | univ_pair _ _ U A B _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.meas_pair A B (ih1 hU) (ih2 hU)
  | univ_fn _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.meas_fn A B (ih1 hU) (ih2 hU)
  | univ_w _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.meas_w A B (ih1 hU) (ih2 hU)
  | meas_lower _ X _ _ hl => intro _; exact M.meas_lower X hl
  | meas_groth _ X _ _ _ _ _ ih => intro _; exact M.meas_groth X (ih rfl)
  | classical_lem _ P _ _ _ _ _ => intro hU; exact False.elim (extTy_ne_pi 9 Tree.leaf _ _ hU.symm)
  | _ =>
    intro hU
    first
      | exact False.elim (extTy_ne_of_tag (by decide) hU)
      | exact False.elim (Nat.not_le_of_gt (by decide) (by assumption))

/-- Relative semantic interpretation of `H_WOODIN` inside any `WoodinModel`. -/
theorem woodin_in (M : WoodinModel) {fuel T v pf}
    (hacc : PowerAccepts .pWoodin fuel T v pf) :
    T = tWoodinUniv → M.WoodinIn v := by
  induction hacc with
  | core _ _ _ _ hev => intro hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
  | univ_pred _ _ U v _ _ hp _ => intro hU; subst hU; exact M.woodin_pred v hp
  | univ_eq _ _ U a b _ _ _ => intro hU; subst hU; exact M.woodin_eq a b
  | univ_pair _ _ U A B _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.woodin_pair A B (ih1 hU) (ih2 hU)
  | univ_fn _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.woodin_fn A B (ih1 hU) (ih2 hU)
  | univ_w _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.woodin_w A B (ih1 hU) (ih2 hU)
  | woodin_lower _ X _ _ hl => intro _; exact M.woodin_lower X hl
  | woodin_groth _ X _ _ _ _ _ ih => intro _; exact M.woodin_groth X (ih rfl)
  | classical_lem _ P _ _ _ _ _ => intro hU; exact False.elim (extTy_ne_pi 10 Tree.leaf _ _ hU.symm)
  | _ =>
    intro hU
    first
      | exact False.elim (extTy_ne_of_tag (by decide) hU)
      | exact False.elim (Nat.not_le_of_gt (by decide) (by assumption))

/-- Relative semantic interpretation of `H_VOPENKA` inside any `VopenkaModel`. -/
theorem vopenka_in (M : VopenkaModel) {fuel T v pf}
    (hacc : PowerAccepts .pVopenka fuel T v pf) :
    T = tVopenkaUniv → M.VopenkaIn v := by
  induction hacc with
  | core _ _ _ _ hev => intro hT; subst hT; exact False.elim (H_FULL_never_extTy hev)
  | univ_pred _ _ U v _ _ hp _ => intro hU; subst hU; exact M.vopenka_pred v hp
  | univ_eq _ _ U a b _ _ _ => intro hU; subst hU; exact M.vopenka_eq a b
  | univ_pair _ _ U A B _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.vopenka_pair A B (ih1 hU) (ih2 hU)
  | univ_fn _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.vopenka_fn A B (ih1 hU) (ih2 hU)
  | univ_w _ _ U A B _ _ _ _ _ _ _ _ _ _ ih1 ih2 => intro hU; exact M.vopenka_w A B (ih1 hU) (ih2 hU)
  | vopenka_lower _ X _ _ hl => intro _; exact M.vopenka_lower X hl
  | vopenka_groth _ X _ _ _ _ _ ih => intro _; exact M.vopenka_groth X (ih rfl)
  | classical_lem _ P _ _ _ _ _ => intro hU; exact False.elim (extTy_ne_pi 11 Tree.leaf _ _ hU.symm)
  | _ =>
    intro hU
    first
      | exact False.elim (extTy_ne_of_tag (by decide) hU)
      | exact False.elim (Nat.not_le_of_gt (by decide) (by assumption))

theorem extRelProofs : ExtRelSpec where
  monotone        := power_monotone
  strict_sep      := power_strict_sep
  sound_classical := fun M => ⟨relSound_all .pClassical, fun _ k _ h => M.no_self k (classical_set_in M h k rfl)⟩
  sound_tg        := fun M => ⟨relSound_all .pTG, fun _ X _ h => M.no_groth_self X (tg_groth_in M h X rfl)⟩
  sound_lc_mahlo  := fun M => ⟨relSound_all .pLCMahlo, fun _ _ h => M.no_bm_self (lc_mahlo_in M h rfl)⟩
  sound_meas      := fun M => ⟨relSound_all .pMeas, fun _ _ h => M.no_meas_self (meas_in M h rfl)⟩
  sound_woodin    := fun M => ⟨relSound_all .pWoodin, fun _ _ h => M.no_woodin_self (woodin_in M h rfl)⟩
  sound_vopenka   := fun M => ⟨relSound_all .pVopenka, fun _ _ h => M.no_vopenka_self (vopenka_in M h rfl)⟩

#print axioms extUncondProofs
#print axioms extRelProofs

end DispCore
