/-
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Proofs of `BSpec` (Lean 4)
  ====================================================================================
  Every statement of `Spec.lean`, proved with zero `sorry` and zero axioms
  beyond Lean's `propext` / `Quot.sound`.
-/
import Tree
import KernelTree
import Lift
import KernelLift
import Spec
import Sem
import Model
import Sound

namespace DispCore
open KernelTree KernelLift

-- ================================================================
-- 1. `b_as(T, f)` behaves as `f`
-- ================================================================

theorem b_as_identity_proved :
    ∀ T f cut x v,
      EvalsTo2 KernelTree.t_b_as T f cut →
      (EvalsTo cut x v ↔ EvalsTo f x v) := by
  intro T f cut x v hcut
  obtain ⟨r1, hr1, hr2⟩ := hcut
  have heq1 : r1 = b_as_c1 T := evalsTo_det hr1 (b_as_l1 T)
  subst heq1
  have hcut_eq : cut = Tree.fork (Tree.stem KernelTree.t_b_as_apply) (Tree.fork Tree.leaf (Tree.fork T f)) :=
    evalsTo_det hr2 (b_as_l2 T f)
  subst hcut_eq
  unfold EvalsTo mStart
  have h1 : mStep (Machine.run (Tree.fork (Tree.stem KernelTree.t_b_as_apply) (Tree.fork Tree.leaf (Tree.fork T f))) x []) =
      Machine.run KernelTree.t_b_as_apply x [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x] := rfl
  have h2 : mStep (Machine.run KernelTree.t_b_as_apply x [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) =
      Machine.run (Tree.stem Tree.leaf) x
        [Frame.res (Tree.stem (Tree.stem KernelTree.t_pair_snd)), Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x] := rfl
  have h3 : mSettle (Machine.run (Tree.stem Tree.leaf) x
        [Frame.res (Tree.stem (Tree.stem KernelTree.t_pair_snd)), Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) =
      Machine.run (Tree.fork (Tree.stem KernelTree.t_pair_snd) (Tree.fork Tree.leaf x)) (Tree.fork T f) [] := by
    rw [mSettle_stem]
    change mSettle (Machine.run (Tree.stem (Tree.stem KernelTree.t_pair_snd)) (Tree.fork Tree.leaf x)
      [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) = _
    rw [mSettle_stem]
    exact mSettle_fork _ _ _ _
  have h4 : mStep (Machine.run (Tree.fork (Tree.stem KernelTree.t_pair_snd) (Tree.fork Tree.leaf x)) (Tree.fork T f) []) =
      Machine.run KernelTree.t_pair_snd (Tree.fork T f) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  have h5 : mStep (Machine.run KernelTree.t_pair_snd (Tree.fork T f) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)]) =
      Machine.run (Tree.fork Tree.leaf KernelTree.t_test) T [Frame.to f, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  have h6 : mStep (Machine.run (Tree.fork Tree.leaf KernelTree.t_test) T [Frame.to f, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)]) =
      Machine.run KernelTree.t_test f [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  rw [reaches_iff_step, h1, reaches_iff_step, h2, ← reaches_of_settle, h3,
      reaches_iff_step, h4, reaches_iff_step, h5, reaches_iff_step, h6,
      reaches_iff_step]
  cases f with
  | leaf =>
    simp [KernelTree.t_test, KernelTree.t_true, mStep, mSettle_fork, mRule, mDeliver]
  | stem c =>
    have hs : mStep (Machine.run KernelTree.t_test (Tree.stem c) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.stem c))]) =
        Machine.run Tree.leaf c [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.stem c))] := rfl
    rw [hs, ← reaches_of_settle, mSettle_leaf, reaches_of_settle]
    simp [mDeliver]
  | fork a b =>
    have hs : mStep (Machine.run KernelTree.t_test (Tree.fork a b) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.fork a b))]) =
        Machine.run Tree.leaf a [Frame.to b, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.fork a b))] := rfl
    rw [hs, ← reaches_of_settle, mSettle_leaf]
    change Reaches (mSettle (Machine.run (Tree.stem a) b [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T (Tree.fork a b))])) v ↔ _
    rw [mSettle_stem, reaches_of_settle]
    cases a with
    | leaf =>
      simp only [mDeliver]
      rw [reaches_iff_step (Machine.run (Tree.fork Tree.leaf b) x [])]
      simp [mStep, mSettle_fork, mRule, mDeliver]
    | stem c => simp [mDeliver]
    | fork l s => simp [mDeliver]

-- ================================================================
-- 2. Valid Handler Stacks (`H_PURE`, `H_BASE`, `H_IND`, `H_FULL`, `stack_of_row`)
-- ================================================================

theorem valid_H_PURE : ValidStack KernelTree.t_H_PURE :=
  ValidStack.pure ValidStack.fail (h_pure_l1 _ _ _ h_fail_l1 h_fail_l2)

theorem valid_stack_caps (row : Tree) : ValidStack (stack_caps_m row) := by
  induction row with
  | leaf => exact ValidStack.fail
  | stem _ => exact ValidStack.fail
  | fork xl xr _ ih =>
    obtain ⟨hC1, hM, hh1, hh2, _⟩ := validStack_lifted_sound ih
    unfold stack_caps_m
    refine selT_ind (P := ValidStack) (fun _ => ?_) (fun _ => ih)
    refine selT_ind (P := ValidStack) (fun _ => ValidStack.pi ih (h_pi_l1 _ hC1 hM hh1 hh2)) (fun _ => ?_)
    refine selT_ind (P := ValidStack) (fun _ => ValidStack.univ ih (h_univ_l1 _ hC1 hM hh1 hh2)) (fun _ => ?_)
    refine selT_ind (P := ValidStack) (fun _ => ValidStack.ind ih (h_ind_l1 _ hC1 hM hh1 hh2)) (fun _ => ?_)
    refine selT_ind (P := ValidStack) (fun _ => ValidStack.w ih (h_w_l1 _ hC1 hM hh1 hh2)) (fun _ => ih)

theorem valid_stack_of_row (row : Tree) : ValidStack (stack_of_row_m row) := by
  have hc := valid_stack_caps row
  obtain ⟨hC1, hM, hh1, hh2, _⟩ := validStack_lifted_sound hc
  exact ValidStack.pure hc (h_pure_l1 _ hC1 hM hh1 hh2)

theorem valid_H_BASE : ValidStack KernelTree.t_H_BASE :=
  valid_stack_of_row KernelTree.t_ROW_BASE

theorem valid_H_IND : ValidStack KernelTree.t_H_IND :=
  valid_stack_of_row KernelTree.t_ROW_IND

theorem valid_H_FULL : ValidStack KernelTree.t_H_FULL :=
  valid_stack_of_row KernelTree.t_ROW_FULL

theorem valid_stacks_proved :
    ValidStack KernelTree.t_H_PURE ∧
    ValidStack KernelTree.t_H_BASE ∧
    ValidStack KernelTree.t_H_IND ∧
    ValidStack KernelTree.t_H_FULL ∧
    (∀ row h, EvalsTo KernelTree.t_stack_of_row row h → ValidStack h) := by
  refine ⟨valid_H_PURE, valid_H_BASE, valid_H_IND, valid_H_FULL, ?_⟩
  intro row h hev
  have e : h = stack_of_row_m row := evalsTo_det hev (stack_of_row_l1 row)
  subst e
  exact valid_stack_of_row row

-- ================================================================
-- 3. `check_eff` Evaluation Bridge & Compositional Soundness
-- ================================================================

theorem check_eff_eval {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree}
    (hh1 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → EvalsTo h go (hC1 go goM))
    (hh2 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → ∀ fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
    {fuel T v pf r : Tree}
    (hev : EvalsTo5 KernelTree.t_check_eff h fuel T v pf r) :
    r = check_eff_m h hC1 hM fuel T v pf := by
  obtain ⟨r4, ⟨r3, ⟨r2, ⟨r1, h1, h2⟩, h3⟩, h4⟩, h5⟩ := hev
  have e1 := evalsTo_det h1 (check_eff_l1 h hC1 hM hh1 hh2); subst e1
  have e2 := evalsTo_det h2 (check_eff_l2 h hC1 hM hh1 hh2 fuel); subst e2
  have e3 := evalsTo_det h3 (check_eff_l3 h hC1 hM hh1 hh2 fuel T); subst e3
  have e4 := evalsTo_det h4 (check_eff_l4 h hC1 hM hh1 hh2 fuel T v); subst e4
  exact evalsTo_det h5 (check_eff_l5 h hC1 hM hh1 hh2 fuel T v pf)

theorem check_eff_run {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree}
    (hh1 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → EvalsTo h go (hC1 go goM))
    (hh2 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → ∀ fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
    (fuel T v pf : Tree) :
    EvalsTo5 KernelTree.t_check_eff h fuel T v pf (check_eff_m h hC1 hM fuel T v pf) :=
  ⟨_, ⟨_, ⟨_, ⟨_, check_eff_l1 h hC1 hM hh1 hh2,
    check_eff_l2 h hC1 hM hh1 hh2 fuel⟩,
    check_eff_l3 h hC1 hM hh1 hh2 fuel T⟩,
    check_eff_l4 h hC1 hM hh1 hh2 fuel T v⟩,
    check_eff_l5 h hC1 hM hh1 hh2 fuel T v pf⟩

theorem check_eff_sound_proved :
    ∀ h fuel T v pf,
      ValidStack h →
      EvalsTo5 KernelTree.t_check_eff h (natToTree fuel) T v pf tTrue →
      SemInhabits T v := by
  intro h fuel T v pf hv hev
  obtain ⟨hC1, hM, hh1, hh2, hsound⟩ := validStack_lifted_sound hv
  exact check_eff_m_sound hsound (check_eff_eval hh1 hh2 hev).symm

-- ================================================================
-- 4. Consistency, Stratification, Well-Foundedness & Anti-Cheat Corollaries
-- ================================================================

theorem tEmpty_tySem : TySem 0 tEmpty (fun v => EvalsTo tEmpty v tTrue) := by
  refine TySemLevel.pred tEmpty ⟨?_, ?_, ?_, ?_, ?_⟩ <;> (intro _ e; cases e)

theorem tUnit_tySem : TySem 0 tUnit (fun v => EvalsTo tUnit v tTrue) := by
  refine TySemLevel.pred tUnit ⟨?_, ?_, ?_, ?_, ?_⟩ <;> (intro _ e; cases e)

theorem no_empty_proved :
    ∀ h fuel v pf,
      ValidStack h →
      ¬ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel) tEmpty v pf tTrue := by
  intro h fuel v pf hv hev
  have h1 : EvalsTo tEmpty v tTrue := check_eff_sound_proved h fuel tEmpty v pf hv hev 0 _ tEmpty_tySem
  exact K_eval_false_absurd h1

theorem no_unit_to_empty_proved :
    ∀ h fuel f pf,
      ValidStack h →
      ¬ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel) (tFn tUnit tEmpty) f pf tTrue := by
  intro h fuel f pf hv hev
  have hTy : TySem 0 (tFn tUnit tEmpty)
      (fun g => ∀ a, EvalsTo tUnit a tTrue → ∃ y, EvalsTo g a y ∧ EvalsTo tEmpty y tTrue) :=
    TySemLevel.pi tUnit (Tree.fork Tree.leaf tEmpty) _ (fun _ y => EvalsTo tEmpty y tTrue)
      tUnit_tySem (fun a _ => ⟨tEmpty, evals_K tEmpty a⟩)
      (fun a B _ he => by rw [evalsTo_det he (evals_K tEmpty a)]; exact tEmpty_tySem)
  have hf := check_eff_sound_proved h fuel (tFn tUnit tEmpty) f pf hv hev 0 _ hTy
  have hleaf : EvalsTo tUnit Tree.leaf tTrue := is_leaf_l1 Tree.leaf
  obtain ⟨y, _, hy⟩ := hf Tree.leaf hleaf
  exact K_eval_false_absurd hy

theorem no_false_eq_proved :
    ∀ h fuel v pf,
      ValidStack h →
      ¬ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel)
          (tEq (natToTree 0) (natToTree 1)) v pf tTrue := by
  intro h fuel v pf hv hev
  have h1 := check_eff_sound_proved h fuel (tEq (natToTree 0) (natToTree 1)) v pf hv hev 0 _
    (TySemLevel.eq (natToTree 0) (natToTree 1))
  exact Tree.noConfusion h1.2

theorem no_type_in_type_proved :
    ∀ h fuel k pf,
      ValidStack h →
      ¬ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel) (tUniv k) (tUniv k) pf tTrue := by
  intro h fuel k pf hv hev
  have hTy : TySem (k + 1) (tUniv k) (IsTyUpto (k + 1) k) :=
    TySemLevel.univ k (Nat.lt_succ_self k)
  have h1 := check_eff_sound_proved h fuel (tUniv k) (tUniv k) pf hv hev (k + 1) _ hTy
  obtain ⟨P, hP⟩ := (isTyUpto_lt (Nat.lt_succ_self k)).1 h1
  exact Nat.lt_irrefl k (tySem_univ_lt hP)

theorem no_inf_w_proved :
    ∀ h fuel v pf,
      ValidStack h →
      ¬ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel)
          (tW tUnit (Tree.fork Tree.leaf tUnit)) v pf tTrue := by
  intro h fuel v pf hv hev
  have hTy : TySem 0 (tW tUnit (Tree.fork Tree.leaf tUnit))
      (WSem (fun x => EvalsTo tUnit x tTrue) (fun _ y => EvalsTo tUnit y tTrue)) :=
    TySemLevel.w tUnit (Tree.fork Tree.leaf tUnit) _ (fun _ y => EvalsTo tUnit y tTrue)
      tUnit_tySem (fun a _ => ⟨tUnit, evals_K tUnit a⟩)
      (fun a B _ he => by rw [evalsTo_det he (evals_K tUnit a)]; exact tUnit_tySem)
  have hw := check_eff_sound_proved h fuel (tW tUnit (Tree.fork Tree.leaf tUnit)) v pf hv hev 0 _ hTy
  clear hev hv
  induction hw with
  | sup a f _ htot _ ih =>
    have hleaf : EvalsTo tUnit Tree.leaf tTrue := is_leaf_l1 Tree.leaf
    obtain ⟨y, hy⟩ := htot Tree.leaf hleaf
    exact ih Tree.leaf y hleaf hy

theorem no_eff_pure_proved :
    ∀ h fuel T v x,
      ValidStack h →
      ¬ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel) T v (tEffPure x) tTrue := by
  intro h fuel T v x hv hev
  obtain ⟨hC1, hM, hh1, hh2, _⟩ := validStack_lifted_sound hv
  have hm : check_eff_m h hC1 hM (natToTree fuel) T v (tEffPure x) = Tree.leaf :=
    (check_eff_eval hh1 hh2 hev).symm
  cases fuel with
  | zero => exact Tree.noConfusion hm
  | succ n => exact Tree.noConfusion hm

-- ================================================================
-- 5. Stack Monotonicity (`H_PURE ⊆ H_BASE ⊆ H_IND ⊆ H_FULL`)
-- ================================================================

theorem stack_monotone_proved :
    (∀ fuel T v pf,
      EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_PURE (natToTree fuel) T v pf tTrue →
      EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_BASE (natToTree fuel) T v pf tTrue) ∧
    (∀ fuel T v pf,
      EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_BASE (natToTree fuel) T v pf tTrue →
      EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_IND (natToTree fuel) T v pf tTrue) ∧
    (∀ fuel T v pf,
      EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_IND (natToTree fuel) T v pf tTrue →
      EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel) T v pf tTrue) := by
  refine ⟨?_, ?_, ?_⟩
  · intro fuel T v pf h
    have hm := (check_eff_eval H_PURE_l1 H_PURE_l2 h).symm
    have hm2 := eff_engine_mono t_H_PURE t_H_BASE H_PURE_c1 H_BASE_c1 H_PURE_m H_BASE_m
      H_PURE_le_H_BASE (natToTree fuel) _ hm
    unfold tTrue; rw [← hm2]
    exact check_eff_run H_BASE_l1 H_BASE_l2 (natToTree fuel) T v pf
  · intro fuel T v pf h
    have hm := (check_eff_eval H_BASE_l1 H_BASE_l2 h).symm
    have hm2 := eff_engine_mono t_H_BASE t_H_IND H_BASE_c1 H_IND_c1 H_BASE_m H_IND_m
      H_BASE_le_H_IND (natToTree fuel) _ hm
    unfold tTrue; rw [← hm2]
    exact check_eff_run H_IND_l1 H_IND_l2 (natToTree fuel) T v pf
  · intro fuel T v pf h
    have hm := (check_eff_eval H_IND_l1 H_IND_l2 h).symm
    have hm2 := eff_engine_mono t_H_IND t_H_FULL H_IND_c1 H_FULL_c1 H_IND_m H_FULL_m
      H_IND_le_H_FULL (natToTree fuel) _ hm
    unfold tTrue; rw [← hm2]
    exact check_eff_run H_FULL_l1 H_FULL_l2 (natToTree fuel) T v pf

-- ================================================================
-- 6. Module Entrypoint (`t_B = t_check_module_eff`)
-- ================================================================

theorem check_module_eff_eval {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree}
    (hh1 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → EvalsTo h go (hC1 go goM))
    (hh2 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → ∀ fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
    {fuel entries proofs r : Tree}
    (hev : EvalsTo4 KernelTree.t_check_module_eff h fuel entries proofs r) :
    r = check_module_eff_m h hC1 hM fuel entries proofs := by
  obtain ⟨r3, ⟨r2, ⟨r1, h1, h2⟩, h3⟩, h4⟩ := hev
  have e1 := evalsTo_det h1 (check_module_eff_l1 h hC1 hM hh1 hh2); subst e1
  have e2 := evalsTo_det h2 (check_module_eff_l2 h hC1 hM hh1 hh2 fuel); subst e2
  have e3 := evalsTo_det h3 (check_module_eff_l3 h hC1 hM hh1 hh2 fuel entries); subst e3
  exact evalsTo_det h4 (check_module_eff_l4 h hC1 hM hh1 hh2 fuel entries proofs)

theorem check_module_go_m_sound {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree} (hsound : SoundHandler hM) (fuel : Tree) :
    ∀ entries env proofs,
      EnvSat [] (flen fuel) env →
      check_module_go_m h hC1 hM fuel entries env proofs = Tree.leaf →
      AllInhabit entries := by
  intro entries
  induction entries with
  | leaf => intro _ _ _ _; exact AllInhabit.nil
  | stem _ => intro _ _ _ hr; exact Tree.noConfusion hr
  | fork xl xr _ ihr =>
    intro env proofs hE hr
    rcases selT_cases hr with ⟨hpf, hr0⟩ | ⟨_, hf⟩
    · obtain ⟨pf, pf_rest, rfl⟩ := is_fork_inv hpf
      rcases selT_cases hr0 with ⟨h1, hr1⟩ | ⟨_, hf⟩
      · obtain ⟨nm, tv, rfl⟩ := is_fork_inv h1
        rcases selT_cases hr1 with ⟨h2, hrest⟩ | ⟨_, hf⟩
        · obtain ⟨T, v, rfl⟩ := is_fork_inv h2
          rcases selT_cases hrest with ⟨hc, htail⟩ | ⟨_, hf⟩
          · have hg := eff_engine_sound h hC1 hM hsound fuel [] env
              (Tree.fork (Tree.fork Tree.leaf (Tree.stem T)) (Tree.fork Tree.leaf (Tree.stem v))) pf hc
              (Machine.done T) (Machine.done v) hE
              (sim_den (DenMach.done (Den.conc T))) (sim_den (DenMach.done (Den.conc v)))
            obtain ⟨T', v', hT', hv', hlo⟩ := hg
            have e1 : T' = T := mAdvance_det hT' (reaches_done T); subst T'
            have e2 : v' = v := mAdvance_det hv' (reaches_done v); subst v'
            have hsem : SemInhabits T v := fun lvl P hP => (bridge (flen fuel + 1) hP v).1 hlo
            have hE' : EnvSat [] (flen fuel) (Ty_assume_verified_m fuel env T v) :=
              Ty_assume_verified_sound hE (BLo_BUp (flen fuel + 1) T v hlo)
            exact AllInhabit.cons nm T v xr hsem (ihr _ _ hE' htail)
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf

theorem check_module_eff_sound_proved :
    ∀ h fuel entries proofs,
      ValidStack h →
      EvalsTo4 KernelTree.t_B h (natToTree fuel) entries proofs tTrue →
      AllInhabit entries := by
  intro h fuel entries proofs hv hev
  obtain ⟨hC1, hM, hh1, hh2, hsound⟩ := validStack_lifted_sound hv
  exact check_module_go_m_sound hsound (natToTree fuel) entries t_empty_env proofs EnvSat.empty
    (check_module_eff_eval hh1 hh2 hev).symm

-- ================================================================
-- 7. Complete `BSpec` Bundle + Axiom Audit
-- ================================================================

theorem bProofs : BSpec where
  b_as_identity           := b_as_identity_proved
  valid_stacks            := valid_stacks_proved
  check_eff_sound         := check_eff_sound_proved
  no_empty                := no_empty_proved
  no_unit_to_empty        := no_unit_to_empty_proved
  no_false_eq             := no_false_eq_proved
  no_type_in_type         := no_type_in_type_proved
  no_inf_w                := no_inf_w_proved
  no_eff_pure             := no_eff_pure_proved
  stack_monotone          := stack_monotone_proved
  check_module_eff_sound  := check_module_eff_sound_proved

#print axioms bProofs

end DispCore
