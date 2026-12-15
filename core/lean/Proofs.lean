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
-- 2. Valid Handler Stacks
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
    refine selT_ind (P := ValidStack) (fun _ => ValidStack.pi ih (h_pi_l1 _ hC1 hM hh1 hh2)) (fun _ => ?_)
    refine selT_ind (P := ValidStack) (fun _ => ValidStack.univ ih (h_univ_l1 _ hC1 hM hh1 hh2)) (fun _ => ?_)
    refine selT_ind (P := ValidStack) (fun _ => ValidStack.ind ih (h_ind_l1 _ hC1 hM hh1 hh2)) (fun _ => ?_)
    refine selT_ind (P := ValidStack) (fun _ => ValidStack.w ih (h_w_l1 _ hC1 hM hh1 hh2)) (fun _ => ?_)
    refine selT_ind (P := ValidStack) (fun _ => ValidStack.wData ih (h_w_data_l1 _ hC1 hM hh1 hh2)) (fun _ => ?_)
    refine selT_ind (P := ValidStack) (fun _ => ValidStack.treeRec ih (h_tree_rec_l1 _ hC1 hM hh1 hh2)) (fun _ => ?_)
    exact selT_ind (P := ValidStack) (fun _ => ValidStack.wRec ih (h_w_rec_l1 _ hC1 hM hh1 hh2)) (fun _ => ih)

theorem valid_stack_of_row (row : Tree) : ValidStack (stack_of_row_m row) := by
  have hc := valid_stack_caps row
  obtain ⟨hC1, hM, hh1, hh2, _⟩ := validStack_lifted_sound hc
  exact ValidStack.pure hc (h_pure_l1 _ hC1 hM hh1 hh2)

theorem valid_H_BASE : ValidStack KernelTree.t_H_BASE :=
  valid_stack_of_row KernelTree.t_ROW_BASE

theorem valid_H_IND : ValidStack KernelTree.t_H_IND :=
  valid_stack_of_row KernelTree.t_ROW_IND

theorem valid_H_ELIM : ValidStack KernelTree.t_H_ELIM :=
  valid_stack_of_row KernelTree.t_ROW_ELIM

theorem valid_H_FULL : ValidStack KernelTree.t_H_FULL :=
  valid_stack_of_row KernelTree.t_ROW_FULL

theorem valid_stacks_proved :
    ValidStack KernelTree.t_H_PURE ∧
    ValidStack KernelTree.t_H_BASE ∧
    ValidStack KernelTree.t_H_IND ∧
    ValidStack KernelTree.t_H_DATA ∧
    ValidStack KernelTree.t_H_ELIM ∧
    ValidStack KernelTree.t_H_FULL ∧
    ValidStack KernelTree.t_H_HYBRID ∧
    (∀ row h, EvalsTo KernelTree.t_stack_of_row row h → ValidStack h) := by
  refine ⟨valid_H_PURE, valid_H_BASE, valid_H_IND, valid_stack_of_row t_ROW_DATA, valid_H_ELIM, valid_H_FULL, valid_stack_of_row t_ROW_HYBRID, ?_⟩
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
    {T v pf r : Tree}
    (hev : EvalsTo4 KernelTree.t_check_eff h T v pf r) :
    r = check_eff_m h hC1 hM T v pf := by
  obtain ⟨r3, ⟨r2, ⟨r1, h1, h2⟩, h3⟩, h4⟩ := hev
  have e1 := evalsTo_det h1 (check_eff_l1 h hC1 hM hh1 hh2); subst e1
  have e2 := evalsTo_det h2 (check_eff_l2 h hC1 hM hh1 hh2 T); subst e2
  have e3 := evalsTo_det h3 (check_eff_l3 h hC1 hM hh1 hh2 T v); subst e3
  exact evalsTo_det h4 (check_eff_l4 h hC1 hM hh1 hh2 T v pf)

theorem check_eff_run {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree}
    (hh1 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → EvalsTo h go (hC1 go goM))
    (hh2 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → ∀ fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
    (T v pf : Tree) :
    EvalsTo4 KernelTree.t_check_eff h T v pf (check_eff_m h hC1 hM T v pf) :=
  ⟨_, ⟨_, ⟨_, check_eff_l1 h hC1 hM hh1 hh2,
    check_eff_l2 h hC1 hM hh1 hh2 T⟩,
    check_eff_l3 h hC1 hM hh1 hh2 T v⟩,
    check_eff_l4 h hC1 hM hh1 hh2 T v pf⟩

theorem check_eff_sound_proved :
    ∀ h T v pf,
      ValidStack h →
      EvalsTo4 KernelTree.t_check_eff h T v pf tTrue →
      SemInhabits T v := by
  intro h T v pf hv hev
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
    ∀ h v pf,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h tEmpty v pf tTrue := by
  intro h v pf hv hev
  have h1 : EvalsTo tEmpty v tTrue := check_eff_sound_proved h tEmpty v pf hv hev 0 _ tEmpty_tySem
  exact K_eval_false_absurd h1

theorem no_unit_to_empty_proved :
    ∀ h f pf,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue := by
  intro h f pf hv hev
  have hTy : TySem 0 (tFn tUnit tEmpty)
      (fun g => ∀ a, EvalsTo tUnit a tTrue → ∃ y, EvalsTo g a y ∧ EvalsTo tEmpty y tTrue) :=
    TySemLevel.pi tUnit (Tree.fork Tree.leaf tEmpty) _ (fun _ y => EvalsTo tEmpty y tTrue)
      tUnit_tySem (fun a _ => ⟨tEmpty, evals_K tEmpty a⟩)
      (fun a B _ he => by rw [evalsTo_det he (evals_K tEmpty a)]; exact tEmpty_tySem)
  have hf := check_eff_sound_proved h (tFn tUnit tEmpty) f pf hv hev 0 _ hTy
  have hleaf : EvalsTo tUnit Tree.leaf tTrue := is_leaf_l1 Tree.leaf
  obtain ⟨y, _, hy⟩ := hf Tree.leaf hleaf
  exact K_eval_false_absurd hy

theorem no_false_eq_proved :
    ∀ h v pf,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h
          (tEq (natToTree 0) (natToTree 1)) v pf tTrue := by
  intro h v pf hv hev
  have h1 := check_eff_sound_proved h (tEq (natToTree 0) (natToTree 1)) v pf hv hev 0 _
    (TySemLevel.eq (natToTree 0) (natToTree 1))
  exact Tree.noConfusion h1.2

theorem no_type_in_type_proved :
    ∀ h k pf,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue := by
  intro h k pf hv hev
  have hTy : TySem (k + 1) (tUniv k) (IsTyUpto (k + 1) k) :=
    TySemLevel.univ k (Nat.lt_succ_self k)
  have h1 := check_eff_sound_proved h (tUniv k) (tUniv k) pf hv hev (k + 1) _ hTy
  obtain ⟨P, hP⟩ := (isTyUpto_lt (Nat.lt_succ_self k)).1 h1
  exact Nat.lt_irrefl k (tySem_univ_lt hP)

theorem no_inf_w_proved :
    ∀ h v pf,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h
          (tW tUnit (Tree.fork Tree.leaf tUnit)) v pf tTrue := by
  intro h v pf hv hev
  have hTy : TySem 0 (tW tUnit (Tree.fork Tree.leaf tUnit))
      (WSem (fun x => EvalsTo tUnit x tTrue) (fun _ y => EvalsTo tUnit y tTrue)) :=
    TySemLevel.w tUnit (Tree.fork Tree.leaf tUnit) _ (fun _ y => EvalsTo tUnit y tTrue)
      tUnit_tySem (fun a _ => ⟨tUnit, evals_K tUnit a⟩)
      (fun a B _ he => by rw [evalsTo_det he (evals_K tUnit a)]; exact tUnit_tySem)
  have hw := check_eff_sound_proved h (tW tUnit (Tree.fork Tree.leaf tUnit)) v pf hv hev 0 _ hTy
  clear hev hv
  induction hw with
  | sup a f _ htot _ ih =>
    have hleaf : EvalsTo tUnit Tree.leaf tTrue := is_leaf_l1 Tree.leaf
    obtain ⟨y, hy⟩ := htot Tree.leaf hleaf
    exact ih Tree.leaf y hleaf hy

theorem no_eff_pure_proved :
    ∀ h T v x,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h T v (tEffPure x) tTrue := by
  intro h T v x hv hev
  obtain ⟨hC1, hM, hh1, hh2, _⟩ := validStack_lifted_sound hv
  have hm : check_eff_m h hC1 hM T v (tEffPure x) = Tree.leaf :=
    (check_eff_eval hh1 hh2 hev).symm
  unfold check_eff_m tEffPure at hm
  rw [eff_engine_m] at hm
  simp only [pair_fst_m, pair_snd_m, triT, tree_eq_refl, selT] at hm
  exact Tree.noConfusion hm

-- ================================================================
-- 5. Stack monotonicity for induction and eliminators
-- ================================================================

private theorem stack_le {h k : Tree} {c d : Tree → (Tree → Tree) → Tree}
    {m n : Tree → (Tree → Tree) → Tree → Tree}
    (h1 : ∀ g f, (∀ r, EvalsTo g r (f r)) → EvalsTo h g (c g f))
    (h2 : ∀ g f, (∀ r, EvalsTo g r (f r)) → ∀ fr, EvalsTo (c g f) fr (m g f fr))
    (k1 : ∀ g f, (∀ r, EvalsTo g r (f r)) → EvalsTo k g (d g f))
    (k2 : ∀ g f, (∀ r, EvalsTo g r (f r)) → ∀ fr, EvalsTo (d g f) fr (n g f fr))
    (step : ∀ a b f g, GoLe f g → ∀ fr, m a f fr = Tree.leaf → n b g fr = Tree.leaf) : StackLe h k := by
  intro T v pf ok
  have hm := (check_eff_eval h1 h2 ok).symm
  have hn := eff_engine_mono h k c d m n step pf _ hm
  unfold tTrue; rw [← hn]
  exact check_eff_run k1 k2 T v pf

theorem stack_monotone_proved :
    StackLe KernelTree.t_H_PURE KernelTree.t_H_BASE ∧
    StackLe KernelTree.t_H_BASE KernelTree.t_H_IND ∧
    StackLe KernelTree.t_H_IND KernelTree.t_H_FULL ∧
    StackLe KernelTree.t_H_BASE KernelTree.t_H_DATA ∧
    StackLe KernelTree.t_H_DATA KernelTree.t_H_ELIM ∧
    StackLe KernelTree.t_H_DATA KernelTree.t_H_FULL ∧
    StackLe KernelTree.t_H_FULL KernelTree.t_H_HYBRID ∧
    StackLe KernelTree.t_H_ELIM KernelTree.t_H_HYBRID :=
  ⟨stack_le H_PURE_l1 H_PURE_l2 H_BASE_l1 H_BASE_l2 H_PURE_le_H_BASE,
   stack_le H_BASE_l1 H_BASE_l2 H_IND_l1 H_IND_l2 H_BASE_le_H_IND,
   stack_le H_IND_l1 H_IND_l2 H_FULL_l1 H_FULL_l2 H_IND_le_H_FULL,
   stack_le H_BASE_l1 H_BASE_l2 H_DATA_l1 H_DATA_l2 H_BASE_le_H_DATA,
   stack_le H_DATA_l1 H_DATA_l2 H_ELIM_l1 H_ELIM_l2 H_DATA_le_H_ELIM,
   stack_le H_DATA_l1 H_DATA_l2 H_FULL_l1 H_FULL_l2 H_DATA_le_H_FULL,
   stack_le H_FULL_l1 H_FULL_l2 H_HYBRID_l1 H_HYBRID_l2 H_FULL_le_H_HYBRID,
   stack_le H_ELIM_l1 H_ELIM_l2 H_HYBRID_l1 H_HYBRID_l2 H_ELIM_le_H_HYBRID⟩

-- ================================================================
-- 6. Module Entrypoint (`t_B = t_check_module_eff`)
-- ================================================================

theorem check_module_eff_eval {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree}
    (hh1 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → EvalsTo h go (hC1 go goM))
    (hh2 : ∀ go goM, (∀ r, EvalsTo go r (goM r)) → ∀ fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
    {entries proofs r : Tree}
    (hev : EvalsTo3 KernelTree.t_check_module_eff h entries proofs r) :
    r = check_module_eff_m h hC1 hM entries proofs := by
  obtain ⟨r2, ⟨r1, h1, h2⟩, h3⟩ := hev
  have e1 := evalsTo_det h1 (check_module_eff_l1 h hC1 hM hh1 hh2); subst e1
  have e2 := evalsTo_det h2 (check_module_eff_l2 h hC1 hM hh1 hh2 entries); subst e2
  exact evalsTo_det h3 (check_module_eff_l3 h hC1 hM hh1 hh2 entries proofs)

inductive EntriesOk (N : Nat) : Tree → Prop where
  | nil : EntriesOk N Tree.leaf
  | cons (nm T v rest : Tree) : BLo (N + 1) T v → EntriesOk N rest →
      EntriesOk N (Tree.fork (Tree.fork nm (Tree.fork T v)) rest)

theorem EntriesOk.sem {N : Nat} {entries : Tree} (h : EntriesOk N entries) : AllInhabit entries := by
  induction h with
  | nil => exact AllInhabit.nil
  | cons nm T v rest hlo _ ih =>
    exact AllInhabit.cons nm T v rest (fun _ _ hP => (bridge (N+1) hP v).1 hlo) ih

theorem size_l {l r : Tree} {N : Nat} (h : proofSize (Tree.fork l r) ≤ N) : proofSize l ≤ N :=
  Nat.le_trans (Nat.le_max_left _ (proofSize r)) (Nat.le_of_lt h)
theorem size_r {l r : Tree} {N : Nat} (h : proofSize (Tree.fork l r) ≤ N) : proofSize r ≤ N :=
  Nat.le_trans (Nat.le_max_right (proofSize l) _) (Nat.le_of_lt h)

theorem check_module_go_m_sound {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree} (hsound : SoundHandler hM) (N : Nat) :
    ∀ entries env proofs, proofSize proofs ≤ N →
      EnvSat [] N env →
      check_module_go_m h hC1 hM entries env proofs = Tree.leaf →
      EntriesOk N entries := by
  intro entries
  induction entries with
  | leaf => intro _ _ _ _ _; exact EntriesOk.nil
  | stem _ => intro _ _ _ _ hr; exact Tree.noConfusion hr
  | fork xl xr _ ihr =>
    intro env proofs hn hE hr
    rcases selT_cases hr with ⟨hpf, hr0⟩ | ⟨_, hf⟩
    · obtain ⟨pf, pf_rest, rfl⟩ := is_fork_inv hpf
      rcases selT_cases hr0 with ⟨h1, hr1⟩ | ⟨_, hf⟩
      · obtain ⟨nm, tv, rfl⟩ := is_fork_inv h1
        rcases selT_cases hr1 with ⟨h2, hrest⟩ | ⟨_, hf⟩
        · obtain ⟨T, v, rfl⟩ := is_fork_inv h2
          rcases selT_cases hrest with ⟨hc, htail⟩ | ⟨_, hf⟩
          · have hg := eff_engine_sound h hC1 hM hsound pf N (size_l hn) [] env
              (Tree.fork (Tree.fork Tree.leaf (Tree.stem T)) (Tree.fork Tree.leaf (Tree.stem v))) pf hc
              (Machine.done T) (Machine.done v) hE
              (sim_den (DenMach.done (Den.conc T))) (sim_den (DenMach.done (Den.conc v)))
            obtain ⟨T', v', hT', hv', hlo⟩ := hg
            have e1 : T' = T := mAdvance_det hT' (reaches_done T); subst T'
            have e2 : v' = v := mAdvance_det hv' (reaches_done v); subst v'
            have hE' : EnvSat [] N (Ty_assume_verified_m env T v) :=
              Ty_assume_verified_sound hE (BLo_BUp (N + 1) T v hlo)
            exact EntriesOk.cons nm T v xr hlo (ihr _ _ (size_r hn) hE' htail)
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf

theorem check_module_eff_sound_proved :
    ∀ h entries proofs,
      ValidStack h →
      EvalsTo3 KernelTree.t_B h entries proofs tTrue →
      AllInhabit entries := by
  intro h entries proofs hv hev
  obtain ⟨hC1, hM, hh1, hh2, hsound⟩ := validStack_lifted_sound hv
  exact (check_module_go_m_sound hsound (proofSize proofs) entries t_empty_env proofs (Nat.le_refl _) EnvSat.empty
    (check_module_eff_eval hh1 hh2 hev).symm).sem

-- ================================================================
-- 7. Complete `BSpec` Bundle + Axiom Audit
-- ================================================================

private theorem when_true {c a : Tree} (h : selT c a (Tree.stem Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ a = Tree.leaf := by
  rcases selT_cases h with ⟨hc, ha⟩ | ⟨_, hf⟩
  · exact ⟨hc, ha⟩
  · exact Tree.noConfusion hf

private theorem module_handler_sound (row : Tree) : SoundHandler (module_handler_m row) := by
  have full : SoundHandler H_FULL_m :=
    dispatch_h_sound (proj := proj_pure_m) Ops_pure_step_sound
      (dispatch_h_sound (proj := proj_pi_m) Ops_pi_step_sound
        (dispatch_h_sound (proj := proj_univ_m) Ops_univ_step_sound
          (dispatch_h_sound (proj := proj_ind_m) Ops_ind_step_sound
            (dispatch_h_sound (proj := proj_w_m) (Ops_w_step_sound tTrue) h_fail_sound))))
  intro m n go goM ρ env goal op k lt ok h
  rcases selT_cases h with ⟨_, hf⟩ | ⟨_, rest⟩
  · exact full m n go goM ρ env goal op k lt ok hf
  rcases selT_cases rest with ⟨_, hw⟩ | ⟨_, other⟩
  · have step := (when_true hw).2
    simp only [pair_fst_m, pair_snd_m, triT] at step
    exact Ops_w_step_sound _ m n go goM ρ env goal _ k lt ok step
  rcases selT_cases other with ⟨_, step⟩ | ⟨_, other⟩
  · have ok' := (when_true step).2
    simp only [pair_fst_m, pair_snd_m, triT] at ok'
    exact Ops_tree_rec_step_sound m n go goM ρ env goal _ k lt ok ok'
  rcases selT_cases other with ⟨_, step⟩ | ⟨_, other⟩
  · have ok' := (when_true step).2
    simp only [pair_fst_m, pair_snd_m, triT] at ok'
    exact Ops_w_rec_step_sound m n go goM ρ env goal _ k lt ok ok'
  rcases selT_cases other with ⟨_, bad⟩ | ⟨_, hf⟩
  · exact Tree.noConfusion bad
  · exact full m n go goM ρ env goal op k lt ok hf

private theorem when_some {c a : Tree} (h : is_stem_m (selT c a Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ is_stem_m a = Tree.leaf ∧
      pair_fst_m (selT c a Tree.leaf) = pair_fst_m a := by
  cases c with
  | leaf => exact ⟨rfl, h, rfl⟩
  | stem | fork => exact Tree.noConfusion h

private theorem entry_at_ok {N : Nat} {es : Tree} (ok : EntriesOk N es) :
    ∀ i, is_stem_m (entry_at_m es i) = Tree.leaf →
      BLo (N+1) (pair_fst_m (pair_fst_m (entry_at_m es i))) (pair_snd_m (pair_fst_m (entry_at_m es i))) := by
  induction ok with
  | nil => intro _ h; exact Tree.noConfusion h
  | cons nm T v rest lo _ ih =>
    intro i h
    rw [entry_at_m] at h ⊢
    cases i with
    | leaf => exact lo
    | stem => exact Tree.noConfusion h
    | fork l r =>
      simp only [is_leaf_m, is_fork_m, triT, selT, pair_fst_m, pair_snd_m] at h ⊢
      cases l with
      | leaf => exact ih r h
      | fork | stem => exact Tree.noConfusion h

private theorem import_entries_ok {N : Nat} {es : Tree} (ok : EntriesOk N es) :
    ∀ ids env, EnvSat [] N env → is_stem_m (import_entries_m ids es env) = Tree.leaf →
      EnvSat [] N (pair_fst_m (import_entries_m ids es env)) := by
  intro ids
  induction ids with
  | leaf => intro _ h _; exact h
  | stem => intro _ _ h; exact Tree.noConfusion h
  | fork i ids _ ih =>
    intro env he h
    rw [import_entries_m] at h ⊢
    obtain ⟨hi, htail, e⟩ := when_some h
    rw [e]
    exact ih _ (Ty_assume_verified_sound he (BLo_BUp _ _ _ (entry_at_ok ok i hi))) htail

private def ImportsOk (N : Nat) (node flag : Tree) : Prop :=
  ∀ row env, EnvSat [] N env →
    is_stem_m (mod_walk_m (Tree.fork flag (Tree.fork row env)) node) = Tree.leaf →
    EnvSat [] N (pair_fst_m (mod_walk_m (Tree.fork flag (Tree.fork row env)) node))

-- Simultaneous induction over modules, their bodies, import lists and import edges.
private theorem mod_walk_ok (node : Tree) (N : Nat) (bound : proofSize node ≤ N) :
    (mod_walk_m Tree.leaf node = Tree.leaf →
      EntriesOk N (pair_fst_m (pair_snd_m (pair_snd_m node)))) ∧
    (∀ row, mod_walk_m (Tree.stem row) node = Tree.leaf →
      EntriesOk N (pair_fst_m (pair_snd_m node))) ∧
    ImportsOk N node Tree.leaf ∧ ImportsOk N node (Tree.stem Tree.leaf) := by
  induction node with
  | leaf =>
    exact ⟨fun h => Tree.noConfusion h, fun _ h => Tree.noConfusion h,
      fun _ _ he _ => he, fun _ _ _ h => Tree.noConfusion h⟩
  | stem =>
    exact ⟨fun h => Tree.noConfusion h, fun _ h => Tree.noConfusion h,
      fun _ _ _ h => Tree.noConfusion h, fun _ _ _ h => Tree.noConfusion h⟩
  | fork l r il ir =>
    obtain ⟨dep, _, imports, edge⟩ := il (size_l bound)
    obtain ⟨_, body, tail, _⟩ := ir (size_r bound)
    refine ⟨?_, ?_, ?_, ?_⟩
    · intro h
      simp only [mod_walk_m, is_leaf_m, selT] at h
      exact body l (when_true h).2
    · intro row h
      simp only [mod_walk_m, is_leaf_m, is_stem_m, selT, triT, pair_fst_m] at h
      obtain ⟨hr, h⟩ := when_true h
      obtain ⟨es, pfs, rfl⟩ := is_fork_inv hr
      obtain ⟨hi, hc⟩ := when_true h
      exact check_module_go_m_sound (module_handler_sound row) N es _ pfs (size_r (size_r bound))
        (imports row t_empty_env EnvSat.empty hi) hc
    · intro row env he h
      simp only [mod_walk_m, is_leaf_m, is_stem_m, selT, triT, pair_fst_m, pair_snd_m] at h ⊢
      obtain ⟨hi, ht, e⟩ := when_some h
      refine Eq.mpr (congrArg (EnvSat [] N) e) ?_
      exact tail row _ (edge row env he hi) ht
    · intro row env he h
      simp only [mod_walk_m, is_leaf_m, is_stem_m, selT, triT, pair_fst_m, pair_snd_m] at h ⊢
      obtain ⟨hc, hi, e⟩ := when_some h
      refine Eq.mpr (congrArg (EnvSat [] N) e) ?_
      exact import_entries_ok (dep (when_true hc).2) r env he hi

theorem check_mod_sound_proved (row imports entries proofs : Tree)
    (h : EvalsTo t_check_mod (Tree.fork row (Tree.fork imports (Tree.fork entries proofs))) tTrue) :
    AllInhabit entries := by
  let m := Tree.fork row (Tree.fork imports (Tree.fork entries proofs))
  exact ((mod_walk_ok m (proofSize m) (Nat.le_refl _)).1
    (evalsTo_det (check_mod_l1 m) h)).sem

-- A policy on capabilities must respect the single implication W → WData.
def RowPolicy (P : Tree → Prop) (row : Tree) : Prop :=
  ∀ cap, row_has_m row cap = Tree.leaf → P cap

def ElimRow := RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = Tree.leaf)

private theorem absent {row cap} (fits : ElimRow row)
    (miss : row_has_m t_ROW_ELIM cap = tFalse) : row_has_m row cap = tFalse := by
  have h : row_has_m row cap ≠ Tree.leaf := fun hit => Tree.noConfusion (miss.symm.trans (fits cap hit))
  clear fits
  induction row with
  | leaf | stem => rfl
  | fork hd tl _ ih =>
    rw [row_has_m] at h ⊢
    exact selT_ind (P := fun x => x = tFalse) (fun e => absurd (selT_pos e) h) (fun e => ih (by rwa [selT_neg e] at h))

-- Ind.Check/App/Lex use tags 10–12. W.Unpack/App use 14 and 15.
def ElimRejects (g : Tree) (go : Tree → Tree) (ctx goal k : Tree) (tag : Nat) (args : Tree) : Prop :=
  let frame := Tree.fork ctx (Tree.fork goal (Tree.fork (Tree.fork (natToTree tag) args) k))
  (∀ x, EvalsTo g x (go x)) →
    EvalsTo2 t_H_ELIM g frame tFalse ∧
    ∀ row, ElimRow row → EvalsTo3 t_module_handler row g frame tFalse

private theorem refuse {g go ctx goal k tag args}
    (no : let op := Tree.fork (natToTree tag) args
          let f := Tree.fork ctx (Tree.fork goal (Tree.fork op k))
          H_ELIM_m g go f = tFalse ∧ module_handler_m t_ROW_ELIM g go f = tFalse ∧
          proj_pi_m op = Tree.leaf ∧ proj_univ_m op = Tree.leaf ∧
          proj_tree_rec_m op = Tree.leaf ∧ proj_w_rec_m op = Tree.leaf) :
    ElimRejects g go ctx goal k tag args := by
  intro hg
  obtain ⟨fixed, base, pi, univ, tr, wr⟩ := no
  refine ⟨⟨_, H_ELIM_l1 g go hg, fixed ▸ H_ELIM_l2 g go hg _⟩, ?_⟩
  intro row fits
  refine ⟨_, ⟨_, module_handler_l1 _, module_handler_l2 _ g go hg⟩, ?_⟩
  -- Cap.W and Cap.Ind have tags 3 and 2. Only the W data gate can vary here.
  have off := absent (cap := Tree.fork (natToTree 3) Tree.leaf) fits rfl
  have ind := absent (cap := Tree.fork (natToTree 2) Tree.leaf) fits rfl
  have nf : tree_eq_m row t_ROW_FULL ≠ Tree.leaf := by
    intro e
    rw [tree_eq_inv _ _ e] at off
    exact Tree.noConfusion (show Tree.leaf = tFalse from off)
  suffices module_handler_m row g go (Tree.fork ctx (Tree.fork goal
      (Tree.fork (Tree.fork (natToTree tag) args) k))) = tFalse from
    this ▸ module_handler_l3 row g go hg _
  unfold module_handler_m at base ⊢
  simp only [natToTree] at off ind
  rw [selT_neg nf, off, ind]
  simp only [pair_fst_m, pair_snd_m, triT, pi, univ, tr, wr] at base ⊢
  refine selT_ind (P := fun x => x = tFalse) (fun w => ?_) (fun w => ?_)
  · rw [selT_pos w] at base
    exact selT_ind (P := fun x => x = tFalse) (fun _ => base) (fun _ => rfl)
  · rw [selT_neg w] at base
    exact base

theorem elim_rejects_recursion (g go ctx goal k args) :
    let rejects := fun tag => ElimRejects g go ctx goal k tag args
    rejects 10 ∧ rejects 11 ∧ rejects 12 ∧ rejects 14 ∧ rejects 15 := by
  repeat' first | exact refuse ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩ | constructor

-- W.Check only reaches its induction branch for a fixpoint outside W data.
theorem elim_rejects_w_fix (g go env next goal k steps lvl tv vv)
    (eval : eval_goal_m env goal steps = Tree.stem (Tree.fork tv vv))
    (data : is_stem_m (Ty_wait_pair_m env t_W_h tv) ≠ Tree.leaf)
    (fix : is_fix_val_m vv = Tree.leaf) :
    ElimRejects g go (Tree.fork env next) goal k 13 (Tree.fork steps lvl) := by
  have reject : Ops_w_step_m g go tFalse (Tree.fork (Tree.fork env next)
      (Tree.fork goal (Tree.fork (Tree.fork Tree.leaf (Tree.fork steps lvl)) k))) = tFalse := by
    simp only [Ops_w_step_m, pair_fst_m, pair_snd_m, triT, eval, selT_neg data, fix]
    rfl
  exact refuse ⟨reject, reject, rfl, rfl, rfl, rfl⟩

-- Each hop selects a declared import, including edges that select no entries.
inductive ImportPath : Tree → Tree → Prop where
  | here (m) : ImportPath m m
  | step {row imports entries proofs dep ids dst}
      (edge : row_has_m imports (Tree.fork dep ids) = Tree.leaf)
      (path : ImportPath dep dst) :
      ImportPath (Tree.fork row (Tree.fork imports (Tree.fork entries proofs))) dst

private theorem import_checked {row imports entries proofs dep ids}
    (ok : mod_walk_m Tree.leaf (Tree.fork row (Tree.fork imports (Tree.fork entries proofs))) = Tree.leaf)
    (edge : row_has_m imports (Tree.fork dep ids) = Tree.leaf) :
    row_subset_m (pair_fst_m dep) row = Tree.leaf ∧ mod_walk_m Tree.leaf dep = Tree.leaf := by
  simp only [mod_walk_m, is_leaf_m, is_fork_m, is_stem_m, selT, triT, pair_fst_m, pair_snd_m] at ok
  have list : is_stem_m (mod_walk_m (Tree.fork tTrue (Tree.fork row t_empty_env)) imports) = Tree.leaf :=
    (when_true (when_true ok).2).1
  clear ok
  generalize t_empty_env = env at list
  induction imports generalizing env with
  | leaf | stem => exact Tree.noConfusion edge
  | fork hd tl _ ih =>
    simp only [mod_walk_m, is_leaf_m, is_stem_m, selT, triT, pair_fst_m, pair_snd_m] at list
    obtain ⟨hi, ht, _⟩ := when_some list
    rw [row_has_m] at edge
    rcases selT_cases edge with ⟨eq, _⟩ | ⟨_, rest⟩
    · rw [tree_eq_inv _ _ eq] at hi
      simp only [mod_walk_m, is_leaf_m, is_stem_m, selT, triT, pair_fst_m, pair_snd_m] at hi
      exact when_true (when_some hi).1
    · exact ih rest _ ht

theorem import_policy {P : Tree → Prop} {m dst : Tree}
    (weaken : P (Tree.fork (natToTree 3) Tree.leaf) → P (Tree.fork (natToTree 4) Tree.leaf))
    (path : ImportPath m dst)
    (ok : mod_walk_m Tree.leaf m = Tree.leaf) (safe : RowPolicy P (pair_fst_m m)) :
    RowPolicy P (pair_fst_m dst) := by
  induction path with
  | here => exact safe
  | @step row _ _ _ dep _ _ edge _ ih =>
    obtain ⟨sub, checked⟩ := import_checked ok edge
    apply ih checked
    intro cap has
    generalize pair_fst_m dep = child at sub has
    induction child with
    | leaf => exact Tree.noConfusion has
    | stem => exact Tree.noConfusion sub
    | fork hd tl _ tail =>
      rw [row_subset_m] at sub
      rw [row_has_m] at has
      obtain ⟨head, rest⟩ := when_true sub
      rcases selT_cases has with ⟨eq, _⟩ | ⟨_, more⟩
      · rw [← tree_eq_inv _ _ eq]
        rcases selT_cases head with ⟨h, _⟩ | ⟨_, w⟩
        · exact safe hd h
        · rw [tree_eq_inv _ _ (when_true w).1]
          exact weaken (safe _ (when_true w).2)
      · exact tail rest more

theorem elim_import {body dst}
    (ok : EvalsTo t_check_mod (Tree.fork t_ROW_ELIM body) tTrue)
    (path : ImportPath (Tree.fork t_ROW_ELIM body) dst) : ElimRow (pair_fst_m dst) := by
  exact import_policy (P := fun c => row_has_m t_ROW_ELIM c = Tree.leaf)
    (fun _ => rfl) path (evalsTo_det (check_mod_l1 _) ok) (fun _ h => h)

section
open SoundStore

-- W descent observes the interleaving of child edges (12) and barriers (13).
def wLog (tag : Tree) : Bool :=
  matchesTag (natToTree 13) tag || matchesTag (natToTree 12) tag

theorem w_reader (xs f B child parent : Tree) :
    env_w_desc_m (log wLog xs) f B child parent = env_w_desc_m xs f B child parent := by
  induction xs generalizing child with
  | leaf | stem => rfl
  | fork l _ _ ih =>
    cases r : tree_eq_m (pair_fst_m l) (natToTree 13) <;>
    cases d : tree_eq_m (pair_fst_m l) (natToTree 12) <;>
      simp only [log, wLog, matchesTag, r, d, Bool.true_or, Bool.false_or, ite_true,
        Bool.false_eq_true, ite_false, env_w_desc_m, ih, selT] <;>
      cases is_fork_m l <;> rfl

-- Resolving an atom or an entire value depends only on substitution entries.
theorem resolve_log (xs v : Tree) :
    resolve_head_m (log (matchesTag (natToTree 1)) xs) v = resolve_head_m xs v ∧
    deep_resolve_m (log (matchesTag (natToTree 1)) xs) v = deep_resolve_m xs v := by
  change resolve_head_m (log (matchesTag (Tree.fork .leaf .leaf)) xs) v = _ ∧
    deep_resolve_m (log (matchesTag (Tree.fork .leaf .leaf)) xs) v = _
  induction xs generalizing v with
  | leaf | stem => exact ⟨rfl, rfl⟩
  | fork l xs _ ih =>
    have head := fun u => (ih u).1
    have deep := fun u => (ih u).2
    cases h : tree_eq_m (pair_fst_m l) (Tree.fork Tree.leaf Tree.leaf) <;>
      simp only [log, matchesTag, h,
        ite_true, Bool.false_eq_true, ite_false, resolve_head_m, deep_resolve_m, head, deep, selT, and_self]
    all_goals
      constructor
      · cases e : v_is_sym_m v
        · rfl
        all_goals cases xs <;> simp only [resolve_head_m, e, selT]
      · cases e : is_stem_m v
        · cases xs <;> simp only [deep_resolve_m, e, selT]
        all_goals rfl

-- Keep the equality context fixed while filtering the memo log.
theorem memo_log (xs full f x : Tree) :
    env_lookup_memo_m (log (matchesTag (natToTree 9)) xs) full f x = env_lookup_memo_m xs full f x := by
  induction xs with
  | leaf | stem => rfl
  | fork l _ _ ih =>
    cases h : tree_eq_m (pair_fst_m l) (natToTree 9) <;>
      simp only [log, matchesTag, h, ite_true, Bool.false_eq_true, ite_false, env_lookup_memo_m, ih, selT] <;>
      cases is_fork_m l <;> rfl

private theorem match_eq {t k} (h : matchesTag t k = true) : k = t := by
  unfold matchesTag at h
  split at h
  · exact tree_eq_inv _ _ (by assumption)
  · contradiction

-- A shared push history determines these queries, including W barriers.
theorem store_observations {s t home x y} (h : SameHistory s t home x y)
    (barrier : home (natToTree 13) = home (natToTree 12)) (tag k v f B c p full : Tree) :
    pair_fst_m x = pair_fst_m y ∧
    env_lookup_memo_m (s.read (home (natToTree 9)) x) full f k =
      env_lookup_memo_m (t.read (home (natToTree 9)) y) full f k ∧
    env_lookup_tagged_m (s.read (home tag) x) tag k = env_lookup_tagged_m (t.read (home tag) y) tag k ∧
    env_has_pair_m (s.read (home tag) x) tag k v = env_has_pair_m (t.read (home tag) y) tag k v ∧
    resolve_head_m (s.read (home (natToTree 1)) x) v = resolve_head_m (t.read (home (natToTree 1)) y) v ∧
    deep_resolve_m (s.read (home (natToTree 1)) x) v = deep_resolve_m (t.read (home (natToTree 1)) y) v ∧
    env_w_desc_m (s.read (home (natToTree 12)) x) f B c p =
      env_w_desc_m (t.read (home (natToTree 12)) y) f B c p := by
  constructor
  · induction h with
    | empty => rw [s.clear, t.clear]
    | push _ _ ih => rw [s.flag, t.flag, ih]
  have hm := h.project (matchesTag (natToTree 9)) (home (natToTree 9)) (fun _ e => congrArg home (match_eq e))
  refine ⟨by rw [← memo_log, hm, memo_log], ?_⟩
  have ht := h.project (matchesTag tag) (home tag) (fun _ e => congrArg home (match_eq e))
  have hw := h.project wLog (home (natToTree 12)) (by
    intro i e
    rcases Bool.or_eq_true_iff.mp e with r | d
    · exact (congrArg home (match_eq r)).trans barrier
    · exact congrArg home (match_eq d))
  obtain ⟨get, has⟩ := readers (s.read (home tag) x) tag k v
  rw [ht] at get has
  obtain ⟨get', has'⟩ := readers (t.read (home tag) y) tag k v
  have hs := h.project (matchesTag (natToTree 1)) (home (natToTree 1)) (fun _ e => congrArg home (match_eq e))
  obtain ⟨sh, sd⟩ := resolve_log (s.read (home (natToTree 1)) x) v
  rw [hs] at sh sd
  obtain ⟨sh', sd'⟩ := resolve_log (t.read (home (natToTree 1)) y) v
  exact ⟨get.symm.trans get', has.symm.trans has', sh.symm.trans sh', sd.symm.trans sd',
    by rw [← w_reader, hw, w_reader]⟩

end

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
  check_mod_sound         := check_mod_sound_proved

#print axioms bProofs
#print axioms elim_rejects_recursion
#print axioms elim_rejects_w_fix
#print axioms elim_import
#print axioms store_partition
#print axioms SoundStore.SameHistory.project
#print axioms store_observations

end DispCore
