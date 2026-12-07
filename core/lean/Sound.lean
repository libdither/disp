/-
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Modular Handler Soundness (Lean 4)
  ============================================================================================
  Each of the 5 effect handlers is proved sound INDEPENDENTLY (`SoundHandlerStep`),
  then composed via `chain_h_sound` (4 lines) and lifted through `eff_engine_sound`
  to EVERY valid handler stack (`ValidStack h`).
-/
import Tree
import KernelTree
import Lift
import KernelLift
import Spec
import Sem
import Model

namespace DispCore
open KernelTree KernelLift

set_option maxRecDepth 100000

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

private theorem selT_ne {c a b : Tree} (h : c ≠ Tree.leaf) : selT c a b = b := by
  cases c <;> first | exact absurd rfl h | rfl

-- ================================================================
-- 1. Fuel, Goal Soundness, and Handler Soundness Interfaces
-- ================================================================

def flen : Tree → Nat
  | Tree.leaf => 0
  | Tree.stem x => flen x + 1
  | Tree.fork _ x => flen x + 1

def GoalOk (N : Nat) (ρ : List Tree) (env : Tree) (goal : Tree) : Prop :=
  ∀ M_T M_v,
    EnvSat ρ N env →
    Sim ρ (pair_fst_m goal) M_T →
    Sim ρ (pair_snd_m goal) M_v →
    ∃ T t, Reaches M_T T ∧ Reaches M_v t ∧ BLo (N + 1) T t

def GoOk (N : Nat) (goM : Tree → Tree) : Prop :=
  ∀ ρ env goal pf,
    goM (Tree.fork (Tree.fork env (lenT ρ)) (Tree.fork goal pf)) = Tree.leaf →
    GoalOk N ρ env goal

/-- Soundness contract for an individual handler step (`h_*_step_m`). -/
def SoundHandlerStep (stepM : Tree → (Tree → Tree) → Tree → Tree) : Prop :=
  ∀ N0 N go goM fl1 ρ env goal op k,
    N0 < N →
    GoOk N0 goM →
    stepM go goM (Tree.fork fl1 (Tree.fork (Tree.fork env (lenT ρ)) (Tree.fork goal (Tree.fork op k)))) = Tree.stem Tree.leaf →
    GoalOk N ρ env goal

/-- Soundness contract for a composed handler (`hM : go -> goM -> frame -> Bool`). -/
def SoundHandler (hM : Tree → (Tree → Tree) → Tree → Tree) : Prop :=
  ∀ N0 N go goM fl1 ρ env goal op k,
    N0 < N →
    GoOk N0 goM →
    hM go goM (Tree.fork fl1 (Tree.fork (Tree.fork env (lenT ρ)) (Tree.fork goal (Tree.fork op k)))) = Tree.leaf →
    GoalOk N ρ env goal

theorem h_fail_sound : SoundHandler h_fail_m := by
  intro _ _ _ _ _ _ _ _ _ _ _ _ h
  exact Tree.noConfusion h

theorem chain_h_sound {stepM nextM : Tree → (Tree → Tree) → Tree → Tree}
    (hs : SoundHandlerStep stepM) (hn : SoundHandler nextM) :
    SoundHandler (fun go goM fr => selT (is_stem_m (stepM go goM fr)) (pair_fst_m (stepM go goM fr)) (nextM go goM fr)) := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  rcases selT_cases h with ⟨hst, hval⟩ | ⟨_, hnext⟩
  · obtain ⟨v, hv⟩ := is_stem_inv hst
    rw [hv] at hval
    have ev : v = Tree.leaf := hval
    subst ev
    exact hs N0 N go goM fl1 ρ env goal op k hlt hgo hv
  · exact hn N0 N go goM fl1 ρ env goal op k hlt hgo hnext

-- ================================================================
-- 2. Shared Handler Helpers (`call_k`, `step_hyp_branch`, `check_univ_fam`, `check_fn_call`)
-- ================================================================

theorem call_k_sound {N0 : Nat} {go : Tree} {goM : Tree → Tree} {fl env goal k arg : Tree} {ρ : List Tree}
    (hgo : GoOk N0 goM)
    (h : call_k_m go goM fl (Tree.fork env (lenT ρ)) goal k arg = Tree.leaf) :
    GoalOk N0 ρ env goal := by
  unfold call_k_m at h
  rcases selT_cases h with ⟨_, hreq⟩ | ⟨_, hf⟩
  · exact hgo ρ env goal _ hreq
  · exact Tree.noConfusion hf

theorem goalOk_upgrade {N0 N : Nat} {ρ : List Tree} {env goal : Tree}
    (hle : N0 ≤ N) (h : GoalOk N0 ρ env goal) : GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  obtain ⟨T, t, hT, ht, hlo⟩ := h M_T M_v (envSat_le hle hE) hST hSv
  exact ⟨T, t, hT, ht, BLo_le (Nat.add_le_add_right hle 1) T t hlo⟩

theorem step_hyp_branch_sound {N0 : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env_c env0 goal k br_arg steps m0 : Tree} {ρ : List Tree}
    (hgo : GoOk N0 goM) (hE : EnvSat ρ N0 env0) (hI : InvSim ρ m0)
    (h : step_hyp_branch_m go goM fl (Tree.fork env_c (lenT ρ)) goal k br_arg env0 steps m0 = Tree.leaf) :
    GoalOk N0 ρ env0 goal := by
  unfold step_hyp_branch_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  have hI1 := m_steps_env_inv (fl := fl) hE steps hI
  generalize m_steps_env_m fl env0 Tree.leaf steps m0 = m at hI1 h
  rcases selT_cases h with ⟨hfk, h0⟩ | ⟨_, hck⟩
  · obtain ⟨t0, d0, rfl⟩ := is_fork_inv hfk
    simp only [pair_fst_m, pair_snd_m, triT] at h0
    rcases selT_cases h0 with ⟨hd, hres⟩ | ⟨_, h1⟩
    · have et0 : t0 = Tree.leaf := tree_eq_inv _ _ hd; subst et0
      rcases selT_cases hres with ⟨hfls, _⟩ | ⟨_, hck⟩
      · rcases hI1 with hhalt | ⟨M', hdm, hr⟩
        · cases hhalt
        · cases hdm with
          | done hrv =>
            have hrv' := resolve_sound hE (natToTree 16) hrv
            have e := tree_eq_inv _ _ hfls; rw [e] at hrv'
            have e2 := den_conc_inv hrv'
            have e3 := mAdvance_det hr (reaches_done _)
            rw [e2] at e3; exact Tree.noConfusion e3
      · exact call_k_sound hgo hck
    · rcases selT_cases h1 with ⟨hst, h2⟩ | ⟨_, hck⟩
      · have et0 : t0 = N2 := tree_eq_inv _ _ hst; subst et0
        have hE1 : EnvSat ρ N0 (selT (is_leaf_m (pair_snd_m (pair_snd_m d0)))
            (learn_stuck_m env0 (pair_fst_m d0) (pair_fst_m (pair_snd_m d0))) env0) := by
          refine selT_ind (P := EnvSat ρ N0) (fun hnil => ?_) (fun _ => hE)
          rcases hI1 with hhalt | ⟨M', hdm, hr⟩
          · unfold t_m_halt at hhalt
            injection hhalt with _ hp
            rw [hp] at hnil; exact Tree.noConfusion hnil
          · cases hdm with
            | stuck hq hw hst0 =>
              have es := is_leaf_inv hnil
              simp only [pair_fst_m, pair_snd_m, triT] at es
              rw [es] at hst0; cases hst0
              exact learn_stuck_sound hE hq hw hr
        intro M_T M_v _ hST hSv
        exact call_k_sound hgo h2 M_T M_v hE1 hST hSv
      · exact call_k_sound hgo hck
  · exact call_k_sound hgo hck

theorem check_univ_fam_sound {N0 : Nat} {go : Tree} {goM : Tree → Tree}
    {env A fam pA pB TA TF : Tree} {ρ : List Tree} {k : Nat}
    (hgo : GoOk N0 goM) (hE : EnvSat ρ N0 env) (hA : Den ρ A TA) (hF : Den ρ fam TF)
    (h : check_univ_fam_m go goM (Tree.fork env (lenT ρ)) (natToTree k) A fam pA pB = Tree.leaf) :
    ∃ PA, TySem k TA PA ∧
      (∀ a, PA a → ∃ B, EvalsTo TF a B) ∧
      (∀ a B, PA a → EvalsTo TF a B → ∃ Q, TySem k B Q) := by
  unfold check_univ_fam_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hgoA, hrest⟩ | ⟨_, hf⟩
  · have hGA := hgo ρ env _ pA hgoA (Machine.done (tUniv k)) (Machine.done TA)
      hE (sim_den (DenMach.done (Den.conc _))) (sim_den (DenMach.done hA))
    obtain ⟨Tu, TA', hTu, hTA', hloA⟩ := hGA
    have e1 : Tu = tUniv k := mAdvance_det hTu (reaches_done _); subst e1
    have e2 : TA' = TA := mAdvance_det hTA' (reaches_done _); subst e2
    obtain ⟨PA, hPA⟩ := BLo_univ_inv hloA
    refine ⟨PA, hPA, ?_, ?_⟩
    · intro a ha
      rcases selT_cases hrest with ⟨hk, hgoB⟩ | ⟨_, hgoB⟩
      · obtain ⟨TB, rfl, hTB⟩ := v_k_shaped_sound hk hF
        exact ⟨TB, evals_K TB a⟩
      · have hE1 : EnvSat (ρ ++ [a]) N0 (assume_ty_m env A (lenT ρ)) :=
          assume_ty_sound (envSat_ext (ext_app ρ [a]) hE) (symAt_len ρ a [])
            (den_ext (ext_app ρ [a]) hA) ((bridge (N0 + 1) hPA a).2 ha)
        rw [← lenT_snoc ρ a] at hgoB
        have hGB := hgo (ρ ++ [a]) _ _ pB hgoB (Machine.done (tUniv k)) (Machine.run TF a [])
          hE1 (sim_den (DenMach.done (Den.conc _)))
          (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hF) (Den.sym (symAt_len ρ a [])) DenStack.nil))
        obtain ⟨_, B, _, hB, _⟩ := hGB
        exact ⟨B, hB⟩
    · intro a B ha hFB
      rcases selT_cases hrest with ⟨hk, hgoB⟩ | ⟨_, hgoB⟩
      · obtain ⟨TB, rfl, hTB⟩ := v_k_shaped_sound hk hF
        have eB : B = TB := evalsTo_det hFB (evals_K TB a); subst eB
        have hGB := hgo ρ env _ pB hgoB (Machine.done (tUniv k)) (Machine.done B)
          hE (sim_den (DenMach.done (Den.conc _))) (sim_den (DenMach.done hTB))
        obtain ⟨Tu, TB', hTu, hTB', hloB⟩ := hGB
        have e1 : Tu = tUniv k := mAdvance_det hTu (reaches_done _); subst e1
        have e2 : TB' = B := mAdvance_det hTB' (reaches_done _); subst e2
        exact BLo_univ_inv hloB
      · have hE1 : EnvSat (ρ ++ [a]) N0 (assume_ty_m env A (lenT ρ)) :=
          assume_ty_sound (envSat_ext (ext_app ρ [a]) hE) (symAt_len ρ a [])
            (den_ext (ext_app ρ [a]) hA) ((bridge (N0 + 1) hPA a).2 ha)
        rw [← lenT_snoc ρ a] at hgoB
        have hGB := hgo (ρ ++ [a]) _ _ pB hgoB (Machine.done (tUniv k)) (Machine.run TF a [])
          hE1 (sim_den (DenMach.done (Den.conc _)))
          (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hF) (Den.sym (symAt_len ρ a [])) DenStack.nil))
        obtain ⟨Tu, B', hTu, hB', hloB⟩ := hGB
        have e1 : Tu = tUniv k := mAdvance_det hTu (reaches_done _); subst e1
        have e2 : B' = B := evalsTo_det hB' hFB; subst e2
        exact BLo_univ_inv hloB
  · exact Tree.noConfusion hf

theorem check_fn_call_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal f A fam x steps pf_x k tf TA TF : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM) (hE : EnvSat ρ N env)
    (hf : Den ρ f tf) (hA : Den ρ A TA) (hF : Den ρ fam TF)
    (hcall : ∀ tx, Den ρ x tx → BLo N TA tx → ∀ B, EvalsTo TF tx B → ∃ y, EvalsTo tf tx y ∧ BUp N B y)
    (h : check_fn_call_m go goM fl (Tree.fork env (lenT ρ)) goal f A fam x steps pf_x k = Tree.leaf) :
    GoalOk N ρ env goal := by
  unfold check_fn_call_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hc, hrest⟩ | ⟨_, hf0⟩
  · obtain ⟨hwf, hgoX⟩ := and_inv hc
    obtain ⟨tx, hx⟩ := v_wf_den (natToTree 16) hwf
    have hE0 := envSat_le (Nat.le_of_lt hlt) hE
    have hGX := hgo ρ env _ pf_x hgoX (Machine.done TA) (Machine.done tx)
      hE0 (sim_den (DenMach.done hA)) (sim_den (DenMach.done hx))
    obtain ⟨TA', tx', hTA', htx', hloX⟩ := hGX
    have e1 : TA' = TA := mAdvance_det hTA' (reaches_done _); subst TA'
    have e2 : tx' = tx := mAdvance_det htx' (reaches_done _); subst tx'
    rcases selT_cases hrest with ⟨hstem, hck⟩ | ⟨_, hf1⟩
    · obtain ⟨rv, hrv⟩ := is_stem_inv hstem
      obtain ⟨B, hFB, hB⟩ := eval_mach_sim hE0 (sim_den (DenMach.run hF hx DenStack.nil)) hrv
      obtain ⟨y, hfy, hBy⟩ := hcall tx hx (BLo_le hlt TA tx hloX) B hFB
      have hE1 : EnvSat (ρ ++ [y]) N0 (assume_ty_m env rv (lenT ρ)) :=
        assume_ty_sound (envSat_ext (ext_app ρ [y]) hE0) (symAt_len ρ y [])
          (den_ext (ext_app ρ [y]) hB) (BUp_le hlt B y hBy)
      have hE2 : EnvSat (ρ ++ [y]) N0
          (Tree.fork (Tree.fork (natToTree 9) (Tree.fork (Tree.fork f x) (lenT ρ)))
            (assume_ty_m env rv (lenT ρ))) :=
        EnvSat.cons (LayerSat.memo (den_ext (ext_app ρ [y]) hf) (den_ext (ext_app ρ [y]) hx)
          (symAt_len ρ y []) hfy) hE1
      rw [hrv] at hck; simp only [pair_fst_m, triT] at hck
      rw [← lenT_snoc ρ y] at hck
      intro M_T M_v _ hST hSv
      obtain ⟨T, t, hT, ht, hlo⟩ :=
        call_k_sound hgo hck M_T M_v hE2 (sim_ext (ext_app ρ [y]) hST) (sim_ext (ext_app ρ [y]) hSv)
      exact ⟨T, t, hT, ht, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
    · exact Tree.noConfusion hf1
  · exact Tree.noConfusion hf0

-- ================================================================
-- 3. Handler 1: `h_pure_step` (raw predicates, `Eq`, `Sigma`, splits, `StepHyp`, `Refute`, `Cut`)
-- ================================================================

theorem op_run_sound {N : Nat} {fl env nx goal steps : Tree} {ρ : List Tree}
    (h : op_run_m fl (Tree.fork env nx) goal steps = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_run_m at h
  rcases selT_cases h with ⟨hboth, h1⟩ | ⟨_, hf⟩
  · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
    obtain ⟨tv, htv⟩ := is_stem_inv hSTo
    obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
    obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
    obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
    rw [htv, hvv] at h1
    simp only [pair_fst_m, triT] at h1
    rcases selT_cases h1 with ⟨_, hf⟩ | ⟨hshape, h2⟩
    · exact Tree.noConfusion hf
    · have hok : EvalsTo T t tTrue → BLo (N + 1) T t := by
        intro hev
        rcases or_inv (not_false_inv hshape) with hps | heq
        · have hp := v_is_pred_shape_sound (fl := natToTree 8) hps hDT
          exact BLo_of_LoK (by rw [tyKind_pred hp]; exact hev)
        · obtain ⟨p, rfl, hp⟩ := is_eq_ty_sound hE heq hDT
          cases p with
          | leaf =>
            have hEq : EvalsTo (Tree.fork (Tree.stem t_Eq_h) (Tree.fork Tree.leaf Tree.leaf)) t (Eq_h_m t Tree.leaf) :=
              evals_S (Eq_h_l1 t) (evals_K _ _) (Eq_h_l2 t Tree.leaf)
            have e0 := evalsTo_det hEq hev
            cases t <;> exact Tree.noConfusion e0
          | stem sc =>
            have hEq : EvalsTo (Tree.fork (Tree.stem t_Eq_h) (Tree.fork Tree.leaf (Tree.stem sc))) t (Eq_h_m t (Tree.stem sc)) :=
              evals_S (Eq_h_l1 t) (evals_K _ _) (Eq_h_l2 t (Tree.stem sc))
            have e0 := evalsTo_det hEq hev
            cases t <;> exact Tree.noConfusion e0
          | fork a b =>
            exact BLo_of_LoK (by rw [show Tree.fork (Tree.stem t_Eq_h) (Tree.fork Tree.leaf (Tree.fork a b)) = tEq a b from rfl, tyKind_eq]; exact tEq_eval_true_inv hev)
      refine ⟨T, t, hRT, hRt, hok ?_⟩
      rcases selT_cases h2 with ⟨hk, _⟩ | ⟨_, h3⟩
      · obtain ⟨hks, hr⟩ := and_inv hk
        obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hks hDT
        have e := tree_eq_inv _ _ hr; rw [e] at hw
        have e2 := den_conc_inv hw; subst e2
        exact K_eval_true t
      · rcases selT_cases h3 with ⟨hp, _⟩ | ⟨_, h4⟩
        · obtain ⟨hsym, hhp⟩ := and_inv hp
          obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
          obtain ⟨l, hlay, ht, hk1, hk2⟩ := has_pair_sat hE hhp
          obtain ⟨u0, P0, t0, tP0, rfl, hu0, hP0, hev⟩ := layer_inv3 hlay ht
          have e1 : u0 = u := hk1; have e2 : P0 = tv := hk2; subst e1; subst e2
          have et := Option.some.inj (hu0.symm.trans (den_sym_inv hDt)); subst et
          rw [den_det hDT hP0]; exact hev
        · have hSim := m_steps_env_sim (fl := fl) hE steps (sim_den (DenMach.run hDT hDt DenStack.nil))
          generalize m_steps_env_m fl env (Tree.stem Tree.leaf) steps
            (Tree.fork N1 (Tree.fork tv (Tree.fork vv Tree.leaf))) = res at hSim h4
          rcases selT_cases h4 with ⟨hd, hr⟩ | ⟨_, hf⟩
          · obtain ⟨rv, rfl⟩ := v_is_stem_v_inv hd
            obtain ⟨M', hdm, hreach⟩ := hSim
            cases hdm with
            | done hrv =>
              have hrv' := resolve_sound hE (natToTree 16) hrv
              simp only [pair_snd_m, triT] at hr
              have e := tree_eq_inv _ _ hr; rw [e] at hrv'
              have e2 := den_conc_inv hrv'
              rw [e2] at hreach
              exact hreach _ (reaches_done _)
          · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem op_eq_intro_sound {N : Nat} {fl env nx goal steps : Tree} {ρ : List Tree}
    (h : op_eq_intro_m fl (Tree.fork env nx) goal steps = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_eq_intro_m at h
  rcases selT_cases h with ⟨hboth, h1⟩ | ⟨_, hf⟩
  · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
    obtain ⟨tv, htv⟩ := is_stem_inv hSTo
    obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
    obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
    obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
    rw [htv, hvv] at h1
    simp only [pair_fst_m, triT] at h1
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, hf⟩
    · obtain ⟨hwe, hlf⟩ := and_inv hc
      obtain ⟨p, rfl, hp⟩ := is_eq_ty_sound hE hwe hDT
      have et := v_is_leaf_sound hlf hDt; subst et
      obtain ⟨hfk, heq⟩ := and_inv h2
      obtain ⟨a, b, rfl, ha, hb⟩ := v_is_fork_sound hfk hp
      have eab := (check_eq_sound hE fl ha hb).1 (tree_eq_inv _ _ heq); subst eab
      exact ⟨tEq a a, Tree.leaf, hRT, hRt, BLo_of_LoK (by rw [tyKind_eq]; exact ⟨rfl, rfl⟩)⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem op_refute_sound {N : Nat} {fl env nx u P steps goal : Tree} {ρ : List Tree}
    (h : op_refute_m fl (Tree.fork env nx) u P steps = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE _ _
  unfold op_refute_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hp, _⟩ | ⟨_, h1⟩
  · exact absurd hp (env_not_pruned hE)
  · rcases selT_cases h1 with ⟨hhp, h2⟩ | ⟨_, hf⟩
    · obtain ⟨l, hlay, ht, hk1, hk2⟩ := has_pair_sat hE hhp
      obtain ⟨u0, P0, t0, tP0, rfl, hu0, hP0, hev⟩ := layer_inv3 hlay ht
      have e1 : u0 = u := hk1; have e2 : P0 = P := hk2
      rw [e1] at hu0; rw [e2] at hP0
      have hSim0 := m_step_core_sim (resolve_sound hE (natToTree 16) hP0) (resolve_sound hE (natToTree 16) (Den.sym hu0)) DenStack.nil
      have hSim := m_steps_env_sim (fl := fl) hE steps hSim0
      unfold m_steps_hyp_m at h2
      generalize m_steps_env_m fl env (Tree.stem Tree.leaf) steps
        (m_step_core_go_m (Tree.stem Tree.leaf) (resolve_head_m (natToTree 16) env P)
          (resolve_head_m (natToTree 16) env (Tree.fork N2 u)) Tree.leaf) = res at hSim h2
      rcases selT_cases h2 with ⟨hd, hr⟩ | ⟨_, hf⟩
      · obtain ⟨rv, rfl⟩ := v_is_stem_v_inv hd
        obtain ⟨M', hdm, hreach⟩ := hSim
        cases hdm with
        | done hrv =>
          have hrv' := resolve_sound hE (natToTree 16) hrv
          have e := tree_eq_inv _ _ hr; rw [e] at hrv'
          have e2 := den_conc_inv hrv'
          have hf' := hreach _ (reaches_done _)
          rw [e2] at hf'
          exact Tree.noConfusion (evalsTo_det hev hf')
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf

theorem op_step_hyp_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal k u P steps : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_step_hyp_m go goM fl (Tree.fork env (lenT ρ)) goal k u P steps = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_step_hyp_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, hf⟩ | ⟨hhp_n, h1⟩
  · exact Tree.noConfusion hf
  · have hE0 := envSat_le (Nat.le_of_lt hlt) hE
    obtain ⟨l, hlay, ht, hk1, hk2⟩ := has_pair_sat hE0 (not_false_inv hhp_n)
    obtain ⟨u0, P0, t0, tP0, rfl, hu0, hP0, hev⟩ := layer_inv3 hlay ht
    have e1 : u0 = u := hk1; have e2 : P0 = P := hk2
    rw [e1] at hu0; rw [e2] at hP0
    have hI0 := m_step_core_inv (resolve_sound hE0 (natToTree 16) hP0) (resolve_sound hE0 (natToTree 16) (Den.sym hu0)) DenStack.nil hev
    have hI1 := m_steps_env_inv (fl := fl) hE0 steps hI0
    unfold m_steps_hyp_m at h1
    generalize m_steps_env_m fl env Tree.leaf steps
      (m_step_core_go_m Tree.leaf (resolve_head_m (natToTree 16) env P)
        (resolve_head_m (natToTree 16) env (Tree.fork N2 u)) Tree.leaf) = m at hI1 h1
    rcases selT_cases h1 with ⟨hfk, h1a⟩ | ⟨_, hf⟩
    · obtain ⟨t0', d0, rfl⟩ := is_fork_inv hfk
      simp only [pair_fst_m, pair_snd_m, triT] at h1a
      rcases selT_cases h1a with ⟨hd, hr⟩ | ⟨_, h2⟩
      · have et0 : t0' = Tree.leaf := tree_eq_inv _ _ hd; subst et0
        rcases hI1 with hhalt | ⟨M', hdm, hreach⟩
        · cases hhalt
        · cases hdm with
          | done hrv =>
            have hrv' := resolve_sound hE0 (natToTree 16) hrv
            have e := tree_eq_inv _ _ hr; rw [e] at hrv'
            have e2 := den_conc_inv hrv'
            have e3 := mAdvance_det hreach (reaches_done _)
            rw [e2] at e3; exact Tree.noConfusion e3
      · rcases selT_cases h2 with ⟨hst, h3⟩ | ⟨_, hf⟩
        · have et0 : t0' = N2 := tree_eq_inv _ _ hst; subst et0
          rcases hI1 with hhalt | ⟨M', hdm, hreach⟩
          · -- `t_m_halt` has non-nil `st` whose head is `FTo`, not `FRes`: all 3 branches are false!
            unfold t_m_halt at hhalt
            injection hhalt with _ hd0
            rw [hd0] at h3
            rcases selT_cases h3 with ⟨hnil, _⟩ | ⟨_, h4⟩
            · exact Tree.noConfusion hnil
            · rcases selT_cases h4 with ⟨hres, _⟩ | ⟨_, h5⟩
              · exact Tree.noConfusion (and_inv hres).1
              · rcases selT_cases h5 with ⟨hres, _⟩ | ⟨_, hf⟩
                · exact Tree.noConfusion (and_inv hres).1
                · exact Tree.noConfusion hf
          · cases hdm with
            | @stuck q w st tq tw fs hq hw hst0 =>
              simp only [pair_fst_m, pair_snd_m, triT] at h3
              rcases selT_cases h3 with ⟨hnil, hck⟩ | ⟨_, h4⟩
              · have es := is_leaf_inv hnil; rw [es] at hst0; cases hst0
                have hE1 := learn_stuck_sound hE0 hq hw hreach
                obtain ⟨T, t, hRT, hRt, hlo⟩ := call_k_sound hgo hck M_T M_v hE1 hST hSv
                exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
              · rcases selT_cases h4 with ⟨hcond, hbr⟩ | ⟨_, h5⟩
                · obtain ⟨hfres, heqc⟩ := and_inv hcond
                  obtain ⟨hbr1, hbr2⟩ := and_inv hbr
                  cases hst0 with
                  | nil => exact Tree.noConfusion hfres
                  | to _ _ => exact Tree.noConfusion hfres
                  | s _ _ _ => exact Tree.noConfusion hfres
                  | res hfn hst' =>
                    simp only [pair_fst_m, pair_snd_m, triT] at heqc hbr1 hbr2
                    have ec := tree_eq_inv _ _ heqc; rw [ec] at hfn
                    have ec2 := den_conc_inv hfn; subst ec2
                    obtain ⟨r, hr, hd'⟩ := reaches_evals_inv hreach
                    rw [mDeliver_res] at hd'
                    obtain ⟨y, hy, hd2⟩ := reaches_evals_inv hd'
                    cases r with
                    | leaf =>
                      have ey := evalsTo_det hy cond_eval_true; subst ey
                      have hE1 := learn_stuck_sound hE0 hq hw hr
                      have hIbr := inv_deliver hst' (Den.conc t_cond_t) hd2
                      obtain ⟨T, t, hRT, hRt, hlo⟩ := step_hyp_branch_sound hgo hE1 hIbr hbr1 M_T M_v hE1 hST hSv
                      exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                    | stem _ =>
                      have ey := evalsTo_det hy (cond_eval_false (fun e => Tree.noConfusion e)); subst ey
                      have hIbr := inv_deliver hst' (Den.conc t_cond_f) hd2
                      obtain ⟨T, t, hRT, hRt, hlo⟩ := step_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv
                      exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                    | fork _ _ =>
                      have ey := evalsTo_det hy (cond_eval_false (fun e => Tree.noConfusion e)); subst ey
                      have hIbr := inv_deliver hst' (Den.conc t_cond_f) hd2
                      obtain ⟨T, t, hRT, hRt, hlo⟩ := step_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv
                      exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                · rcases selT_cases h5 with ⟨hsel, hbr⟩ | ⟨_, hf⟩
                  · obtain ⟨hfres, hisel⟩ := and_inv hsel
                    obtain ⟨hbr1, hbr2⟩ := and_inv hbr
                    cases hst0 with
                    | nil => exact Tree.noConfusion hfres
                    | to _ _ => exact Tree.noConfusion hfres
                    | s _ _ _ => exact Tree.noConfusion hfres
                    | res hfn hst' =>
                      simp only [pair_fst_m, pair_snd_m, triT] at hisel hbr1 hbr2
                      obtain ⟨tth, tel, hdth, hdel, hevT, hevF⟩ := is_sel_fn_sound hisel hfn
                      obtain ⟨r, hr, hd'⟩ := reaches_evals_inv hreach
                      rw [mDeliver_res] at hd'
                      obtain ⟨y, hy, hd2⟩ := reaches_evals_inv hd'
                      cases r with
                      | leaf =>
                        have ey := evalsTo_det hy hevT; subst ey
                        have hE1 := learn_stuck_sound hE0 hq hw hr
                        have hIbr := inv_deliver hst' hdth hd2
                        obtain ⟨T, t, hRT, hRt, hlo⟩ := step_hyp_branch_sound hgo hE1 hIbr hbr1 M_T M_v hE1 hST hSv
                        exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                      | stem _ =>
                        have ey := evalsTo_det hy (hevF _ (fun e => Tree.noConfusion e)); subst ey
                        have hIbr := inv_deliver hst' hdel hd2
                        obtain ⟨T, t, hRT, hRt, hlo⟩ := step_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv
                        exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                      | fork _ _ =>
                        have ey := evalsTo_det hy (hevF _ (fun e => Tree.noConfusion e)); subst ey
                        have hIbr := inv_deliver hst' hdel hd2
                        obtain ⟨T, t, hRT, hRt, hlo⟩ := step_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv
                        exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                  · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf

theorem op_split_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal k u : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_split_m go goM fl (Tree.fork env (lenT ρ)) goal k u = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_split_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, hf⟩ | ⟨hcond, h1⟩
  · exact Tree.noConfusion hf
  · have hwf : selT (Nat_m u) (nat_lt_m u (lenT ρ)) (Tree.stem Tree.leaf) = Tree.leaf := by
      cases h0 : selT (Nat_m u) (nat_lt_m u (lenT ρ)) (Tree.stem Tree.leaf) with
      | leaf => rfl
      | stem _ => rw [h0] at hcond; exact absurd rfl hcond
      | fork _ _ => rw [h0] at hcond; exact absurd rfl hcond
    obtain ⟨hnat, hlt_u⟩ := and_inv hwf
    obtain ⟨tu, hsu⟩ := symAt_nat_lt ρ hnat hlt_u
    obtain ⟨hc0, h2⟩ := and_inv h1
    obtain ⟨hc1, hc2⟩ := and_inv h2
    have hE0 := envSat_le (Nat.le_of_lt hlt) hE
    cases tu with
    | leaf =>
      have hE1 : EnvSat ρ N0 (Tree.fork (Tree.fork N1 (Tree.fork u (Tree.stem Tree.leaf))) env) :=
        EnvSat.cons (LayerSat.subst hsu (Den.conc Tree.leaf)) hE0
      obtain ⟨T, t, hRT, hRt, hlo⟩ := call_k_sound hgo hc0 M_T M_v hE1 hST hSv
      exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
    | stem c =>
      have hex := ext_app ρ [c]
      have hE1 : EnvSat (ρ ++ [c]) N0
          (Tree.fork (Tree.fork N1 (Tree.fork u (v_stem_m (Tree.fork N2 (lenT ρ))))) env) :=
        EnvSat.cons (LayerSat.subst (symAt_ext hex hsu) (den_v_stem (Den.sym (symAt_len ρ c []))))
          (envSat_ext hex hE0)
      rw [← lenT_snoc ρ c] at hc1
      obtain ⟨T, t, hRT, hRt, hlo⟩ :=
        call_k_sound hgo hc1 M_T M_v hE1 (sim_ext hex hST) (sim_ext hex hSv)
      exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
    | fork a b =>
      have hex := ext_app ρ [a, b]
      have hE1 : EnvSat (ρ ++ [a, b]) N0
          (Tree.fork (Tree.fork N1 (Tree.fork u (v_fork_m (Tree.fork N2 (lenT ρ))
            (Tree.fork N2 (Tree.fork Tree.leaf (lenT ρ)))))) env) :=
        EnvSat.cons (LayerSat.subst (symAt_ext hex hsu)
          (den_v_fork (Den.sym (symAt_len ρ a [b])) (Den.sym (symAt_len1 ρ a b []))))
          (envSat_ext hex hE0)
      rw [← lenT_snoc2 ρ a b] at hc2
      obtain ⟨T, t, hRT, hRt, hlo⟩ :=
        call_k_sound hgo hc2 M_T M_v hE1 (sim_ext hex hST) (sim_ext hex hSv)
      exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩

theorem op_split_eq_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal k a0 b0 : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_split_eq_m go goM fl (Tree.fork env (lenT ρ)) goal k a0 b0 = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_split_eq_m at h
  rcases selT_cases h with ⟨_, hf⟩ | ⟨_, h1⟩
  · exact Tree.noConfusion hf
  · rcases selT_cases h1 with ⟨hwf, h2⟩ | ⟨_, hf⟩
    · obtain ⟨hwfa, hwfb⟩ := and_inv hwf
      obtain ⟨ta, hda⟩ := v_wf_den (natToTree 16) hwfa
      obtain ⟨tb, hdb⟩ := v_wf_den (natToTree 16) hwfb
      obtain ⟨hct, hcf⟩ := and_inv h2
      have hE0 := envSat_le (Nat.le_of_lt hlt) hE
      cases hteq : tree_eq_m ta tb with
      | leaf =>
        have heq : ta = tb := tree_eq_inv ta tb hteq
        subst heq
        have hE1 := assume_eq_pair_sound hE0 hda hdb
        obtain ⟨T, t, hRT, hRt, hlo⟩ := call_k_sound hgo hct M_T M_v hE1 hST hSv
        exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
      | stem _ =>
        have hne : ta ≠ tb := fun e => by subst e; rw [tree_eq_refl] at hteq; exact Tree.noConfusion hteq
        have hE1 := EnvSat.cons (LayerSat.neq hda hdb hne) hE0
        obtain ⟨T, t, hRT, hRt, hlo⟩ := call_k_sound hgo hcf M_T M_v hE1 hST hSv
        exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
      | fork _ _ =>
        have hne : ta ≠ tb := fun e => by subst e; rw [tree_eq_refl] at hteq; exact Tree.noConfusion hteq
        have hE1 := EnvSat.cons (LayerSat.neq hda hdb hne) hE0
        obtain ⟨T, t, hRT, hRt, hlo⟩ := call_k_sound hgo hcf M_T M_v hE1 hST hSv
        exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
    · exact Tree.noConfusion hf

theorem op_sigma_intro_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal steps pf1 pf2 : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_sigma_intro_m go goM fl (Tree.fork env (lenT ρ)) goal steps pf1 pf2 = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_sigma_intro_m at h
  rcases selT_cases h with ⟨hboth, h1⟩ | ⟨_, hf⟩
  · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
    obtain ⟨tv, htv⟩ := is_stem_inv hSTo
    obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
    obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
    obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
    rw [htv, hvv] at h1
    simp only [pair_fst_m, triT] at h1
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, hf⟩
    · obtain ⟨hws, hvf⟩ := and_inv hc
      obtain ⟨p, rfl, hp⟩ := is_sigma_ty_sound hE hws hDT
      obtain ⟨v1, v2, rfl, hv1, hv2⟩ := v_is_fork_sound hvf hDt
      rcases selT_cases h2 with ⟨hpfk, h3⟩ | ⟨_, hf⟩
      · obtain ⟨TA, TF, rfl, hA, hF⟩ := v_is_fork_sound hpfk hp
        obtain ⟨hgo1, hgo2⟩ := and_inv h3
        have hE0 := envSat_le (Nat.le_of_lt hlt) hE
        have hG1 := hgo ρ env _ pf1 hgo1 (Machine.done TA) (Machine.done v1)
          hE0 (sim_den (DenMach.done hA)) (sim_den (DenMach.done hv1))
        obtain ⟨TA', v1', hTA', hv1', hlo1⟩ := hG1
        have e1 : TA' = TA := mAdvance_det hTA' (reaches_done _); subst TA'
        have e2 : v1' = v1 := mAdvance_det hv1' (reaches_done _); subst v1'
        have hG2 := hgo ρ env _ pf2 hgo2 (Machine.run TF v1 []) (Machine.done v2)
          hE0 (sim_den (DenMach.run hF hv1 DenStack.nil)) (sim_den (DenMach.done hv2))
        obtain ⟨B, v2', hB, hv2', hlo2⟩ := hG2
        have e3 : v2' = v2 := mAdvance_det hv2' (reaches_done _); subst v2'
        refine ⟨tSigma TA TF, Tree.fork v1 v2, hRT, hRt, ?_⟩
        exact BLo_le (Nat.add_le_add_right hlt 1) _ _
          (BLo_of_LoK (by rw [tyKind_sigma]; exact ⟨v1, v2, rfl, hlo1, B, hB, hlo2⟩))
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem op_split_sigma_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal k u steps : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_split_sigma_m go goM fl (Tree.fork env (lenT ρ)) goal k u steps = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_split_sigma_m at h
  rcases selT_cases h with ⟨hhit, h1⟩ | ⟨_, hf⟩
  · obtain ⟨p, hp⟩ := is_stem_inv hhit
    obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
    obtain ⟨u0, A, fam, tu, TA, TF, rfl, hu0, hA, hF, v1, v2, rfl, hv1, hv2⟩ := layer_inv4 hlay ht
    have eu : u0 = u := hk; subst eu
    have ep : Tree.fork A fam = p := hpp; subst ep
    rw [hp] at h1
    simp only [pair_fst_m, pair_snd_m, triT] at h1
    have hex := ext_app ρ [v1, v2]
    have hE0 := envSat_le (Nat.le_of_lt hlt) hE
    have hE1 : EnvSat (ρ ++ [v1, v2]) N0 (assume_ty_m env A (lenT ρ)) :=
      assume_ty_sound (envSat_ext hex hE0) (symAt_len ρ v1 [v2]) (den_ext hex hA) (BUp_le hlt TA v1 hv1)
    have hE2 : EnvSat (ρ ++ [v1, v2]) N0
        (selT (is_stem_m (eval_mach_m fl (assume_ty_m env A (lenT ρ)) steps
            (Tree.fork N1 (Tree.fork fam (Tree.fork (Tree.fork N2 (lenT ρ)) Tree.leaf)))))
          (assume_ty_m (assume_ty_m env A (lenT ρ))
            (pair_fst_m (eval_mach_m fl (assume_ty_m env A (lenT ρ)) steps
              (Tree.fork N1 (Tree.fork fam (Tree.fork (Tree.fork N2 (lenT ρ)) Tree.leaf)))))
            (Tree.fork Tree.leaf (lenT ρ)))
          (Tree.fork (Tree.fork N15 (Tree.fork (Tree.fork Tree.leaf (lenT ρ)) (Tree.fork fam (Tree.fork N2 (lenT ρ)))))
            (assume_ty_m env A (lenT ρ)))) := by
      refine selT_ind (P := EnvSat (ρ ++ [v1, v2]) N0) (fun hs => ?_) (fun _ => ?_)
      · obtain ⟨bv, hbv⟩ := is_stem_inv hs
        obtain ⟨B, hFB, hB⟩ := eval_mach_sim hE1
          (sim_den (DenMach.run (den_ext hex hF) (Den.sym (symAt_len ρ v1 [v2])) DenStack.nil)) hbv
        rw [hbv]
        exact assume_ty_sound hE1 (symAt_len1 ρ v1 v2 []) hB (BUp_le hlt B v2 (hv2 B hFB))
      · exact EnvSat.cons (LayerSat.sigsnd (symAt_len1 ρ v1 v2 []) (den_ext hex hF)
          (Den.sym (symAt_len ρ v1 [v2])) (fun B hFB => BUp_le (Nat.le_of_lt hlt) B v2 (hv2 B hFB))) hE1
    have hE3 := EnvSat.cons (LayerSat.subst (symAt_ext hex hu0)
      (den_v_fork (Den.sym (symAt_len ρ v1 [v2])) (Den.sym (symAt_len1 ρ v1 v2 [])))) hE2
    rw [← lenT_snoc2 ρ v1 v2] at h1
    obtain ⟨T, t, hRT, hRt, hlo⟩ :=
      call_k_sound hgo h1 M_T M_v hE3 (sim_ext hex hST) (sim_ext hex hSv)
    exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
  · exact Tree.noConfusion hf

theorem op_resolve_snd_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal k u2 steps : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_resolve_snd_m go goM fl (Tree.fork env (lenT ρ)) goal k u2 steps = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_resolve_snd_m at h
  rcases selT_cases h with ⟨hhit, h1⟩ | ⟨_, hf⟩
  · obtain ⟨p, hp⟩ := is_stem_inv hhit
    obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
    obtain ⟨u0, fam, arg, t2, TF, ta, rfl, hu2, hfam, harg, hv2⟩ := layer_inv15 hlay ht
    have eu : u0 = u2 := hk; subst eu
    have ep : Tree.fork fam arg = p := hpp; subst ep
    rw [hp] at h1
    simp only [pair_fst_m, pair_snd_m, triT] at h1
    rcases selT_cases h1 with ⟨hbs, hck⟩ | ⟨_, hf⟩
    · obtain ⟨bv, hbv⟩ := is_stem_inv hbs
      obtain ⟨B, hFB, hB⟩ := eval_mach_sim hE (sim_den (DenMach.run hfam harg DenStack.nil)) hbv
      rw [hbv] at hck
      have hE0 := envSat_le (Nat.le_of_lt hlt) hE
      have hE1 := assume_ty_sound hE0 hu2 hB (BUp_le hlt B t2 (hv2 B hFB))
      obtain ⟨T, t, hRT, hRt, hlo⟩ := call_k_sound hgo hck M_T M_v hE1 hST hSv
      exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem op_cut_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal k T_cut v_cut pf_cut : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_cut_m go goM fl (Tree.fork env (lenT ρ)) goal k T_cut v_cut pf_cut = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_cut_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hcut, hck⟩ | ⟨_, hf⟩
  · have hG := hgo [] Tree.leaf _ pf_cut hcut (Machine.done T_cut) (Machine.done v_cut)
      EnvSat.nil (sim_den (DenMach.done (Den.conc T_cut))) (sim_den (DenMach.done (Den.conc v_cut)))
    obtain ⟨T', v', hT', hv', hloC⟩ := hG
    have e1 : T' = T_cut := mAdvance_det hT' (reaches_done _); subst T'
    have e2 : v' = v_cut := mAdvance_det hv' (reaches_done _); subst v'
    have hUpC := BLo_BUp (N0 + 1) T_cut v_cut hloC
    have hE0 := envSat_le (Nat.le_of_lt hlt) hE
    have hE1 : EnvSat ρ N0
        (selT (selT (is_pi_ty_m (Tree.stem T_cut)) (v_is_fork_m (wait_dat_m Tree.leaf (Tree.stem T_cut))) (Tree.stem Tree.leaf))
          (Tree.fork (Tree.fork N5 (Tree.fork (Tree.stem v_cut) (Tree.fork (v_left_m (wait_dat_m Tree.leaf (Tree.stem T_cut))) (v_right_m (wait_dat_m Tree.leaf (Tree.stem T_cut))))))
            (Tree.fork (Tree.fork N5 (Tree.fork (Tree.stem (b_as_m T_cut v_cut)) (Tree.fork (v_left_m (wait_dat_m Tree.leaf (Tree.stem T_cut))) (v_right_m (wait_dat_m Tree.leaf (Tree.stem T_cut)))))) env))
          (selT (selT (is_eq_ty_m (Tree.stem T_cut)) (v_is_fork_m (wait_dat_m Tree.leaf (Tree.stem T_cut))) (Tree.stem Tree.leaf))
            (assume_eq_pair_m env (v_left_m (wait_dat_m Tree.leaf (Tree.stem T_cut))) (v_right_m (wait_dat_m Tree.leaf (Tree.stem T_cut))))
            env)) := by
      refine selT_ind (P := EnvSat ρ N0) (fun hpi => ?_) (fun _ => ?_)
      · obtain ⟨hwp, hfk⟩ := and_inv hpi
        obtain ⟨p, rfl, hp⟩ := is_pi_ty_sound (ρ := ρ) (n := N0) EnvSat.nil hwp (Den.conc T_cut)
        obtain ⟨TA, TF, rfl, hA, hF⟩ := v_is_fork_sound hfk hp
        have hUp := BUp_upK hUpC
        rw [show Tree.fork (Tree.stem t_Pi_h) (Tree.fork Tree.leaf (Tree.fork TA TF)) = tPi TA TF from rfl, tyKind_pi] at hUp
        have hcut_pi : ∀ a, BLo N0 TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo (b_as_m (tPi TA TF) v_cut) a y ∧ BUp N0 B y := by
          intro a ha B hB
          obtain ⟨y, hy, hBy⟩ := hUp a ha B hB
          exact ⟨y, cut_apply hy, hBy⟩
        exact EnvSat.cons (LayerSat.pi_conc hA hF hUp)
          (EnvSat.cons (LayerSat.pi_conc hA hF hcut_pi) hE0)
      · refine selT_ind (P := EnvSat ρ N0) (fun heq => ?_) (fun _ => hE0)
        obtain ⟨hwe, hfk⟩ := and_inv heq
        obtain ⟨p, rfl, hp⟩ := is_eq_ty_sound (ρ := ρ) (n := N0) EnvSat.nil hwe (Den.conc T_cut)
        obtain ⟨ta, tb, rfl, hda, hdb⟩ := v_is_fork_sound hfk hp
        have hUp := BUp_upK hUpC
        rw [show Tree.fork (Tree.stem t_Eq_h) (Tree.fork Tree.leaf (Tree.fork ta tb)) = tEq ta tb from rfl, tyKind_eq] at hUp
        obtain ⟨_, eab⟩ : v_cut = Tree.leaf ∧ ta = tb := hUp
        subst eab
        exact assume_eq_pair_sound hE0 hda hdb
    obtain ⟨T, t, hRT, hRt, hlo⟩ := call_k_sound hgo hck M_T M_v hE1 hST hSv
    exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
  · exact Tree.noConfusion hf

theorem op_step_goal_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal k st_t st_v : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_step_goal_m go goM fl (Tree.fork env (lenT ρ)) goal k st_t st_v = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_step_goal_m at h
  have hE0 := envSat_le (Nat.le_of_lt hlt) hE
  have hST' := m_steps_env_sim (fl := fl) hE0 st_t (sim_resume hST)
  have hSv' := m_steps_env_sim (fl := fl) hE0 st_v (sim_resume hSv)
  obtain ⟨T, t, hRT, hRt, hlo⟩ := call_k_sound hgo h M_T M_v hE0 hST' hSv'
  exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩

/-- Handler 1 (`h_pure_step`) is independently sound. -/
theorem h_pure_step_sound : SoundHandlerStep h_pure_step_m := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  unfold h_pure_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨_, hs⟩ | ⟨_, h1⟩
    · exact op_run_sound (Tree.stem.inj hs)
    rcases selT_cases h1 with ⟨_, hs⟩ | ⟨_, h2⟩
    · exact op_eq_intro_sound (Tree.stem.inj hs)
    rcases selT_cases h2 with ⟨_, hs⟩ | ⟨_, h3⟩
    · exact op_refute_sound (Tree.stem.inj hs)
    rcases selT_cases h3 with ⟨_, hs⟩ | ⟨_, h4⟩
    · exact op_step_hyp_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h4 with ⟨_, hs⟩ | ⟨_, h5⟩
    · exact op_split_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h5 with ⟨_, hs⟩ | ⟨_, h6⟩
    · exact op_split_eq_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h6 with ⟨_, hs⟩ | ⟨_, h7⟩
    · exact op_sigma_intro_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h7 with ⟨_, hs⟩ | ⟨_, h8⟩
    · exact op_split_sigma_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h8 with ⟨_, hs⟩ | ⟨_, h9⟩
    · exact op_resolve_snd_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h9 with ⟨_, hs⟩ | ⟨_, h10⟩
    · exact op_cut_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h10 with ⟨_, hs⟩ | ⟨_, hf⟩
    · exact op_step_goal_sound hlt hgo (Tree.stem.inj hs)
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- ================================================================
-- 4. Handler 2: `h_pi_step` (`IntroPi`, `AppPi`, `AbsHit`, `UnivPi`)
-- ================================================================

/-- Handler 2 (`h_pi_step`) is independently sound. -/
theorem h_pi_step_sound : SoundHandlerStep h_pi_step_m := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  unfold h_pi_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · -- ProofOp.IntroPi (11)
    rcases selT_cases h0 with ⟨_, hs⟩ | ⟨_, h1⟩
    · have h' := Tree.stem.inj hs
      intro M_T M_v hE hST hSv
      rcases selT_cases h' with ⟨hboth, h2⟩ | ⟨_, hf⟩
      · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
        obtain ⟨tv, htv⟩ := is_stem_inv hSTo
        obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
        obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
        obtain ⟨f, hRf, hDf⟩ := eval_mach_sim hE hSv hvv
        rw [htv, hvv] at h2; simp only [pair_fst_m, triT] at h2
        rcases selT_cases h2 with ⟨hwp, h3⟩ | ⟨_, hf⟩
        · obtain ⟨p, rfl, hp⟩ := is_pi_ty_sound hE hwp hDT
          rcases selT_cases h3 with ⟨hfk, hck⟩ | ⟨_, hf⟩
          · obtain ⟨TA, TF, rfl, hA, hF⟩ := v_is_fork_sound hfk hp
            refine ⟨tPi TA TF, f, hRT, hRf, BLo_of_LoK ?_⟩
            rw [tyKind_pi]
            intro a ha
            have hE0 := envSat_le (Nat.le_of_lt hlt) hE
            have hE1 : EnvSat (ρ ++ [a]) N0 (assume_ty_m env (v_left_m (wait_dat_m env tv)) (lenT ρ)) :=
              assume_ty_sound (envSat_ext (ext_app ρ [a]) hE0) (symAt_len ρ a [])
                (den_ext (ext_app ρ [a]) hA) (BUp_le hlt TA a ha)
            rw [← lenT_snoc ρ a] at hck
            obtain ⟨B, y, hFB, hfy, hlo⟩ :=
              call_k_sound hgo hck (Machine.run TF a []) (Machine.run f a []) hE1
                (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hF) (Den.sym (symAt_len ρ a [])) DenStack.nil))
                (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hDf) (Den.sym (symAt_len ρ a [])) DenStack.nil))
            exact ⟨B, y, hFB, hfy, BLo_le hlt B y hlo⟩
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.AppPi (12)
    rcases selT_cases h1 with ⟨_, hs⟩ | ⟨_, h2⟩
    · have h' := Tree.stem.inj hs
      intro M_T M_v hE hST hSv
      rcases selT_cases h' with ⟨hfc, hrest⟩ | ⟨_, hf⟩
      · rcases selT_cases hrest with ⟨hhit, hcf⟩ | ⟨_, hf⟩
        · obtain ⟨p, hp⟩ := is_stem_inv hhit
          obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
          have hfx : ∃ tf TA TF,
              Den ρ (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op))) tf ∧
              p = Tree.fork (pair_fst_m p) (pair_snd_m p) ∧
              Den ρ (pair_fst_m p) TA ∧ Den ρ (pair_snd_m p) TF ∧
              (∀ a, BLo N TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp N B y) := by
            rcases or_inv hfc with hsym_nat | hconc
            · obtain ⟨hsym, hnat⟩ := and_inv hsym_nat
              obtain ⟨u, hfu⟩ := v_is_sym_inv hsym
              simp only [pair_fst_m, pair_snd_m, triT] at hfu hk hnat ⊢
              rw [hfu] at hk hnat ⊢
              simp only [v_is_sym_m, pair_fst_m, pair_snd_m, triT, tree_eq_m, selT] at hk hnat ⊢
              cases hlay with
              | pi_sym hu hA hF hpi =>
                have eu : _ = u := hk; subst eu
                have ep : Tree.fork _ _ = p := hpp; subst p
                exact ⟨_, _, _, Den.sym hu, rfl, hA, hF, hpi⟩
              | pi_conc _ _ _ =>
                have eu : Tree.stem _ = u := hk; rw [← eu] at hnat
                exact Tree.noConfusion hnat
              | _ => simp [pair_fst_m, triT] at ht
            · obtain ⟨cf, hcf_eq⟩ := is_stem_inv hconc
              simp only [pair_fst_m, pair_snd_m, triT] at hcf_eq hk ⊢
              rw [hcf_eq] at hk ⊢
              simp only [v_is_sym_m, pair_fst_m, pair_snd_m, triT, tree_eq_m, selT] at hk ⊢
              cases hlay with
              | pi_sym hu _ _ _ =>
                simp only [pair_fst_m, pair_snd_m, triT] at hk
                have ef : _ = Tree.stem cf := hk; rw [ef] at hu
                cases ρ <;> simp [symAt] at hu
              | pi_conc hA hF hpi =>
                simp only [pair_fst_m, pair_snd_m, triT] at hk hpp
                have ef : Tree.stem _ = Tree.stem cf := hk
                have ecf := Tree.stem.inj ef; subst ecf
                have ep : Tree.fork _ _ = p := hpp; subst p
                exact ⟨_, _, _, Den.conc _, rfl, hA, hF, hpi⟩
              | _ => simp [pair_fst_m, triT] at ht
          obtain ⟨tf, TA, TF, hDf, ep, hA, hF, hpi⟩ := hfx
          rw [hp] at hcf; simp only [pair_fst_m, pair_snd_m, triT] at hcf
          exact check_fn_call_sound hlt hgo hE hDf hA hF (fun tx _ => hpi tx) hcf M_T M_v hE hST hSv
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.AbsHit (13)
    rcases selT_cases h2 with ⟨_, hs⟩ | ⟨_, h3⟩
    · have h' := Tree.stem.inj hs
      intro M_T M_v hE hST hSv
      rcases selT_cases h' with ⟨hboth, h4⟩ | ⟨_, hf⟩
      · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
        obtain ⟨tv, htv⟩ := is_stem_inv hSTo
        obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
        obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
        obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
        rw [htv, hvv] at h4; simp only [pair_fst_m, triT] at h4
        obtain ⟨h1s, h4⟩ := and_inv h4
        obtain ⟨h2s, h4⟩ := and_inv h4
        obtain ⟨hlu, hhp⟩ := and_inv h4
        obtain ⟨X, rfl⟩ := v_is_sym_inv h1s
        obtain ⟨u, rfl⟩ := v_is_sym_inv h2s
        obtain ⟨k_t, hk_t⟩ := is_stem_inv hlu
        obtain ⟨l1, hlay1, ht1, hk1, _⟩ := lookup_tagged_sat hE hk_t
        obtain ⟨X0, T0, k0, rfl, hX0, P, hP⟩ := layer_inv7 hlay1 ht1
        have eX : X0 = X := hk1; subst X0
        have eT : T0 = T := Option.some.inj (hX0.symm.trans (den_sym_inv hDT)); subst T0
        obtain ⟨l2, hlay2, ht2, hk2a, hk2b⟩ := has_pair_sat hE hhp
        obtain ⟨u0, X1, a0, T1, rfl, hu0, hX1, hup⟩ := layer_inv8 hlay2 ht2
        have eu : u0 = u := hk2a; have eX1 : X1 = X := hk2b; subst u0; subst X1
        have ea : a0 = t := Option.some.inj (hu0.symm.trans (den_sym_inv hDt)); subst a0
        have eT1 : T1 = T := Option.some.inj (hX1.symm.trans hX0); subst T1
        exact ⟨T, t, hRT, hRt, exact_transfer hP hup⟩
      · exact Tree.noConfusion hf
    -- ProofOp.UnivPi (14)
    rcases selT_cases h3 with ⟨_, hs⟩ | ⟨_, hf⟩
    · have h' := Tree.stem.inj hs
      intro M_T M_v hE hST hSv
      rcases selT_cases h' with ⟨hboth, h4⟩ | ⟨_, hf⟩
      · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
        obtain ⟨tv, htv⟩ := is_stem_inv hSTo
        obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
        obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
        obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
        rw [htv, hvv] at h4; simp only [pair_fst_m, triT] at h4
        rcases selT_cases h4 with ⟨hc, h5⟩ | ⟨_, hf⟩
        · obtain ⟨hwu, hwp⟩ := and_inv hc
          obtain ⟨pk, rfl, hpk⟩ := is_univ_ty_sound hE hwu hDT
          obtain ⟨pf, rfl, hpf⟩ := is_pi_ty_sound hE hwp hDt
          rcases selT_cases h5 with ⟨hc2, hfam⟩ | ⟨_, hf⟩
          · obtain ⟨hconc, hc1⟩ := and_inv hc2
            obtain ⟨hnat, hfk⟩ := and_inv hc1
            obtain ⟨kv, hkv⟩ := is_stem_inv hconc
            rw [hkv] at hpk hnat hfam; simp only [pair_fst_m, triT] at hnat hfam
            have epk := den_conc_inv hpk; subst epk
            obtain ⟨k0, rfl⟩ := Nat_inv hnat
            obtain ⟨TA, TF, rfl, hA, hF⟩ := v_is_fork_sound hfk hpf
            have hE0 := envSat_le (Nat.le_of_lt hlt) hE
            obtain ⟨PA, hPA, htot, hB⟩ := check_univ_fam_sound hgo hE0 hA hF hfam
            obtain ⟨P, hP⟩ := tySem_pi_of_pointwise hPA htot hB
            exact ⟨tUniv k0, tPi TA TF, hRT, hRt, BLo_of_LoK (by rw [tyKind_univ]; exact ⟨P, hP⟩)⟩
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- ================================================================
-- 5. Handler 3: `h_univ_step` (`UnivPred`, `UnivEq`, `UnivLevel`, `UnivVar`, `UnivSigma`)
-- ================================================================

/-- Handler 3 (`h_univ_step`) is independently sound. -/
theorem h_univ_step_sound : SoundHandlerStep h_univ_step_m := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  unfold h_univ_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · -- ProofOp.UnivPred (15)
    rcases selT_cases h0 with ⟨_, hs⟩ | ⟨_, h1⟩
    · have h' := Tree.stem.inj hs
      intro M_T M_v hE hST hSv
      rcases selT_cases h' with ⟨hboth, h2⟩ | ⟨_, hf⟩
      · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
        obtain ⟨tv, htv⟩ := is_stem_inv hSTo
        obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
        obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
        obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
        rw [htv, hvv] at h2; simp only [pair_fst_m, triT] at h2
        rcases selT_cases h2 with ⟨hwu, h3⟩ | ⟨_, hf⟩
        · obtain ⟨pk, rfl, hpk⟩ := is_univ_ty_sound hE hwu hDT
          obtain ⟨hconc, hc1⟩ := and_inv h3
          obtain ⟨hnat, hps⟩ := and_inv hc1
          obtain ⟨kv, hkv⟩ := is_stem_inv hconc
          rw [hkv] at hpk hnat; simp only [pair_fst_m, triT] at hnat
          have epk := den_conc_inv hpk; subst epk
          obtain ⟨k0, rfl⟩ := Nat_inv hnat
          have hpred := v_is_pred_shape_sound (fl := natToTree 8) hps hDt
          exact ⟨tUniv k0, t, hRT, hRt, BLo_of_LoK (by
            rw [tyKind_univ]
            exact ⟨fun v => EvalsTo t v tTrue, TySemLevel.pred t hpred⟩)⟩
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.UnivEq (16)
    rcases selT_cases h1 with ⟨_, hs⟩ | ⟨_, h2⟩
    · have h' := Tree.stem.inj hs
      intro M_T M_v hE hST hSv
      rcases selT_cases h' with ⟨hboth, h3⟩ | ⟨_, hf⟩
      · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
        obtain ⟨tv, htv⟩ := is_stem_inv hSTo
        obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
        obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
        obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
        rw [htv, hvv] at h3; simp only [pair_fst_m, triT] at h3
        rcases selT_cases h3 with ⟨hc, h4⟩ | ⟨_, hf⟩
        · obtain ⟨hwu, hwe⟩ := and_inv hc
          obtain ⟨pk, rfl, hpk⟩ := is_univ_ty_sound hE hwu hDT
          obtain ⟨pe, rfl, hpe⟩ := is_eq_ty_sound hE hwe hDt
          obtain ⟨hconc, hc1⟩ := and_inv h4
          obtain ⟨hnat, hfk⟩ := and_inv hc1
          obtain ⟨kv, hkv⟩ := is_stem_inv hconc
          rw [hkv] at hpk hnat; simp only [pair_fst_m, triT] at hnat
          have epk := den_conc_inv hpk; subst epk
          obtain ⟨k0, rfl⟩ := Nat_inv hnat
          obtain ⟨ta, tb, rfl, _, _⟩ := v_is_fork_sound hfk hpe
          exact ⟨tUniv k0, tEq ta tb, hRT, hRt, BLo_of_LoK (by
            rw [tyKind_univ]
            exact ⟨_, TySemLevel.eq ta tb⟩)⟩
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.UnivLevel (17)
    rcases selT_cases h2 with ⟨_, hs⟩ | ⟨_, h3⟩
    · have h' := Tree.stem.inj hs
      intro M_T M_v hE hST hSv
      rcases selT_cases h' with ⟨hboth, h4⟩ | ⟨_, hf⟩
      · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
        obtain ⟨tv, htv⟩ := is_stem_inv hSTo
        obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
        obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
        obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
        rw [htv, hvv] at h4; simp only [pair_fst_m, triT] at h4
        rcases selT_cases h4 with ⟨hc, h5⟩ | ⟨_, hf⟩
        · obtain ⟨hwu1, hwu2⟩ := and_inv hc
          obtain ⟨pk, rfl, hpk⟩ := is_univ_ty_sound hE hwu1 hDT
          obtain ⟨pj, rfl, hpj⟩ := is_univ_ty_sound hE hwu2 hDt
          obtain ⟨hc1, h5⟩ := and_inv h5
          obtain ⟨hc2, h5⟩ := and_inv h5
          obtain ⟨hc3, h5⟩ := and_inv h5
          obtain ⟨hc4, hlt_jk⟩ := and_inv h5
          obtain ⟨kv, hkv⟩ := is_stem_inv hc1
          obtain ⟨jv, hjv⟩ := is_stem_inv hc3
          rw [hkv] at hpk hc2 hlt_jk
          rw [hjv] at hpj hc4 hlt_jk
          have epk := den_conc_inv hpk; subst epk
          have epj := den_conc_inv hpj; subst epj
          obtain ⟨k0, rfl⟩ := Nat_inv hc2
          obtain ⟨j0, rfl⟩ := Nat_inv hc4
          have hjk : j0 < k0 := nat_lt_sound hlt_jk
          exact ⟨tUniv k0, tUniv j0, hRT, hRt, BLo_of_LoK (by
            rw [tyKind_univ]
            exact ⟨_, TySemLevel.univ j0 hjk⟩)⟩
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.UnivVar (18)
    rcases selT_cases h3 with ⟨_, hs⟩ | ⟨_, h4⟩
    · have h' := Tree.stem.inj hs
      intro M_T M_v hE hST hSv
      rcases selT_cases h' with ⟨hboth, h5⟩ | ⟨_, hf⟩
      · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
        obtain ⟨tv, htv⟩ := is_stem_inv hSTo
        obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
        obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
        obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
        rw [htv, hvv] at h5; simp only [pair_fst_m, triT] at h5
        rcases selT_cases h5 with ⟨hc, h6⟩ | ⟨_, hf⟩
        · obtain ⟨hwu, hsym⟩ := and_inv hc
          obtain ⟨pk, rfl, hpk⟩ := is_univ_ty_sound hE hwu hDT
          obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
          obtain ⟨hconc, h6⟩ := and_inv h6
          obtain ⟨hnat, h6⟩ := and_inv h6
          obtain ⟨hlu, hnlt⟩ := and_inv h6
          obtain ⟨kv, hkv⟩ := is_stem_inv hconc
          rw [hkv] at hpk hnat hnlt
          have epk := den_conc_inv hpk; subst epk
          obtain ⟨k0, rfl⟩ := Nat_inv hnat
          obtain ⟨jv, hjv⟩ := is_stem_inv hlu
          obtain ⟨l, hlay, ht, hk, hv⟩ := lookup_tagged_sat hE hjv
          obtain ⟨u0, t0, j0, rfl, hu0, P, hP⟩ := layer_inv7 hlay ht
          have eu : u0 = u := hk; subst u0
          have ej : natToTree j0 = jv := hv; subst jv
          have et : t0 = t := Option.some.inj (hu0.symm.trans (den_sym_inv hDt)); subst t0
          rw [hjv] at hnlt; simp only [pair_fst_m, triT] at hnlt
          have hle : j0 ≤ k0 := nat_not_lt_le (not_inv hnlt)
          exact ⟨tUniv k0, t, hRT, hRt, BLo_of_LoK (by
            rw [tyKind_univ]
            exact ⟨P, tySem_cumul hle hP⟩)⟩
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.UnivSigma (19)
    rcases selT_cases h4 with ⟨_, hs⟩ | ⟨_, hf⟩
    · have h' := Tree.stem.inj hs
      intro M_T M_v hE hST hSv
      rcases selT_cases h' with ⟨hboth, h5⟩ | ⟨_, hf⟩
      · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
        obtain ⟨tv, htv⟩ := is_stem_inv hSTo
        obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
        obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
        obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
        rw [htv, hvv] at h5; simp only [pair_fst_m, triT] at h5
        rcases selT_cases h5 with ⟨hc, h6⟩ | ⟨_, hf⟩
        · obtain ⟨hwu, hws⟩ := and_inv hc
          obtain ⟨pk, rfl, hpk⟩ := is_univ_ty_sound hE hwu hDT
          obtain ⟨ps, rfl, hps⟩ := is_sigma_ty_sound hE hws hDt
          rcases selT_cases h6 with ⟨hc2, hfam⟩ | ⟨_, hf⟩
          · obtain ⟨hconc, hc1⟩ := and_inv hc2
            obtain ⟨hnat, hfk⟩ := and_inv hc1
            obtain ⟨kv, hkv⟩ := is_stem_inv hconc
            rw [hkv] at hpk hnat hfam; simp only [pair_fst_m, triT] at hnat hfam
            have epk := den_conc_inv hpk; subst epk
            obtain ⟨k0, rfl⟩ := Nat_inv hnat
            obtain ⟨TA, TF, rfl, hA, hF⟩ := v_is_fork_sound hfk hps
            have hE0 := envSat_le (Nat.le_of_lt hlt) hE
            obtain ⟨PA, hPA, htot, hB⟩ := check_univ_fam_sound hgo hE0 hA hF hfam
            obtain ⟨P, hP⟩ := tySem_sigma_of_pointwise hPA htot hB
            exact ⟨tUniv k0, tSigma TA TF, hRT, hRt, BLo_of_LoK (by
              rw [tyKind_univ]; exact ⟨P, hP⟩)⟩
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- ================================================================
-- 6. Handler 4: `h_ind_step` (`IntroRec`, `AppIH`)
-- ================================================================

/-- Handler 4 (`h_ind_step`) is independently sound. -/
theorem h_ind_step_sound : SoundHandlerStep h_ind_step_m := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  unfold h_ind_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · -- ProofOp.IntroRec (20)
    rcases selT_cases h0 with ⟨_, hs⟩ | ⟨_, h1⟩
    · have h' := Tree.stem.inj hs
      intro M_T M_v hE hST hSv
      rcases selT_cases h' with ⟨hboth, h2⟩ | ⟨_, hf⟩
      · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
        obtain ⟨tv, htv⟩ := is_stem_inv hSTo
        obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
        obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
        obtain ⟨f, hRf, hDf⟩ := eval_mach_sim hE hSv hvv
        rw [htv, hvv] at h2; simp only [pair_fst_m, triT] at h2
        rcases selT_cases h2 with ⟨hc, h3⟩ | ⟨_, hf⟩
        · obtain ⟨hwp, hfix⟩ := and_inv hc
          obtain ⟨p, rfl, hp⟩ := is_pi_ty_sound hE hwp hDT
          rcases selT_cases h3 with ⟨hfk, hck⟩ | ⟨_, hf⟩
          · obtain ⟨TA, TF, rfl, hA, hF⟩ := v_is_fork_sound hfk hp
            refine ⟨tPi TA TF, f, hRT, hRf, BLo_of_LoK ?_⟩
            rw [tyKind_pi]
            intro a
            induction a using strictSub_ind with
            | _ a ih =>
              intro ha
              have hE0 := envSat_le (Nat.le_of_lt hlt) hE
              have hE1 : EnvSat (ρ ++ [a]) N0 (assume_ty_m env (v_left_m (wait_dat_m env tv)) (lenT ρ)) :=
                assume_ty_sound (envSat_ext (ext_app ρ [a]) hE0) (symAt_len ρ a [])
                  (den_ext (ext_app ρ [a]) hA) (BUp_le hlt TA a ha)
              have hRec : LayerSat (ρ ++ [a]) N0
                  (Tree.fork N6 (Tree.fork vv (Tree.fork (Tree.fork (v_left_m (wait_dat_m env tv)) (v_right_m (wait_dat_m env tv)))
                    (Tree.fork N2 (lenT ρ))))) := by
                refine LayerSat.recur (den_ext (ext_app ρ [a]) hDf)
                  (den_ext (ext_app ρ [a]) hA) (den_ext (ext_app ρ [a]) hF)
                  (Den.sym (symAt_len ρ a [])) ?_
                intro a' hsub ha' B' hFB'
                have ha'_up : BUp N TA a' :=
                  BLo_BUp N TA a' (BLo_le (Nat.le_of_lt hlt) TA a' ha')
                obtain ⟨B'', y, hFB'', hfy, hlo'⟩ := ih a' hsub ha'_up
                have eB' : B'' = B' := evalsTo_det hFB'' hFB'; subst B''
                exact ⟨y, hfy, BUp_le (Nat.le_of_lt hlt) B' y (BLo_BUp N B' y hlo')⟩
              have hE2 := EnvSat.cons hRec hE1
              rw [← lenT_snoc ρ a] at hck
              have hSimV := unfold_fix_app_sim (den_ext (ext_app ρ [a]) hDf)
                (Den.sym (symAt_len ρ a []))
              obtain ⟨B, y, hFB, hfy, hlo⟩ :=
                call_k_sound hgo hck (Machine.run TF a []) (Machine.run f a []) hE2
                  (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hF) (Den.sym (symAt_len ρ a [])) DenStack.nil))
                  hSimV
              exact ⟨B, y, hFB, hfy, BLo_le hlt B y hlo⟩
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.AppIH (21)
    rcases selT_cases h1 with ⟨_, hs⟩ | ⟨_, hf⟩
    · have h' := Tree.stem.inj hs
      intro M_T M_v hE hST hSv
      rcases selT_cases h' with ⟨hc, h2⟩ | ⟨_, hf⟩
      · obtain ⟨hhit, hwf⟩ := and_inv hc
        obtain ⟨p, hp⟩ := is_stem_inv hhit
        obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
        obtain ⟨f0, A0, F0, orig0, tf, TA, TF, to, rfl, hDf, hA, hF, ho, hih⟩ := layer_inv6 hlay ht
        have ef : f0 = resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op)) := hk
        have ep : Tree.fork (Tree.fork A0 F0) orig0 = p := hpp
        rw [hp, ← ep] at h2; simp only [pair_fst_m, pair_snd_m, triT] at h2
        obtain ⟨tx, hDx⟩ := v_wf_den (natToTree 16) hwf
        rcases selT_cases h2 with ⟨hsub, hcf⟩ | ⟨_, hf⟩
        · have hsub' : StrictSub tx to :=
            strict_subterm_sound (deep_sound hE (natToTree 16) hDx) (deep_sound hE (natToTree 16) ho) hsub
          rw [ef] at hDf
          exact check_fn_call_sound hlt hgo hE hDf hA hF
            (fun tx' hDx' => by rw [den_det hDx' hDx]; exact hih tx hsub')
            hcf M_T M_v hE hST hSv
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- ================================================================
-- 7. Handler 5: `h_w_step` (W-Types & W-Induction)
-- ================================================================

theorem op_intro_w_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal steps pf_a pf_f : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_intro_w_m go goM fl (Tree.fork env (lenT ρ)) goal steps pf_a pf_f = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_intro_w_m at h
  rcases selT_cases h with ⟨hboth, h1⟩ | ⟨_, hf⟩
  · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
    obtain ⟨tv, htv⟩ := is_stem_inv hSTo
    obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
    obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
    obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
    rw [htv, hvv] at h1; simp only [pair_fst_m, triT] at h1
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, hf⟩
    · obtain ⟨hww, hfv⟩ := and_inv hc
      obtain ⟨p, rfl, hp⟩ := is_w_ty_sound hE hww hDT
      obtain ⟨ta, tf, rfl, hDa, hDf⟩ := v_is_fork_sound hfv hDt
      rcases selT_cases h2 with ⟨hfk, h3⟩ | ⟨_, hf⟩
      · obtain ⟨TA, TB, rfl, hA, hB⟩ := v_is_fork_sound hfk hp
        rcases selT_cases h3 with ⟨hgoA, h4⟩ | ⟨_, hf⟩
        · have hE0 := envSat_le (Nat.le_of_lt hlt) hE
          have hGA := hgo ρ env _ pf_a hgoA (Machine.done TA) (Machine.done ta)
            hE0 (sim_den (DenMach.done hA)) (sim_den (DenMach.done hDa))
          obtain ⟨TA', ta', hTA', hta', hloA⟩ := hGA
          have e1 : TA' = TA := mAdvance_det hTA' (reaches_done _); subst TA'
          have e2 : ta' = ta := mAdvance_det hta' (reaches_done _); subst ta'
          rcases selT_cases h4 with ⟨hba, hgoF⟩ | ⟨_, hf⟩
          · obtain ⟨ba, hba_eq⟩ := is_stem_inv hba
            obtain ⟨BA, hBBA, hDBA⟩ := eval_mach_sim hE0 (sim_den (DenMach.run hB hDa DenStack.nil)) hba_eq
            rw [hba_eq] at hgoF; simp only [pair_fst_m, triT] at hgoF
            have hDkty : Den ρ (v_fork_m (v_stem_m (Tree.stem t_Pi_h))
                (v_fork_m (Tree.stem Tree.leaf) (v_fork_m ba (v_fork_m (Tree.stem Tree.leaf) tv))))
                (tPi BA (Tree.fork Tree.leaf (tW TA TB))) :=
              den_v_fork (den_v_stem (Den.conc _))
                (den_v_fork (Den.conc Tree.leaf) (den_v_fork hDBA (den_v_fork (Den.conc Tree.leaf) hDT)))
            have hGF := hgo ρ env _ pf_f hgoF
              (Machine.done (tPi BA (Tree.fork Tree.leaf (tW TA TB)))) (Machine.done tf)
              hE0 (sim_den (DenMach.done hDkty)) (sim_den (DenMach.done hDf))
            obtain ⟨Tp', tf', hTp', htf', hloF⟩ := hGF
            have e3 : Tp' = tPi BA (Tree.fork Tree.leaf (tW TA TB)) := mAdvance_det hTp' (reaches_done _); subst Tp'
            have e4 : tf' = tf := mAdvance_det htf' (reaches_done _); subst tf'
            refine ⟨tW TA TB, Tree.fork ta tf, hRT, hRt, BLo_of_LoK ?_⟩
            rw [tyKind_w]
            have hpi_k : ∀ b, BUp N0 BA b → ∀ R, EvalsTo (Tree.fork Tree.leaf (tW TA TB)) b R →
                ∃ y, EvalsTo tf b y ∧ BLo N0 R y := by
              rw [BLo_succ] at hloF
              rcases hloF with hlk | hex
              · rw [tyKind_pi] at hlk
                intro b' hb' R hR
                obtain ⟨R', y, hR', hfy, hloY⟩ := hlk b' hb'
                have eR : R' = R := evalsTo_det hR' hR; subst R'
                exact ⟨y, hfy, hloY⟩
              · intro b' hb' R hR
                have eR : R = tW TA TB := evalsTo_det hR (evals_K _ _); subst eR
                obtain ⟨lvl, P, hP, hPtf⟩ := hex
                generalize hTp : tPi BA (Tree.fork Tree.leaf (tW TA TB)) = Tp at hP
                induction hP generalizing b' with
                | pi _ _ PA PB hPA _ hPB =>
                  unfold tPi at hTp
                  injection hTp with _ hTp2; injection hTp2 with _ hTp3; injection hTp3 with eBA eF
                  rw [← eBA] at hPA
                  have hba_P : PA b' := BUp_exact hb' lvl PA hPA
                  obtain ⟨y, hfy, hPy⟩ := hPtf b' hba_P
                  have hQ := hPB b' (tW TA TB) hba_P (by rw [← eF]; exact evals_K _ _)
                  exact ⟨y, hfy, BLo_of_exact ⟨lvl, PB b', hQ, hPy⟩⟩
                | pred _ hp =>
                  exact absurd hTp.symm (hp.2.2.1 _)
                | eq _ _ => injection hTp with h1; injection h1 with h2; exact absurd h2.symm t_Eq_h_ne_t_Pi_h
                | sigma _ _ _ _ _ _ _ => injection hTp with h1; injection h1 with h2; exact absurd h2.symm t_Sigma_h_ne_t_Pi_h
                | univ _ _ => injection hTp with h1; injection h1 with h2; exact absurd h2.symm t_Pi_h_ne_t_Univ_h.symm
                | w _ _ _ _ _ _ _ => injection hTp with h1; injection h1 with h2; exact absurd h2.symm t_Pi_h_ne_t_W_h.symm
                | ext _ _ _ _ hiff ih => exact ih b' hb' hR ((hiff tf).2 hPtf) hTp
            refine WLo.sup ta tf BA (BLo_le hlt TA ta hloA) hBBA (fun b hb => ?_) (fun b y hb hfy => ?_)
            · obtain ⟨y, hfy, _⟩ := hpi_k b (BUp_le (Nat.le_of_lt hlt) BA b hb) (tW TA TB) (evals_K _ _)
              exact ⟨y, hfy⟩
            · obtain ⟨y', hfy', hloY⟩ := hpi_k b (BUp_le (Nat.le_of_lt hlt) BA b hb) (tW TA TB) (evals_K _ _)
              have ey : y' = y := evalsTo_det hfy' hfy; subst y'
              exact BLo_w_to_WLo (BLo_le (Nat.le_of_lt hlt) (tW TA TB) y hloY)
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem op_w_hit_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal steps pf_ty : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_w_hit_m go goM fl (Tree.fork env (lenT ρ)) goal steps pf_ty = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_w_hit_m at h
  rcases selT_cases h with ⟨hboth, h1⟩ | ⟨_, hf⟩
  · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
    obtain ⟨tv, htv⟩ := is_stem_inv hSTo
    obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
    obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
    obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
    rw [htv, hvv] at h1; simp only [pair_fst_m, triT] at h1
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, hf⟩
    · obtain ⟨hww, hsym⟩ := and_inv hc
      obtain ⟨p, rfl, hp⟩ := is_w_ty_sound hE hww hDT
      obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
      rcases selT_cases h2 with ⟨hc2, h3⟩ | ⟨_, hf⟩
      · obtain ⟨hfk, hc3⟩ := and_inv hc2
        obtain ⟨hhit, hc4⟩ := and_inv hc3
        obtain ⟨heqA, heqB⟩ := and_inv hc4
        obtain ⟨TA, TB, rfl, hA, hB⟩ := v_is_fork_sound hfk hp
        obtain ⟨p_w, hp_w⟩ := is_stem_inv hhit
        obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp_w
        obtain ⟨u0, A0, B0, t0, TA0, TB0, rfl, hu0, hA0, hB0, hw0⟩ := layer_inv11 hlay ht
        have eu : u0 = u := hk; subst u0
        have epw : Tree.fork A0 B0 = p_w := hpp; subst p_w
        have et : t0 = t := Option.some.inj (hu0.symm.trans (den_sym_inv hDt)); subst t0
        rw [hp_w] at heqA heqB; simp only [pair_fst_m, pair_snd_m, triT] at heqA heqB
        have eTA : TA0 = TA := (check_eq_sound hE fl hA0 hA).1 (tree_eq_inv _ _ heqA)
        have eTB : TB0 = TB := (check_eq_sound hE fl hB0 hB).1 (tree_eq_inv _ _ heqB)
        subst TA0; subst TB0
        have hE0 := envSat_le (Nat.le_of_lt hlt) hE
        have hTy : ∃ k P, TySem k (tW TA TB) P := by
          rcases selT_cases h3 with ⟨hg0, _⟩ | ⟨_, h3b⟩
          · have hG := hgo ρ env _ pf_ty hg0 (Machine.done (tUniv 0)) (Machine.done (tW TA TB))
              hE0 (sim_den (DenMach.done (Den.conc _))) (sim_den (DenMach.done hDT))
            obtain ⟨Tu, Tw, hTu, hTw, hlo⟩ := hG
            have e1 : Tu = tUniv 0 := mAdvance_det hTu (reaches_done _); subst Tu
            have e2 : Tw = tW TA TB := mAdvance_det hTw (reaches_done _); subst Tw
            obtain ⟨P, hP⟩ := BLo_univ_inv hlo
            exact ⟨0, P, hP⟩
          · rcases selT_cases h3b with ⟨hg1, _⟩ | ⟨_, hg2⟩
            · have hG := hgo ρ env _ pf_ty hg1 (Machine.done (tUniv 1)) (Machine.done (tW TA TB))
                hE0 (sim_den (DenMach.done (Den.conc _))) (sim_den (DenMach.done hDT))
              obtain ⟨Tu, Tw, hTu, hTw, hlo⟩ := hG
              have e1 : Tu = tUniv 1 := mAdvance_det hTu (reaches_done _); subst Tu
              have e2 : Tw = tW TA TB := mAdvance_det hTw (reaches_done _); subst Tw
              obtain ⟨P, hP⟩ := BLo_univ_inv hlo
              exact ⟨1, P, hP⟩
            · have hG := hgo ρ env _ pf_ty hg2 (Machine.done (tUniv 2)) (Machine.done (tW TA TB))
                hE0 (sim_den (DenMach.done (Den.conc _))) (sim_den (DenMach.done hDT))
              obtain ⟨Tu, Tw, hTu, hTw, hlo⟩ := hG
              have e1 : Tu = tUniv 2 := mAdvance_det hTu (reaches_done _); subst Tu
              have e2 : Tw = tW TA TB := mAdvance_det hTw (reaches_done _); subst Tw
              obtain ⟨P, hP⟩ := BLo_univ_inv hlo
              exact ⟨2, P, hP⟩
        obtain ⟨k0, P, hP⟩ := hTy
        exact ⟨tW TA TB, t, hRT, hRt, exact_transfer hP (WUp_to_BUp_w hw0)⟩
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem op_split_w_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal k u : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_split_w_m go goM fl (Tree.fork env (lenT ρ)) goal k u = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_split_w_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hhit, hck⟩ | ⟨_, hf⟩
  · obtain ⟨ab, hab⟩ := is_stem_inv hhit
    obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hab
    obtain ⟨u0, A0, B0, tu, TA, TB, rfl, hu0, hA, hB, hw⟩ := layer_inv11 hlay ht
    have eu : u0 = u := hk; subst u0
    have eab : Tree.fork A0 B0 = ab := hpp; subst ab
    rw [hab] at hck; simp only [pair_fst_m, pair_snd_m, triT] at hck
    cases hw with
    | @sup ta tf hta htot hch =>
      have hE0 := envSat_le (Nat.le_of_lt hlt) hE
      have hext := ext_app ρ [ta, tf]
      have hρ1 : symAt (ρ ++ [ta, tf]) (lenT ρ) = some ta := symAt_len ρ ta [tf]
      have hρ2 : symAt (ρ ++ [ta, tf]) (Tree.fork Tree.leaf (lenT ρ)) = some tf := symAt_len1 ρ ta tf []
      have hE1 : EnvSat (ρ ++ [ta, tf]) N0 (assume_ty_m env A0 (lenT ρ)) :=
        assume_ty_sound (envSat_ext hext hE0) hρ1 (den_ext hext hA) (BUp_le hlt TA ta hta)
      have hWF : LayerSat (ρ ++ [ta, tf]) N0
          (Tree.fork N14 (Tree.fork (Tree.fork Tree.leaf (lenT ρ))
            (Tree.fork u (Tree.fork (Tree.fork N2 (lenT ρ)) (Tree.fork A0 B0))))) := by
        refine LayerSat.wf hρ2 (symAt_ext hext hu0) (Den.sym hρ1) (den_ext hext hA) (den_ext hext hB) rfl ?_ ?_
        · intro TB1 hTB1 b hb
          exact htot TB1 hTB1 b (BLo_le (Nat.le_of_lt hlt) TB1 b hb)
        · intro TB1 hTB1 b y hb hfy
          exact WUp_mono (BLo_le (Nat.le_of_lt hlt)) (BUp_le (Nat.le_of_lt hlt))
            (hch TB1 hTB1 b y (BLo_le (Nat.le_of_lt hlt) TB1 b hb) hfy)
      have hSub : LayerSat (ρ ++ [ta, tf]) N0
          (Tree.fork N1 (Tree.fork u (v_fork_m (Tree.fork N2 (lenT ρ))
            (Tree.fork N2 (Tree.fork Tree.leaf (lenT ρ)))))) :=
        LayerSat.subst (symAt_ext hext hu0) (den_v_fork (Den.sym hρ1) (Den.sym hρ2))
      have hE3 := EnvSat.cons hSub (EnvSat.cons hWF hE1)
      rw [← lenT_snoc2 ρ ta tf] at hck
      obtain ⟨T, t, hT, ht, hlo⟩ :=
        call_k_sound hgo hck M_T M_v hE3 (sim_ext hext hST) (sim_ext hext hSv)
      exact ⟨T, t, hT, ht, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
  · exact Tree.noConfusion hf

theorem op_w_child_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal k f0 b0 steps pf_b : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_w_child_m go goM fl (Tree.fork env (lenT ρ)) goal k f0 b0 steps pf_b = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_w_child_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hc, h1⟩ | ⟨_, hf⟩
  · obtain ⟨hsym, hwf⟩ := and_inv hc
    obtain ⟨tb, hDb⟩ := v_wf_den (natToTree 16) hwf
    rcases selT_cases h1 with ⟨hhit, h2⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv hhit
      obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
      obtain ⟨u2, u, sv, A, B, t2, tu, tv1, TA, TB, rfl, hu2, hu, hsv, hA, hB, htu, htot, hch⟩ :=
        layer_inv14 hlay ht
      have ef : resolve_head_m (natToTree 16) env f0 = Tree.fork N2 u2 := by
        obtain ⟨fu, hfu⟩ := v_is_sym_inv hsym
        rw [hfu] at hk ⊢; simp only [pair_snd_m, triT] at hk
        exact congrArg (Tree.fork N2) hk.symm
      have ep : Tree.fork u (Tree.fork sv (Tree.fork A B)) = p := hpp; subst p
      rw [hp] at h2; simp only [pair_fst_m, pair_snd_m, triT] at h2
      rcases selT_cases h2 with ⟨hc2, hck⟩ | ⟨_, hf⟩
      · obtain ⟨hb1, hgoB⟩ := and_inv hc2
        obtain ⟨b1, hb1_eq⟩ := is_stem_inv hb1
        have hE0 := envSat_le (Nat.le_of_lt hlt) hE
        obtain ⟨TB1, hTB1, hDB1⟩ := eval_mach_sim hE0 (sim_den (DenMach.run hB hsv DenStack.nil)) hb1_eq
        rw [hb1_eq] at hgoB; simp only [pair_fst_m, triT] at hgoB
        have hGB := hgo ρ env _ pf_b hgoB (Machine.done TB1) (Machine.done tb)
          hE0 (sim_den (DenMach.done hDB1)) (sim_den (DenMach.done hDb))
        obtain ⟨TB1', tb', hTB1', htb', hloB⟩ := hGB
        have e1 : TB1' = TB1 := mAdvance_det hTB1' (reaches_done _); subst TB1'
        have e2 : tb' = tb := mAdvance_det htb' (reaches_done _); subst tb'
        have hloB_N : BLo N TB1 tb := BLo_le hlt TB1 tb hloB
        obtain ⟨tc, hfc⟩ := htot TB1 hTB1 tb hloB_N
        have hw_c : WUp (BLo N) (BUp N) TA TB tc := hch TB1 hTB1 tb tc hloB_N hfc
        have hstep : WStep (BLo N) TB tc tu := by
          rw [htu]; exact WStep.child hTB1 hloB_N hfc
        have hext := ext_app ρ [tc]
        have hρc : symAt (ρ ++ [tc]) (lenT ρ) = some tc := symAt_len ρ tc []
        have hLw : LayerSat (ρ ++ [tc]) N (Tree.fork N11 (Tree.fork (lenT ρ) (Tree.fork A B))) :=
          LayerSat.w hρc (den_ext hext hA) (den_ext hext hB) hw_c
        have hE1 : EnvSat (ρ ++ [tc]) N0
            (Tree.fork (Tree.fork N12 (Tree.fork (lenT ρ) (Tree.fork u B)))
              (Tree.fork (Tree.fork N11 (Tree.fork (lenT ρ) (Tree.fork A B))) env)) :=
          EnvSat.cons_wsub (Nat.le_of_lt hlt) hρc (symAt_ext hext hu) (den_ext hext hB) hstep
            (EnvSat.cons hLw (envSat_ext hext hE))
        have hDf : Den (ρ ++ [tc]) (resolve_head_m (natToTree 16) env f0) t2 := by
          rw [ef]; exact Den.sym (symAt_ext hext hu2)
        have hE2 := EnvSat.cons (LayerSat.memo hDf (den_ext hext hDb) hρc hfc) hE1
        rw [← lenT_snoc ρ tc] at hck
        obtain ⟨T, t, hT, ht, hlo⟩ :=
          call_k_sound hgo hck M_T M_v hE2 (sim_ext hext hST) (sim_ext hext hSv)
        exact ⟨T, t, hT, ht, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem op_intro_wrec_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal k steps : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_intro_wrec_m go goM fl (Tree.fork env (lenT ρ)) goal k steps = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_intro_wrec_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hboth, h1⟩ | ⟨_, hf⟩
  · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
    obtain ⟨tv, htv⟩ := is_stem_inv hSTo
    obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
    obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
    obtain ⟨f, hRf, hDf⟩ := eval_mach_sim hE hSv hvv
    rw [htv, hvv] at h1; simp only [pair_fst_m, triT] at h1
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, hf⟩
    · obtain ⟨hwp, hfix⟩ := and_inv hc
      obtain ⟨p, rfl, hp⟩ := is_pi_ty_sound hE hwp hDT
      rcases selT_cases h2 with ⟨hfk, h3⟩ | ⟨_, hf⟩
      · obtain ⟨TA, TF, rfl, hA, hF⟩ := v_is_fork_sound hfk hp
        rcases selT_cases h3 with ⟨hc2, hck⟩ | ⟨_, hf⟩
        · obtain ⟨hww, hfkW⟩ := and_inv hc2
          have hAr := resolve_sound hE (natToTree 16) hA
          obtain ⟨pw, rfl, hpw⟩ := is_w_ty_sound hE hww hAr
          obtain ⟨TWA, TWB, rfl, hWA, hWB⟩ := v_is_fork_sound hfkW hpw
          refine ⟨tPi (tW TWA TWB) TF, f, hRT, hRf, BLo_of_LoK ?_⟩
          rw [tyKind_pi]
          intro a ha
          cases N with
          | zero => exact absurd hlt (Nat.not_lt_zero _)
          | succ N' =>
            have hle' : N0 ≤ N' := Nat.lt_succ_iff.mp hlt
            have hw_a : WUp (BLo N') (BUp N') TWA TWB a := by
              have hup' := BUp_upK ha; rw [tyKind_w] at hup'; exact hup'
            have hmain : ∀ x, WUp (BLo N') (BUp N') TWA TWB x →
                ∃ B y, EvalsTo TF x B ∧ EvalsTo f x y ∧ BLo (N' + 1) B y := by
              intro x hx
              refine wUp_desc_ind (P := fun z => ∃ B y, EvalsTo TF z B ∧ EvalsTo f z y ∧ BLo (N' + 1) B y) ?_ x hx
              intro z hz ih
              have hE0 := envSat_le (Nat.le_trans hle' (Nat.le_succ N')) hE
              have hext := ext_app ρ [z]
              have hρz : symAt (ρ ++ [z]) (lenT ρ) = some z := symAt_len ρ z []
              have hz_up_N : BUp (N' + 1) (tW TWA TWB) z := by
                rw [BUp_succ, tyKind_w]
                exact ⟨hz, BUp_exact (WUp_to_BUp_w hz)⟩
              have hz_up : BUp (N0 + 1) (tW TWA TWB) z :=
                BUp_le (Nat.add_le_add_right hle' 1) (tW TWA TWB) z hz_up_N
              have hE1 : EnvSat (ρ ++ [z]) N0 (assume_ty_m env (resolve_head_m (natToTree 16) env (v_left_m (wait_dat_m env tv))) (lenT ρ)) :=
                assume_ty_sound (envSat_ext hext hE0) hρz (den_ext hext hAr) hz_up
              have hWRec : LayerSat (ρ ++ [z]) N0
                  (Tree.fork N13 (Tree.fork vv
                    (Tree.fork (Tree.fork (resolve_head_m (natToTree 16) env (v_left_m (wait_dat_m env tv))) (v_right_m (wait_dat_m env tv)))
                      (Tree.fork (lenT ρ) (v_right_m (wait_dat_m env (resolve_head_m (natToTree 16) env (v_left_m (wait_dat_m env tv))))))))) := by
                refine LayerSat.wrec hle' (den_ext hext hDf) (den_ext hext hAr) (den_ext hext hF)
                  hρz (den_ext hext hWB) ?_
                intro a' hdesc _ B' hFB'
                obtain ⟨B'', y, hFB'', hfy, hlo'⟩ := ih a' hdesc
                have eB' : B'' = B' := evalsTo_det hFB'' hFB'; subst B''
                exact ⟨y, hfy, BUp_le (Nat.le_trans hle' (Nat.le_succ N')) B' y (BLo_BUp (N' + 1) B' y hlo')⟩
              have hE2 := EnvSat.cons hWRec hE1
              rw [← lenT_snoc ρ z] at hck
              have hSimV := unfold_fix_app_sim (den_ext hext hDf) (Den.sym hρz)
              obtain ⟨B, y, hFB, hfy, hlo⟩ :=
                call_k_sound hgo hck (Machine.run TF z []) (Machine.run f z []) hE2
                  (sim_den (DenMach.run (den_ext hext hF) (Den.sym hρz) DenStack.nil))
                  hSimV
              exact ⟨B, y, hFB, hfy, BLo_le (Nat.add_le_add_right hle' 1) B y hlo⟩
            exact hmain a hw_a
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem op_app_wih_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal k f0 c0 steps pf_c : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_app_wih_m go goM fl (Tree.fork env (lenT ρ)) goal k f0 c0 steps pf_c = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_app_wih_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hc, h1⟩ | ⟨_, hf⟩
  · obtain ⟨hhit, hc2⟩ := and_inv hc
    obtain ⟨hsym, hc3⟩ := and_inv hc2
    obtain ⟨hnat, hlt_c⟩ := and_inv hc3
    obtain ⟨p, hp⟩ := is_stem_inv hhit
    obtain ⟨cu, hcu⟩ := v_is_sym_inv hsym
    rw [hcu] at hnat hlt_c; simp only [pair_snd_m, triT] at hnat hlt_c
    obtain ⟨tc, htc⟩ := symAt_nat_lt ρ hnat hlt_c
    obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
    obtain ⟨f_l, A_l, F_l, orig_l, B_l, _, _, _, _, _, _, rfl, _, _, _, _, _, _, _⟩ := layer_inv13 hlay ht
    have ep : Tree.fork (Tree.fork A_l F_l) (Tree.fork orig_l B_l) = p := hpp; subst p
    obtain ⟨tf, TA, TF, to, TB0, N_rec, _, hDf, hA, hF, _, _, hih, hdesc_fn⟩ := w_rec_desc_sound hE hp
    rw [hp] at h1; simp only [pair_fst_m, pair_snd_m, triT] at h1
    rw [hcu] at h1; simp only [pair_snd_m, triT] at h1
    rcases selT_cases h1 with ⟨hdesc, hcf⟩ | ⟨_, hf⟩
    · have hwd : WDesc (BLo N_rec) TB0 tc to := hdesc_fn cu tc htc hdesc
      have hDc : Den ρ (Tree.fork N2 cu) tc := Den.sym htc
      exact check_fn_call_sound hlt hgo hE hDf hA hF
        (fun tx hDx => by rw [den_det hDx hDc]; exact hih tc hwd)
        hcf M_T M_v hE hST hSv
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem op_univ_w_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal steps pA pB : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM)
    (h : op_univ_w_m go goM fl (Tree.fork env (lenT ρ)) goal steps pA pB = Tree.leaf) :
    GoalOk N ρ env goal := by
  intro M_T M_v hE hST hSv
  unfold op_univ_w_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hboth, h1⟩ | ⟨_, hf⟩
  · obtain ⟨hSTo, hSvo⟩ := and_inv hboth
    obtain ⟨tv, htv⟩ := is_stem_inv hSTo
    obtain ⟨vv, hvv⟩ := is_stem_inv hSvo
    obtain ⟨T, hRT, hDT⟩ := eval_mach_sim hE hST htv
    obtain ⟨t, hRt, hDt⟩ := eval_mach_sim hE hSv hvv
    rw [htv, hvv] at h1; simp only [pair_fst_m, triT] at h1
    rcases selT_cases h1 with ⟨hc, h2⟩ | ⟨_, hf⟩
    · obtain ⟨hwu, hww⟩ := and_inv hc
      obtain ⟨pk, rfl, hpk⟩ := is_univ_ty_sound hE hwu hDT
      obtain ⟨pw, rfl, hpw⟩ := is_w_ty_sound hE hww hDt
      rcases selT_cases h2 with ⟨hc2, hfam⟩ | ⟨_, hf⟩
      · obtain ⟨hconc, hc1⟩ := and_inv hc2
        obtain ⟨hnat, hfk⟩ := and_inv hc1
        obtain ⟨kv, hkv⟩ := is_stem_inv hconc
        rw [hkv] at hpk hnat hfam; simp only [pair_fst_m, triT] at hnat hfam
        have epk := den_conc_inv hpk; subst epk
        obtain ⟨k0, rfl⟩ := Nat_inv hnat
        obtain ⟨TA, TF, rfl, hA, hF⟩ := v_is_fork_sound hfk hpw
        have hE0 := envSat_le (Nat.le_of_lt hlt) hE
        obtain ⟨PA, hPA, htot, hB⟩ := check_univ_fam_sound hgo hE0 hA hF hfam
        obtain ⟨P, hP⟩ := tySem_w_of_pointwise hPA htot hB
        exact ⟨tUniv k0, tW TA TF, hRT, hRt, BLo_of_LoK (by
          rw [tyKind_univ]; exact ⟨P, hP⟩)⟩
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

/-- Handler 5 (`h_w_step`) is independently sound. -/
theorem h_w_step_sound : SoundHandlerStep h_w_step_m := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  unfold h_w_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨_, hs⟩ | ⟨_, h1⟩
    · exact op_intro_w_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h1 with ⟨_, hs⟩ | ⟨_, h2⟩
    · exact op_w_hit_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h2 with ⟨_, hs⟩ | ⟨_, h3⟩
    · exact op_split_w_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h3 with ⟨_, hs⟩ | ⟨_, h4⟩
    · exact op_w_child_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h4 with ⟨_, hs⟩ | ⟨_, h5⟩
    · exact op_intro_wrec_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h5 with ⟨_, hs⟩ | ⟨_, h6⟩
    · exact op_app_wih_sound hlt hgo (Tree.stem.inj hs)
    rcases selT_cases h6 with ⟨_, hs⟩ | ⟨_, hf⟩
    · exact op_univ_w_sound hlt hgo (Tree.stem.inj hs)
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- ================================================================
-- 8. Compositional Engine & Stack Soundness (`ValidStack` → Sound!)
-- ================================================================

theorem eff_engine_sound (h : Tree) (hC1 : Tree → (Tree → Tree) → Tree)
    (hM : Tree → (Tree → Tree) → Tree → Tree) (hsound : SoundHandler hM) :
    ∀ fl, GoOk (flen fl) (eff_engine_m h hC1 hM fl) := by
  intro fl
  induction fl with
  | leaf =>
    intro ρ env goal pf hr
    exact Tree.noConfusion hr
  | stem fl1 ih =>
    intro ρ env goal pf hr
    change selT (env_pruned_m env) Tree.leaf
      (selT (is_eff_op_m pf)
        (hM (eff_engine_c2 h hC1 hM fl1) (eff_engine_m h hC1 hM fl1)
          (Tree.fork fl1 (Tree.fork (Tree.fork env (lenT ρ))
            (Tree.fork goal (Tree.fork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf))))))
        (Tree.stem Tree.leaf)) = Tree.leaf at hr
    rcases selT_cases hr with ⟨hp, _⟩ | ⟨_, hr1⟩
    · intro M_T M_v hE _ _
      exact absurd hp (env_not_pruned hE)
    · rcases selT_cases hr1 with ⟨_, hh⟩ | ⟨_, hf⟩
      · exact hsound (flen fl1) (flen fl1 + 1) _ _ fl1 ρ env goal _ _ (Nat.lt_succ_self _) ih hh
      · exact Tree.noConfusion hf
  | fork _ fl1 _ ih =>
    intro ρ env goal pf hr
    change selT (env_pruned_m env) Tree.leaf
      (selT (is_eff_op_m pf)
        (hM (eff_engine_c2 h hC1 hM fl1) (eff_engine_m h hC1 hM fl1)
          (Tree.fork fl1 (Tree.fork (Tree.fork env (lenT ρ))
            (Tree.fork goal (Tree.fork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf))))))
        (Tree.stem Tree.leaf)) = Tree.leaf at hr
    rcases selT_cases hr with ⟨hp, _⟩ | ⟨_, hr1⟩
    · intro M_T M_v hE _ _
      exact absurd hp (env_not_pruned hE)
    · rcases selT_cases hr1 with ⟨_, hh⟩ | ⟨_, hf⟩
      · exact hsound (flen fl1) (flen fl1 + 1) _ _ fl1 ρ env goal _ _ (Nat.lt_succ_self _) ih hh
      · exact Tree.noConfusion hf

theorem check_eff_m_sound {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree} (hsound : SoundHandler hM)
    {fuel T v pf : Tree} (hchk : check_eff_m h hC1 hM fuel T v pf = Tree.leaf) :
    SemInhabits T v := by
  have hg := eff_engine_sound h hC1 hM hsound fuel [] Tree.leaf
    (Tree.fork (Tree.fork Tree.leaf (Tree.stem T)) (Tree.fork Tree.leaf (Tree.stem v))) pf hchk
    (Machine.done T) (Machine.done v) EnvSat.nil
    (sim_den (DenMach.done (Den.conc T))) (sim_den (DenMach.done (Den.conc v)))
  obtain ⟨T', v', hT', hv', hlo⟩ := hg
  have e1 : T' = T := mAdvance_det hT' (reaches_done T); subst T'
  have e2 : v' = v := mAdvance_det hv' (reaches_done v); subst v'
  intro lvl P hP
  exact (bridge (flen fuel + 1) hP v).1 hlo

/-- Every valid handler stack lifts cleanly and satisfies `SoundHandler`! -/
theorem validStack_lifted_sound {h : Tree} (hv : ValidStack h) :
    ∃ (hC1 : Tree → (Tree → Tree) → Tree) (hM : Tree → (Tree → Tree) → Tree → Tree),
      (∀ go goM, (∀ r, EvalsTo go r (goM r)) → EvalsTo h go (hC1 go goM)) ∧
      (∀ go goM, (∀ r, EvalsTo go r (goM r)) → ∀ fr, EvalsTo (hC1 go goM) fr (hM go goM fr)) ∧
      SoundHandler hM := by
  induction hv with
  | fail =>
    exact ⟨h_fail_c1, h_fail_m, h_fail_l1, h_fail_l2, h_fail_sound⟩
  | @pure h0 h' _ hev ih =>
    obtain ⟨c1, m, hl1, hl2, hs⟩ := ih
    have e : h' = h_pure_c1 h0 c1 m := evalsTo_det hev (h_pure_l1 h0 c1 m hl1 hl2)
    subst e
    exact ⟨h_pure_c2 h0 c1 m, h_pure_m h0 c1 m,
      h_pure_l2 h0 c1 m hl1 hl2, h_pure_l3 h0 c1 m hl1 hl2,
      chain_h_sound h_pure_step_sound hs⟩
  | @pi h0 h' _ hev ih =>
    obtain ⟨c1, m, hl1, hl2, hs⟩ := ih
    have e : h' = h_pi_c1 h0 c1 m := evalsTo_det hev (h_pi_l1 h0 c1 m hl1 hl2)
    subst e
    exact ⟨h_pi_c2 h0 c1 m, h_pi_m h0 c1 m,
      h_pi_l2 h0 c1 m hl1 hl2, h_pi_l3 h0 c1 m hl1 hl2,
      chain_h_sound h_pi_step_sound hs⟩
  | @univ h0 h' _ hev ih =>
    obtain ⟨c1, m, hl1, hl2, hs⟩ := ih
    have e : h' = h_univ_c1 h0 c1 m := evalsTo_det hev (h_univ_l1 h0 c1 m hl1 hl2)
    subst e
    exact ⟨h_univ_c2 h0 c1 m, h_univ_m h0 c1 m,
      h_univ_l2 h0 c1 m hl1 hl2, h_univ_l3 h0 c1 m hl1 hl2,
      chain_h_sound h_univ_step_sound hs⟩
  | @ind h0 h' _ hev ih =>
    obtain ⟨c1, m, hl1, hl2, hs⟩ := ih
    have e : h' = h_ind_c1 h0 c1 m := evalsTo_det hev (h_ind_l1 h0 c1 m hl1 hl2)
    subst e
    exact ⟨h_ind_c2 h0 c1 m, h_ind_m h0 c1 m,
      h_ind_l2 h0 c1 m hl1 hl2, h_ind_l3 h0 c1 m hl1 hl2,
      chain_h_sound h_ind_step_sound hs⟩
  | @w h0 h' _ hev ih =>
    obtain ⟨c1, m, hl1, hl2, hs⟩ := ih
    have e : h' = h_w_c1 h0 c1 m := evalsTo_det hev (h_w_l1 h0 c1 m hl1 hl2)
    subst e
    exact ⟨h_w_c2 h0 c1 m, h_w_m h0 c1 m,
      h_w_l2 h0 c1 m hl1 hl2, h_w_l3 h0 c1 m hl1 hl2,
      chain_h_sound h_w_step_sound hs⟩

-- ================================================================
-- 9. Stack Monotonicity (`H_PURE ⊆ H_BASE ⊆ H_IND ⊆ H_FULL`)
-- ================================================================

def GoLe (f g : Tree → Tree) : Prop :=
  ∀ r, f r = Tree.leaf → g r = Tree.leaf

theorem call_k_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    {fl ctx goal k arg : Tree} :
    call_k_m g1 m1 fl ctx goal k arg = Tree.leaf →
    call_k_m g2 m2 fl ctx goal k arg = Tree.leaf := by
  intro h; unfold call_k_m at h ⊢
  rcases selT_cases h with ⟨hs, hr⟩ | ⟨_, hf⟩
  · rw [hs]; exact hle _ hr
  · exact Tree.noConfusion hf

theorem step_hyp_branch_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    {fl ctx goal k br env0 steps m0 : Tree} :
    step_hyp_branch_m g1 m1 fl ctx goal k br env0 steps m0 = Tree.leaf →
    step_hyp_branch_m g2 m2 fl ctx goal k br env0 steps m0 = Tree.leaf := by
  intro h; unfold step_hyp_branch_m at h ⊢
  generalize m_steps_env_m fl env0 Tree.leaf steps m0 = m at h ⊢
  rcases selT_cases h with ⟨hfk, h0⟩ | ⟨hfk, hck⟩
  · rw [hfk]
    rcases selT_cases h0 with ⟨h1, h2⟩ | ⟨h1, h2⟩
    · rw [h1]; rcases selT_cases h2 with ⟨h3, _⟩ | ⟨h3, h4⟩
      · rw [h3]; rfl
      · rw [selT_ne h3]; exact call_k_mono (g2 := g2) hle h4
    · rw [selT_ne h1]; rcases selT_cases h2 with ⟨h3, h4⟩ | ⟨h3, h4⟩
      · rw [h3]; exact call_k_mono (g2 := g2) hle h4
      · rw [selT_ne h3]; exact call_k_mono (g2 := g2) hle h4
  · rw [selT_ne hfk]; exact call_k_mono (g2 := g2) hle hck

theorem check_univ_fam_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    {ctx lvl A fam pA pB : Tree} :
    check_univ_fam_m g1 m1 ctx lvl A fam pA pB = Tree.leaf →
    check_univ_fam_m g2 m2 ctx lvl A fam pA pB = Tree.leaf := by
  intro h; unfold check_univ_fam_m at h ⊢
  rcases selT_cases h with ⟨h1, h2⟩ | ⟨_, hf⟩
  · rw [hle _ h1]
    rcases selT_cases h2 with ⟨h3, h4⟩ | ⟨h3, h4⟩
    · rw [h3]; exact hle _ h4
    · rw [selT_ne h3]; exact hle _ h4
  · exact Tree.noConfusion hf

theorem check_fn_call_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    {fl ctx goal f A fam x steps pf_x k : Tree} :
    check_fn_call_m g1 m1 fl ctx goal f A fam x steps pf_x k = Tree.leaf →
    check_fn_call_m g2 m2 fl ctx goal f A fam x steps pf_x k = Tree.leaf := by
  intro h; unfold check_fn_call_m at h ⊢
  rcases selT_cases h with ⟨hc, h2⟩ | ⟨_, hf⟩
  · obtain ⟨hwf, hgoX⟩ := and_inv hc
    rw [hwf, hle _ hgoX]
    rcases selT_cases h2 with ⟨hs, hck⟩ | ⟨_, hf⟩
    · rw [hs]; exact call_k_mono (g2 := g2) hle hck
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem h_pure_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    h_pure_step_m g1 m1 fr = Tree.stem Tree.leaf → h_pure_step_m g2 m2 fr = Tree.stem Tree.leaf := by
  intro h; unfold h_pure_step_m at h ⊢
  rcases selT_cases h with ⟨hc, h0⟩ | ⟨_, hf⟩
  · rw [hc]
    rcases selT_cases h0 with ⟨t0, hr⟩ | ⟨t0, h1⟩
    · rw [t0]; exact hr
    rw [selT_ne t0]; rcases selT_cases h1 with ⟨t1, hr⟩ | ⟨t1, h2⟩
    · rw [t1]; exact hr
    rw [selT_ne t1]; rcases selT_cases h2 with ⟨t2, hr⟩ | ⟨t2, h3⟩
    · rw [t2]; exact hr
    rw [selT_ne t2]; rcases selT_cases h3 with ⟨t3, hr⟩ | ⟨t3, h4⟩
    · rw [t3]; apply congrArg Tree.stem
      have h' := Tree.stem.inj hr; unfold op_step_hyp_m at h' ⊢
      rcases selT_cases h' with ⟨_, hf⟩ | ⟨hs1, hb⟩
      · exact Tree.noConfusion hf
      · rw [selT_ne hs1]
        rcases selT_cases hb with ⟨hfk, hb1⟩ | ⟨_, hf⟩
        · rw [hfk]
          rcases selT_cases hb1 with ⟨hs2, hb2⟩ | ⟨hs2, hb2⟩
          · rw [hs2]; exact hb2
          rw [selT_ne hs2]; rcases selT_cases hb2 with ⟨hs3, hb3⟩ | ⟨_, hf⟩
          · rw [hs3]; rcases selT_cases hb3 with ⟨hs4, hb4⟩ | ⟨hs4, hb4⟩
            · rw [hs4]; exact call_k_mono (g2 := g2) hle hb4
            rw [selT_ne hs4]; rcases selT_cases hb4 with ⟨hs5, hb5⟩ | ⟨hs5, hb5⟩
            · rw [hs5]; obtain ⟨ha, hb'⟩ := and_inv hb5
              rw [step_hyp_branch_mono (g2 := g2) hle ha, step_hyp_branch_mono (g2 := g2) hle hb']; rfl
            rw [selT_ne hs5]; rcases selT_cases hb5 with ⟨hs6, hb6⟩ | ⟨_, hf⟩
            · rw [hs6]; obtain ⟨ha, hb'⟩ := and_inv hb6
              rw [step_hyp_branch_mono (g2 := g2) hle ha, step_hyp_branch_mono (g2 := g2) hle hb']; rfl
            · exact Tree.noConfusion hf
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
    rw [selT_ne t3]; rcases selT_cases h4 with ⟨t4, hr⟩ | ⟨t4, h5⟩
    · rw [t4]; apply congrArg Tree.stem
      have h' := Tree.stem.inj hr; unfold op_split_m at h' ⊢
      rcases selT_cases h' with ⟨_, hf⟩ | ⟨hs1, hb⟩
      · exact Tree.noConfusion hf
      · rw [selT_ne hs1]; obtain ⟨h1, h23⟩ := and_inv hb; obtain ⟨h2, h3⟩ := and_inv h23
        rw [call_k_mono (g2 := g2) hle h1, call_k_mono (g2 := g2) hle h2, call_k_mono (g2 := g2) hle h3]; rfl
    rw [selT_ne t4]; rcases selT_cases h5 with ⟨t5, hr⟩ | ⟨t5, h6⟩
    · rw [t5]; apply congrArg Tree.stem
      have h' := Tree.stem.inj hr; unfold op_split_eq_m at h' ⊢
      rcases selT_cases h' with ⟨_, hf⟩ | ⟨hs1, hb1⟩
      · exact Tree.noConfusion hf
      · rw [selT_ne hs1]; rcases selT_cases hb1 with ⟨hs2, hb⟩ | ⟨_, hf⟩
        · rw [hs2]; obtain ⟨h1, h2⟩ := and_inv hb
          rw [call_k_mono (g2 := g2) hle h1, call_k_mono (g2 := g2) hle h2]; rfl
        · exact Tree.noConfusion hf
    rw [selT_ne t5]; rcases selT_cases h6 with ⟨t6, hr⟩ | ⟨t6, h7⟩
    · rw [t6]; apply congrArg Tree.stem
      have h' := Tree.stem.inj hr; unfold op_sigma_intro_m at h' ⊢
      rcases selT_cases h' with ⟨hs1, hb1⟩ | ⟨_, hf⟩
      · rw [hs1]; rcases selT_cases hb1 with ⟨hs2, hb2⟩ | ⟨_, hf⟩
        · rw [hs2]; rcases selT_cases hb2 with ⟨hs3, hb3⟩ | ⟨_, hf⟩
          · rw [hs3]; obtain ⟨h1, h2⟩ := and_inv hb3
            rw [hle _ h1, hle _ h2]; rfl
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    rw [selT_ne t6]; rcases selT_cases h7 with ⟨t7, hr⟩ | ⟨t7, h8⟩
    · rw [t7]; apply congrArg Tree.stem
      have h' := Tree.stem.inj hr; unfold op_split_sigma_m at h' ⊢
      rcases selT_cases h' with ⟨hs1, hb⟩ | ⟨_, hf⟩
      · rw [hs1]; exact call_k_mono (g2 := g2) hle hb
      · exact Tree.noConfusion hf
    rw [selT_ne t7]; rcases selT_cases h8 with ⟨t8, hr⟩ | ⟨t8, h9⟩
    · rw [t8]; apply congrArg Tree.stem
      have h' := Tree.stem.inj hr; unfold op_resolve_snd_m at h' ⊢
      rcases selT_cases h' with ⟨hs1, hb1⟩ | ⟨_, hf⟩
      · rw [hs1]; rcases selT_cases hb1 with ⟨hs2, hb2⟩ | ⟨_, hf⟩
        · rw [hs2]; exact call_k_mono (g2 := g2) hle hb2
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    rw [selT_ne t8]; rcases selT_cases h9 with ⟨t9, hr⟩ | ⟨t9, h10⟩
    · rw [t9]; apply congrArg Tree.stem
      have h' := Tree.stem.inj hr; unfold op_cut_m at h' ⊢
      rcases selT_cases h' with ⟨hs1, hb⟩ | ⟨_, hf⟩
      · rw [hle _ hs1]; exact call_k_mono (g2 := g2) hle hb
      · exact Tree.noConfusion hf
    rw [selT_ne t9]; rcases selT_cases h10 with ⟨t10, hr⟩ | ⟨_, hf⟩
    · rw [t10]; apply congrArg Tree.stem
      exact call_k_mono (g2 := g2) hle (Tree.stem.inj hr)
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem h_pi_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    h_pi_step_m g1 m1 fr = Tree.stem Tree.leaf → h_pi_step_m g2 m2 fr = Tree.stem Tree.leaf := by
  intro h; unfold h_pi_step_m at h ⊢
  rcases selT_cases h with ⟨hc, h0⟩ | ⟨_, hf⟩
  · rw [hc]
    rcases selT_cases h0 with ⟨t0, hr⟩ | ⟨t0, h1⟩
    · rw [t0]; apply congrArg Tree.stem; have h' := Tree.stem.inj hr
      rcases selT_cases h' with ⟨hs1, hb1⟩ | ⟨_, hf⟩
      · rw [hs1]; rcases selT_cases hb1 with ⟨hs2, hb2⟩ | ⟨_, hf⟩
        · rw [hs2]; rcases selT_cases hb2 with ⟨hs3, hb3⟩ | ⟨_, hf⟩
          · rw [hs3]; exact call_k_mono (g2 := g2) hle hb3
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    rw [selT_ne t0]; rcases selT_cases h1 with ⟨t1, hr⟩ | ⟨t1, h2⟩
    · rw [t1]; apply congrArg Tree.stem; have h' := Tree.stem.inj hr
      rcases selT_cases h' with ⟨hs1, hb1⟩ | ⟨_, hf⟩
      · rw [hs1]; rcases selT_cases hb1 with ⟨hs2, hb2⟩ | ⟨_, hf⟩
        · rw [hs2]; exact check_fn_call_mono (g2 := g2) hle hb2
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    rw [selT_ne t1]; rcases selT_cases h2 with ⟨t2, hr⟩ | ⟨t2, h3⟩
    · rw [t2]; exact hr
    rw [selT_ne t2]; rcases selT_cases h3 with ⟨t3, hr⟩ | ⟨_, hf⟩
    · rw [t3]; apply congrArg Tree.stem; have h' := Tree.stem.inj hr
      rcases selT_cases h' with ⟨hs1, hb1⟩ | ⟨_, hf⟩
      · rw [hs1]; rcases selT_cases hb1 with ⟨hs2, hb2⟩ | ⟨_, hf⟩
        · rw [hs2]; rcases selT_cases hb2 with ⟨hs3, hb3⟩ | ⟨_, hf⟩
          · rw [hs3]; exact check_univ_fam_mono (g2 := g2) hle hb3
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem h_univ_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    h_univ_step_m g1 m1 fr = Tree.stem Tree.leaf → h_univ_step_m g2 m2 fr = Tree.stem Tree.leaf := by
  intro h; unfold h_univ_step_m at h ⊢
  rcases selT_cases h with ⟨hc, h0⟩ | ⟨_, hf⟩
  · rw [hc]
    rcases selT_cases h0 with ⟨t0, hr⟩ | ⟨t0, h1⟩
    · rw [t0]; exact hr
    rw [selT_ne t0]; rcases selT_cases h1 with ⟨t1, hr⟩ | ⟨t1, h2⟩
    · rw [t1]; exact hr
    rw [selT_ne t1]; rcases selT_cases h2 with ⟨t2, hr⟩ | ⟨t2, h3⟩
    · rw [t2]; exact hr
    rw [selT_ne t2]; rcases selT_cases h3 with ⟨t3, hr⟩ | ⟨t3, h4⟩
    · rw [t3]; exact hr
    rw [selT_ne t3]; rcases selT_cases h4 with ⟨t4, hr⟩ | ⟨_, hf⟩
    · rw [t4]; apply congrArg Tree.stem; have h' := Tree.stem.inj hr
      rcases selT_cases h' with ⟨hs1, hb1⟩ | ⟨_, hf⟩
      · rw [hs1]; rcases selT_cases hb1 with ⟨hs2, hb2⟩ | ⟨_, hf⟩
        · rw [hs2]; rcases selT_cases hb2 with ⟨hs3, hb3⟩ | ⟨_, hf⟩
          · rw [hs3]; exact check_univ_fam_mono (g2 := g2) hle hb3
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem h_ind_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    h_ind_step_m g1 m1 fr = Tree.stem Tree.leaf → h_ind_step_m g2 m2 fr = Tree.stem Tree.leaf := by
  intro h; unfold h_ind_step_m at h ⊢
  rcases selT_cases h with ⟨hc, h0⟩ | ⟨_, hf⟩
  · rw [hc]
    rcases selT_cases h0 with ⟨t0, hr⟩ | ⟨t0, h1⟩
    · rw [t0]; apply congrArg Tree.stem; have h' := Tree.stem.inj hr
      rcases selT_cases h' with ⟨hs1, hb1⟩ | ⟨_, hf⟩
      · rw [hs1]; rcases selT_cases hb1 with ⟨hs2, hb2⟩ | ⟨_, hf⟩
        · rw [hs2]; rcases selT_cases hb2 with ⟨hs3, hb3⟩ | ⟨_, hf⟩
          · rw [hs3]; exact call_k_mono (g2 := g2) hle hb3
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    rw [selT_ne t0]; rcases selT_cases h1 with ⟨t1, hr⟩ | ⟨_, hf⟩
    · rw [t1]; apply congrArg Tree.stem; have h' := Tree.stem.inj hr
      rcases selT_cases h' with ⟨hs1, hb1⟩ | ⟨_, hf⟩
      · rw [hs1]; rcases selT_cases hb1 with ⟨hs2, hb2⟩ | ⟨_, hf⟩
        · rw [hs2]; exact check_fn_call_mono (g2 := g2) hle hb2
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- Tag-disjointness lemmas: higher handler steps return `Tree.leaf` (`None`) on lower-layer tags
private theorem tag_ne_tree_eq {a b : Nat} (hne : a ≠ b) :
    tree_eq_m (natToTree a) (natToTree b) ≠ Tree.leaf := by
  intro he; exact hne (natToTree_inj (tree_eq_inv _ _ he))

private theorem ne_of_lt_or_gt {n k a b : Nat} (h : n < a ∨ b < n) (hk1 : a ≤ k) (hk2 : k ≤ b) : n ≠ k :=
  match h with
  | Or.inl hlt => Nat.ne_of_lt (Nat.lt_of_lt_of_le hlt hk1)
  | Or.inr hgt => Nat.ne_of_gt (Nat.lt_of_le_of_lt hk2 hgt)

theorem h_pure_tag_le (g : Tree) (m : Tree → Tree) (fr : Tree)
    (h : h_pure_step_m g m fr = Tree.stem Tree.leaf) :
    ∃ n, pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n ∧ n ≤ 10 := by
  unfold h_pure_step_m at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨t0, _⟩ | ⟨_, h1⟩; · exact ⟨0, tree_eq_inv _ _ t0, by decide⟩
    rcases selT_cases h1 with ⟨t1, _⟩ | ⟨_, h2⟩; · exact ⟨1, tree_eq_inv _ _ t1, by decide⟩
    rcases selT_cases h2 with ⟨t2, _⟩ | ⟨_, h3⟩; · exact ⟨2, tree_eq_inv _ _ t2, by decide⟩
    rcases selT_cases h3 with ⟨t3, _⟩ | ⟨_, h4⟩; · exact ⟨3, tree_eq_inv _ _ t3, by decide⟩
    rcases selT_cases h4 with ⟨t4, _⟩ | ⟨_, h5⟩; · exact ⟨4, tree_eq_inv _ _ t4, by decide⟩
    rcases selT_cases h5 with ⟨t5, _⟩ | ⟨_, h6⟩; · exact ⟨5, tree_eq_inv _ _ t5, by decide⟩
    rcases selT_cases h6 with ⟨t6, _⟩ | ⟨_, h7⟩; · exact ⟨6, tree_eq_inv _ _ t6, by decide⟩
    rcases selT_cases h7 with ⟨t7, _⟩ | ⟨_, h8⟩; · exact ⟨7, tree_eq_inv _ _ t7, by decide⟩
    rcases selT_cases h8 with ⟨t8, _⟩ | ⟨_, h9⟩; · exact ⟨10, tree_eq_inv _ _ t8, by decide⟩
    rcases selT_cases h9 with ⟨t9, _⟩ | ⟨_, h10⟩; · exact ⟨8, tree_eq_inv _ _ t9, by decide⟩
    rcases selT_cases h10 with ⟨t10, _⟩ | ⟨_, hf⟩; · exact ⟨9, tree_eq_inv _ _ t10, by decide⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem h_pi_tag_range (g : Tree) (m : Tree → Tree) (fr : Tree)
    (h : h_pi_step_m g m fr = Tree.stem Tree.leaf) :
    ∃ n, pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n ∧ 11 ≤ n ∧ n ≤ 14 := by
  unfold h_pi_step_m at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨t0, _⟩ | ⟨_, h1⟩; · exact ⟨11, tree_eq_inv _ _ t0, by decide⟩
    rcases selT_cases h1 with ⟨t1, _⟩ | ⟨_, h2⟩; · exact ⟨12, tree_eq_inv _ _ t1, by decide⟩
    rcases selT_cases h2 with ⟨t2, _⟩ | ⟨_, h3⟩; · exact ⟨13, tree_eq_inv _ _ t2, by decide⟩
    rcases selT_cases h3 with ⟨t3, _⟩ | ⟨_, hf⟩; · exact ⟨14, tree_eq_inv _ _ t3, by decide⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem h_univ_tag_range (g : Tree) (m : Tree → Tree) (fr : Tree)
    (h : h_univ_step_m g m fr = Tree.stem Tree.leaf) :
    ∃ n, pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n ∧ 15 ≤ n ∧ n ≤ 19 := by
  unfold h_univ_step_m at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨t0, _⟩ | ⟨_, h1⟩; · exact ⟨15, tree_eq_inv _ _ t0, by decide⟩
    rcases selT_cases h1 with ⟨t1, _⟩ | ⟨_, h2⟩; · exact ⟨16, tree_eq_inv _ _ t1, by decide⟩
    rcases selT_cases h2 with ⟨t2, _⟩ | ⟨_, h3⟩; · exact ⟨17, tree_eq_inv _ _ t2, by decide⟩
    rcases selT_cases h3 with ⟨t3, _⟩ | ⟨_, h4⟩; · exact ⟨18, tree_eq_inv _ _ t3, by decide⟩
    rcases selT_cases h4 with ⟨t4, _⟩ | ⟨_, hf⟩; · exact ⟨19, tree_eq_inv _ _ t4, by decide⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem h_ind_tag_range (g : Tree) (m : Tree → Tree) (fr : Tree)
    (h : h_ind_step_m g m fr = Tree.stem Tree.leaf) :
    ∃ n, pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n ∧ 20 ≤ n ∧ n ≤ 21 := by
  unfold h_ind_step_m at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · rcases selT_cases h0 with ⟨t0, _⟩ | ⟨_, h1⟩; · exact ⟨20, tree_eq_inv _ _ t0, by decide⟩
    rcases selT_cases h1 with ⟨t1, _⟩ | ⟨_, hf⟩; · exact ⟨21, tree_eq_inv _ _ t1, by decide⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem h_pi_step_none_of_out (g : Tree) (m : Tree → Tree) (fr : Tree) {n : Nat}
    (htag : pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n)
    (hn : n < 11 ∨ 14 < n) :
    h_pi_step_m g m fr = Tree.leaf := by
  unfold h_pi_step_m
  cases h : is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) with
  | leaf =>
    change selT (tree_eq_m _ (natToTree 11)) _ (selT (tree_eq_m _ (natToTree 12)) _
      (selT (tree_eq_m _ (natToTree 13)) _ (selT (tree_eq_m _ (natToTree 14)) _ Tree.leaf))) = Tree.leaf
    rw [htag]
    rw [selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt hn (by decide) (by decide))),
        selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt hn (by decide) (by decide))),
        selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt hn (by decide) (by decide))),
        selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt hn (by decide) (by decide)))]
  | stem _ => rfl
  | fork _ _ => rfl

theorem h_univ_step_none_of_out (g : Tree) (m : Tree → Tree) (fr : Tree) {n : Nat}
    (htag : pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n)
    (hn : n < 15 ∨ 19 < n) :
    h_univ_step_m g m fr = Tree.leaf := by
  unfold h_univ_step_m
  cases h : is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) with
  | leaf =>
    change selT (tree_eq_m _ (natToTree 15)) _ (selT (tree_eq_m _ (natToTree 16)) _
      (selT (tree_eq_m _ (natToTree 17)) _ (selT (tree_eq_m _ (natToTree 18)) _
      (selT (tree_eq_m _ (natToTree 19)) _ Tree.leaf)))) = Tree.leaf
    rw [htag]
    rw [selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt hn (by decide) (by decide))),
        selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt hn (by decide) (by decide))),
        selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt hn (by decide) (by decide))),
        selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt hn (by decide) (by decide))),
        selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt hn (by decide) (by decide)))]
  | stem _ => rfl
  | fork _ _ => rfl

theorem h_ind_step_none_of_out (g : Tree) (m : Tree → Tree) (fr : Tree) {n : Nat}
    (htag : pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n)
    (hn : n < 20 ∨ 21 < n) :
    h_ind_step_m g m fr = Tree.leaf := by
  unfold h_ind_step_m
  cases h : is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) with
  | leaf =>
    change selT (tree_eq_m _ (natToTree 20)) _ (selT (tree_eq_m _ (natToTree 21)) _ Tree.leaf) = Tree.leaf
    rw [htag]
    rw [selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt hn (by decide) (by decide))),
        selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt hn (by decide) (by decide)))]
  | stem _ => rfl
  | fork _ _ => rfl

theorem h_w_step_none_of_lt22 (g : Tree) (m : Tree → Tree) (fr : Tree) {n : Nat}
    (htag : pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n) (hn : n < 22) :
    h_w_step_m g m fr = Tree.leaf := by
  unfold h_w_step_m
  cases h : is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) with
  | leaf =>
    change selT (tree_eq_m _ (natToTree 22)) _ (selT (tree_eq_m _ (natToTree 23)) _
      (selT (tree_eq_m _ (natToTree 24)) _ (selT (tree_eq_m _ (natToTree 25)) _
      (selT (tree_eq_m _ (natToTree 26)) _ (selT (tree_eq_m _ (natToTree 27)) _
      (selT (tree_eq_m _ (natToTree 28)) _ Tree.leaf)))))) = Tree.leaf
    rw [htag]
    rw [selT_ne (tag_ne_tree_eq (Nat.ne_of_lt (Nat.lt_of_lt_of_le hn (by decide)))),
        selT_ne (tag_ne_tree_eq (Nat.ne_of_lt (Nat.lt_of_lt_of_le hn (by decide)))),
        selT_ne (tag_ne_tree_eq (Nat.ne_of_lt (Nat.lt_of_lt_of_le hn (by decide)))),
        selT_ne (tag_ne_tree_eq (Nat.ne_of_lt (Nat.lt_of_lt_of_le hn (by decide)))),
        selT_ne (tag_ne_tree_eq (Nat.ne_of_lt (Nat.lt_of_lt_of_le hn (by decide)))),
        selT_ne (tag_ne_tree_eq (Nat.ne_of_lt (Nat.lt_of_lt_of_le hn (by decide)))),
        selT_ne (tag_ne_tree_eq (Nat.ne_of_lt (Nat.lt_of_lt_of_le hn (by decide))))]
  | stem _ => rfl
  | fork _ _ => rfl

theorem eff_engine_mono (h1 h2 : Tree)
    (c1 c2 : Tree → (Tree → Tree) → Tree)
    (m1 m2 : Tree → (Tree → Tree) → Tree → Tree)
    (hstep : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 →
      ∀ fr, m1 g1 f1 fr = Tree.leaf → m2 g2 f2 fr = Tree.leaf) :
    ∀ fl, GoLe (eff_engine_m h1 c1 m1 fl) (eff_engine_m h2 c2 m2 fl) := by
  intro fl
  induction fl with
  | leaf => intro r h; exact Tree.noConfusion h
  | stem fl1 ih =>
    intro r h
    change selT (env_pruned_m (pair_fst_m (pair_fst_m r))) Tree.leaf
      (selT (is_eff_op_m (pair_snd_m (pair_snd_m r)))
        (m1 _ _ _) (Tree.stem Tree.leaf)) = Tree.leaf at h
    change selT (env_pruned_m (pair_fst_m (pair_fst_m r))) Tree.leaf
      (selT (is_eff_op_m (pair_snd_m (pair_snd_m r)))
        (m2 _ _ _) (Tree.stem Tree.leaf)) = Tree.leaf
    rcases selT_cases h with ⟨hp, _⟩ | ⟨hp, h1'⟩
    · rw [hp]; rfl
    · rw [selT_ne hp]
      rcases selT_cases h1' with ⟨hop, hm⟩ | ⟨_, hf⟩
      · rw [hop]; exact hstep _ _ _ _ ih _ hm
      · exact Tree.noConfusion hf
  | fork _ fl1 _ ih =>
    intro r h
    change selT (env_pruned_m (pair_fst_m (pair_fst_m r))) Tree.leaf
      (selT (is_eff_op_m (pair_snd_m (pair_snd_m r)))
        (m1 _ _ _) (Tree.stem Tree.leaf)) = Tree.leaf at h
    change selT (env_pruned_m (pair_fst_m (pair_fst_m r))) Tree.leaf
      (selT (is_eff_op_m (pair_snd_m (pair_snd_m r)))
        (m2 _ _ _) (Tree.stem Tree.leaf)) = Tree.leaf
    rcases selT_cases h with ⟨hp, _⟩ | ⟨hp, h1'⟩
    · rw [hp]; rfl
    · rw [selT_ne hp]
      rcases selT_cases h1' with ⟨hop, hm⟩ | ⟨_, hf⟩
      · rw [hop]; exact hstep _ _ _ _ ih _ hm
      · exact Tree.noConfusion hf

theorem H_PURE_le_H_BASE (g1 g2 : Tree) (f1 f2 : Tree → Tree) (hle : GoLe f1 f2) (fr : Tree)
    (h : H_PURE_m g1 f1 fr = Tree.leaf) : H_BASE_m g2 f2 fr = Tree.leaf := by
  unfold H_PURE_m at h; unfold H_BASE_m H_PURE_m
  rcases selT_cases h with ⟨hs, hv⟩ | ⟨_, hf⟩
  · obtain ⟨v, hv_eq⟩ := is_stem_inv hs
    rw [hv_eq] at hv; have ev : v = Tree.leaf := hv; subst ev
    obtain ⟨n, htag, hn⟩ := h_pure_tag_le g1 f1 fr hv_eq
    rw [h_pi_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn (by decide))),
        h_univ_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn (by decide))),
        h_pure_step_mono hle fr hv_eq]
    rfl
  · exact Tree.noConfusion hf

theorem H_BASE_le_H_IND (g1 g2 : Tree) (f1 f2 : Tree → Tree) (hle : GoLe f1 f2) (fr : Tree)
    (h : H_BASE_m g1 f1 fr = Tree.leaf) : H_IND_m g2 f2 fr = Tree.leaf := by
  unfold H_BASE_m at h; unfold H_IND_m H_BASE_m H_PURE_m
  rcases selT_cases h with ⟨hs, hv⟩ | ⟨_, h1⟩
  · obtain ⟨v, hv_eq⟩ := is_stem_inv hs
    rw [hv_eq] at hv; have ev : v = Tree.leaf := hv; subst ev
    obtain ⟨n, htag, _, hn⟩ := h_pi_tag_range g1 f1 fr hv_eq
    rw [h_ind_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn (by decide))),
        h_pi_step_mono hle fr hv_eq]
    rfl
  · rcases selT_cases h1 with ⟨hs, hv⟩ | ⟨_, h2⟩
    · obtain ⟨v, hv_eq⟩ := is_stem_inv hs
      rw [hv_eq] at hv; have ev : v = Tree.leaf := hv; subst ev
      obtain ⟨n, htag, hn1, hn2⟩ := h_univ_tag_range g1 f1 fr hv_eq
      rw [h_ind_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn2 (by decide))),
          h_pi_step_none_of_out g2 f2 fr htag (Or.inr (Nat.lt_of_lt_of_le (by decide) hn1)),
          h_univ_step_mono hle fr hv_eq]
      rfl
    · unfold H_PURE_m at h2
      rcases selT_cases h2 with ⟨hs, hv⟩ | ⟨_, hf⟩
      · obtain ⟨v, hv_eq⟩ := is_stem_inv hs
        rw [hv_eq] at hv; have ev : v = Tree.leaf := hv; subst ev
        obtain ⟨n, htag, hn⟩ := h_pure_tag_le g1 f1 fr hv_eq
        rw [h_ind_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn (by decide))),
            h_pi_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn (by decide))),
            h_univ_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn (by decide))),
            h_pure_step_mono hle fr hv_eq]
        rfl
      · exact Tree.noConfusion hf

theorem H_IND_le_H_FULL (g1 g2 : Tree) (f1 f2 : Tree → Tree) (hle : GoLe f1 f2) (fr : Tree)
    (h : H_IND_m g1 f1 fr = Tree.leaf) : H_FULL_m g2 f2 fr = Tree.leaf := by
  unfold H_IND_m at h; unfold H_FULL_m H_IND_m H_BASE_m H_PURE_m
  rcases selT_cases h with ⟨hs, hv⟩ | ⟨_, h0⟩
  · obtain ⟨v, hv_eq⟩ := is_stem_inv hs
    rw [hv_eq] at hv; have ev : v = Tree.leaf := hv; subst ev
    obtain ⟨n, htag, _, hn⟩ := h_ind_tag_range g1 f1 fr hv_eq
    rw [h_w_step_none_of_lt22 g2 f2 fr htag (Nat.lt_of_le_of_lt hn (by decide)),
        h_ind_step_mono hle fr hv_eq]
    rfl
  · unfold H_BASE_m at h0
    rcases selT_cases h0 with ⟨hs, hv⟩ | ⟨_, h1⟩
    · obtain ⟨v, hv_eq⟩ := is_stem_inv hs
      rw [hv_eq] at hv; have ev : v = Tree.leaf := hv; subst ev
      obtain ⟨n, htag, _, hn⟩ := h_pi_tag_range g1 f1 fr hv_eq
      rw [h_w_step_none_of_lt22 g2 f2 fr htag (Nat.lt_of_le_of_lt hn (by decide)),
          h_ind_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn (by decide))),
          h_pi_step_mono hle fr hv_eq]
      rfl
    · rcases selT_cases h1 with ⟨hs, hv⟩ | ⟨_, h2⟩
      · obtain ⟨v, hv_eq⟩ := is_stem_inv hs
        rw [hv_eq] at hv; have ev : v = Tree.leaf := hv; subst ev
        obtain ⟨n, htag, hn1, hn2⟩ := h_univ_tag_range g1 f1 fr hv_eq
        rw [h_w_step_none_of_lt22 g2 f2 fr htag (Nat.lt_of_le_of_lt hn2 (by decide)),
            h_ind_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn2 (by decide))),
            h_pi_step_none_of_out g2 f2 fr htag (Or.inr (Nat.lt_of_lt_of_le (by decide) hn1)),
            h_univ_step_mono hle fr hv_eq]
        rfl
      · unfold H_PURE_m at h2
        rcases selT_cases h2 with ⟨hs, hv⟩ | ⟨_, hf⟩
        · obtain ⟨v, hv_eq⟩ := is_stem_inv hs
          rw [hv_eq] at hv; have ev : v = Tree.leaf := hv; subst ev
          obtain ⟨n, htag, hn⟩ := h_pure_tag_le g1 f1 fr hv_eq
          rw [h_w_step_none_of_lt22 g2 f2 fr htag (Nat.lt_of_le_of_lt hn (by decide)),
              h_ind_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn (by decide))),
              h_pi_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn (by decide))),
              h_univ_step_none_of_out g2 f2 fr htag (Or.inl (Nat.lt_of_le_of_lt hn (by decide))),
              h_pure_step_mono hle fr hv_eq]
          rfl
        · exact Tree.noConfusion hf

end DispCore

