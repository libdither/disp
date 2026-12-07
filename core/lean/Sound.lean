/-
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Modular Handler Soundness (Lean 4)
  ============================================================================================
  Each of the 5 effect handlers (`Ops.pure_step`, `Ops.univ_step`, `Ops.pi_step`,
  `Ops.ind_step`, `Ops.w_step`) is proved sound INDEPENDENTLY (`SoundHandler`),
  composed via `chain_h_sound` (4 lines), and lifted through `eff_engine_sound`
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
set_option linter.unusedSimpArgs false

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

private theorem selT_or_right (c : Tree) {b : Tree} (hb : b = Tree.leaf) :
    selT c Tree.leaf b = Tree.leaf := by
  subst hb; cases c <;> rfl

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

/-- Soundness contract for any handler step or composed handler (`go -> goM -> frame -> Bool`). -/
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
    (hs : SoundHandler stepM) (hn : SoundHandler nextM) :
    SoundHandler (fun go goM fr => selT (stepM go goM fr) Tree.leaf (nextM go goM fr)) := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  rcases selT_cases h with ⟨h1, _⟩ | ⟨_, h2⟩
  · exact hs N0 N go goM fl1 ρ env goal op k hlt hgo h1
  · exact hn N0 N go goM fl1 ρ env goal op k hlt hgo h2

theorem sim_done_inv {ρ : List Tree} {v : Tree} {M : Machine}
    (h : Sim ρ (Tree.fork Tree.leaf v) M) :
    ∃ t, Reaches M t ∧ Den ρ v t := by
  obtain ⟨M', hd, hr⟩ := h
  cases hd with
  | done hD => exact ⟨_, hr _ (reaches_done _), hD⟩

theorem done_goal_sim {ρ : List Tree} {goal p : Tree} {M_T M_v : Machine}
    (hST : Sim ρ (pair_fst_m goal) M_T) (hSv : Sim ρ (pair_snd_m goal) M_v)
    (h : done_goal_m goal = Tree.stem p) :
    ∃ tv vv T t, p = Tree.fork tv vv ∧ Reaches M_T T ∧ Den ρ tv T ∧ Reaches M_v t ∧ Den ρ vv t := by
  obtain ⟨tv, vv, ep, eg1, eg2⟩ := done_goal_inv h
  rw [eg1] at hST; rw [eg2] at hSv
  obtain ⟨T, hRT, hDT⟩ := sim_done_inv hST
  obtain ⟨t, hRt, hDt⟩ := sim_done_inv hSv
  exact ⟨tv, vv, T, t, ep, hRT, hDT, hRt, hDt⟩

-- ================================================================
-- 2. Shared Handler Helpers (`Ops.call_k`, `hyp_branch`, `univ_fam`, `univ_of`, `fn_call`)
-- ================================================================

theorem Ops_call_k_sound {N0 : Nat} {go : Tree} {goM : Tree → Tree} {fl env goal k arg : Tree} {ρ : List Tree}
    (hgo : GoOk N0 goM)
    (h : Ops_call_k_m go goM fl (Tree.fork env (lenT ρ)) goal k arg = Tree.leaf) :
    GoalOk N0 ρ env goal := by
  unfold Ops_call_k_m at h
  rcases selT_cases h with ⟨_, hreq⟩ | ⟨_, hf⟩
  · exact hgo ρ env goal _ hreq
  · exact Tree.noConfusion hf

theorem Ops_hyp_branch_sound {N0 : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env_c env0 goal k br_arg steps m0 : Tree} {ρ : List Tree}
    (hgo : GoOk N0 goM) (hE : EnvSat ρ N0 env0) (hI : InvSim ρ m0)
    (h : Ops_hyp_branch_m go goM fl (Tree.fork env_c (lenT ρ)) goal k br_arg env0 steps m0 = Tree.leaf) :
    GoalOk N0 ρ env0 goal := by
  unfold Ops_hyp_branch_m at h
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
      · exact Ops_call_k_sound hgo hck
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
        exact Ops_call_k_sound hgo h2 M_T M_v hE1 hST hSv
      · exact Ops_call_k_sound hgo hck
  · exact Ops_call_k_sound hgo hck

theorem Ops_univ_fam_sound {N0 : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env A fam k_cont TA TF : Tree} {ρ : List Tree} {k : Nat}
    (hgo : GoOk N0 goM) (hE : EnvSat ρ N0 env) (hA : Den ρ A TA) (hF : Den ρ fam TF)
    (h : Ops_univ_fam_m go goM fl (Tree.fork env (lenT ρ)) (natToTree k) A fam k_cont = Tree.leaf) :
    ∃ PA, TySem k TA PA ∧
      (∀ a, PA a → ∃ B, EvalsTo TF a B) ∧
      (∀ a B, PA a → EvalsTo TF a B → ∃ Q, TySem k B Q) := by
  unfold Ops_univ_fam_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hgoA, hrest⟩ | ⟨_, hf⟩
  · have hGA := Ops_call_k_sound hgo hgoA (Machine.done (tUniv k)) (Machine.done TA)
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
      · have hE1 : EnvSat (ρ ++ [a]) N0 (Ty_assume_m env A (lenT ρ)) :=
          Ty_assume_sound (envSat_ext (ext_app ρ [a]) hE) (symAt_len ρ a [])
            (den_ext (ext_app ρ [a]) hA) ((bridge (N0 + 1) hPA a).2 ha)
        rw [← lenT_snoc ρ a] at hgoB
        have hGB := Ops_call_k_sound hgo hgoB (Machine.done (tUniv k)) (Machine.run TF a [])
          hE1 (sim_den (DenMach.done (Den.conc _)))
          (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hF) (Den.sym (symAt_len ρ a [])) DenStack.nil))
        obtain ⟨_, B, _, hB, _⟩ := hGB
        exact ⟨B, hB⟩
    · intro a B ha hFB
      rcases selT_cases hrest with ⟨hk, hgoB⟩ | ⟨_, hgoB⟩
      · obtain ⟨TB, rfl, hTB⟩ := v_k_shaped_sound hk hF
        have eB : B = TB := evalsTo_det hFB (evals_K TB a); subst eB
        have hGB := Ops_call_k_sound hgo hgoB (Machine.done (tUniv k)) (Machine.done B)
          hE (sim_den (DenMach.done (Den.conc _))) (sim_den (DenMach.done hTB))
        obtain ⟨Tu, TB', hTu, hTB', hloB⟩ := hGB
        have e1 : Tu = tUniv k := mAdvance_det hTu (reaches_done _); subst e1
        have e2 : TB' = B := mAdvance_det hTB' (reaches_done _); subst e2
        exact BLo_univ_inv hloB
      · have hE1 : EnvSat (ρ ++ [a]) N0 (Ty_assume_m env A (lenT ρ)) :=
          Ty_assume_sound (envSat_ext (ext_app ρ [a]) hE) (symAt_len ρ a [])
            (den_ext (ext_app ρ [a]) hA) ((bridge (N0 + 1) hPA a).2 ha)
        rw [← lenT_snoc ρ a] at hgoB
        have hGB := Ops_call_k_sound hgo hgoB (Machine.done (tUniv k)) (Machine.run TF a [])
          hE1 (sim_den (DenMach.done (Den.conc _)))
          (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hF) (Den.sym (symAt_len ρ a [])) DenStack.nil))
        obtain ⟨Tu, B', hTu, hB', hloB⟩ := hGB
        have e1 : Tu = tUniv k := mAdvance_det hTu (reaches_done _); subst e1
        have e2 : B' = B := evalsTo_det hB' hFB; subst e2
        exact BLo_univ_inv hloB
  · exact Tree.noConfusion hf

theorem Ops_univ_of_sound {N0 : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env k_cont hd tv vv T t : Tree} {ρ : List Tree}
    (hgo : GoOk N0 goM) (hE : EnvSat ρ N0 env) (hDT : Den ρ tv T) (hDt : Den ρ vv t)
    (h : Ops_univ_of_m go goM fl (Tree.fork env (lenT ρ)) k_cont hd tv vv = Tree.leaf) :
    ∃ k0 TA TF PA, T = tUniv k0 ∧
      t = Tree.fork (Tree.stem hd) (Tree.fork Tree.leaf (Tree.fork TA TF)) ∧
      TySem k0 TA PA ∧
      (∀ a, PA a → ∃ B, EvalsTo TF a B) ∧
      (∀ a B, PA a → EvalsTo TF a B → ∃ Q, TySem k0 B Q) := by
  unfold Ops_univ_of_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hu, h1⟩ | ⟨_, hf⟩
  · obtain ⟨lvl, hlvl⟩ := is_stem_inv hu
    obtain ⟨k0, rfl, eT⟩ := Ty_univ_level_sound hE hlvl hDT
    rcases selT_cases h1 with ⟨hp, hfam⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp_eq⟩ := is_stem_inv hp
      obtain ⟨va, vf, TA, TF, ep, et, hA, hF⟩ := Ty_wait_pair_sound hE hp_eq hDt
      rw [hlvl, hp_eq, ep] at hfam; simp only [pair_fst_m, pair_snd_m, triT] at hfam
      obtain ⟨PA, hPA, htot, hB⟩ := Ops_univ_fam_sound hgo hE hA hF hfam
      exact ⟨k0, TA, TF, PA, eT, et, hPA, htot, hB⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem Ops_fn_call_sound {N0 N : Nat} {go : Tree} {goM : Tree → Tree}
    {fl env goal f A fam x steps pf_x k tf TA TF : Tree} {ρ : List Tree}
    (hlt : N0 < N) (hgo : GoOk N0 goM) (hE : EnvSat ρ N env)
    (hf : Den ρ f tf) (hA : Den ρ A TA) (hF : Den ρ fam TF)
    (hcall : ∀ tx, Den ρ x tx → BLo N TA tx → ∀ B, EvalsTo TF tx B → ∃ y, EvalsTo tf tx y ∧ BUp N B y)
    (h : Ops_fn_call_m go goM fl (Tree.fork env (lenT ρ)) goal f A fam x steps pf_x k = Tree.leaf) :
    GoalOk N ρ env goal := by
  unfold Ops_fn_call_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨hwf, h1⟩ | ⟨_, hf0⟩
  · obtain ⟨tx, hx⟩ := v_wf_den (natToTree 16) hwf
    rcases selT_cases h1 with ⟨hgoX, hrest⟩ | ⟨_, hf1⟩
    · have hE0 := envSat_le (Nat.le_of_lt hlt) hE
      have hGX := hgo ρ env _ pf_x hgoX (Machine.done TA) (Machine.done tx)
        hE0 (sim_den (DenMach.done hA)) (sim_den (DenMach.done hx))
      obtain ⟨TA', tx', hTA', htx', hloX⟩ := hGX
      have e1 : TA' = TA := mAdvance_det hTA' (reaches_done _); subst TA'
      have e2 : tx' = tx := mAdvance_det htx' (reaches_done _); subst tx'
      rcases selT_cases hrest with ⟨hstem, hck⟩ | ⟨_, hf2⟩
      · obtain ⟨rv, hrv⟩ := is_stem_inv hstem
        obtain ⟨B, hFB, hB⟩ := eval_mach_sim hE0 (sim_den (DenMach.run hF hx DenStack.nil)) hrv
        obtain ⟨y, hfy, hBy⟩ := hcall tx hx (BLo_le hlt TA tx hloX) B hFB
        have hE1 : EnvSat (ρ ++ [y]) N0 (Ty_assume_m env rv (lenT ρ)) :=
          Ty_assume_sound (envSat_ext (ext_app ρ [y]) hE0) (symAt_len ρ y [])
            (den_ext (ext_app ρ [y]) hB) (BUp_le hlt B y hBy)
        have hE2 : EnvSat (ρ ++ [y]) N0
            (Tree.fork (Tree.fork (natToTree 9) (Tree.fork (Tree.fork f x) (lenT ρ)))
              (Ty_assume_m env rv (lenT ρ))) :=
          EnvSat.cons (LayerSat.memo (den_ext (ext_app ρ [y]) hf) (den_ext (ext_app ρ [y]) hx)
            (symAt_len ρ y []) hfy) hE1
        rw [hrv] at hck; simp only [pair_fst_m, triT] at hck
        rw [← lenT_snoc ρ y] at hck
        intro M_T M_v _ hST hSv
        obtain ⟨T, t, hT, ht, hlo⟩ :=
          Ops_call_k_sound hgo hck M_T M_v hE2 (sim_ext (ext_app ρ [y]) hST) (sim_ext (ext_app ρ [y]) hSv)
        exact ⟨T, t, hT, ht, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
      · exact Tree.noConfusion hf2
    · exact Tree.noConfusion hf1
  · exact Tree.noConfusion hf0

-- ================================================================
-- 3. Handler 1: `Ops.pure_step`
-- ================================================================

theorem Ops_pure_step_sound : SoundHandler Ops_pure_step_m := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  unfold Ops_pure_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · -- ProofOp.Check (0)
    rcases selT_cases h0 with ⟨_, hchk⟩ | ⟨_, h1⟩
    · intro M_T M_v hE hST hSv
      rcases selT_cases hchk with ⟨hdg, hbody⟩ | ⟨_, hf⟩
      · obtain ⟨p, hp⟩ := is_stem_inv hdg
        obtain ⟨tv, vv, T, t, ep, hRT, hDT, hRt, hDt⟩ := done_goal_sim hST hSv hp
        rw [hp, ep] at hbody; simp only [pair_fst_m, pair_snd_m, triT] at hbody
        -- Eq_h
        rcases selT_cases hbody with ⟨heq_p, hEq⟩ | ⟨_, hnotEq⟩
        · obtain ⟨ab, hab⟩ := is_stem_inv heq_p
          obtain ⟨va, vb, ta, tb, eab, eT, ha, hb⟩ := Ty_wait_pair_sound hE hab hDT
          rw [hab, eab] at hEq; simp only [pair_fst_m, pair_snd_m, triT] at hEq
          rcases selT_cases hEq with ⟨hlf, hceq⟩ | ⟨_, hf⟩
          · have et := v_is_leaf_sound hlf hDt; subst et
            have eab' := (check_eq_sound hE fl1 ha hb).1 (tree_eq_inv _ _ hceq); subst eab'
            rw [eT] at hRT
            exact ⟨tEq ta ta, Tree.leaf, hRT, hRt, BLo_of_LoK (by rw [tyKind_eq]; exact ⟨rfl, rfl⟩)⟩
          · exact Tree.noConfusion hf
        -- Sigma_h
        rcases selT_cases hnotEq with ⟨hsig_p, hSig⟩ | ⟨_, hnotSig⟩
        · obtain ⟨af, haf⟩ := is_stem_inv hsig_p
          obtain ⟨va, vf, TA, TF, eaf, eT, hA, hF⟩ := Ty_wait_pair_sound hE haf hDT
          rw [haf, eaf] at hSig; simp only [pair_fst_m, pair_snd_m, triT] at hSig
          rcases selT_cases hSig with ⟨hvf, hrest⟩ | ⟨_, hf⟩
          · obtain ⟨v1, v2, et, hv1, hv2⟩ := v_is_fork_sound hvf hDt
            rcases selT_cases hrest with ⟨hgo1, hgo2⟩ | ⟨_, hf⟩
            · have hE0 := envSat_le (Nat.le_of_lt hlt) hE
              have hG1 := Ops_call_k_sound hgo hgo1 (Machine.done TA) (Machine.done v1)
                hE0 (sim_den (DenMach.done hA)) (sim_den (DenMach.done hv1))
              obtain ⟨TA', v1', hTA', hv1', hlo1⟩ := hG1
              have e1 : TA' = TA := mAdvance_det hTA' (reaches_done _); subst TA'
              have e2 : v1' = v1 := mAdvance_det hv1' (reaches_done _); subst v1'
              have hG2 := Ops_call_k_sound hgo hgo2 (Machine.run TF v1 []) (Machine.done v2)
                hE0 (sim_den (DenMach.run hF hv1 DenStack.nil)) (sim_den (DenMach.done hv2))
              obtain ⟨B, v2', hB, hv2', hlo2⟩ := hG2
              have e3 : v2' = v2 := mAdvance_det hv2' (reaches_done _); subst v2'
              rw [eT] at hRT; rw [et] at hRt
              refine ⟨tSigma TA TF, Tree.fork v1 v2, hRT, hRt, ?_⟩
              exact BLo_le (Nat.add_le_add_right hlt 1) _ _
                (BLo_of_LoK (by rw [tyKind_sigma]; exact ⟨v1, v2, rfl, hlo1, B, hB, hlo2⟩))
            · exact Tree.noConfusion hf
          · exact Tree.noConfusion hf
        -- Raw predicate (`Ty.is_pred`)
        rcases selT_cases hnotSig with ⟨hpred_b, hP⟩ | ⟨_, hf⟩
        · have hp_shape : IsPredShape T := Ty_is_pred_sound (fl := natToTree 8) hpred_b hDT
          have hok : EvalsTo T t tTrue → BLo (N + 1) T t := fun hev =>
            BLo_of_LoK (by rw [tyKind_pred hp_shape]; exact hev)
          refine ⟨T, t, hRT, hRt, hok ?_⟩
          rcases selT_cases hP with ⟨hk, _⟩ | ⟨_, hP1⟩
          · obtain ⟨hks, hr⟩ := and_inv hk
            obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hks hDT
            have e := tree_eq_inv _ _ hr; rw [e] at hw
            have e2 := den_conc_inv hw; subst e2
            exact K_eval_true t
          · rcases selT_cases hP1 with ⟨hhy, _⟩ | ⟨_, hP2⟩
            · obtain ⟨hsym, hhp⟩ := and_inv hhy
              obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
              obtain ⟨l, hlay, ht, hk1, hk2⟩ := has_pair_sat hE hhp
              obtain ⟨u0, P0, t0, tP0, rfl, hu0, hP0, hev⟩ := layer_inv3 hlay ht
              have e1 : u0 = u := hk1; have e2 : P0 = tv := hk2; subst e1; subst e2
              have et := Option.some.inj (hu0.symm.trans (den_sym_inv hDt)); subst et
              rw [den_det hDT hP0]; exact hev
            · rcases selT_cases hP2 with ⟨hstem, hrv_eq⟩ | ⟨_, hf⟩
              · obtain ⟨rv, hrv⟩ := is_stem_inv hstem
                obtain ⟨r, hRr, hDr⟩ := eval_mach_sim hE (sim_den (DenMach.run hDT hDt DenStack.nil)) hrv
                rw [hrv] at hrv_eq; simp only [pair_fst_m, triT] at hrv_eq
                have e := tree_eq_inv _ _ hrv_eq; rw [e] at hDr
                have e2 := den_conc_inv hDr; rw [e2] at hRr
                exact hRr
              · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.Unpack (2)
    rcases selT_cases h1 with ⟨_, hunp⟩ | ⟨_, h2⟩
    · intro M_T M_v hE hST hSv
      -- Sigma unpack
      rcases selT_cases hunp with ⟨hhit, hbody⟩ | ⟨_, hunp2⟩
      · obtain ⟨p, hp⟩ := is_stem_inv hhit
        obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
        obtain ⟨u0, A, fam, tu, TA, TF, rfl, hu0, hA, hF, v1, v2, rfl, hv1, hv2⟩ := layer_inv4 hlay ht
        have eu : u0 = pair_fst_m (pair_snd_m op) := hk; subst eu
        have ep : Tree.fork A fam = p := hpp; subst ep
        rw [hp] at hbody; simp only [pair_fst_m, pair_snd_m, triT] at hbody
        have hex := ext_app ρ [v1, v2]
        have hE0 := envSat_le (Nat.le_of_lt hlt) hE
        have hE1 : EnvSat (ρ ++ [v1, v2]) N0 (Ty_assume_m env A (lenT ρ)) :=
          Ty_assume_sound (envSat_ext hex hE0) (symAt_len ρ v1 [v2]) (den_ext hex hA) (BUp_le hlt TA v1 hv1)
        have hE2 : EnvSat (ρ ++ [v1, v2]) N0
            (selT (is_stem_m (eval_mach_m fl1 (Ty_assume_m env A (lenT ρ)) (pair_snd_m (pair_snd_m op))
                (Tree.fork N1 (Tree.fork fam (Tree.fork (Tree.fork N2 (lenT ρ)) Tree.leaf)))))
              (Ty_assume_m (Ty_assume_m env A (lenT ρ))
                (pair_fst_m (eval_mach_m fl1 (Ty_assume_m env A (lenT ρ)) (pair_snd_m (pair_snd_m op))
                  (Tree.fork N1 (Tree.fork fam (Tree.fork (Tree.fork N2 (lenT ρ)) Tree.leaf)))))
                (Tree.fork Tree.leaf (lenT ρ)))
              (Tree.fork (Tree.fork (natToTree 15) (Tree.fork (Tree.fork Tree.leaf (lenT ρ)) (Tree.fork fam (Tree.fork N2 (lenT ρ)))))
                (Ty_assume_m env A (lenT ρ)))) := by
          refine selT_ind (P := EnvSat (ρ ++ [v1, v2]) N0) (fun hs => ?_) (fun _ => ?_)
          · obtain ⟨bv, hbv⟩ := is_stem_inv hs
            obtain ⟨B, hFB, hB⟩ := eval_mach_sim hE1
              (sim_den (DenMach.run (den_ext hex hF) (Den.sym (symAt_len ρ v1 [v2])) DenStack.nil)) hbv
            rw [hbv]
            exact Ty_assume_sound hE1 (symAt_len1 ρ v1 v2 []) hB (BUp_le hlt B v2 (hv2 B hFB))
          · exact EnvSat.cons (LayerSat.sigsnd (symAt_len1 ρ v1 v2 []) (den_ext hex hF)
              (Den.sym (symAt_len ρ v1 [v2])) (fun B hFB => BUp_le (Nat.le_of_lt hlt) B v2 (hv2 B hFB))) hE1
        have hE3 := EnvSat.cons (LayerSat.subst (symAt_ext hex hu0)
          (den_v_fork (Den.sym (symAt_len ρ v1 [v2])) (Den.sym (symAt_len1 ρ v1 v2 [])))) hE2
        rw [← lenT_snoc2 ρ v1 v2] at hbody
        obtain ⟨T, t, hRT, hRt, hlo⟩ :=
          Ops_call_k_sound hgo hbody M_T M_v hE3 (sim_ext hex hST) (sim_ext hex hSv)
        exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
      -- SigSnd unpack
      · rcases selT_cases hunp2 with ⟨hhit, hbody⟩ | ⟨_, hf⟩
        · obtain ⟨p, hp⟩ := is_stem_inv hhit
          obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
          obtain ⟨u0, fam, arg, t2, TF, ta, rfl, hu2, hfam, harg, hv2⟩ := layer_inv15 hlay ht
          have eu : u0 = pair_fst_m (pair_snd_m op) := hk; subst eu
          have ep : Tree.fork fam arg = p := hpp; subst ep
          rw [hp] at hbody; simp only [pair_fst_m, pair_snd_m, triT] at hbody
          rcases selT_cases hbody with ⟨hbs, hck⟩ | ⟨_, hf⟩
          · obtain ⟨bv, hbv⟩ := is_stem_inv hbs
            obtain ⟨B, hFB, hB⟩ := eval_mach_sim hE (sim_den (DenMach.run hfam harg DenStack.nil)) hbv
            rw [hbv] at hck
            have hE0 := envSat_le (Nat.le_of_lt hlt) hE
            have hE1 := Ty_assume_sound hE0 hu2 hB (BUp_le hlt B t2 (hv2 B hFB))
            obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_call_k_sound hgo hck M_T M_v hE1 hST hSv
            exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
    -- ProofOp.StepHyp (3)
    rcases selT_cases h2 with ⟨_, hsh⟩ | ⟨_, h3⟩
    · intro M_T M_v hE hST hSv
      rcases selT_cases hsh with ⟨hhp, hbody⟩ | ⟨_, hf⟩
      · have hE0 := envSat_le (Nat.le_of_lt hlt) hE
        obtain ⟨l, hlay, ht, hk1, hk2⟩ := has_pair_sat hE0 hhp
        obtain ⟨u0, P0, t0, tP0, rfl, hu0, hP0, hev⟩ := layer_inv3 hlay ht
        have e1 : u0 = pair_fst_m (pair_snd_m op) := hk1
        have e2 : P0 = pair_fst_m (pair_snd_m (pair_snd_m op)) := hk2
        rw [e1] at hu0; rw [e2] at hP0
        have hI0 := m_step_core_inv (resolve_sound hE0 (natToTree 16) hP0)
          (resolve_sound hE0 (natToTree 16) (Den.sym hu0)) DenStack.nil hev
        have hI1 := m_steps_env_inv (fl := fl1) hE0 (pair_snd_m (pair_snd_m (pair_snd_m op))) hI0
        unfold m_steps_hyp_m at hbody
        simp only [pair_fst_m, pair_snd_m, triT] at hI1
        generalize m_steps_env_m fl1 env Tree.leaf _ _ = m at hI1 hbody
        rcases selT_cases hbody with ⟨hfk, h1a⟩ | ⟨_, hf⟩
        · obtain ⟨t0', d0, rfl⟩ := is_fork_inv hfk
          simp only [pair_fst_m, pair_snd_m, triT] at h1a
          rcases selT_cases h1a with ⟨hd, hr⟩ | ⟨_, h2a⟩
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
          · rcases selT_cases h2a with ⟨hst, h3a⟩ | ⟨_, hf⟩
            · have et0 : t0' = N2 := tree_eq_inv _ _ hst; subst et0
              rcases hI1 with hhalt | ⟨M', hdm, hreach⟩
              · unfold t_m_halt at hhalt
                injection hhalt with _ hd0
                rw [hd0] at h3a
                rcases selT_cases h3a with ⟨hnil, _⟩ | ⟨_, h4a⟩
                · exact Tree.noConfusion hnil
                · rcases selT_cases h4a with ⟨_, h5a⟩ | ⟨_, hf⟩
                  · rcases selT_cases h5a with ⟨hres, _⟩ | ⟨_, hf⟩
                    · exact Tree.noConfusion (and_inv hres).2
                    · exact Tree.noConfusion hf
                  · exact Tree.noConfusion hf
              · cases hdm with
                | @stuck q w st tq tw fs hq hw hst0 =>
                  simp only [pair_fst_m, pair_snd_m, triT] at h3a
                  rcases selT_cases h3a with ⟨hnil, hck⟩ | ⟨_, h4a⟩
                  · have es := is_leaf_inv hnil; rw [es] at hst0; cases hst0
                    have hE1 := learn_stuck_sound hE0 hq hw hreach
                    obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_call_k_sound hgo hck M_T M_v hE1 hST hSv
                    exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                  · rcases selT_cases h4a with ⟨hfk_st, h5a⟩ | ⟨_, hf⟩
                    · rcases selT_cases h5a with ⟨hfres, h6a⟩ | ⟨_, hf⟩
                      · rcases selT_cases h6a with ⟨hcs, hbr⟩ | ⟨_, hf⟩
                        · obtain ⟨hbr1, hbr2⟩ := and_inv hbr
                          cases hst0 with
                          | nil => exact Tree.noConfusion hfk_st
                          | to _ _ => exact Tree.noConfusion (and_inv hfres).2
                          | s _ _ _ => exact Tree.noConfusion (and_inv hfres).2
                          | res hfn hst' =>
                            simp only [pair_fst_m, pair_snd_m, triT] at hcs hbr1 hbr2
                            rcases selT_cases hcs with ⟨heqc, _⟩ | ⟨hne_c, hisel⟩
                            · rw [heqc] at hbr1 hbr2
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
                                obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_hyp_branch_sound hgo hE1 hIbr hbr1 M_T M_v hE1 hST hSv
                                exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                              | stem _ =>
                                have ey := evalsTo_det hy (cond_eval_false (fun e => Tree.noConfusion e)); subst ey
                                have hIbr := inv_deliver hst' (Den.conc t_cond_f) hd2
                                obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv
                                exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                              | fork _ _ =>
                                have ey := evalsTo_det hy (cond_eval_false (fun e => Tree.noConfusion e)); subst ey
                                have hIbr := inv_deliver hst' (Den.conc t_cond_f) hd2
                                obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv
                                exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                            · rw [selT_ne hne_c] at hbr1 hbr2
                              obtain ⟨tth, tel, hdth, hdel, hevT, hevF⟩ := is_sel_fn_sound hisel hfn
                              obtain ⟨r, hr, hd'⟩ := reaches_evals_inv hreach
                              rw [mDeliver_res] at hd'
                              obtain ⟨y, hy, hd2⟩ := reaches_evals_inv hd'
                              cases r with
                              | leaf =>
                                have ey := evalsTo_det hy hevT; subst ey
                                have hE1 := learn_stuck_sound hE0 hq hw hr
                                have hIbr := inv_deliver hst' hdth hd2
                                obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_hyp_branch_sound hgo hE1 hIbr hbr1 M_T M_v hE1 hST hSv
                                exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                              | stem _ =>
                                have ey := evalsTo_det hy (hevF _ (fun e => Tree.noConfusion e)); subst ey
                                have hIbr := inv_deliver hst' hdel hd2
                                obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv
                                exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                              | fork _ _ =>
                                have ey := evalsTo_det hy (hevF _ (fun e => Tree.noConfusion e)); subst ey
                                have hIbr := inv_deliver hst' hdel hd2
                                obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv
                                exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                        · exact Tree.noConfusion hf
                      · exact Tree.noConfusion hf
                    · exact Tree.noConfusion hf
            · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.Split (4)
    rcases selT_cases h3 with ⟨_, hsp⟩ | ⟨_, h4⟩
    · intro M_T M_v hE hST hSv
      rcases selT_cases hsp with ⟨hnat, hsp1⟩ | ⟨_, hf⟩
      · rcases selT_cases hsp1 with ⟨hlt_u, hsp2⟩ | ⟨_, hf⟩
        · rcases selT_cases hsp2 with ⟨_, hsp3⟩ | ⟨_, hf⟩
          · obtain ⟨tu, hsu⟩ := symAt_nat_lt ρ hnat hlt_u
            obtain ⟨hc0, h2a⟩ := and_inv hsp3
            obtain ⟨hc1, hc2⟩ := and_inv h2a
            have hE0 := envSat_le (Nat.le_of_lt hlt) hE
            cases tu with
            | leaf =>
              have hE1 : EnvSat ρ N0 (Tree.fork (Tree.fork N1 (Tree.fork (pair_snd_m op) (Tree.stem Tree.leaf))) env) :=
                EnvSat.cons (LayerSat.subst hsu (Den.conc Tree.leaf)) hE0
              obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_call_k_sound hgo hc0 M_T M_v hE1 hST hSv
              exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
            | stem c =>
              have hex := ext_app ρ [c]
              have hE1 : EnvSat (ρ ++ [c]) N0
                  (Tree.fork (Tree.fork N1 (Tree.fork (pair_snd_m op) (v_stem_m (Tree.fork N2 (lenT ρ))))) env) :=
                EnvSat.cons (LayerSat.subst (symAt_ext hex hsu) (den_v_stem (Den.sym (symAt_len ρ c []))))
                  (envSat_ext hex hE0)
              rw [← lenT_snoc ρ c] at hc1
              obtain ⟨T, t, hRT, hRt, hlo⟩ :=
                Ops_call_k_sound hgo hc1 M_T M_v hE1 (sim_ext hex hST) (sim_ext hex hSv)
              exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
            | fork a b =>
              have hex := ext_app ρ [a, b]
              have hE1 : EnvSat (ρ ++ [a, b]) N0
                  (Tree.fork (Tree.fork N1 (Tree.fork (pair_snd_m op) (v_fork_m (Tree.fork N2 (lenT ρ))
                    (Tree.fork N2 (Tree.fork Tree.leaf (lenT ρ)))))) env) :=
                EnvSat.cons (LayerSat.subst (symAt_ext hex hsu)
                  (den_v_fork (Den.sym (symAt_len ρ a [b])) (Den.sym (symAt_len1 ρ a b []))))
                  (envSat_ext hex hE0)
              rw [← lenT_snoc2 ρ a b] at hc2
              obtain ⟨T, t, hRT, hRt, hlo⟩ :=
                Ops_call_k_sound hgo hc2 M_T M_v hE1 (sim_ext hex hST) (sim_ext hex hSv)
              exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.SplitEq (5)
    rcases selT_cases h4 with ⟨_, hse⟩ | ⟨_, h5⟩
    · intro M_T M_v hE hST hSv
      rcases selT_cases hse with ⟨_, hse1⟩ | ⟨_, hf⟩
      · rcases selT_cases hse1 with ⟨_, hse2⟩ | ⟨_, hf⟩
        · rcases selT_cases hse2 with ⟨hwfa, hse3⟩ | ⟨_, hf⟩
          · rcases selT_cases hse3 with ⟨hwfb, hse4⟩ | ⟨_, hf⟩
            · obtain ⟨ta, hda⟩ := v_wf_den (natToTree 16) hwfa
              obtain ⟨tb, hdb⟩ := v_wf_den (natToTree 16) hwfb
              obtain ⟨hct, hcf⟩ := and_inv hse4
              have hE0 := envSat_le (Nat.le_of_lt hlt) hE
              cases hteq : tree_eq_m ta tb with
              | leaf =>
                have heq : ta = tb := tree_eq_inv ta tb hteq; subst heq
                have hE1 := assume_eq_pair_sound hE0 hda hdb
                obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_call_k_sound hgo hct M_T M_v hE1 hST hSv
                exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
              | stem _ =>
                have hne : ta ≠ tb := fun e => by subst e; rw [tree_eq_refl] at hteq; exact Tree.noConfusion hteq
                have hE1 := EnvSat.cons (LayerSat.neq hda hdb hne) hE0
                obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_call_k_sound hgo hcf M_T M_v hE1 hST hSv
                exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
              | fork _ _ =>
                have hne : ta ≠ tb := fun e => by subst e; rw [tree_eq_refl] at hteq; exact Tree.noConfusion hteq
                have hE1 := EnvSat.cons (LayerSat.neq hda hdb hne) hE0
                obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_call_k_sound hgo hcf M_T M_v hE1 hST hSv
                exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
            · exact Tree.noConfusion hf
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.Cut (6)
    rcases selT_cases h5 with ⟨_, hcut⟩ | ⟨_, h6⟩
    · intro M_T M_v hE hST hSv
      rcases selT_cases hcut with ⟨hgoC, hck⟩ | ⟨_, hf⟩
      · let T_cut := pair_fst_m (pair_snd_m op)
        let v_cut := pair_fst_m (pair_snd_m (pair_snd_m op))
        let pf_cut := pair_snd_m (pair_snd_m (pair_snd_m op))
        have hG := hgo [] Tree.leaf _ pf_cut hgoC (Machine.done T_cut) (Machine.done v_cut)
          EnvSat.nil (sim_den (DenMach.done (Den.conc T_cut))) (sim_den (DenMach.done (Den.conc v_cut)))
        obtain ⟨T', v', hT', hv', hloC⟩ := hG
        have e1 : T' = T_cut := mAdvance_det hT' (reaches_done _); subst T'
        have e2 : v' = v_cut := mAdvance_det hv' (reaches_done _); subst v'
        have hUpC := BLo_BUp (N0 + 1) T_cut v_cut hloC
        have hE0 := envSat_le (Nat.le_of_lt hlt) hE
        have hE1 : EnvSat ρ N0
            (selT (is_stem_m (Ty_wait_pair_m Tree.leaf t_Pi_h (Tree.stem T_cut)))
              (Tree.fork (Tree.fork N5 (Tree.fork (Tree.stem v_cut)
                  (Tree.fork (pair_fst_m (pair_fst_m (Ty_wait_pair_m Tree.leaf t_Pi_h (Tree.stem T_cut))))
                    (pair_snd_m (pair_fst_m (Ty_wait_pair_m Tree.leaf t_Pi_h (Tree.stem T_cut)))))))
                (Tree.fork (Tree.fork N5 (Tree.fork (Tree.stem (b_as_m T_cut v_cut))
                    (Tree.fork (pair_fst_m (pair_fst_m (Ty_wait_pair_m Tree.leaf t_Pi_h (Tree.stem T_cut))))
                      (pair_snd_m (pair_fst_m (Ty_wait_pair_m Tree.leaf t_Pi_h (Tree.stem T_cut))))))) env))
              (selT (is_stem_m (Ty_wait_pair_m Tree.leaf t_Eq_h (Tree.stem T_cut)))
                (assume_eq_pair_m env
                  (pair_fst_m (pair_fst_m (Ty_wait_pair_m Tree.leaf t_Eq_h (Tree.stem T_cut))))
                  (pair_snd_m (pair_fst_m (Ty_wait_pair_m Tree.leaf t_Eq_h (Tree.stem T_cut)))))
                env)) := by
          refine selT_ind (P := EnvSat ρ N0) (fun hpi => ?_) (fun _ => ?_)
          · obtain ⟨p, hp⟩ := is_stem_inv hpi
            obtain ⟨va, vf, TA, TF, ep, eT, hA, hF⟩ := Ty_wait_pair_sound (ρ := ρ) (n := N0) EnvSat.nil hp (Den.conc T_cut)
            rw [hp, ep]; simp only [pair_fst_m, pair_snd_m, triT]
            have hUp := BUp_upK hUpC
            rw [eT, show Tree.fork (Tree.stem t_Pi_h) (Tree.fork Tree.leaf (Tree.fork TA TF)) = tPi TA TF from rfl, tyKind_pi] at hUp
            have hcut_pi : ∀ a, BLo N0 TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo (b_as_m T_cut v_cut) a y ∧ BUp N0 B y := by
              intro a ha B hB
              obtain ⟨y, hy, hBy⟩ := hUp a ha B hB
              exact ⟨y, cut_apply hy, hBy⟩
            exact EnvSat.cons (LayerSat.pi_conc hA hF hUp)
              (EnvSat.cons (LayerSat.pi_conc hA hF hcut_pi) hE0)
          · refine selT_ind (P := EnvSat ρ N0) (fun heq => ?_) (fun _ => hE0)
            obtain ⟨p, hp⟩ := is_stem_inv heq
            obtain ⟨va, vb, ta, tb, ep, eT, hda, hdb⟩ := Ty_wait_pair_sound (ρ := ρ) (n := N0) EnvSat.nil hp (Den.conc T_cut)
            rw [hp, ep]; simp only [pair_fst_m, pair_snd_m, triT]
            have hUp := BUp_upK hUpC
            rw [eT, show Tree.fork (Tree.stem t_Eq_h) (Tree.fork Tree.leaf (Tree.fork ta tb)) = tEq ta tb from rfl, tyKind_eq] at hUp
            obtain ⟨_, eab⟩ : v_cut = Tree.leaf ∧ ta = tb := hUp
            subst eab
            exact assume_eq_pair_sound hE0 hda hdb
        obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_call_k_sound hgo hck M_T M_v hE1 hST hSv
        exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
      · exact Tree.noConfusion hf
    -- ProofOp.StepGoal (7)
    rcases selT_cases h6 with ⟨_, hsg⟩ | ⟨_, hf⟩
    · intro M_T M_v hE hST hSv
      have hE0 := envSat_le (Nat.le_of_lt hlt) hE
      have hST' := m_steps_env_sim (fl := fl1) hE0 (pair_fst_m (pair_snd_m op)) (sim_resume hST)
      have hSv' := m_steps_env_sim (fl := fl1) hE0 (pair_snd_m (pair_snd_m op)) (sim_resume hSv)
      obtain ⟨T, t, hRT, hRt, hlo⟩ := Ops_call_k_sound hgo hsg M_T M_v hE0 hST' hSv'
      exact ⟨T, t, hRT, hRt, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- ================================================================
-- 4. Handler 2: `Ops.univ_step`
-- ================================================================

theorem Ops_univ_step_sound : SoundHandler Ops_univ_step_m := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  unfold Ops_univ_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · intro M_T M_v hE hST hSv
    rcases selT_cases h0 with ⟨hdg, hbody⟩ | ⟨_, hf⟩
    · obtain ⟨p, hp⟩ := is_stem_inv hdg
      obtain ⟨tv, vv, T, t, ep, hRT, hDT, hRt, hDt⟩ := done_goal_sim hST hSv hp
      rw [hp, ep] at hbody; simp only [pair_fst_m, pair_snd_m, triT] at hbody
      -- Abstract type variable hit (`if let Val.VSym(x) = tv` in `ENV_UNIV`)
      rcases selT_cases hbody with ⟨h1s, h1b⟩ | ⟨_, hnotAbs⟩
      · rcases selT_cases h1b with ⟨hlu, h2b⟩ | ⟨_, hf⟩
        · rcases selT_cases h2b with ⟨h2s, hhp⟩ | ⟨_, hf⟩
          · obtain ⟨X, rfl⟩ := v_is_sym_inv h1s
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
        · exact Tree.noConfusion hf
      -- Universe formation (`Ty.univ_level env tv = Stem lvl`)
      · rcases selT_cases hnotAbs with ⟨hu, hU⟩ | ⟨_, hf⟩
        · obtain ⟨lvl, hlvl⟩ := is_stem_inv hu
          obtain ⟨k0, rfl, eT⟩ := Ty_univ_level_sound hE hlvl hDT
          rw [hlvl] at hU; simp only [pair_fst_m, triT] at hU
          rw [eT] at hRT
          -- UnivVar (`v_is_sym vv`)
          rcases selT_cases hU with ⟨hsym, hvar⟩ | ⟨_, hU1⟩
          · obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
            rcases selT_cases hvar with ⟨hlu, hnlt⟩ | ⟨_, hf⟩
            · obtain ⟨jv, hjv⟩ := is_stem_inv hlu
              obtain ⟨l, hlay, ht, hk, hv⟩ := lookup_tagged_sat hE hjv
              obtain ⟨u0, t0, j0, rfl, hu0, P, hP⟩ := layer_inv7 hlay ht
              have eu : u0 = u := hk; subst u0
              have ej : natToTree j0 = jv := hv; subst jv
              have et : t0 = t := Option.some.inj (hu0.symm.trans (den_sym_inv hDt)); subst t0
              rw [hjv] at hnlt; simp only [pair_fst_m, triT] at hnlt
              have hle : j0 ≤ k0 := nat_not_lt_le (not_inv hnlt)
              exact ⟨tUniv k0, t, hRT, hRt, BLo_of_LoK (by
                rw [tyKind_univ]; exact ⟨P, tySem_cumul hle hP⟩)⟩
            · exact Tree.noConfusion hf
          -- UnivEq
          rcases selT_cases hU1 with ⟨heq_p, _⟩ | ⟨_, hU2⟩
          · obtain ⟨p_eq, hp_eq⟩ := is_stem_inv heq_p
            obtain ⟨_, _, ta, tb, _, et, _, _⟩ := Ty_wait_pair_sound hE hp_eq hDt
            rw [et] at hRt
            exact ⟨tUniv k0, tEq ta tb, hRT, hRt, BLo_of_LoK (by
              rw [tyKind_univ]; exact ⟨_, TySemLevel.eq ta tb⟩)⟩
          -- UnivSigma
          rcases selT_cases hU2 with ⟨hsig_p, hfam⟩ | ⟨_, hU3⟩
          · obtain ⟨p_sig, hp_sig⟩ := is_stem_inv hsig_p
            obtain ⟨va, vf, TA, TF, ep_sig, et, hA, hF⟩ := Ty_wait_pair_sound hE hp_sig hDt
            rw [hp_sig, ep_sig] at hfam; simp only [pair_fst_m, pair_snd_m, triT] at hfam
            have hE0 := envSat_le (Nat.le_of_lt hlt) hE
            obtain ⟨PA, hPA, htot, hB⟩ := Ops_univ_fam_sound hgo hE0 hA hF hfam
            obtain ⟨P, hP⟩ := tySem_sigma_of_pointwise hPA htot hB
            rw [et] at hRt
            exact ⟨tUniv k0, tSigma TA TF, hRT, hRt, BLo_of_LoK (by
              rw [tyKind_univ]; exact ⟨P, hP⟩)⟩
          -- UnivLevel
          rcases selT_cases hU3 with ⟨hj_p, hlt_jk⟩ | ⟨_, hpred⟩
          · obtain ⟨jv, hjv⟩ := is_stem_inv hj_p
            obtain ⟨j0, rfl, et⟩ := Ty_univ_level_sound hE hjv hDt
            rw [hjv] at hlt_jk; simp only [pair_fst_m, triT] at hlt_jk
            have hjk : j0 < k0 := nat_lt_sound hlt_jk
            rw [et] at hRt
            exact ⟨tUniv k0, tUniv j0, hRT, hRt, BLo_of_LoK (by
              rw [tyKind_univ]; exact ⟨_, TySemLevel.univ j0 hjk⟩)⟩
          -- UnivPred
          · have hp_shape : IsPredShape t := Ty_is_pred_sound (fl := natToTree 8) hpred hDt
            exact ⟨tUniv k0, t, hRT, hRt, BLo_of_LoK (by
              rw [tyKind_univ]; exact ⟨fun v => EvalsTo t v tTrue, TySemLevel.pred t hp_shape⟩)⟩
        · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- ================================================================
-- 5. Handler 3: `Ops.pi_step`
-- ================================================================

theorem Ops_pi_step_sound : SoundHandler Ops_pi_step_m := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  unfold Ops_pi_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · -- ProofOp.Check (0): IntroPi or UnivPi
    rcases selT_cases h0 with ⟨_, hchk⟩ | ⟨_, h1⟩
    · intro M_T M_v hE hST hSv
      rcases selT_cases hchk with ⟨hdg, hbody⟩ | ⟨_, hf⟩
      · obtain ⟨p, hp⟩ := is_stem_inv hdg
        obtain ⟨tv, vv, T, f, ep, hRT, hDT, hRf, hDf⟩ := done_goal_sim hST hSv hp
        rw [hp, ep] at hbody; simp only [pair_fst_m, pair_snd_m, triT] at hbody
        rcases selT_cases hbody with ⟨hpi_p, hck⟩ | ⟨_, huof⟩
        · obtain ⟨af, haf⟩ := is_stem_inv hpi_p
          obtain ⟨va, vf, TA, TF, eaf, eT, hA, hF⟩ := Ty_wait_pair_sound hE haf hDT
          rw [haf, eaf] at hck; simp only [pair_fst_m, pair_snd_m, triT] at hck
          rw [eT] at hRT
          refine ⟨tPi TA TF, f, hRT, hRf, BLo_of_LoK ?_⟩
          rw [tyKind_pi]
          intro a ha
          have hE0 := envSat_le (Nat.le_of_lt hlt) hE
          have hE1 : EnvSat (ρ ++ [a]) N0 (Ty_assume_m env va (lenT ρ)) :=
            Ty_assume_sound (envSat_ext (ext_app ρ [a]) hE0) (symAt_len ρ a [])
              (den_ext (ext_app ρ [a]) hA) (BUp_le hlt TA a ha)
          rw [← lenT_snoc ρ a] at hck
          obtain ⟨B, y, hFB, hfy, hlo⟩ :=
            Ops_call_k_sound hgo hck (Machine.run TF a []) (Machine.run f a []) hE1
              (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hF) (Den.sym (symAt_len ρ a [])) DenStack.nil))
              (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hDf) (Den.sym (symAt_len ρ a [])) DenStack.nil))
          exact ⟨B, y, hFB, hfy, BLo_le hlt B y hlo⟩
        · have hE0 := envSat_le (Nat.le_of_lt hlt) hE
          obtain ⟨k0, TA, TF, PA, eT, ef, hPA, htot, hB⟩ := Ops_univ_of_sound hgo hE0 hDT hDf huof
          obtain ⟨P, hP⟩ := tySem_pi_of_pointwise hPA htot hB
          rw [eT] at hRT; rw [ef] at hRf
          exact ⟨tUniv k0, tPi TA TF, hRT, hRf, BLo_of_LoK (by
            rw [tyKind_univ]; exact ⟨P, hP⟩)⟩
      · exact Tree.noConfusion hf
    -- ProofOp.App (1): AppPi
    rcases selT_cases h1 with ⟨_, happ⟩ | ⟨_, hf⟩
    · intro M_T M_v hE hST hSv
      rcases selT_cases happ with ⟨hkey, hrest⟩ | ⟨_, hf⟩
      · rcases selT_cases hrest with ⟨hhit, hcf⟩ | ⟨_, hf⟩
        · obtain ⟨p, hp⟩ := is_stem_inv hhit
          obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
          have hfx : ∃ tf TA TF,
              Den ρ (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op))) tf ∧
              p = Tree.fork (pair_fst_m p) (pair_snd_m p) ∧
              Den ρ (pair_fst_m p) TA ∧ Den ρ (pair_snd_m p) TF ∧
              (∀ a, BLo N TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp N B y) := by
            have hselL : ∀ a b : Tree, selT Tree.leaf a b = a := fun _ _ => rfl
            by_cases hsym : v_is_sym_m (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op))) = Tree.leaf
            · have hsym' := hsym; simp only [pair_fst_m, pair_snd_m, triT] at hsym'
              rw [hsym', hselL] at hkey hk
              by_cases hnat : Nat_m (pair_snd_m (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op)))) = Tree.leaf
              · have hnat' := hnat; simp only [pair_fst_m, pair_snd_m, triT] at hnat'
                rw [hnat', hselL] at hkey hk
                obtain ⟨u, hfu⟩ := v_is_sym_inv hsym
                simp only [pair_fst_m, pair_snd_m, triT] at hfu hk hnat ⊢
                rw [hfu] at hk hnat ⊢
                simp only [pair_fst_m, pair_snd_m, triT] at hk hnat ⊢
                cases hlay with
                | pi_sym hu hA hF hpi =>
                  have eu : _ = u := hk; subst eu
                  have ep : Tree.fork _ _ = p := hpp; subst p
                  exact ⟨_, _, _, Den.sym hu, rfl, hA, hF, hpi⟩
                | pi_conc _ _ _ =>
                  have eu : Tree.stem _ = u := hk; rw [← eu] at hnat
                  exact Tree.noConfusion hnat
                | _ => simp [pair_fst_m, triT] at ht
              · have hnat' := hnat; simp only [pair_fst_m, pair_snd_m, triT] at hnat'
                rw [selT_ne hnat'] at hkey; exact Tree.noConfusion hkey
            · have hsym' := hsym; simp only [pair_fst_m, pair_snd_m, triT] at hsym'
              rw [selT_ne hsym'] at hkey hk
              by_cases hconc : is_stem_m (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op))) = Tree.leaf
              · have hconc' := hconc; simp only [pair_fst_m, pair_snd_m, triT] at hconc'
                rw [hconc', hselL] at hkey hk
                obtain ⟨cf, hcf_eq⟩ := is_stem_inv hconc
                simp only [pair_fst_m, pair_snd_m, triT] at hcf_eq hk ⊢
                rw [hcf_eq] at hk ⊢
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
              · have hconc' := hconc; simp only [pair_fst_m, pair_snd_m, triT] at hconc'
                rw [selT_ne hconc'] at hkey; exact Tree.noConfusion hkey
          obtain ⟨tf, TA, TF, hDf, _, hA, hF, hpi⟩ := hfx
          rw [hp] at hcf; simp only [pair_fst_m, pair_snd_m, triT] at hcf
          exact Ops_fn_call_sound hlt hgo hE hDf hA hF (fun tx _ => hpi tx) hcf M_T M_v hE hST hSv
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- ================================================================
-- 6. Handler 4: `Ops.ind_step`
-- ================================================================

theorem Ops_ind_step_sound : SoundHandler Ops_ind_step_m := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  unfold Ops_ind_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · -- ProofOp.Check (0): IntroRec
    rcases selT_cases h0 with ⟨_, hchk⟩ | ⟨_, h1⟩
    · intro M_T M_v hE hST hSv
      rcases selT_cases hchk with ⟨hdg, hbody⟩ | ⟨_, hf⟩
      · obtain ⟨p, hp⟩ := is_stem_inv hdg
        obtain ⟨tv, vv, T, f, ep, hRT, hDT, hRf, hDf⟩ := done_goal_sim hST hSv hp
        rw [hp, ep] at hbody; simp only [pair_fst_m, pair_snd_m, triT] at hbody
        rcases selT_cases hbody with ⟨_, hpi⟩ | ⟨_, hf⟩
        · rcases selT_cases hpi with ⟨hpi_p, hck⟩ | ⟨_, hf⟩
          · obtain ⟨af, haf⟩ := is_stem_inv hpi_p
            obtain ⟨va, vf, TA, TF, eaf, eT, hA, hF⟩ := Ty_wait_pair_sound hE haf hDT
            rw [haf, eaf] at hck; simp only [pair_fst_m, pair_snd_m, triT] at hck
            rw [eT] at hRT
            refine ⟨tPi TA TF, f, hRT, hRf, BLo_of_LoK ?_⟩
            rw [tyKind_pi]
            intro a
            induction a using strictSub_ind with
            | _ a ih =>
              intro ha
              have hE0 := envSat_le (Nat.le_of_lt hlt) hE
              have hE1 : EnvSat (ρ ++ [a]) N0 (Ty_assume_m env va (lenT ρ)) :=
                Ty_assume_sound (envSat_ext (ext_app ρ [a]) hE0) (symAt_len ρ a [])
                  (den_ext (ext_app ρ [a]) hA) (BUp_le hlt TA a ha)
              have hRec : LayerSat (ρ ++ [a]) N0
                  (Tree.fork N6 (Tree.fork vv (Tree.fork (Tree.fork va vf)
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
                Ops_call_k_sound hgo hck (Machine.run TF a []) (Machine.run f a []) hE2
                  (sim_den (DenMach.run (den_ext (ext_app ρ [a]) hF) (Den.sym (symAt_len ρ a [])) DenStack.nil))
                  hSimV
              exact ⟨B, y, hFB, hfy, BLo_le hlt B y hlo⟩
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- ProofOp.App (1): AppIH
    rcases selT_cases h1 with ⟨_, happ⟩ | ⟨_, hf⟩
    · intro M_T M_v hE hST hSv
      rcases selT_cases happ with ⟨hhit, h2⟩ | ⟨_, hf⟩
      · rcases selT_cases h2 with ⟨hwf, h3⟩ | ⟨_, hf⟩
        · obtain ⟨p, hp⟩ := is_stem_inv hhit
          obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
          obtain ⟨f0, A0, F0, orig0, tf, TA, TF, to, rfl, hDf, hA, hF, ho, hih⟩ := layer_inv6 hlay ht
          have ef : f0 = resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op)) := hk
          have ep : Tree.fork (Tree.fork A0 F0) orig0 = p := hpp
          rw [hp, ← ep] at h3; simp only [pair_fst_m, pair_snd_m, triT] at h3
          obtain ⟨tx, hDx⟩ := v_wf_den (natToTree 16) hwf
          rcases selT_cases h3 with ⟨hsub, hcf⟩ | ⟨_, hf⟩
          · have hsub' : StrictSub tx to :=
              strict_subterm_sound (deep_sound hE (natToTree 16) hDx) (deep_sound hE (natToTree 16) ho) hsub
            rw [ef] at hDf
            exact Ops_fn_call_sound hlt hgo hE hDf hA hF
              (fun tx' hDx' => by rw [den_det hDx' hDx]; exact hih tx hsub')
              hcf M_T M_v hE hST hSv
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- ================================================================
-- 7. Handler 5: `Ops.w_step`
-- ================================================================

theorem Ops_w_step_sound : SoundHandler Ops_w_step_m := by
  intro N0 N go goM fl1 ρ env goal op k hlt hgo h
  unfold Ops_w_step_m at h
  simp only [pair_fst_m, pair_snd_m, triT] at h
  rcases selT_cases h with ⟨_, h0⟩ | ⟨_, hf⟩
  · -- ProofOp.Check (0): IntroW, WHit, IntroWRec, UnivW
    rcases selT_cases h0 with ⟨_, hchk⟩ | ⟨_, h1⟩
    · intro M_T M_v hE hST hSv
      rcases selT_cases hchk with ⟨hdg, hbody⟩ | ⟨_, hf⟩
      · obtain ⟨p, hp⟩ := is_stem_inv hdg
        obtain ⟨tv, vv, T, t, ep, hRT, hDT, hRt, hDt⟩ := done_goal_sim hST hSv hp
        rw [hp, ep] at hbody; simp only [pair_fst_m, pair_snd_m, triT] at hbody
        rcases selT_cases hbody with ⟨hw_p, hW⟩ | ⟨_, hnotW⟩
        · obtain ⟨ab, hab⟩ := is_stem_inv hw_p
          obtain ⟨va, vb, TA, TB, eab, eT, hA, hB⟩ := Ty_wait_pair_sound hE hab hDT
          rw [hab, eab] at hW; simp only [pair_fst_m, pair_snd_m, triT] at hW
          rw [eT] at hRT
          -- IntroW (`v_is_fork vv`)
          rcases selT_cases hW with ⟨hfv, hW1⟩ | ⟨_, hnotFk⟩
          · obtain ⟨ta, tf, et, hDa, hDf⟩ := v_is_fork_sound hfv hDt
            rw [et] at hRt
            rcases selT_cases hW1 with ⟨hgoA, hW2⟩ | ⟨_, hf⟩
            · have hE0 := envSat_le (Nat.le_of_lt hlt) hE
              have hGA := Ops_call_k_sound hgo hgoA (Machine.done TA) (Machine.done ta)
                hE0 (sim_den (DenMach.done hA)) (sim_den (DenMach.done hDa))
              obtain ⟨TA', ta', hTA', hta', hloA⟩ := hGA
              have e1 : TA' = TA := mAdvance_det hTA' (reaches_done _); subst TA'
              have e2 : ta' = ta := mAdvance_det hta' (reaches_done _); subst ta'
              rcases selT_cases hW2 with ⟨hba, hgoF⟩ | ⟨_, hf⟩
              · obtain ⟨ba, hba_eq⟩ := is_stem_inv hba
                obtain ⟨BA, hBBA, hDBA⟩ := eval_mach_sim hE0 (sim_den (DenMach.run hB hDa DenStack.nil)) hba_eq
                rw [hba_eq] at hgoF; simp only [pair_fst_m, triT] at hgoF
                have hDkty : Den ρ (v_fork_m (v_stem_m (Tree.stem t_Pi_h))
                    (v_fork_m (Tree.stem Tree.leaf) (v_fork_m ba (v_fork_m (Tree.stem Tree.leaf) tv))))
                    (tPi BA (Tree.fork Tree.leaf (tW TA TB))) := by
                  have hDT' : Den ρ tv (tW TA TB) := by rw [eT] at hDT; exact hDT
                  exact den_v_fork (den_v_stem (Den.conc _))
                    (den_v_fork (Den.conc Tree.leaf) (den_v_fork hDBA (den_v_fork (Den.conc Tree.leaf) hDT')))
                have hGF := Ops_call_k_sound hgo hgoF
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
                    | pred _ hp => exact absurd hTp.symm (hp.2.2.1 _)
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
          -- WHit (`v_is_sym vv`)
          · rcases selT_cases hnotFk with ⟨hsym, hW2⟩ | ⟨_, hf⟩
            · obtain ⟨u, rfl⟩ := v_is_sym_inv hsym
              rcases selT_cases hW2 with ⟨hhit, hW3⟩ | ⟨_, hf⟩
              · obtain ⟨p_w, hp_w⟩ := is_stem_inv hhit
                obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp_w
                obtain ⟨u0, A0, B0, t0, TA0, TB0, rfl, hu0, hA0, hB0, hw0⟩ := layer_inv11 hlay ht
                have eu : u0 = u := hk; subst u0
                have epw : Tree.fork A0 B0 = p_w := hpp; subst p_w
                have et : t0 = t := Option.some.inj (hu0.symm.trans (den_sym_inv hDt)); subst t0
                rw [hp_w] at hW3; simp only [pair_fst_m, pair_snd_m, triT] at hW3
                rcases selT_cases hW3 with ⟨heqA, hW4⟩ | ⟨_, hf⟩
                · rcases selT_cases hW4 with ⟨heqB, hW5⟩ | ⟨_, hf⟩
                  · have eTA : TA0 = TA := (check_eq_sound hE fl1 hA0 hA).1 (tree_eq_inv _ _ heqA)
                    have eTB : TB0 = TB := (check_eq_sound hE fl1 hB0 hB).1 (tree_eq_inv _ _ heqB)
                    subst TA0; subst TB0
                    rcases selT_cases hW5 with ⟨hpf, hW6⟩ | ⟨_, hf⟩
                    · have hE0 := envSat_le (Nat.le_of_lt hlt) hE
                      have hDT' : Den ρ tv (tW TA TB) := by rw [eT] at hDT; exact hDT
                      have hTy : ∃ k0 P, TySem k0 (tW TA TB) P := by
                        rcases selT_cases hW6 with ⟨hg0, _⟩ | ⟨_, hW6b⟩
                        · have hG := hgo ρ env _ _ hg0 (Machine.done (tUniv 0)) (Machine.done (tW TA TB))
                            hE0 (sim_den (DenMach.done (Den.conc _))) (sim_den (DenMach.done hDT'))
                          obtain ⟨Tu, Tw, hTu, hTw, hlo⟩ := hG
                          have e1 : Tu = tUniv 0 := mAdvance_det hTu (reaches_done _); subst Tu
                          have e2 : Tw = tW TA TB := mAdvance_det hTw (reaches_done _); subst Tw
                          obtain ⟨P, hP⟩ := BLo_univ_inv hlo
                          exact ⟨0, P, hP⟩
                        · rcases selT_cases hW6b with ⟨hg1, _⟩ | ⟨_, hg2⟩
                          · have hG := hgo ρ env _ _ hg1 (Machine.done (tUniv 1)) (Machine.done (tW TA TB))
                              hE0 (sim_den (DenMach.done (Den.conc _))) (sim_den (DenMach.done hDT'))
                            obtain ⟨Tu, Tw, hTu, hTw, hlo⟩ := hG
                            have e1 : Tu = tUniv 1 := mAdvance_det hTu (reaches_done _); subst Tu
                            have e2 : Tw = tW TA TB := mAdvance_det hTw (reaches_done _); subst Tw
                            obtain ⟨P, hP⟩ := BLo_univ_inv hlo
                            exact ⟨1, P, hP⟩
                          · have hG := hgo ρ env _ _ hg2 (Machine.done (tUniv 2)) (Machine.done (tW TA TB))
                              hE0 (sim_den (DenMach.done (Den.conc _))) (sim_den (DenMach.done hDT'))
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
              · exact Tree.noConfusion hf
            · exact Tree.noConfusion hf
        -- IntroWRec (`is_fix_val vv`) or UnivW (`Ops.univ_of`)
        · rcases selT_cases hnotW with ⟨_, hWrec⟩ | ⟨_, huof⟩
          · rcases selT_cases hWrec with ⟨hpi_p, hWrec2⟩ | ⟨_, hf⟩
            · obtain ⟨af, haf⟩ := is_stem_inv hpi_p
              obtain ⟨va, vf, TA, TF, eaf, eT, hA, hF⟩ := Ty_wait_pair_sound hE haf hDT
              rw [haf, eaf] at hWrec2; simp only [pair_fst_m, pair_snd_m, triT] at hWrec2
              rcases selT_cases hWrec2 with ⟨hw_p, hck⟩ | ⟨_, hf⟩
              · obtain ⟨ab, hab⟩ := is_stem_inv hw_p
                have hAr := resolve_sound hE (natToTree 16) hA
                obtain ⟨vwa, vwb, TWA, TWB, eab, eTA, hWA, hWB⟩ := Ty_wait_pair_sound hE hab hAr
                rw [hab, eab] at hck; simp only [pair_fst_m, pair_snd_m, triT] at hck
                rw [eTA] at eT hAr
                rw [eT] at hRT
                refine ⟨tPi (tW TWA TWB) TF, t, hRT, hRt, BLo_of_LoK ?_⟩
                rw [tyKind_pi]
                intro a ha
                cases N with
                | zero => exact absurd hlt (Nat.not_lt_zero _)
                | succ N' =>
                  have hle' : N0 ≤ N' := Nat.lt_succ_iff.mp hlt
                  have hw_a : WUp (BLo N') (BUp N') TWA TWB a := by
                    have hup' := BUp_upK ha; rw [tyKind_w] at hup'; exact hup'
                  have hmain : ∀ x, WUp (BLo N') (BUp N') TWA TWB x →
                      ∃ B y, EvalsTo TF x B ∧ EvalsTo t x y ∧ BLo (N' + 1) B y := by
                    intro x hx
                    refine wUp_desc_ind (P := fun z => ∃ B y, EvalsTo TF z B ∧ EvalsTo t z y ∧ BLo (N' + 1) B y) ?_ x hx
                    intro z hz ih
                    have hE0 := envSat_le (Nat.le_trans hle' (Nat.le_succ N')) hE
                    have hext := ext_app ρ [z]
                    have hρz : symAt (ρ ++ [z]) (lenT ρ) = some z := symAt_len ρ z []
                    have hz_up_N : BUp (N' + 1) (tW TWA TWB) z := by
                      rw [BUp_succ, tyKind_w]
                      exact ⟨hz, BUp_exact (WUp_to_BUp_w hz)⟩
                    have hz_up : BUp (N0 + 1) (tW TWA TWB) z :=
                      BUp_le (Nat.add_le_add_right hle' 1) (tW TWA TWB) z hz_up_N
                    have hE1 : EnvSat (ρ ++ [z]) N0 (Ty_assume_m env (resolve_head_m (natToTree 16) env va) (lenT ρ)) :=
                      Ty_assume_sound (envSat_ext hext hE0) hρz (den_ext hext hAr) hz_up
                    have hWRec : LayerSat (ρ ++ [z]) N0
                        (Tree.fork N13 (Tree.fork vv
                          (Tree.fork (Tree.fork (resolve_head_m (natToTree 16) env va) vf)
                            (Tree.fork (lenT ρ) vwb)))) := by
                      refine LayerSat.wrec hle' (den_ext hext hDt) (den_ext hext hAr) (den_ext hext hF)
                        hρz (den_ext hext hWB) ?_
                      intro a' hdesc _ B' hFB'
                      obtain ⟨B'', y, hFB'', hfy, hlo'⟩ := ih a' hdesc
                      have eB' : B'' = B' := evalsTo_det hFB'' hFB'; subst B''
                      exact ⟨y, hfy, BUp_le (Nat.le_trans hle' (Nat.le_succ N')) B' y (BLo_BUp (N' + 1) B' y hlo')⟩
                    have hE2 := EnvSat.cons hWRec hE1
                    rw [← lenT_snoc ρ z] at hck
                    have hSimV := unfold_fix_app_sim (den_ext hext hDt) (Den.sym hρz)
                    obtain ⟨B, y, hFB, hfy, hlo⟩ :=
                      Ops_call_k_sound hgo hck (Machine.run TF z []) (Machine.run t z []) hE2
                        (sim_den (DenMach.run (den_ext hext hF) (Den.sym hρz) DenStack.nil))
                        hSimV
                    exact ⟨B, y, hFB, hfy, BLo_le (Nat.add_le_add_right hle' 1) B y hlo⟩
                  exact hmain a hw_a
              · exact Tree.noConfusion hf
            · exact Tree.noConfusion hf
          -- UnivW (`Ops.univ_of`)
          · have hE0 := envSat_le (Nat.le_of_lt hlt) hE
            obtain ⟨k0, TA, TF, PA, eT, et, hPA, htot, hB⟩ := Ops_univ_of_sound hgo hE0 hDT hDt huof
            obtain ⟨P, hP⟩ := tySem_w_of_pointwise hPA htot hB
            rw [eT] at hRT; rw [et] at hRt
            exact ⟨tUniv k0, tW TA TF, hRT, hRt, BLo_of_LoK (by
              rw [tyKind_univ]; exact ⟨P, hP⟩)⟩
      · exact Tree.noConfusion hf
    -- ProofOp.Unpack (2): SplitW
    rcases selT_cases h1 with ⟨_, hunp⟩ | ⟨_, h2⟩
    · intro M_T M_v hE hST hSv
      rcases selT_cases hunp with ⟨hhit, hck⟩ | ⟨_, hf⟩
      · obtain ⟨ab, hab⟩ := is_stem_inv hhit
        obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hab
        obtain ⟨u0, A0, B0, tu, TA, TB, rfl, hu0, hA, hB, hw⟩ := layer_inv11 hlay ht
        have eu : u0 = pair_fst_m (pair_snd_m op) := hk; subst eu
        have eab : Tree.fork A0 B0 = ab := hpp; subst ab
        rw [hab] at hck; simp only [pair_fst_m, pair_snd_m, triT] at hck
        cases hw with
        | @sup ta tf hta htot hch =>
          have hE0 := envSat_le (Nat.le_of_lt hlt) hE
          have hext := ext_app ρ [ta, tf]
          have hρ1 : symAt (ρ ++ [ta, tf]) (lenT ρ) = some ta := symAt_len ρ ta [tf]
          have hρ2 : symAt (ρ ++ [ta, tf]) (Tree.fork Tree.leaf (lenT ρ)) = some tf := symAt_len1 ρ ta tf []
          have hE1 : EnvSat (ρ ++ [ta, tf]) N0 (Ty_assume_m env A0 (lenT ρ)) :=
            Ty_assume_sound (envSat_ext hext hE0) hρ1 (den_ext hext hA) (BUp_le hlt TA ta hta)
          have hWF : LayerSat (ρ ++ [ta, tf]) N0
              (Tree.fork N14 (Tree.fork (Tree.fork Tree.leaf (lenT ρ))
                (Tree.fork (pair_fst_m (pair_snd_m op)) (Tree.fork (Tree.fork N2 (lenT ρ)) (Tree.fork A0 B0))))) := by
            refine LayerSat.wf hρ2 (symAt_ext hext hu0) (Den.sym hρ1) (den_ext hext hA) (den_ext hext hB) rfl ?_ ?_
            · intro TB1 hTB1 b hb
              exact htot TB1 hTB1 b (BLo_le (Nat.le_of_lt hlt) TB1 b hb)
            · intro TB1 hTB1 b y hb hfy
              exact WUp_mono (BLo_le (Nat.le_of_lt hlt)) (BUp_le (Nat.le_of_lt hlt))
                (hch TB1 hTB1 b y (BLo_le (Nat.le_of_lt hlt) TB1 b hb) hfy)
          have hSub : LayerSat (ρ ++ [ta, tf]) N0
              (Tree.fork N1 (Tree.fork (pair_fst_m (pair_snd_m op)) (v_fork_m (Tree.fork N2 (lenT ρ))
                (Tree.fork N2 (Tree.fork Tree.leaf (lenT ρ)))))) :=
            LayerSat.subst (symAt_ext hext hu0) (den_v_fork (Den.sym hρ1) (Den.sym hρ2))
          have hE3 := EnvSat.cons hSub (EnvSat.cons hWF hE1)
          rw [← lenT_snoc2 ρ ta tf] at hck
          obtain ⟨T, t, hT, ht, hlo⟩ :=
            Ops_call_k_sound hgo hck M_T M_v hE3 (sim_ext hext hST) (sim_ext hext hSv)
          exact ⟨T, t, hT, ht, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
      · exact Tree.noConfusion hf
    -- ProofOp.App (1): AppWIH or WChild
    rcases selT_cases h2 with ⟨_, happ⟩ | ⟨_, hf⟩
    · intro M_T M_v hE hST hSv
      -- AppWIH (`ENV_WREC`)
      rcases selT_cases happ with ⟨hhit, hbody⟩ | ⟨_, hnotWRec⟩
      · obtain ⟨p, hp⟩ := is_stem_inv hhit
        obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
        obtain ⟨f_l, A_l, F_l, orig_l, B_l, _, _, _, _, _, _, rfl, _, _, _, _, _, _, _⟩ := layer_inv13 hlay ht
        have ep : Tree.fork (Tree.fork A_l F_l) (Tree.fork orig_l B_l) = p := hpp; subst p
        obtain ⟨tf, TA, TF, to, TB0, N_rec, _, hDf, hA, hF, _, _, hih, hdesc_fn⟩ := w_rec_desc_sound hE hp
        rw [hp] at hbody; simp only [pair_fst_m, pair_snd_m, triT] at hbody
        rcases selT_cases hbody with ⟨hsym, hb1⟩ | ⟨_, hf⟩
        · rcases selT_cases hb1 with ⟨hnat, hb2⟩ | ⟨_, hf⟩
          · rcases selT_cases hb2 with ⟨hlt_c, hb3⟩ | ⟨_, hf⟩
            · rcases selT_cases hb3 with ⟨hdesc, hcf⟩ | ⟨_, hf⟩
              · obtain ⟨cu, hcu⟩ := v_is_sym_inv hsym
                rw [hcu] at hnat hlt_c hdesc; simp only [pair_snd_m, triT] at hnat hlt_c hdesc
                obtain ⟨tc, htc⟩ := symAt_nat_lt ρ hnat hlt_c
                have hwd : WDesc (BLo N_rec) TB0 tc to := hdesc_fn cu tc htc hdesc
                have hDc : Den ρ (Tree.fork N2 cu) tc := Den.sym htc
                rw [← hcu] at hDc
                exact Ops_fn_call_sound hlt hgo hE hDf hA hF
                  (fun tx hDx => by rw [den_det hDx hDc]; exact hih tc hwd)
                  hcf M_T M_v hE hST hSv
              · exact Tree.noConfusion hf
            · exact Tree.noConfusion hf
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      -- WChild (`ENV_WF`)
      · rcases selT_cases hnotWRec with ⟨hsym, h1a⟩ | ⟨_, hf⟩
        · rcases selT_cases h1a with ⟨hwf, h1b⟩ | ⟨_, hf⟩
          · obtain ⟨tb, hDb⟩ := v_wf_den (natToTree 16) hwf
            rcases selT_cases h1b with ⟨hhit, h2a⟩ | ⟨_, hf⟩
            · obtain ⟨p, hp⟩ := is_stem_inv hhit
              obtain ⟨l, hlay, ht, hk, hpp⟩ := lookup_tagged_sat hE hp
              obtain ⟨u2, u, sv, A, B, t2, tu, tv1, TA, TB, rfl, hu2, hu, hsv, hA, hB, htu, htot, hch⟩ :=
                layer_inv14 hlay ht
              obtain ⟨fu, hfu⟩ := v_is_sym_inv hsym
              rw [hfu] at hk; simp only [pair_fst_m, pair_snd_m, triT] at hk
              have ep : Tree.fork u (Tree.fork sv (Tree.fork A B)) = p := hpp; subst p
              rw [hp] at h2a; simp only [pair_fst_m, pair_snd_m, triT] at h2a
              rcases selT_cases h2a with ⟨hb1, h3a⟩ | ⟨_, hf⟩
              · obtain ⟨b1, hb1_eq⟩ := is_stem_inv hb1
                have hE0 := envSat_le (Nat.le_of_lt hlt) hE
                obtain ⟨TB1, hTB1, hDB1⟩ := eval_mach_sim hE0 (sim_den (DenMach.run hB hsv DenStack.nil)) hb1_eq
                rw [hb1_eq] at h3a; simp only [pair_fst_m, triT] at h3a
                rcases selT_cases h3a with ⟨hgoB, hck⟩ | ⟨_, hf⟩
                · have hGB := hgo ρ env _ (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m op)))) hgoB
                    (Machine.done TB1) (Machine.done tb)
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
                  have hDf : Den (ρ ++ [tc]) (Tree.fork N2 u2) t2 := Den.sym (symAt_ext hext hu2)
                  rw [hk, ← hfu] at hDf
                  have hE2 := EnvSat.cons (LayerSat.memo hDf (den_ext hext hDb) hρc hfc) hE1
                  rw [← lenT_snoc ρ tc] at hck
                  obtain ⟨T, t, hT, ht, hlo⟩ :=
                    Ops_call_k_sound hgo hck M_T M_v hE2 (sim_ext hext hST) (sim_ext hext hSv)
                  exact ⟨T, t, hT, ht, BLo_le (Nat.add_le_add_right (Nat.le_of_lt hlt) 1) T t hlo⟩
                · exact Tree.noConfusion hf
              · exact Tree.noConfusion hf
            · exact Tree.noConfusion hf
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

-- ================================================================
-- 8. Compositional Engine & Stack Soundness (`ValidStack` → Sound!)
-- ================================================================

private theorem eff_engine_step_sound {h : Tree} {hC1 : Tree → (Tree → Tree) → Tree}
    {hM : Tree → (Tree → Tree) → Tree → Tree} (hsound : SoundHandler hM)
    {fl1 : Tree} (ih : GoOk (flen fl1) (eff_engine_m h hC1 hM fl1))
    {ρ : List Tree} {env goal pf : Tree}
    (hr : selT (env_pruned_m env) Tree.leaf
      (selT (is_eff_op_m pf)
        (selT (v_is_stem_v_m (pair_snd_m (pair_fst_m pf)))
          (selT (is_stem_m (eval_goal_m fl1 env goal (pair_snd_m (pair_snd_m (pair_fst_m pf)))))
            (hM (eff_engine_c2 h hC1 hM fl1) (eff_engine_m h hC1 hM fl1)
              (Tree.fork fl1 (Tree.fork (Tree.fork env (lenT ρ))
                (Tree.fork (Tree.fork
                  (Tree.fork Tree.leaf (pair_fst_m (pair_fst_m (eval_goal_m fl1 env goal (pair_snd_m (pair_snd_m (pair_fst_m pf)))))))
                  (Tree.fork Tree.leaf (pair_snd_m (pair_fst_m (eval_goal_m fl1 env goal (pair_snd_m (pair_snd_m (pair_fst_m pf))))))))
                  (Tree.fork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf))))))
            (Tree.stem Tree.leaf))
          (hM (eff_engine_c2 h hC1 hM fl1) (eff_engine_m h hC1 hM fl1)
            (Tree.fork fl1 (Tree.fork (Tree.fork env (lenT ρ))
              (Tree.fork goal (Tree.fork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf)))))))
        (Tree.stem Tree.leaf)) = Tree.leaf) :
    GoalOk (flen fl1 + 1) ρ env goal := by
  rcases selT_cases hr with ⟨hp, _⟩ | ⟨_, hr1⟩
  · intro M_T M_v hE _ _
    exact absurd hp (env_not_pruned hE)
  · rcases selT_cases hr1 with ⟨_, hr2⟩ | ⟨_, hf⟩
    · rcases selT_cases hr2 with ⟨_, hr3⟩ | ⟨_, hh⟩
      · rcases selT_cases hr3 with ⟨heg, hh⟩ | ⟨_, hf⟩
        · obtain ⟨p, hp⟩ := is_stem_inv heg
          rw [hp] at hh; simp only [pair_fst_m, triT] at hh
          have hgd := hsound (flen fl1) (flen fl1 + 1) _ _ fl1 ρ env _ _ _ (Nat.lt_succ_self _) ih hh
          intro M_T M_v hE hST hSv
          obtain ⟨tv, vv, T, t, ep, hRT, hDT, hRt, hDt⟩ := eval_goal_sim hE hST hSv hp
          rw [ep] at hgd; simp only [pair_fst_m, pair_snd_m, triT] at hgd
          obtain ⟨T', t', hT', ht', hlo⟩ := hgd (Machine.done T) (Machine.done t) hE
            (sim_den (DenMach.done hDT)) (sim_den (DenMach.done hDt))
          have e1 : T' = T := mAdvance_det hT' (reaches_done _); subst T'
          have e2 : t' = t := mAdvance_det ht' (reaches_done _); subst t'
          exact ⟨T, t, hRT, hRt, hlo⟩
        · exact Tree.noConfusion hf
      · exact hsound (flen fl1) (flen fl1 + 1) _ _ fl1 ρ env goal _ _ (Nat.lt_succ_self _) ih hh
    · exact Tree.noConfusion hf

theorem eff_engine_sound (h : Tree) (hC1 : Tree → (Tree → Tree) → Tree)
    (hM : Tree → (Tree → Tree) → Tree → Tree) (hsound : SoundHandler hM) :
    ∀ fl, GoOk (flen fl) (eff_engine_m h hC1 hM fl) := by
  intro fl
  induction fl with
  | leaf => intro ρ env goal pf hr; exact Tree.noConfusion hr
  | stem fl1 ih => intro ρ env goal pf hr; exact eff_engine_step_sound hsound ih hr
  | fork _ fl1 _ ih => intro ρ env goal pf hr; exact eff_engine_step_sound hsound ih hr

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
      chain_h_sound Ops_pure_step_sound hs⟩
  | @pi h0 h' _ hev ih =>
    obtain ⟨c1, m, hl1, hl2, hs⟩ := ih
    have e : h' = h_pi_c1 h0 c1 m := evalsTo_det hev (h_pi_l1 h0 c1 m hl1 hl2)
    subst e
    exact ⟨h_pi_c2 h0 c1 m, h_pi_m h0 c1 m,
      h_pi_l2 h0 c1 m hl1 hl2, h_pi_l3 h0 c1 m hl1 hl2,
      chain_h_sound Ops_pi_step_sound hs⟩
  | @univ h0 h' _ hev ih =>
    obtain ⟨c1, m, hl1, hl2, hs⟩ := ih
    have e : h' = h_univ_c1 h0 c1 m := evalsTo_det hev (h_univ_l1 h0 c1 m hl1 hl2)
    subst e
    exact ⟨h_univ_c2 h0 c1 m, h_univ_m h0 c1 m,
      h_univ_l2 h0 c1 m hl1 hl2, h_univ_l3 h0 c1 m hl1 hl2,
      chain_h_sound Ops_univ_step_sound hs⟩
  | @ind h0 h' _ hev ih =>
    obtain ⟨c1, m, hl1, hl2, hs⟩ := ih
    have e : h' = h_ind_c1 h0 c1 m := evalsTo_det hev (h_ind_l1 h0 c1 m hl1 hl2)
    subst e
    exact ⟨h_ind_c2 h0 c1 m, h_ind_m h0 c1 m,
      h_ind_l2 h0 c1 m hl1 hl2, h_ind_l3 h0 c1 m hl1 hl2,
      chain_h_sound Ops_ind_step_sound hs⟩
  | @w h0 h' _ hev ih =>
    obtain ⟨c1, m, hl1, hl2, hs⟩ := ih
    have e : h' = h_w_c1 h0 c1 m := evalsTo_det hev (h_w_l1 h0 c1 m hl1 hl2)
    subst e
    exact ⟨h_w_c2 h0 c1 m, h_w_m h0 c1 m,
      h_w_l2 h0 c1 m hl1 hl2, h_w_l3 h0 c1 m hl1 hl2,
      chain_h_sound Ops_w_step_sound hs⟩

-- ================================================================
-- 9. Stack Monotonicity (`H_PURE ⊆ H_BASE ⊆ H_IND ⊆ H_FULL`)
-- ================================================================

def GoLe (f g : Tree → Tree) : Prop :=
  ∀ r, f r = Tree.leaf → g r = Tree.leaf

theorem Ops_call_k_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    {fl ctx goal k arg : Tree} :
    Ops_call_k_m g1 m1 fl ctx goal k arg = Tree.leaf →
    Ops_call_k_m g2 m2 fl ctx goal k arg = Tree.leaf := by
  intro h; unfold Ops_call_k_m at h ⊢
  rcases selT_cases h with ⟨hs, hr⟩ | ⟨_, hf⟩
  · rw [hs]; exact hle _ hr
  · exact Tree.noConfusion hf

theorem Ops_hyp_branch_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    {fl ctx goal k br env0 steps m0 : Tree} :
    Ops_hyp_branch_m g1 m1 fl ctx goal k br env0 steps m0 = Tree.leaf →
    Ops_hyp_branch_m g2 m2 fl ctx goal k br env0 steps m0 = Tree.leaf := by
  intro h; unfold Ops_hyp_branch_m at h ⊢
  generalize m_steps_env_m fl env0 Tree.leaf steps m0 = m at h ⊢
  rcases selT_cases h with ⟨hfk, h0⟩ | ⟨hfk, hck⟩
  · rw [hfk]
    rcases selT_cases h0 with ⟨h1, h2⟩ | ⟨h1, h2⟩
    · rw [h1]; rcases selT_cases h2 with ⟨h3, _⟩ | ⟨h3, h4⟩
      · rw [h3]; rfl
      · rw [selT_ne h3]; exact Ops_call_k_mono (g2 := g2) hle h4
    · rw [selT_ne h1]; rcases selT_cases h2 with ⟨h3, h4⟩ | ⟨h3, h4⟩
      · rw [h3]; exact Ops_call_k_mono (g2 := g2) hle h4
      · rw [selT_ne h3]; exact Ops_call_k_mono (g2 := g2) hle h4
  · rw [selT_ne hfk]; exact Ops_call_k_mono (g2 := g2) hle hck

theorem Ops_univ_fam_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    {fl ctx lvl A fam k : Tree} :
    Ops_univ_fam_m g1 m1 fl ctx lvl A fam k = Tree.leaf →
    Ops_univ_fam_m g2 m2 fl ctx lvl A fam k = Tree.leaf := by
  intro h; unfold Ops_univ_fam_m at h ⊢
  rcases selT_cases h with ⟨h1, h2⟩ | ⟨_, hf⟩
  · rw [Ops_call_k_mono (g2 := g2) hle h1]
    rcases selT_cases h2 with ⟨h3, h4⟩ | ⟨h3, h4⟩
    · rw [h3]; exact Ops_call_k_mono (g2 := g2) hle h4
    · rw [selT_ne h3]; exact Ops_call_k_mono (g2 := g2) hle h4
  · exact Tree.noConfusion hf

theorem Ops_univ_of_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    {fl ctx k hd tv vv : Tree} :
    Ops_univ_of_m g1 m1 fl ctx k hd tv vv = Tree.leaf →
    Ops_univ_of_m g2 m2 fl ctx k hd tv vv = Tree.leaf := by
  intro h; unfold Ops_univ_of_m at h ⊢
  rcases selT_cases h with ⟨h1, h2⟩ | ⟨_, hf⟩
  · rw [h1]; rcases selT_cases h2 with ⟨h3, h4⟩ | ⟨_, hf⟩
    · rw [h3]; exact Ops_univ_fam_mono (g2 := g2) hle h4
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem Ops_fn_call_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2)
    {fl ctx goal f A fam x steps pf_x k : Tree} :
    Ops_fn_call_m g1 m1 fl ctx goal f A fam x steps pf_x k = Tree.leaf →
    Ops_fn_call_m g2 m2 fl ctx goal f A fam x steps pf_x k = Tree.leaf := by
  intro h; unfold Ops_fn_call_m at h ⊢
  rcases selT_cases h with ⟨hwf, h1⟩ | ⟨_, hf⟩
  · rw [hwf]; rcases selT_cases h1 with ⟨hgoX, h2⟩ | ⟨_, hf⟩
    · rw [hle _ hgoX]; rcases selT_cases h2 with ⟨hs, hck⟩ | ⟨_, hf⟩
      · rw [hs]; exact Ops_call_k_mono (g2 := g2) hle hck
      · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem Ops_pure_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    Ops_pure_step_m g1 m1 fr = Tree.leaf → Ops_pure_step_m g2 m2 fr = Tree.leaf := by
  intro h; unfold Ops_pure_step_m at h ⊢
  rcases selT_cases h with ⟨hfk, h0⟩ | ⟨_, hf⟩
  · rw [hfk]
    -- Check (0)
    rcases selT_cases h0 with ⟨t0, hr⟩ | ⟨t0, h1⟩
    · rw [t0]; rcases selT_cases hr with ⟨hdg, hb⟩ | ⟨_, hf⟩
      · rw [hdg]; rcases selT_cases hb with ⟨hEq, hr1⟩ | ⟨hEq, hb1⟩
        · rw [hEq]; exact hr1
        · rw [selT_ne hEq]; rcases selT_cases hb1 with ⟨hSig, hr2⟩ | ⟨hSig, hb2⟩
          · rw [hSig]; rcases selT_cases hr2 with ⟨hvf, hr3⟩ | ⟨_, hf⟩
            · rw [hvf]; obtain ⟨c1, c2⟩ := and_inv hr3
              rw [Ops_call_k_mono (g2 := g2) hle c1, Ops_call_k_mono (g2 := g2) hle c2]; rfl
            · exact Tree.noConfusion hf
          · rw [selT_ne hSig]; exact hb2
      · exact Tree.noConfusion hf
    -- Unpack (2)
    rw [selT_ne t0]; rcases selT_cases h1 with ⟨t2, hr⟩ | ⟨t2, h2⟩
    · rw [t2]; rcases selT_cases hr with ⟨hsig, hb⟩ | ⟨hsig, hr2⟩
      · rw [hsig]; exact Ops_call_k_mono (g2 := g2) hle hb
      · rw [selT_ne hsig]; rcases selT_cases hr2 with ⟨hsnd, hb⟩ | ⟨_, hf⟩
        · rw [hsnd]; rcases selT_cases hb with ⟨hev, hck⟩ | ⟨_, hf⟩
          · rw [hev]; exact Ops_call_k_mono (g2 := g2) hle hck
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
    -- StepHyp (3)
    rw [selT_ne t2]; rcases selT_cases h2 with ⟨t3, hr⟩ | ⟨t3, h3⟩
    · rw [t3]; rcases selT_cases hr with ⟨hhp, hb⟩ | ⟨_, hf⟩
      · rw [hhp]; rcases selT_cases hb with ⟨hfk2, hb1⟩ | ⟨_, hf⟩
        · rw [hfk2]; rcases selT_cases hb1 with ⟨hd, hb2⟩ | ⟨hd, hb2⟩
          · rw [hd]; exact hb2
          · rw [selT_ne hd]; rcases selT_cases hb2 with ⟨hst, hb3⟩ | ⟨_, hf⟩
            · rw [hst]; rcases selT_cases hb3 with ⟨hnil, hb4⟩ | ⟨hnil, hb4⟩
              · rw [hnil]; exact Ops_call_k_mono (g2 := g2) hle hb4
              · rw [selT_ne hnil]; rcases selT_cases hb4 with ⟨hfk_st, hb5⟩ | ⟨_, hf⟩
                · rw [hfk_st]; rcases selT_cases hb5 with ⟨hfres, hb6⟩ | ⟨_, hf⟩
                  · rw [hfres]; rcases selT_cases hb6 with ⟨hcs, hb7⟩ | ⟨_, hf⟩
                    · rw [hcs]; obtain ⟨b1, b2⟩ := and_inv hb7
                      rw [Ops_hyp_branch_mono (g2 := g2) hle b1, Ops_hyp_branch_mono (g2 := g2) hle b2]; rfl
                    · exact Tree.noConfusion hf
                  · exact Tree.noConfusion hf
                · exact Tree.noConfusion hf
            · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- Split (4)
    rw [selT_ne t3]; rcases selT_cases h3 with ⟨t4, hr⟩ | ⟨t4, h4⟩
    · rw [t4]; rcases selT_cases hr with ⟨hnat, hr1⟩ | ⟨_, hf⟩
      · rw [hnat]; rcases selT_cases hr1 with ⟨hlt, hr2⟩ | ⟨_, hf⟩
        · rw [hlt]; rcases selT_cases hr2 with ⟨hop, hr3⟩ | ⟨_, hf⟩
          · rw [hop]; obtain ⟨c0, c12⟩ := and_inv hr3; obtain ⟨c1, c2⟩ := and_inv c12
            rw [Ops_call_k_mono (g2 := g2) hle c0, Ops_call_k_mono (g2 := g2) hle c1,
                Ops_call_k_mono (g2 := g2) hle c2]; rfl
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- SplitEq (5)
    rw [selT_ne t4]; rcases selT_cases h4 with ⟨t5, hr⟩ | ⟨t5, h5⟩
    · rw [t5]; rcases selT_cases hr with ⟨ha1, hr1⟩ | ⟨_, hf⟩
      · rw [ha1]; rcases selT_cases hr1 with ⟨hb1, hr2⟩ | ⟨_, hf⟩
        · rw [hb1]; rcases selT_cases hr2 with ⟨ha2, hr3⟩ | ⟨_, hf⟩
          · rw [ha2]; rcases selT_cases hr3 with ⟨hb2, hr4⟩ | ⟨_, hf⟩
            · rw [hb2]; obtain ⟨c1, c2⟩ := and_inv hr4
              rw [Ops_call_k_mono (g2 := g2) hle c1, Ops_call_k_mono (g2 := g2) hle c2]; rfl
            · exact Tree.noConfusion hf
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    -- Cut (6)
    rw [selT_ne t5]; rcases selT_cases h5 with ⟨t6, hr⟩ | ⟨t6, h6⟩
    · rw [t6]; rcases selT_cases hr with ⟨hgoC, hck⟩ | ⟨_, hf⟩
      · rw [hle _ hgoC]; exact Ops_call_k_mono (g2 := g2) hle hck
      · exact Tree.noConfusion hf
    -- StepGoal (7)
    rw [selT_ne t6]; rcases selT_cases h6 with ⟨t7, hr⟩ | ⟨_, hf⟩
    · rw [t7]; exact Ops_call_k_mono (g2 := g2) hle hr
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem Ops_univ_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    Ops_univ_step_m g1 m1 fr = Tree.leaf → Ops_univ_step_m g2 m2 fr = Tree.leaf := by
  intro h; unfold Ops_univ_step_m at h ⊢
  rcases selT_cases h with ⟨hchk, h0⟩ | ⟨_, hf⟩
  · rw [hchk]; rcases selT_cases h0 with ⟨hdg, h1⟩ | ⟨_, hf⟩
    · rw [hdg]; rcases selT_cases h1 with ⟨habs, hr⟩ | ⟨habs, h2⟩
      · rw [habs]; exact hr
      · rw [selT_ne habs]; rcases selT_cases h2 with ⟨hu, h3⟩ | ⟨_, hf⟩
        · rw [hu]; rcases selT_cases h3 with ⟨hsym, hr⟩ | ⟨hsym, h4⟩
          · rw [hsym]; exact hr
          · rw [selT_ne hsym]; rcases selT_cases h4 with ⟨heq, hr⟩ | ⟨heq, h5⟩
            · rw [heq]; exact hr
            · rw [selT_ne heq]; rcases selT_cases h5 with ⟨hsig, hr⟩ | ⟨hsig, h6⟩
              · rw [hsig]; exact Ops_univ_fam_mono (g2 := g2) hle hr
              · rw [selT_ne hsig]; exact h6
        · exact Tree.noConfusion hf
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem Ops_pi_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    Ops_pi_step_m g1 m1 fr = Tree.leaf → Ops_pi_step_m g2 m2 fr = Tree.leaf := by
  intro h; unfold Ops_pi_step_m at h ⊢
  rcases selT_cases h with ⟨hfk, h0⟩ | ⟨_, hf⟩
  · rw [hfk]; rcases selT_cases h0 with ⟨t0, hr⟩ | ⟨t0, h1⟩
    · rw [t0]; rcases selT_cases hr with ⟨hdg, hb⟩ | ⟨_, hf⟩
      · rw [hdg]; rcases selT_cases hb with ⟨hpi, hck⟩ | ⟨hpi, huof⟩
        · rw [hpi]; exact Ops_call_k_mono (g2 := g2) hle hck
        · rw [selT_ne hpi]; exact Ops_univ_of_mono (g2 := g2) hle huof
      · exact Tree.noConfusion hf
    · rw [selT_ne t0]; rcases selT_cases h1 with ⟨t1, hr⟩ | ⟨_, hf⟩
      · rw [t1]; rcases selT_cases hr with ⟨hfc, hb⟩ | ⟨_, hf⟩
        · rw [hfc]; rcases selT_cases hb with ⟨hhit, hcf⟩ | ⟨_, hf⟩
          · rw [hhit]; exact Ops_fn_call_mono (g2 := g2) hle hcf
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem Ops_ind_step_mono {g1 g2 : Tree} {m1 m2 : Tree → Tree} (hle : GoLe m1 m2) (fr : Tree) :
    Ops_ind_step_m g1 m1 fr = Tree.leaf → Ops_ind_step_m g2 m2 fr = Tree.leaf := by
  intro h; unfold Ops_ind_step_m at h ⊢
  rcases selT_cases h with ⟨hfk, h0⟩ | ⟨_, hf⟩
  · rw [hfk]; rcases selT_cases h0 with ⟨t0, hr⟩ | ⟨t0, h1⟩
    · rw [t0]; rcases selT_cases hr with ⟨hdg, hb⟩ | ⟨_, hf⟩
      · rw [hdg]; rcases selT_cases hb with ⟨hfix, hb1⟩ | ⟨_, hf⟩
        · rw [hfix]; rcases selT_cases hb1 with ⟨hpi, hck⟩ | ⟨_, hf⟩
          · rw [hpi]; exact Ops_call_k_mono (g2 := g2) hle hck
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
    · rw [selT_ne t0]; rcases selT_cases h1 with ⟨t1, hr⟩ | ⟨_, hf⟩
      · rw [t1]; rcases selT_cases hr with ⟨hhit, hb1⟩ | ⟨_, hf⟩
        · rw [hhit]; rcases selT_cases hb1 with ⟨hwf, hb2⟩ | ⟨_, hf⟩
          · rw [hwf]; rcases selT_cases hb2 with ⟨hsub, hcf⟩ | ⟨_, hf⟩
            · rw [hsub]; exact Ops_fn_call_mono (g2 := g2) hle hcf
            · exact Tree.noConfusion hf
          · exact Tree.noConfusion hf
        · exact Tree.noConfusion hf
      · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

private theorem eff_engine_mono_step
    {m1 m2 : Tree → (Tree → Tree) → Tree → Tree}
    {g1 g2 : Tree} {f1 f2 : Tree → Tree} {fr1 fr2 : Tree}
    (hstep : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 →
      ∀ fr, m1 g1 f1 fr = Tree.leaf → m2 g2 f2 fr = Tree.leaf)
    (ih : GoLe f1 f2) {fl1 r : Tree}
    (h : selT (env_pruned_m (pair_fst_m (pair_fst_m r))) Tree.leaf
      (selT (is_eff_op_m (pair_snd_m (pair_snd_m r)))
        (selT (v_is_stem_v_m (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m r)))))
          (selT (is_stem_m (eval_goal_m fl1 (pair_fst_m (pair_fst_m r)) (pair_fst_m (pair_snd_m r))
              (pair_snd_m (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m r)))))))
            (m1 g1 f1 fr1) (Tree.stem Tree.leaf))
          (m1 g1 f1 fr2))
        (Tree.stem Tree.leaf)) = Tree.leaf) :
    selT (env_pruned_m (pair_fst_m (pair_fst_m r))) Tree.leaf
      (selT (is_eff_op_m (pair_snd_m (pair_snd_m r)))
        (selT (v_is_stem_v_m (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m r)))))
          (selT (is_stem_m (eval_goal_m fl1 (pair_fst_m (pair_fst_m r)) (pair_fst_m (pair_snd_m r))
              (pair_snd_m (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m r)))))))
            (m2 g2 f2 fr1) (Tree.stem Tree.leaf))
          (m2 g2 f2 fr2))
        (Tree.stem Tree.leaf)) = Tree.leaf := by
  rcases selT_cases h with ⟨hp, _⟩ | ⟨hp, h1⟩
  · rw [hp]; rfl
  · rw [selT_ne hp]
    rcases selT_cases h1 with ⟨hop, h2⟩ | ⟨_, hf⟩
    · rw [hop]
      rcases selT_cases h2 with ⟨hchk, h3⟩ | ⟨hchk, hm⟩
      · rw [hchk]
        rcases selT_cases h3 with ⟨heg, hm⟩ | ⟨_, hf⟩
        · rw [heg]; exact hstep g1 g2 f1 f2 ih _ hm
        · exact Tree.noConfusion hf
      · rw [selT_ne hchk]; exact hstep g1 g2 f1 f2 ih _ hm
    · exact Tree.noConfusion hf

theorem eff_engine_mono (h1 h2 : Tree)
    (c1 c2 : Tree → (Tree → Tree) → Tree)
    (m1 m2 : Tree → (Tree → Tree) → Tree → Tree)
    (hstep : ∀ g1 g2 (f1 f2 : Tree → Tree), GoLe f1 f2 →
      ∀ fr, m1 g1 f1 fr = Tree.leaf → m2 g2 f2 fr = Tree.leaf) :
    ∀ fl, GoLe (eff_engine_m h1 c1 m1 fl) (eff_engine_m h2 c2 m2 fl) := by
  intro fl
  induction fl with
  | leaf => intro r h; exact Tree.noConfusion h
  | stem fl1 ih => intro r h; exact eff_engine_mono_step hstep ih h
  | fork _ fl1 _ ih => intro r h; exact eff_engine_mono_step hstep ih h

theorem H_PURE_le_H_BASE (g1 g2 : Tree) (f1 f2 : Tree → Tree) (hle : GoLe f1 f2) (fr : Tree)
    (h : H_PURE_m g1 f1 fr = Tree.leaf) : H_BASE_m g2 f2 fr = Tree.leaf := by
  unfold H_PURE_m at h; unfold H_BASE_m H_PURE_m
  rcases selT_cases h with ⟨h1, _⟩ | ⟨_, hf⟩
  · refine selT_or_right _ (selT_or_right _ ?_)
    rw [Ops_pure_step_mono hle fr h1]; rfl
  · exact Tree.noConfusion hf

theorem H_BASE_le_H_IND (g1 g2 : Tree) (f1 f2 : Tree → Tree) (hle : GoLe f1 f2) (fr : Tree)
    (h : H_BASE_m g1 f1 fr = Tree.leaf) : H_IND_m g2 f2 fr = Tree.leaf := by
  unfold H_BASE_m at h; unfold H_IND_m H_BASE_m
  refine selT_or_right _ ?_
  rcases selT_cases h with ⟨h1, _⟩ | ⟨_, h2⟩
  · rw [Ops_pi_step_mono hle fr h1]; rfl
  · refine selT_or_right _ ?_
    rcases selT_cases h2 with ⟨h3, _⟩ | ⟨_, h4⟩
    · rw [Ops_univ_step_mono hle fr h3]; rfl
    · refine selT_or_right _ ?_
      unfold H_PURE_m at h4 ⊢
      rcases selT_cases h4 with ⟨h5, _⟩ | ⟨_, hf⟩
      · rw [Ops_pure_step_mono hle fr h5]; rfl
      · exact Tree.noConfusion hf

theorem H_IND_le_H_FULL (g1 g2 : Tree) (f1 f2 : Tree → Tree) (hle : GoLe f1 f2) (fr : Tree)
    (h : H_IND_m g1 f1 fr = Tree.leaf) : H_FULL_m g2 f2 fr = Tree.leaf := by
  unfold H_IND_m at h; unfold H_FULL_m H_IND_m
  refine selT_or_right _ ?_
  rcases selT_cases h with ⟨h1, _⟩ | ⟨_, h2⟩
  · rw [Ops_ind_step_mono hle fr h1]; rfl
  · exact selT_or_right _ (by
      have h3 := H_BASE_le_H_IND g1 g2 f1 f2 hle fr h2
      unfold H_IND_m at h3
      -- Directly reuse the BASE mono proof:
      unfold H_BASE_m at h2 ⊢
      rcases selT_cases h2 with ⟨ha, _⟩ | ⟨_, hb⟩
      · rw [Ops_pi_step_mono hle fr ha]; rfl
      · refine selT_or_right _ ?_
        rcases selT_cases hb with ⟨hc, _⟩ | ⟨_, hd⟩
        · rw [Ops_univ_step_mono hle fr hc]; rfl
        · refine selT_or_right _ ?_
          unfold H_PURE_m at hd ⊢
          rcases selT_cases hd with ⟨he, _⟩ | ⟨_, hf⟩
          · rw [Ops_pure_step_mono hle fr he]; rfl
          · exact Tree.noConfusion hf)

end DispCore
