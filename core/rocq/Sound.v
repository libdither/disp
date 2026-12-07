(*
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Modular Handler Soundness (Rocq 9)
  ============================================================================================
  100% constructive mirror of `core/lean/Sound.lean` (zero axioms).
  Each of the 5 effect handlers (`Ops.pure_step`, `Ops.univ_step`, `Ops.pi_step`,
  `Ops.ind_step`, `Ops.w_step`) is proved sound INDEPENDENTLY (`SoundHandler`),
  composed via `chain_h_sound` and lifted through `eff_engine_sound`
  to EVERY valid handler stack (`ValidStack h`).
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Model.
Import KernelTree KernelLift.
Open Scope list_scope.
Strategy opaque [
  v_wf_m resolve_head_m deep_resolve_m v_subterm_eq_m check_eq_go_m
  m_steps_env_go_m m_steps_env_m eval_mach_m eval_goal_m done_goal_m
  Ty_wait_dat_m Ty_wait_pair_m Ty_univ_level_m Ty_is_pred_m Ty_assume_m
  env_lookup_tagged_m env_has_pair_m env_has_eq_m env_has_neq_m env_w_desc_m env_pruned_m
  assume_eq_pair_m is_fix_val_m is_opaque_sym_m v_is_opaque_m v_k_shaped_m
].

Local Notation N1  := (TFork TLeaf TLeaf).
Local Notation N2  := (TFork TLeaf (TFork TLeaf TLeaf)).
Local Notation N3  := (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))).
Local Notation N4  := (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf)))).
Local Notation N5  := (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))))).
Local Notation N6  := (TFork TLeaf N5).
Local Notation N7  := (TFork TLeaf N6).
Local Notation N8  := (TFork TLeaf N7).
Local Notation N9  := (TFork TLeaf N8).
Local Notation N10 := (TFork TLeaf N9).
Local Notation N11 := (TFork TLeaf N10).
Local Notation N12 := (TFork TLeaf N11).
Local Notation N13 := (TFork TLeaf N12).
Local Notation N14 := (TFork TLeaf N13).
Local Notation N15 := (TFork TLeaf N14).

Ltac cbn_p := cbn [pair_fst_m pair_snd_m triT].
Ltac cbn_p_in H := cbn [pair_fst_m pair_snd_m triT] in H.
Ltac sel_hyp_ h hr := let hc := fresh "_hc" in destruct (selT_cases h) as [[hc hr] | [hc hr]]; clear h.
Ltac sel_goal_ := let hc := fresh "_hc" in sel_goal hc.

Lemma selT_ne {c a b : Tree} (h : c <> TLeaf) : selT c a b = b.
Proof. destruct c; [exfalso; exact (h eq_refl) | reflexivity | reflexivity]. Qed.

Lemma selT_or_right (c : Tree) {b : Tree} (hb : b = TLeaf) :
  selT c TLeaf b = TLeaf.
Proof. subst b. destruct c; reflexivity. Qed.

Lemma le_of_lt_n {m n : nat} (h : m < n) : m <= n.
Proof. exact (nat_le_trans _ _ _ (le_S _ _ (le_n m)) h). Qed.

Lemma le_S_both {m n : nat} (h : m <= n) : S m <= S n.
Proof. exact (le_n_S _ _ h). Qed.

Lemma nat_not_lt_zero {n : nat} (h : n < 0) : False.
Proof. inversion h. Qed.

(* ================================================================ *)
(* 1. Fuel, Goal Soundness, and Handler Soundness Interfaces        *)
(* ================================================================ *)

Fixpoint flen (f : Tree) : nat :=
  match f with
  | TLeaf => 0
  | TStem x => S (flen x)
  | TFork _ x => S (flen x)
  end.

Definition GoalOk (N : nat) (rho : list Tree) (env : Tree) (goal : Tree) : Prop :=
  forall M_T M_v,
    EnvSat rho N env ->
    Sim rho (pair_fst_m goal) M_T ->
    Sim rho (pair_snd_m goal) M_v ->
    exists T t, Reaches M_T T /\ Reaches M_v t /\ BLo (S N) T t.

Definition GoOk (N : nat) (goM : Tree -> Tree) : Prop :=
  forall rho env goal pf,
    goM (TFork (TFork env (lenT rho)) (TFork goal pf)) = TLeaf ->
    GoalOk N rho env goal.

Definition SoundHandler (hM : Tree -> (Tree -> Tree) -> Tree -> Tree) : Prop :=
  forall N0 N go goM fl1 rho env goal op k,
    N0 < N ->
    GoOk N0 goM ->
    hM go goM (TFork fl1 (TFork (TFork env (lenT rho)) (TFork goal (TFork op k)))) = TLeaf ->
    GoalOk N rho env goal.

Theorem h_fail_sound : SoundHandler h_fail_m.
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h. discriminate h.
Qed.

Theorem chain_h_sound {stepM nextM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hs : SoundHandler stepM) (hn : SoundHandler nextM) :
  SoundHandler (fun go goM fr => selT (stepM go goM fr) TLeaf (nextM go goM fr)).
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  sel_hyp h h1 h2.
  - exact (hs N0 N go goM fl1 rho env goal op k hlt hgo h1).
  - exact (hn N0 N go goM fl1 rho env goal op k hlt hgo h2).
Qed.

Lemma sim_done_inv {rho : list Tree} {v : Tree} {M : Machine}
  (h : Sim rho (TFork TLeaf v) M) :
  exists t, Reaches M t /\ Den rho v t.
Proof.
  destruct h as [M' [hd hr]].
  inversion hd as [v0 t hD | |]; subst.
  exists t. split; [exact (hr t (reaches_done t)) | exact hD].
Qed.

Lemma done_goal_sim {rho : list Tree} {goal p : Tree} {M_T M_v : Machine}
  (hST : Sim rho (pair_fst_m goal) M_T) (hSv : Sim rho (pair_snd_m goal) M_v)
  (h : done_goal_m goal = TStem p) :
  exists tv vv T t, p = TFork tv vv /\ Reaches M_T T /\ Den rho tv T /\ Reaches M_v t /\ Den rho vv t.
Proof.
  destruct (done_goal_inv h) as [tv [vv [ep [eg1 eg2]]]].
  rewrite eg1 in hST. rewrite eg2 in hSv.
  destruct (sim_done_inv hST) as [T [hRT hDT]].
  destruct (sim_done_inv hSv) as [t [hRt hDt]].
  exists tv, vv, T, t. repeat split; assumption.
Qed.

(* ================================================================ *)
(* 2. Shared Handler Helpers                                        *)
(* ================================================================ *)

Lemma Ops_call_k_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree} {fl env goal k arg : Tree} {rho : list Tree}
  (hgo : GoOk N0 goM)
  (h : Ops_call_k_m go goM fl (TFork env (lenT rho)) goal k arg = TLeaf) :
  GoalOk N0 rho env goal.
Proof.
  unfold Ops_call_k_m in h.
  sel_hyp_ h hreq; [exact (hgo rho env goal _ hreq) | discriminate hreq].
Qed.

Lemma Ops_hyp_branch_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env_c env0 goal k br_arg steps m0 : Tree} {rho : list Tree}
  (hgo : GoOk N0 goM) (hE : EnvSat rho N0 env0) (hI : InvSim rho m0)
  (h : Ops_hyp_branch_m go goM fl (TFork env_c (lenT rho)) goal k br_arg env0 steps m0 = TLeaf) :
  GoalOk N0 rho env0 goal.
Proof.
  unfold Ops_hyp_branch_m in h. cbn_p_in h.
  pose proof (m_steps_env_inv (fl := fl) hE steps hI) as hI1.
  generalize dependent (m_steps_env_m fl env0 TLeaf steps m0). intros m h hI1.
  sel_hyp h hfk h0; [| exact (Ops_call_k_sound hgo h0)].
  destruct (is_fork_inv hfk) as [t0 [d0 ->]]. cbn_p_in h0.
  sel_hyp h0 hd hres.
  - pose proof (tree_eq_inv _ _ hd) as ->.
    sel_hyp hres hfls hck; [| exact (Ops_call_k_sound hgo hck)].
    destruct hI1 as [hhalt | [M' [hdm hr]]]; [discriminate hhalt |].
    inversion hdm as [vv0 tv0 hrv | |]; subst.
    pose proof (resolve_sound hE (natToTree 16) hrv) as hrv'.
    rewrite (tree_eq_inv _ _ hfls) in hrv'.
    pose proof (den_conc_inv hrv') as ht'.
    pose proof (mAdvance_det _ _ _ hr (reaches_done _)) as e3.
    rewrite ht' in e3. discriminate e3.
  - sel_hyp hres hst h2; [| exact (Ops_call_k_sound hgo h2)].
    pose proof (tree_eq_inv _ _ hst) as ->.
    assert (hE1 : EnvSat rho N0
        (selT (is_leaf_m (pair_snd_m (pair_snd_m d0)))
          (learn_stuck_m env0 (pair_fst_m d0) (pair_fst_m (pair_snd_m d0))) env0)).
    { sel_goal hnil; [| exact hE].
      destruct hI1 as [hhalt | [M' [hdm hr]]].
      - unfold t_m_halt in hhalt. injection hhalt as hp.
        rewrite hp in hnil. discriminate hnil.
      - inversion hdm as [| | q w st tq tw fs hq hw hst0]; subst.
        cbn_p_in hnil. pose proof (is_leaf_inv hnil) as es.
        rewrite es in hst0. inversion hst0; subst.
        exact (learn_stuck_sound hE hq hw hr). }
    intros M_T M_v _ hST hSv.
    exact (Ops_call_k_sound hgo h2 M_T M_v hE1 hST hSv).
Qed.

Lemma Ops_univ_fam_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env A fam k_cont TA TF : Tree} {rho : list Tree} {k : nat}
  (hgo : GoOk N0 goM) (hE : EnvSat rho N0 env) (hA : Den rho A TA) (hF : Den rho fam TF)
  (h : Ops_univ_fam_m go goM fl (TFork env (lenT rho)) (natToTree k) A fam k_cont = TLeaf) :
  exists PA, TySem k TA PA /\
    (forall a, PA a -> exists B, EvalsTo TF a B) /\
    (forall a B, PA a -> EvalsTo TF a B -> exists Q, TySem k B Q).
Proof.
  unfold Ops_univ_fam_m in h. cbn_p_in h.
  sel_hyp h hgoA hrest; [| discriminate hrest].
  destruct (Ops_call_k_sound hgo hgoA (MDone (tUniv k)) (MDone TA)
      hE (sim_den (DMDone _ (DConc _ _))) (sim_den (DMDone _ hA)))
    as [Tu [TA' [hTu [hTA' hloA]]]].
  pose proof (mAdvance_det _ _ _ hTu (reaches_done _)) as ->.
  pose proof (mAdvance_det _ _ _ hTA' (reaches_done _)) as ->.
  destruct (BLo_univ_inv _ _ _ hloA) as [PA hPA].
  exists PA. repeat split; [exact hPA | |].
  - intros a ha.
    sel_hyp hrest hk hgoB.
    + destruct (v_k_shaped_sound hk hF) as [TB [-> hTB]].
      exists TB. exact (evals_K TB a).
    + assert (hE1 : EnvSat (rho ++ a :: nil) N0 (Ty_assume_m env A (lenT rho))).
      { exact (Ty_assume_sound (envSat_ext (ext_app rho (a :: nil)) hE) (symAt_len rho a nil)
          (den_ext (ext_app rho (a :: nil)) hA) (proj2 (bridge (S N0) k TA PA hPA a) ha)). }
      rewrite <- (lenT_snoc rho a) in hgoB.
      destruct (Ops_call_k_sound hgo hgoB (MDone (tUniv k)) (MRun TF a nil)
          hE1 (sim_den (DMDone _ (DConc _ _)))
          (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hF) (DSym _ (symAt_len rho a nil)) (DSNil _))))
        as [_ [B [_ [hB _]]]].
      exists B. exact hB.
  - intros a B ha hFB.
    sel_hyp hrest hk hgoB.
    + destruct (v_k_shaped_sound hk hF) as [TB [-> hTB]].
      pose proof (evalsTo_det _ _ _ _ hFB (evals_K TB a)) as ->.
      destruct (Ops_call_k_sound hgo hgoB (MDone (tUniv k)) (MDone TB)
          hE (sim_den (DMDone _ (DConc _ _))) (sim_den (DMDone _ hTB)))
        as [Tu2 [TB' [hTu2 [hTB' hloB]]]].
      pose proof (mAdvance_det _ _ _ hTu2 (reaches_done _)) as ->.
      pose proof (mAdvance_det _ _ _ hTB' (reaches_done _)) as ->.
      exact (BLo_univ_inv _ _ _ hloB).
    + assert (hE1 : EnvSat (rho ++ a :: nil) N0 (Ty_assume_m env A (lenT rho))).
      { exact (Ty_assume_sound (envSat_ext (ext_app rho (a :: nil)) hE) (symAt_len rho a nil)
          (den_ext (ext_app rho (a :: nil)) hA) (proj2 (bridge (S N0) k TA PA hPA a) ha)). }
      rewrite <- (lenT_snoc rho a) in hgoB.
      destruct (Ops_call_k_sound hgo hgoB (MDone (tUniv k)) (MRun TF a nil)
          hE1 (sim_den (DMDone _ (DConc _ _)))
          (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hF) (DSym _ (symAt_len rho a nil)) (DSNil _))))
        as [Tu2 [B' [hTu2 [hB' hloB]]]].
      pose proof (mAdvance_det _ _ _ hTu2 (reaches_done _)) as ->.
      pose proof (evalsTo_det _ _ _ _ hB' hFB) as ->.
      exact (BLo_univ_inv _ _ _ hloB).
Qed.

Lemma Ops_univ_of_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env k_cont hd tv vv T t : Tree} {rho : list Tree}
  (hgo : GoOk N0 goM) (hE : EnvSat rho N0 env) (hDT : Den rho tv T) (hDt : Den rho vv t)
  (h : Ops_univ_of_m go goM fl (TFork env (lenT rho)) k_cont hd tv vv = TLeaf) :
  exists k0 TA TF PA, T = tUniv k0 /\
    t = TFork (TStem hd) (TFork TLeaf (TFork TA TF)) /\
    TySem k0 TA PA /\
    (forall a, PA a -> exists B, EvalsTo TF a B) /\
    (forall a B, PA a -> EvalsTo TF a B -> exists Q, TySem k0 B Q).
Proof.
  unfold Ops_univ_of_m in h. cbn_p_in h.
  sel_hyp h hu h1; [| discriminate h1].
  destruct (is_stem_inv hu) as [lvl hlvl].
  destruct (Ty_univ_level_sound hE hlvl hDT) as [k0 [-> eT]].
  sel_hyp h1 hp hfam; [| discriminate hfam].
  destruct (is_stem_inv hp) as [p hp_eq].
  destruct (Ty_wait_pair_sound hE hp_eq hDt) as [va [vf [TA [TF [ep [et [hA hF]]]]]]].
  rewrite hlvl, hp_eq, ep in hfam. cbn_p_in hfam.
  destruct (Ops_univ_fam_sound hgo hE hA hF hfam) as [PA [hPA [htot hB]]].
  exists k0, TA, TF, PA. repeat split; assumption.
Qed.

Lemma Ops_fn_call_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal f A fam x steps pf_x k tf TA TF : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM) (hE : EnvSat rho N env)
  (hf : Den rho f tf) (hA : Den rho A TA) (hF : Den rho fam TF)
  (hcall : forall tx, Den rho x tx -> BLo N TA tx -> forall B, EvalsTo TF tx B ->
    exists y, EvalsTo tf tx y /\ BUp N B y)
  (h : Ops_fn_call_m go goM fl (TFork env (lenT rho)) goal f A fam x steps pf_x k = TLeaf) :
  GoalOk N rho env goal.
Proof.
  unfold Ops_fn_call_m in h. cbn_p_in h.
  sel_hyp h hwf h1; [| discriminate h1].
  destruct (v_wf_den _ _ hwf) as [tx hx].
  sel_hyp h1 hgoX hrest; [| discriminate hrest].
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  destruct (hgo rho env _ pf_x hgoX (MDone TA) (MDone tx)
      hE0 (sim_den (DMDone _ hA)) (sim_den (DMDone _ hx)))
    as [TA' [tx' [hTA' [htx' hloX]]]].
  pose proof (mAdvance_det _ _ _ hTA' (reaches_done _)) as ->.
  pose proof (mAdvance_det _ _ _ htx' (reaches_done _)) as ->.
  sel_hyp hrest hstem hck; [| discriminate hck].
  destruct (is_stem_inv hstem) as [rv hrv].
  destruct (eval_mach_sim hE0 (sim_den (DMRun _ hF hx (DSNil _))) hrv) as [B [hFB hB]].
  destruct (hcall tx hx (BLo_le _ _ hlt TA tx hloX) B hFB) as [y [hfy hBy]].
  assert (hE1 : EnvSat (rho ++ y :: nil) N0 (Ty_assume_m env rv (lenT rho))).
  { exact (Ty_assume_sound (envSat_ext (ext_app rho (y :: nil)) hE0) (symAt_len rho y nil)
      (den_ext (ext_app rho (y :: nil)) hB) (BUp_le _ _ hlt B y hBy)). }
  assert (hE2 : EnvSat (rho ++ y :: nil) N0
      (TFork (TFork (natToTree 9) (TFork (TFork f x) (lenT rho))) (Ty_assume_m env rv (lenT rho)))).
  { exact (ESCons _ (LSMemo _ _ (den_ext (ext_app rho (y :: nil)) hf)
      (den_ext (ext_app rho (y :: nil)) hx) (symAt_len rho y nil) hfy) hE1). }
  rewrite hrv in hck. cbn_p_in hck. rewrite <- (lenT_snoc rho y) in hck.
  intros M_T M_v _ hST hSv.
  destruct (Ops_call_k_sound hgo hck M_T M_v hE2
      (sim_ext (ext_app rho (y :: nil)) hST) (sim_ext (ext_app rho (y :: nil)) hSv))
    as [T [t [hT [ht hlo]]]].
  exists T, t. repeat split; [exact hT | exact ht | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

(* ================================================================ *)
(* 3. Handler 1: `Ops.pure_step`                                    *)
(* ================================================================ *)

Theorem Ops_pure_step_sound : SoundHandler Ops_pure_step_m.
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  unfold Ops_pure_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  (* ProofOp.Check (0) *)
  sel_hyp_ h0 h1.
  { intros M_T M_v hE hST hSv.
    sel_hyp h1 hdg hbody; [| discriminate hbody].
    destruct (is_stem_inv hdg) as [p hp].
    destruct (done_goal_sim hST hSv hp) as [tv [vv [T [t [ep [hRT [hDT [hRt hDt]]]]]]]].
    rewrite hp, ep in hbody. cbn_p_in hbody.
    (* Eq_h *)
    sel_hyp hbody heq_p hEq.
    - destruct (is_stem_inv heq_p) as [ab hab].
      destruct (Ty_wait_pair_sound hE hab hDT) as [va [vb [ta [tb [eab [eT [ha hb]]]]]]].
      rewrite hab, eab in hEq. cbn_p_in hEq.
      sel_hyp hEq hlf hceq; [| discriminate hceq].
      pose proof (v_is_leaf_sound hlf hDt) as ->.
      pose proof (proj1 (check_eq_sound hE fl1 ha hb) (tree_eq_inv _ _ hceq)) as <-.
      rewrite eT in hRT.
      exists (tEq ta ta), TLeaf. repeat split; [exact hRT | exact hRt |].
      apply BLo_of_LoK. rewrite tyKind_eq. split; reflexivity.
    - (* Sigma_h *)
      sel_hyp hEq hsig_p hSig.
      + destruct (is_stem_inv hsig_p) as [af haf].
        destruct (Ty_wait_pair_sound hE haf hDT) as [va [vf [TA [TF [eaf [eT [hA hF]]]]]]].
        rewrite haf, eaf in hSig. cbn_p_in hSig.
        sel_hyp hSig hvf hrest; [| discriminate hrest].
        destruct (v_is_fork_sound hvf hDt) as [v1 [v2 [et [hv1 hv2]]]].
        sel_hyp hrest hgo1 hgo2; [| discriminate hgo2].
        pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
        destruct (Ops_call_k_sound hgo hgo1 (MDone TA) (MDone v1)
            hE0 (sim_den (DMDone _ hA)) (sim_den (DMDone _ hv1)))
          as [TA' [v1' [hTA' [hv1' hlo1]]]].
        pose proof (mAdvance_det _ _ _ hTA' (reaches_done _)) as ->.
        pose proof (mAdvance_det _ _ _ hv1' (reaches_done _)) as ->.
        destruct (Ops_call_k_sound hgo hgo2 (MRun TF v1 nil) (MDone v2)
            hE0 (sim_den (DMRun _ hF hv1 (DSNil _))) (sim_den (DMDone _ hv2)))
          as [B [v2' [hB [hv2' hlo2]]]].
        pose proof (mAdvance_det _ _ _ hv2' (reaches_done _)) as ->.
        rewrite eT in hRT. rewrite et in hRt.
        exists (tSigma TA TF), (TFork v1 v2). repeat split; [exact hRT | exact hRt |].
        apply (BLo_le _ _ (le_S_both hlt)).
        apply BLo_of_LoK. rewrite tyKind_sigma.
        exists v1, v2. repeat split; [exact hlo1 | exists B; split; [exact hB | exact hlo2]].
      + (* Raw predicate *)
        sel_hyp hSig hpred_b hP; [| discriminate hP].
        pose proof (Ty_is_pred_sound (fl := natToTree 8) hpred_b hDT) as hp_shape.
        assert (hev : EvalsTo T t tTrue).
        { sel_hyp hP hk hP1.
          - destruct (and_inv hk) as [hks hr].
            destruct (v_k_shaped_sound hks hDT) as [w [-> hw]].
            rewrite (tree_eq_inv _ _ hr) in hw. pose proof (den_conc_inv hw) as ->.
            exact (K_eval_true t).
          - sel_hyp hP1 hhy hP2.
            + destruct (and_inv hhy) as [hsym hhp].
              destruct (v_is_sym_inv hsym) as [u ->].
              destruct (has_pair_sat hE hhp ltac:(discriminate)) as [l [hlay [ht [hk1 hk2]]]].
              destruct (layer_inv3 hlay ht) as [u0 [P0 [t0 [tP0 [-> [hu0 [hP0 hev']]]]]]].
              cbn_p_in hk1. cbn_p_in hk2. subst u0 P0.
              pose proof (den_sym_inv hDt) as hDts. rewrite hu0 in hDts. injection hDts as <-.
              rewrite (den_det hDT hP0). exact hev'.
            + sel_hyp hP2 hstem hrv_eq; [| discriminate hrv_eq].
              destruct (is_stem_inv hstem) as [rv hrv].
              destruct (eval_mach_sim hE (sim_den (DMRun _ hDT hDt (DSNil _))) hrv) as [r [hRr hDr]].
              rewrite hrv in hrv_eq. cbn_p_in hrv_eq.
              rewrite (tree_eq_inv _ _ hrv_eq) in hDr. pose proof (den_conc_inv hDr) as ->.
              exact hRr. }
        exists T, t. repeat split; [exact hRT | exact hRt |].
        apply BLo_of_LoK. rewrite (tyKind_pred T hp_shape). exact hev. }
  (* ProofOp.Unpack (2) *)
  sel_hyp_ h1 h2.
  { intros M_T M_v hE hST hSv.
    sel_hyp h2 hhit hbody.
    - (* Sigma unpack *)
      destruct (is_stem_inv hhit) as [p hp].
      destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
      destruct (layer_inv4 hlay ht) as [u0 [A [fam [tu [TA [TF [-> [hu0 [hA [hF [v1 [v2 [-> [hv1 hv2]]]]]]]]]]]]]].
      cbn_p_in hk. cbn_p_in hpp. subst u0 p.
      rewrite hp in hbody. cbn_p_in hbody.
      pose proof (ext_app rho (v1 :: v2 :: nil)) as hex.
      pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
      assert (hE1 : EnvSat (rho ++ v1 :: v2 :: nil) N0 (Ty_assume_m env A (lenT rho))).
      { exact (Ty_assume_sound (envSat_ext hex hE0) (symAt_len rho v1 (v2 :: nil))
          (den_ext hex hA) (BUp_le _ _ hlt TA v1 hv1)). }
      assert (hE2 : EnvSat (rho ++ v1 :: v2 :: nil) N0
          (selT (is_stem_m (eval_mach_m fl1 (Ty_assume_m env A (lenT rho)) (pair_snd_m (pair_snd_m op))
              (TFork N1 (TFork fam (TFork (TFork N2 (lenT rho)) TLeaf)))))
            (Ty_assume_m (Ty_assume_m env A (lenT rho))
              (pair_fst_m (eval_mach_m fl1 (Ty_assume_m env A (lenT rho)) (pair_snd_m (pair_snd_m op))
                (TFork N1 (TFork fam (TFork (TFork N2 (lenT rho)) TLeaf)))))
              (TFork TLeaf (lenT rho)))
            (TFork (TFork (natToTree 15) (TFork (TFork TLeaf (lenT rho)) (TFork fam (TFork N2 (lenT rho)))))
              (Ty_assume_m env A (lenT rho))))).
      { sel_goal hs.
        - destruct (is_stem_inv hs) as [bv hbv].
          destruct (eval_mach_sim hE1
              (sim_den (DMRun _ (den_ext hex hF) (DSym _ (symAt_len rho v1 (v2 :: nil))) (DSNil _))) hbv)
            as [B [hFB hB]].
          rewrite hbv. cbn_p.
          exact (Ty_assume_sound hE1 (symAt_len1 rho v1 v2 nil) hB (BUp_le _ _ hlt B v2 (hv2 B hFB))).
        - exact (ESCons _ (LSSigSnd _ _ (symAt_len1 rho v1 v2 nil) (den_ext hex hF)
            (DSym _ (symAt_len rho v1 (v2 :: nil)))
            (fun B hFB => BUp_le _ _ (le_of_lt_n hlt) B v2 (hv2 B hFB))) hE1). }
      pose proof (ESCons _ (LSSubst _ _ (symAt_ext hex hu0)
        (den_v_fork (DSym _ (symAt_len rho v1 (v2 :: nil))) (DSym _ (symAt_len1 rho v1 v2 nil)))) hE2) as hE3.
      rewrite <- (lenT_snoc2 rho v1 v2) in hbody.
      destruct (Ops_call_k_sound hgo hbody M_T M_v hE3 (sim_ext hex hST) (sim_ext hex hSv))
        as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
    - (* SigSnd unpack *)
      sel_hyp hbody hhit2 hbody2; [| discriminate hbody2].
      destruct (is_stem_inv hhit2) as [p hp].
      destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
      destruct (layer_inv15 hlay ht) as [u0 [fam [arg [t2 [TF [ta [-> [hu2 [hfam [harg hv2]]]]]]]]]].
      cbn_p_in hk. cbn_p_in hpp. subst u0 p.
      rewrite hp in hbody2. cbn_p_in hbody2.
      sel_hyp hbody2 hbs hck; [| discriminate hck].
      destruct (is_stem_inv hbs) as [bv hbv].
      destruct (eval_mach_sim hE (sim_den (DMRun _ hfam harg (DSNil _))) hbv) as [B [hFB hB]].
      rewrite hbv in hck. cbn_p_in hck.
      pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
      pose proof (Ty_assume_sound hE0 hu2 hB (BUp_le _ _ hlt B t2 (hv2 B hFB))) as hE1.
      destruct (Ops_call_k_sound hgo hck M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.StepHyp (3) *)
  sel_hyp_ h2 h3.
  { intros M_T M_v hE hST hSv.
    sel_hyp h3 hhp hbody; [| discriminate hbody].
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    destruct (has_pair_sat hE0 hhp ltac:(discriminate)) as [l [hlay [ht [hk1 hk2]]]].
    destruct (layer_inv3 hlay ht) as [u0 [P0 [t0 [tP0 [-> [hu0 [hP0 hev]]]]]]].
    cbn_p_in hk1. cbn_p_in hk2.
    rewrite hk1 in hu0. rewrite hk2 in hP0.
    pose proof (m_step_core_inv (resolve_sound hE0 (natToTree 16) hP0)
      (resolve_sound hE0 (natToTree 16) (DSym _ hu0)) (DSNil _) hev) as hI0.
    pose proof (m_steps_env_inv (fl := fl1) hE0 (pair_snd_m (pair_snd_m (pair_snd_m op))) hI0) as hI1.
    unfold m_steps_hyp_m in hbody. cbn_p_in hI1.
    generalize dependent (m_steps_env_m fl1 env TLeaf (pair_snd_m (pair_snd_m (pair_snd_m op)))
      (m_step_core_go_m TLeaf (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m (pair_snd_m op))))
        (resolve_head_m (natToTree 16) env (TFork N2 (pair_fst_m (pair_snd_m op)))) TLeaf)).
    intros m hbody hI1.
    sel_hyp hbody hfk h1a; [| discriminate h1a].
    destruct (is_fork_inv hfk) as [t0' [d0 ->]]. cbn_p_in h1a.
    sel_hyp h1a hd hr.
    - pose proof (tree_eq_inv _ _ hd) as ->.
      destruct hI1 as [hhalt | [M' [hdm hreach]]]; [discriminate hhalt |].
      inversion hdm as [vv0 tv0 hrv | |]; subst.
      pose proof (resolve_sound hE0 (natToTree 16) hrv) as hrv'.
      rewrite (tree_eq_inv _ _ hr) in hrv'.
      pose proof (den_conc_inv hrv') as ht'.
      pose proof (mAdvance_det _ _ _ hreach (reaches_done _)) as e3.
      rewrite ht' in e3. discriminate e3.
    - sel_hyp hr hst h3a; [| discriminate h3a].
      pose proof (tree_eq_inv _ _ hst) as ->.
      destruct hI1 as [hhalt | [M' [hdm hreach]]].
      + unfold t_m_halt in hhalt. injection hhalt as hd0. rewrite hd0 in h3a.
        sel_hyp h3a hnil h4a; [discriminate hnil |].
        sel_hyp h4a hfk0 h5a; [| discriminate h5a].
        sel_hyp h5a hres hf; [exact (False_ind _ (ltac:(destruct (and_inv hres) as [_ e]; discriminate e))) | discriminate hf].
      + inversion hdm as [| | q w st tq tw fs hq hw hst0]; subst.
        cbn_p_in h3a.
        sel_hyp h3a hnil h4a.
        * pose proof (is_leaf_inv hnil) as es. rewrite es in hst0. inversion hst0; subst.
          pose proof (learn_stuck_sound hE0 hq hw hreach) as hE1.
          destruct (Ops_call_k_sound hgo h4a M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
          exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
        * sel_hyp h4a hfk_st h5a; [| discriminate h5a].
          sel_hyp h5a hfres h6a; [| discriminate h6a].
          sel_hyp h6a hcs hbr; [| discriminate hbr].
          destruct (and_inv hbr) as [hbr1 hbr2].
          destruct hst0 as [| | fn tfn st' fs' hfn hst' |];
            [discriminate hfk_st | destruct (and_inv hfres) as [_ e]; discriminate e | | destruct (and_inv hfres) as [_ e]; discriminate e].
          cbn_p_in hcs. cbn_p_in hbr1. cbn_p_in hbr2.
          sel_hyp hcs heqc hisel.
          -- rewrite heqc in hbr1, hbr2.
             rewrite (tree_eq_inv _ _ heqc) in hfn.
             pose proof (den_conc_inv hfn) as ->.
             destruct (reaches_evals_inv hreach) as [r [hr hd']].
             cbn [mDeliver] in hd'.
             destruct (reaches_evals_inv hd') as [y [hy hd2]].
             destruct r as [| rc | ra rb].
             ++ pose proof (evalsTo_det _ _ _ _ hy cond_eval_true) as ->.
                pose proof (learn_stuck_sound hE0 hq hw hr) as hE1.
                pose proof (inv_deliver hst' (DConc _ t_cond_t) hd2) as hIbr.
                destruct (Ops_hyp_branch_sound hgo hE1 hIbr hbr1 M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
                exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
             ++ pose proof (evalsTo_det _ _ _ _ hy (cond_eval_false (r := TStem rc) ltac:(discriminate))) as ->.
                pose proof (inv_deliver hst' (DConc _ t_cond_f) hd2) as hIbr.
                destruct (Ops_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv) as [T [t [hRT [hRt hlo]]]].
                exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
             ++ pose proof (evalsTo_det _ _ _ _ hy (cond_eval_false (r := TFork ra rb) ltac:(discriminate))) as ->.
                pose proof (inv_deliver hst' (DConc _ t_cond_f) hd2) as hIbr.
                destruct (Ops_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv) as [T [t [hRT [hRt hlo]]]].
                exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
          -- rewrite (selT_ne heqc) in hbr1. rewrite (selT_ne heqc) in hbr2.
             destruct (is_sel_fn_sound hisel hfn) as [tth [tel [hdth [hdel [hevT hevF]]]]].
             destruct (reaches_evals_inv hreach) as [r [hr hd']].
             cbn [mDeliver] in hd'.
             destruct (reaches_evals_inv hd') as [y [hy hd2]].
             destruct r as [| rc | ra rb].
             ++ pose proof (evalsTo_det _ _ _ _ hy hevT) as ->.
                pose proof (learn_stuck_sound hE0 hq hw hr) as hE1.
                pose proof (inv_deliver hst' hdth hd2) as hIbr.
                destruct (Ops_hyp_branch_sound hgo hE1 hIbr hbr1 M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
                exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
             ++ pose proof (evalsTo_det _ _ _ _ hy (hevF (TStem rc) ltac:(discriminate))) as ->.
                pose proof (inv_deliver hst' hdel hd2) as hIbr.
                destruct (Ops_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv) as [T [t [hRT [hRt hlo]]]].
                exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
             ++ pose proof (evalsTo_det _ _ _ _ hy (hevF (TFork ra rb) ltac:(discriminate))) as ->.
                pose proof (inv_deliver hst' hdel hd2) as hIbr.
                destruct (Ops_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv) as [T [t [hRT [hRt hlo]]]].
                exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.Split (4) *)
  sel_hyp_ h3 h4.
  { intros M_T M_v hE hST hSv.
    sel_hyp h4 hnat hsp1; [| discriminate hsp1].
    sel_hyp hsp1 hlt_u hsp2; [| discriminate hsp2].
    sel_hyp_ hsp2 hsp3; [| discriminate hsp3].
    destruct (symAt_nat_lt rho _ hnat hlt_u) as [tu hsu].
    destruct (and_inv hsp3) as [hc0 h2a].
    destruct (and_inv h2a) as [hc1 hc2].
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    destruct tu as [| c | a b].
    - assert (hE1 : EnvSat rho N0 (TFork (TFork N1 (TFork (pair_snd_m op) (TStem TLeaf))) env)).
      { exact (ESCons _ (LSSubst _ _ hsu (DConc _ TLeaf)) hE0). }
      destruct (Ops_call_k_sound hgo hc0 M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
    - pose proof (ext_app rho (c :: nil)) as hex.
      assert (hE1 : EnvSat (rho ++ c :: nil) N0
          (TFork (TFork N1 (TFork (pair_snd_m op) (v_stem_m (TFork N2 (lenT rho))))) env)).
      { exact (ESCons _ (LSSubst _ _ (symAt_ext hex hsu) (den_v_stem (DSym _ (symAt_len rho c nil))))
          (envSat_ext hex hE0)). }
      rewrite <- (lenT_snoc rho c) in hc1.
      destruct (Ops_call_k_sound hgo hc1 M_T M_v hE1 (sim_ext hex hST) (sim_ext hex hSv)) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
    - pose proof (ext_app rho (a :: b :: nil)) as hex.
      assert (hE1 : EnvSat (rho ++ a :: b :: nil) N0
          (TFork (TFork N1 (TFork (pair_snd_m op) (v_fork_m (TFork N2 (lenT rho))
            (TFork N2 (TFork TLeaf (lenT rho)))))) env)).
      { exact (ESCons _ (LSSubst _ _ (symAt_ext hex hsu)
          (den_v_fork (DSym _ (symAt_len rho a (b :: nil))) (DSym _ (symAt_len1 rho a b nil))))
          (envSat_ext hex hE0)). }
      rewrite <- (lenT_snoc2 rho a b) in hc2.
      destruct (Ops_call_k_sound hgo hc2 M_T M_v hE1 (sim_ext hex hST) (sim_ext hex hSv)) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.SplitEq (5) *)
  sel_hyp_ h4 h5.
  { intros M_T M_v hE hST hSv.
    sel_hyp_ h5 hse1; [| discriminate hse1].
    sel_hyp_ hse1 hse2; [| discriminate hse2].
    sel_hyp hse2 hwfa hse3; [| discriminate hse3].
    sel_hyp hse3 hwfb hse4; [| discriminate hse4].
    destruct (v_wf_den _ _ hwfa) as [ta hda].
    destruct (v_wf_den _ _ hwfb) as [tb hdb].
    destruct (and_inv hse4) as [hct hcf].
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    destruct (tree_eq_m ta tb) as [| s | l r] eqn:hteq.
    - pose proof (tree_eq_inv ta tb hteq) as ->.
      pose proof (assume_eq_pair_sound hE0 hda hdb) as hE1.
      destruct (Ops_call_k_sound hgo hct M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
    - assert (hne : ta <> tb).
      { intro e. subst tb. rewrite tree_eq_refl in hteq. discriminate hteq. }
      pose proof (ESCons _ (LSNeq _ _ hda hdb hne) hE0) as hE1.
      destruct (Ops_call_k_sound hgo hcf M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
    - assert (hne : ta <> tb).
      { intro e. subst tb. rewrite tree_eq_refl in hteq. discriminate hteq. }
      pose proof (ESCons _ (LSNeq _ _ hda hdb hne) hE0) as hE1.
      destruct (Ops_call_k_sound hgo hcf M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.Cut (6) *)
  sel_hyp_ h5 h6.
  { intros M_T M_v hE hST hSv.
    sel_hyp h6 hgoC hck; [| discriminate hck].
    set (T_cut := pair_fst_m (pair_snd_m op)).
    set (v_cut := pair_fst_m (pair_snd_m (pair_snd_m op))).
    set (pf_cut := pair_snd_m (pair_snd_m (pair_snd_m op))).
    destruct (hgo nil TLeaf _ pf_cut hgoC (MDone T_cut) (MDone v_cut)
        (ESNil _) (sim_den (DMDone _ (DConc _ T_cut))) (sim_den (DMDone _ (DConc _ v_cut))))
      as [T' [v' [hT' [hv' hloC]]]].
    pose proof (mAdvance_det _ _ _ hT' (reaches_done _)) as ->.
    pose proof (mAdvance_det _ _ _ hv' (reaches_done _)) as ->.
    pose proof (BLo_BUp (S N0) T_cut v_cut hloC) as hUpC.
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    assert (hE1 : EnvSat rho N0
        (selT (is_stem_m (Ty_wait_pair_m TLeaf t_Pi_h (TStem T_cut)))
          (TFork (TFork N5 (TFork (TStem v_cut)
              (TFork (pair_fst_m (pair_fst_m (Ty_wait_pair_m TLeaf t_Pi_h (TStem T_cut))))
                (pair_snd_m (pair_fst_m (Ty_wait_pair_m TLeaf t_Pi_h (TStem T_cut)))))))
            (TFork (TFork N5 (TFork (TStem (b_as_m T_cut v_cut))
                (TFork (pair_fst_m (pair_fst_m (Ty_wait_pair_m TLeaf t_Pi_h (TStem T_cut))))
                  (pair_snd_m (pair_fst_m (Ty_wait_pair_m TLeaf t_Pi_h (TStem T_cut))))))) env))
          (selT (is_stem_m (Ty_wait_pair_m TLeaf t_Eq_h (TStem T_cut)))
            (assume_eq_pair_m env
              (pair_fst_m (pair_fst_m (Ty_wait_pair_m TLeaf t_Eq_h (TStem T_cut))))
              (pair_snd_m (pair_fst_m (Ty_wait_pair_m TLeaf t_Eq_h (TStem T_cut)))))
            env))).
    { sel_goal hpi.
      - destruct (is_stem_inv hpi) as [p hp].
        destruct (Ty_wait_pair_sound (rho := rho) (n := N0) (ESNil _) hp (DConc _ T_cut))
          as [va [vf [TA [TF [ep [eT [hA hF]]]]]]].
        rewrite hp, ep. cbn_p.
        pose proof (BUp_upK _ _ _ hUpC) as hUp.
        rewrite eT in hUp.
        change (UpK (BLo N0) (BUp N0) (tyKind (tPi TA TF)) v_cut) in hUp.
        rewrite tyKind_pi in hUp.
        assert (hcut_pi : forall a, BLo N0 TA a -> forall B, EvalsTo TF a B ->
            exists y, EvalsTo (b_as_m T_cut v_cut) a y /\ BUp N0 B y).
        { intros a ha B hB.
          destruct (hUp a ha B hB) as [y [hy hBy]].
          exists y. split; [exact (cut_apply (p := TFork T_cut v_cut) hy) | exact hBy]. }
        exact (ESCons _ (LSPiConc _ _ hA hF hUp) (ESCons _ (LSPiConc _ _ hA hF hcut_pi) hE0)).
      - sel_goal heq; [| exact hE0].
        destruct (is_stem_inv heq) as [p hp].
        destruct (Ty_wait_pair_sound (rho := rho) (n := N0) (ESNil _) hp (DConc _ T_cut))
          as [va [vb [ta [tb [ep [eT [hda hdb]]]]]]].
        rewrite hp, ep. cbn_p.
        pose proof (BUp_upK _ _ _ hUpC) as hUp.
        rewrite eT in hUp.
        change (UpK (BLo N0) (BUp N0) (tyKind (tEq ta tb)) v_cut) in hUp.
        rewrite tyKind_eq in hUp.
        destruct hUp as [_ ->].
        exact (assume_eq_pair_sound hE0 hda hdb). }
    destruct (Ops_call_k_sound hgo hck M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
    exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.StepGoal (7) *)
  sel_hyp_ h6 hsg; [| discriminate hsg].
  intros M_T M_v hE hST hSv.
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  pose proof (m_steps_env_sim (fl := fl1) hE0 (pair_fst_m (pair_snd_m op)) (m_resume_sim hST)) as hST'.
  pose proof (m_steps_env_sim (fl := fl1) hE0 (pair_snd_m (pair_snd_m op)) (m_resume_sim hSv)) as hSv'.
  destruct (Ops_call_k_sound hgo hsg M_T M_v hE0 hST' hSv') as [T [t [hRT [hRt hlo]]]].
  exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

(* ================================================================ *)
(* 4. Handler 2: `Ops.univ_step`                                    *)
(* ================================================================ *)

Theorem Ops_univ_step_sound : SoundHandler Ops_univ_step_m.
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  unfold Ops_univ_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  intros M_T M_v hE hST hSv.
  sel_hyp h0 hdg hbody; [| discriminate hbody].
  destruct (is_stem_inv hdg) as [p hp].
  destruct (done_goal_sim hST hSv hp) as [tv [vv [T [t [ep [hRT [hDT [hRt hDt]]]]]]]].
  rewrite hp, ep in hbody. cbn_p_in hbody.
  (* Abstract type variable hit *)
  sel_hyp hbody h1s h1b.
  - sel_hyp h1b hlu h2b; [| discriminate h2b].
    sel_hyp h2b h2s hhp; [| discriminate hhp].
    destruct (v_is_sym_inv h1s) as [X ->].
    destruct (v_is_sym_inv h2s) as [u ->].
    destruct (is_stem_inv hlu) as [k_t hk_t].
    destruct (lookup_tagged_sat hE hk_t ltac:(discriminate)) as [l1 [hlay1 [ht1 [hk1 _]]]].
    destruct (layer_inv7 hlay1 ht1) as [X0 [T0 [k0 [-> [hX0 [P hP]]]]]].
    cbn_p_in hk1. subst X0.
    pose proof (den_sym_inv hDT) as hDTs. rewrite hX0 in hDTs. injection hDTs as <-.
    destruct (has_pair_sat hE hhp ltac:(discriminate)) as [l2 [hlay2 [ht2 [hk2a hk2b]]]].
    destruct (layer_inv8 hlay2 ht2) as [u0 [X1 [a0 [T1 [-> [hu0 [hX1 hup]]]]]]].
    cbn_p_in hk2a. cbn_p_in hk2b. subst u0 X1.
    pose proof (den_sym_inv hDt) as hDts. rewrite hu0 in hDts. injection hDts as <-.
    rewrite hX0 in hX1. injection hX1 as <-.
    exists T0, a0. repeat split; [exact hRT | exact hRt | exact (exact_transfer k0 N (S N) T0 a0 P hP hup)].
  - (* Universe formation *)
    sel_hyp h1b hu hU; [| discriminate hU].
    destruct (is_stem_inv hu) as [lvl hlvl].
    destruct (Ty_univ_level_sound hE hlvl hDT) as [k0 [-> eT]].
    rewrite hlvl in hU. cbn_p_in hU.
    rewrite eT in hRT.
    (* UnivVar *)
    sel_hyp hU hsym hvar.
    + destruct (v_is_sym_inv hsym) as [u ->].
      sel_hyp hvar hlu hnlt; [| discriminate hnlt].
      destruct (is_stem_inv hlu) as [jv hjv].
      destruct (lookup_tagged_sat hE hjv ltac:(discriminate)) as [l [hlay [ht [hk hv]]]].
      destruct (layer_inv7 hlay ht) as [u0 [t0 [j0 [-> [hu0 [P hP]]]]]].
      cbn_p_in hk. cbn_p_in hv. subst u0 jv.
      pose proof (den_sym_inv hDt) as hDts. rewrite hu0 in hDts. injection hDts as <-.
      rewrite hjv in hnlt. cbn_p_in hnlt.
      pose proof (nat_not_lt_le _ _ (not_inv hnlt)) as hle.
      exists (tUniv k0), t0. repeat split; [exact hRT | exact hRt |].
      apply BLo_of_LoK. rewrite tyKind_univ. exists P. exact (tySem_cumul j0 k0 hle t0 P hP).
    + (* UnivEq *)
      sel_hyp hvar heq_p hU2.
      * destruct (is_stem_inv heq_p) as [p_eq hp_eq].
        destruct (Ty_wait_pair_sound hE hp_eq hDt) as [_ [_ [ta [tb [_ [et _]]]]]].
        rewrite et in hRt.
        exists (tUniv k0), (tEq ta tb). repeat split; [exact hRT | exact hRt |].
        apply BLo_of_LoK. rewrite tyKind_univ. eexists. exact (TyEq _ k0 ta tb).
      * (* UnivSigma *)
        sel_hyp hU2 hsig_p hfam.
        -- destruct (is_stem_inv hsig_p) as [p_sig hp_sig].
           destruct (Ty_wait_pair_sound hE hp_sig hDt) as [va [vf [TA [TF [ep_sig [et [hA hF]]]]]]].
           rewrite hp_sig, ep_sig in hfam. cbn_p_in hfam.
           pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
           destruct (Ops_univ_fam_sound hgo hE0 hA hF hfam) as [PA [hPA [htot hB]]].
           destruct (tySem_sigma_of_pointwise k0 TA TF PA hPA htot hB) as [P hP].
           rewrite et in hRt.
           exists (tUniv k0), (tSigma TA TF). repeat split; [exact hRT | exact hRt |].
           apply BLo_of_LoK. rewrite tyKind_univ. exists P. exact hP.
        -- (* UnivLevel *)
           sel_hyp hfam hj_p hlt_jk.
           ++ destruct (is_stem_inv hj_p) as [jv hjv].
              destruct (Ty_univ_level_sound hE hjv hDt) as [j0 [-> et]].
              rewrite hjv in hlt_jk. cbn_p_in hlt_jk.
              pose proof (nat_lt_sound _ _ hlt_jk) as hjk.
              rewrite et in hRt.
              exists (tUniv k0), (tUniv j0). repeat split; [exact hRT | exact hRt |].
              apply BLo_of_LoK. rewrite tyKind_univ. eexists. exact (TyUniv _ k0 j0 hjk).
           ++ (* UnivPred *)
              pose proof (Ty_is_pred_sound (fl := natToTree 8) hlt_jk hDt) as hp_shape.
              exists (tUniv k0), t. repeat split; [exact hRT | exact hRt |].
              apply BLo_of_LoK. rewrite tyKind_univ.
              exists (fun v => EvalsTo t v tTrue). exact (TyPred _ k0 t hp_shape).
Qed.

(* ================================================================ *)
(* 5. Handler 3: `Ops.pi_step`                                      *)
(* ================================================================ *)

Theorem Ops_pi_step_sound : SoundHandler Ops_pi_step_m.
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  unfold Ops_pi_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  (* ProofOp.Check (0): IntroPi or UnivPi *)
  sel_hyp_ h0 h1.
  { intros M_T M_v hE hST hSv.
    sel_hyp h1 hdg hbody; [| discriminate hbody].
    destruct (is_stem_inv hdg) as [p hp].
    destruct (done_goal_sim hST hSv hp) as [tv [vv [T [f [ep [hRT [hDT [hRf hDf]]]]]]]].
    rewrite hp, ep in hbody. cbn_p_in hbody.
    sel_hyp hbody hpi_p hck.
    - destruct (is_stem_inv hpi_p) as [af haf].
      destruct (Ty_wait_pair_sound hE haf hDT) as [va [vf [TA [TF [eaf [eT [hA hF]]]]]]].
      rewrite haf, eaf in hck. cbn_p_in hck.
      rewrite eT in hRT.
      exists (tPi TA TF), f. repeat split; [exact hRT | exact hRf |].
      apply BLo_of_LoK. rewrite tyKind_pi.
      intros a ha.
      pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
      assert (hE1 : EnvSat (rho ++ a :: nil) N0 (Ty_assume_m env va (lenT rho))).
      { exact (Ty_assume_sound (envSat_ext (ext_app rho (a :: nil)) hE0) (symAt_len rho a nil)
          (den_ext (ext_app rho (a :: nil)) hA) (BUp_le _ _ hlt TA a ha)). }
      rewrite <- (lenT_snoc rho a) in hck.
      destruct (Ops_call_k_sound hgo hck (MRun TF a nil) (MRun f a nil) hE1
          (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hF) (DSym _ (symAt_len rho a nil)) (DSNil _)))
          (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hDf) (DSym _ (symAt_len rho a nil)) (DSNil _))))
        as [B [y [hFB [hfy hlo]]]].
      exists B, y. repeat split; [exact hFB | exact hfy | exact (BLo_le _ _ hlt B y hlo)].
    - pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
      destruct (Ops_univ_of_sound hgo hE0 hDT hDf hck) as [k0 [TA [TF [PA [eT [ef [hPA [htot hB]]]]]]]].
      destruct (tySem_pi_of_pointwise k0 TA TF PA hPA htot hB) as [P hP].
      rewrite eT in hRT. rewrite ef in hRf.
      exists (tUniv k0), (tPi TA TF). repeat split; [exact hRT | exact hRf |].
      apply BLo_of_LoK. rewrite tyKind_univ. exists P. exact hP. }
  (* ProofOp.App (1): AppPi *)
  sel_hyp_ h1 happ; [| discriminate happ].
  intros M_T M_v hE hST hSv.
  sel_hyp happ hkey hrest; [| discriminate hrest].
  sel_hyp hrest hhit hcf; [| discriminate hcf].
  destruct (is_stem_inv hhit) as [p hp].
  destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
  assert (hfx : exists tf TA TF,
      Den rho (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op))) tf /\
      Den rho (pair_fst_m p) TA /\ Den rho (pair_snd_m p) TF /\
      (forall a, BLo N TA a -> forall B, EvalsTo TF a B -> exists y, EvalsTo tf a y /\ BUp N B y)).
  { cbn_p_in hkey. cbn_p_in hk. cbn_p.
    destruct (Tree_eq_dec (v_is_sym_m (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op)))) TLeaf) as [hsym | hnsym].
    - cbn_p_in hsym. rewrite hsym in hkey, hk. cbn [selT] in hkey, hk.
      destruct (Tree_eq_dec (Nat_m (pair_snd_m (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op))))) TLeaf) as [hnat | hnnat].
      + cbn_p_in hnat. rewrite hnat in hkey, hk. cbn [selT] in hkey, hk.
        destruct (v_is_sym_inv hsym) as [u hfu].
        rewrite hfu in hk, hnat |- *.
        cbn_p_in hk. cbn_p_in hnat.
        destruct hlay; try discriminate ht.
        * cbn_p_in hk. cbn_p_in hpp. subst.
          eexists _, _, _. repeat split; [exact (DSym _ H) | exact H0 | exact H1 | exact H2].
        * cbn_p_in hk. rewrite <- hk in hnat. discriminate hnat.
      + cbn_p_in hnnat. rewrite (selT_ne hnnat) in hkey. discriminate hkey.
    - cbn_p_in hnsym. rewrite (selT_ne hnsym) in hkey, hk.
      destruct (Tree_eq_dec (is_stem_m (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op)))) TLeaf) as [hconc | hnconc].
      + cbn_p_in hconc. rewrite hconc in hkey, hk. cbn [selT] in hkey, hk.
        destruct (is_stem_inv hconc) as [cf hcf_eq].
        rewrite hcf_eq in hk |- *.
        cbn_p_in hk.
        destruct hlay; try discriminate ht.
        * cbn_p_in hk. rewrite hk in H. destruct rho; discriminate H.
        * cbn_p_in hk. cbn_p_in hpp. injection hk as ->. subst p.
          eexists _, _, _. repeat split; [exact (DConc _ cf) | exact H | exact H0 | exact H1].
      + cbn_p_in hnconc. rewrite (selT_ne hnconc) in hkey. discriminate hkey. }
  destruct hfx as [tf [TA [TF [hDf [hA [hF hpi]]]]]].
  rewrite hp in hcf. cbn_p_in hcf.
  exact (Ops_fn_call_sound hlt hgo hE hDf hA hF (fun tx _ => hpi tx) hcf M_T M_v hE hST hSv).
Qed.

(* ================================================================ *)
(* 6. Handler 4: `Ops.ind_step`                                     *)
(* ================================================================ *)

Theorem Ops_ind_step_sound : SoundHandler Ops_ind_step_m.
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  unfold Ops_ind_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  (* ProofOp.Check (0): IntroRec *)
  sel_hyp_ h0 h1.
  { intros M_T M_v hE hST hSv.
    sel_hyp h1 hdg hbody; [| discriminate hbody].
    destruct (is_stem_inv hdg) as [p hp].
    destruct (done_goal_sim hST hSv hp) as [tv [vv [T [f [ep [hRT [hDT [hRf hDf]]]]]]]].
    rewrite hp, ep in hbody. cbn_p_in hbody.
    sel_hyp_ hbody hpi; [| discriminate hpi].
    sel_hyp hpi hpi_p hck; [| discriminate hck].
    destruct (is_stem_inv hpi_p) as [af haf].
    destruct (Ty_wait_pair_sound hE haf hDT) as [va [vf [TA [TF [eaf [eT [hA hF]]]]]]].
    rewrite haf, eaf in hck. cbn_p_in hck.
    rewrite eT in hRT.
    exists (tPi TA TF), f. repeat split; [exact hRT | exact hRf |].
    apply BLo_of_LoK. rewrite tyKind_pi.
    intro a.
    refine (strictSub_ind (P := fun z => BUp N TA z -> exists B y, EvalsTo TF z B /\ EvalsTo f z y /\ BLo N B y) _ a).
    intros z ih ha.
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    pose proof (ext_app rho (z :: nil)) as hext.
    assert (hE1 : EnvSat (rho ++ z :: nil) N0 (Ty_assume_m env va (lenT rho))).
    { exact (Ty_assume_sound (envSat_ext hext hE0) (symAt_len rho z nil)
        (den_ext hext hA) (BUp_le _ _ hlt TA z ha)). }
    assert (hRec : LayerSat (rho ++ z :: nil) N0
        (TFork N6 (TFork vv (TFork (TFork va vf) (TFork N2 (lenT rho)))))).
    { refine (LSRec _ _ (den_ext hext hDf) (den_ext hext hA) (den_ext hext hF)
        (DSym _ (symAt_len rho z nil)) _).
      intros a' hsub ha' B' hFB'.
      pose proof (BLo_BUp N TA a' (BLo_le _ _ (le_of_lt_n hlt) TA a' ha')) as ha'_up.
      destruct (ih a' hsub ha'_up) as [B'' [y [hFB'' [hfy hlo']]]].
      pose proof (evalsTo_det _ _ _ _ hFB'' hFB') as ->.
      exists y. split; [exact hfy | exact (BUp_le _ _ (le_of_lt_n hlt) B' y (BLo_BUp N B' y hlo'))]. }
    pose proof (ESCons _ hRec hE1) as hE2.
    rewrite <- (lenT_snoc rho z) in hck.
    pose proof (unfold_fix_app_sim (den_ext hext hDf) (DSym _ (symAt_len rho z nil))) as hSimV.
    destruct (Ops_call_k_sound hgo hck (MRun TF z nil) (MRun f z nil) hE2
        (sim_den (DMRun _ (den_ext hext hF) (DSym _ (symAt_len rho z nil)) (DSNil _)))
        hSimV) as [B [y [hFB [hfy hlo]]]].
    exists B, y. repeat split; [exact hFB | exact hfy | exact (BLo_le _ _ hlt B y hlo)]. }
  (* ProofOp.App (1): AppIH *)
  sel_hyp_ h1 happ; [| discriminate happ].
  intros M_T M_v hE hST hSv.
  sel_hyp happ hhit h2; [| discriminate h2].
  sel_hyp h2 hwf h3; [| discriminate h3].
  destruct (is_stem_inv hhit) as [p hp].
  destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
  destruct (layer_inv6 hlay ht) as [f0 [A0 [F0 [orig0 [tf [TA [TF [to [-> [hDf [hA [hF [ho hih]]]]]]]]]]]]].
  cbn_p_in hk. cbn_p_in hpp. subst p.
  rewrite hp in h3. cbn_p_in h3.
  destruct (v_wf_den _ _ hwf) as [tx hDx].
  sel_hyp h3 hsub hcf; [| discriminate hcf].
  pose proof (strict_subterm_sound (deep_sound hE (natToTree 16) hDx) (deep_sound hE (natToTree 16) ho) hsub) as hsub'.
  rewrite hk in hDf.
  exact (Ops_fn_call_sound hlt hgo hE hDf hA hF
    (fun tx' hDx' => eq_ind tx (fun t => BLo N TA t -> forall B, EvalsTo TF t B -> exists y, EvalsTo tf t y /\ BUp N B y)
      (hih tx hsub') tx' (eq_sym (den_det hDx' hDx)))
    hcf M_T M_v hE hST hSv).
Qed.

(* ================================================================ *)
(* 7. Handler 5: `Ops.w_step`                                       *)
(* ================================================================ *)

Theorem Ops_w_step_sound : SoundHandler Ops_w_step_m.
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  unfold Ops_w_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  (* ProofOp.Check (0): IntroW, WHit, IntroWRec, UnivW *)
  sel_hyp_ h0 h1.
  { intros M_T M_v hE hST hSv.
    sel_hyp h1 hdg hbody; [| discriminate hbody].
    destruct (is_stem_inv hdg) as [p hp].
    destruct (done_goal_sim hST hSv hp) as [tv [vv [T [t [ep [hRT [hDT [hRt hDt]]]]]]]].
    rewrite hp, ep in hbody. cbn_p_in hbody.
    sel_hyp hbody hw_p hW.
    - destruct (is_stem_inv hw_p) as [ab hab].
      destruct (Ty_wait_pair_sound hE hab hDT) as [va [vb [TA [TB [eab [eT [hA hB]]]]]]].
      rewrite hab, eab in hW. cbn_p_in hW.
      rewrite eT in hRT.
      (* IntroW *)
      sel_hyp hW hfv hW1.
      + destruct (v_is_fork_sound hfv hDt) as [ta [tf [et [hDa hDf]]]].
        rewrite et in hRt.
        sel_hyp hW1 hgoA hW2; [| discriminate hW2].
        pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
        destruct (Ops_call_k_sound hgo hgoA (MDone TA) (MDone ta)
            hE0 (sim_den (DMDone _ hA)) (sim_den (DMDone _ hDa)))
          as [TA' [ta' [hTA' [hta' hloA]]]].
        pose proof (mAdvance_det _ _ _ hTA' (reaches_done _)) as ->.
        pose proof (mAdvance_det _ _ _ hta' (reaches_done _)) as ->.
        sel_hyp hW2 hba hgoF; [| discriminate hgoF].
        destruct (is_stem_inv hba) as [ba hba_eq].
        destruct (eval_mach_sim hE0 (sim_den (DMRun _ hB hDa (DSNil _))) hba_eq) as [BA [hBBA hDBA]].
        rewrite hba_eq in hgoF. cbn_p_in hgoF.
        assert (hDT' : Den rho tv (tW TA TB)) by (rewrite eT in hDT; exact hDT).
        assert (hDkty : Den rho (v_fork_m (v_stem_m (TStem t_Pi_h))
            (v_fork_m (TStem TLeaf) (v_fork_m ba (v_fork_m (TStem TLeaf) tv))))
            (tPi BA (TFork TLeaf (tW TA TB)))).
        { exact (den_v_fork (den_v_stem (DConc _ _))
            (den_v_fork (DConc _ TLeaf) (den_v_fork hDBA (den_v_fork (DConc _ TLeaf) hDT')))). }
        destruct (Ops_call_k_sound hgo hgoF (MDone (tPi BA (TFork TLeaf (tW TA TB)))) (MDone tf)
            hE0 (sim_den (DMDone _ hDkty)) (sim_den (DMDone _ hDf)))
          as [Tp' [tf' [hTp' [htf' hloF]]]].
        pose proof (mAdvance_det _ _ _ hTp' (reaches_done _)) as ->.
        pose proof (mAdvance_det _ _ _ htf' (reaches_done _)) as ->.
        exists (tW TA TB), (TFork ta tf). repeat split; [exact hRT | exact hRt |].
        apply BLo_of_LoK. rewrite tyKind_w.
        assert (hpi_k : forall b, BUp N0 BA b -> forall R, EvalsTo (TFork TLeaf (tW TA TB)) b R ->
            exists y, EvalsTo tf b y /\ BLo N0 R y).
        { rewrite BLo_succ in hloF.
          destruct hloF as [hlk | hex].
          - rewrite tyKind_pi in hlk.
            intros b' hb' R hR.
            destruct (hlk b' hb') as [R' [y [hR' [hfy hloY]]]].
            pose proof (evalsTo_det _ _ _ _ hR' hR) as ->.
            exists y. split; [exact hfy | exact hloY].
          - intros b' hb' R hR.
            pose proof (evalsTo_det _ _ _ _ hR (evals_K _ _)) as ->.
            destruct hex as [lvl [P [hP hPtf]]].
            clear hDkty hTp'.
            remember (tPi BA (TFork TLeaf (tW TA TB))) as Tp eqn:hTp.
            revert b' hb' hR hPtf.
            induction hP as [T0 hp0 | a0 b0 | A0 F0 PA PB hPA _ _ hPB | A0 F0 PA PB hPA _ _ hPB | j0 hj0 | A0 F0 PA PB hPA _ _ hPB | T0 P0 Q0 hP0 IH hiff];
              intros b' hb' hR hPtf.
            + exfalso. destruct hp0 as [_ [_ [hpi' _]]]. exact (hpi' _ hTp).
            + exfalso. exact (t_Eq_h_ne_t_Pi_h (f_equal (fun x => match x with TFork (TStem h) _ => h | _ => TLeaf end) hTp)).
            + exfalso. exact (t_Sigma_h_ne_t_Pi_h (f_equal (fun x => match x with TFork (TStem h) _ => h | _ => TLeaf end) hTp)).
            + assert (eA : A0 = BA) by exact (f_equal (fun x => match x with TFork _ (TFork _ (TFork z _)) => z | _ => TLeaf end) hTp).
              assert (eF : F0 = TFork TLeaf (tW TA TB)) by exact (f_equal (fun x => match x with TFork _ (TFork _ (TFork _ z)) => z | _ => TLeaf end) hTp).
              subst A0 F0.
              pose proof (BUp_exact _ _ _ hb' lvl PA hPA) as hba_P.
              destruct (hPtf b' hba_P) as [y [hfy hPy]].
              pose proof (hPB b' (tW TA TB) hba_P (evals_K _ _)) as hQ.
              exists y. split; [exact hfy | exact (BLo_of_exact _ _ _ (ex_intro _ lvl (ex_intro _ (PB b') (conj hQ hPy))))].
            + exfalso. exact (t_Pi_h_ne_t_Univ_h (eq_sym (f_equal (fun x => match x with TFork (TStem h) _ => h | _ => TLeaf end) hTp))).
            + exfalso. exact (t_Pi_h_ne_t_W_h (eq_sym (f_equal (fun x => match x with TFork (TStem h) _ => h | _ => TLeaf end) hTp))).
            + exact (IH hTp b' hb' hR (proj2 (hiff tf) hPtf)). }
        refine (WLoSup _ _ _ _ ta tf BA (BLo_le _ _ hlt TA ta hloA) hBBA _ _).
        * intros b hb.
          destruct (hpi_k b (BUp_le _ _ (le_of_lt_n hlt) BA b hb) (tW TA TB) (evals_K _ _)) as [y [hfy _]].
          exists y. exact hfy.
        * intros b y hb hfy.
          destruct (hpi_k b (BUp_le _ _ (le_of_lt_n hlt) BA b hb) (tW TA TB) (evals_K _ _)) as [y' [hfy' hloY]].
          pose proof (evalsTo_det _ _ _ _ hfy' hfy) as ->.
          exact (BLo_w_to_WLo _ _ _ _ (BLo_le _ _ (le_of_lt_n hlt) (tW TA TB) y hloY)).
      + (* WHit *)
        sel_hyp hW1 hsym hW2; [| discriminate hW2].
        destruct (v_is_sym_inv hsym) as [u ->].
        sel_hyp hW2 hhit hW3; [| discriminate hW3].
        destruct (is_stem_inv hhit) as [p_w hp_w].
        destruct (lookup_tagged_sat hE hp_w ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
        destruct (layer_inv11 hlay ht) as [u0 [A0 [B0 [t0 [TA0 [TB0 [-> [hu0 [hA0 [hB0 hw0]]]]]]]]]].
        cbn_p_in hk. cbn_p_in hpp. subst u0 p_w.
        pose proof (den_sym_inv hDt) as hDts. rewrite hu0 in hDts. injection hDts as <-.
        rewrite hp_w in hW3. cbn_p_in hW3.
        sel_hyp hW3 heqA hW4; [| discriminate hW4].
        sel_hyp hW4 heqB hW5; [| discriminate hW5].
        pose proof (proj1 (check_eq_sound hE fl1 hA0 hA) (tree_eq_inv _ _ heqA)) as ->.
        pose proof (proj1 (check_eq_sound hE fl1 hB0 hB) (tree_eq_inv _ _ heqB)) as ->.
        sel_hyp hW5 hpf hW6; [| discriminate hW6].
        pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
        assert (hDT' : Den rho tv (tW TA TB)) by (rewrite eT in hDT; exact hDT).
        assert (hTy : exists k0 P, TySem k0 (tW TA TB) P).
        { sel_hyp hW6 hg0 hW6b.
          - destruct (hgo rho env _ _ hg0 (MDone (tUniv 0)) (MDone (tW TA TB))
                hE0 (sim_den (DMDone _ (DConc _ _))) (sim_den (DMDone _ hDT')))
              as [Tu [Tw [hTu [hTw hlo]]]].
            pose proof (mAdvance_det _ _ _ hTu (reaches_done _)) as ->.
            pose proof (mAdvance_det _ _ _ hTw (reaches_done _)) as ->.
            destruct (BLo_univ_inv _ _ _ hlo) as [P hP]. exists 0, P. exact hP.
          - sel_hyp hW6b hg1 hg2.
            + destruct (hgo rho env _ _ hg1 (MDone (tUniv 1)) (MDone (tW TA TB))
                  hE0 (sim_den (DMDone _ (DConc _ _))) (sim_den (DMDone _ hDT')))
                as [Tu [Tw [hTu [hTw hlo]]]].
              pose proof (mAdvance_det _ _ _ hTu (reaches_done _)) as ->.
              pose proof (mAdvance_det _ _ _ hTw (reaches_done _)) as ->.
              destruct (BLo_univ_inv _ _ _ hlo) as [P hP]. exists 1, P. exact hP.
            + destruct (hgo rho env _ _ hg2 (MDone (tUniv 2)) (MDone (tW TA TB))
                  hE0 (sim_den (DMDone _ (DConc _ _))) (sim_den (DMDone _ hDT')))
                as [Tu [Tw [hTu [hTw hlo]]]].
              pose proof (mAdvance_det _ _ _ hTu (reaches_done _)) as ->.
              pose proof (mAdvance_det _ _ _ hTw (reaches_done _)) as ->.
              destruct (BLo_univ_inv _ _ _ hlo) as [P hP]. exists 2, P. exact hP. }
        destruct hTy as [k0 [P hP]].
        exists (tW TA TB), t0. repeat split; [exact hRT | exact hRt |].
        exact (exact_transfer k0 N (S N) (tW TA TB) t0 P hP (WUp_to_BUp_w N TA TB t0 hw0)).
    - (* IntroWRec or UnivW *)
      sel_hyp_ hW hWrec.
      + sel_hyp hWrec hpi_p hWrec2; [| discriminate hWrec2].
        destruct (is_stem_inv hpi_p) as [af haf].
        destruct (Ty_wait_pair_sound hE haf hDT) as [va [vf [TA [TF [eaf [eT [hA hF]]]]]]].
        rewrite haf, eaf in hWrec2. cbn_p_in hWrec2.
        sel_hyp hWrec2 hw_p2 hck; [| discriminate hck].
        destruct (is_stem_inv hw_p2) as [ab hab].
        pose proof (resolve_sound hE (natToTree 16) hA) as hAr.
        destruct (Ty_wait_pair_sound hE hab hAr) as [vwa [vwb [TWA [TWB [eab [eTA [hWA hWB]]]]]]].
        rewrite hab, eab in hck. cbn_p_in hck.
        rewrite eTA in eT, hAr. rewrite eT in hRT.
        exists (tPi (tW TWA TWB) TF), t. repeat split; [exact hRT | exact hRt |].
        apply BLo_of_LoK. rewrite tyKind_pi.
        intros a ha.
        destruct N as [| N'].
        * exfalso. exact (nat_not_lt_zero hlt).
        * pose proof (nat_le_of_lt_succ _ _ hlt) as hle'.
          assert (hw_a : WUp (BLo N') (BUp N') TWA TWB a).
          { pose proof (BUp_upK _ _ _ ha) as hup'. rewrite tyKind_w in hup'. exact hup'. }
          refine (wUp_desc_ind (BLo N') (BUp N') TWA TWB
            (fun z => exists B y, EvalsTo TF z B /\ EvalsTo t z y /\ BLo (S N') B y) _ a hw_a).
          intros z hz ih.
          pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
          pose proof (ext_app rho (z :: nil)) as hext.
          pose proof (symAt_len rho z nil) as hrhoz.
          assert (hz_up_N : BUp (S N') (tW TWA TWB) z).
          { rewrite BUp_succ, tyKind_w. split; [exact hz | exact (BUp_exact _ _ _ (WUp_to_BUp_w N' TWA TWB z hz))]. }
          pose proof (BUp_le _ _ (le_S_both hle') (tW TWA TWB) z hz_up_N) as hz_up.
          assert (hE1 : EnvSat (rho ++ z :: nil) N0 (Ty_assume_m env (resolve_head_m (natToTree 16) env va) (lenT rho))).
          { exact (Ty_assume_sound (envSat_ext hext hE0) hrhoz (den_ext hext hAr) hz_up). }
          assert (hWRec : LayerSat (rho ++ z :: nil) N0
              (TFork N13 (TFork vv (TFork (TFork (resolve_head_m (natToTree 16) env va) vf) (TFork (lenT rho) vwb))))).
          { refine (LSWRec _ _ hle' (den_ext hext hDt) (den_ext hext hAr) (den_ext hext hF)
              hrhoz (den_ext hext hWB) _).
            intros a' hdesc _ B' hFB'.
            destruct (ih a' hdesc) as [B'' [y [hFB'' [hfy hlo']]]].
            pose proof (evalsTo_det _ _ _ _ hFB'' hFB') as ->.
            exists y. split; [exact hfy | exact (BUp_le _ _ (le_of_lt_n hlt) B' y (BLo_BUp (S N') B' y hlo'))]. }
          pose proof (ESCons _ hWRec hE1) as hE2.
          rewrite <- (lenT_snoc rho z) in hck.
          pose proof (unfold_fix_app_sim (den_ext hext hDt) (DSym _ hrhoz)) as hSimV.
          destruct (Ops_call_k_sound hgo hck (MRun TF z nil) (MRun t z nil) hE2
              (sim_den (DMRun _ (den_ext hext hF) (DSym _ hrhoz) (DSNil _)))
              hSimV) as [B [y [hFB [hfy hlo]]]].
          exists B, y. repeat split; [exact hFB | exact hfy | exact (BLo_le _ _ (le_S_both hle') B y hlo)].
      + (* UnivW *)
        pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
        destruct (Ops_univ_of_sound hgo hE0 hDT hDt hWrec) as [k0 [TA [TF [PA [eT [et [hPA [htot hB]]]]]]]].
        destruct (tySem_w_of_pointwise k0 TA TF PA hPA htot hB) as [P hP].
        rewrite eT in hRT. rewrite et in hRt.
        exists (tUniv k0), (tW TA TF). repeat split; [exact hRT | exact hRt |].
        apply BLo_of_LoK. rewrite tyKind_univ. exists P. exact hP. }
  (* ProofOp.Unpack (2): SplitW *)
  sel_hyp_ h1 h2.
  { intros M_T M_v hE hST hSv.
    sel_hyp h2 hhit hck; [| discriminate hck].
    destruct (is_stem_inv hhit) as [ab hab].
    destruct (lookup_tagged_sat hE hab ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
    destruct (layer_inv11 hlay ht) as [u0 [A0 [B0 [tu [TA [TB [-> [hu0 [hA [hB hw]]]]]]]]]].
    cbn_p_in hk. cbn_p_in hpp. subst u0 ab.
    rewrite hab in hck. cbn_p_in hck.
    destruct hw as [ta tf hta htot hch].
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    pose proof (ext_app rho (ta :: tf :: nil)) as hext.
    pose proof (symAt_len rho ta (tf :: nil)) as hrho1.
    pose proof (symAt_len1 rho ta tf nil) as hrho2.
    assert (hE1 : EnvSat (rho ++ ta :: tf :: nil) N0 (Ty_assume_m env A0 (lenT rho))).
    { exact (Ty_assume_sound (envSat_ext hext hE0) hrho1 (den_ext hext hA) (BUp_le _ _ hlt TA ta hta)). }
    assert (hWF : LayerSat (rho ++ ta :: tf :: nil) N0
        (TFork N14 (TFork (TFork TLeaf (lenT rho))
          (TFork (pair_fst_m (pair_snd_m op)) (TFork (TFork N2 (lenT rho)) (TFork A0 B0)))))).
    { refine (LSWF _ _ hrho2 (symAt_ext hext hu0) (DSym _ hrho1) (den_ext hext hA) (den_ext hext hB) eq_refl _ _).
      - intros TB1 hTB1 b hb. exact (htot TB1 hTB1 b (BLo_le _ _ (le_of_lt_n hlt) TB1 b hb)).
      - intros TB1 hTB1 b y hb hfy.
        exact (WUp_mono _ _ _ _ (BLo_le _ _ (le_of_lt_n hlt)) (BUp_le _ _ (le_of_lt_n hlt)) TA TB y
          (hch TB1 hTB1 b y (BLo_le _ _ (le_of_lt_n hlt) TB1 b hb) hfy)). }
    assert (hSub : LayerSat (rho ++ ta :: tf :: nil) N0
        (TFork N1 (TFork (pair_fst_m (pair_snd_m op)) (v_fork_m (TFork N2 (lenT rho)) (TFork N2 (TFork TLeaf (lenT rho))))))).
    { exact (LSSubst _ _ (symAt_ext hext hu0) (den_v_fork (DSym _ hrho1) (DSym _ hrho2))). }
    pose proof (ESCons _ hSub (ESCons _ hWF hE1)) as hE3.
    rewrite <- (lenT_snoc2 rho ta tf) in hck.
    destruct (Ops_call_k_sound hgo hck M_T M_v hE3 (sim_ext hext hST) (sim_ext hext hSv)) as [T [t [hT [ht_v hlo]]]].
    exists T, t. repeat split; [exact hT | exact ht_v | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.App (1): AppWIH or WChild *)
  sel_hyp_ h2 happ; [| discriminate happ].
  intros M_T M_v hE hST hSv.
  sel_hyp happ hhit hbody.
  - (* AppWIH *)
    destruct (is_stem_inv hhit) as [p hp].
    destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
    destruct (layer_inv13 hlay ht) as [f_l [A_l [F_l [orig_l [B_l [_ [_ [_ [_ [_ [_ [-> _]]]]]]]]]]]].
    cbn_p_in hpp. subst p.
    destruct (w_rec_desc_sound hE hp) as [tf [TA [TF [to [TB0 [N_rec [_ [hDf [hA [hF [_ [_ [hih hdesc_fn]]]]]]]]]]]]].
    rewrite hp in hbody. cbn_p_in hbody.
    sel_hyp hbody hsym hb1; [| discriminate hb1].
    sel_hyp hb1 hnat hb2; [| discriminate hb2].
    sel_hyp hb2 hlt_c hb3; [| discriminate hb3].
    sel_hyp hb3 hdesc hcf; [| discriminate hcf].
    destruct (v_is_sym_inv hsym) as [cu hcu].
    rewrite hcu in hnat, hlt_c, hdesc. cbn_p_in hnat. cbn_p_in hlt_c. cbn_p_in hdesc.
    destruct (symAt_nat_lt rho cu hnat hlt_c) as [tc htc].
    pose proof (hdesc_fn cu tc htc hdesc) as hwd.
    assert (hDc : Den rho (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m (pair_snd_m op)))) tc).
    { cbn_p. rewrite hcu. exact (DSym _ htc). }
    exact (Ops_fn_call_sound hlt hgo hE hDf hA hF
      (fun tx hDx => eq_ind tc (fun t => BLo N TA t -> forall B, EvalsTo TF t B -> exists y, EvalsTo tf t y /\ BUp N B y)
        (hih tc hwd) tx (eq_sym (den_det hDx hDc)))
      hcf M_T M_v hE hST hSv).
  - (* WChild *)
    sel_hyp hbody hsym h1a; [| discriminate h1a].
    sel_hyp h1a hwf h1b; [| discriminate h1b].
    destruct (v_wf_den _ _ hwf) as [tb hDb].
    sel_hyp h1b hhit2 h2a; [| discriminate h2a].
    destruct (is_stem_inv hhit2) as [p hp].
    destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
    destruct (layer_inv14 hlay ht) as [u2 [u [sv [A [B [t2 [tu [tv1 [TA [TB [-> [hu2 [hu [hsv [hA [hB [htu [htot hch]]]]]]]]]]]]]]]]]].
    assert (ef : resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op)) = TFork N2 u2).
    { destruct (v_is_sym_inv hsym) as [fu hfu].
      cbn_p. rewrite hfu in hk |- *. cbn_p_in hk. rewrite hk. reflexivity. }
    cbn_p_in hpp. subst p.
    rewrite hp in h2a. cbn_p_in h2a.
    sel_hyp h2a hb1 h3a; [| discriminate h3a].
    destruct (is_stem_inv hb1) as [b1 hb1_eq].
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    destruct (eval_mach_sim hE0 (sim_den (DMRun _ hB hsv (DSNil _))) hb1_eq) as [TB1 [hTB1 hDB1]].
    rewrite hb1_eq in h3a. cbn_p_in h3a.
    sel_hyp h3a hgoB hck; [| discriminate hck].
    destruct (hgo rho env _ (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m op)))) hgoB
        (MDone TB1) (MDone tb) hE0 (sim_den (DMDone _ hDB1)) (sim_den (DMDone _ hDb)))
      as [TB1' [tb' [hTB1' [htb' hloB]]]].
    pose proof (mAdvance_det _ _ _ hTB1' (reaches_done _)) as ->.
    pose proof (mAdvance_det _ _ _ htb' (reaches_done _)) as ->.
    pose proof (BLo_le _ _ hlt TB1 tb hloB) as hloB_N.
    destruct (htot TB1 hTB1 tb hloB_N) as [tc hfc].
    pose proof (hch TB1 hTB1 tb tc hloB_N hfc) as hw_c.
    assert (hstep : WStep (BLo N) TB tc tu).
    { rewrite htu. exact (WStepChild _ _ tv1 t2 TB1 tb tc hTB1 hloB_N hfc). }
    pose proof (ext_app rho (tc :: nil)) as hext.
    pose proof (symAt_len rho tc nil) as hrhoc.
    assert (hLw : LayerSat (rho ++ tc :: nil) N (TFork N11 (TFork (lenT rho) (TFork A B)))).
    { exact (LSW _ _ hrhoc (den_ext hext hA) (den_ext hext hB) hw_c). }
    assert (hE1 : EnvSat (rho ++ tc :: nil) N0
        (TFork (TFork N12 (TFork (lenT rho) (TFork u B)))
          (TFork (TFork N11 (TFork (lenT rho) (TFork A B))) env))).
    { exact (ESConsWSub _ (le_of_lt_n hlt) hrhoc (symAt_ext hext hu)
        (den_ext hext hB) hstep (ESCons _ hLw (envSat_ext hext hE))). }
    assert (hDf : Den (rho ++ tc :: nil) (resolve_head_m (natToTree 16) env (pair_fst_m (pair_snd_m op))) t2).
    { rewrite ef. exact (DSym _ (symAt_ext hext hu2)). }
    pose proof (ESCons _ (LSMemo _ _ hDf (den_ext hext hDb) hrhoc hfc) hE1) as hE2.
    rewrite <- (lenT_snoc rho tc) in hck.
    destruct (Ops_call_k_sound hgo hck M_T M_v hE2 (sim_ext hext hST) (sim_ext hext hSv)) as [T [t [hT [ht_v hlo]]]].
    exists T, t. repeat split; [exact hT | exact ht_v | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

(* ================================================================ *)
(* 8. Compositional Engine & Stack Soundness (`ValidStack` -> Sound)*)
(* ================================================================ *)

Lemma eff_engine_step_sound {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree} (hsound : SoundHandler hM)
  {fl1 : Tree} (ih : GoOk (flen fl1) (eff_engine_m h hC1 hM fl1))
  {rho : list Tree} {env goal pf : Tree}
  (hr : selT (env_pruned_m env) TLeaf
    (selT (is_eff_op_m pf)
      (selT (v_is_stem_v_m (pair_snd_m (pair_fst_m pf)))
        (selT (is_stem_m (eval_goal_m fl1 env goal (pair_snd_m (pair_snd_m (pair_fst_m pf)))))
          (hM (eff_engine_c2 h hC1 hM fl1) (eff_engine_m h hC1 hM fl1)
            (TFork fl1 (TFork (TFork env (lenT rho))
              (TFork (TFork
                (TFork TLeaf (pair_fst_m (pair_fst_m (eval_goal_m fl1 env goal (pair_snd_m (pair_snd_m (pair_fst_m pf)))))))
                (TFork TLeaf (pair_snd_m (pair_fst_m (eval_goal_m fl1 env goal (pair_snd_m (pair_snd_m (pair_fst_m pf))))))))
                (TFork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf))))))
          (TStem TLeaf))
        (hM (eff_engine_c2 h hC1 hM fl1) (eff_engine_m h hC1 hM fl1)
          (TFork fl1 (TFork (TFork env (lenT rho))
            (TFork goal (TFork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf)))))))
      (TStem TLeaf)) = TLeaf) :
  GoalOk (S (flen fl1)) rho env goal.
Proof.
  sel_hyp hr hp hr1.
  - intros M_T M_v hE _ _. exfalso. exact (env_not_pruned hE hp).
  - sel_hyp_ hr1 hr2; [| discriminate hr2].
    sel_hyp_ hr2 hr3.
    + sel_hyp hr3 heg hh; [| discriminate hh].
      destruct (is_stem_inv heg) as [p hp'].
      rewrite hp' in hh. cbn_p_in hh.
      pose proof (hsound (flen fl1) (S (flen fl1)) _ _ fl1 rho env _ _ _ (nat_lt_succ_self _) ih hh) as hgd.
      intros M_T M_v hE hST hSv.
      destruct (eval_goal_sim hE hST hSv hp') as [tv [vv [T [t [ep [hRT [hDT [hRt hDt]]]]]]]].
      rewrite ep in hgd. cbn_p_in hgd.
      destruct (hgd (MDone T) (MDone t) hE (sim_den (DMDone _ hDT)) (sim_den (DMDone _ hDt)))
        as [T' [t' [hT' [ht' hlo]]]].
      pose proof (mAdvance_det _ _ _ hT' (reaches_done _)) as ->.
      pose proof (mAdvance_det _ _ _ ht' (reaches_done _)) as ->.
      exists T, t. repeat split; [exact hRT | exact hRt | exact hlo].
    + exact (hsound (flen fl1) (S (flen fl1)) _ _ fl1 rho env goal _ _ (nat_lt_succ_self _) ih hr3).
Qed.

Theorem eff_engine_sound (h : Tree) (hC1 : Tree -> (Tree -> Tree) -> Tree)
  (hM : Tree -> (Tree -> Tree) -> Tree -> Tree) (hsound : SoundHandler hM) :
  forall fl, GoOk (flen fl) (eff_engine_m h hC1 hM fl).
Proof.
  intro fl.
  induction fl as [| fl1 ih | a _ fl1 ih].
  - intros rho env goal pf hr. discriminate hr.
  - intros rho env goal pf hr. exact (eff_engine_step_sound hsound ih hr).
  - intros rho env goal pf hr. exact (eff_engine_step_sound hsound ih hr).
Qed.

Theorem check_eff_m_sound {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree} (hsound : SoundHandler hM)
  {fuel T v pf : Tree} (hchk : check_eff_m h hC1 hM fuel T v pf = TLeaf) :
  SemInhabits T v.
Proof.
  destruct (eff_engine_sound h hC1 hM hsound fuel nil TLeaf
      (TFork (TFork TLeaf (TStem T)) (TFork TLeaf (TStem v))) pf hchk
      (MDone T) (MDone v) (ESNil _)
      (sim_den (DMDone _ (DConc _ T))) (sim_den (DMDone _ (DConc _ v))))
    as [T' [v' [hT' [hv' hlo]]]].
  pose proof (mAdvance_det _ _ _ hT' (reaches_done T)) as ->.
  pose proof (mAdvance_det _ _ _ hv' (reaches_done v)) as ->.
  intros lvl P hP.
  exact (proj1 (bridge (S (flen fuel)) lvl T P hP v) hlo).
Qed.

Theorem validStack_lifted_sound {h : Tree} (hv : ValidStack h) :
  exists (hC1 : Tree -> (Tree -> Tree) -> Tree) (hM : Tree -> (Tree -> Tree) -> Tree -> Tree),
    (forall go goM, (forall r, EvalsTo go r (goM r)) -> EvalsTo h go (hC1 go goM)) /\
    (forall go goM, (forall r, EvalsTo go r (goM r)) -> forall fr, EvalsTo (hC1 go goM) fr (hM go goM fr)) /\
    SoundHandler hM.
Proof.
  induction hv as [
    | h0 h' _ ih hev
    | h0 h' _ ih hev
    | h0 h' _ ih hev
    | h0 h' _ ih hev
    | h0 h' _ ih hev].
  - exists h_fail_c1, h_fail_m. repeat split; [exact h_fail_l1 | exact h_fail_l2 | exact h_fail_sound].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_pure_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_pure_c2 h0 c1 m), (h_pure_m h0 c1 m).
    repeat split; [exact (h_pure_l2 h0 c1 m hl1 hl2) | exact (h_pure_l3 h0 c1 m hl1 hl2) | exact (chain_h_sound Ops_pure_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_pi_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_pi_c2 h0 c1 m), (h_pi_m h0 c1 m).
    repeat split; [exact (h_pi_l2 h0 c1 m hl1 hl2) | exact (h_pi_l3 h0 c1 m hl1 hl2) | exact (chain_h_sound Ops_pi_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_univ_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_univ_c2 h0 c1 m), (h_univ_m h0 c1 m).
    repeat split; [exact (h_univ_l2 h0 c1 m hl1 hl2) | exact (h_univ_l3 h0 c1 m hl1 hl2) | exact (chain_h_sound Ops_univ_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_ind_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_ind_c2 h0 c1 m), (h_ind_m h0 c1 m).
    repeat split; [exact (h_ind_l2 h0 c1 m hl1 hl2) | exact (h_ind_l3 h0 c1 m hl1 hl2) | exact (chain_h_sound Ops_ind_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_w_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_w_c2 h0 c1 m), (h_w_m h0 c1 m).
    repeat split; [exact (h_w_l2 h0 c1 m hl1 hl2) | exact (h_w_l3 h0 c1 m hl1 hl2) | exact (chain_h_sound Ops_w_step_sound hs)].
Qed.

(* ================================================================ *)
(* 9. Stack Monotonicity (`H_PURE <= H_BASE <= H_IND <= H_FULL`)    *)
(* ================================================================ *)

Definition GoLe (f g : Tree -> Tree) : Prop :=
  forall r, f r = TLeaf -> g r = TLeaf.

Lemma Ops_call_k_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  {fl ctx goal k arg : Tree} :
  Ops_call_k_m g1 m1 fl ctx goal k arg = TLeaf ->
  Ops_call_k_m g2 m2 fl ctx goal k arg = TLeaf.
Proof.
  intro h. unfold Ops_call_k_m in h |- *.
  sel_hyp h hs hr; [rewrite hs; exact (hle _ hr) | discriminate hr].
Qed.

Lemma Ops_hyp_branch_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  {fl ctx goal k br env0 steps m0 : Tree} :
  Ops_hyp_branch_m g1 m1 fl ctx goal k br env0 steps m0 = TLeaf ->
  Ops_hyp_branch_m g2 m2 fl ctx goal k br env0 steps m0 = TLeaf.
Proof.
  intro h. unfold Ops_hyp_branch_m in h |- *.
  generalize dependent (m_steps_env_m fl env0 TLeaf steps m0). intros m h.
  sel_hyp h hfk h0; [| rewrite (selT_ne hfk); exact (Ops_call_k_mono hle h0)].
  rewrite hfk.
  sel_hyp h0 h1 h2.
  - rewrite h1. sel_hyp h2 h3 h4; [rewrite h3; reflexivity | rewrite (selT_ne h3); exact (Ops_call_k_mono hle h4)].
  - rewrite (selT_ne h1). sel_hyp h2 h3 h4;
      [rewrite h3; exact (Ops_call_k_mono hle h4) | rewrite (selT_ne h3); exact (Ops_call_k_mono hle h4)].
Qed.

Lemma Ops_univ_fam_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  {fl ctx lvl A fam k : Tree} :
  Ops_univ_fam_m g1 m1 fl ctx lvl A fam k = TLeaf ->
  Ops_univ_fam_m g2 m2 fl ctx lvl A fam k = TLeaf.
Proof.
  intro h. unfold Ops_univ_fam_m in h |- *.
  sel_hyp h h1 h2; [| discriminate h2].
  rewrite (Ops_call_k_mono (g2 := g2) hle h1).
  sel_hyp h2 h3 h4; [rewrite h3; exact (Ops_call_k_mono hle h4) | rewrite (selT_ne h3); exact (Ops_call_k_mono hle h4)].
Qed.

Lemma Ops_univ_of_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  {fl ctx k hd tv vv : Tree} :
  Ops_univ_of_m g1 m1 fl ctx k hd tv vv = TLeaf ->
  Ops_univ_of_m g2 m2 fl ctx k hd tv vv = TLeaf.
Proof.
  intro h. unfold Ops_univ_of_m in h |- *.
  sel_hyp h h1 h2; [| discriminate h2].
  rewrite h1. sel_hyp h2 h3 h4; [| discriminate h4].
  rewrite h3. exact (Ops_univ_fam_mono hle h4).
Qed.

Lemma Ops_fn_call_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  {fl ctx goal f A fam x steps pf_x k : Tree} :
  Ops_fn_call_m g1 m1 fl ctx goal f A fam x steps pf_x k = TLeaf ->
  Ops_fn_call_m g2 m2 fl ctx goal f A fam x steps pf_x k = TLeaf.
Proof.
  intro h. unfold Ops_fn_call_m in h |- *.
  sel_hyp h hwf h1; [| discriminate h1].
  rewrite hwf. sel_hyp h1 hgoX h2; [| discriminate h2].
  rewrite (hle _ hgoX). sel_hyp h2 hs hck; [| discriminate hck].
  rewrite hs. exact (Ops_call_k_mono hle hck).
Qed.

Lemma Ops_pure_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_pure_step_m g1 m1 fr = TLeaf -> Ops_pure_step_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold Ops_pure_step_m in h |- *.
  sel_hyp h hfk h0; [| discriminate h0]. rewrite hfk.
  (* Check *)
  sel_hyp h0 t0 hr.
  - rewrite t0. sel_hyp hr hdg hb; [| discriminate hb]. rewrite hdg.
    sel_hyp hb hEq hr1; [rewrite hEq; exact hr1 |]. rewrite (selT_ne hEq).
    sel_hyp hr1 hSig hr2; [| rewrite (selT_ne hSig); exact hr2]. rewrite hSig.
    sel_hyp hr2 hvf hr3; [| discriminate hr3]. rewrite hvf.
    destruct (and_inv hr3) as [c1 c2].
    rewrite (Ops_call_k_mono (g2 := g2) hle c1), (Ops_call_k_mono (g2 := g2) hle c2). reflexivity.
  - rewrite (selT_ne t0).
    (* Unpack *)
    sel_hyp hr t2 hr1.
    + rewrite t2. sel_hyp hr1 hsig hb; [rewrite hsig; exact (Ops_call_k_mono hle hb) |].
      rewrite (selT_ne hsig). sel_hyp hb hsnd hb1; [| discriminate hb1]. rewrite hsnd.
      sel_hyp hb1 hev hck; [rewrite hev; exact (Ops_call_k_mono hle hck) | discriminate hck].
    + rewrite (selT_ne t2).
      (* StepHyp *)
      sel_hyp hr1 t3 hr2.
      * rewrite t3. sel_hyp hr2 hhp hb; [| discriminate hb]. rewrite hhp.
        sel_hyp hb hfk2 hb1; [| discriminate hb1]. rewrite hfk2.
        sel_hyp hb1 hd hb2; [rewrite hd; exact hb2 |]. rewrite (selT_ne hd).
        sel_hyp hb2 hst hb3; [| discriminate hb3]. rewrite hst.
        sel_hyp hb3 hnil hb4; [rewrite hnil; exact (Ops_call_k_mono hle hb4) |]. rewrite (selT_ne hnil).
        sel_hyp hb4 hfk_st hb5; [| discriminate hb5]. rewrite hfk_st.
        sel_hyp hb5 hfres hb6; [| discriminate hb6]. rewrite hfres.
        sel_hyp hb6 hcs hb7; [| discriminate hb7]. rewrite hcs.
        destruct (and_inv hb7) as [b1 b2].
        rewrite (Ops_hyp_branch_mono (g2 := g2) hle b1), (Ops_hyp_branch_mono (g2 := g2) hle b2). reflexivity.
      * rewrite (selT_ne t3).
        (* Split *)
        sel_hyp hr2 t4 hr3.
        -- rewrite t4. sel_hyp hr3 hnat hb1; [| discriminate hb1]. rewrite hnat.
           sel_hyp hb1 hlt hb2; [| discriminate hb2]. rewrite hlt.
           sel_hyp hb2 hop hb3; [| discriminate hb3]. rewrite hop.
           destruct (and_inv hb3) as [c0 c12]. destruct (and_inv c12) as [c1 c2].
           rewrite (Ops_call_k_mono (g2 := g2) hle c0), (Ops_call_k_mono (g2 := g2) hle c1),
                   (Ops_call_k_mono (g2 := g2) hle c2). reflexivity.
        -- rewrite (selT_ne t4).
           (* SplitEq *)
           sel_hyp hr3 t5 hr4.
           ++ rewrite t5. sel_hyp hr4 ha1 hb1; [| discriminate hb1]. rewrite ha1.
              sel_hyp hb1 hb1' hb2; [| discriminate hb2]. rewrite hb1'.
              sel_hyp hb2 ha2 hb3; [| discriminate hb3]. rewrite ha2.
              sel_hyp hb3 hb2' hb4; [| discriminate hb4]. rewrite hb2'.
              destruct (and_inv hb4) as [c1 c2].
              rewrite (Ops_call_k_mono (g2 := g2) hle c1), (Ops_call_k_mono (g2 := g2) hle c2). reflexivity.
           ++ rewrite (selT_ne t5).
              (* Cut *)
              sel_hyp hr4 t6 hr5.
              ** rewrite t6. sel_hyp hr5 hgoC hck; [| discriminate hck].
                 rewrite (hle _ hgoC). exact (Ops_call_k_mono hle hck).
              ** rewrite (selT_ne t6).
                 (* StepGoal *)
                 sel_hyp hr5 t7 hr6; [| discriminate hr6].
                 rewrite t7. exact (Ops_call_k_mono hle hr6).
Qed.

Lemma Ops_univ_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_univ_step_m g1 m1 fr = TLeaf -> Ops_univ_step_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold Ops_univ_step_m in h |- *.
  sel_hyp h hchk h0; [| discriminate h0]. rewrite hchk.
  sel_hyp h0 hdg h1; [| discriminate h1]. rewrite hdg.
  sel_hyp h1 habs hr; [rewrite habs; exact hr |]. rewrite (selT_ne habs).
  sel_hyp hr hu h2; [| discriminate h2]. rewrite hu.
  sel_hyp h2 hsym h3; [rewrite hsym; exact h3 |]. rewrite (selT_ne hsym).
  sel_hyp h3 heq h4; [rewrite heq; exact h4 |]. rewrite (selT_ne heq).
  sel_hyp h4 hsig h5; [rewrite hsig; exact (Ops_univ_fam_mono hle h5) |].
  rewrite (selT_ne hsig). exact h5.
Qed.

Lemma Ops_pi_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_pi_step_m g1 m1 fr = TLeaf -> Ops_pi_step_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold Ops_pi_step_m in h |- *.
  sel_hyp h hfk h0; [| discriminate h0]. rewrite hfk.
  sel_hyp h0 t0 hr.
  - rewrite t0. sel_hyp hr hdg hb; [| discriminate hb]. rewrite hdg.
    sel_hyp hb hpi hck; [rewrite hpi; exact (Ops_call_k_mono hle hck) |].
    rewrite (selT_ne hpi). exact (Ops_univ_of_mono hle hck).
  - rewrite (selT_ne t0). sel_hyp hr t1 hr1; [| discriminate hr1]. rewrite t1.
    sel_hyp hr1 hfc hb; [| discriminate hb]. rewrite hfc.
    sel_hyp hb hhit hcf; [| discriminate hcf]. rewrite hhit.
    exact (Ops_fn_call_mono hle hcf).
Qed.

Lemma Ops_ind_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_ind_step_m g1 m1 fr = TLeaf -> Ops_ind_step_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold Ops_ind_step_m in h |- *.
  sel_hyp h hfk h0; [| discriminate h0]. rewrite hfk.
  sel_hyp h0 t0 hr.
  - rewrite t0. sel_hyp hr hdg hb; [| discriminate hb]. rewrite hdg.
    sel_hyp hb hfix hb1; [| discriminate hb1]. rewrite hfix.
    sel_hyp hb1 hpi hck; [| discriminate hck]. rewrite hpi.
    exact (Ops_call_k_mono hle hck).
  - rewrite (selT_ne t0). sel_hyp hr t1 hr1; [| discriminate hr1]. rewrite t1.
    sel_hyp hr1 hhit hb1; [| discriminate hb1]. rewrite hhit.
    sel_hyp hb1 hwf hb2; [| discriminate hb2]. rewrite hwf.
    sel_hyp hb2 hsub hcf; [| discriminate hcf]. rewrite hsub.
    exact (Ops_fn_call_mono hle hcf).
Qed.

Lemma eff_engine_mono_step
  {m1 m2 : Tree -> (Tree -> Tree) -> Tree -> Tree}
  {g1 g2 : Tree} {f1 f2 : Tree -> Tree} {fr1 fr2 : Tree}
  (hstep : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 ->
    forall fr, m1 g1 f1 fr = TLeaf -> m2 g2 f2 fr = TLeaf)
  (ih : GoLe f1 f2) {fl1 r : Tree}
  (h : selT (env_pruned_m (pair_fst_m (pair_fst_m r))) TLeaf
    (selT (is_eff_op_m (pair_snd_m (pair_snd_m r)))
      (selT (v_is_stem_v_m (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m r)))))
        (selT (is_stem_m (eval_goal_m fl1 (pair_fst_m (pair_fst_m r)) (pair_fst_m (pair_snd_m r))
            (pair_snd_m (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m r)))))))
          (m1 g1 f1 fr1) (TStem TLeaf))
        (m1 g1 f1 fr2))
      (TStem TLeaf)) = TLeaf) :
  selT (env_pruned_m (pair_fst_m (pair_fst_m r))) TLeaf
    (selT (is_eff_op_m (pair_snd_m (pair_snd_m r)))
      (selT (v_is_stem_v_m (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m r)))))
        (selT (is_stem_m (eval_goal_m fl1 (pair_fst_m (pair_fst_m r)) (pair_fst_m (pair_snd_m r))
            (pair_snd_m (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m r)))))))
          (m2 g2 f2 fr1) (TStem TLeaf))
        (m2 g2 f2 fr2))
      (TStem TLeaf)) = TLeaf.
Proof.
  sel_hyp h hp h1; [rewrite hp; reflexivity |].
  rewrite (selT_ne hp).
  sel_hyp h1 hop h2; [| discriminate h2].
  rewrite hop.
  sel_hyp h2 hchk h3.
  - rewrite hchk. sel_hyp h3 heg hm; [| discriminate hm].
    rewrite heg. exact (hstep g1 g2 f1 f2 ih _ hm).
  - rewrite (selT_ne hchk). exact (hstep g1 g2 f1 f2 ih _ h3).
Qed.

Theorem eff_engine_mono (h1 h2 : Tree)
  (c1 c2 : Tree -> (Tree -> Tree) -> Tree)
  (m1 m2 : Tree -> (Tree -> Tree) -> Tree -> Tree)
  (hstep : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 ->
    forall fr, m1 g1 f1 fr = TLeaf -> m2 g2 f2 fr = TLeaf) :
  forall fl, GoLe (eff_engine_m h1 c1 m1 fl) (eff_engine_m h2 c2 m2 fl).
Proof.
  intro fl.
  induction fl as [| fl1 ih | a _ fl1 ih].
  - intros r h. discriminate h.
  - intros r h. exact (eff_engine_mono_step hstep ih h).
  - intros r h. exact (eff_engine_mono_step hstep ih h).
Qed.

Theorem H_PURE_le_H_BASE (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree)
  (h : H_PURE_m g1 f1 fr = TLeaf) : H_BASE_m g2 f2 fr = TLeaf.
Proof.
  unfold H_PURE_m in h. unfold H_BASE_m, H_PURE_m.
  sel_hyp h h1 hf; [| discriminate hf].
  apply selT_or_right, selT_or_right.
  rewrite (Ops_pure_step_mono hle fr h1). reflexivity.
Qed.

Theorem H_BASE_le_H_IND (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree)
  (h : H_BASE_m g1 f1 fr = TLeaf) : H_IND_m g2 f2 fr = TLeaf.
Proof.
  unfold H_BASE_m in h. unfold H_IND_m, H_BASE_m.
  apply selT_or_right.
  sel_hyp h h1 h2; [rewrite (Ops_pi_step_mono hle fr h1); reflexivity |].
  apply selT_or_right.
  sel_hyp h2 h3 h4; [rewrite (Ops_univ_step_mono hle fr h3); reflexivity |].
  apply selT_or_right.
  unfold H_PURE_m in h4 |- *.
  sel_hyp h4 h5 hf; [rewrite (Ops_pure_step_mono hle fr h5); reflexivity | discriminate hf].
Qed.

Theorem H_IND_le_H_FULL (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree)
  (h : H_IND_m g1 f1 fr = TLeaf) : H_FULL_m g2 f2 fr = TLeaf.
Proof.
  unfold H_IND_m in h. unfold H_FULL_m, H_IND_m.
  apply selT_or_right.
  sel_hyp h h1 h2; [rewrite (Ops_ind_step_mono hle fr h1); reflexivity |].
  apply selT_or_right.
  unfold H_BASE_m in h2 |- *.
  sel_hyp h2 ha hb; [rewrite (Ops_pi_step_mono hle fr ha); reflexivity |].
  apply selT_or_right.
  sel_hyp hb hc hd; [rewrite (Ops_univ_step_mono hle fr hc); reflexivity |].
  apply selT_or_right.
  unfold H_PURE_m in hd |- *.
  sel_hyp hd he hf; [rewrite (Ops_pure_step_mono hle fr he); reflexivity | discriminate hf].
Qed.
