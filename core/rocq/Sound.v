(*
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Modular Handler Soundness (Rocq 9)
  ============================================================================================
  100% constructive mirror of `core/lean/Sound.lean` (zero axioms).
  Each handler proves SoundHandler independently. dispatch_h_sound composes
  the layers and eff_engine_sound covers every ValidStack.
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Store Model Recursors.
Import KernelTree KernelLift.
Open Scope list_scope.
Strategy opaque [
  v_wf_m resolve_head_m deep_resolve_m v_subterm_eq_m check_eq_go_m
  m_steps_env_go_m m_steps_env_m eval_mach_m eval_goal_m
  Ty_wait_dat_m Ty_wait_pair_m Ty_univ_level_m Ty_is_pred_m Ty_assume_m Ty_assume_val_m Ty_assume_verified_m
  env_lookup_tagged_m env_has_pair_m env_has_eq_m env_has_neq_m env_w_desc_m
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
(* 1. Proof size, Goal Soundness, and Handler Soundness Interfaces        *)
(* ================================================================ *)

Fixpoint proofSize (f : Tree) : nat :=
  match f with
  | TLeaf => 0
  | TStem x => S (proofSize x)
  | TFork l r => S (Nat.max (proofSize l) (proofSize r))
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
  forall N0 N go goM rho env goal op k,
    N0 < N ->
    GoOk N0 goM ->
    hM go goM (TFork (TFork env (lenT rho)) (TFork goal (TFork op k))) = TLeaf ->
    GoalOk N rho env goal.

Theorem h_fail_sound : SoundHandler h_fail_m.
Proof.
  intros N0 N go goM rho env goal op k hlt hgo h. discriminate h.
Qed.

Theorem dispatch_h_sound {proj : Tree -> Tree} {stepM nextM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hs : SoundHandler stepM) (hn : SoundHandler nextM) :
  SoundHandler (fun go goM fr =>
    selT (is_stem_m (proj (pair_fst_m (pair_snd_m (pair_snd_m fr)))))
      (stepM go goM (TFork (pair_fst_m fr) (TFork (pair_fst_m (pair_snd_m fr))
        (TFork (pair_fst_m (proj (pair_fst_m (pair_snd_m (pair_snd_m fr)))))
            (pair_snd_m (pair_snd_m (pair_snd_m fr)))))))
      (nextM go goM fr)).
Proof.
  intros N0 N go goM rho env goal op k hlt hgo h.
  sel_hyp_ h h1.
  - cbn_p_in h1. exact (hs N0 N go goM rho env goal _ k hlt hgo h1).
  - exact (hn N0 N go goM rho env goal op k hlt hgo h1).
Qed.

Lemma sim_done_inv {rho : list Tree} {v : Tree} {M : Machine}
  (h : Sim rho (TFork TLeaf v) M) :
  exists t, Reaches M t /\ Den rho v t.
Proof.
  destruct h as [M' [hd hr]].
  inversion hd as [v0 t hD | |]; subst.
  exists t. split; [exact (hr t (reaches_done t)) | exact hD].
Qed.

(* ================================================================ *)
(* 2. Shared Handler Helpers                                        *)
(* ================================================================ *)

Lemma Ops_hyp_branch_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree}
  {env_c env0 goal pf_br steps m0 : Tree} {rho : list Tree}
  (hgo : GoOk N0 goM) (hE : EnvSat rho N0 env0) (hI : InvSim rho m0)
  (h : Ops_hyp_branch_m go goM (TFork env_c (lenT rho)) goal pf_br env0 steps m0 = TLeaf) :
  GoalOk N0 rho env0 goal.
Proof.
  unfold Ops_hyp_branch_m in h. cbn_p_in h.
  pose proof (m_steps_env_inv hE steps hI) as hI1.
  generalize dependent (m_steps_env_m env0 TLeaf steps m0). intros m h hI1.
  sel_hyp h hfk h0; [| exact (hgo rho env0 goal pf_br h0)].
  destruct (is_fork_inv hfk) as [t0 [d0 ->]]. cbn_p_in h0.
  sel_hyp h0 hd hres.
  - pose proof (tree_eq_inv _ _ hd) as ->.
    sel_hyp hres hfls hck; [| exact (hgo rho env0 goal pf_br hck)].
    destruct hI1 as [hhalt | [M' [hdm hr]]]; [discriminate hhalt |].
    inversion hdm as [vv0 tv0 hrv | |]; subst.
    pose proof (resolve_env_sound hE hrv) as hrv'.
    fold_subst env0.
    rewrite (tree_eq_inv _ _ hfls) in hrv'.
    pose proof (den_conc_inv hrv') as ht'.
    pose proof (mAdvance_det _ _ _ hr (reaches_done _)) as e3.
    rewrite ht' in e3. discriminate e3.
  - sel_hyp hres hst h2; [| exact (hgo rho env0 goal pf_br h2)].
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
    exact (hgo rho _ goal pf_br h2 M_T M_v hE1 hST hSv).
Qed.

Lemma Ops_univ_fam_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree}
  {env A fam k_cont TA TF : Tree} {rho : list Tree} {k : nat}
  (hgo : GoOk N0 goM) (hE : EnvSat rho N0 env) (hA : Den rho A TA) (hF : Den rho fam TF)
  (h : Ops_univ_fam_m go goM (TFork env (lenT rho)) (natToTree k) A fam k_cont = TLeaf) :
  exists PA, TySem k TA PA /\
    (forall a, PA a -> exists B, EvalsTo TF a B) /\
    (forall a B, PA a -> EvalsTo TF a B -> exists Q, TySem k B Q).
Proof.
  unfold Ops_univ_fam_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 hgoA hrest; [| discriminate hrest].
  destruct (hgo rho env _ (pair_fst_m k_cont) hgoA (MDone (tUniv k)) (MDone TA)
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
      destruct (hgo (rho ++ a :: nil) _ _ (pair_snd_m k_cont) hgoB (MDone (tUniv k)) (MRun TF a nil)
          hE1 (sim_den (DMDone _ (DConc _ _)))
          (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hF) (DSym _ (symAt_len rho a nil)) (DSNil _))))
        as [_ [B [_ [hB _]]]].
      exists B. exact hB.
  - intros a B ha hFB.
    sel_hyp hrest hk hgoB.
    + destruct (v_k_shaped_sound hk hF) as [TB [-> hTB]].
      pose proof (evalsTo_det _ _ _ _ hFB (evals_K TB a)) as ->.
      destruct (hgo rho env _ (pair_snd_m k_cont) hgoB (MDone (tUniv k)) (MDone TB)
          hE (sim_den (DMDone _ (DConc _ _))) (sim_den (DMDone _ hTB)))
        as [Tu2 [TB' [hTu2 [hTB' hloB]]]].
      pose proof (mAdvance_det _ _ _ hTu2 (reaches_done _)) as ->.
      pose proof (mAdvance_det _ _ _ hTB' (reaches_done _)) as ->.
      exact (BLo_univ_inv _ _ _ hloB).
    + assert (hE1 : EnvSat (rho ++ a :: nil) N0 (Ty_assume_m env A (lenT rho))).
      { exact (Ty_assume_sound (envSat_ext (ext_app rho (a :: nil)) hE) (symAt_len rho a nil)
          (den_ext (ext_app rho (a :: nil)) hA) (proj2 (bridge (S N0) k TA PA hPA a) ha)). }
      rewrite <- (lenT_snoc rho a) in hgoB.
      destruct (hgo (rho ++ a :: nil) _ _ (pair_snd_m k_cont) hgoB (MDone (tUniv k)) (MRun TF a nil)
          hE1 (sim_den (DMDone _ (DConc _ _)))
          (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hF) (DSym _ (symAt_len rho a nil)) (DSNil _))))
        as [Tu2 [B' [hTu2 [hB' hloB]]]].
      pose proof (mAdvance_det _ _ _ hTu2 (reaches_done _)) as ->.
      pose proof (evalsTo_det _ _ _ _ hB' hFB) as ->.
      exact (BLo_univ_inv _ _ _ hloB).
Qed.

Lemma Ops_univ_of_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree}
  {env k_cont hd tv vv T t : Tree} {rho : list Tree}
  (hgo : GoOk N0 goM) (hE : EnvSat rho N0 env) (hDT : Den rho tv T) (hDt : Den rho vv t)
  (h : Ops_univ_of_m go goM (TFork env (lenT rho)) k_cont hd tv vv = TLeaf) :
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
  {env goal f A fam x steps pf_x k tf TA TF : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM) (hE : EnvSat rho N env)
  (hf : Den rho f tf) (hA : Den rho A TA) (hF : Den rho fam TF)
  (hcall : forall tx, Den rho x tx -> BLo N TA tx -> forall B, EvalsTo TF tx B ->
    exists y, EvalsTo tf tx y /\ BUp N B y)
  (h : Ops_fn_call_m go goM (TFork env (lenT rho)) goal f A fam x steps pf_x k = TLeaf) :
  GoalOk N rho env goal.
Proof.
  unfold Ops_fn_call_m in h. cbn_p_in h.
  sel_hyp h hwf h1; [| discriminate h1].
  destruct (v_wf_den hwf) as [tx hx].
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
  pose proof (envSat_push_memo hE1
      (LSMemo _ _ (den_ext (ext_app rho (y :: nil)) hf)
        (den_ext (ext_app rho (y :: nil)) hx) (symAt_len rho y nil) hfy)) as hE2.
  rewrite hrv in hck. cbn_p_in hck. rewrite <- (lenT_snoc rho y) in hck.
  intros M_T M_v _ hST hSv.
  destruct (hgo (rho ++ y :: nil) _ goal k hck M_T M_v hE2
      (sim_ext (ext_app rho (y :: nil)) hST) (sim_ext (ext_app rho (y :: nil)) hSv))
    as [T [t [hT [ht hlo]]]].
  exists T, t. repeat split; [exact hT | exact ht | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

(* ================================================================ *)
(* 3. Handler 1: `Ops.pure_step`                                    *)
(* ================================================================ *)

Theorem Ops_pure_step_sound : SoundHandler Ops_pure_step_m.
Proof.
  intros N0 N go goM rho env goal op k hlt hgo h.
  unfold Ops_pure_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  (* PureOp.Check (0) *)
  sel_hyp_ h0 h1.
  { intros M_T M_v hE hST hSv.
    sel_hyp h1 hdg hbody; [| discriminate hbody].
    destruct (is_stem_inv hdg) as [p hp].
    destruct (eval_goal_sim hE hST hSv hp) as [tv [vv [T [t [ep [hRT [hDT [hRt hDt]]]]]]]].
    rewrite hp, ep in hbody. cbn_p_in hbody.
    (* Eq_h *)
    sel_hyp hbody heq_p hEq.
    - destruct (is_stem_inv heq_p) as [ab hab].
      destruct (Ty_wait_pair_sound hE hab hDT) as [va [vb [ta [tb [eab [eT [ha hb]]]]]]].
      rewrite hab, eab in hEq. cbn_p_in hEq.
      sel_hyp hEq hlf hceq; [| discriminate hceq].
      pose proof (v_is_leaf_sound hlf hDt) as ->.
      pose proof (proj1 (check_eq_sound hE ha hb) (tree_eq_inv _ _ hceq)) as <-.
      rewrite eT in hRT.
      exists (tEq ta ta), TLeaf. repeat split; [exact hRT | exact hRt |].
      apply BLo_of_LoK. rewrite tyKind_eq. split; reflexivity.
    - (* Sigma_h *)
      sel_hyp hEq hsig_p hSig.
      + destruct (is_stem_inv hsig_p) as [af haf].
        destruct (Ty_wait_pair_sound hE haf hDT) as [va [vf [TA [TF [eaf [eT [hA hF]]]]]]].
        rewrite haf, eaf in hSig. cbn_p_in hSig.
        sel_hyp hSig hvf hrest0; [| discriminate hrest0].
        destruct (v_is_fork_sound hvf hDt) as [v1 [v2 [et [hv1 hv2]]]].
        sel_hyp_ hrest0 hrest; [| discriminate hrest].
        sel_hyp hrest hgo1 hgo2; [| discriminate hgo2].
        pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
        destruct (hgo rho env _ (pair_fst_m k) hgo1 (MDone TA) (MDone v1)
            hE0 (sim_den (DMDone _ hA)) (sim_den (DMDone _ hv1)))
          as [TA' [v1' [hTA' [hv1' hlo1]]]].
        pose proof (mAdvance_det _ _ _ hTA' (reaches_done _)) as ->.
        pose proof (mAdvance_det _ _ _ hv1' (reaches_done _)) as ->.
        destruct (hgo rho env _ (pair_snd_m k) hgo2 (MRun TF v1 nil) (MDone v2)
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
        pose proof (Ty_is_pred_sound hpred_b hDT) as hp_shape.
        assert (hev : EvalsTo T t tTrue).
        { sel_hyp hP hk hP1.
          - destruct (and_inv hk) as [hks hr].
            destruct (v_k_shaped_sound hks hDT) as [w [-> hw]].
            rewrite (tree_eq_inv _ _ hr) in hw. pose proof (den_conc_inv hw) as ->.
            exact (K_eval_true t).
          - sel_hyp hP1 hhp hP2.
            + destruct (has_pair_sat (es_pred _ _ _ hE) hhp ltac:(discriminate)) as [l [hlay [ht [hk1 hk2]]]].
              destruct (layer_inv3 hlay ht) as [k0 [P0 [t0 [tP0 [-> [hk0 [hP0 hev']]]]]]].
              cbn_p_in hk1. cbn_p_in hk2. subst k0 P0.
              rewrite (den_det hDt hk0), (den_det hDT hP0). exact hev'.
            + sel_hyp hP2 hstem hrv_eq; [| discriminate hrv_eq].
              destruct (is_stem_inv hstem) as [rv hrv].
              destruct (eval_mach_sim hE (sim_den (DMRun _ hDT hDt (DSNil _))) hrv) as [r [hRr hDr]].
              rewrite hrv in hrv_eq. cbn_p_in hrv_eq.
              rewrite (tree_eq_inv _ _ hrv_eq) in hDr. pose proof (den_conc_inv hDr) as ->.
              exact hRr. }
        exists T, t. repeat split; [exact hRT | exact hRt |].
        apply BLo_of_LoK. rewrite (tyKind_pred T hp_shape). exact hev. }
  (* ProofOp.Unpack (1) *)
  sel_hyp_ h1 h2.
  { intros M_T M_v hE hST hSv.
    sel_hyp h2 hhit hbody.
    - (* Sigma unpack *)
      destruct (is_stem_inv hhit) as [p hp].
      destruct (lookup_tagged_sat (es_facts _ _ _ hE) hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
      destruct (layer_inv4 hlay ht) as [k0 [A [fam [tu [TA [TF [-> [hk0 [hA [hF [v1 [v2 [-> [hv1 hv2]]]]]]]]]]]]]].
      cbn_p_in hk. cbn_p_in hpp. subst k0 p.
      pose proof (den_sym_inv hk0) as hu0.
      rewrite hp in hbody. cbn_p_in hbody.
      pose proof (ext_app rho (v1 :: v2 :: nil)) as hex.
      pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
      assert (hE1 : EnvSat (rho ++ v1 :: v2 :: nil) N0 (Ty_assume_m env A (lenT rho))).
      { exact (Ty_assume_sound (envSat_ext hex hE0) (symAt_len rho v1 (v2 :: nil))
          (den_ext hex hA) (BUp_le _ _ hlt TA v1 hv1)). }
      assert (hE2 : EnvSat (rho ++ v1 :: v2 :: nil) N0
          (selT (is_stem_m (eval_mach_m (Ty_assume_m env A (lenT rho)) (pair_snd_m (pair_snd_m op))
              (TFork N1 (TFork fam (TFork (TFork N2 (lenT rho)) TLeaf)))))
            (Ty_assume_m (Ty_assume_m env A (lenT rho))
              (pair_fst_m (eval_mach_m (Ty_assume_m env A (lenT rho)) (pair_snd_m (pair_snd_m op))
                (TFork N1 (TFork fam (TFork (TFork N2 (lenT rho)) TLeaf)))))
              (TFork TLeaf (lenT rho)))
            (pushFact (Ty_assume_m env A (lenT rho))
                (TFork N15 (TFork (TFork N2 (TFork TLeaf (lenT rho)))
                  (TFork fam (TFork N2 (lenT rho)))))))).
      { sel_goal hs.
        - destruct (is_stem_inv hs) as [bv hbv].
          destruct (eval_mach_sim hE1
              (sim_den (DMRun _ (den_ext hex hF) (DSym _ (symAt_len rho v1 (v2 :: nil))) (DSNil _))) hbv)
            as [B [hFB hB]].
          rewrite hbv. cbn_p.
          exact (Ty_assume_sound hE1 (symAt_len1 rho v1 v2 nil) hB (BUp_le _ _ hlt B v2 (hv2 B hFB))).
        - exact (envSat_push_facts hE1 (LSSigSnd _ _ (DSym _ (symAt_len1 rho v1 v2 nil)) (den_ext hex hF)
            (DSym _ (symAt_len rho v1 (v2 :: nil)))
            (fun B hFB => BUp_le _ _ (le_of_lt_n hlt) B v2 (hv2 B hFB)))). }
      pose proof (envSat_push_subst hE2 (LSSubst _ _ (symAt_ext hex hu0)
        (den_v_fork (DSym _ (symAt_len rho v1 (v2 :: nil))) (DSym _ (symAt_len1 rho v1 v2 nil))))) as hE3.
      rewrite <- (lenT_snoc2 rho v1 v2) in hbody.
      destruct (hgo (rho ++ v1 :: v2 :: nil) _ goal k hbody M_T M_v hE3 (sim_ext hex hST) (sim_ext hex hSv))
        as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
    - (* SigSnd unpack *)
      sel_hyp hbody hhit2 hbody2; [| discriminate hbody2].
      destruct (is_stem_inv hhit2) as [p hp].
      destruct (lookup_tagged_sat (es_facts _ _ _ hE) hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
      destruct (layer_inv15 hlay ht) as [k0 [fam [arg [t2 [TF [ta [-> [hk0 [hfam [harg hv2]]]]]]]]]].
      cbn_p_in hk. cbn_p_in hpp. subst k0 p.
      pose proof (den_sym_inv hk0) as hu2.
      rewrite hp in hbody2. cbn_p_in hbody2.
      sel_hyp hbody2 hbs hck; [| discriminate hck].
      destruct (is_stem_inv hbs) as [bv hbv].
      destruct (eval_mach_sim hE (sim_den (DMRun _ hfam harg (DSNil _))) hbv) as [B [hFB hB]].
      rewrite hbv in hck. cbn_p_in hck.
      pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
      pose proof (Ty_assume_sound hE0 hu2 hB (BUp_le _ _ hlt B t2 (hv2 B hFB))) as hE1.
      destruct (hgo rho _ goal k hck M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.StepHyp (2) *)
  sel_hyp_ h2 h3.
  { intros M_T M_v hE hST hSv.
    sel_hyp h3 hhp hbody; [| discriminate hbody].
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    destruct (has_pair_sat (es_pred _ _ _ hE0) hhp ltac:(discriminate)) as [l [hlay [ht [hk1 hk2]]]].
    destruct (layer_inv3 hlay ht) as [k0 [P0 [t0 [tP0 [-> [hk0 [hP0 hev]]]]]]].
    cbn_p_in hk1. cbn_p_in hk2.
    rewrite hk1 in hk0. rewrite hk2 in hP0.
    pose proof (den_sym_inv hk0) as hu0.
    pose proof (m_step_core_inv (resolve_env_sound hE0 hP0)
      (resolve_env_sound hE0 (DSym _ hu0)) (DSNil _) hev) as hI0.
    pose proof (m_steps_env_inv hE0 (pair_snd_m (pair_snd_m (pair_snd_m op))) hI0) as hI1.
    unfold m_steps_hyp_m in hbody. fold_subst env. cbn_p_in hI1.
    generalize dependent (m_steps_env_m env TLeaf (pair_snd_m (pair_snd_m (pair_snd_m op)))
      (m_step_core_go_m TLeaf (resolve_head_m (read activeStore Subst env) (pair_fst_m (pair_snd_m (pair_snd_m op))))
        (resolve_head_m (read activeStore Subst env) (TFork N2 (pair_fst_m (pair_snd_m op)))) TLeaf)).
    intros m hbody hI1.
    sel_hyp hbody hfk h1a; [| discriminate h1a].
    destruct (is_fork_inv hfk) as [t0' [d0 ->]]. cbn_p_in h1a.
    sel_hyp h1a hd hr.
    - pose proof (tree_eq_inv _ _ hd) as ->.
      destruct hI1 as [hhalt | [M' [hdm hreach]]]; [discriminate hhalt |].
      inversion hdm as [vv0 tv0 hrv | |]; subst.
      pose proof (resolve_env_sound hE0 hrv) as hrv'.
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
          destruct (hgo rho _ goal k h4a M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
          exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
        * sel_hyp h4a hfk_st h5a; [| discriminate h5a].
          sel_hyp h5a hfres h6a; [| discriminate h6a].
          sel_hyp h6a hcs hbr0.
          -- sel_hyp_ hbr0 hbr; [| discriminate hbr].
             destruct (and_inv hbr) as [hbr1 hbr2].
             destruct hst0 as [| | fn tfn st' fs' hfn hst' |];
               [discriminate hfk_st | destruct (and_inv hfres) as [_ e]; discriminate e | | destruct (and_inv hfres) as [_ e]; discriminate e].
             cbn_p_in hcs. cbn_p_in hbr1. cbn_p_in hbr2.
             destruct (is_stem_inv hcs) as [bp hbp].
             assert (hbp_fk : exists tv_br fv_br, bp = TFork tv_br fv_br).
             { unfold decode_branch_fn_m in hbp.
               sel_hyp_ hbp h1; [| discriminate h1].
               sel_hyp_ h1 h2; [injection h2 as <-; eauto | discriminate h2]. }
             destruct hbp_fk as [tv_br [fv_br ->]].
             rewrite hbp in hbr1, hbr2. cbn_p_in hbr1. cbn_p_in hbr2.
             destruct (decode_branch_fn_sound hbp hfn) as [tth [tel [hdth [hdel [hevT hevF]]]]].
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
                exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
          -- sel_hyp hbr0 hiw hsig1; [| discriminate hsig1].
             sel_hyp hsig1 hfk_sd hsig2; [| discriminate hsig2].
             destruct hst0 as [| | fn tfn st' fs' hfn hst' |];
               [discriminate hfk_st | destruct (and_inv hfres) as [_ e]; discriminate e | | destruct (and_inv hfres) as [_ e]; discriminate e].
             cbn_p_in hiw. cbn_p_in hfk_sd. cbn_p_in hsig2.
             destruct (and_inv hfk_sd) as [hfk1 hfk2].
             destruct (Ty_wait_dat_sound hE0 hiw hfn) as [p_sd [-> hdp]].
             destruct (v_is_fork_sound hfk1 hdp) as [tfam [tvv [-> [hfam hvv]]]].
             destruct (v_is_fork_sound hfk2 hvv) as [tv1 [tv2 [-> [hv1 hv2]]]].
             destruct (reaches_evals_inv hreach) as [r [hr hd']].
             cbn [mDeliver] in hd'.
             destruct (reaches_evals_inv hd') as [y [hy hd2]].
             sel_hyp hsig2 htl_nil hsig3.
             ++ pose proof (is_leaf_inv htl_nil) as es. rewrite es in hst'. inversion hst'; subst.
                destruct r as [| rc | ra rb].
                ** destruct (sigma_then_leaf_inv hy) as [f1 [hf1 hf2]].
                   pose proof (learn_stuck_sound hE0 hq hw hr) as hE1.
                   assert (hrun : Reaches (MRun tfam tv1 (FTo tv2 :: nil)) TLeaf).
                   { exact (reaches_of_evalsTo tfam tv1 f1 (FTo tv2 :: nil) TLeaf hf1
                       (reaches_of_evalsTo f1 tv2 y nil TLeaf hf2 hd2)). }
                   assert (hIbr : InvSim rho (TFork N1 (TFork (v_left_m (Ty_wait_dat_m env fn))
                       (TFork (v_left_m (v_right_m (Ty_wait_dat_m env fn)))
                         (TFork (TFork TLeaf (v_right_m (v_right_m (Ty_wait_dat_m env fn)))) TLeaf))))).
                   { right. eexists. split; [exact (DMRun rho hfam hv1 (DSTo rho hv2 (DSNil rho))) | exact hrun]. }
                   destruct (Ops_hyp_branch_sound hgo hE1 hIbr hsig3 M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
                   exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
                ** cbn [mDeliver] in hd2. exfalso. exact (sigma_then_nonleaf (r := TStem rc) ltac:(discriminate) hy (eq_sym (mAdvance_det _ _ _ hd2 (reaches_done _)))).
                ** cbn [mDeliver] in hd2. exfalso. exact (sigma_then_nonleaf (r := TFork ra rb) ltac:(discriminate) hy (eq_sym (mAdvance_det _ _ _ hd2 (reaches_done _)))).
             ++ sel_hyp hsig3 hfk_tl hsig4; [| discriminate hsig4].
                sel_hyp hsig4 hfres2 hsig5; [| discriminate hsig5].
                sel_hyp hsig5 hcs2 hsig6; [| discriminate hsig6].
                sel_hyp_ hsig6 hbr; [| discriminate hbr].
                destruct (and_inv hbr) as [hbr1 hbr2].
                destruct hst' as [| | fn2 tfn2 st2 fs2 hfn2 hst2 |];
                  [discriminate hfk_tl | destruct (and_inv hfres2) as [_ e]; discriminate e | | destruct (and_inv hfres2) as [_ e]; discriminate e].
                cbn_p_in hcs2. cbn_p_in hbr1. cbn_p_in hbr2.
                destruct (is_stem_inv hcs2) as [bp2 hbp2].
                assert (hbp2_fk : exists tv2_br fv2_br, bp2 = TFork tv2_br fv2_br).
                { unfold decode_branch_fn_m in hbp2.
                  sel_hyp_ hbp2 h1; [| discriminate h1].
                  sel_hyp_ h1 h2; [injection h2 as <-; eauto | discriminate h2]. }
                destruct hbp2_fk as [tv2_br [fv2_br ->]].
                rewrite hbp2 in hbr2. cbn_p_in hbr2.
                destruct (decode_branch_fn_sound hbp2 hfn2) as [_ [tel2 [_ [hdel2 [_ hevF2]]]]].
                destruct r as [| rc | ra rb].
                ** destruct (sigma_then_leaf_inv hy) as [f1 [hf1 hf2]].
                   pose proof (learn_stuck_sound hE0 hq hw hr) as hE1.
                   assert (hrun : Reaches (MRun tfam tv1 (FTo tv2 :: FRes tfn2 :: fs2)) TLeaf).
                   { exact (reaches_of_evalsTo tfam tv1 f1 (FTo tv2 :: FRes tfn2 :: fs2) TLeaf hf1
                       (reaches_of_evalsTo f1 tv2 y (FRes tfn2 :: fs2) TLeaf hf2 hd2)). }
                   assert (hIbr : InvSim rho (TFork N1 (TFork (v_left_m (Ty_wait_dat_m env fn))
                       (TFork (v_left_m (v_right_m (Ty_wait_dat_m env fn)))
                         (TFork (TFork TLeaf (v_right_m (v_right_m (Ty_wait_dat_m env fn))))
                           (TFork (TFork N1 fn2) st2)))))).
                   { right. eexists. split; [exact (DMRun rho hfam hv1 (DSTo rho hv2 (DSRes rho hfn2 hst2))) | exact hrun]. }
                   destruct (Ops_hyp_branch_sound hgo hE1 hIbr hbr1 M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
                   exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
                ** pose proof (sigma_then_nonleaf (r := TStem rc) ltac:(discriminate) hy) as hne.
                   cbn [mDeliver] in hd2.
                   destruct (reaches_evals_inv hd2) as [y2 [hy2 hd3]].
                   pose proof (evalsTo_det _ _ _ _ hy2 (hevF2 y hne)) as ->.
                   pose proof (inv_deliver hst2 hdel2 hd3) as hIbr.
                   destruct (Ops_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv) as [T [t [hRT [hRt hlo]]]].
                   exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
                ** pose proof (sigma_then_nonleaf (r := TFork ra rb) ltac:(discriminate) hy) as hne.
                   cbn [mDeliver] in hd2.
                   destruct (reaches_evals_inv hd2) as [y2 [hy2 hd3]].
                   pose proof (evalsTo_det _ _ _ _ hy2 (hevF2 y hne)) as ->.
                   pose proof (inv_deliver hst2 hdel2 hd3) as hIbr.
                   destruct (Ops_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv) as [T [t [hRT [hRt hlo]]]].
                   exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.Split (3) *)
  sel_hyp_ h3 h4.
  { intros M_T M_v hE hST hSv.
    sel_hyp h4 hnat hsp1; [| discriminate hsp1].
    sel_hyp hsp1 hlt_u hsp2; [| discriminate hsp2].
    sel_hyp_ hsp2 hsp3; [| discriminate hsp3].
    sel_hyp_ hsp3 hsp4; [| discriminate hsp4].
    sel_hyp_ hsp4 hsp5; [| discriminate hsp5].
    destruct (symAt_nat_lt rho _ hnat hlt_u) as [tu hsu].
    destruct (and_inv hsp5) as [hc0 h2a].
    destruct (and_inv h2a) as [hc1 hc2].
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    destruct tu as [| c | a b].
    - pose proof (envSat_push_subst hE0 (LSSubst _ _ hsu (DConc _ TLeaf))) as hE1.
      destruct (hgo rho _ goal (pair_fst_m k) hc0 M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
    - pose proof (ext_app rho (c :: nil)) as hex.
      pose proof (envSat_push_subst (envSat_ext hex hE0)
          (LSSubst _ _ (symAt_ext hex hsu) (den_v_stem (DSym _ (symAt_len rho c nil))))) as hE1.
      rewrite <- (lenT_snoc rho c) in hc1.
      destruct (hgo (rho ++ c :: nil) _ goal (pair_fst_m (pair_snd_m k)) hc1 M_T M_v hE1 (sim_ext hex hST) (sim_ext hex hSv)) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
    - pose proof (ext_app rho (a :: b :: nil)) as hex.
      pose proof (envSat_push_subst (envSat_ext hex hE0)
          (LSSubst _ _ (symAt_ext hex hsu)
            (den_v_fork (DSym _ (symAt_len rho a (b :: nil))) (DSym _ (symAt_len1 rho a b nil))))) as hE1.
      rewrite <- (lenT_snoc2 rho a b) in hc2.
      destruct (hgo (rho ++ a :: b :: nil) _ goal (pair_snd_m (pair_snd_m k)) hc2 M_T M_v hE1 (sim_ext hex hST) (sim_ext hex hSv)) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.SplitEq (4) *)
  sel_hyp_ h4 h5.
  { intros M_T M_v hE hST hSv.
    sel_hyp_ h5 hse1; [| discriminate hse1].
    sel_hyp_ hse1 hse1b; [| discriminate hse1b].
    sel_hyp_ hse1b hse2; [| discriminate hse2].
    sel_hyp hse2 hwfa hse3; [| discriminate hse3].
    sel_hyp hse3 hwfb hse4; [| discriminate hse4].
    destruct (v_wf_den hwfa) as [ta hda].
    destruct (v_wf_den hwfb) as [tb hdb].
    destruct (and_inv hse4) as [hct hcf].
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    destruct (tree_eq_m ta tb) as [| s | l r] eqn:hteq.
    - pose proof (tree_eq_inv ta tb hteq) as ->.
      pose proof (assume_eq_pair_sound hE0 hda hdb) as hE1.
      destruct (hgo rho _ goal (pair_fst_m k) hct M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
    - assert (hne : ta <> tb).
      { intro e. subst tb. rewrite tree_eq_refl in hteq. discriminate hteq. }
      pose proof (envSat_push_eqs hE0 (LSNeq _ _ hda hdb hne)) as hE1.
      destruct (hgo rho _ goal (pair_snd_m k) hcf M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
    - assert (hne : ta <> tb).
      { intro e. subst tb. rewrite tree_eq_refl in hteq. discriminate hteq. }
      pose proof (envSat_push_eqs hE0 (LSNeq _ _ hda hdb hne)) as hE1.
      destruct (hgo rho _ goal (pair_snd_m k) hcf M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
      exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.Cut (5) *)
  sel_hyp_ h5 h6.
  { intros M_T M_v hE hST hSv.
    sel_hyp h6 hgoC hck; [| discriminate hck].
    set (T_cut := pair_fst_m (pair_snd_m op)).
    set (v_cut := pair_fst_m (pair_snd_m (pair_snd_m op))).
    set (pf_cut := pair_snd_m (pair_snd_m (pair_snd_m op))).
    destruct (hgo rho env _ pf_cut hgoC (MDone T_cut) (MDone v_cut)
        (envSat_le (le_of_lt_n hlt) hE) (sim_den (DMDone _ (DConc _ T_cut))) (sim_den (DMDone _ (DConc _ v_cut))))
      as [T' [v' [hT' [hv' hloC]]]].
    pose proof (mAdvance_det _ _ _ hT' (reaches_done _)) as ->.
    pose proof (mAdvance_det _ _ _ hv' (reaches_done _)) as ->.
    pose proof (BLo_BUp (S N0) T_cut v_cut hloC) as hUpC.
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    pose proof (Ty_assume_verified_sound hE0 hUpC) as hE1.
    destruct (hgo rho _ goal k hck M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
    exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.StepGoal (6) *)
  sel_hyp_ h6 hsg; [| discriminate hsg].
  intros M_T M_v hE hST hSv.
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  pose proof (m_steps_env_sim hE0 (pair_fst_m (pair_snd_m op)) (m_resume_sim hST)) as hST'.
  pose proof (m_steps_env_sim hE0 (pair_snd_m (pair_snd_m op)) (m_resume_sim hSv)) as hSv'.
  destruct (hgo rho env _ k hsg M_T M_v hE0 hST' hSv') as [T [t [hRT [hRt hlo]]]].
  exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

(* ================================================================ *)
(* 4. Handler 2: `Ops.univ_step`                                    *)
(* ================================================================ *)

Theorem Ops_univ_step_sound : SoundHandler Ops_univ_step_m.
Proof.
  intros N0 N go goM rho env goal op k hlt hgo h.
  unfold Ops_univ_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  intros M_T M_v hE hST hSv.
  sel_hyp h0 hdg hbody; [| discriminate hbody].
  destruct (is_stem_inv hdg) as [p hp].
  destruct (eval_goal_sim hE hST hSv hp) as [tv [vv [T [t [ep [hRT [hDT [hRt hDt]]]]]]]].
  rewrite hp, ep in hbody. cbn_p_in hbody.
  (* Abstract type variable hit *)
  sel_hyp hbody h1s h1b.
  - sel_hyp h1b hlu h2b; [| discriminate h2b].
    sel_hyp h2b h2s hhp; [| discriminate hhp].
    destruct (v_is_sym_inv h1s) as [X ->].
    destruct (v_is_sym_inv h2s) as [u ->].
    destruct (is_stem_inv hlu) as [k_t hk_t].
    destruct (lookup_tagged_sat (es_facts _ _ _ hE) hk_t ltac:(discriminate)) as [l1 [hlay1 [ht1 [hk1 _]]]].
    destruct (layer_inv7 hlay1 ht1) as [k0_v [T0 [k0 [-> [hk0 [P hP]]]]]].
    cbn_p_in hk1. subst k0_v.
    pose proof (den_det hk0 hDT) as ->.
    destruct (has_pair_sat (es_facts _ _ _ hE) hhp ltac:(discriminate)) as [l2 [hlay2 [ht2 [hk2a hk2b]]]].
    destruct (layer_inv8 hlay2 ht2) as [u0 [X1 [a0 [T1 [-> [hu0 [hX1 hup]]]]]]].
    cbn_p_in hk2a. cbn_p_in hk2b. subst u0 X1.
    pose proof (den_sym_inv hDt) as hDts. rewrite hu0 in hDts. injection hDts as <-.
    pose proof (den_sym_inv hDT) as hDTs. rewrite hX1 in hDTs. injection hDTs as <-.
    exists T1, a0. repeat split; [exact hRT | exact hRt | exact (exact_transfer k0 N (S N) T1 a0 P hP hup)].
  - (* Universe formation *)
    sel_hyp h1b hu hU; [| discriminate hU].
    destruct (is_stem_inv hu) as [lvl hlvl].
    destruct (Ty_univ_level_sound hE hlvl hDT) as [k0 [-> eT]].
    rewrite hlvl in hU. cbn_p_in hU.
    rewrite eT in hRT.
    (* UnivVar *)
    sel_hyp hU hlu hnlt.
    + destruct (is_stem_inv hlu) as [jv hjv].
      destruct (lookup_tagged_sat (es_facts _ _ _ hE) hjv ltac:(discriminate)) as [l [hlay [ht [hk hv]]]].
      destruct (layer_inv7 hlay ht) as [k0_v [t0 [j0 [-> [hk0 [P hP]]]]]].
      cbn_p_in hk. cbn_p_in hv. subst k0_v jv.
      pose proof (den_det hk0 hDt) as ->.
      rewrite hjv in hnlt. cbn_p_in hnlt.
      pose proof (nat_not_lt_le _ _ (not_inv hnlt)) as hle.
      exists (tUniv k0), t. repeat split; [exact hRT | exact hRt |].
      apply BLo_of_LoK. rewrite tyKind_univ. exists P. exact (tySem_cumul j0 k0 hle t P hP).
    + (* UnivEq *)
      sel_hyp hnlt heq_p hU2.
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
              pose proof (Ty_is_pred_sound hlt_jk hDt) as hp_shape.
              exists (tUniv k0), t. repeat split; [exact hRT | exact hRt |].
              apply BLo_of_LoK. rewrite tyKind_univ.
              exists (fun v => EvalsTo t v tTrue). exact (TyPred _ k0 t hp_shape).
Qed.

(* ================================================================ *)
(* 5. Handler 3: `Ops.pi_step`                                      *)
(* ================================================================ *)

Theorem Ops_pi_step_sound : SoundHandler Ops_pi_step_m.
Proof.
  intros N0 N go goM rho env goal op k hlt hgo h.
  unfold Ops_pi_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  (* PiOp.Check (0): IntroPi or UnivPi *)
  sel_hyp_ h0 h1.
  { intros M_T M_v hE hST hSv.
    sel_hyp h1 hdg hbody; [| discriminate hbody].
    destruct (is_stem_inv hdg) as [p hp].
    destruct (eval_goal_sim hE hST hSv hp) as [tv [vv [T [f [ep [hRT [hDT [hRf hDf]]]]]]]].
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
      destruct (hgo (rho ++ a :: nil) _ _ k hck (MRun TF a nil) (MRun f a nil) hE1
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
  sel_hyp happ hhit hcf; [| discriminate hcf].
  destruct (and_inv hhit) as [_ hp].
  destruct (has_pair_sat (es_facts _ _ _ hE) hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
  destruct (layer_inv5 hlay ht) as [f' [A' [F' [tf [TA [TF [-> [hDf [hA [hF hpi]]]]]]]]]].
  cbn_p_in hk. cbn_p_in hpp. rewrite hk in hDf. rewrite <- hpp in hcf. cbn_p_in hcf.
  exact (Ops_fn_call_sound hlt hgo hE hDf hA hF (fun tx _ => hpi tx) hcf M_T M_v hE hST hSv).
Qed.

(* ================================================================ *)
(* 6. Handler 4: `Ops.ind_step`                                     *)
(* ================================================================ *)

Theorem Ops_ind_step_sound : SoundHandler Ops_ind_step_m.
Proof.
  intros N0 N go goM rho env goal op k hlt hgo h.
  unfold Ops_ind_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  (* IndOp.Check (0): IntroRec *)
  sel_hyp_ h0 h1.
  { intros M_T M_v hE hST hSv.
    sel_hyp h1 hdg hbody; [| discriminate hbody].
    destruct (is_stem_inv hdg) as [p hp].
    destruct (eval_goal_sim hE hST hSv hp) as [tv [vv [T [f [ep [hRT [hDT [hRf hDf]]]]]]]].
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
    pose proof (envSat_push_facts hE1 hRec) as hE2.
    rewrite <- (lenT_snoc rho z) in hck.
    pose proof (unfold_fix_app_sim (den_ext hext hDf) (DSym _ (symAt_len rho z nil))) as hSimV.
    destruct (hgo (rho ++ z :: nil) _ _ k hck (MRun TF z nil) (MRun f z nil) hE2
        (sim_den (DMRun _ (den_ext hext hF) (DSym _ (symAt_len rho z nil)) (DSNil _)))
        hSimV) as [B [y [hFB [hfy hlo]]]].
    exists B, y. repeat split; [exact hFB | exact hfy | exact (BLo_le _ _ hlt B y hlo)]. }
  (* IndOp.App (1): AppIH *)
  sel_hyp_ h1 h2.
  { intros M_T M_v hE hST hSv.
    sel_hyp h2 hhit h2a; [| discriminate h2a].
    sel_hyp h2a hwf h3; [| discriminate h3].
    destruct (is_stem_inv hhit) as [p hp].
    destruct (lookup_tagged_sat (es_facts _ _ _ hE) hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
    destruct (layer_inv6 hlay ht) as [f0 [A0 [F0 [orig0 [tf [TA [TF [to [-> [hDf [hA [hF [ho hih]]]]]]]]]]]]].
    cbn_p_in hk. cbn_p_in hpp. subst p.
    rewrite hp in h3. cbn_p_in h3.
    destruct (v_wf_den hwf) as [tx hDx].
    sel_hyp h3 hsub hcf; [| discriminate hcf].
    pose proof (strict_subterm_sound (deep_sound (es_subst _ _ _ hE) hDx)
      (deep_sound (es_subst _ _ _ hE) ho) hsub) as hsub'.
    rewrite hk in hDf.
    exact (Ops_fn_call_sound hlt hgo hE hDf hA hF
      (fun tx' hDx' => eq_ind tx (fun t => BLo N TA t -> forall B, EvalsTo TF t B -> exists y, EvalsTo tf t y /\ BUp N B y)
        (hih tx hsub') tx' (eq_sym (den_det hDx' hDx)))
      hcf M_T M_v hE hST hSv). }
  (* IndOp.Lex (2): Nested lexicographic induction on an active LRec *)
  sel_hyp_ h2 hlex; [| discriminate hlex].
  intros M_T M_v hE hST hSv.
  sel_hyp hlex hdg hbody; [| discriminate hbody].
  destruct (is_stem_inv hdg) as [p hp].
  destruct (eval_goal_sim hE hST hSv hp) as [tv [vv [T [g [ep [hRT [hDT [hRg hDg]]]]]]]].
  rewrite hp, ep in hbody. cbn_p_in hbody.
  sel_hyp hbody hpi_p hrec_chk; [| discriminate hrec_chk].
  destruct (is_stem_inv hpi_p) as [af haf].
  destruct (Ty_wait_pair_sound hE haf hDT) as [va [vf [TA [TF [eaf [eT [hA hF]]]]]]].
  rewrite haf, eaf in hrec_chk. cbn_p_in hrec_chk.
  sel_hyp hrec_chk hrec_s hstep_chk; [| discriminate hstep_chk].
  destruct (is_stem_inv hrec_s) as [pr hpr].
  destruct (lookup_tagged_sat (es_facts _ _ _ hE) hpr ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
  destruct (layer_inv6 hlay ht) as [h0_v [A0 [F0 [orig0 [th [_ [_ [to [-> [hDh [_ [_ [ho _]]]]]]]]]]]]].
  cbn_p_in hk. cbn_p_in hpp. rewrite hk in hDh. subst pr.
  rewrite hpr in hstep_chk. cbn_p_in hstep_chk.
  set (handle := resolve_head_m (read activeStore Subst env) (pair_fst_m (pair_snd_m op))) in *.
  assert (hDimpl : Den rho
      (selT (is_stem_m (env_lookup_tagged_m (read activeStore Eqs env) N2 handle))
        (pair_fst_m (env_lookup_tagged_m (read activeStore Eqs env) N2 handle))
        handle) th).
  { sel_goal heq_s; [| exact hDh].
    destruct (is_stem_inv heq_s) as [gv hgv].
    destruct (lookup_tagged_sat (es_eqs _ _ _ hE) hgv ltac:(discriminate)) as [l2 [hlay2 [ht2 [hk2 hv2]]]].
    destruct (layer_inv2 hlay2 ht2) as [a2 [b2 [t2 [-> [ha2 hb2]]]]].
    cbn_p_in hk2. cbn_p_in hv2. rewrite hk2 in ha2. rewrite hv2 in hb2.
    rewrite hgv. cbn_p.
    rewrite (den_det hDh ha2). exact hb2. }
  sel_hyp hstep_chk hev_s heq_chk; [| discriminate heq_chk].
  destruct (is_stem_inv hev_s) as [vv_chk hvv_chk].
  destruct (eval_mach_sim hE (unfold_fix_app_sim hDimpl ho) hvv_chk) as [tg_chk [hEv_chk hDg_chk]].
  rewrite hvv_chk in heq_chk. cbn_p_in heq_chk.
  sel_hyp heq_chk hceq hck; [| discriminate hck].
  pose proof (proj1 (check_eq_sound hE hDg hDg_chk) (tree_eq_inv _ _ hceq)) as <-.
  rewrite eT in hRT.
  exists (tPi TA TF), g. repeat split; [exact hRT | exact hRg |].
  apply BLo_of_LoK. rewrite tyKind_pi.
  intro a2.
  refine (strictSub_ind (P := fun z => BUp N TA z -> exists B y, EvalsTo TF z B /\ EvalsTo g z y /\ BLo N B y) _ a2).
  intros z ih ha2.
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  pose proof (ext_app rho (g :: z :: nil)) as hex.
  pose proof (symAt_len rho g (z :: nil)) as hrhog.
  pose proof (symAt_len1 rho g z nil) as hrhoz.
  assert (hE1 : EnvSat (rho ++ g :: z :: nil) N0 (Ty_assume_m env va (TFork TLeaf (lenT rho)))).
  { exact (Ty_assume_sound (envSat_ext hex hE0) hrhoz (den_ext hex hA) (BUp_le _ _ hlt TA z ha2)). }
  pose proof (envSat_push_memo hE1 (LSMemo _ _ (den_ext hex hDh) (den_ext hex ho) hrhog hEv_chk)) as hE2.
  pose proof (envSat_push_eqs hE2 (LSEq _ _ (DSym _ hrhog) (den_ext hex hDg))) as hE3.
  assert (hRec : LayerSat (rho ++ g :: z :: nil) N0
      (TFork N6 (TFork (TFork N2 (lenT rho))
        (TFork (TFork va vf) (TFork N2 (TFork TLeaf (lenT rho))))))).
  { refine (LSRec _ _ (DSym _ hrhog) (den_ext hex hA) (den_ext hex hF) (DSym _ hrhoz) _).
    intros a2' hsub ha2' B' hFB'.
    pose proof (BLo_BUp N TA a2' (BLo_le _ _ (le_of_lt_n hlt) TA a2' ha2')) as ha2'_up.
    destruct (ih a2' hsub ha2'_up) as [B'' [y [hFB'' [hgy hlo']]]].
    pose proof (evalsTo_det _ _ _ _ hFB'' hFB') as ->.
    exists y. split; [exact hgy | exact (BUp_le _ _ (le_of_lt_n hlt) B' y (BLo_BUp N B' y hlo'))]. }
  pose proof (envSat_push_facts hE3 hRec) as hE4.
  rewrite <- (lenT_snoc2 rho g z) in hck.
  destruct (hgo (rho ++ g :: z :: nil) _ _ k hck (MRun TF z nil) (MRun g z nil) hE4
      (sim_den (DMRun _ (den_ext hex hF) (DSym _ hrhoz) (DSNil _)))
      (sim_den (DMRun _ (den_ext hex hDg) (DSym _ hrhoz) (DSNil _))))
    as [B [y [hFB [hgy hlo]]]].
  exists B, y. repeat split; [exact hFB | exact hgy | exact (BLo_le _ _ hlt B y hlo)].
Qed.

(* ================================================================ *)
(* 7. Handler 5: `Ops.w_step`                                       *)
(* ================================================================ *)

Theorem Ops_w_step_sound raw : SoundHandler (fun go goM => Ops_w_step_m go goM raw).
Proof.
  intros N0 N go goM rho env goal op k hlt hgo h.
  unfold Ops_w_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  (* WOp.Check (0): WHit, IntroW, IntroWRec, UnivW *)
  sel_hyp_ h0 h1.
  { intros M_T M_v hE hST hSv.
    sel_hyp h1 hdg hbody; [| discriminate hbody].
    destruct (is_stem_inv hdg) as [p hp].
    destruct (eval_goal_sim hE hST hSv hp) as [tv [vv [T [t [ep [hRT [hDT [hRt hDt]]]]]]]].
    rewrite hp, ep in hbody. cbn_p_in hbody.
    sel_hyp hbody hw_p hW.
    - destruct (is_stem_inv hw_p) as [ab hab].
      destruct (Ty_wait_pair_sound hE hab hDT) as [va [vb [TA [TB [eab [eT [hA hB]]]]]]].
      rewrite hab, eab in hW. cbn_p_in hW.
      rewrite eT in hRT.
      (* WHit *)
      sel_hyp hW hhit hW3.
      + destruct (is_stem_inv hhit) as [p_w hp_w].
        destruct (lookup_tagged_sat (es_facts _ _ _ hE) hp_w ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
        destruct (layer_inv11 hlay ht) as [k0_v [A0 [B0 [t0 [TA0 [TB0 [-> [hk0 [hA0 [hB0 hw0]]]]]]]]]].
        cbn_p_in hk. cbn_p_in hpp. subst k0_v p_w.
        pose proof (den_det hk0 hDt) as ->.
        rewrite hp_w in hW3. cbn_p_in hW3.
        sel_hyp hW3 hnat_l hW3b; [| discriminate hW3b].
        destruct (Nat_inv _ hnat_l) as [k0 hk0_eq].
        sel_hyp hW3b heqA hW4; [| discriminate hW4].
        sel_hyp hW4 heqB hW6; [| discriminate hW6].
        pose proof (proj1 (check_eq_sound hE hA0 hA) (tree_eq_inv _ _ heqA)) as ->.
        pose proof (proj1 (check_eq_sound hE hB0 hB) (tree_eq_inv _ _ heqB)) as ->.
        pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
        assert (hDT' : Den rho tv (tW TA TB)) by (rewrite eT in hDT; exact hDT).
        rewrite hk0_eq in hW6.
        destruct (hgo rho env _ k hW6 (MDone (tUniv k0)) (MDone (tW TA TB))
              hE0 (sim_den (DMDone _ (DConc _ _))) (sim_den (DMDone _ hDT')))
            as [Tu [Tw [hTu [hTw hlo]]]].
        pose proof (mAdvance_det _ _ _ hTu (reaches_done _)) as ->.
        pose proof (mAdvance_det _ _ _ hTw (reaches_done _)) as ->.
        destruct (BLo_univ_inv _ _ _ hlo) as [P hP].
        exists (tW TA TB), t. repeat split; [exact hRT | exact hRt |].
        exact (exact_transfer k0 N (S N) (tW TA TB) t P hP (WUp_to_BUp_w N TA TB t hw0)).
      + (* IntroW *)
        sel_hyp hW3 hfv hW0; [| discriminate hW0].
        destruct (v_is_fork_sound hfv hDt) as [ta [tf [et [hDa hDf]]]].
        rewrite et in hRt.
        sel_hyp_ hW0 hW1; [| discriminate hW1].
        sel_hyp hW1 hgoA hW2; [| discriminate hW2].
        pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
        destruct (hgo rho env _ (pair_fst_m k) hgoA (MDone TA) (MDone ta)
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
        destruct (hgo rho env _ (pair_snd_m k) hgoF (MDone (tPi BA (TFork TLeaf (tW TA TB)))) (MDone tf)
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
    - (* IntroWRec or UnivW *)
      sel_hyp_ hW hWrec.
      + sel_hyp_ hWrec hraw; [| discriminate hraw].
        sel_hyp hraw hpi_p hWrec2; [| discriminate hWrec2].
        destruct (is_stem_inv hpi_p) as [af haf].
        destruct (Ty_wait_pair_sound hE haf hDT) as [va [vf [TA [TF [eaf [eT [hA hF]]]]]]].
        rewrite haf, eaf in hWrec2. cbn_p_in hWrec2.
        sel_hyp hWrec2 hw_p2 hck; [| discriminate hck].
        destruct (is_stem_inv hw_p2) as [ab hab].
        pose proof (resolve_env_sound hE hA) as hAr.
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
          assert (hE1 : EnvSat (rho ++ z :: nil) N0 (Ty_assume_m env (resolve_head_m (read activeStore Subst env) va) (lenT rho))).
          { exact (Ty_assume_sound (envSat_ext hext hE0) hrhoz (den_ext hext hAr) hz_up). }
          assert (hWRec : LayerSat (rho ++ z :: nil) N0
              (TFork N13 (TFork vv (TFork (TFork (resolve_head_m (read activeStore Subst env) va) vf) (TFork (lenT rho) vwb))))).
          { refine (LSWRec _ _ hle' (den_ext hext hDt) (den_ext hext hAr) (den_ext hext hF)
              hrhoz (den_ext hext hWB) _).
            intros a' hdesc _ B' hFB'.
            destruct (ih a' hdesc) as [B'' [y [hFB'' [hfy hlo']]]].
            pose proof (evalsTo_det _ _ _ _ hFB'' hFB') as ->.
            exists y. split; [exact hfy | exact (BUp_le _ _ (le_of_lt_n hlt) B' y (BLo_BUp (S N') B' y hlo'))]. }
          pose proof (envSat_push_facts hE1 hWRec) as hE2.
          rewrite <- (lenT_snoc rho z) in hck.
          pose proof (unfold_fix_app_sim (den_ext hext hDt) (DSym _ hrhoz)) as hSimV.
          destruct (hgo (rho ++ z :: nil) _ _ k hck (MRun TF z nil) (MRun t z nil) hE2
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
  (* WOp.Unpack (1): SplitW *)
  sel_hyp_ h1 h2.
  { intros M_T M_v hE hST hSv.
    sel_hyp_ h2 hraw; [| discriminate hraw].
    sel_hyp hraw hhit hck; [| discriminate hck].
    destruct (is_stem_inv hhit) as [ab hab].
    destruct (lookup_tagged_sat (es_facts _ _ _ hE) hab ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
    destruct (layer_inv11 hlay ht) as [k0_v [A0 [B0 [tu [TA [TB [-> [hk0 [hA [hB hw]]]]]]]]]].
    cbn_p_in hk. cbn_p_in hpp. subst k0_v ab.
    pose proof (den_sym_inv hk0) as hu0.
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
          (TFork (pair_snd_m op) (TFork (TFork N2 (lenT rho)) (TFork A0 B0)))))).
    { refine (LSWF _ _ hrho2 (symAt_ext hext hu0) (DSym _ hrho1) (den_ext hext hA) (den_ext hext hB) eq_refl _ _).
      - intros TB1 hTB1 b hb. exact (htot TB1 hTB1 b (BLo_le _ _ (le_of_lt_n hlt) TB1 b hb)).
      - intros TB1 hTB1 b y hb hfy.
        exact (WUp_mono _ _ _ _ (BLo_le _ _ (le_of_lt_n hlt)) (BUp_le _ _ (le_of_lt_n hlt)) TA TB y
          (hch TB1 hTB1 b y (BLo_le _ _ (le_of_lt_n hlt) TB1 b hb) hfy)). }
    assert (hSub : LayerSat (rho ++ ta :: tf :: nil) N0
        (TFork N1 (TFork (pair_snd_m op) (v_fork_m (TFork N2 (lenT rho)) (TFork N2 (TFork TLeaf (lenT rho))))))).
    { exact (LSSubst _ _ (symAt_ext hext hu0) (den_v_fork (DSym _ hrho1) (DSym _ hrho2))). }
    pose proof (envSat_push_subst (envSat_push_facts hE1 hWF) hSub) as hE3.
    rewrite <- (lenT_snoc2 rho ta tf) in hck.
    destruct (hgo (rho ++ ta :: tf :: nil) _ goal k hck M_T M_v hE3 (sim_ext hext hST) (sim_ext hext hSv)) as [T [t [hT [ht_v hlo]]]].
    exists T, t. repeat split; [exact hT | exact ht_v | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)]. }
  (* ProofOp.App (2): AppWIH or WChild *)
  sel_hyp_ h2 happ; [| discriminate happ].
  intros M_T M_v hE hST hSv.
  sel_hyp_ happ hraw; [| discriminate hraw].
  sel_hyp hraw hhit hbody.
  - (* AppWIH *)
    destruct (is_stem_inv hhit) as [p hp].
    destruct (lookup_tagged_sat (es_facts _ _ _ hE) hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
    destruct (layer_inv13 hlay ht) as [f_l [A_l [F_l [orig_l [B_l [_ [_ [_ [_ [_ [_ [-> _]]]]]]]]]]]].
    cbn_p_in hpp. subst p.
    destruct (w_rec_desc_sound (es_facts _ _ _ hE) hp) as [tf [TA [TF [to [TB0 [N_rec [_ [hDf [hA [hF [_ [_ [hih hdesc_fn]]]]]]]]]]]]].
    rewrite hp in hbody. cbn_p_in hbody.
    sel_hyp hbody hsym hb1; [| discriminate hb1].
    sel_hyp hb1 hnat hb2; [| discriminate hb2].
    sel_hyp hb2 hlt_c hb3; [| discriminate hb3].
    sel_hyp hb3 hdesc hcf; [| discriminate hcf].
    destruct (v_is_sym_inv hsym) as [cu hcu].
    rewrite hcu in hnat, hlt_c, hdesc. cbn_p_in hnat. cbn_p_in hlt_c. cbn_p_in hdesc.
    destruct (symAt_nat_lt rho cu hnat hlt_c) as [tc htc].
    pose proof (hdesc_fn cu tc htc hdesc) as hwd.
    fold_subst env.
    assert (hDc : Den rho (resolve_head_m (read activeStore Subst env) (pair_fst_m (pair_snd_m (pair_snd_m op)))) tc).
    { cbn_p. rewrite hcu. exact (DSym _ htc). }
    exact (Ops_fn_call_sound hlt hgo hE hDf hA hF
      (fun tx hDx => eq_ind tc (fun t => BLo N TA t -> forall B, EvalsTo TF t B -> exists y, EvalsTo tf t y /\ BUp N B y)
        (hih tc hwd) tx (eq_sym (den_det hDx hDc)))
      hcf M_T M_v hE hST hSv).
  - (* WChild *)
    sel_hyp hbody hsym h1a; [| discriminate h1a].
    sel_hyp h1a hwf h1b; [| discriminate h1b].
    destruct (v_wf_den hwf) as [tb hDb].
    sel_hyp h1b hhit2 h2a; [| discriminate h2a].
    destruct (is_stem_inv hhit2) as [p hp].
    destruct (lookup_tagged_sat (es_facts _ _ _ hE) hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
    destruct (layer_inv14 hlay ht) as [u2 [u [sv [A [B [t2 [tu [tv1 [TA [TB [-> [hu2 [hu [hsv [hA [hB [htu [htot hch]]]]]]]]]]]]]]]]]].
    fold_subst env.
    assert (ef : resolve_head_m (read activeStore Subst env) (pair_fst_m (pair_snd_m op)) = TFork N2 u2).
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
    assert (hLw : LayerSat (rho ++ tc :: nil) N (TFork N11 (TFork (TFork N2 (lenT rho)) (TFork A B)))).
    { exact (LSW _ _ (DSym _ hrhoc) (den_ext hext hA) (den_ext hext hB) hw_c). }
    pose proof (envSat_push_wsub (le_of_lt_n hlt) hrhoc (symAt_ext hext hu)
        (den_ext hext hB) hstep (envSat_push_facts (envSat_ext hext hE) hLw)) as hE1.
    assert (hDf : Den (rho ++ tc :: nil) (resolve_head_m (read activeStore Subst env) (pair_fst_m (pair_snd_m op))) t2).
    { rewrite ef. exact (DSym _ (symAt_ext hext hu2)). }
    pose proof (envSat_push_memo hE1 (LSMemo _ _ hDf (den_ext hext hDb) hrhoc hfc)) as hE2.
    rewrite <- (lenT_snoc rho tc) in hck.
    destruct (hgo (rho ++ tc :: nil) _ goal k hck M_T M_v hE2 (sim_ext hext hST) (sim_ext hext hSv)) as [T [t [hT [ht_v hlo]]]].
    exists T, t. repeat split; [exact hT | exact ht_v | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

(* ================================================================ *)
(* 8. Compositional Engine & Stack Soundness (`ValidStack` -> Sound)*)
(* ================================================================ *)

Lemma proof_child_sound {N : nat} {k g1 g2 : Tree} {a b : Tree -> Tree}
  (ha : GoOk N a) (hb : GoOk N b) : GoOk N (proof_child_m k g1 a g2 b).
Proof.
  intros rho env goal pf hr. sel_hyp_ hr h; [exact (ha rho env goal pf h) | exact (hb rho env goal pf h)].
Qed.

Lemma size_max_l (m n : nat) : m <= Nat.max m n.
Proof. revert n. induction m; intros [|n]; try apply nat_le_0_l; [apply le_n | apply le_S_both; apply IHm]. Qed.
Lemma size_max_r (m n : nat) : n <= Nat.max m n.
Proof. revert n. induction m; intros [|n]; try apply nat_le_0_l; [apply le_n | apply le_S_both; apply IHm]. Qed.

Lemma size_l {l r : Tree} {N : nat} (h : proofSize (TFork l r) <= N) : proofSize l <= N.
Proof. exact (nat_le_trans _ _ _ (size_max_l _ (proofSize r)) (le_of_lt_n h)). Qed.
Lemma size_r {l r : Tree} {N : nat} (h : proofSize (TFork l r) <= N) : proofSize r <= N.
Proof. exact (nat_le_trans _ _ _ (size_max_r (proofSize l) _) (le_of_lt_n h)). Qed.

Theorem eff_engine_sound (h : Tree) (hC1 : Tree -> (Tree -> Tree) -> Tree)
  (hM : Tree -> (Tree -> Tree) -> Tree -> Tree) (hsound : SoundHandler hM) :
  forall branch N, proofSize branch <= N -> GoOk N (eff_engine_m h hC1 hM branch).
Proof.
  induction branch as [| x _ | l il r ir]; intros N bound rho env goal pf hr;
    cbn [eff_engine_m pair_fst_m pair_snd_m triT] in hr;
    sel_hyp hr hp hr1; try (intros M_T M_v hE; exfalso; exact (env_not_pruned hE hp)); try discriminate hr1.
  sel_hyp_ hr1 hr2.
  - sel_hyp_ hr2 hh; [| discriminate hh].
    exact (hsound (Nat.max (proofSize l) (proofSize r)) N _ _ rho env goal _ r bound
      (proof_child_sound (ir _ (size_max_r _ _)) (il _ (size_max_l _ _))) hh).
  - sel_hyp_ hr2 hh; [exact (il N (size_l bound) rho env goal pf hh) | exact (ir N (size_r bound) rho env goal pf hh)].
Qed.

Theorem check_eff_m_sound {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree} (hsound : SoundHandler hM)
  {T v pf : Tree} (hchk : check_eff_m h hC1 hM T v pf = TLeaf) :
  SemInhabits T v.
Proof.
  destruct (eff_engine_sound h hC1 hM hsound pf (proofSize pf) (le_n _) nil t_empty_env
      (TFork (TFork TLeaf (TStem T)) (TFork TLeaf (TStem v))) pf hchk
      (MDone T) (MDone v) ESEmpty
      (sim_den (DMDone _ (DConc _ T))) (sim_den (DMDone _ (DConc _ v))))
    as [T' [v' [hT' [hv' hlo]]]].
  pose proof (mAdvance_det _ _ _ hT' (reaches_done T)) as ->.
  pose proof (mAdvance_det _ _ _ hv' (reaches_done v)) as ->.
  intros lvl P hP.
  exact (proj1 (bridge (S (proofSize pf)) lvl T P hP v) hlo).
Qed.

Lemma symAt_len2 : forall rho a b c, symAt (rho ++ a :: b :: c :: nil)
    (TFork TLeaf (TFork TLeaf (lenT rho))) = Some c.
Proof. induction rho as [| h r IH]; intros a b c; simpl; [reflexivity | exact (IH a b c)]. Qed.

Lemma lenT_snoc3 : forall rho a b c, lenT (rho ++ a :: b :: c :: nil) =
    TFork TLeaf (TFork TLeaf (TFork TLeaf (lenT rho))).
Proof. induction rho as [| h r IH]; intros a b c; simpl; [reflexivity | rewrite IH; reflexivity]. Qed.

Lemma tree_cases_sound {n goM rho env va vf vv A F fn k}
  (ok : GoOk n goM) (he : EnvSat rho n env) (ha : Den rho va A) (hf : Den rho vf F) (hv : Den rho vv fn)
  (cases : let branches := Ops_tree_cases_m (TFork env (lenT rho)) va vf vv in
           let run := fun b p => goM (TFork (pair_fst_m b) (TFork (pair_snd_m b) p)) = TLeaf in
           run (pair_fst_m branches) (pair_fst_m k) /\
           run (pair_fst_m (pair_snd_m branches)) (pair_fst_m (pair_snd_m k)) /\
           run (pair_snd_m (pair_snd_m branches)) (pair_snd_m (pair_snd_m k))) :
  BLo (S (S n)) (tPi A F) fn.
Proof.
  apply BLo_of_LoK. rewrite tyKind_pi.
  assert (parent : forall x children, BUp (S n) A x ->
    EnvSat (rho ++ x :: children) n (Ty_assume_m env va (lenT rho))).
  { intros x children hx. pose proof (ext_app rho (x :: children)) as ex.
    exact (Ty_assume_sound (envSat_ext ex he) (symAt_len rho x children) (den_ext ex ha) hx). }
  assert (weaken : forall x, (BUp (S n) A x -> exists T y, EvalsTo F x T /\ EvalsTo fn x y /\ BLo (S n) T y) ->
    BUp (S n) A x -> exists T y, EvalsTo F x T /\ EvalsTo fn x y /\ BUp n T y).
  { intros x ih hx. destruct (ih hx) as [T [y [ht [hy hb]]]].
    exists T, y. exact (conj ht (conj hy (BUp_le _ _ (le_S _ _ (le_n n)) _ _ (BLo_BUp _ _ _ hb)))). }
  destruct cases as [leaf [stem fork]].
  cbn [Ops_tree_cases_m pair_fst_m pair_snd_m triT] in leaf, stem, fork.
  intro x. induction x as [|c ih|l il r ir]; intro hx.
  - pose proof (ext_app rho (TLeaf :: nil)) as ex.
    pose proof (envSat_push_subst (parent _ nil hx) (LSSubst _ _ (symAt_len rho _ nil) (DConc _ _))) as e.
    rewrite <- (lenT_snoc rho TLeaf) in leaf.
    exact (ok _ _ _ _ leaf _ _ e
      (sim_den (DMRun _ (den_ext ex hf) (DConc _ _) (DSNil _)))
      (sim_den (DMRun _ (den_ext ex hv) (DConc _ _) (DSNil _)))).
  - pose proof (ext_app rho (TStem c :: c :: nil)) as ex.
    pose proof (DSym _ (symAt_len1 rho (TStem c) c nil)) as hc.
    pose proof (tree_ih_sound (parent _ (c :: nil) hx) (den_ext ex ha)
      (den_ext ex hf) (den_ext ex hv) hc (weaken c ih)) as e.
    pose proof (DStem _ hc) as hd.
    pose proof (envSat_push_subst e (LSSubst _ _ (symAt_len rho _ (c :: nil)) hd)) as e'.
    rewrite <- (lenT_snoc2 rho (TStem c) c) in stem.
    exact (ok _ _ _ _ stem _ _ e'
      (sim_den (DMRun _ (den_ext ex hf) hd (DSNil _)))
      (sim_den (DMRun _ (den_ext ex hv) hd (DSNil _)))).
  - pose (x := TFork l r). pose proof (ext_app rho (x :: l :: r :: nil)) as ex.
    pose proof (DSym _ (symAt_len1 rho x l (r :: nil))) as hl.
    pose proof (DSym _ (symAt_len2 rho x l r)) as hr.
    pose proof (tree_ih_sound (parent _ (l :: r :: nil) hx) (den_ext ex ha)
      (den_ext ex hf) (den_ext ex hv) hl (weaken l il)) as e.
    pose proof (tree_ih_sound e (den_ext ex ha) (den_ext ex hf) (den_ext ex hv) hr (weaken r ir)) as e'.
    pose proof (DFork _ hl hr) as hd.
    pose proof (envSat_push_subst e' (LSSubst _ _ (symAt_len rho _ (l :: r :: nil)) hd)) as e''.
    rewrite <- (lenT_snoc3 rho x l r) in fork.
    exact (ok _ _ _ _ fork _ _ e''
      (sim_den (DMRun _ (den_ext ex hf) hd (DSNil _)))
      (sim_den (DMRun _ (den_ext ex hv) hd (DSNil _)))).
Qed.

Theorem Ops_tree_rec_step_sound : SoundHandler Ops_tree_rec_step_m.
Proof.
  intros n N go goM rho env goal op k lt ok h mt mv he st sv.
  unfold Ops_tree_rec_step_m in h. cbn_p_in h.
  destruct (and_inv (proj2 (and_inv h))) as [hg rest].
  destruct (is_stem_inv hg) as [p hp].
  destruct (eval_goal_sim he st sv hp) as [tv [vv [T [fn [-> [ht [dt [hv dv]]]]]]]].
  rewrite hp in rest. cbn_p_in rest.
  destruct (and_inv rest) as [hpi body].
  destruct (is_stem_inv hpi) as [p eq].
  destruct (Ty_wait_pair_sound he eq dt) as [va [vf [A [F [-> [-> [ha hf]]]]]]].
  rewrite eq in body.
  destruct (and_inv body) as [_ guards].
  destruct (and_inv (proj2 (and_inv (proj2 (and_inv (proj2 (and_inv guards))))))) as [hl more].
  exists (tPi A F), fn. split; [exact ht |split; [exact hv |]].
  exact (BLo_le _ _ (le_S_both lt) _ _
    (tree_cases_sound (k := k) ok (envSat_le (le_of_lt_n lt) he) ha hf dv (conj hl (and_inv more)))).
Qed.

Theorem Ops_w_rec_step_sound : SoundHandler Ops_w_rec_step_m.
Proof.
  intros n N go goM rho env goal op k lt ok h mt mv he st sv.
  unfold Ops_w_rec_step_m in h. cbn_p_in h.
  destruct (and_inv (proj2 (and_inv h))) as [hg rest].
  destruct (is_stem_inv hg) as [p hp].
  destruct (eval_goal_sim he st sv hp) as [tv [vv [T [fn [-> [ht [dt [hv dv]]]]]]]].
  rewrite hp in rest. cbn_p_in rest.
  destruct (and_inv rest) as [hpi body].
  destruct (is_stem_inv hpi) as [p eq].
  destruct (Ty_wait_pair_sound he eq dt) as [vw [vf [W [F [-> [-> [hw hf]]]]]]].
  rewrite eq in body. cbn_p_in body.
  destruct (and_inv body) as [hw' checks].
  destruct (is_stem_inv hw') as [p ew].
  destruct (Ty_wait_pair_sound he ew (resolve_env_sound he hw)) as [va [vb [A [B [-> [-> [ha hb]]]]]]].
  rewrite ew in checks. destruct (and_inv checks) as [head check].
  destruct (Ty_wait_dat_sound (h := t_w_rec_h) he head dv) as [step [-> ds]].
  pose proof (den_v_fork (den_sealed t_W_h (den_v_fork ha hb)) hf) as data.
  pose proof (den_sealed t_Pi_h (den_v_fork ha (den_v_fork (den_v_stem (den_sealed t_w_at_shape data)) hb))) as d.
  destruct (ok _ _ _ _ check _ _ (envSat_le (le_of_lt_n lt) he)
    (sim_den (DMDone _ d)) (sim_den (DMDone _ ds))) as [ty [v [et [ev valid]]]].
  pose proof (mAdvance_det _ _ _ et (reaches_done _)) as et'.
  pose proof (mAdvance_det _ _ _ ev (reaches_done _)) as ev'.
  subst ty v.
  exists (tPi (tW A B) F), (w_rec_m step). split; [exact ht |split; [exact hv |]].
  exact (BLo_le _ _ (le_S_both lt) _ _ (w_rec_sound valid)).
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
    | h0 h' _ ih hev
    | h0 h' _ ih hev
    | h0 h' _ ih hev
    | h0 h' _ ih hev].
  - exists h_fail_c1, h_fail_m. repeat split; [exact h_fail_l1 | exact h_fail_l2 | exact h_fail_sound].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_pure_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_pure_c2 h0 c1 m), (h_pure_m h0 c1 m).
    repeat split; [exact (h_pure_l2 h0 c1 m hl1 hl2) | exact (h_pure_l3 h0 c1 m hl1 hl2) | exact (dispatch_h_sound Ops_pure_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_pi_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_pi_c2 h0 c1 m), (h_pi_m h0 c1 m).
    repeat split; [exact (h_pi_l2 h0 c1 m hl1 hl2) | exact (h_pi_l3 h0 c1 m hl1 hl2) | exact (dispatch_h_sound Ops_pi_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_univ_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_univ_c2 h0 c1 m), (h_univ_m h0 c1 m).
    repeat split; [exact (h_univ_l2 h0 c1 m hl1 hl2) | exact (h_univ_l3 h0 c1 m hl1 hl2) | exact (dispatch_h_sound Ops_univ_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_ind_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_ind_c2 h0 c1 m), (h_ind_m h0 c1 m).
    repeat split; [exact (h_ind_l2 h0 c1 m hl1 hl2) | exact (h_ind_l3 h0 c1 m hl1 hl2) | exact (dispatch_h_sound Ops_ind_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_w_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_w_c2 h0 c1 m), (h_w_m h0 c1 m).
    repeat split; [exact (h_w_l2 h0 c1 m hl1 hl2) | exact (h_w_l3 h0 c1 m hl1 hl2) | exact (dispatch_h_sound (Ops_w_step_sound tTrue) hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_tree_rec_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_tree_rec_c2 h0 c1 m), (h_tree_rec_m h0 c1 m).
    repeat split; [exact (h_tree_rec_l2 h0 c1 m hl1 hl2) | exact (h_tree_rec_l3 h0 c1 m hl1 hl2) | exact (dispatch_h_sound Ops_tree_rec_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_w_rec_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_w_rec_c2 h0 c1 m), (h_w_rec_m h0 c1 m).
    repeat split; [exact (h_w_rec_l2 h0 c1 m hl1 hl2) | exact (h_w_rec_l3 h0 c1 m hl1 hl2) | exact (dispatch_h_sound Ops_w_rec_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_w_data_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_w_data_c2 h0 c1 m), (h_w_data_m h0 c1 m).
    repeat split; [exact (h_w_data_l2 h0 c1 m hl1 hl2) | exact (h_w_data_l3 h0 c1 m hl1 hl2) | exact (dispatch_h_sound (Ops_w_step_sound (TStem TLeaf)) hs)].
Qed.

(* ================================================================ *)
(* 9. Stack monotonicity for induction and eliminators              *)
(* ================================================================ *)

Definition GoLe (f g : Tree -> Tree) : Prop :=
  forall r, f r = TLeaf -> g r = TLeaf.

Lemma branch_mono {c a b x y : Tree}
  (yes : a = TLeaf -> x = TLeaf) (no : b = TLeaf -> y = TLeaf) :
  selT c a b = TLeaf -> selT c x y = TLeaf.
Proof. destruct c; assumption. Qed.

Lemma and_mono {a b x y : Tree}
  (left : a = TLeaf -> x = TLeaf) (right : b = TLeaf -> y = TLeaf)
  (h : selT a b (TStem TLeaf) = TLeaf) : selT x y (TStem TLeaf) = TLeaf.
Proof. destruct (and_inv h) as [ha hb]. rewrite (left ha), (right hb). reflexivity. Qed.

(* Steps branch on their inputs and conjoin successes from their continuations. *)
Local Ltac mono_step h :=
  repeat first [exact (fun x => x) | exact (h _) | apply branch_mono | apply and_mono | discriminate].

Lemma Ops_pure_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_pure_step_m g1 m1 fr = TLeaf -> Ops_pure_step_m g2 m2 fr = TLeaf.
Proof. unfold Ops_pure_step_m, Ops_hyp_branch_m. mono_step hle. Qed.

Lemma Ops_univ_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_univ_step_m g1 m1 fr = TLeaf -> Ops_univ_step_m g2 m2 fr = TLeaf.
Proof. unfold Ops_univ_step_m, Ops_univ_fam_m. mono_step hle. Qed.

Lemma Ops_pi_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_pi_step_m g1 m1 fr = TLeaf -> Ops_pi_step_m g2 m2 fr = TLeaf.
Proof. unfold Ops_pi_step_m, Ops_fn_call_m, Ops_univ_of_m, Ops_univ_fam_m. mono_step hle. Qed.

Lemma Ops_ind_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_ind_step_m g1 m1 fr = TLeaf -> Ops_ind_step_m g2 m2 fr = TLeaf.
Proof. unfold Ops_ind_step_m, Ops_fn_call_m. mono_step hle. Qed.

Lemma Ops_tree_rec_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_tree_rec_step_m g1 m1 fr = TLeaf -> Ops_tree_rec_step_m g2 m2 fr = TLeaf.
Proof. unfold Ops_tree_rec_step_m. mono_step hle. Qed.

Lemma Ops_w_rec_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_w_rec_step_m g1 m1 fr = TLeaf -> Ops_w_rec_step_m g2 m2 fr = TLeaf.
Proof. unfold Ops_w_rec_step_m. mono_step hle. Qed.

Lemma w_data_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_w_step_m g1 m1 (TStem TLeaf) fr = TLeaf -> Ops_w_step_m g2 m2 tTrue fr = TLeaf.
Proof. unfold Ops_w_step_m, Ops_univ_of_m, Ops_univ_fam_m. mono_step hle. Qed.

Lemma proof_child_mono {k g1 g2 g3 g4 : Tree} {a b c d : Tree -> Tree}
  (h1 : GoLe a b) (h2 : GoLe c d) : GoLe (proof_child_m k g1 a g2 c) (proof_child_m k g3 b g4 d).
Proof.
  intros req h. unfold proof_child_m in *. sel_hyp h e he.
  - rewrite e. exact (h1 _ he).
  - rewrite (selT_ne e). exact (h2 _ he).
Qed.

Theorem eff_engine_mono (h1 h2 : Tree)
  (c1 c2 : Tree -> (Tree -> Tree) -> Tree)
  (m1 m2 : Tree -> (Tree -> Tree) -> Tree -> Tree)
  (hstep : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 ->
    forall fr, m1 g1 f1 fr = TLeaf -> m2 g2 f2 fr = TLeaf) :
  forall branch, GoLe (eff_engine_m h1 c1 m1 branch) (eff_engine_m h2 c2 m2 branch).
Proof.
  induction branch as [| x _ | l il r ir]; intros req h; try exact h.
  cbn [eff_engine_m] in *.
  sel_hyp h hp hr1; [rewrite hp; reflexivity |].
  rewrite (selT_ne hp).
  sel_hyp hr1 he hr2.
  - rewrite he. cbn [selT]. sel_hyp hr2 hop hm; [| discriminate hm].
    rewrite hop. exact (hstep _ _ _ _ (proof_child_mono ir il) _ hm).
  - rewrite (selT_ne he). sel_hyp hr2 el hm.
    + rewrite el. exact (il _ hm).
    + rewrite (selT_ne el). exact (ir _ hm).
Qed.

Lemma ind_only {op : Tree} (hi : is_stem_m (proj_ind_m op) = TLeaf) :
  proj_w_m op = TLeaf /\ proj_tree_rec_m op = TLeaf /\ proj_w_rec_m op = TLeaf.
Proof.
  destruct (is_stem_inv hi) as [x hx].
  unfold proj_ind_m in hx. unfold proj_w_m, proj_tree_rec_m, proj_w_rec_m.
  sel_hyp hx hf h; [rewrite hf | discriminate h].
  repeat (destruct (selT_cases h) as [[he _] | [_ h']]; clear h;
    [rewrite (tree_eq_inv _ _ he); repeat split; reflexivity | rename h' into h]).
  discriminate h.
Qed.

Theorem H_PURE_le_H_BASE (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree) :
  H_PURE_m g1 f1 fr = TLeaf -> H_BASE_m g2 f2 fr = TLeaf.
Proof.
  unfold H_PURE_m, H_BASE_m.
  apply branch_mono; [exact (Ops_pure_step_mono hle _) |].
  discriminate.
Qed.

Theorem H_BASE_le_H_IND (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree) :
  H_BASE_m g1 f1 fr = TLeaf -> H_IND_m g2 f2 fr = TLeaf.
Proof.
  unfold H_BASE_m, H_IND_m.
  apply branch_mono; [exact (Ops_pure_step_mono hle _) |].
  apply branch_mono; [exact (Ops_pi_step_mono hle _) |].
  apply branch_mono; [exact (Ops_univ_step_mono hle _) |].
  discriminate.
Qed.

Theorem H_IND_le_H_FULL (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree) :
  H_IND_m g1 f1 fr = TLeaf -> H_FULL_m g2 f2 fr = TLeaf.
Proof.
  unfold H_IND_m, H_FULL_m.
  apply branch_mono; [exact (Ops_pure_step_mono hle _) |].
  apply branch_mono; [exact (Ops_pi_step_mono hle _) |].
  apply branch_mono; [exact (Ops_univ_step_mono hle _) |].
  apply branch_mono; [exact (Ops_ind_step_mono hle _) |].
  discriminate.
Qed.

Theorem H_BASE_le_H_DATA (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree) :
  H_BASE_m g1 f1 fr = TLeaf -> H_DATA_m g2 f2 fr = TLeaf.
Proof.
  unfold H_BASE_m, H_DATA_m.
  apply branch_mono; [exact (Ops_pure_step_mono hle _) |].
  apply branch_mono; [exact (Ops_pi_step_mono hle _) |].
  apply branch_mono; [exact (Ops_univ_step_mono hle _) |].
  discriminate.
Qed.

Theorem H_DATA_le_H_ELIM (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree) :
  H_DATA_m g1 f1 fr = TLeaf -> H_ELIM_m g2 f2 fr = TLeaf.
Proof.
  unfold H_DATA_m, H_ELIM_m.
  apply branch_mono; [exact (Ops_pure_step_mono hle _) |].
  apply branch_mono; [exact (Ops_pi_step_mono hle _) |].
  apply branch_mono; [exact (Ops_univ_step_mono hle _) |].
  apply branch_mono; [|discriminate].
  unfold Ops_w_step_m, Ops_univ_of_m, Ops_univ_fam_m. mono_step hle.
Qed.

Theorem H_DATA_le_H_FULL (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree) :
  H_DATA_m g1 f1 fr = TLeaf -> H_FULL_m g2 f2 fr = TLeaf.
Proof.
  unfold H_DATA_m, H_FULL_m.
  apply branch_mono; [exact (Ops_pure_step_mono hle _) |].
  apply branch_mono; [exact (Ops_pi_step_mono hle _) |].
  apply branch_mono; [exact (Ops_univ_step_mono hle _) |].
  destruct (is_stem_m (proj_ind_m (pair_fst_m (pair_snd_m (pair_snd_m fr))))) eqn:hi.
  { destruct (ind_only hi) as [w _]. rewrite w. discriminate. }
  all: cbn [selT]; apply branch_mono; [exact (w_data_mono hle _) | discriminate].
Qed.

Theorem H_FULL_le_H_HYBRID (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree) :
  H_FULL_m g1 f1 fr = TLeaf -> H_HYBRID_m g2 f2 fr = TLeaf.
Proof.
  unfold H_FULL_m, H_HYBRID_m.
  apply branch_mono; [exact (Ops_pure_step_mono hle _) |].
  apply branch_mono; [exact (Ops_pi_step_mono hle _) |].
  apply branch_mono; [exact (Ops_univ_step_mono hle _) |].
  apply branch_mono; [exact (Ops_ind_step_mono hle _) |].
  apply branch_mono; [|discriminate].
  unfold Ops_w_step_m, Ops_univ_of_m, Ops_univ_fam_m, Ops_fn_call_m. mono_step hle.
Qed.

Theorem H_ELIM_le_H_HYBRID (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree) :
  H_ELIM_m g1 f1 fr = TLeaf -> H_HYBRID_m g2 f2 fr = TLeaf.
Proof.
  unfold H_ELIM_m, H_HYBRID_m.
  apply branch_mono; [exact (Ops_pure_step_mono hle _) |].
  apply branch_mono; [exact (Ops_pi_step_mono hle _) |].
  apply branch_mono; [exact (Ops_univ_step_mono hle _) |].
  destruct (is_stem_m (proj_ind_m (pair_fst_m (pair_snd_m (pair_snd_m fr))))) eqn:hi.
  { destruct (ind_only hi) as [w [t r]]. rewrite w,t,r. discriminate. }
  all: cbn [selT]; apply branch_mono; [exact (w_data_mono hle _) |];
    apply branch_mono; [exact (Ops_tree_rec_step_mono hle _) |];
    apply branch_mono; [exact (Ops_w_rec_step_mono hle _) |discriminate].
Qed.
