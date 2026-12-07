(*
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Modular Handler Soundness (Rocq 9)
  ============================================================================================
  100% constructive mirror of `core/lean/Sound.lean` (zero axioms).
  Each of the 5 effect handlers is proved sound INDEPENDENTLY (`SoundHandlerStep`),
  then composed via `chain_h_sound` and lifted through `eff_engine_sound`
  to EVERY valid handler stack (`ValidStack h`).
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Model.
Import KernelTree KernelLift.
Open Scope list_scope.
Strategy opaque [
  v_wf_m resolve_head_m deep_resolve_m v_subterm_eq_m check_eq_go_m
  m_steps_env_go_m m_steps_env_m eval_mach_m wait_dat_m
  env_lookup_tagged_m env_has_pair_m env_has_eq_m env_has_neq_m env_w_desc_m env_pruned_m
  assume_ty_m assume_eq_pair_m is_pi_ty_m is_eq_ty_m is_sigma_ty_m is_univ_ty_m is_w_ty_m
  v_is_pred_shape_m is_fix_val_m is_opaque_sym_m v_is_opaque_m v_k_shaped_m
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

Lemma le_of_lt_n {m n : nat} (h : m < n) : m <= n.
Proof. exact (nat_le_trans _ _ _ (le_S _ _ (le_n m)) h). Qed.

Lemma le_S_both {m n : nat} (h : m <= n) : S m <= S n.
Proof. exact (le_n_S _ _ h). Qed.

Lemma nat_ne_of_lt {m n : nat} (h : m < n) : m <> n.
Proof. intro e. subst n. exact (nat_lt_irrefl m h). Qed.

Lemma nat_ne_of_gt {m n : nat} (h : n < m) : m <> n.
Proof. intro e. subst n. exact (nat_lt_irrefl m h). Qed.

Lemma nat_lt_of_lt_of_le {a b c : nat} (h1 : a < b) (h2 : b <= c) : a < c.
Proof. exact (nat_le_trans _ _ _ h1 h2). Qed.

Lemma nat_lt_of_le_of_lt {a b c : nat} (h1 : a <= b) (h2 : b < c) : a < c.
Proof. exact (nat_le_trans _ _ _ (le_n_S _ _ h1) h2). Qed.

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

(* Soundness contract for an individual handler step (`h_*_step_m`). *)
Definition SoundHandlerStep (stepM : Tree -> (Tree -> Tree) -> Tree -> Tree) : Prop :=
  forall N0 N go goM fl1 rho env goal op k,
    N0 < N ->
    GoOk N0 goM ->
    stepM go goM (TFork fl1 (TFork (TFork env (lenT rho)) (TFork goal (TFork op k)))) = TStem TLeaf ->
    GoalOk N rho env goal.

(* Soundness contract for a composed handler (`hM : go -> goM -> frame -> Bool`). *)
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
  (hs : SoundHandlerStep stepM) (hn : SoundHandler nextM) :
  SoundHandler (fun go goM fr =>
    selT (is_stem_m (stepM go goM fr)) (pair_fst_m (stepM go goM fr)) (nextM go goM fr)).
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  sel_hyp h hst hval.
  - destruct (is_stem_inv hst) as [v hv].
    rewrite hv in hval. cbn_p_in hval. subst v.
    exact (hs N0 N go goM fl1 rho env goal op k hlt hgo hv).
  - exact (hn N0 N go goM fl1 rho env goal op k hlt hgo hval).
Qed.

(* ================================================================ *)
(* 2. Shared Handler Helpers                                        *)
(* ================================================================ *)

Lemma call_k_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree} {fl env goal k arg : Tree} {rho : list Tree}
  (hgo : GoOk N0 goM)
  (h : call_k_m go goM fl (TFork env (lenT rho)) goal k arg = TLeaf) :
  GoalOk N0 rho env goal.
Proof.
  unfold call_k_m in h.
  sel_hyp_ h hreq; [| discriminate hreq].
  exact (hgo rho env goal _ hreq).
Qed.

Lemma goalOk_upgrade {N0 N : nat} {rho : list Tree} {env goal : Tree}
  (hle : N0 <= N) (h : GoalOk N0 rho env goal) : GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  destruct (h M_T M_v (envSat_le hle hE) hST hSv) as [T [t [hT [ht hlo]]]].
  exists T, t. repeat split; [exact hT | exact ht | exact (BLo_le _ _ (le_S_both hle) T t hlo)].
Qed.

Lemma step_hyp_branch_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env_c env0 goal k br_arg steps m0 : Tree} {rho : list Tree}
  (hgo : GoOk N0 goM) (hE : EnvSat rho N0 env0) (hI : InvSim rho m0)
  (h : step_hyp_branch_m go goM fl (TFork env_c (lenT rho)) goal k br_arg env0 steps m0 = TLeaf) :
  GoalOk N0 rho env0 goal.
Proof.
  unfold step_hyp_branch_m in h. cbn_p_in h.
  pose proof (m_steps_env_inv (fl := fl) hE steps hI) as hI1.
  generalize dependent (m_steps_env_m fl env0 TLeaf steps m0). intros m h hI1.
  sel_hyp h hfk h0; [| exact (call_k_sound hgo h0)].
  destruct (is_fork_inv hfk) as [t0 [d0 ->]]. cbn_p_in h0.
  sel_hyp h0 hd hres.
  - pose proof (tree_eq_inv _ _ hd) as ->.
    sel_hyp hres hfls hck; [| exact (call_k_sound hgo hck)].
    destruct hI1 as [hhalt | [M' [hdm hr]]]; [discriminate hhalt |].
    inversion hdm as [v t hrv | |]; subst.
    pose proof (resolve_sound hE (natToTree 16) hrv) as hrv'.
    rewrite (tree_eq_inv _ _ hfls) in hrv'.
    pose proof (den_conc_inv hrv') as ht.
    pose proof (mAdvance_det _ _ _ hr (reaches_done _)) as e3.
    rewrite ht in e3. discriminate e3.
  - sel_hyp hres hst h2; [| exact (call_k_sound hgo h2)].
    pose proof (tree_eq_inv _ _ hst) as ->.
    assert (hE1 : EnvSat rho N0 (selT (is_leaf_m (pair_snd_m (pair_snd_m d0)))
        (learn_stuck_m env0 (pair_fst_m d0) (pair_fst_m (pair_snd_m d0))) env0)).
    { sel_goal hnil; [| exact hE].
      destruct hI1 as [hhalt | [M' [hdm hr]]].
      - unfold t_m_halt in hhalt. injection hhalt as hp. rewrite hp in hnil. discriminate hnil.
      - inversion hdm as [| | q w st tq tw fs hq hw hst0]; subst.
        cbn_p_in hnil. pose proof (is_leaf_inv hnil) as es. rewrite es in hst0.
        inversion hst0; subst. exact (learn_stuck_sound hE hq hw hr). }
    intros M_T M_v _ hST hSv.
    exact (call_k_sound hgo h2 M_T M_v hE1 hST hSv).
Qed.

Lemma check_univ_fam_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree}
  {env A fam pA pB TA TF : Tree} {rho : list Tree} {k : nat}
  (hgo : GoOk N0 goM) (hE : EnvSat rho N0 env) (hA : Den rho A TA) (hF : Den rho fam TF)
  (h : check_univ_fam_m go goM (TFork env (lenT rho)) (natToTree k) A fam pA pB = TLeaf) :
  exists PA, TySem k TA PA /\
    (forall a, PA a -> exists B, EvalsTo TF a B) /\
    (forall a B, PA a -> EvalsTo TF a B -> exists Q, TySem k B Q).
Proof.
  unfold check_univ_fam_m in h. cbn_p_in h.
  sel_hyp h hgoA hrest; [| discriminate hrest].
  destruct (hgo rho env _ pA hgoA (MDone (tUniv k)) (MDone TA)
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
    + assert (hE1 : EnvSat (rho ++ a :: nil) N0 (assume_ty_m env A (lenT rho))).
      { exact (assume_ty_sound (envSat_ext (ext_app rho (a :: nil)) hE) (symAt_len rho a nil)
          (den_ext (ext_app rho (a :: nil)) hA) (proj2 (bridge (S N0) k TA PA hPA a) ha)). }
      rewrite <- (lenT_snoc rho a) in hgoB.
      destruct (hgo (rho ++ a :: nil) _ _ pB hgoB (MDone (tUniv k)) (MRun TF a nil)
          hE1 (sim_den (DMDone _ (DConc _ _)))
          (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hF) (DSym _ (symAt_len rho a nil)) (DSNil _))))
        as [_ [B [_ [hB _]]]].
      exists B. exact hB.
  - intros a B ha hFB.
    sel_hyp hrest hk hgoB.
    + destruct (v_k_shaped_sound hk hF) as [TB [-> hTB]].
      pose proof (evalsTo_det _ _ _ _ hFB (evals_K TB a)) as ->.
      destruct (hgo rho env _ pB hgoB (MDone (tUniv k)) (MDone TB)
          hE (sim_den (DMDone _ (DConc _ _))) (sim_den (DMDone _ hTB)))
        as [Tu2 [TB' [hTu2 [hTB' hloB]]]].
      pose proof (mAdvance_det _ _ _ hTu2 (reaches_done _)) as ->.
      pose proof (mAdvance_det _ _ _ hTB' (reaches_done _)) as ->.
      exact (BLo_univ_inv _ _ _ hloB).
    + assert (hE1 : EnvSat (rho ++ a :: nil) N0 (assume_ty_m env A (lenT rho))).
      { exact (assume_ty_sound (envSat_ext (ext_app rho (a :: nil)) hE) (symAt_len rho a nil)
          (den_ext (ext_app rho (a :: nil)) hA) (proj2 (bridge (S N0) k TA PA hPA a) ha)). }
      rewrite <- (lenT_snoc rho a) in hgoB.
      destruct (hgo (rho ++ a :: nil) _ _ pB hgoB (MDone (tUniv k)) (MRun TF a nil)
          hE1 (sim_den (DMDone _ (DConc _ _)))
          (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hF) (DSym _ (symAt_len rho a nil)) (DSNil _))))
        as [Tu2 [B' [hTu2 [hB' hloB]]]].
      pose proof (mAdvance_det _ _ _ hTu2 (reaches_done _)) as ->.
      pose proof (evalsTo_det _ _ _ _ hB' hFB) as ->.
      exact (BLo_univ_inv _ _ _ hloB).
Qed.

Lemma check_fn_call_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal f A fam x steps pf_x k tf TA TF : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM) (hE : EnvSat rho N env)
  (hf : Den rho f tf) (hA : Den rho A TA) (hF : Den rho fam TF)
  (hcall : forall tx, Den rho x tx -> BLo N TA tx -> forall B, EvalsTo TF tx B ->
    exists y, EvalsTo tf tx y /\ BUp N B y)
  (h : check_fn_call_m go goM fl (TFork env (lenT rho)) goal f A fam x steps pf_x k = TLeaf) :
  GoalOk N rho env goal.
Proof.
  unfold check_fn_call_m in h. cbn_p_in h.
  sel_hyp h hc hrest; [| discriminate hrest].
  destruct (and_inv hc) as [hwf hgoX].
  destruct (v_wf_den _ x hwf) as [tx hx].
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
  assert (hE1 : EnvSat (rho ++ y :: nil) N0 (assume_ty_m env rv (lenT rho))).
  { exact (assume_ty_sound (envSat_ext (ext_app rho (y :: nil)) hE0) (symAt_len rho y nil)
      (den_ext (ext_app rho (y :: nil)) hB) (BUp_le _ _ hlt B y hBy)). }
  assert (hE2 : EnvSat (rho ++ y :: nil) N0
      (TFork (TFork N9 (TFork (TFork f x) (lenT rho))) (assume_ty_m env rv (lenT rho)))).
  { exact (ESCons _ (LSMemo _ _ (den_ext (ext_app rho (y :: nil)) hf)
      (den_ext (ext_app rho (y :: nil)) hx) (symAt_len rho y nil) hfy) hE1). }
  rewrite hrv in hck. cbn_p_in hck. rewrite <- (lenT_snoc rho y) in hck.
  intros M_T M_v _ hST hSv.
  destruct (call_k_sound hgo hck M_T M_v hE2 (sim_ext (ext_app rho (y :: nil)) hST)
      (sim_ext (ext_app rho (y :: nil)) hSv)) as [T [t [hT [ht hlo]]]].
  exists T, t. repeat split; [exact hT | exact ht | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

(* ================================================================ *)
(* 3. Handler 1: `h_pure_step`                                      *)
(* ================================================================ *)

Lemma op_run_sound {N : nat} {fl env nx goal steps : Tree} {rho : list Tree}
  (h : op_run_m fl (TFork env nx) goal steps = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_run_m in h.
  sel_hyp h hboth h1; [| discriminate h1].
  destruct (and_inv hboth) as [hSTo hSvo].
  destruct (is_stem_inv hSTo) as [tv htv].
  destruct (is_stem_inv hSvo) as [vv hvv].
  destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
  destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
  rewrite htv, hvv in h1. cbn_p_in h1.
  sel_hyp h1 hshape h2; [discriminate h2 |].
  assert (hok : EvalsTo T t tTrue -> BLo (S N) T t).
  { intro hev.
    destruct (or_inv (not_false_inv hshape)) as [hps | heq].
    - pose proof (v_is_pred_shape_sound hps hDT) as hp.
      apply BLo_of_LoK. rewrite (tyKind_pred T hp). exact hev.
    - destruct (is_eq_ty_sound hE heq hDT) as [p [-> hp]].
      destruct p as [| sc | a b].
      + pose proof (evals_S (Eq_h_l1 t) (evals_K _ _) (Eq_h_l2 t TLeaf)) as hEq.
        pose proof (evalsTo_det _ _ _ _ hEq hev) as e0. destruct t; discriminate e0.
      + pose proof (evals_S (Eq_h_l1 t) (evals_K _ _) (Eq_h_l2 t (TStem sc))) as hEq.
        pose proof (evalsTo_det _ _ _ _ hEq hev) as e0. destruct t; discriminate e0.
      + apply BLo_of_LoK.
        change (LoK (BLo N) (BUp N) (tyKind (tEq a b)) t).
        rewrite tyKind_eq. exact (tEq_eval_true_inv hev). }
  exists T, t. repeat split; [exact hRT | exact hRt | apply hok].
  sel_hyp h2 hk h3.
  - destruct (and_inv hk) as [hks hr].
    destruct (v_k_shaped_sound hks hDT) as [w [-> hw]].
    rewrite (tree_eq_inv _ _ hr) in hw.
    pose proof (den_conc_inv hw) as ->.
    exact (K_eval_true t).
  - sel_hyp h3 hp h4.
    + destruct (and_inv hp) as [hsym hhp].
      destruct (v_is_sym_inv hsym) as [u ->].
      destruct (has_pair_sat hE hhp ltac:(discriminate)) as [l [hlay [ht [hk1 hk2]]]].
      destruct (layer_inv3 hlay ht) as [u0 [P0 [t0 [tP0 [-> [hu0 [hP0 hev]]]]]]].
      cbn_p_in hk1. cbn_p_in hk2. subst u0 P0.
      pose proof (den_sym_inv hDt) as hdu. rewrite hu0 in hdu. injection hdu as ->.
      rewrite (den_det hDT hP0). exact hev.
    + pose proof (m_steps_env_sim (fl := fl) hE steps (sim_den (DMRun _ hDT hDt (DSNil _)))) as hSim.
      generalize dependent (m_steps_env_m fl env (TStem TLeaf) steps
        (TFork N1 (TFork tv (TFork vv TLeaf)))). intros res h4 hSim.
      sel_hyp h4 hd hr; [| discriminate hr].
      destruct (v_is_stem_v_inv hd) as [rv ->].
      destruct hSim as [M' [hdm hreach]].
      inversion hdm as [vv0 tv0 hrv | |]; subst.
      pose proof (resolve_sound hE (natToTree 16) hrv) as hrv'.
      cbn_p_in hr. rewrite (tree_eq_inv _ _ hr) in hrv'.
      pose proof (den_conc_inv hrv') as ->.
      exact (hreach _ (reaches_done _)).
Qed.

Lemma op_eq_intro_sound {N : nat} {fl env nx goal steps : Tree} {rho : list Tree}
  (h : op_eq_intro_m fl (TFork env nx) goal steps = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_eq_intro_m in h.
  sel_hyp h hboth h1; [| discriminate h1].
  destruct (and_inv hboth) as [hSTo hSvo].
  destruct (is_stem_inv hSTo) as [tv htv].
  destruct (is_stem_inv hSvo) as [vv hvv].
  destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
  destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
  rewrite htv, hvv in h1. cbn_p_in h1.
  sel_hyp h1 hc h2; [| discriminate h2].
  destruct (and_inv hc) as [hwe hlf].
  destruct (is_eq_ty_sound hE hwe hDT) as [p [-> hp]].
  pose proof (v_is_leaf_sound hlf hDt) as ->.
  destruct (and_inv h2) as [hfk heq].
  destruct (v_is_fork_sound hfk hp) as [a [b [-> [ha hb]]]].
  pose proof (proj1 (check_eq_sound hE fl ha hb) (tree_eq_inv _ _ heq)) as <-.
  exists (tEq a a), TLeaf. repeat split; [exact hRT | exact hRt |].
  apply BLo_of_LoK. rewrite tyKind_eq. split; reflexivity.
Qed.

Lemma op_refute_sound {N : nat} {fl env nx u P steps goal : Tree} {rho : list Tree}
  (h : op_refute_m fl (TFork env nx) u P steps = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE _ _.
  unfold op_refute_m in h. cbn_p_in h.
  sel_hyp h hp h1; [exfalso; exact (env_not_pruned hE hp) |].
  sel_hyp h1 hhp h2; [| discriminate h2].
  destruct (has_pair_sat hE hhp ltac:(discriminate)) as [l [hlay [ht [hk1 hk2]]]].
  destruct (layer_inv3 hlay ht) as [u0 [P0 [t0 [tP0 [-> [hu0 [hP0 hev]]]]]]].
  cbn_p_in hk1. cbn_p_in hk2. subst u0 P0.
  assert (hSim : Sim rho (m_steps_hyp_m fl env (TStem TLeaf) steps P u) (MRun tP0 t0 nil)).
  { exact (m_steps_env_sim (fl := fl) hE steps
      (m_step_core_sim (resolve_sound hE (natToTree 16) hP0) (resolve_sound hE (natToTree 16) (DSym _ hu0)) (DSNil _))). }
  generalize dependent (m_steps_hyp_m fl env (TStem TLeaf) steps P u). intros res h2 hSim.
  sel_hyp h2 hd hr; [| discriminate hr].
  destruct (v_is_stem_v_inv hd) as [rv ->].
  destruct hSim as [M' [hdm hreach]].
  inversion hdm as [vv0 tv0 hrv | |]; subst.
  pose proof (resolve_sound hE (natToTree 16) hrv) as hrv'.
  cbn_p_in hr. rewrite (tree_eq_inv _ _ hr) in hrv'.
  pose proof (den_conc_inv hrv') as ->.
  pose proof (hreach _ (reaches_done _)) as hf'.
  pose proof (evalsTo_det _ _ _ _ hev hf') as e. discriminate e.
Qed.

Lemma op_step_hyp_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k u P steps : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_step_hyp_m go goM fl (TFork env (lenT rho)) goal k u P steps = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_step_hyp_m in h. cbn_p_in h.
  sel_hyp h hhp_n h1; [discriminate h1 |].
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  destruct (has_pair_sat hE0 (not_false_inv hhp_n) ltac:(discriminate)) as [l [hlay [ht [hk1 hk2]]]].
  destruct (layer_inv3 hlay ht) as [u0 [P0 [t0 [tP0 [-> [hu0 [hP0 hev]]]]]]].
  cbn_p_in hk1. cbn_p_in hk2. subst u0 P0.
  assert (hI1 : InvSim rho (m_steps_hyp_m fl env TLeaf steps P u)).
  { exact (m_steps_env_inv (fl := fl) hE0 steps
      (m_step_core_inv (resolve_sound hE0 (natToTree 16) hP0) (resolve_sound hE0 (natToTree 16) (DSym _ hu0)) (DSNil _) hev)). }
  generalize dependent (m_steps_hyp_m fl env TLeaf steps P u). intros m h1 hI1.
  sel_hyp h1 hfk h1a; [| discriminate h1a].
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
  - sel_hyp hr hst h3; [| discriminate h3].
    pose proof (tree_eq_inv _ _ hst) as ->.
    destruct hI1 as [hhalt | [M' [hdm hreach]]].
    + unfold t_m_halt in hhalt. injection hhalt as hd0. rewrite hd0 in h3.
      sel_hyp h3 hnil h4; [discriminate hnil |].
      sel_hyp h4 hres h5; [exact (False_ind _ (ltac:(destruct (and_inv hres) as [e _]; discriminate e))) |].
      sel_hyp h5 hres2 hf; [exact (False_ind _ (ltac:(destruct (and_inv hres2) as [e _]; discriminate e))) | discriminate hf].
    + inversion hdm as [| | q w st tq tw fs hq hw hst0]; subst.
      cbn_p_in h3.
      sel_hyp h3 hnil h4.
      * pose proof (is_leaf_inv hnil) as es. rewrite es in hst0. inversion hst0; subst.
        pose proof (learn_stuck_sound hE0 hq hw hreach) as hE1.
        destruct (call_k_sound hgo h4 M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
        exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
      * sel_hyp h4 hcond h5.
        -- destruct (and_inv hcond) as [hfres heqc].
           destruct (and_inv h5) as [hbr1 hbr2].
           destruct hst0 as [| | fn tfn st' fs' hfn hst' |]; try discriminate hfres.
           cbn_p_in heqc. cbn_p_in hbr1. cbn_p_in hbr2.
           rewrite (tree_eq_inv _ _ heqc) in hfn.
           pose proof (den_conc_inv hfn) as ->.
           destruct (reaches_evals_inv hreach) as [r [hr hd']].
           cbn [mDeliver] in hd'.
           destruct (reaches_evals_inv hd') as [y [hy hd2]].
           destruct r as [| rc | ra rb].
           ++ pose proof (evalsTo_det _ _ _ _ hy cond_eval_true) as ->.
              pose proof (learn_stuck_sound hE0 hq hw hr) as hE1.
              pose proof (inv_deliver hst' (DConc _ t_cond_t) hd2) as hIbr.
              destruct (step_hyp_branch_sound hgo hE1 hIbr hbr1 M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
              exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
           ++ pose proof (evalsTo_det _ _ _ _ hy (cond_eval_false (r := TStem rc) ltac:(discriminate))) as ->.
              pose proof (inv_deliver hst' (DConc _ t_cond_f) hd2) as hIbr.
              destruct (step_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv) as [T [t [hRT [hRt hlo]]]].
              exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
           ++ pose proof (evalsTo_det _ _ _ _ hy (cond_eval_false (r := TFork ra rb) ltac:(discriminate))) as ->.
              pose proof (inv_deliver hst' (DConc _ t_cond_f) hd2) as hIbr.
              destruct (step_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv) as [T [t [hRT [hRt hlo]]]].
              exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
        -- sel_hyp h5 hsel hbr; [| discriminate hbr].
           destruct (and_inv hsel) as [hfres hisel].
           destruct (and_inv hbr) as [hbr1 hbr2].
           destruct hst0 as [| | fn tfn st' fs' hfn hst' |]; try discriminate hfres.
           cbn_p_in hisel. cbn_p_in hbr1. cbn_p_in hbr2.
           destruct (is_sel_fn_sound hisel hfn) as [tth [tel [hdth [hdel [hevT hevF]]]]].
           destruct (reaches_evals_inv hreach) as [r [hr hd']].
           cbn [mDeliver] in hd'.
           destruct (reaches_evals_inv hd') as [y [hy hd2]].
           destruct r as [| rc | ra rb].
           ++ pose proof (evalsTo_det _ _ _ _ hy hevT) as ->.
              pose proof (learn_stuck_sound hE0 hq hw hr) as hE1.
              pose proof (inv_deliver hst' hdth hd2) as hIbr.
              destruct (step_hyp_branch_sound hgo hE1 hIbr hbr1 M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
              exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
           ++ pose proof (evalsTo_det _ _ _ _ hy (hevF (TStem rc) ltac:(discriminate))) as ->.
              pose proof (inv_deliver hst' hdel hd2) as hIbr.
              destruct (step_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv) as [T [t [hRT [hRt hlo]]]].
              exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
           ++ pose proof (evalsTo_det _ _ _ _ hy (hevF (TFork ra rb) ltac:(discriminate))) as ->.
              pose proof (inv_deliver hst' hdel hd2) as hIbr.
              destruct (step_hyp_branch_sound hgo hE0 hIbr hbr2 M_T M_v hE0 hST hSv) as [T [t [hRT [hRt hlo]]]].
              exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

Lemma op_split_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k u : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_split_m go goM fl (TFork env (lenT rho)) goal k u = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_split_m in h. cbn_p_in h.
  sel_hyp h hcond h1; [discriminate h1 |].
  assert (hwf : selT (Nat_m u) (nat_lt_m u (lenT rho)) (TStem TLeaf) = TLeaf).
  { destruct (selT (Nat_m u) (nat_lt_m u (lenT rho)) (TStem TLeaf));
      [reflexivity | exfalso; exact (hcond eq_refl) | exfalso; exact (hcond eq_refl)]. }
  destruct (and_inv hwf) as [hnat hlt_u].
  destruct (symAt_nat_lt rho u hnat hlt_u) as [tu hsu].
  destruct (and_inv h1) as [hc0 h2].
  destruct (and_inv h2) as [hc1 hc2].
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  destruct tu as [| c | a b].
  - assert (hE1 : EnvSat rho N0 (TFork (TFork N1 (TFork u (TStem TLeaf))) env)).
    { exact (ESCons _ (LSSubst _ _ hsu (DConc _ TLeaf)) hE0). }
    destruct (call_k_sound hgo hc0 M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
    exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
  - pose proof (ext_app rho (c :: nil)) as hex.
    assert (hE1 : EnvSat (rho ++ c :: nil) N0
        (TFork (TFork N1 (TFork u (v_stem_m (TFork N2 (lenT rho))))) env)).
    { exact (ESCons _ (LSSubst _ _ (symAt_ext hex hsu) (den_v_stem (DSym _ (symAt_len rho c nil))))
        (envSat_ext hex hE0)). }
    rewrite <- (lenT_snoc rho c) in hc1.
    destruct (call_k_sound hgo hc1 M_T M_v hE1 (sim_ext hex hST) (sim_ext hex hSv)) as [T [t [hRT [hRt hlo]]]].
    exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
  - pose proof (ext_app rho (a :: b :: nil)) as hex.
    assert (hE1 : EnvSat (rho ++ a :: b :: nil) N0
        (TFork (TFork N1 (TFork u (v_fork_m (TFork N2 (lenT rho))
          (TFork N2 (TFork TLeaf (lenT rho)))))) env)).
    { exact (ESCons _ (LSSubst _ _ (symAt_ext hex hsu)
        (den_v_fork (DSym _ (symAt_len rho a (b :: nil))) (DSym _ (symAt_len1 rho a b nil))))
        (envSat_ext hex hE0)). }
    rewrite <- (lenT_snoc2 rho a b) in hc2.
    destruct (call_k_sound hgo hc2 M_T M_v hE1 (sim_ext hex hST) (sim_ext hex hSv)) as [T [t [hRT [hRt hlo]]]].
    exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

Lemma op_split_eq_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k a0 b0 : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_split_eq_m go goM fl (TFork env (lenT rho)) goal k a0 b0 = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_split_eq_m in h. cbn_p_in h.
  sel_hyp_ h h1; [discriminate h1 |].
  sel_hyp h1 hwf h2; [| discriminate h2].
  destruct (and_inv hwf) as [hwfa hwfb].
  destruct (v_wf_den _ _ hwfa) as [ta hda].
  destruct (v_wf_den _ _ hwfb) as [tb hdb].
  destruct (and_inv h2) as [hct hcf].
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  destruct (tree_eq_m ta tb) as [| s | l r] eqn:hteq.
  - pose proof (tree_eq_inv ta tb hteq) as ->.
    pose proof (assume_eq_pair_sound hE0 hda hdb) as hE1.
    destruct (call_k_sound hgo hct M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
    exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
  - assert (hne : ta <> tb).
    { intro e. subst tb. rewrite tree_eq_refl in hteq. discriminate hteq. }
    pose proof (ESCons _ (LSNeq _ _ hda hdb hne) hE0) as hE1.
    destruct (call_k_sound hgo hcf M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
    exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
  - assert (hne : ta <> tb).
    { intro e. subst tb. rewrite tree_eq_refl in hteq. discriminate hteq. }
    pose proof (ESCons _ (LSNeq _ _ hda hdb hne) hE0) as hE1.
    destruct (call_k_sound hgo hcf M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
    exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

Lemma op_sigma_intro_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal steps pf1 pf2 : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_sigma_intro_m go goM fl (TFork env (lenT rho)) goal steps pf1 pf2 = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_sigma_intro_m in h.
  sel_hyp h hboth h1; [| discriminate h1].
  destruct (and_inv hboth) as [hSTo hSvo].
  destruct (is_stem_inv hSTo) as [tv htv].
  destruct (is_stem_inv hSvo) as [vv hvv].
  destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
  destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
  rewrite htv, hvv in h1. cbn_p_in h1.
  sel_hyp h1 hc h2; [| discriminate h2].
  destruct (and_inv hc) as [hws hvf].
  destruct (is_sigma_ty_sound hE hws hDT) as [p [-> hp]].
  destruct (v_is_fork_sound hvf hDt) as [v1 [v2 [-> [hv1 hv2]]]].
  sel_hyp h2 hpfk h3; [| discriminate h3].
  destruct (v_is_fork_sound hpfk hp) as [TA [TF [-> [hA hF]]]].
  destruct (and_inv h3) as [hgo1 hgo2].
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  destruct (hgo rho env _ pf1 hgo1 (MDone TA) (MDone v1)
      hE0 (sim_den (DMDone _ hA)) (sim_den (DMDone _ hv1)))
    as [TA' [v1' [hTA' [hv1' hlo1]]]].
  pose proof (mAdvance_det _ _ _ hTA' (reaches_done _)) as ->.
  pose proof (mAdvance_det _ _ _ hv1' (reaches_done _)) as ->.
  destruct (hgo rho env _ pf2 hgo2 (MRun TF v1 nil) (MDone v2)
      hE0 (sim_den (DMRun _ hF hv1 (DSNil _))) (sim_den (DMDone _ hv2)))
    as [B [v2' [hB [hv2' hlo2]]]].
  pose proof (mAdvance_det _ _ _ hv2' (reaches_done _)) as ->.
  exists (tSigma TA TF), (TFork v1 v2). repeat split; [exact hRT | exact hRt |].
  apply (BLo_le _ _ (le_S_both hlt)).
  apply BLo_of_LoK. rewrite tyKind_sigma.
  exists v1, v2. repeat split; [exact hlo1 | exists B; split; [exact hB | exact hlo2]].
Qed.

Lemma op_split_sigma_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k u steps : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_split_sigma_m go goM fl (TFork env (lenT rho)) goal k u steps = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_split_sigma_m in h.
  sel_hyp h hhit h1; [| discriminate h1].
  destruct (is_stem_inv hhit) as [p hp].
  destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
  destruct (layer_inv4 hlay ht) as [u0 [A [fam [tu [TA [TF [-> [hu0 [hA [hF [v1 [v2 [-> [hv1 hv2]]]]]]]]]]]]]].
  cbn_p_in hk. cbn_p_in hpp. subst u0 p.
  rewrite hp in h1. cbn_p_in h1.
  pose proof (ext_app rho (v1 :: v2 :: nil)) as hex.
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  assert (hE1 : EnvSat (rho ++ v1 :: v2 :: nil) N0 (assume_ty_m env A (lenT rho))).
  { exact (assume_ty_sound (envSat_ext hex hE0) (symAt_len rho v1 (v2 :: nil))
      (den_ext hex hA) (BUp_le _ _ hlt TA v1 hv1)). }
  assert (hE2 : EnvSat (rho ++ v1 :: v2 :: nil) N0
      (selT (is_stem_m (eval_mach_m fl (assume_ty_m env A (lenT rho)) steps
          (TFork N1 (TFork fam (TFork (TFork N2 (lenT rho)) TLeaf)))))
        (assume_ty_m (assume_ty_m env A (lenT rho))
          (pair_fst_m (eval_mach_m fl (assume_ty_m env A (lenT rho)) steps
            (TFork N1 (TFork fam (TFork (TFork N2 (lenT rho)) TLeaf)))))
          (TFork TLeaf (lenT rho)))
        (TFork (TFork N15 (TFork (TFork TLeaf (lenT rho)) (TFork fam (TFork N2 (lenT rho)))))
          (assume_ty_m env A (lenT rho))))).
  { sel_goal hs.
    - destruct (is_stem_inv hs) as [bv hbv].
      destruct (eval_mach_sim hE1
          (sim_den (DMRun _ (den_ext hex hF) (DSym _ (symAt_len rho v1 (v2 :: nil))) (DSNil _))) hbv)
        as [B [hFB hB]].
      rewrite hbv. cbn_p.
      exact (assume_ty_sound hE1 (symAt_len1 rho v1 v2 nil) hB (BUp_le _ _ hlt B v2 (hv2 B hFB))).
    - exact (ESCons _ (LSSigSnd _ _ (symAt_len1 rho v1 v2 nil) (den_ext hex hF)
        (DSym _ (symAt_len rho v1 (v2 :: nil)))
        (fun B hFB => BUp_le _ _ (le_of_lt_n hlt) B v2 (hv2 B hFB))) hE1). }
  pose proof (ESCons _ (LSSubst _ _ (symAt_ext hex hu0)
    (den_v_fork (DSym _ (symAt_len rho v1 (v2 :: nil))) (DSym _ (symAt_len1 rho v1 v2 nil)))) hE2) as hE3.
  rewrite <- (lenT_snoc2 rho v1 v2) in h1.
  destruct (call_k_sound hgo h1 M_T M_v hE3 (sim_ext hex hST) (sim_ext hex hSv)) as [T [t [hRT [hRt hlo]]]].
  exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

Lemma op_resolve_snd_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k u2 steps : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_resolve_snd_m go goM fl (TFork env (lenT rho)) goal k u2 steps = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_resolve_snd_m in h.
  sel_hyp h hhit h1; [| discriminate h1].
  destruct (is_stem_inv hhit) as [p hp].
  destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
  destruct (layer_inv15 hlay ht) as [u0 [fam [arg [t2 [TF [ta [-> [hu2 [hfam [harg hv2]]]]]]]]]].
  cbn_p_in hk. cbn_p_in hpp. subst u0 p.
  rewrite hp in h1. cbn_p_in h1.
  sel_hyp h1 hbs hck; [| discriminate hck].
  destruct (is_stem_inv hbs) as [bv hbv].
  destruct (eval_mach_sim hE (sim_den (DMRun _ hfam harg (DSNil _))) hbv) as [B [hFB hB]].
  rewrite hbv in hck. cbn_p_in hck.
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  pose proof (assume_ty_sound hE0 hu2 hB (BUp_le _ _ hlt B t2 (hv2 B hFB))) as hE1.
  destruct (call_k_sound hgo hck M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
  exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

Lemma op_cut_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k T_cut v_cut pf_cut : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_cut_m go goM fl (TFork env (lenT rho)) goal k T_cut v_cut pf_cut = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_cut_m in h. cbn_p_in h.
  sel_hyp h hcut hck; [| discriminate hck].
  destruct (hgo nil TLeaf _ pf_cut hcut (MDone T_cut) (MDone v_cut)
      (ESNil _) (sim_den (DMDone _ (DConc _ T_cut))) (sim_den (DMDone _ (DConc _ v_cut))))
    as [T' [v' [hT' [hv' hloC]]]].
  pose proof (mAdvance_det _ _ _ hT' (reaches_done _)) as ->.
  pose proof (mAdvance_det _ _ _ hv' (reaches_done _)) as ->.
  pose proof (BLo_BUp (S N0) T_cut v_cut hloC) as hUpC.
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  assert (hE1 : EnvSat rho N0
      (selT (selT (is_pi_ty_m (TStem T_cut)) (v_is_fork_m (wait_dat_m TLeaf (TStem T_cut))) (TStem TLeaf))
        (TFork (TFork N5 (TFork (TStem v_cut) (TFork (v_left_m (wait_dat_m TLeaf (TStem T_cut))) (v_right_m (wait_dat_m TLeaf (TStem T_cut))))))
          (TFork (TFork N5 (TFork (TStem (b_as_m T_cut v_cut)) (TFork (v_left_m (wait_dat_m TLeaf (TStem T_cut))) (v_right_m (wait_dat_m TLeaf (TStem T_cut)))))) env))
        (selT (selT (is_eq_ty_m (TStem T_cut)) (v_is_fork_m (wait_dat_m TLeaf (TStem T_cut))) (TStem TLeaf))
          (assume_eq_pair_m env (v_left_m (wait_dat_m TLeaf (TStem T_cut))) (v_right_m (wait_dat_m TLeaf (TStem T_cut))))
          env))).
  { sel_goal hpi.
    - destruct (and_inv hpi) as [hwp hfk].
      destruct (is_pi_ty_sound (rho := rho) (n := N0) (ESNil _) hwp (DConc _ T_cut)) as [p [-> hp]].
      destruct (v_is_fork_sound hfk hp) as [TA [TF [-> [hA hF]]]].
      pose proof (BUp_upK _ _ _ hUpC) as hUp.
      change (UpK (BLo N0) (BUp N0) (tyKind (tPi TA TF)) v_cut) in hUp.
      rewrite tyKind_pi in hUp.
      assert (hcut_pi : forall a, BLo N0 TA a -> forall B, EvalsTo TF a B ->
          exists y, EvalsTo (b_as_m (tPi TA TF) v_cut) a y /\ BUp N0 B y).
      { intros a ha B hB.
        destruct (hUp a ha B hB) as [y [hy hBy]].
        exists y. split; [exact (cut_apply (p := TFork (tPi TA TF) v_cut) hy) | exact hBy]. }
      exact (ESCons _ (LSPiConc _ _ hA hF hUp) (ESCons _ (LSPiConc _ _ hA hF hcut_pi) hE0)).
    - sel_goal heq; [| exact hE0].
      destruct (and_inv heq) as [hwe hfk].
      destruct (is_eq_ty_sound (rho := rho) (n := N0) (ESNil _) hwe (DConc _ T_cut)) as [p [-> hp]].
      destruct (v_is_fork_sound hfk hp) as [ta [tb [-> [hda hdb]]]].
      pose proof (BUp_upK _ _ _ hUpC) as hUp.
      change (UpK (BLo N0) (BUp N0) (tyKind (tEq ta tb)) v_cut) in hUp.
      rewrite tyKind_eq in hUp.
      destruct hUp as [_ ->].
      exact (assume_eq_pair_sound hE0 hda hdb). }
  destruct (call_k_sound hgo hck M_T M_v hE1 hST hSv) as [T [t [hRT [hRt hlo]]]].
  exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

Lemma op_step_goal_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k st_t st_v : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_step_goal_m go goM fl (TFork env (lenT rho)) goal k st_t st_v = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_step_goal_m in h.
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  pose proof (m_steps_env_sim (fl := fl) hE0 st_t (m_resume_sim hST)) as hST'.
  pose proof (m_steps_env_sim (fl := fl) hE0 st_v (m_resume_sim hSv)) as hSv'.
  destruct (call_k_sound hgo h M_T M_v hE0 hST' hSv') as [T [t [hRT [hRt hlo]]]].
  exists T, t. repeat split; [exact hRT | exact hRt | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

Theorem h_pure_step_sound : SoundHandlerStep h_pure_step_m.
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  unfold h_pure_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp_ h0 h1; [injection h1 as hs; exact (op_run_sound hs) |].
  sel_hyp_ h1 h2; [injection h2 as hs; exact (op_eq_intro_sound hs) |].
  sel_hyp_ h2 h3; [injection h3 as hs; exact (op_refute_sound hs) |].
  sel_hyp_ h3 h4; [injection h4 as hs; exact (op_step_hyp_sound hlt hgo hs) |].
  sel_hyp_ h4 h5; [injection h5 as hs; exact (op_split_sound hlt hgo hs) |].
  sel_hyp_ h5 h6; [injection h6 as hs; exact (op_split_eq_sound hlt hgo hs) |].
  sel_hyp_ h6 h7; [injection h7 as hs; exact (op_sigma_intro_sound hlt hgo hs) |].
  sel_hyp_ h7 h8; [injection h8 as hs; exact (op_split_sigma_sound hlt hgo hs) |].
  sel_hyp_ h8 h9; [injection h9 as hs; exact (op_resolve_snd_sound hlt hgo hs) |].
  sel_hyp_ h9 h10; [injection h10 as hs; exact (op_cut_sound hlt hgo hs) |].
  sel_hyp_ h10 hf; [injection hf as hs; exact (op_step_goal_sound hlt hgo hs) | discriminate hf].
Qed.

(* ================================================================ *)
(* 4. Handler 2: `h_pi_step`                                        *)
(* ================================================================ *)

Theorem h_pi_step_sound : SoundHandlerStep h_pi_step_m.
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  unfold h_pi_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  (* ProofOp.IntroPi (11) *)
  sel_hyp_ h0 h1.
  { injection h1 as h'. intros M_T M_v hE hST hSv.
    sel_hyp h' hboth h2; [| discriminate h2].
    destruct (and_inv hboth) as [hSTo hSvo].
    destruct (is_stem_inv hSTo) as [tv htv].
    destruct (is_stem_inv hSvo) as [vv hvv].
    destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
    destruct (eval_mach_sim hE hSv hvv) as [f [hRf hDf]].
    rewrite htv, hvv in h2. cbn_p_in h2.
    sel_hyp h2 hwp h3; [| discriminate h3].
    destruct (is_pi_ty_sound hE hwp hDT) as [p [-> hp]].
    sel_hyp h3 hfk hck; [| discriminate hck].
    destruct (v_is_fork_sound hfk hp) as [TA [TF [-> [hA hF]]]].
    exists (tPi TA TF), f. repeat split; [exact hRT | exact hRf |].
    apply BLo_of_LoK. rewrite tyKind_pi.
    intros a ha.
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    assert (hE1 : EnvSat (rho ++ a :: nil) N0 (assume_ty_m env (v_left_m (wait_dat_m env tv)) (lenT rho))).
    { exact (assume_ty_sound (envSat_ext (ext_app rho (a :: nil)) hE0) (symAt_len rho a nil)
        (den_ext (ext_app rho (a :: nil)) hA) (BUp_le _ _ hlt TA a ha)). }
    rewrite <- (lenT_snoc rho a) in hck.
    destruct (call_k_sound hgo hck (MRun TF a nil) (MRun f a nil) hE1
        (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hF) (DSym _ (symAt_len rho a nil)) (DSNil _)))
        (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hDf) (DSym _ (symAt_len rho a nil)) (DSNil _))))
      as [B [y [hFB [hfy hlo]]]].
    exists B, y. repeat split; [exact hFB | exact hfy | exact (BLo_le _ _ hlt B y hlo)]. }
  (* ProofOp.AppPi (12) *)
  sel_hyp_ h1 h2.
  { injection h2 as h'. intros M_T M_v hE hST hSv.
    sel_hyp h' hfc hrest; [| discriminate hrest].
    sel_hyp hrest hhit hcf; [| discriminate hcf].
    destruct (is_stem_inv hhit) as [p hp].
    destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
    assert (hfx : exists tf TA TF,
        Den rho (resolve_head_m (TFork TLeaf N15) env (pair_fst_m (pair_snd_m op))) tf /\
        Den rho (pair_fst_m p) TA /\ Den rho (pair_snd_m p) TF /\
        (forall a, BLo N TA a -> forall B, EvalsTo TF a B -> exists y, EvalsTo tf a y /\ BUp N B y)).
    { destruct (or_inv hfc) as [hsym_nat | hconc].
      - destruct (and_inv hsym_nat) as [hsym hnat].
        destruct (v_is_sym_inv hsym) as [u hfu].
        cbn_p_in hfu. cbn_p_in hk. cbn_p_in hnat.
        rewrite hfu in hk, hnat |- *.
        cbn [v_is_sym_m is_fork_m is_leaf_m pair_fst_m pair_snd_m triT tree_eq_m selT] in hk, hnat |- *.
        destruct hlay; try discriminate ht.
        + cbn_p_in hk. cbn_p_in hpp. subst.
          eexists _, _, _. repeat split; [exact (DSym _ H) | exact H0 | exact H1 | exact H2].
        + cbn_p_in hk. rewrite <- hk in hnat. discriminate hnat.
      - destruct (is_stem_inv hconc) as [cf hcf_eq].
        cbn_p_in hcf_eq. cbn_p_in hk.
        rewrite hcf_eq in hk |- *.
        cbn [v_is_sym_m is_fork_m is_leaf_m pair_fst_m pair_snd_m triT tree_eq_m selT] in hk |- *.
        destruct hlay; try discriminate ht.
        + cbn_p_in hk. rewrite hk in H. destruct rho; discriminate H.
        + cbn_p_in hk. cbn_p_in hpp. injection hk as ->. subst p.
          eexists _, _, _. repeat split; [exact (DConc _ cf) | exact H | exact H0 | exact H1]. }
    destruct hfx as [tf [TA [TF [hDf [hA [hF hpi]]]]]].
    rewrite hp in hcf. cbn_p_in hcf.
    exact (check_fn_call_sound hlt hgo hE hDf hA hF (fun tx _ => hpi tx) hcf M_T M_v hE hST hSv). }
  (* ProofOp.AbsHit (13) *)
  sel_hyp_ h2 h3.
  { injection h3 as h'. intros M_T M_v hE hST hSv.
    sel_hyp h' hboth h4; [| discriminate h4].
    destruct (and_inv hboth) as [hSTo hSvo].
    destruct (is_stem_inv hSTo) as [tv htv].
    destruct (is_stem_inv hSvo) as [vv hvv].
    destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
    destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
    rewrite htv, hvv in h4. cbn_p_in h4.
    destruct (and_inv h4) as [h1s h4a].
    destruct (and_inv h4a) as [h2s h4b].
    destruct (and_inv h4b) as [hlu hhp].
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
    exists T0, a0. repeat split; [exact hRT | exact hRt | exact (exact_transfer k0 N (S N) T0 a0 P hP hup)]. }
  (* ProofOp.UnivPi (14) *)
  sel_hyp_ h3 hf; [| discriminate hf].
  injection hf as h'. intros M_T M_v hE hST hSv.
  sel_hyp h' hboth h4; [| discriminate h4].
  destruct (and_inv hboth) as [hSTo hSvo].
  destruct (is_stem_inv hSTo) as [tv htv].
  destruct (is_stem_inv hSvo) as [vv hvv].
  destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
  destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
  rewrite htv, hvv in h4. cbn_p_in h4.
  sel_hyp h4 hc h5; [| discriminate h5].
  destruct (and_inv hc) as [hwu hwp].
  destruct (is_univ_ty_sound hE hwu hDT) as [pk [-> hpk]].
  destruct (is_pi_ty_sound hE hwp hDt) as [pf' [-> hpf]].
  sel_hyp h5 hc2 hfam; [| discriminate hfam].
  destruct (and_inv hc2) as [hconc hc1].
  destruct (and_inv hc1) as [hnat hfk].
  destruct (is_stem_inv hconc) as [kv hkv].
  rewrite hkv in hpk, hnat, hfam. cbn_p_in hnat. cbn_p_in hfam.
  pose proof (den_conc_inv hpk) as ->.
  destruct (Nat_inv kv hnat) as [k0 ->].
  destruct (v_is_fork_sound hfk hpf) as [TA [TF [-> [hA hF]]]].
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  destruct (check_univ_fam_sound hgo hE0 hA hF hfam) as [PA [hPA [htot hB]]].
  destruct (tySem_pi_of_pointwise k0 TA TF PA hPA htot hB) as [P hP].
  exists (tUniv k0), (tPi TA TF). repeat split; [exact hRT | exact hRt |].
  apply BLo_of_LoK. rewrite tyKind_univ. exists P. exact hP.
Qed.

(* ================================================================ *)
(* 5. Handler 3: `h_univ_step`                                      *)
(* ================================================================ *)

Theorem h_univ_step_sound : SoundHandlerStep h_univ_step_m.
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  unfold h_univ_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  (* ProofOp.UnivPred (15) *)
  sel_hyp_ h0 h1.
  { injection h1 as h'. intros M_T M_v hE hST hSv.
    sel_hyp h' hboth h2; [| discriminate h2].
    destruct (and_inv hboth) as [hSTo hSvo].
    destruct (is_stem_inv hSTo) as [tv htv].
    destruct (is_stem_inv hSvo) as [vv hvv].
    destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
    destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
    rewrite htv, hvv in h2. cbn_p_in h2.
    sel_hyp h2 hwu h3; [| discriminate h3].
    destruct (is_univ_ty_sound hE hwu hDT) as [pk [-> hpk]].
    destruct (and_inv h3) as [hconc hc1].
    destruct (and_inv hc1) as [hnat hps].
    destruct (is_stem_inv hconc) as [kv hkv].
    rewrite hkv in hpk, hnat. cbn_p_in hnat.
    pose proof (den_conc_inv hpk) as ->.
    destruct (Nat_inv kv hnat) as [k0 ->].
    pose proof (v_is_pred_shape_sound hps hDt) as hpred.
    exists (tUniv k0), t. repeat split; [exact hRT | exact hRt |].
    apply BLo_of_LoK. rewrite tyKind_univ.
    exists (fun v => EvalsTo t v tTrue). exact (TyPred _ _ t hpred). }
  (* ProofOp.UnivEq (16) *)
  sel_hyp_ h1 h2.
  { injection h2 as h'. intros M_T M_v hE hST hSv.
    sel_hyp h' hboth h3; [| discriminate h3].
    destruct (and_inv hboth) as [hSTo hSvo].
    destruct (is_stem_inv hSTo) as [tv htv].
    destruct (is_stem_inv hSvo) as [vv hvv].
    destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
    destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
    rewrite htv, hvv in h3. cbn_p_in h3.
    sel_hyp h3 hc h4; [| discriminate h4].
    destruct (and_inv hc) as [hwu hwe].
    destruct (is_univ_ty_sound hE hwu hDT) as [pk [-> hpk]].
    destruct (is_eq_ty_sound hE hwe hDt) as [pe [-> hpe]].
    destruct (and_inv h4) as [hconc hc1].
    destruct (and_inv hc1) as [hnat hfk].
    destruct (is_stem_inv hconc) as [kv hkv].
    rewrite hkv in hpk, hnat. cbn_p_in hnat.
    pose proof (den_conc_inv hpk) as ->.
    destruct (Nat_inv kv hnat) as [k0 ->].
    destruct (v_is_fork_sound hfk hpe) as [ta [tb [-> [_ _]]]].
    exists (tUniv k0), (tEq ta tb). repeat split; [exact hRT | exact hRt |].
    apply BLo_of_LoK. rewrite tyKind_univ.
    exists (fun v => v = TLeaf /\ ta = tb). exact (TyEq _ _ ta tb). }
  (* ProofOp.UnivLevel (17) *)
  sel_hyp_ h2 h3.
  { injection h3 as h'. intros M_T M_v hE hST hSv.
    sel_hyp h' hboth h4; [| discriminate h4].
    destruct (and_inv hboth) as [hSTo hSvo].
    destruct (is_stem_inv hSTo) as [tv htv].
    destruct (is_stem_inv hSvo) as [vv hvv].
    destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
    destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
    rewrite htv, hvv in h4. cbn_p_in h4.
    sel_hyp h4 hc h5; [| discriminate h5].
    destruct (and_inv hc) as [hwu1 hwu2].
    destruct (is_univ_ty_sound hE hwu1 hDT) as [pk [-> hpk]].
    destruct (is_univ_ty_sound hE hwu2 hDt) as [pj [-> hpj]].
    destruct (and_inv h5) as [hc1 h5a].
    destruct (and_inv h5a) as [hc2 h5b].
    destruct (and_inv h5b) as [hc3 h5c].
    destruct (and_inv h5c) as [hc4 hlt_jk].
    destruct (is_stem_inv hc1) as [kv hkv].
    destruct (is_stem_inv hc3) as [jv hjv].
    rewrite hkv in hpk, hc2, hlt_jk. rewrite hjv in hpj, hc4, hlt_jk.
    cbn_p_in hc2. cbn_p_in hc4. cbn_p_in hlt_jk.
    pose proof (den_conc_inv hpk) as ->.
    pose proof (den_conc_inv hpj) as ->.
    destruct (Nat_inv kv hc2) as [k0 ->].
    destruct (Nat_inv jv hc4) as [j0 ->].
    pose proof (nat_lt_sound j0 k0 hlt_jk) as hjk.
    exists (tUniv k0), (tUniv j0). repeat split; [exact hRT | exact hRt |].
    apply BLo_of_LoK. rewrite tyKind_univ.
    exists (IsTyUpto k0 j0). exact (TyUniv _ _ j0 hjk). }
  (* ProofOp.UnivVar (18) *)
  sel_hyp_ h3 h4.
  { injection h4 as h'. intros M_T M_v hE hST hSv.
    sel_hyp h' hboth h5; [| discriminate h5].
    destruct (and_inv hboth) as [hSTo hSvo].
    destruct (is_stem_inv hSTo) as [tv htv].
    destruct (is_stem_inv hSvo) as [vv hvv].
    destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
    destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
    rewrite htv, hvv in h5. cbn_p_in h5.
    sel_hyp h5 hc h6; [| discriminate h6].
    destruct (and_inv hc) as [hwu hsym].
    destruct (is_univ_ty_sound hE hwu hDT) as [pk [-> hpk]].
    destruct (v_is_sym_inv hsym) as [u ->].
    destruct (and_inv h6) as [hconc h6a].
    destruct (and_inv h6a) as [hnat h6b].
    destruct (and_inv h6b) as [hlu hnlt].
    destruct (is_stem_inv hconc) as [kv hkv].
    rewrite hkv in hpk, hnat, hnlt. cbn_p_in hnat. cbn_p_in hnlt.
    pose proof (den_conc_inv hpk) as ->.
    destruct (Nat_inv kv hnat) as [k0 ->].
    destruct (is_stem_inv hlu) as [jv hjv].
    destruct (lookup_tagged_sat hE hjv ltac:(discriminate)) as [l [hlay [ht [hk hv]]]].
    destruct (layer_inv7 hlay ht) as [u0 [t0 [j0 [-> [hu0 [P hP]]]]]].
    cbn_p_in hk. cbn_p_in hv. subst u0 jv.
    pose proof (den_sym_inv hDt) as hDts. rewrite hu0 in hDts. injection hDts as <-.
    cbn_p_in hjv. rewrite hjv in hnlt. cbn_p_in hnlt.
    pose proof (nat_not_lt_le k0 j0 (not_inv hnlt)) as hle.
    exists (tUniv k0), t0. repeat split; [exact hRT | exact hRt |].
    apply BLo_of_LoK. rewrite tyKind_univ.
    exists P. exact (tySem_cumul j0 k0 hle t0 P hP). }
  (* ProofOp.UnivSigma (19) *)
  sel_hyp_ h4 hf; [| discriminate hf].
  injection hf as h'. intros M_T M_v hE hST hSv.
  sel_hyp h' hboth h5; [| discriminate h5].
  destruct (and_inv hboth) as [hSTo hSvo].
  destruct (is_stem_inv hSTo) as [tv htv].
  destruct (is_stem_inv hSvo) as [vv hvv].
  destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
  destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
  rewrite htv, hvv in h5. cbn_p_in h5.
  sel_hyp h5 hc h6; [| discriminate h6].
  destruct (and_inv hc) as [hwu hws].
  destruct (is_univ_ty_sound hE hwu hDT) as [pk [-> hpk]].
  destruct (is_sigma_ty_sound hE hws hDt) as [ps [-> hps]].
  sel_hyp h6 hc2 hfam; [| discriminate hfam].
  destruct (and_inv hc2) as [hconc hc1].
  destruct (and_inv hc1) as [hnat hfk].
  destruct (is_stem_inv hconc) as [kv hkv].
  rewrite hkv in hpk, hnat, hfam. cbn_p_in hnat. cbn_p_in hfam.
  pose proof (den_conc_inv hpk) as ->.
  destruct (Nat_inv kv hnat) as [k0 ->].
  destruct (v_is_fork_sound hfk hps) as [TA [TF [-> [hA hF]]]].
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  destruct (check_univ_fam_sound hgo hE0 hA hF hfam) as [PA [hPA [htot hB]]].
  destruct (tySem_sigma_of_pointwise k0 TA TF PA hPA htot hB) as [P hP].
  exists (tUniv k0), (tSigma TA TF). repeat split; [exact hRT | exact hRt |].
  apply BLo_of_LoK. rewrite tyKind_univ. exists P. exact hP.
Qed.

(* ================================================================ *)
(* 6. Handler 4: `h_ind_step`                                       *)
(* ================================================================ *)

Theorem h_ind_step_sound : SoundHandlerStep h_ind_step_m.
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  unfold h_ind_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  (* ProofOp.IntroRec (20) *)
  sel_hyp_ h0 h1.
  { injection h1 as h'. intros M_T M_v hE hST hSv.
    sel_hyp h' hboth h2; [| discriminate h2].
    destruct (and_inv hboth) as [hSTo hSvo].
    destruct (is_stem_inv hSTo) as [tv htv].
    destruct (is_stem_inv hSvo) as [vv hvv].
    destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
    destruct (eval_mach_sim hE hSv hvv) as [f [hRf hDf]].
    rewrite htv, hvv in h2. cbn_p_in h2.
    sel_hyp h2 hc h3; [| discriminate h3].
    destruct (and_inv hc) as [hwp hfix].
    destruct (is_pi_ty_sound hE hwp hDT) as [p [-> hp]].
    sel_hyp h3 hfk hck; [| discriminate hck].
    destruct (v_is_fork_sound hfk hp) as [TA [TF [-> [hA hF]]]].
    exists (tPi TA TF), f. repeat split; [exact hRT | exact hRf |].
    apply BLo_of_LoK. rewrite tyKind_pi.
    intro a.
    refine (strictSub_ind (P := fun z => BUp N TA z ->
        exists B y, EvalsTo TF z B /\ EvalsTo f z y /\ BLo N B y) _ a).
    intros z ih ha.
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    pose proof (ext_app rho (z :: nil)) as hext.
    assert (hE1 : EnvSat (rho ++ z :: nil) N0 (assume_ty_m env (v_left_m (wait_dat_m env tv)) (lenT rho))).
    { exact (assume_ty_sound (envSat_ext hext hE0) (symAt_len rho z nil)
        (den_ext hext hA) (BUp_le _ _ hlt TA z ha)). }
    assert (hRec : LayerSat (rho ++ z :: nil) N0
        (TFork N6 (TFork vv (TFork (TFork (v_left_m (wait_dat_m env tv)) (v_right_m (wait_dat_m env tv)))
          (TFork N2 (lenT rho)))))).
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
    destruct (call_k_sound hgo hck (MRun TF z nil) (MRun f z nil) hE2
        (sim_den (DMRun _ (den_ext hext hF) (DSym _ (symAt_len rho z nil)) (DSNil _)))
        hSimV) as [B [y [hFB [hfy hlo]]]].
    exists B, y. repeat split; [exact hFB | exact hfy | exact (BLo_le _ _ hlt B y hlo)]. }
  (* ProofOp.AppIH (21) *)
  sel_hyp_ h1 hf; [| discriminate hf].
  injection hf as h'. intros M_T M_v hE hST hSv.
  sel_hyp h' hc h2; [| discriminate h2].
  destruct (and_inv hc) as [hhit hwf].
  destruct (is_stem_inv hhit) as [p hp].
  destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
  destruct (layer_inv6 hlay ht) as [f0 [A0 [F0 [orig0 [tf [TA [TF [to [-> [hDf [hA [hF [ho hih]]]]]]]]]]]]].
  cbn_p_in hk. cbn_p_in hpp. subst p.
  rewrite hp in h2. cbn_p_in h2.
  destruct (v_wf_den _ _ hwf) as [tx hDx].
  sel_hyp h2 hsub hcf; [| discriminate hcf].
  pose proof (strict_subterm_sound (deep_sound hE (natToTree 16) hDx) (deep_sound hE (natToTree 16) ho) hsub) as hsub'.
  rewrite hk in hDf.
  exact (check_fn_call_sound hlt hgo hE hDf hA hF
    (fun tx' hDx' => eq_ind tx (fun t => BLo N TA t -> forall B, EvalsTo TF t B -> exists y, EvalsTo tf t y /\ BUp N B y)
      (hih tx hsub') tx' (eq_sym (den_det hDx' hDx)))
    hcf M_T M_v hE hST hSv).
Qed.

(* ================================================================ *)
(* 7. Handler 5: `h_w_step`                                         *)
(* ================================================================ *)

Lemma op_intro_w_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal steps pf_a pf_f : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_intro_w_m go goM fl (TFork env (lenT rho)) goal steps pf_a pf_f = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_intro_w_m in h.
  sel_hyp h hboth h1; [| discriminate h1].
  destruct (and_inv hboth) as [hSTo hSvo].
  destruct (is_stem_inv hSTo) as [tv htv].
  destruct (is_stem_inv hSvo) as [vv hvv].
  destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
  destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
  rewrite htv, hvv in h1. cbn_p_in h1.
  sel_hyp h1 hc h2; [| discriminate h2].
  destruct (and_inv hc) as [hww hfv].
  destruct (is_w_ty_sound hE hww hDT) as [p [-> hp]].
  destruct (v_is_fork_sound hfv hDt) as [ta [tf [-> [hDa hDf]]]].
  sel_hyp h2 hfk h3; [| discriminate h3].
  destruct (v_is_fork_sound hfk hp) as [TA [TB [-> [hA hB]]]].
  sel_hyp h3 hgoA h4; [| discriminate h4].
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  destruct (hgo rho env _ pf_a hgoA (MDone TA) (MDone ta)
      hE0 (sim_den (DMDone _ hA)) (sim_den (DMDone _ hDa)))
    as [TA' [ta' [hTA' [hta' hloA]]]].
  pose proof (mAdvance_det _ _ _ hTA' (reaches_done _)) as ->.
  pose proof (mAdvance_det _ _ _ hta' (reaches_done _)) as ->.
  sel_hyp h4 hba hgoF; [| discriminate hgoF].
  destruct (is_stem_inv hba) as [ba hba_eq].
  destruct (eval_mach_sim hE0 (sim_den (DMRun _ hB hDa (DSNil _))) hba_eq) as [BA [hBBA hDBA]].
  rewrite hba_eq in hgoF. cbn_p_in hgoF.
  assert (hDkty : Den rho (v_fork_m (v_stem_m (TStem t_Pi_h))
      (v_fork_m (TStem TLeaf) (v_fork_m ba (v_fork_m (TStem TLeaf) tv))))
      (tPi BA (TFork TLeaf (tW TA TB)))).
  { exact (den_v_fork (den_v_stem (DConc _ _))
      (den_v_fork (DConc _ TLeaf) (den_v_fork hDBA (den_v_fork (DConc _ TLeaf) hDT)))). }
  destruct (hgo rho env _ pf_f hgoF (MDone (tPi BA (TFork TLeaf (tW TA TB)))) (MDone tf)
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
      + exfalso. exact (t_Eq_h_ne_t_Pi_h (f_equal (fun t => match t with TFork (TStem h) _ => h | _ => TLeaf end) hTp)).
      + exfalso. exact (t_Sigma_h_ne_t_Pi_h (f_equal (fun t => match t with TFork (TStem h) _ => h | _ => TLeaf end) hTp)).
      + assert (eA : A0 = BA) by exact (f_equal (fun t => match t with TFork _ (TFork _ (TFork x _)) => x | _ => TLeaf end) hTp).
        assert (eF : F0 = TFork TLeaf (tW TA TB)) by exact (f_equal (fun t => match t with TFork _ (TFork _ (TFork _ x)) => x | _ => TLeaf end) hTp).
        subst A0 F0.
        pose proof (BUp_exact _ _ _ hb' lvl PA hPA) as hba_P.
        destruct (hPtf b' hba_P) as [y [hfy hPy]].
        pose proof (hPB b' (tW TA TB) hba_P (evals_K _ _)) as hQ.
        exists y. split; [exact hfy | exact (BLo_of_exact _ _ _ (ex_intro _ lvl (ex_intro _ (PB b') (conj hQ hPy))))].
      + exfalso. exact (t_Pi_h_ne_t_Univ_h (eq_sym (f_equal (fun t => match t with TFork (TStem h) _ => h | _ => TLeaf end) hTp))).
      + exfalso. exact (t_Pi_h_ne_t_W_h (eq_sym (f_equal (fun t => match t with TFork (TStem h) _ => h | _ => TLeaf end) hTp))).
      + exact (IH hTp b' hb' hR (proj2 (hiff tf) hPtf)). }
  refine (WLoSup _ _ _ _ ta tf BA (BLo_le _ _ hlt TA ta hloA) hBBA _ _).
  - intros b hb.
    destruct (hpi_k b (BUp_le _ _ (le_of_lt_n hlt) BA b hb) (tW TA TB) (evals_K _ _)) as [y [hfy _]].
    exists y. exact hfy.
  - intros b y hb hfy.
    destruct (hpi_k b (BUp_le _ _ (le_of_lt_n hlt) BA b hb) (tW TA TB) (evals_K _ _)) as [y' [hfy' hloY]].
    pose proof (evalsTo_det _ _ _ _ hfy' hfy) as ->.
    exact (BLo_w_to_WLo _ _ _ _ (BLo_le _ _ (le_of_lt_n hlt) (tW TA TB) y hloY)).
Qed.

Lemma op_w_hit_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal steps pf_ty : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_w_hit_m go goM fl (TFork env (lenT rho)) goal steps pf_ty = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_w_hit_m in h.
  sel_hyp h hboth h1; [| discriminate h1].
  destruct (and_inv hboth) as [hSTo hSvo].
  destruct (is_stem_inv hSTo) as [tv htv].
  destruct (is_stem_inv hSvo) as [vv hvv].
  destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
  destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
  rewrite htv, hvv in h1. cbn_p_in h1.
  sel_hyp h1 hc h2; [| discriminate h2].
  destruct (and_inv hc) as [hww hsym].
  destruct (is_w_ty_sound hE hww hDT) as [p [-> hp]].
  destruct (v_is_sym_inv hsym) as [u ->].
  sel_hyp h2 hc2 h3; [| discriminate h3].
  destruct (and_inv hc2) as [hfk hc3].
  destruct (and_inv hc3) as [hhit hc4].
  destruct (and_inv hc4) as [heqA heqB].
  destruct (v_is_fork_sound hfk hp) as [TA [TB [-> [hA hB]]]].
  destruct (is_stem_inv hhit) as [p_w hp_w].
  destruct (lookup_tagged_sat hE hp_w ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
  destruct (layer_inv11 hlay ht) as [u0 [A0 [B0 [t0 [TA0 [TB0 [-> [hu0 [hA0 [hB0 hw0]]]]]]]]]].
  cbn_p_in hk. cbn_p_in hpp. subst u0 p_w.
  pose proof (den_sym_inv hDt) as hDts. rewrite hu0 in hDts. injection hDts as <-.
  rewrite hp_w in heqA, heqB. cbn_p_in heqA. cbn_p_in heqB.
  pose proof (proj1 (check_eq_sound hE fl hA0 hA) (tree_eq_inv _ _ heqA)) as ->.
  pose proof (proj1 (check_eq_sound hE fl hB0 hB) (tree_eq_inv _ _ heqB)) as ->.
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  assert (hTy : exists k0 P, TySem k0 (tW TA TB) P).
  { sel_hyp h3 hg0 h3b.
    - destruct (hgo rho env _ pf_ty hg0 (MDone (tUniv 0)) (MDone (tW TA TB))
          hE0 (sim_den (DMDone _ (DConc _ _))) (sim_den (DMDone _ hDT)))
        as [Tu [Tw [hTu [hTw hlo]]]].
      pose proof (mAdvance_det _ _ _ hTu (reaches_done _)) as ->.
      pose proof (mAdvance_det _ _ _ hTw (reaches_done _)) as ->.
      destruct (BLo_univ_inv _ _ _ hlo) as [P hP]. exists 0, P. exact hP.
    - sel_hyp h3b hg1 hg2.
      + destruct (hgo rho env _ pf_ty hg1 (MDone (tUniv 1)) (MDone (tW TA TB))
            hE0 (sim_den (DMDone _ (DConc _ _))) (sim_den (DMDone _ hDT)))
          as [Tu [Tw [hTu [hTw hlo]]]].
        pose proof (mAdvance_det _ _ _ hTu (reaches_done _)) as ->.
        pose proof (mAdvance_det _ _ _ hTw (reaches_done _)) as ->.
        destruct (BLo_univ_inv _ _ _ hlo) as [P hP]. exists 1, P. exact hP.
      + destruct (hgo rho env _ pf_ty hg2 (MDone (tUniv 2)) (MDone (tW TA TB))
            hE0 (sim_den (DMDone _ (DConc _ _))) (sim_den (DMDone _ hDT)))
          as [Tu [Tw [hTu [hTw hlo]]]].
        pose proof (mAdvance_det _ _ _ hTu (reaches_done _)) as ->.
        pose proof (mAdvance_det _ _ _ hTw (reaches_done _)) as ->.
        destruct (BLo_univ_inv _ _ _ hlo) as [P hP]. exists 2, P. exact hP. }
  destruct hTy as [k0 [P hP]].
  exists (tW TA TB), t0. repeat split; [exact hRT | exact hRt |].
  exact (exact_transfer k0 N (S N) (tW TA TB) t0 P hP (WUp_to_BUp_w N TA TB t0 hw0)).
Qed.

Lemma op_split_w_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k u : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_split_w_m go goM fl (TFork env (lenT rho)) goal k u = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_split_w_m in h. cbn_p_in h.
  sel_hyp h hhit hck; [| discriminate hck].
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
  assert (hE1 : EnvSat (rho ++ ta :: tf :: nil) N0 (assume_ty_m env A0 (lenT rho))).
  { exact (assume_ty_sound (envSat_ext hext hE0) hrho1 (den_ext hext hA) (BUp_le _ _ hlt TA ta hta)). }
  assert (hWF : LayerSat (rho ++ ta :: tf :: nil) N0
      (TFork N14 (TFork (TFork TLeaf (lenT rho))
        (TFork u (TFork (TFork N2 (lenT rho)) (TFork A0 B0)))))).
  { refine (LSWF _ _ hrho2 (symAt_ext hext hu0) (DSym _ hrho1) (den_ext hext hA) (den_ext hext hB) eq_refl _ _).
    - intros TB1 hTB1 b hb. exact (htot TB1 hTB1 b (BLo_le _ _ (le_of_lt_n hlt) TB1 b hb)).
    - intros TB1 hTB1 b y hb hfy.
      exact (WUp_mono _ _ _ _ (BLo_le _ _ (le_of_lt_n hlt)) (BUp_le _ _ (le_of_lt_n hlt)) TA TB y
        (hch TB1 hTB1 b y (BLo_le _ _ (le_of_lt_n hlt) TB1 b hb) hfy)). }
  assert (hSub : LayerSat (rho ++ ta :: tf :: nil) N0
      (TFork N1 (TFork u (v_fork_m (TFork N2 (lenT rho)) (TFork N2 (TFork TLeaf (lenT rho))))))).
  { exact (LSSubst _ _ (symAt_ext hext hu0) (den_v_fork (DSym _ hrho1) (DSym _ hrho2))). }
  pose proof (ESCons _ hSub (ESCons _ hWF hE1)) as hE3.
  rewrite <- (lenT_snoc2 rho ta tf) in hck.
  destruct (call_k_sound hgo hck M_T M_v hE3 (sim_ext hext hST) (sim_ext hext hSv)) as [T [t [hT [ht_v hlo]]]].
  exists T, t. repeat split; [exact hT | exact ht_v | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

Lemma op_w_child_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k f0 b0 steps pf_b : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_w_child_m go goM fl (TFork env (lenT rho)) goal k f0 b0 steps pf_b = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_w_child_m in h. cbn_p_in h.
  sel_hyp h hc h1; [| discriminate h1].
  destruct (and_inv hc) as [hsym hwf].
  destruct (v_wf_den _ _ hwf) as [tb hDb].
  sel_hyp h1 hhit h2; [| discriminate h2].
  destruct (is_stem_inv hhit) as [p hp].
  destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
  destruct (layer_inv14 hlay ht) as [u2 [u [sv [A [B [t2 [tu [tv1 [TA [TB [-> [hu2 [hu [hsv [hA [hB [htu [htot hch]]]]]]]]]]]]]]]]]].
  assert (ef : resolve_head_m (natToTree 16) env f0 = TFork N2 u2).
  { destruct (v_is_sym_inv hsym) as [fu hfu].
    rewrite hfu in hk |- *. cbn_p_in hk. rewrite hk. reflexivity. }
  cbn_p_in hpp. subst p.
  rewrite hp in h2. cbn_p_in h2.
  sel_hyp h2 hc2 hck; [| discriminate hck].
  destruct (and_inv hc2) as [hb1 hgoB].
  destruct (is_stem_inv hb1) as [b1 hb1_eq].
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  destruct (eval_mach_sim hE0 (sim_den (DMRun _ hB hsv (DSNil _))) hb1_eq) as [TB1 [hTB1 hDB1]].
  rewrite hb1_eq in hgoB. cbn_p_in hgoB.
  destruct (hgo rho env _ pf_b hgoB (MDone TB1) (MDone tb)
      hE0 (sim_den (DMDone _ hDB1)) (sim_den (DMDone _ hDb)))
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
  assert (hDf : Den (rho ++ tc :: nil) (resolve_head_m (natToTree 16) env f0) t2).
  { rewrite ef. exact (DSym _ (symAt_ext hext hu2)). }
  pose proof (ESCons _ (LSMemo _ _ hDf (den_ext hext hDb) hrhoc hfc) hE1) as hE2.
  rewrite <- (lenT_snoc rho tc) in hck.
  destruct (call_k_sound hgo hck M_T M_v hE2 (sim_ext hext hST) (sim_ext hext hSv)) as [T [t [hT [ht_v hlo]]]].
  exists T, t. repeat split; [exact hT | exact ht_v | exact (BLo_le _ _ (le_S_both (le_of_lt_n hlt)) T t hlo)].
Qed.

Lemma op_intro_wrec_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k steps : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_intro_wrec_m go goM fl (TFork env (lenT rho)) goal k steps = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_intro_wrec_m in h. cbn_p_in h.
  sel_hyp h hboth h1; [| discriminate h1].
  destruct (and_inv hboth) as [hSTo hSvo].
  destruct (is_stem_inv hSTo) as [tv htv].
  destruct (is_stem_inv hSvo) as [vv hvv].
  destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
  destruct (eval_mach_sim hE hSv hvv) as [f [hRf hDf]].
  rewrite htv, hvv in h1. cbn_p_in h1.
  sel_hyp h1 hc h2; [| discriminate h2].
  destruct (and_inv hc) as [hwp hfix].
  destruct (is_pi_ty_sound hE hwp hDT) as [p [-> hp]].
  sel_hyp h2 hfk h3; [| discriminate h3].
  destruct (v_is_fork_sound hfk hp) as [TA [TF [-> [hA hF]]]].
  sel_hyp h3 hc2 hck; [| discriminate hck].
  destruct (and_inv hc2) as [hww hfkW].
  pose proof (resolve_sound hE (natToTree 16) hA) as hAr.
  destruct (is_w_ty_sound hE hww hAr) as [pw [-> hpw]].
  destruct (v_is_fork_sound hfkW hpw) as [TWA [TWB [-> [hWA hWB]]]].
  exists (tPi (tW TWA TWB) TF), f. repeat split; [exact hRT | exact hRf |].
  apply BLo_of_LoK. rewrite tyKind_pi.
  intros a ha.
  destruct N as [| N'].
  - exfalso. exact (nat_not_lt_zero hlt).
  - pose proof (nat_le_of_lt_succ _ _ hlt) as hle'.
    assert (hw_a : WUp (BLo N') (BUp N') TWA TWB a).
    { pose proof (BUp_upK _ _ _ ha) as hup'. rewrite tyKind_w in hup'. exact hup'. }
    refine (wUp_desc_ind (BLo N') (BUp N') TWA TWB
      (fun z => exists B y, EvalsTo TF z B /\ EvalsTo f z y /\ BLo (S N') B y) _ a hw_a).
    intros z hz ih.
    pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
    pose proof (ext_app rho (z :: nil)) as hext.
    pose proof (symAt_len rho z nil) as hrhoz.
    assert (hz_up_N : BUp (S N') (tW TWA TWB) z).
    { rewrite BUp_succ, tyKind_w. split; [exact hz | exact (BUp_exact _ _ _ (WUp_to_BUp_w N' TWA TWB z hz))]. }
    pose proof (BUp_le _ _ (le_S_both hle') (tW TWA TWB) z hz_up_N) as hz_up.
    assert (hE1 : EnvSat (rho ++ z :: nil) N0
        (assume_ty_m env (resolve_head_m (natToTree 16) env (v_left_m (wait_dat_m env tv))) (lenT rho))).
    { exact (assume_ty_sound (envSat_ext hext hE0) hrhoz (den_ext hext hAr) hz_up). }
    assert (hWRec : LayerSat (rho ++ z :: nil) N0
        (TFork N13 (TFork vv
          (TFork (TFork (resolve_head_m (natToTree 16) env (v_left_m (wait_dat_m env tv))) (v_right_m (wait_dat_m env tv)))
            (TFork (lenT rho) (v_right_m (wait_dat_m env (resolve_head_m (natToTree 16) env (v_left_m (wait_dat_m env tv)))))))))).
    { refine (LSWRec _ _ hle' (den_ext hext hDf) (den_ext hext hAr) (den_ext hext hF)
        hrhoz (den_ext hext hWB) _).
      intros a' hdesc _ B' hFB'.
      destruct (ih a' hdesc) as [B'' [y [hFB'' [hfy hlo']]]].
      pose proof (evalsTo_det _ _ _ _ hFB'' hFB') as ->.
      exists y. split; [exact hfy | exact (BUp_le _ _ (le_of_lt_n hlt) B' y (BLo_BUp (S N') B' y hlo'))]. }
    pose proof (ESCons _ hWRec hE1) as hE2.
    rewrite <- (lenT_snoc rho z) in hck.
    pose proof (unfold_fix_app_sim (den_ext hext hDf) (DSym _ hrhoz)) as hSimV.
    destruct (call_k_sound hgo hck (MRun TF z nil) (MRun f z nil) hE2
        (sim_den (DMRun _ (den_ext hext hF) (DSym _ hrhoz) (DSNil _)))
        hSimV) as [B [y [hFB [hfy hlo]]]].
    exists B, y. repeat split; [exact hFB | exact hfy | exact (BLo_le _ _ (le_S_both hle') B y hlo)].
Qed.

Lemma op_app_wih_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k f0 c0 steps pf_c : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_app_wih_m go goM fl (TFork env (lenT rho)) goal k f0 c0 steps pf_c = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_app_wih_m in h. cbn_p_in h.
  sel_hyp h hc h1; [| discriminate h1].
  destruct (and_inv hc) as [hhit hc2].
  destruct (and_inv hc2) as [hsym hc3].
  destruct (and_inv hc3) as [hnat hlt_c].
  destruct (is_stem_inv hhit) as [p hp].
  destruct (v_is_sym_inv hsym) as [cu hcu].
  rewrite hcu in hnat, hlt_c. cbn_p_in hnat. cbn_p_in hlt_c.
  destruct (symAt_nat_lt rho cu hnat hlt_c) as [tc htc].
  destruct (lookup_tagged_sat hE hp ltac:(discriminate)) as [l [hlay [ht [hk hpp]]]].
  destruct (layer_inv13 hlay ht) as [f_l [A_l [F_l [orig_l [B_l [_ [_ [_ [_ [_ [_ [-> _]]]]]]]]]]]].
  cbn_p_in hpp. subst p.
  destruct (w_rec_desc_sound hE hp) as [tf [TA [TF [to [TB0 [N_rec [_ [hDf [hA [hF [_ [_ [hih hdesc_fn]]]]]]]]]]]]].
  rewrite hp in h1. cbn_p_in h1. rewrite hcu in h1. cbn_p_in h1.
  sel_hyp h1 hdesc hcf; [| discriminate hcf].
  pose proof (hdesc_fn cu tc htc hdesc) as hwd.
  pose proof (DSym _ htc) as hDc.
  exact (check_fn_call_sound hlt hgo hE hDf hA hF
    (fun tx hDx => eq_ind tc (fun t => BLo N TA t -> forall B, EvalsTo TF t B -> exists y, EvalsTo tf t y /\ BUp N B y)
      (hih tc hwd) tx (eq_sym (den_det hDx hDc)))
    hcf M_T M_v hE hST hSv).
Qed.

Lemma op_univ_w_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {fl env goal steps pA pB : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM)
  (h : op_univ_w_m go goM fl (TFork env (lenT rho)) goal steps pA pB = TLeaf) :
  GoalOk N rho env goal.
Proof.
  intros M_T M_v hE hST hSv.
  unfold op_univ_w_m in h. cbn_p_in h.
  sel_hyp h hboth h1; [| discriminate h1].
  destruct (and_inv hboth) as [hSTo hSvo].
  destruct (is_stem_inv hSTo) as [tv htv].
  destruct (is_stem_inv hSvo) as [vv hvv].
  destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
  destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
  rewrite htv, hvv in h1. cbn_p_in h1.
  sel_hyp h1 hc h2; [| discriminate h2].
  destruct (and_inv hc) as [hwu hww].
  destruct (is_univ_ty_sound hE hwu hDT) as [pk [-> hpk]].
  destruct (is_w_ty_sound hE hww hDt) as [pw [-> hpw]].
  sel_hyp h2 hc2 hfam; [| discriminate hfam].
  destruct (and_inv hc2) as [hconc hc1].
  destruct (and_inv hc1) as [hnat hfk].
  destruct (is_stem_inv hconc) as [kv hkv].
  rewrite hkv in hpk, hnat, hfam. cbn_p_in hnat. cbn_p_in hfam.
  pose proof (den_conc_inv hpk) as ->.
  destruct (Nat_inv kv hnat) as [k0 ->].
  destruct (v_is_fork_sound hfk hpw) as [TA [TF [-> [hA hF]]]].
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  destruct (check_univ_fam_sound hgo hE0 hA hF hfam) as [PA [hPA [htot hB]]].
  destruct (tySem_w_of_pointwise k0 TA TF PA hPA htot hB) as [P hP].
  exists (tUniv k0), (tW TA TF). repeat split; [exact hRT | exact hRt |].
  apply BLo_of_LoK. rewrite tyKind_univ. exists P. exact hP.
Qed.

Theorem h_w_step_sound : SoundHandlerStep h_w_step_m.
Proof.
  intros N0 N go goM fl1 rho env goal op k hlt hgo h.
  unfold h_w_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp_ h0 h1; [injection h1 as hs; exact (op_intro_w_sound hlt hgo hs) |].
  sel_hyp_ h1 h2; [injection h2 as hs; exact (op_w_hit_sound hlt hgo hs) |].
  sel_hyp_ h2 h3; [injection h3 as hs; exact (op_split_w_sound hlt hgo hs) |].
  sel_hyp_ h3 h4; [injection h4 as hs; exact (op_w_child_sound hlt hgo hs) |].
  sel_hyp_ h4 h5; [injection h5 as hs; exact (op_intro_wrec_sound hlt hgo hs) |].
  sel_hyp_ h5 h6; [injection h6 as hs; exact (op_app_wih_sound hlt hgo hs) |].
  sel_hyp_ h6 hf; [injection hf as hs; exact (op_univ_w_sound hlt hgo hs) | discriminate hf].
Qed.

(* ================================================================ *)
(* 8. Compositional Engine & Stack Soundness (`ValidStack` -> Sound)*)
(* ================================================================ *)

Theorem eff_engine_sound (h : Tree) (hC1 : Tree -> (Tree -> Tree) -> Tree)
  (hM : Tree -> (Tree -> Tree) -> Tree -> Tree) (hsound : SoundHandler hM) :
  forall fl, GoOk (flen fl) (eff_engine_m h hC1 hM fl).
Proof.
  intro fl.
  induction fl as [| fl1 ih | a _ fl1 ih].
  - intros rho env goal pf hr. discriminate hr.
  - intros rho env goal pf hr.
    change (selT (env_pruned_m env) TLeaf
      (selT (is_eff_op_m pf)
        (hM (eff_engine_c2 h hC1 hM fl1) (eff_engine_m h hC1 hM fl1)
          (TFork fl1 (TFork (TFork env (lenT rho))
            (TFork goal (TFork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf))))))
        (TStem TLeaf)) = TLeaf) in hr.
    sel_hyp hr hp hr1.
    + intros M_T M_v hE _ _. exfalso. exact (env_not_pruned hE hp).
    + sel_hyp_ hr1 hh; [| discriminate hh].
      exact (hsound (flen fl1) (S (flen fl1)) _ _ fl1 rho env goal _ _ (nat_lt_succ_self _) ih hh).
  - intros rho env goal pf hr.
    change (selT (env_pruned_m env) TLeaf
      (selT (is_eff_op_m pf)
        (hM (eff_engine_c2 h hC1 hM fl1) (eff_engine_m h hC1 hM fl1)
          (TFork fl1 (TFork (TFork env (lenT rho))
            (TFork goal (TFork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf))))))
        (TStem TLeaf)) = TLeaf) in hr.
    sel_hyp hr hp hr1.
    + intros M_T M_v hE _ _. exfalso. exact (env_not_pruned hE hp).
    + sel_hyp_ hr1 hh; [| discriminate hh].
      exact (hsound (flen fl1) (S (flen fl1)) _ _ fl1 rho env goal _ _ (nat_lt_succ_self _) ih hh).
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
    repeat split; [exact (h_pure_l2 h0 c1 m hl1 hl2) | exact (h_pure_l3 h0 c1 m hl1 hl2) | exact (chain_h_sound h_pure_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_pi_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_pi_c2 h0 c1 m), (h_pi_m h0 c1 m).
    repeat split; [exact (h_pi_l2 h0 c1 m hl1 hl2) | exact (h_pi_l3 h0 c1 m hl1 hl2) | exact (chain_h_sound h_pi_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_univ_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_univ_c2 h0 c1 m), (h_univ_m h0 c1 m).
    repeat split; [exact (h_univ_l2 h0 c1 m hl1 hl2) | exact (h_univ_l3 h0 c1 m hl1 hl2) | exact (chain_h_sound h_univ_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_ind_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_ind_c2 h0 c1 m), (h_ind_m h0 c1 m).
    repeat split; [exact (h_ind_l2 h0 c1 m hl1 hl2) | exact (h_ind_l3 h0 c1 m hl1 hl2) | exact (chain_h_sound h_ind_step_sound hs)].
  - destruct ih as [c1 [m [hl1 [hl2 hs]]]].
    pose proof (evalsTo_det _ _ _ _ hev (h_w_l1 h0 c1 m hl1 hl2)) as ->.
    exists (h_w_c2 h0 c1 m), (h_w_m h0 c1 m).
    repeat split; [exact (h_w_l2 h0 c1 m hl1 hl2) | exact (h_w_l3 h0 c1 m hl1 hl2) | exact (chain_h_sound h_w_step_sound hs)].
Qed.

(* ================================================================ *)
(* 9. Stack Monotonicity (`H_PURE <= H_BASE <= H_IND <= H_FULL`)    *)
(* ================================================================ *)

Definition GoLe (f g : Tree -> Tree) : Prop :=
  forall r, f r = TLeaf -> g r = TLeaf.

Lemma call_k_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  {fl ctx goal k arg : Tree} :
  call_k_m g1 m1 fl ctx goal k arg = TLeaf ->
  call_k_m g2 m2 fl ctx goal k arg = TLeaf.
Proof.
  intro h. unfold call_k_m in h |- *.
  sel_hyp h hs hr; [rewrite hs; exact (hle _ hr) | discriminate hr].
Qed.

Lemma step_hyp_branch_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  {fl ctx goal k br env0 steps m0 : Tree} :
  step_hyp_branch_m g1 m1 fl ctx goal k br env0 steps m0 = TLeaf ->
  step_hyp_branch_m g2 m2 fl ctx goal k br env0 steps m0 = TLeaf.
Proof.
  intro h. unfold step_hyp_branch_m in h |- *.
  generalize dependent (m_steps_env_m fl env0 TLeaf steps m0). intros m h.
  sel_hyp h hfk h0.
  - rewrite hfk. sel_hyp h0 h1 h2.
    + rewrite h1. sel_hyp h2 h3 h4; [rewrite h3; reflexivity | rewrite (selT_ne h3); exact (call_k_mono (g2 := g2) hle h4)].
    + rewrite (selT_ne h1). sel_hyp h2 h3 h4; [rewrite h3; exact (call_k_mono (g2 := g2) hle h4) | rewrite (selT_ne h3); exact (call_k_mono (g2 := g2) hle h4)].
  - rewrite (selT_ne hfk). exact (call_k_mono (g2 := g2) hle h0).
Qed.

Lemma check_univ_fam_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  {ctx lvl A fam pA pB : Tree} :
  check_univ_fam_m g1 m1 ctx lvl A fam pA pB = TLeaf ->
  check_univ_fam_m g2 m2 ctx lvl A fam pA pB = TLeaf.
Proof.
  intro h. unfold check_univ_fam_m in h |- *.
  sel_hyp h h1 h2; [| discriminate h2].
  rewrite (hle _ h1).
  sel_hyp h2 h3 h4; [rewrite h3; exact (hle _ h4) | rewrite (selT_ne h3); exact (hle _ h4)].
Qed.

Lemma check_fn_call_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  {fl ctx goal f A fam x steps pf_x k : Tree} :
  check_fn_call_m g1 m1 fl ctx goal f A fam x steps pf_x k = TLeaf ->
  check_fn_call_m g2 m2 fl ctx goal f A fam x steps pf_x k = TLeaf.
Proof.
  intro h. unfold check_fn_call_m in h |- *.
  sel_hyp h hc h2; [| discriminate h2].
  destruct (and_inv hc) as [hwf hgoX].
  rewrite hwf, (hle _ hgoX).
  sel_hyp h2 hs hck; [rewrite hs; exact (call_k_mono (g2 := g2) hle hck) | discriminate hck].
Qed.

Lemma h_pure_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  h_pure_step_m g1 m1 fr = TStem TLeaf -> h_pure_step_m g2 m2 fr = TStem TLeaf.
Proof.
  intro h. unfold h_pure_step_m in h |- *.
  sel_hyp h hc h0; [| discriminate h0]. rewrite (selT_pos hc).
  sel_hyp h0 t0 h1; [rewrite t0; exact h1 | rewrite (selT_ne t0)].
  sel_hyp h1 t1 h2; [rewrite t1; exact h2 | rewrite (selT_ne t1)].
  sel_hyp h2 t2 h3; [rewrite t2; exact h3 | rewrite (selT_ne t2)].
  sel_hyp h3 t3 h4.
  { rewrite (selT_pos t3). f_equal. injection h4 as h'. unfold op_step_hyp_m in h' |- *.
    sel_hyp h' hs1 hb; [discriminate hb | rewrite (selT_ne hs1)].
    sel_hyp hb hfk hb1; [rewrite hfk | discriminate hb1].
    sel_hyp hb1 hs2 hb2; [rewrite hs2; exact hb2 | rewrite (selT_ne hs2)].
    sel_hyp hb2 hs3 hb3; [rewrite hs3 | discriminate hb3].
    sel_hyp hb3 hs4 hb4; [rewrite hs4; exact (call_k_mono (g2 := g2) hle hb4) | rewrite (selT_ne hs4)].
    sel_hyp hb4 hs5 hb5.
    { rewrite hs5. destruct (and_inv hb5) as [ha hb'].
      rewrite (step_hyp_branch_mono (g2 := g2) hle ha), (step_hyp_branch_mono (g2 := g2) hle hb'). reflexivity. }
    rewrite (selT_ne hs5). sel_hyp hb5 hs6 hb6; [| discriminate hb6].
    rewrite hs6. destruct (and_inv hb6) as [ha hb'].
    rewrite (step_hyp_branch_mono (g2 := g2) hle ha), (step_hyp_branch_mono (g2 := g2) hle hb'). reflexivity. }
  rewrite (selT_ne t3). sel_hyp h4 t4 h5.
  { rewrite (selT_pos t4). f_equal. injection h5 as h'. unfold op_split_m in h' |- *.
    sel_hyp h' hs1 hb; [discriminate hb | rewrite (selT_ne hs1)].
    destruct (and_inv hb) as [ha hbc]. destruct (and_inv hbc) as [hb' hc'].
    rewrite (call_k_mono (g2 := g2) hle ha), (call_k_mono (g2 := g2) hle hb'), (call_k_mono (g2 := g2) hle hc'). reflexivity. }
  rewrite (selT_ne t4). sel_hyp h5 t5 h6.
  { rewrite (selT_pos t5). f_equal. injection h6 as h'. unfold op_split_eq_m in h' |- *.
    sel_hyp h' hs1 hb1; [discriminate hb1 | rewrite (selT_ne hs1)].
    sel_hyp hb1 hs2 hb; [rewrite hs2 | discriminate hb].
    destruct (and_inv hb) as [ha hb'].
    rewrite (call_k_mono (g2 := g2) hle ha), (call_k_mono (g2 := g2) hle hb'). reflexivity. }
  rewrite (selT_ne t5). sel_hyp h6 t6 h7.
  { rewrite (selT_pos t6). f_equal. injection h7 as h'. unfold op_sigma_intro_m in h' |- *.
    sel_hyp h' hs1 hb1; [rewrite hs1 | discriminate hb1].
    sel_hyp hb1 hs2 hb2; [rewrite hs2 | discriminate hb2].
    sel_hyp hb2 hs3 hb3; [rewrite hs3 | discriminate hb3].
    destruct (and_inv hb3) as [ha hb']. rewrite (hle _ ha), (hle _ hb'). reflexivity. }
  rewrite (selT_ne t6). sel_hyp h7 t7 h8.
  { rewrite (selT_pos t7). f_equal. injection h8 as h'. unfold op_split_sigma_m in h' |- *.
    sel_hyp h' hs1 hb; [rewrite hs1; exact (call_k_mono (g2 := g2) hle hb) | discriminate hb]. }
  rewrite (selT_ne t7). sel_hyp h8 t8 h9.
  { rewrite (selT_pos t8). f_equal. injection h9 as h'. unfold op_resolve_snd_m in h' |- *.
    sel_hyp h' hs1 hb1; [rewrite hs1 | discriminate hb1].
    sel_hyp hb1 hs2 hb2; [rewrite hs2; exact (call_k_mono (g2 := g2) hle hb2) | discriminate hb2]. }
  rewrite (selT_ne t8). sel_hyp h9 t9 h10.
  { rewrite (selT_pos t9). f_equal. injection h10 as h'. unfold op_cut_m in h' |- *.
    sel_hyp h' hs1 hb; [rewrite (hle _ hs1); exact (call_k_mono (g2 := g2) hle hb) | discriminate hb]. }
  rewrite (selT_ne t9). sel_hyp h10 t10 hf; [| discriminate hf].
  rewrite (selT_pos t10). f_equal. injection hf as h'. unfold op_step_goal_m in h' |- *. exact (call_k_mono (g2 := g2) hle h').
Qed.

Lemma stem_inj {a b : Tree} (h : TStem a = TStem b) : a = b.
Proof. injection h; auto. Qed.

Lemma h_pi_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  h_pi_step_m g1 m1 fr = TStem TLeaf -> h_pi_step_m g2 m2 fr = TStem TLeaf.
Proof.
  intro h. unfold h_pi_step_m in h |- *.
  sel_hyp h hc h0; [| discriminate h0]. rewrite (selT_pos hc).
  sel_hyp h0 t0 h1.
  { rewrite (selT_pos t0). f_equal. pose proof (stem_inj h1) as h'.
    sel_hyp h' hs1 hb1; [rewrite (selT_pos hs1) | discriminate hb1].
    sel_hyp hb1 hs2 hb2; [rewrite (selT_pos hs2) | discriminate hb2].
    sel_hyp hb2 hs3 hb3; [rewrite (selT_pos hs3); exact (call_k_mono (g2 := g2) hle hb3) | discriminate hb3]. }
  rewrite (selT_ne t0). sel_hyp h1 t1 h2.
  { rewrite (selT_pos t1). f_equal. pose proof (stem_inj h2) as h'.
    sel_hyp h' hs1 hb1; [rewrite (selT_pos hs1) | discriminate hb1].
    sel_hyp hb1 hs2 hb2; [rewrite (selT_pos hs2); exact (check_fn_call_mono (g2 := g2) hle hb2) | discriminate hb2]. }
  rewrite (selT_ne t1). sel_hyp h2 t2 h3; [rewrite t2; exact h3 | rewrite (selT_ne t2)].
  sel_hyp h3 t3 hf; [| discriminate hf].
  rewrite (selT_pos t3). f_equal. pose proof (stem_inj hf) as h'.
  sel_hyp h' hs1 hb1; [rewrite (selT_pos hs1) | discriminate hb1].
  sel_hyp hb1 hs2 hb2; [rewrite (selT_pos hs2) | discriminate hb2].
  sel_hyp hb2 hs3 hb3; [rewrite (selT_pos hs3); exact (check_univ_fam_mono (g2 := g2) hle hb3) | discriminate hb3].
Qed.

Lemma h_univ_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  h_univ_step_m g1 m1 fr = TStem TLeaf -> h_univ_step_m g2 m2 fr = TStem TLeaf.
Proof.
  intro h. unfold h_univ_step_m in h |- *.
  sel_hyp h hc h0; [| discriminate h0]. rewrite (selT_pos hc).
  sel_hyp h0 t0 h1; [rewrite t0; exact h1 | rewrite (selT_ne t0)].
  sel_hyp h1 t1 h2; [rewrite t1; exact h2 | rewrite (selT_ne t1)].
  sel_hyp h2 t2 h3; [rewrite t2; exact h3 | rewrite (selT_ne t2)].
  sel_hyp h3 t3 h4; [rewrite t3; exact h4 | rewrite (selT_ne t3)].
  sel_hyp h4 t4 hf; [| discriminate hf].
  rewrite (selT_pos t4). f_equal. pose proof (stem_inj hf) as h'.
  sel_hyp h' hs1 hb1; [rewrite (selT_pos hs1) | discriminate hb1].
  sel_hyp hb1 hs2 hb2; [rewrite (selT_pos hs2) | discriminate hb2].
  sel_hyp hb2 hs3 hb3; [rewrite (selT_pos hs3); exact (check_univ_fam_mono (g2 := g2) hle hb3) | discriminate hb3].
Qed.

Lemma h_ind_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  h_ind_step_m g1 m1 fr = TStem TLeaf -> h_ind_step_m g2 m2 fr = TStem TLeaf.
Proof.
  intro h. unfold h_ind_step_m in h |- *.
  sel_hyp h hc h0; [| discriminate h0]. rewrite (selT_pos hc).
  sel_hyp h0 t0 h1.
  { rewrite (selT_pos t0). f_equal. pose proof (stem_inj h1) as h'.
    sel_hyp h' hs1 hb1; [rewrite (selT_pos hs1) | discriminate hb1].
    sel_hyp hb1 hs2 hb2; [rewrite (selT_pos hs2) | discriminate hb2].
    sel_hyp hb2 hs3 hb3; [rewrite (selT_pos hs3); exact (call_k_mono (g2 := g2) hle hb3) | discriminate hb3]. }
  rewrite (selT_ne t0). sel_hyp h1 t1 hf; [| discriminate hf].
  rewrite (selT_pos t1). f_equal. pose proof (stem_inj hf) as h'.
  sel_hyp h' hs1 hb1; [rewrite (selT_pos hs1) | discriminate hb1].
  sel_hyp hb1 hs2 hb2; [rewrite (selT_pos hs2); exact (check_fn_call_mono (g2 := g2) hle hb2) | discriminate hb2].
Qed.

(* Tag-disjointness lemmas *)
Lemma tag_ne_tree_eq {a b : nat} (hne : a <> b) :
  tree_eq_m (natToTree a) (natToTree b) <> TLeaf.
Proof. intro he. exact (hne (natToTree_inj _ _ (tree_eq_inv _ _ he))). Qed.

Lemma ne_of_lt_or_gt {n k a b : nat} (h : n < a \/ b < n) (hk1 : a <= k) (hk2 : k <= b) : n <> k.
Proof.
  destruct h as [hlt | hgt].
  - exact (nat_ne_of_lt (nat_lt_of_lt_of_le hlt hk1)).
  - exact (nat_ne_of_gt (nat_lt_of_le_of_lt hk2 hgt)).
Qed.

Ltac solve_le := repeat (first [exact (le_n _) | apply le_S]).

Lemma h_pure_tag_le (g : Tree) (m : Tree -> Tree) (fr : Tree)
  (h : h_pure_step_m g m fr = TStem TLeaf) :
  exists n, pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n /\ n <= 10.
Proof.
  unfold h_pure_step_m in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 t0 h1; [exists 0; split; [exact (tree_eq_inv _ _ t0) | solve_le] |].
  sel_hyp h1 t1 h2; [exists 1; split; [exact (tree_eq_inv _ _ t1) | solve_le] |].
  sel_hyp h2 t2 h3; [exists 2; split; [exact (tree_eq_inv _ _ t2) | solve_le] |].
  sel_hyp h3 t3 h4; [exists 3; split; [exact (tree_eq_inv _ _ t3) | solve_le] |].
  sel_hyp h4 t4 h5; [exists 4; split; [exact (tree_eq_inv _ _ t4) | solve_le] |].
  sel_hyp h5 t5 h6; [exists 5; split; [exact (tree_eq_inv _ _ t5) | solve_le] |].
  sel_hyp h6 t6 h7; [exists 6; split; [exact (tree_eq_inv _ _ t6) | solve_le] |].
  sel_hyp h7 t7 h8; [exists 7; split; [exact (tree_eq_inv _ _ t7) | solve_le] |].
  sel_hyp h8 t8 h9; [exists 10; split; [exact (tree_eq_inv _ _ t8) | solve_le] |].
  sel_hyp h9 t9 h10; [exists 8; split; [exact (tree_eq_inv _ _ t9) | solve_le] |].
  sel_hyp h10 t10 hf; [exists 9; split; [exact (tree_eq_inv _ _ t10) | solve_le] | discriminate hf].
Qed.

Lemma h_pi_tag_range (g : Tree) (m : Tree -> Tree) (fr : Tree)
  (h : h_pi_step_m g m fr = TStem TLeaf) :
  exists n, pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n /\ 11 <= n /\ n <= 14.
Proof.
  unfold h_pi_step_m in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 t0 h1; [exists 11; repeat split; [exact (tree_eq_inv _ _ t0) | solve_le | solve_le] |].
  sel_hyp h1 t1 h2; [exists 12; repeat split; [exact (tree_eq_inv _ _ t1) | solve_le | solve_le] |].
  sel_hyp h2 t2 h3; [exists 13; repeat split; [exact (tree_eq_inv _ _ t2) | solve_le | solve_le] |].
  sel_hyp h3 t3 hf; [exists 14; repeat split; [exact (tree_eq_inv _ _ t3) | solve_le | solve_le] | discriminate hf].
Qed.

Lemma h_univ_tag_range (g : Tree) (m : Tree -> Tree) (fr : Tree)
  (h : h_univ_step_m g m fr = TStem TLeaf) :
  exists n, pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n /\ 15 <= n /\ n <= 19.
Proof.
  unfold h_univ_step_m in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 t0 h1; [exists 15; repeat split; [exact (tree_eq_inv _ _ t0) | solve_le | solve_le] |].
  sel_hyp h1 t1 h2; [exists 16; repeat split; [exact (tree_eq_inv _ _ t1) | solve_le | solve_le] |].
  sel_hyp h2 t2 h3; [exists 17; repeat split; [exact (tree_eq_inv _ _ t2) | solve_le | solve_le] |].
  sel_hyp h3 t3 h4; [exists 18; repeat split; [exact (tree_eq_inv _ _ t3) | solve_le | solve_le] |].
  sel_hyp h4 t4 hf; [exists 19; repeat split; [exact (tree_eq_inv _ _ t4) | solve_le | solve_le] | discriminate hf].
Qed.

Lemma h_ind_tag_range (g : Tree) (m : Tree -> Tree) (fr : Tree)
  (h : h_ind_step_m g m fr = TStem TLeaf) :
  exists n, pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n /\ 20 <= n /\ n <= 21.
Proof.
  unfold h_ind_step_m in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 t0 h1; [exists 20; repeat split; [exact (tree_eq_inv _ _ t0) | solve_le | solve_le] |].
  sel_hyp h1 t1 hf; [exists 21; repeat split; [exact (tree_eq_inv _ _ t1) | solve_le | solve_le] | discriminate hf].
Qed.

Lemma h_pi_step_none_of_out (g : Tree) (m : Tree -> Tree) (fr : Tree) {n : nat}
  (htag : pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n)
  (hn : n < 11 \/ 14 < n) :
  h_pi_step_m g m fr = TLeaf.
Proof.
  unfold h_pi_step_m.
  destruct (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))) eqn:hf; [| reflexivity | reflexivity].
  rewrite htag.
  rewrite (selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt (k := 11) hn ltac:(solve_le) ltac:(solve_le)))).
  rewrite (selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt (k := 12) hn ltac:(solve_le) ltac:(solve_le)))).
  rewrite (selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt (k := 13) hn ltac:(solve_le) ltac:(solve_le)))).
  rewrite (selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt (k := 14) hn ltac:(solve_le) ltac:(solve_le)))).
  reflexivity.
Qed.

Lemma h_univ_step_none_of_out (g : Tree) (m : Tree -> Tree) (fr : Tree) {n : nat}
  (htag : pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n)
  (hn : n < 15 \/ 19 < n) :
  h_univ_step_m g m fr = TLeaf.
Proof.
  unfold h_univ_step_m.
  destruct (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))) eqn:hf; [| reflexivity | reflexivity].
  rewrite htag.
  rewrite (selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt (k := 15) hn ltac:(solve_le) ltac:(solve_le)))).
  rewrite (selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt (k := 16) hn ltac:(solve_le) ltac:(solve_le)))).
  rewrite (selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt (k := 17) hn ltac:(solve_le) ltac:(solve_le)))).
  rewrite (selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt (k := 18) hn ltac:(solve_le) ltac:(solve_le)))).
  rewrite (selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt (k := 19) hn ltac:(solve_le) ltac:(solve_le)))).
  reflexivity.
Qed.

Lemma h_ind_step_none_of_out (g : Tree) (m : Tree -> Tree) (fr : Tree) {n : nat}
  (htag : pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n)
  (hn : n < 20 \/ 21 < n) :
  h_ind_step_m g m fr = TLeaf.
Proof.
  unfold h_ind_step_m.
  destruct (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))) eqn:hf; [| reflexivity | reflexivity].
  rewrite htag.
  rewrite (selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt (k := 20) hn ltac:(solve_le) ltac:(solve_le)))).
  rewrite (selT_ne (tag_ne_tree_eq (ne_of_lt_or_gt (k := 21) hn ltac:(solve_le) ltac:(solve_le)))).
  reflexivity.
Qed.

Lemma h_w_step_none_of_lt22 (g : Tree) (m : Tree -> Tree) (fr : Tree) {n : nat}
  (htag : pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = natToTree n)
  (hn : n < 22) :
  h_w_step_m g m fr = TLeaf.
Proof.
  unfold h_w_step_m.
  destruct (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))) eqn:hf; [| reflexivity | reflexivity].
  rewrite htag.
  rewrite (selT_ne (tag_ne_tree_eq (nat_ne_of_lt (nat_lt_of_lt_of_le (c := 22) hn ltac:(solve_le))))).
  rewrite (selT_ne (tag_ne_tree_eq (nat_ne_of_lt (nat_lt_of_lt_of_le (c := 23) hn ltac:(solve_le))))).
  rewrite (selT_ne (tag_ne_tree_eq (nat_ne_of_lt (nat_lt_of_lt_of_le (c := 24) hn ltac:(solve_le))))).
  rewrite (selT_ne (tag_ne_tree_eq (nat_ne_of_lt (nat_lt_of_lt_of_le (c := 25) hn ltac:(solve_le))))).
  rewrite (selT_ne (tag_ne_tree_eq (nat_ne_of_lt (nat_lt_of_lt_of_le (c := 26) hn ltac:(solve_le))))).
  rewrite (selT_ne (tag_ne_tree_eq (nat_ne_of_lt (nat_lt_of_lt_of_le (c := 27) hn ltac:(solve_le))))).
  rewrite (selT_ne (tag_ne_tree_eq (nat_ne_of_lt (nat_lt_of_lt_of_le (c := 28) hn ltac:(solve_le))))).
  reflexivity.
Qed.

Theorem eff_engine_mono (h1 h2 : Tree)
  (c1 c2 : Tree -> (Tree -> Tree) -> Tree)
  (m1 m2 : Tree -> (Tree -> Tree) -> Tree -> Tree)
  (hstep : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 ->
    forall fr, m1 g1 f1 fr = TLeaf -> m2 g2 f2 fr = TLeaf) :
  forall fl, GoLe (eff_engine_m h1 c1 m1 fl) (eff_engine_m h2 c2 m2 fl).
Proof.
  intro fl.
  induction fl as [| fl1 ih | a _ fl1 ih]; intros r h.
  - discriminate h.
  - cbn [eff_engine_m] in h |- *.
    sel_hyp h hp h1'; [rewrite hp; reflexivity | rewrite (selT_ne hp)].
    sel_hyp h1' hop hm; [rewrite hop; exact (hstep _ _ _ _ ih _ hm) | discriminate hm].
  - cbn [eff_engine_m] in h |- *.
    sel_hyp h hp h1'; [rewrite hp; reflexivity | rewrite (selT_ne hp)].
    sel_hyp h1' hop hm; [rewrite hop; exact (hstep _ _ _ _ ih _ hm) | discriminate hm].
Qed.

Theorem H_PURE_le_H_BASE (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree)
  (h : H_PURE_m g1 f1 fr = TLeaf) : H_BASE_m g2 f2 fr = TLeaf.
Proof.
  unfold H_PURE_m in h. unfold H_BASE_m, H_PURE_m.
  sel_hyp h hs hv; [| discriminate hv].
  destruct (is_stem_inv hs) as [v hv_eq]. rewrite hv_eq in hv. cbn_p_in hv. subst v.
  destruct (h_pure_tag_le g1 f1 fr hv_eq) as [n [htag hn]].
  rewrite (h_pi_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 11) hn ltac:(solve_le)))).
  rewrite (h_univ_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 15) hn ltac:(solve_le)))).
  rewrite (h_pure_step_mono hle fr hv_eq). reflexivity.
Qed.

Theorem H_BASE_le_H_IND (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree)
  (h : H_BASE_m g1 f1 fr = TLeaf) : H_IND_m g2 f2 fr = TLeaf.
Proof.
  unfold H_BASE_m in h. unfold H_IND_m, H_BASE_m, H_PURE_m.
  sel_hyp h hs hv.
  - destruct (is_stem_inv hs) as [v hv_eq]. rewrite hv_eq in hv. cbn_p_in hv. subst v.
    destruct (h_pi_tag_range g1 f1 fr hv_eq) as [n [htag [_ hn]]].
    rewrite (h_ind_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 20) hn ltac:(solve_le)))).
    rewrite (h_pi_step_mono hle fr hv_eq). reflexivity.
  - sel_hyp hv hs1 hv1.
    + destruct (is_stem_inv hs1) as [v hv_eq]. rewrite hv_eq in hv1. cbn_p_in hv1. subst v.
      destruct (h_univ_tag_range g1 f1 fr hv_eq) as [n [htag [hn1 hn2]]].
      rewrite (h_ind_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 20) hn2 ltac:(solve_le)))).
      rewrite (h_pi_step_none_of_out g2 f2 fr htag (or_intror (nat_lt_of_lt_of_le (a := 14) ltac:(solve_le) hn1))).
      rewrite (h_univ_step_mono hle fr hv_eq). reflexivity.
    + unfold H_PURE_m in hv1. sel_hyp hv1 hs2 hv2; [| discriminate hv2].
      destruct (is_stem_inv hs2) as [v hv_eq]. rewrite hv_eq in hv2. cbn_p_in hv2. subst v.
      destruct (h_pure_tag_le g1 f1 fr hv_eq) as [n [htag hn]].
      rewrite (h_ind_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 20) hn ltac:(solve_le)))).
      rewrite (h_pi_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 11) hn ltac:(solve_le)))).
      rewrite (h_univ_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 15) hn ltac:(solve_le)))).
      rewrite (h_pure_step_mono hle fr hv_eq). reflexivity.
Qed.

Theorem H_IND_le_H_FULL (g1 g2 : Tree) (f1 f2 : Tree -> Tree) (hle : GoLe f1 f2) (fr : Tree)
  (h : H_IND_m g1 f1 fr = TLeaf) : H_FULL_m g2 f2 fr = TLeaf.
Proof.
  unfold H_IND_m in h. unfold H_FULL_m, H_IND_m, H_BASE_m, H_PURE_m.
  sel_hyp h hs hv.
  - destruct (is_stem_inv hs) as [v hv_eq]. rewrite hv_eq in hv. cbn_p_in hv. subst v.
    destruct (h_ind_tag_range g1 f1 fr hv_eq) as [n [htag [_ hn]]].
    rewrite (h_w_step_none_of_lt22 g2 f2 fr htag (nat_lt_of_le_of_lt (c := 22) hn ltac:(solve_le))).
    rewrite (h_ind_step_mono hle fr hv_eq). reflexivity.
  - unfold H_BASE_m in hv. sel_hyp hv hs0 hv0.
    + destruct (is_stem_inv hs0) as [v hv_eq]. rewrite hv_eq in hv0. cbn_p_in hv0. subst v.
      destruct (h_pi_tag_range g1 f1 fr hv_eq) as [n [htag [_ hn]]].
      rewrite (h_w_step_none_of_lt22 g2 f2 fr htag (nat_lt_of_le_of_lt (c := 22) hn ltac:(solve_le))).
      rewrite (h_ind_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 20) hn ltac:(solve_le)))).
      rewrite (h_pi_step_mono hle fr hv_eq). reflexivity.
    + sel_hyp hv0 hs1 hv1.
      * destruct (is_stem_inv hs1) as [v hv_eq]. rewrite hv_eq in hv1. cbn_p_in hv1. subst v.
        destruct (h_univ_tag_range g1 f1 fr hv_eq) as [n [htag [hn1 hn2]]].
        rewrite (h_w_step_none_of_lt22 g2 f2 fr htag (nat_lt_of_le_of_lt (c := 22) hn2 ltac:(solve_le))).
        rewrite (h_ind_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 20) hn2 ltac:(solve_le)))).
        rewrite (h_pi_step_none_of_out g2 f2 fr htag (or_intror (nat_lt_of_lt_of_le (a := 14) ltac:(solve_le) hn1))).
        rewrite (h_univ_step_mono hle fr hv_eq). reflexivity.
      * unfold H_PURE_m in hv1. sel_hyp hv1 hs2 hv2; [| discriminate hv2].
        destruct (is_stem_inv hs2) as [v hv_eq]. rewrite hv_eq in hv2. cbn_p_in hv2. subst v.
        destruct (h_pure_tag_le g1 f1 fr hv_eq) as [n [htag hn]].
        rewrite (h_w_step_none_of_lt22 g2 f2 fr htag (nat_lt_of_le_of_lt (c := 22) hn ltac:(solve_le))).
        rewrite (h_ind_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 20) hn ltac:(solve_le)))).
        rewrite (h_pi_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 11) hn ltac:(solve_le)))).
        rewrite (h_univ_step_none_of_out g2 f2 fr htag (or_introl (nat_lt_of_le_of_lt (c := 15) hn ltac:(solve_le)))).
        rewrite (h_pure_step_mono hle fr hv_eq). reflexivity.
Qed.
