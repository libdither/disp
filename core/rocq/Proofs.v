(*
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Proofs of `B_SPEC` (Rocq 9)
  ====================================================================================
  Every statement of `Spec.v`, proved with zero `Admitted` and zero axioms
  (`Closed under the global context` for all 11 theorems).
*)

From Corelib Require Import Init.Prelude Setoids.Setoid.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Model Sound.
Import KernelTree KernelLift.

(* ================================================================ *)
(* 1. `b_as(T, f)` behaves as `f`                                   *)
(* ================================================================ *)

Theorem b_as_identity_proved :
  forall T f cut x v,
    EvalsTo2 KernelTree.t_b_as T f cut ->
    (EvalsTo cut x v <-> EvalsTo f x v).
Proof.
  intros T f cut x v [r1 [Hr1 Hr2]].
  assert (Heq1 : r1 = b_as_c1 T) by exact (evalsTo_det _ _ _ _ Hr1 (b_as_l1 T)).
  subst r1.
  assert (Hcut : cut = TFork (TStem KernelTree.t_b_as_apply) (TFork TLeaf (TFork T f)))
    by exact (evalsTo_det _ _ _ _ Hr2 (b_as_l2 T f)).
  subst cut.
  unfold EvalsTo, mStart.
  rewrite (reaches_iff_step (MRun (TFork (TStem KernelTree.t_b_as_apply) (TFork TLeaf (TFork T f))) x nil)).
  change (mStep (MRun (TFork (TStem KernelTree.t_b_as_apply) (TFork TLeaf (TFork T f))) x nil))
    with (MRun KernelTree.t_b_as_apply x (FS (TFork TLeaf (TFork T f)) x :: nil)).
  rewrite (reaches_iff_step (MRun KernelTree.t_b_as_apply x (FS (TFork TLeaf (TFork T f)) x :: nil))).
  change (mStep (MRun KernelTree.t_b_as_apply x (FS (TFork TLeaf (TFork T f)) x :: nil)))
    with (MRun (TStem TLeaf) x
            (FRes (TStem (TStem KernelTree.t_pair_snd)) :: FS (TFork TLeaf (TFork T f)) x :: nil)).
  rewrite <- (reaches_of_settle (MRun (TStem TLeaf) x
            (FRes (TStem (TStem KernelTree.t_pair_snd)) :: FS (TFork TLeaf (TFork T f)) x :: nil))).
  rewrite mSettle_stem.
  change (mDeliver (TFork TLeaf x)
            (FRes (TStem (TStem KernelTree.t_pair_snd)) :: FS (TFork TLeaf (TFork T f)) x :: nil))
    with (MRun (TStem (TStem KernelTree.t_pair_snd)) (TFork TLeaf x)
            (FS (TFork TLeaf (TFork T f)) x :: nil)).
  rewrite mSettle_stem.
  change (mDeliver (TFork (TStem KernelTree.t_pair_snd) (TFork TLeaf x))
            (FS (TFork TLeaf (TFork T f)) x :: nil))
    with (MRun (TFork (TStem KernelTree.t_pair_snd) (TFork TLeaf x)) (TFork T f) nil).
  rewrite mSettle_fork.
  rewrite (reaches_iff_step (MRun (TFork (TStem KernelTree.t_pair_snd) (TFork TLeaf x)) (TFork T f) nil)).
  change (mStep (MRun (TFork (TStem KernelTree.t_pair_snd) (TFork TLeaf x)) (TFork T f) nil))
    with (MRun KernelTree.t_pair_snd (TFork T f) (FS (TFork TLeaf x) (TFork T f) :: nil)).
  rewrite (reaches_iff_step (MRun KernelTree.t_pair_snd (TFork T f) (FS (TFork TLeaf x) (TFork T f) :: nil))).
  change (mStep (MRun KernelTree.t_pair_snd (TFork T f) (FS (TFork TLeaf x) (TFork T f) :: nil)))
    with (MRun (TFork TLeaf KernelTree.t_test) T (FTo f :: FS (TFork TLeaf x) (TFork T f) :: nil)).
  rewrite (reaches_iff_step (MRun (TFork TLeaf KernelTree.t_test) T (FTo f :: FS (TFork TLeaf x) (TFork T f) :: nil))).
  change (mStep (MRun (TFork TLeaf KernelTree.t_test) T (FTo f :: FS (TFork TLeaf x) (TFork T f) :: nil)))
    with (MRun KernelTree.t_test f (FS (TFork TLeaf x) (TFork T f) :: nil)).
  rewrite (reaches_iff_step (MRun KernelTree.t_test f (FS (TFork TLeaf x) (TFork T f) :: nil))).
  destruct f as [| c | a b].
  - change (mStep (MRun KernelTree.t_test TLeaf (FS (TFork TLeaf x) (TFork T TLeaf) :: nil)))
      with (MRun TLeaf x nil).
    tauto.
  - change (mStep (MRun KernelTree.t_test (TStem c) (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil)))
      with (MRun TLeaf c (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil)).
    rewrite <- (reaches_of_settle (MRun TLeaf c (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil))).
    rewrite mSettle_leaf.
    rewrite (reaches_of_settle (mDeliver (TStem c) (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil))).
    change (mDeliver (TStem c) (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil))
      with (MRun (TStem c) x nil).
    tauto.
  - change (mStep (MRun KernelTree.t_test (TFork a b) (FS (TFork TLeaf x) (TFork T (TFork a b)) :: nil)))
      with (MRun TLeaf a (FTo b :: FS (TFork TLeaf x) (TFork T (TFork a b)) :: nil)).
    rewrite <- (reaches_of_settle (MRun TLeaf a (FTo b :: FS (TFork TLeaf x) (TFork T (TFork a b)) :: nil))).
    rewrite mSettle_leaf.
    change (mDeliver (TStem a) (FTo b :: FS (TFork TLeaf x) (TFork T (TFork a b)) :: nil))
      with (MRun (TStem a) b (FS (TFork TLeaf x) (TFork T (TFork a b)) :: nil)).
    rewrite mSettle_stem.
    rewrite (reaches_of_settle (mDeliver (TFork a b) (FS (TFork TLeaf x) (TFork T (TFork a b)) :: nil))).
    destruct a as [| ac | al ar].
    + change (mDeliver (TFork TLeaf b) (FS (TFork TLeaf x) (TFork T (TFork TLeaf b)) :: nil))
        with (MDone b).
      rewrite (reaches_iff_step (MRun (TFork TLeaf b) x nil)).
      change (mStep (MRun (TFork TLeaf b) x nil)) with (MDone b).
      tauto.
    + change (mDeliver (TFork (TStem ac) b) (FS (TFork TLeaf x) (TFork T (TFork (TStem ac) b)) :: nil))
        with (MRun (TFork (TStem ac) b) x nil).
      tauto.
    + change (mDeliver (TFork (TFork al ar) b) (FS (TFork TLeaf x) (TFork T (TFork (TFork al ar) b)) :: nil))
        with (MRun (TFork (TFork al ar) b) x nil).
      tauto.
Qed.

(* ================================================================ *)
(* 2. Valid Handler Stacks (`H_PURE`, `H_BASE`, `H_IND`, `H_FULL`)  *)
(* ================================================================ *)

Lemma valid_H_PURE : ValidStack KernelTree.t_H_PURE.
Proof. exact (VSPure _ _ VSFail (h_pure_l1 _ _ _ h_fail_l1 h_fail_l2)). Qed.

Lemma valid_stack_caps (row : Tree) : ValidStack (stack_caps_m row).
Proof.
  induction row as [| xs _ | xl _ xr ih].
  - exact VSFail.
  - exact VSFail.
  - destruct (validStack_lifted_sound ih) as [hC1 [hM [hh1 [hh2 _]]]].
    cbn [stack_caps_m].
    sel_goal_; [| exact ih].
    sel_goal_; [exact (VSPi _ _ ih (h_pi_l1 _ hC1 hM hh1 hh2)) |].
    sel_goal_; [exact (VSUniv _ _ ih (h_univ_l1 _ hC1 hM hh1 hh2)) |].
    sel_goal_; [exact (VSInd _ _ ih (h_ind_l1 _ hC1 hM hh1 hh2)) |].
    sel_goal_; [exact (VSW _ _ ih (h_w_l1 _ hC1 hM hh1 hh2)) | exact ih].
Qed.

Lemma valid_stack_of_row (row : Tree) : ValidStack (stack_of_row_m row).
Proof.
  pose proof (valid_stack_caps row) as hc.
  destruct (validStack_lifted_sound hc) as [hC1 [hM [hh1 [hh2 _]]]].
  exact (VSPure _ _ hc (h_pure_l1 _ hC1 hM hh1 hh2)).
Qed.

Lemma valid_H_BASE : ValidStack KernelTree.t_H_BASE.
Proof. exact (valid_stack_of_row KernelTree.t_ROW_BASE). Qed.

Lemma valid_H_IND : ValidStack KernelTree.t_H_IND.
Proof. exact (valid_stack_of_row KernelTree.t_ROW_IND). Qed.

Lemma valid_H_FULL : ValidStack KernelTree.t_H_FULL.
Proof. exact (valid_stack_of_row KernelTree.t_ROW_FULL). Qed.

Theorem valid_stacks_proved :
  ValidStack KernelTree.t_H_PURE /\
  ValidStack KernelTree.t_H_BASE /\
  ValidStack KernelTree.t_H_IND /\
  ValidStack KernelTree.t_H_FULL /\
  (forall row h, EvalsTo KernelTree.t_stack_of_row row h -> ValidStack h).
Proof.
  repeat split; [exact valid_H_PURE | exact valid_H_BASE | exact valid_H_IND | exact valid_H_FULL |].
  intros row h hev.
  pose proof (evalsTo_det _ _ _ _ hev (stack_of_row_l1 row)) as ->.
  exact (valid_stack_of_row row).
Qed.

(* ================================================================ *)
(* 3. `check_eff` Evaluation Bridge & Compositional Soundness       *)
(* ================================================================ *)

Lemma check_eff_eval {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hh1 : forall go goM, (forall r, EvalsTo go r (goM r)) -> EvalsTo h go (hC1 go goM))
  (hh2 : forall go goM, (forall r, EvalsTo go r (goM r)) -> forall fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
  {fuel T v pf r : Tree}
  (hev : EvalsTo5 KernelTree.t_check_eff h fuel T v pf r) :
  r = check_eff_m h hC1 hM fuel T v pf.
Proof.
  destruct hev as [r4 [[r3 [[r2 [[r1 [h1 h2]] h3]] h4]] h5]].
  rewrite (evalsTo_det _ _ _ _ h1 (check_eff_l1 h hC1 hM hh1 hh2)) in h2.
  rewrite (evalsTo_det _ _ _ _ h2 (check_eff_l2 h hC1 hM hh1 hh2 fuel)) in h3.
  rewrite (evalsTo_det _ _ _ _ h3 (check_eff_l3 h hC1 hM hh1 hh2 fuel T)) in h4.
  rewrite (evalsTo_det _ _ _ _ h4 (check_eff_l4 h hC1 hM hh1 hh2 fuel T v)) in h5.
  exact (evalsTo_det _ _ _ _ h5 (check_eff_l5 h hC1 hM hh1 hh2 fuel T v pf)).
Qed.

Lemma check_eff_run {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hh1 : forall go goM, (forall r, EvalsTo go r (goM r)) -> EvalsTo h go (hC1 go goM))
  (hh2 : forall go goM, (forall r, EvalsTo go r (goM r)) -> forall fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
  (fuel T v pf : Tree) :
  EvalsTo5 KernelTree.t_check_eff h fuel T v pf (check_eff_m h hC1 hM fuel T v pf).
Proof.
  eexists. split; [eexists; split; [eexists; split; [eexists; split; [
    exact (check_eff_l1 h hC1 hM hh1 hh2) |
    exact (check_eff_l2 h hC1 hM hh1 hh2 fuel)] |
    exact (check_eff_l3 h hC1 hM hh1 hh2 fuel T)] |
    exact (check_eff_l4 h hC1 hM hh1 hh2 fuel T v)] |
    exact (check_eff_l5 h hC1 hM hh1 hh2 fuel T v pf)].
Qed.

Theorem check_eff_sound_proved :
  forall h fuel T v pf,
    ValidStack h ->
    EvalsTo5 KernelTree.t_check_eff h (natToTree fuel) T v pf tTrue ->
    SemInhabits T v.
Proof.
  intros h fuel T v pf hv hev.
  destruct (validStack_lifted_sound hv) as [hC1 [hM [hh1 [hh2 hsound]]]].
  exact (check_eff_m_sound hsound (eq_sym (check_eff_eval hh1 hh2 hev))).
Qed.

(* ================================================================ *)
(* 4. Consistency, Stratification, Well-Foundedness & Anti-Cheat    *)
(* ================================================================ *)

Lemma tEmpty_tySem : TySem 0 tEmpty (fun v => EvalsTo tEmpty v tTrue).
Proof.
  apply TyPred. repeat split; intros p e; discriminate e.
Qed.

Lemma tUnit_tySem : TySem 0 tUnit (fun v => EvalsTo tUnit v tTrue).
Proof.
  apply TyPred. repeat split; intros p e; discriminate e.
Qed.

Theorem no_empty_proved :
  forall h fuel v pf,
    ValidStack h ->
    ~ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel) tEmpty v pf tTrue.
Proof.
  intros h fuel v pf hv hev.
  pose proof (check_eff_sound_proved h fuel tEmpty v pf hv hev 0 _ tEmpty_tySem) as h1.
  exact (K_eval_false_absurd h1).
Qed.

Theorem no_unit_to_empty_proved :
  forall h fuel f pf,
    ValidStack h ->
    ~ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel) (tFn tUnit tEmpty) f pf tTrue.
Proof.
  intros h fuel f pf hv hev.
  assert (hTy : TySem 0 (tFn tUnit tEmpty)
      (fun g => forall a, EvalsTo tUnit a tTrue -> exists y, EvalsTo g a y /\ EvalsTo tEmpty y tTrue)).
  { refine (TyPi _ _ tUnit (TFork TLeaf tEmpty) _ (fun _ y => EvalsTo tEmpty y tTrue)
      tUnit_tySem (fun a _ => ex_intro _ tEmpty (evals_K tEmpty a)) _).
    intros a B _ he. rewrite (evalsTo_det _ _ _ _ he (evals_K tEmpty a)). exact tEmpty_tySem. }
  pose proof (check_eff_sound_proved h fuel (tFn tUnit tEmpty) f pf hv hev 0 _ hTy) as hf.
  destruct (hf TLeaf (is_leaf_l1 TLeaf)) as [y [_ hy]].
  exact (K_eval_false_absurd hy).
Qed.

Theorem no_false_eq_proved :
  forall h fuel v pf,
    ValidStack h ->
    ~ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel)
        (tEq (natToTree 0) (natToTree 1)) v pf tTrue.
Proof.
  intros h fuel v pf hv hev.
  destruct (check_eff_sound_proved h fuel (tEq (natToTree 0) (natToTree 1)) v pf hv hev 0 _
    (TyEq _ _ (natToTree 0) (natToTree 1))) as [_ heq].
  discriminate heq.
Qed.

Theorem no_type_in_type_proved :
  forall h fuel k pf,
    ValidStack h ->
    ~ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel) (tUniv k) (tUniv k) pf tTrue.
Proof.
  intros h fuel k pf hv hev.
  pose proof (TyUniv (IsTyUpto (S k)) (S k) k (nat_lt_succ_self k)) as hTy.
  pose proof (check_eff_sound_proved h fuel (tUniv k) (tUniv k) pf hv hev (S k) _ hTy) as h1.
  destruct (proj1 (isTyUpto_lt (S k) k (tUniv k) (nat_lt_succ_self k)) h1) as [P hP].
  exact (nat_lt_irrefl k (tySem_univ_lt k k P hP)).
Qed.

Theorem no_inf_w_proved :
  forall h fuel v pf,
    ValidStack h ->
    ~ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel)
        (tW tUnit (TFork TLeaf tUnit)) v pf tTrue.
Proof.
  intros h fuel v pf hv hev.
  assert (hTy : TySem 0 (tW tUnit (TFork TLeaf tUnit))
      (WSem (fun x => EvalsTo tUnit x tTrue) (fun _ y => EvalsTo tUnit y tTrue))).
  { refine (TyW _ _ tUnit (TFork TLeaf tUnit) _ (fun _ y => EvalsTo tUnit y tTrue)
      tUnit_tySem (fun a _ => ex_intro _ tUnit (evals_K tUnit a)) _).
    intros a B _ he. rewrite (evalsTo_det _ _ _ _ he (evals_K tUnit a)). exact tUnit_tySem. }
  pose proof (check_eff_sound_proved h fuel (tW tUnit (TFork TLeaf tUnit)) v pf hv hev 0 _ hTy) as hw.
  clear hev hv.
  induction hw as [a f _ htot _ ih].
  destruct (htot TLeaf (is_leaf_l1 TLeaf)) as [y hy].
  exact (ih TLeaf y (is_leaf_l1 TLeaf) hy).
Qed.

Theorem no_eff_pure_proved :
  forall h fuel T v x,
    ValidStack h ->
    ~ EvalsTo5 KernelTree.t_check_eff h (natToTree fuel) T v (tEffPure x) tTrue.
Proof.
  intros h fuel T v x hv hev.
  destruct (validStack_lifted_sound hv) as [hC1 [hM [hh1 [hh2 _]]]].
  pose proof (eq_sym (check_eff_eval hh1 hh2 hev)) as hm.
  destruct fuel as [| n]; discriminate hm.
Qed.

(* ================================================================ *)
(* 5. Stack Monotonicity (`H_PURE <= H_BASE <= H_IND <= H_FULL`)    *)
(* ================================================================ *)

Theorem stack_monotone_proved :
  (forall fuel T v pf,
    EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_PURE (natToTree fuel) T v pf tTrue ->
    EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_BASE (natToTree fuel) T v pf tTrue) /\
  (forall fuel T v pf,
    EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_BASE (natToTree fuel) T v pf tTrue ->
    EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_IND (natToTree fuel) T v pf tTrue) /\
  (forall fuel T v pf,
    EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_IND (natToTree fuel) T v pf tTrue ->
    EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel) T v pf tTrue).
Proof.
  repeat split.
  - intros fuel T v pf h.
    pose proof (eq_sym (check_eff_eval H_PURE_l1 H_PURE_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_PURE t_H_BASE H_PURE_c1 H_BASE_c1 H_PURE_m H_BASE_m
      H_PURE_le_H_BASE (natToTree fuel) _ hm) as hm2.
    unfold tTrue. rewrite <- hm2.
    exact (check_eff_run H_BASE_l1 H_BASE_l2 (natToTree fuel) T v pf).
  - intros fuel T v pf h.
    pose proof (eq_sym (check_eff_eval H_BASE_l1 H_BASE_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_BASE t_H_IND H_BASE_c1 H_IND_c1 H_BASE_m H_IND_m
      H_BASE_le_H_IND (natToTree fuel) _ hm) as hm2.
    unfold tTrue. rewrite <- hm2.
    exact (check_eff_run H_IND_l1 H_IND_l2 (natToTree fuel) T v pf).
  - intros fuel T v pf h.
    pose proof (eq_sym (check_eff_eval H_IND_l1 H_IND_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_IND t_H_FULL H_IND_c1 H_FULL_c1 H_IND_m H_FULL_m
      H_IND_le_H_FULL (natToTree fuel) _ hm) as hm2.
    unfold tTrue. rewrite <- hm2.
    exact (check_eff_run H_FULL_l1 H_FULL_l2 (natToTree fuel) T v pf).
Qed.

(* ================================================================ *)
(* 6. Module Entrypoint (`t_B = t_check_module_eff`)                *)
(* ================================================================ *)

Lemma check_module_eff_eval {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hh1 : forall go goM, (forall r, EvalsTo go r (goM r)) -> EvalsTo h go (hC1 go goM))
  (hh2 : forall go goM, (forall r, EvalsTo go r (goM r)) -> forall fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
  {fuel entries proofs r : Tree}
  (hev : EvalsTo4 KernelTree.t_check_module_eff h fuel entries proofs r) :
  r = check_module_eff_m h hC1 hM fuel entries proofs.
Proof.
  destruct hev as [r3 [[r2 [[r1 [h1 h2]] h3]] h4]].
  rewrite (evalsTo_det _ _ _ _ h1 (check_module_eff_l1 h hC1 hM hh1 hh2)) in h2.
  rewrite (evalsTo_det _ _ _ _ h2 (check_module_eff_l2 h hC1 hM hh1 hh2 fuel)) in h3.
  rewrite (evalsTo_det _ _ _ _ h3 (check_module_eff_l3 h hC1 hM hh1 hh2 fuel entries)) in h4.
  exact (evalsTo_det _ _ _ _ h4 (check_module_eff_l4 h hC1 hM hh1 hh2 fuel entries proofs)).
Qed.

Lemma check_module_go_m_sound {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree} (hsound : SoundHandler hM) (fuel : Tree) :
  forall entries env proofs,
    EnvSat nil (flen fuel) env ->
    check_module_go_m h hC1 hM fuel entries env proofs = TLeaf ->
    AllInhabit entries.
Proof.
  intro entries.
  induction entries as [| s | xl _ xr ihr]; intros env proofs hE hr.
  - exact AllInhabitNil.
  - discriminate hr.
  - sel_hyp hr hpf hr0; [| discriminate hr0].
    destruct (is_fork_inv hpf) as [pf [pf_rest ->]]. cbn_p_in hr0.
    sel_hyp hr0 h1 hr1; [| discriminate hr1].
    destruct (is_fork_inv h1) as [nm [tv ->]]. cbn_p_in hr1.
    sel_hyp hr1 h2 hrest; [| discriminate hrest].
    destruct (is_fork_inv h2) as [T [v ->]]. cbn_p_in hrest.
    sel_hyp hrest hc htail; [| discriminate htail].
    destruct (eff_engine_sound h hC1 hM hsound fuel nil env
        (TFork (TFork TLeaf (TStem T)) (TFork TLeaf (TStem v))) pf hc
        (MDone T) (MDone v) hE
        (sim_den (DMDone _ (DConc _ T))) (sim_den (DMDone _ (DConc _ v))))
      as [T' [v' [hT' [hv' hlo]]]].
    pose proof (mAdvance_det _ _ _ hT' (reaches_done T)) as ->.
    pose proof (mAdvance_det _ _ _ hv' (reaches_done v)) as ->.
    assert (hsem : SemInhabits T v) by (intros lvl P hP; exact (proj1 (bridge (S (flen fuel)) lvl T P hP v) hlo)).
    pose proof (Ty_assume_verified_sound (fl := fuel) hE (BLo_BUp (S (flen fuel)) T v hlo)) as hE'.
    exact (AllInhabitCons nm T v xr hsem (ihr _ _ hE' htail)).
Qed.

Theorem check_module_eff_sound_proved :
  forall h fuel entries proofs,
    ValidStack h ->
    EvalsTo4 KernelTree.t_B h (natToTree fuel) entries proofs tTrue ->
    AllInhabit entries.
Proof.
  intros h fuel entries proofs hv hev.
  destruct (validStack_lifted_sound hv) as [hC1 [hM [hh1 [hh2 hsound]]]].
  exact (check_module_go_m_sound hsound (natToTree fuel) entries t_empty_env proofs ESEmpty
    (eq_sym (check_module_eff_eval hh1 hh2 hev))).
Qed.

(* ================================================================ *)
(* 7. Complete `B_SPEC` Module + Axiom Audit                        *)
(* ================================================================ *)

Module BProofs : B_SPEC.
  Definition b_as_identity           := b_as_identity_proved.
  Definition valid_stacks            := valid_stacks_proved.
  Definition check_eff_sound         := check_eff_sound_proved.
  Definition no_empty                := no_empty_proved.
  Definition no_unit_to_empty        := no_unit_to_empty_proved.
  Definition no_false_eq             := no_false_eq_proved.
  Definition no_type_in_type         := no_type_in_type_proved.
  Definition no_inf_w                := no_inf_w_proved.
  Definition no_eff_pure             := no_eff_pure_proved.
  Definition stack_monotone          := stack_monotone_proved.
  Definition check_module_eff_sound  := check_module_eff_sound_proved.
End BProofs.

Print Assumptions BProofs.b_as_identity.
Print Assumptions BProofs.valid_stacks.
Print Assumptions BProofs.check_eff_sound.
Print Assumptions BProofs.no_empty.
Print Assumptions BProofs.no_unit_to_empty.
Print Assumptions BProofs.no_false_eq.
Print Assumptions BProofs.no_type_in_type.
Print Assumptions BProofs.no_inf_w.
Print Assumptions BProofs.no_eff_pure.
Print Assumptions BProofs.stack_monotone.
Print Assumptions BProofs.check_module_eff_sound.
