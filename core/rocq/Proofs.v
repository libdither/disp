(*
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Proofs of `B_SPEC` (Rocq 9)
  ====================================================================================
  Every statement of `Spec.v`, proved with zero `Admitted` and zero axioms
  (`Closed under the global context` for all 18 results).
*)

From Corelib Require Import Init.Prelude Setoids.Setoid.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Store Model Sound.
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
(* 2. Valid Handler Stacks  *)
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
    sel_goal_; [exact (VSPi _ _ ih (h_pi_l1 _ hC1 hM hh1 hh2)) |].
    sel_goal_; [exact (VSUniv _ _ ih (h_univ_l1 _ hC1 hM hh1 hh2)) |].
    sel_goal_; [exact (VSInd _ _ ih (h_ind_l1 _ hC1 hM hh1 hh2)) |].
    sel_goal_; [exact (VSW _ _ ih (h_w_l1 _ hC1 hM hh1 hh2)) |].
    sel_goal_; [exact (VSWData _ _ ih (h_w_data_l1 _ hC1 hM hh1 hh2)) |].
    sel_goal_; [exact (VSTreeRec _ _ ih (h_tree_rec_l1 _ hC1 hM hh1 hh2)) |].
    sel_goal_; [exact (VSWRec _ _ ih (h_w_rec_l1 _ hC1 hM hh1 hh2)) |exact ih].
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

Lemma valid_H_ELIM : ValidStack KernelTree.t_H_ELIM.
Proof. exact (valid_stack_of_row KernelTree.t_ROW_ELIM). Qed.

Lemma valid_H_FULL : ValidStack KernelTree.t_H_FULL.
Proof. exact (valid_stack_of_row KernelTree.t_ROW_FULL). Qed.

Theorem valid_stacks_proved :
  ValidStack KernelTree.t_H_PURE /\
  ValidStack KernelTree.t_H_BASE /\
  ValidStack KernelTree.t_H_IND /\
  ValidStack KernelTree.t_H_DATA /\
    ValidStack KernelTree.t_H_ELIM /\
  ValidStack KernelTree.t_H_FULL /\
  ValidStack KernelTree.t_H_HYBRID /\
  (forall row h, EvalsTo KernelTree.t_stack_of_row row h -> ValidStack h).
Proof.
  repeat split; [exact valid_H_PURE | exact valid_H_BASE | exact valid_H_IND | exact (valid_stack_of_row t_ROW_DATA) | exact valid_H_ELIM | exact valid_H_FULL | exact (valid_stack_of_row t_ROW_HYBRID) |].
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
  {T v pf r : Tree}
  (hev : EvalsTo4 KernelTree.t_check_eff h T v pf r) :
  r = check_eff_m h hC1 hM T v pf.
Proof.
  destruct hev as [r3 [[r2 [[r1 [h1 h2]] h3]] h4]].
  rewrite (evalsTo_det _ _ _ _ h1 (check_eff_l1 h hC1 hM hh1 hh2)) in h2.
  rewrite (evalsTo_det _ _ _ _ h2 (check_eff_l2 h hC1 hM hh1 hh2 T)) in h3.
  rewrite (evalsTo_det _ _ _ _ h3 (check_eff_l3 h hC1 hM hh1 hh2 T v)) in h4.
  exact (evalsTo_det _ _ _ _ h4 (check_eff_l4 h hC1 hM hh1 hh2 T v pf)).
Qed.

Lemma check_eff_run {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hh1 : forall go goM, (forall r, EvalsTo go r (goM r)) -> EvalsTo h go (hC1 go goM))
  (hh2 : forall go goM, (forall r, EvalsTo go r (goM r)) -> forall fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
  (T v pf : Tree) :
  EvalsTo4 KernelTree.t_check_eff h T v pf (check_eff_m h hC1 hM T v pf).
Proof.
  eexists. split; [eexists; split; [eexists; split; [
    exact (check_eff_l1 h hC1 hM hh1 hh2) |
    exact (check_eff_l2 h hC1 hM hh1 hh2 T)] |
    exact (check_eff_l3 h hC1 hM hh1 hh2 T v)] |
    exact (check_eff_l4 h hC1 hM hh1 hh2 T v pf)].
Qed.

Theorem check_eff_sound_proved :
  forall h T v pf,
    ValidStack h ->
    EvalsTo4 KernelTree.t_check_eff h T v pf tTrue ->
    SemInhabits T v.
Proof.
  intros h T v pf hv hev.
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
  forall h v pf,
    ValidStack h ->
    ~ EvalsTo4 KernelTree.t_check_eff h tEmpty v pf tTrue.
Proof.
  intros h v pf hv hev.
  pose proof (check_eff_sound_proved h tEmpty v pf hv hev 0 _ tEmpty_tySem) as h1.
  exact (K_eval_false_absurd h1).
Qed.

Theorem no_unit_to_empty_proved :
  forall h f pf,
    ValidStack h ->
    ~ EvalsTo4 KernelTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue.
Proof.
  intros h f pf hv hev.
  assert (hTy : TySem 0 (tFn tUnit tEmpty)
      (fun g => forall a, EvalsTo tUnit a tTrue -> exists y, EvalsTo g a y /\ EvalsTo tEmpty y tTrue)).
  { refine (TyPi _ _ tUnit (TFork TLeaf tEmpty) _ (fun _ y => EvalsTo tEmpty y tTrue)
      tUnit_tySem (fun a _ => ex_intro _ tEmpty (evals_K tEmpty a)) _).
    intros a B _ he. rewrite (evalsTo_det _ _ _ _ he (evals_K tEmpty a)). exact tEmpty_tySem. }
  pose proof (check_eff_sound_proved h (tFn tUnit tEmpty) f pf hv hev 0 _ hTy) as hf.
  destruct (hf TLeaf (is_leaf_l1 TLeaf)) as [y [_ hy]].
  exact (K_eval_false_absurd hy).
Qed.

Theorem no_false_eq_proved :
  forall h v pf,
    ValidStack h ->
    ~ EvalsTo4 KernelTree.t_check_eff h
        (tEq (natToTree 0) (natToTree 1)) v pf tTrue.
Proof.
  intros h v pf hv hev.
  destruct (check_eff_sound_proved h (tEq (natToTree 0) (natToTree 1)) v pf hv hev 0 _
    (TyEq _ _ (natToTree 0) (natToTree 1))) as [_ heq].
  discriminate heq.
Qed.

Theorem no_type_in_type_proved :
  forall h k pf,
    ValidStack h ->
    ~ EvalsTo4 KernelTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue.
Proof.
  intros h k pf hv hev.
  pose proof (TyUniv (IsTyUpto (S k)) (S k) k (nat_lt_succ_self k)) as hTy.
  pose proof (check_eff_sound_proved h (tUniv k) (tUniv k) pf hv hev (S k) _ hTy) as h1.
  destruct (proj1 (isTyUpto_lt (S k) k (tUniv k) (nat_lt_succ_self k)) h1) as [P hP].
  exact (nat_lt_irrefl k (tySem_univ_lt k k P hP)).
Qed.

Theorem no_inf_w_proved :
  forall h v pf,
    ValidStack h ->
    ~ EvalsTo4 KernelTree.t_check_eff h
        (tW tUnit (TFork TLeaf tUnit)) v pf tTrue.
Proof.
  intros h v pf hv hev.
  assert (hTy : TySem 0 (tW tUnit (TFork TLeaf tUnit))
      (WSem (fun x => EvalsTo tUnit x tTrue) (fun _ y => EvalsTo tUnit y tTrue))).
  { refine (TyW _ _ tUnit (TFork TLeaf tUnit) _ (fun _ y => EvalsTo tUnit y tTrue)
      tUnit_tySem (fun a _ => ex_intro _ tUnit (evals_K tUnit a)) _).
    intros a B _ he. rewrite (evalsTo_det _ _ _ _ he (evals_K tUnit a)). exact tUnit_tySem. }
  pose proof (check_eff_sound_proved h (tW tUnit (TFork TLeaf tUnit)) v pf hv hev 0 _ hTy) as hw.
  clear hev hv.
  induction hw as [a f _ htot _ ih].
  destruct (htot TLeaf (is_leaf_l1 TLeaf)) as [y hy].
  exact (ih TLeaf y (is_leaf_l1 TLeaf) hy).
Qed.

Theorem no_eff_pure_proved :
  forall h T v x,
    ValidStack h ->
    ~ EvalsTo4 KernelTree.t_check_eff h T v (tEffPure x) tTrue.
Proof.
  intros h T v x hv hev.
  destruct (validStack_lifted_sound hv) as [hC1 [hM [hh1 [hh2 _]]]].
  pose proof (eq_sym (check_eff_eval hh1 hh2 hev)) as hm.
  unfold check_eff_m, tEffPure in hm.
  cbn [eff_engine_m pair_fst_m pair_snd_m triT] in hm. rewrite tree_eq_refl in hm. discriminate hm.
Qed.

(* ================================================================ *)
(* 5. Stack monotonicity for induction and eliminators              *)
(* ================================================================ *)

Lemma stack_le {h k : Tree} {c d : Tree -> (Tree -> Tree) -> Tree}
  {m n : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (h1 : forall g f, (forall r, EvalsTo g r (f r)) -> EvalsTo h g (c g f))
  (h2 : forall g f, (forall r, EvalsTo g r (f r)) -> forall fr, EvalsTo (c g f) fr (m g f fr))
  (k1 : forall g f, (forall r, EvalsTo g r (f r)) -> EvalsTo k g (d g f))
  (k2 : forall g f, (forall r, EvalsTo g r (f r)) -> forall fr, EvalsTo (d g f) fr (n g f fr))
  (step : forall a b f g, GoLe f g -> forall fr, m a f fr = TLeaf -> n b g fr = TLeaf) : StackLe h k.
Proof.
  intros T v pf ok.
  pose proof (eq_sym (check_eff_eval h1 h2 ok)) as hm.
  pose proof (eff_engine_mono h k c d m n step pf _ hm) as hn.
  unfold tTrue. rewrite <- hn.
  exact (check_eff_run k1 k2 T v pf).
Qed.

Theorem stack_monotone_proved :
    StackLe KernelTree.t_H_PURE KernelTree.t_H_BASE /\
    StackLe KernelTree.t_H_BASE KernelTree.t_H_IND /\
    StackLe KernelTree.t_H_IND KernelTree.t_H_FULL /\
    StackLe KernelTree.t_H_BASE KernelTree.t_H_DATA /\
    StackLe KernelTree.t_H_DATA KernelTree.t_H_ELIM /\
    StackLe KernelTree.t_H_DATA KernelTree.t_H_FULL /\
    StackLe KernelTree.t_H_FULL KernelTree.t_H_HYBRID /\
    StackLe KernelTree.t_H_ELIM KernelTree.t_H_HYBRID.
Proof.
  repeat split.
  - exact (stack_le H_PURE_l1 H_PURE_l2 H_BASE_l1 H_BASE_l2 H_PURE_le_H_BASE).
  - exact (stack_le H_BASE_l1 H_BASE_l2 H_IND_l1 H_IND_l2 H_BASE_le_H_IND).
  - exact (stack_le H_IND_l1 H_IND_l2 H_FULL_l1 H_FULL_l2 H_IND_le_H_FULL).
  - exact (stack_le H_BASE_l1 H_BASE_l2 H_DATA_l1 H_DATA_l2 H_BASE_le_H_DATA).
  - exact (stack_le H_DATA_l1 H_DATA_l2 H_ELIM_l1 H_ELIM_l2 H_DATA_le_H_ELIM).
  - exact (stack_le H_DATA_l1 H_DATA_l2 H_FULL_l1 H_FULL_l2 H_DATA_le_H_FULL).
  - exact (stack_le H_FULL_l1 H_FULL_l2 H_HYBRID_l1 H_HYBRID_l2 H_FULL_le_H_HYBRID).
  - exact (stack_le H_ELIM_l1 H_ELIM_l2 H_HYBRID_l1 H_HYBRID_l2 H_ELIM_le_H_HYBRID).
Qed.

(* ================================================================ *)
(* 6. Module Entrypoint (`t_B = t_check_module_eff`)                *)
(* ================================================================ *)

Lemma check_module_eff_eval {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hh1 : forall go goM, (forall r, EvalsTo go r (goM r)) -> EvalsTo h go (hC1 go goM))
  (hh2 : forall go goM, (forall r, EvalsTo go r (goM r)) -> forall fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
  {entries proofs r : Tree}
  (hev : EvalsTo3 KernelTree.t_check_module_eff h entries proofs r) :
  r = check_module_eff_m h hC1 hM entries proofs.
Proof.
  destruct hev as [r2 [[r1 [h1 h2]] h3]].
  rewrite (evalsTo_det _ _ _ _ h1 (check_module_eff_l1 h hC1 hM hh1 hh2)) in h2.
  rewrite (evalsTo_det _ _ _ _ h2 (check_module_eff_l2 h hC1 hM hh1 hh2 entries)) in h3.
  exact (evalsTo_det _ _ _ _ h3 (check_module_eff_l3 h hC1 hM hh1 hh2 entries proofs)).
Qed.

Inductive EntriesOk (N : nat) : Tree -> Prop :=
  | EONil : EntriesOk N TLeaf
  | EOCons (nm T v rest : Tree) : BLo (S N) T v -> EntriesOk N rest ->
      EntriesOk N (TFork (TFork nm (TFork T v)) rest).

Lemma entries_sem {N es} (ok : EntriesOk N es) : AllInhabit es.
Proof.
  induction ok; [exact AllInhabitNil |].
  refine (AllInhabitCons nm T v rest _ IHok).
  intros lvl P hP. exact (proj1 (bridge (S N) lvl T P hP v) H).
Qed.

Lemma check_module_go_m_sound {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree} (hsound : SoundHandler hM) (N : nat) :
  forall entries env proofs, proofSize proofs <= N ->
    EnvSat nil N env ->
    check_module_go_m h hC1 hM entries env proofs = TLeaf ->
    EntriesOk N entries.
Proof.
  intro entries.
  induction entries as [| s | xl _ xr ihr]; intros env proofs bound hE hr.
  - exact (EONil N).
  - discriminate hr.
  - sel_hyp hr hpf hr0; [| discriminate hr0].
    destruct (is_fork_inv hpf) as [pf [pf_rest ->]]. cbn_p_in hr0.
    sel_hyp hr0 h1 hr1; [| discriminate hr1].
    destruct (is_fork_inv h1) as [nm [tv ->]]. cbn_p_in hr1.
    sel_hyp hr1 h2 hrest; [| discriminate hrest].
    destruct (is_fork_inv h2) as [T [v ->]]. cbn_p_in hrest.
    sel_hyp hrest hc htail; [| discriminate htail].
    destruct (eff_engine_sound h hC1 hM hsound pf N (size_l bound) nil env
        (TFork (TFork TLeaf (TStem T)) (TFork TLeaf (TStem v))) pf hc
        (MDone T) (MDone v) hE
        (sim_den (DMDone _ (DConc _ T))) (sim_den (DMDone _ (DConc _ v))))
      as [T' [v' [hT' [hv' hlo]]]].
    pose proof (mAdvance_det _ _ _ hT' (reaches_done T)) as ->.
    pose proof (mAdvance_det _ _ _ hv' (reaches_done v)) as ->.
    pose proof (Ty_assume_verified_sound hE (BLo_BUp (S N) T v hlo)) as hE'.
    exact (EOCons N nm T v xr hlo (ihr _ _ (size_r bound) hE' htail)).
Qed.

Theorem check_module_eff_sound_proved :
  forall h entries proofs,
    ValidStack h ->
    EvalsTo3 KernelTree.t_B h entries proofs tTrue ->
    AllInhabit entries.
Proof.
  intros h entries proofs hv hev.
  destruct (validStack_lifted_sound hv) as [hC1 [hM [hh1 [hh2 hsound]]]].
  exact (entries_sem (check_module_go_m_sound hsound (proofSize proofs) entries t_empty_env proofs (le_n _) ESEmpty
    (eq_sym (check_module_eff_eval hh1 hh2 hev)))).
Qed.

(* ================================================================ *)
(* 7. Complete `B_SPEC` Module + Axiom Audit                        *)
(* ================================================================ *)

Lemma module_handler_sound row : SoundHandler (module_handler_m row).
Proof.
  assert (full : SoundHandler H_FULL_m).
  { exact (dispatch_h_sound (proj := proj_pure_m) Ops_pure_step_sound
      (dispatch_h_sound (proj := proj_pi_m) Ops_pi_step_sound
        (dispatch_h_sound (proj := proj_univ_m) Ops_univ_step_sound
          (dispatch_h_sound (proj := proj_ind_m) Ops_ind_step_sound
            (dispatch_h_sound (proj := proj_w_m) (Ops_w_step_sound tTrue) h_fail_sound))))). }
  intros m n go goM rho env goal op k lt ok h.
  sel_hyp_ h rest; [exact (full m n go goM rho env goal op k lt ok rest) |].
  sel_hyp_ rest hw.
  - sel_hyp_ hw step; [| discriminate step].
    cbn [pair_fst_m pair_snd_m triT] in step.
    exact (Ops_w_step_sound _ m n go goM rho env goal _ k lt ok step).
  - sel_hyp_ hw tr.
    { sel_hyp_ tr step; [| discriminate step]. cbn_p_in step.
      exact (Ops_tree_rec_step_sound m n go goM rho env goal _ k lt ok step). }
    sel_hyp_ tr wr.
    { sel_hyp_ wr step; [| discriminate step]. cbn_p_in step.
      exact (Ops_w_rec_step_sound m n go goM rho env goal _ k lt ok step). }
    sel_hyp_ wr hf; [discriminate hf | exact (full m n go goM rho env goal op k lt ok hf)].
Qed.

Lemma entry_at_ok {N es} (ok : EntriesOk N es) :
  forall i, is_stem_m (entry_at_m es i) = TLeaf ->
    BLo (S N) (pair_fst_m (pair_fst_m (entry_at_m es i))) (pair_snd_m (pair_fst_m (entry_at_m es i))).
Proof.
  induction ok; intros i h; [discriminate h |].
  destruct i as [ | x | [ | x | x y] r]; try discriminate h; [exact H | exact (IHok r h)].
Qed.

Lemma import_entries_ok {N es} (ok : EntriesOk N es) :
  forall ids env, EnvSat nil N env -> is_stem_m (import_entries_m ids es env) = TLeaf ->
    EnvSat nil N (pair_fst_m (import_entries_m ids es env)).
Proof.
  induction ids as [| x _ | i _ ids ih]; intros env he h; [exact he | discriminate h |].
  cbn [import_entries_m] in *.
  destruct (is_stem_m (entry_at_m es i)) eqn:hi; try discriminate h.
  exact (ih _ (Ty_assume_verified_sound he (BLo_BUp _ _ _ (entry_at_ok ok i hi))) h).
Qed.

Definition ImportsOk (N : nat) (node flag : Tree) : Prop :=
  forall row env, EnvSat nil N env ->
    is_stem_m (mod_walk_m (TFork flag (TFork row env)) node) = TLeaf ->
    EnvSat nil N (pair_fst_m (mod_walk_m (TFork flag (TFork row env)) node)).

Lemma mod_walk_ok (node : Tree) (N : nat) (bound : proofSize node <= N) :
    (mod_walk_m TLeaf node = TLeaf -> EntriesOk N (pair_fst_m (pair_snd_m (pair_snd_m node)))) /\
    (forall row, mod_walk_m (TStem row) node = TLeaf -> EntriesOk N (pair_fst_m (pair_snd_m node))) /\
    ImportsOk N node TLeaf /\ ImportsOk N node (TStem TLeaf).
Proof.
  induction node as [| x _ | l il r ir].
  - repeat apply conj; unfold ImportsOk; intros; try discriminate; assumption.
  - repeat apply conj; unfold ImportsOk; intros; discriminate.
  - destruct (il (size_l bound)) as [dep [_ [imports edge]]].
    destruct (ir (size_r bound)) as [_ [body [tail _]]].
    repeat apply conj.
    + intro h. cbn [mod_walk_m is_leaf_m triT selT] in h. sel_hyp_ h hh; [exact (body l hh) | discriminate hh].
    + intros row h. cbn [mod_walk_m is_leaf_m is_stem_m pair_fst_m triT selT] in h.
      sel_hyp h hr h1; [| discriminate h1].
      destruct (is_fork_inv hr) as [es [pfs ->]].
      sel_hyp h1 hi hc; [| discriminate hc].
      exact (check_module_go_m_sound (module_handler_sound row) N es _ pfs (size_r (size_r bound))
        (imports row t_empty_env ESEmpty hi) hc).
    + intros row env he h.
      cbn [mod_walk_m is_leaf_m is_stem_m pair_fst_m pair_snd_m triT selT] in h |- *.
      destruct (is_stem_m (mod_walk_m (TFork (TStem TLeaf) (TFork row env)) l)) eqn:hi; try discriminate h.
      exact (tail row _ (edge row env he hi) h).
    + intros row env he h.
      cbn [mod_walk_m is_leaf_m is_stem_m pair_fst_m pair_snd_m triT selT] in h |- *.
      destruct (row_subset_m (pair_fst_m l) row) eqn:hs; try discriminate h.
      destruct (mod_walk_m TLeaf l) eqn:hc; try discriminate h.
      exact (import_entries_ok (dep eq_refl) r env he h).
Qed.

Theorem check_mod_sound_proved row imports entries proofs
  (h : EvalsTo t_check_mod (TFork row (TFork imports (TFork entries proofs))) tTrue) : AllInhabit entries.
Proof.
  pose (m := TFork row (TFork imports (TFork entries proofs))).
  exact (entries_sem (proj1 (mod_walk_ok m (proofSize m) (le_n _)) (evalsTo_det _ _ _ _ (check_mod_l1 m) h))).
Qed.

(* A policy on capabilities must respect the single implication W -> WData. *)
Definition RowPolicy (P : Tree -> Prop) (row : Tree) :=
  forall cap, row_has_m row cap = TLeaf -> P cap.

Definition ElimRow := RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = TLeaf).

Lemma absent {row cap} (fits : ElimRow row)
  (miss : row_has_m t_ROW_ELIM cap = tFalse) : row_has_m row cap = tFalse.
Proof.
  assert (h : row_has_m row cap <> TLeaf).
  { intro hit. rewrite (fits cap hit) in miss. discriminate. }
  clear fits. induction row as [| x _ | hd _ tl ih]; try reflexivity.
  cbn [row_has_m] in h |- *. destruct (tree_eq_m hd cap); [contradiction | apply ih | apply ih]; exact h.
Qed.

(* Ind.Check/App/Lex use tags 10–12. W.Unpack/App use 14 and 15. *)
Definition ElimRejects (g : Tree) (go : Tree -> Tree) (ctx goal k : Tree) (tag : nat) (args : Tree) :=
  let frame := TFork ctx (TFork goal (TFork (TFork (natToTree tag) args) k)) in
  (forall x, EvalsTo g x (go x)) ->
    EvalsTo2 t_H_ELIM g frame tFalse /\
    forall row, ElimRow row -> EvalsTo3 t_module_handler row g frame tFalse.

Lemma refuse {g go ctx goal k tag args}
  (no : let op := TFork (natToTree tag) args in
        let f := TFork ctx (TFork goal (TFork op k)) in
        H_ELIM_m g go f = tFalse /\ module_handler_m t_ROW_ELIM g go f = tFalse /\
        proj_pi_m op = TLeaf /\ proj_univ_m op = TLeaf /\
        proj_tree_rec_m op = TLeaf /\ proj_w_rec_m op = TLeaf) :
  ElimRejects g go ctx goal k tag args.
Proof.
  intro hg. destruct no as [fixed [base [pi [univ [tr wr]]]]]. split.
  - eexists. split; [exact (H_ELIM_l1 g go hg) | rewrite <- fixed; apply H_ELIM_l2; exact hg].
  - intros row fits. eexists. split.
    + eexists. split; [exact (module_handler_l1 _) | exact (module_handler_l2 _ g go hg)].
    + (* Cap.W and Cap.Ind have tags 3 and 2. Only the W data gate can vary here. *)
      pose proof (absent (cap := TFork (natToTree 3) TLeaf) fits eq_refl) as off.
      pose proof (absent (cap := TFork (natToTree 2) TLeaf) fits eq_refl) as ind.
      assert (nf : tree_eq_m row t_ROW_FULL <> TLeaf).
      { intro e. rewrite (tree_eq_inv _ _ e) in off. discriminate. }
      enough (reject : module_handler_m row g go (TFork ctx (TFork goal
        (TFork (TFork (natToTree tag) args) k))) = tFalse)
        by (rewrite <- reject; apply module_handler_l3; exact hg).
      unfold module_handler_m in base |- *.
      cbn [natToTree] in off, ind. rewrite (selT_neg nf), off, ind.
      cbn [pair_fst_m pair_snd_m triT] in base |- *. rewrite pi, univ, tr, wr in base |- *.
      destruct (is_stem_m (proj_w_m (TFork (natToTree tag) args))); [| exact base | exact base].
      refine (selT_ind (P := fun x => x = tFalse) (fun _ => base) (fun _ => eq_refl)).
Qed.

Theorem elim_rejects_recursion g go ctx goal k args :
  let rejects := fun tag => ElimRejects g go ctx goal k tag args in
  rejects 10 /\ rejects 11 /\ rejects 12 /\ rejects 14 /\ rejects 15.
Proof. repeat apply conj; apply refuse; repeat split; reflexivity. Qed.

Theorem elim_rejects_w_fix g go env next goal k steps lvl tv vv
  (evaluated : eval_goal_m env goal steps = TStem (TFork tv vv))
  (data : is_stem_m (Ty_wait_pair_m env t_W_h tv) <> TLeaf)
  (fixed : is_fix_val_m vv = TLeaf) :
  ElimRejects g go (TFork env next) goal k 13 (TFork steps lvl).
Proof.
  assert (reject : Ops_w_step_m g go tFalse (TFork (TFork env next)
    (TFork goal (TFork (TFork TLeaf (TFork steps lvl)) k))) = tFalse).
  { unfold Ops_w_step_m. cbn [pair_fst_m pair_snd_m triT].
    rewrite evaluated. cbn [pair_fst_m pair_snd_m triT].
    rewrite (selT_neg data), fixed. reflexivity. }
  apply refuse. repeat split; exact reject.
Qed.

(* Each hop selects a declared import, including edges that select no entries. *)
Inductive ImportPath : Tree -> Tree -> Prop :=
| import_here (m : Tree) : ImportPath m m
| import_step {row imports entries proofs dep ids dst}
    (edge : row_has_m imports (TFork dep ids) = TLeaf) (path : ImportPath dep dst) :
    ImportPath (TFork row (TFork imports (TFork entries proofs))) dst.

Lemma import_checked {row imports entries proofs dep ids}
  (ok : mod_walk_m TLeaf (TFork row (TFork imports (TFork entries proofs))) = TLeaf)
  (edge : row_has_m imports (TFork dep ids) = TLeaf) :
  row_subset_m (pair_fst_m dep) row = TLeaf /\ mod_walk_m TLeaf dep = TLeaf.
Proof.
  cbn [mod_walk_m is_leaf_m is_fork_m is_stem_m selT triT pair_fst_m pair_snd_m] in ok.
  destruct (and_inv (proj2 (and_inv ok))) as [hlist _]. clear ok.
  change (is_stem_m (mod_walk_m (TFork TLeaf (TFork row t_empty_env)) imports) = TLeaf) in hlist.
  revert hlist. generalize t_empty_env. revert edge.
  induction imports as [| x _ | hd _ tl ih]; intros edge env hlist; try discriminate.
  cbn [mod_walk_m is_leaf_m is_stem_m selT triT pair_fst_m pair_snd_m] in hlist.
  destruct (is_stem_m (mod_walk_m (TFork (TStem TLeaf) (TFork row env)) hd)) eqn:hi; try discriminate hlist.
  cbn [row_has_m] in edge.
  sel_hyp edge heq rest; [rewrite (tree_eq_inv _ _ heq) in hi | exact (ih rest _ hlist)].
  cbn [mod_walk_m is_leaf_m is_stem_m pair_fst_m pair_snd_m triT selT] in hi.
  destruct (row_subset_m (pair_fst_m dep) row) eqn:sub; try discriminate hi.
  destruct (mod_walk_m TLeaf dep) eqn:checked; try discriminate hi. split; reflexivity.
Qed.

Theorem import_policy {P : Tree -> Prop} {m dst : Tree}
  (weaken : P (TFork (natToTree 3) TLeaf) -> P (TFork (natToTree 4) TLeaf))
  (path : ImportPath m dst)
  (ok : mod_walk_m TLeaf m = TLeaf) (safe : RowPolicy P (pair_fst_m m)) :
  RowPolicy P (pair_fst_m dst).
Proof.
  induction path as [m | row imports entries proofs dep ids dst edge path ih]; [exact safe |].
  destruct (import_checked ok edge) as [sub checked].
  apply (ih checked). intros cap has.
  revert has sub. generalize (pair_fst_m dep). intro child.
  induction child as [| x _ | hd _ tl tail]; intros has sub; try discriminate.
  cbn [row_subset_m] in sub. cbn [row_has_m] in has.
  destruct (and_inv sub) as [head rest].
  sel_hyp has heq more; [rewrite <- (tree_eq_inv _ _ heq) | exact (tail more rest)].
  sel_hyp head h w; [exact (safe hd h) |].
  destruct (and_inv w) as [eq full]. rewrite (tree_eq_inv _ _ eq). exact (weaken (safe _ full)).
Qed.

Theorem elim_import body dst
  (ok : EvalsTo t_check_mod (TFork t_ROW_ELIM body) tTrue)
  (path : ImportPath (TFork t_ROW_ELIM body) dst) : ElimRow (pair_fst_m dst).
Proof.
  exact (import_policy (P := fun c => row_has_m t_ROW_ELIM c = TLeaf)
    (fun _ => eq_refl) path (evalsTo_det _ _ _ _ (check_mod_l1 _) ok) (fun _ h => h)).
Qed.

(* W descent observes the interleaving of child edges (12) and barriers (13). *)
Definition wLog tag :=
  orb (matchesTag (natToTree 13) tag) (matchesTag (natToTree 12) tag).

Lemma w_reader xs f B child parent :
  env_w_desc_m (tagLog wLog xs) f B child parent = env_w_desc_m xs f B child parent.
Proof.
  revert child. induction xs as [| |l _ rest ih]; intro child; try reflexivity.
  cbn [tagLog]. unfold wLog, matchesTag.
  destruct (tree_eq_m (pair_fst_m l) (natToTree 13)) eqn:r;
    destruct (tree_eq_m (pair_fst_m l) (natToTree 12)) eqn:d;
    cbn [orb env_w_desc_m]; rewrite ?r, ?d, !ih; destruct (is_fork_m l); reflexivity.
Qed.

Lemma resolve_log xs v :
  resolve_head_m (tagLog (matchesTag (natToTree 1)) xs) v = resolve_head_m xs v /\
  deep_resolve_m (tagLog (matchesTag (natToTree 1)) xs) v = deep_resolve_m xs v.
Proof.
  revert v. induction xs as [| |l _ rest ih]; intro v; try (split; reflexivity).
  assert (head := fun u => proj1 (ih u)). assert (deep := fun u => proj2 (ih u)).
  change (natToTree 1) with (TFork TLeaf TLeaf). cbn [tagLog]. unfold matchesTag.
  destruct (tree_eq_m (pair_fst_m l) (TFork TLeaf TLeaf)) eqn:h;
    cbn [resolve_head_m deep_resolve_m]; rewrite ?h, ?head, ?deep; split; try reflexivity.
  all: first [destruct (v_is_sym_m v) eqn:e; try reflexivity; destruct rest; cbn [resolve_head_m]; rewrite ?e; reflexivity
             |destruct (is_stem_m v) eqn:e; try reflexivity; destruct rest; cbn [deep_resolve_m]; rewrite ?e; reflexivity].
Qed.

(* Keep the equality context fixed while filtering the memo log. *)
Lemma memo_log xs full f x :
  env_lookup_memo_m (tagLog (matchesTag (natToTree 9)) xs) full f x = env_lookup_memo_m xs full f x.
Proof.
  induction xs as [| |l _ rest ih]; try reflexivity.
  cbn [tagLog]. unfold matchesTag in *.
  destruct (tree_eq_m (pair_fst_m l) (natToTree 9)) eqn:h;
    cbn [env_lookup_memo_m]; rewrite ?h, !ih; destruct (is_fork_m l); reflexivity.
Qed.

Local Lemma match_eq {t k} (h : matchesTag t k = true) : k = t.
Proof.
  unfold matchesTag in h. destruct (tree_eq_m k t) eqn:e; try discriminate.
  exact (tree_eq_inv _ _ e).
Qed.

Theorem store_observations {s t home x y} (h : SameHistory s t home x y)
    (barrier : home (natToTree 13) = home (natToTree 12)) (tag k v f B c p full : Tree) :
    pair_fst_m x = pair_fst_m y /\
    env_lookup_memo_m (read s (home (natToTree 9)) x) full f k =
      env_lookup_memo_m (read t (home (natToTree 9)) y) full f k /\
    env_lookup_tagged_m (read s (home tag) x) tag k = env_lookup_tagged_m (read t (home tag) y) tag k /\
    env_has_pair_m (read s (home tag) x) tag k v = env_has_pair_m (read t (home tag) y) tag k v /\
    resolve_head_m (read s (home (natToTree 1)) x) v = resolve_head_m (read t (home (natToTree 1)) y) v /\
    deep_resolve_m (read s (home (natToTree 1)) x) v = deep_resolve_m (read t (home (natToTree 1)) y) v /\
    env_w_desc_m (read s (home (natToTree 12)) x) f B c p =
      env_w_desc_m (read t (home (natToTree 12)) y) f B c p.
Proof.
  split.
  { induction h; [rewrite !clear | rewrite !flag]; auto. }
  pose proof (history_project h (matchesTag (natToTree 9)) (home (natToTree 9))
    (fun _ e => f_equal home (match_eq e))) as hm.
  split. { rewrite <- (memo_log (read s _ x)), hm, memo_log. reflexivity. }
  pose proof (history_project h (matchesTag tag) (home tag) (fun _ e => f_equal home (match_eq e))) as ht.
  assert (route : forall i, wLog i = true -> home i = home (natToTree 12)).
  { intro i. unfold wLog. destruct (matchesTag (natToTree 13) i) eqn:r; intro e.
    - rewrite (match_eq r). exact barrier.
    - cbn [orb] in e. rewrite (match_eq e). reflexivity. }
  pose proof (history_project h wLog _ route) as hw.
  destruct (log_readers (read s (home tag) x) tag k v) as [get has].
  destruct (log_readers (read t (home tag) y) tag k v) as [get' has'].
  rewrite ht, get' in get. rewrite ht, has' in has.
  pose proof (history_project h (matchesTag (natToTree 1)) (home (natToTree 1))
    (fun _ e => f_equal home (match_eq e))) as hs.
  destruct (resolve_log (read s (home (natToTree 1)) x) v) as [sh sd].
  destruct (resolve_log (read t (home (natToTree 1)) y) v) as [sh' sd'].
  rewrite hs, sh' in sh. rewrite hs, sd' in sd.
  rewrite <- (w_reader (read s _ x)), hw, w_reader. repeat split; congruence.
Qed.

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
  Definition check_mod_sound := check_mod_sound_proved.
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
Print Assumptions BProofs.check_mod_sound.
Print Assumptions elim_rejects_recursion.
Print Assumptions elim_rejects_w_fix.
Print Assumptions elim_import.
Print Assumptions store_partition.
Print Assumptions history_project.
Print Assumptions store_observations.
