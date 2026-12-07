(*
  Disp Blessed Core (`B`): proofs of `B_SPEC` (Rocq 9)
  ====================================================
  Every statement of `Spec.v`, proved with zero `Admitted` and zero axioms
  (`Closed under the global context`).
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
(* 2. `b_check` and `b_check_module` are sound                      *)
(* ================================================================ *)

Lemma b_check_eval {depth fuel T v r : Tree}
  (h : EvalsTo4 t_b_check depth fuel T v r) : r = b_check_m depth fuel T v.
Proof.
  destruct h as [r3 [[r2 [[r1 [h1 h2]] h3]] h4]].
  rewrite (evalsTo_det _ _ _ _ h1 (b_check_l1 depth)) in h2.
  rewrite (evalsTo_det _ _ _ _ h2 (b_check_l2 depth fuel)) in h3.
  rewrite (evalsTo_det _ _ _ _ h3 (b_check_l3 depth fuel T)) in h4.
  exact (evalsTo_det _ _ _ _ h4 (b_check_l4 depth fuel T v)).
Qed.

Lemma b_check_m_sound {depth fuel T v : Tree}
  (h : b_check_m depth fuel T v = TLeaf) : SemInhabits T v.
Proof.
  intros lvl P hP.
  exact (proj1 (bridge (S (flen fuel)) lvl T P hP v) (engine_check_sound h)).
Qed.

Theorem b_check_sound_proved :
  forall depth fuel T v,
    EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) T v tTrue ->
    SemInhabits T v.
Proof.
  intros depth fuel T v h.
  exact (b_check_m_sound (eq_sym (b_check_eval h))).
Qed.

Lemma tEmpty_tySem : TySem 0 tEmpty (fun v => EvalsTo tEmpty v tTrue).
Proof.
  exact (TyPred _ _ tEmpty
    (fun _ e => ltac:(discriminate e))
    (fun _ e => ltac:(discriminate e))
    (fun _ e => ltac:(discriminate e))).
Qed.

Lemma tUnit_tySem : TySem 0 tUnit (fun v => EvalsTo tUnit v tTrue).
Proof.
  exact (TyPred _ _ tUnit
    (fun _ e => ltac:(discriminate e))
    (fun _ e => ltac:(discriminate e))
    (fun _ e => ltac:(discriminate e))).
Qed.

Theorem b_no_empty_proved :
  forall depth fuel v,
    ~ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) tEmpty v tTrue.
Proof.
  intros depth fuel v h.
  exact (K_eval_false_absurd (b_check_sound_proved depth fuel tEmpty v h 0 _ tEmpty_tySem)).
Qed.

Theorem b_no_unit_to_empty_proved :
  forall depth fuel f,
    ~ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) (tFn tUnit tEmpty) f tTrue.
Proof.
  intros depth fuel f h.
  assert (hTy : TySem 0 (tFn tUnit tEmpty)
    (fun g => forall a, EvalsTo tUnit a tTrue -> exists y, EvalsTo g a y /\ EvalsTo tEmpty y tTrue)).
  { refine (TyPi _ _ tUnit (TFork TLeaf tEmpty) _ (fun _ y => EvalsTo tEmpty y tTrue)
      tUnit_tySem (fun a _ => ex_intro _ tEmpty (evals_K tEmpty a)) _).
    intros a B _ he. rewrite (evalsTo_det _ _ _ _ he (evals_K tEmpty a)). exact tEmpty_tySem. }
  pose proof (b_check_sound_proved depth fuel (tFn tUnit tEmpty) f h 0 _ hTy) as hf.
  destruct (hf TLeaf (is_leaf_l1 TLeaf)) as [y [_ hy]].
  exact (K_eval_false_absurd hy).
Qed.

Theorem b_no_false_eq_proved :
  forall depth fuel v,
    ~ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel)
        (tEq (natToTree 0) (natToTree 1)) v tTrue.
Proof.
  intros depth fuel v h.
  destruct (b_check_sound_proved depth fuel _ v h 0 _ (TyEq _ _ (natToTree 0) (natToTree 1))) as [_ E].
  discriminate E.
Qed.

Theorem b_no_type_in_type_proved :
  forall depth fuel k,
    ~ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) (tUniv k) (tUniv k) tTrue.
Proof.
  intros depth fuel k h.
  pose proof (b_check_sound_proved depth fuel (tUniv k) (tUniv k) h (S k) _
    (TyUniv _ _ k (nat_lt_succ_self k))) as h1.
  destruct (proj1 (isTyUpto_lt (S k) k (tUniv k) (nat_lt_succ_self k)) h1) as [P hP].
  exact (nat_lt_irrefl k (tySem_univ_lt k k P hP)).
Qed.

Theorem b_no_inf_w_proved :
  forall depth fuel v,
    ~ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel)
        (tW tUnit (TFork TLeaf tUnit)) v tTrue.
Proof.
  intros depth fuel v h.
  assert (hTy : TySem 0 (tW tUnit (TFork TLeaf tUnit))
    (WSem (fun x => EvalsTo tUnit x tTrue) (fun _ y => EvalsTo tUnit y tTrue))).
  { refine (TyW _ _ tUnit (TFork TLeaf tUnit) _ (fun _ y => EvalsTo tUnit y tTrue)
      tUnit_tySem (fun a _ => ex_intro _ tUnit (evals_K tUnit a)) _).
    intros a B _ he. rewrite (evalsTo_det _ _ _ _ he (evals_K tUnit a)). exact tUnit_tySem. }
  pose proof (b_check_sound_proved depth fuel _ v h 0 _ hTy) as hw.
  clear h.
  induction hw as [a f _ htot _ IH].
  destruct (htot TLeaf (is_leaf_l1 TLeaf)) as [y hy].
  exact (IH TLeaf y (is_leaf_l1 TLeaf) hy).
Qed.

Lemma b_check_row_eval {row depth fuel T v r : Tree}
  (h : EvalsTo5 t_b_check_row row depth fuel T v r) : r = b_check_row_m row depth fuel T v.
Proof.
  destruct h as [r4 [[r3 [[r2 [[r1 [h1 h2]] h3]] h4]] h5]].
  rewrite (evalsTo_det _ _ _ _ h1 (b_check_row_l1 row)) in h2.
  rewrite (evalsTo_det _ _ _ _ h2 (b_check_row_l2 row depth)) in h3.
  rewrite (evalsTo_det _ _ _ _ h3 (b_check_row_l3 row depth fuel)) in h4.
  rewrite (evalsTo_det _ _ _ _ h4 (b_check_row_l4 row depth fuel T)) in h5.
  exact (evalsTo_det _ _ _ _ h5 (b_check_row_l5 row depth fuel T v)).
Qed.

Theorem b_check_row_sound_proved :
  forall row depth fuel T v,
    EvalsTo5 KernelTree.t_b_check_row row (natToTree depth) (natToTree fuel) T v tTrue ->
    SemInhabits T v.
Proof.
  intros row depth fuel T v h lvl P hP.
  exact (proj1 (bridge (S (flen (natToTree fuel))) lvl T P hP v)
    (engine_check_row_sound (eq_sym (b_check_row_eval h)))).
Qed.

Theorem b_check_row_monotone_proved :
  forall r1 r2 depth fuel T v,
    RowLe r1 r2 ->
    EvalsTo5 KernelTree.t_b_check_row r1 (natToTree depth) (natToTree fuel) T v tTrue ->
    EvalsTo5 KernelTree.t_b_check_row r2 (natToTree depth) (natToTree fuel) T v tTrue.
Proof.
  intros r1 r2 depth fuel T v hr h.
  pose proof (b_check_row_mono hr (eq_sym (b_check_row_eval h))) as hm.
  exists (b_check_row_c4 r2 (natToTree depth) (natToTree fuel) T).
  split.
  - exists (b_check_row_c3 r2 (natToTree depth) (natToTree fuel)).
    split.
    + exists (b_check_row_c2 r2 (natToTree depth)).
      split.
      * exists (b_check_row_c1 r2). split; [exact (b_check_row_l1 r2) | exact (b_check_row_l2 r2 (natToTree depth))].
      * exact (b_check_row_l3 r2 (natToTree depth) (natToTree fuel)).
    + exact (b_check_row_l4 r2 (natToTree depth) (natToTree fuel) T).
  - unfold tTrue. rewrite <- hm. exact (b_check_row_l5 r2 (natToTree depth) (natToTree fuel) T v).
Qed.

Lemma b_check_module_eval {depth fuel entries r : Tree}
  (h : EvalsTo3 t_b_check_module depth fuel entries r) :
  r = b_check_module_m depth fuel entries.
Proof.
  destruct h as [r2 [[r1 [h1 h2]] h3]].
  rewrite (evalsTo_det _ _ _ _ h1 (b_check_module_l1 depth)) in h2.
  rewrite (evalsTo_det _ _ _ _ h2 (b_check_module_l2 depth fuel)) in h3.
  exact (evalsTo_det _ _ _ _ h3 (b_check_module_l3 depth fuel entries)).
Qed.

Lemma b_check_module_row_m_sound (row depth fuel : Tree) :
  forall entries, b_check_module_row_m row depth fuel entries = TLeaf -> AllInhabit entries.
Proof.
  induction entries as [| c _ | xl _ xr IHr]; intro h.
  - exact AllNil.
  - discriminate h.
  - sel_hyp h hnotf hrest; [discriminate hrest |].
    pose proof (not_false_inv hnotf) as hshape.
    destruct (and_inv hshape) as [h1 h2].
    destruct (is_fork_inv h1) as [nm [tv ->]].
    simpl in h2. destruct (is_fork_inv h2) as [T [v ->]].
    simpl in hrest. destruct (and_inv hrest) as [hc htail].
    assert (hinh : SemInhabits T v) by (intros lvl P hP; exact (proj1 (bridge (S (flen fuel)) lvl T P hP v) (engine_check_row_sound hc))).
    exact (AllCons nm T v xr hinh (IHr htail)).
Qed.

Theorem b_check_module_sound_proved :
  forall depth fuel entries,
    EvalsTo3 KernelTree.t_B (natToTree depth) (natToTree fuel) entries tTrue ->
    AllInhabit entries.
Proof.
  intros depth fuel entries h.
  pose proof (eq_sym (b_check_module_eval h)) as hm.
  assert (hrow : b_check_module_row_m (TFork TLeaf (TFork TLeaf TLeaf)) (natToTree depth) (natToTree fuel) entries = TLeaf).
  { destruct entries; [reflexivity | discriminate hm | exact hm]. }
  exact (b_check_module_row_m_sound _ _ _ entries hrow).
Qed.

(* ================================================================ *)
(* 3. Complete `B_SPEC` module + axiom audit                        *)
(* ================================================================ *)

Module BProofs <: B_SPEC.
  Definition b_as_identity        := b_as_identity_proved.
  Definition b_check_sound        := b_check_sound_proved.
  Definition b_no_empty           := b_no_empty_proved.
  Definition b_no_unit_to_empty   := b_no_unit_to_empty_proved.
  Definition b_no_false_eq        := b_no_false_eq_proved.
  Definition b_no_type_in_type    := b_no_type_in_type_proved.
  Definition b_no_inf_w           := b_no_inf_w_proved.
  Definition b_check_row_sound    := b_check_row_sound_proved.
  Definition b_check_row_monotone := b_check_row_monotone_proved.
  Definition b_check_module_sound := b_check_module_sound_proved.
End BProofs.

Print Assumptions BProofs.b_as_identity.
Print Assumptions BProofs.b_check_sound.
Print Assumptions BProofs.b_no_empty.
Print Assumptions BProofs.b_no_unit_to_empty.
Print Assumptions BProofs.b_no_false_eq.
Print Assumptions BProofs.b_no_type_in_type.
Print Assumptions BProofs.b_no_inf_w.
Print Assumptions BProofs.b_check_row_sound.
Print Assumptions BProofs.b_check_row_monotone.
Print Assumptions BProofs.b_check_module_sound.
