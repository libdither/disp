(*
  Disp Verified Seed (`T_0`): Reverse-HOAS Lifting Infrastructure & Proofs (Rocq 9)
  =================================================================================
  Separates all supporting structures, combinator-lifting tactics, and proofs
  from the theorem statements in `Spec.v`.

  Status of this file:
    - Part 1 (Reverse-HOAS `Realizes` library + `lift_tree` Ltac):  100% PROVED (zero Admitted)
    - Part 2 (Foundational `SeedTree` lifts + `seed_as_identity`):  100% PROVED (zero Admitted)
    - Part 3 (Consistency corollaries from `seed_check_sound`):     100% PROVED (zero Admitted)
    - Part 4 (Remaining open proofs inside `SeedProofs : SEED_SPEC`):
        1. `seed_check_sound`        (`Admitted`)
        2. `seed_check_module_sound` (`Admitted`)
*)

From Corelib Require Import Init.Prelude Setoids.Setoid.
From DispSeed Require Import Tree SeedTree Spec.

(* ================================================================ *)
(* 1. Reverse-HOAS Lifting Library (100% Proved, Zero `Admitted`)   *)
(* ================================================================ *)

Definition Realizes1 (t : Tree) (f : Tree -> Tree) : Prop :=
  forall x, EvalsTo t x (f x).

Definition Realizes2 (t : Tree) (f : Tree -> Tree -> Tree) : Prop :=
  forall x y, EvalsTo2 t x y (f x y).

Definition Realizes3 (t : Tree) (f : Tree -> Tree -> Tree -> Tree) : Prop :=
  forall x y z, EvalsTo3 t x y z (f x y z).

Lemma realizes1_leaf : Realizes1 TLeaf TStem.
Proof. exact evals_leaf. Qed.

Lemma realizes1_stem : forall c, Realizes1 (TStem c) (TFork c).
Proof. exact evals_stem. Qed.

Lemma realizes1_K : forall b, Realizes1 (TFork TLeaf b) (fun _ => b).
Proof. exact evals_K. Qed.

Lemma realizes1_S : forall c b fc fb f,
  Realizes1 c fc ->
  Realizes1 b fb ->
  (forall x, EvalsTo (fc x) (fb x) (f x)) ->
  Realizes1 (TFork (TStem c) b) f.
Proof.
  intros c b fc fb f Hc Hb Hfg x.
  exact (evals_S c b x (fc x) (fb x) (f x) (Hc x) (Hb x) (Hfg x)).
Qed.

Lemma realizes1_S_K : forall c b fw,
  Realizes1 c (fun x => TFork TLeaf (fw x)) ->
  Realizes1 (TFork (TStem c) b) fw.
Proof.
  intros c b fw Hc x.
  exact (evals_S_K c b x (fw x) (Hc x)).
Qed.

Lemma realizes1_triage : forall l s b fs fb,
  Realizes1 s fs ->
  Realizes2 b fb ->
  Realizes1 (TFork (TFork l s) b) (fun x =>
    match x with
    | TLeaf     => l
    | TStem c   => fs c
    | TFork u v => fb u v
    end).
Proof.
  intros l s b fs fb Hs Hb x.
  destruct x as [| c | u v].
  - exact (evals_triage_leaf l s b).
  - exact (evals_triage_stem l s b c (fs c) (Hs c)).
  - destruct (Hb u v) as [w [H1 H2]].
    exact (evals_triage_fork l s b u v w (fb u v) H1 H2).
Qed.

Lemma realizes2_of_realizes1 : forall t f1 f,
  Realizes1 t f1 ->
  (forall x, Realizes1 (f1 x) (f x)) ->
  Realizes2 t f.
Proof.
  intros t f1 f H1 H2 x y.
  exists (f1 x). split; [exact (H1 x) | exact (H2 x y)].
Qed.

Lemma realizes3_of_realizes2 : forall t f2 f,
  Realizes2 t f2 ->
  (forall x y, Realizes1 (f2 x y) (f x y)) ->
  Realizes3 t f.
Proof.
  intros t f2 f H2 H3 x y z.
  exists (f2 x y). split; [exact (H2 x y) | exact (H3 x y z)].
Qed.

Lemma realizes2_leaf : Realizes2 TLeaf TFork.
Proof.
  exact (realizes2_of_realizes1 TLeaf TStem TFork realizes1_leaf realizes1_stem).
Qed.

Lemma realizes2_K : forall b fb,
  Realizes1 b fb ->
  Realizes2 (TFork TLeaf b) (fun _ y => fb y).
Proof.
  intros b fb Hb.
  exact (realizes2_of_realizes1 (TFork TLeaf b) (fun _ => b) (fun _ y => fb y)
           (realizes1_K b) (fun _ => Hb)).
Qed.

Lemma realizes2_K_const : forall b,
  Realizes2 (TFork TLeaf (TFork TLeaf b)) (fun _ _ => b).
Proof.
  intro b.
  exact (realizes2_K (TFork TLeaf b) (fun _ => b) (realizes1_K b)).
Qed.

(* Reverse-HOAS lifting tactic: decomposes tree-calculus combinators bottom-up. *)
Ltac lift_tree :=
  repeat (
    first [
      exact realizes1_leaf
    | exact realizes2_leaf
    | apply realizes1_stem
    | apply realizes1_K
    | apply realizes2_K_const
    | apply realizes1_triage
    | apply realizes2_K
    ]
  ).

(* ================================================================ *)
(* 2. Live Proved Reverse-HOAS Lifts of Exported `SeedTree` Defs    *)
(*    (100% Proved against `SeedTree.v`, ZERO `Admitted`)           *)
(* ================================================================ *)

Lemma lift_t_test : Realizes1 SeedTree.t_test (fun x => x).
Proof.
  intro x. unfold SeedTree.t_test.
  destruct x as [| c | u v].
  - exact (evals_triage_leaf TLeaf TLeaf TLeaf).
  - exact (evals_triage_stem TLeaf TLeaf TLeaf c (TStem c) (evals_leaf c)).
  - exact (evals_triage_fork TLeaf TLeaf TLeaf u v (TStem u) (TFork u v) (evals_leaf u) (evals_stem u v)).
Qed.

Lemma lift_t_id_comb : Realizes1 SeedTree.t_id_comb (fun x => x).
Proof. exact lift_t_test. Qed.

Lemma lift_t_pair : Realizes2 SeedTree.t_pair TFork.
Proof. unfold SeedTree.t_pair. exact realizes2_leaf. Qed.

Lemma lift_t_pair_fst :
  Realizes1 SeedTree.t_pair_fst (fun p =>
    match p with
    | TLeaf     => TLeaf
    | TStem x   => x
    | TFork l _ => l
    end).
Proof.
  unfold SeedTree.t_pair_fst, SeedTree.d_9.
  exact (realizes1_triage TLeaf SeedTree.t_test (TStem TLeaf)
           (fun x => x) (fun l _ => l)
           lift_t_test
           (realizes2_of_realizes1 (TStem TLeaf) (TFork TLeaf) (fun l _ => l)
              (realizes1_stem TLeaf) realizes1_K)).
Qed.

Lemma lift_t_pair_snd :
  Realizes1 SeedTree.t_pair_snd (fun p =>
    match p with
    | TLeaf     => TLeaf
    | TStem x   => x
    | TFork _ r => r
    end).
Proof.
  unfold SeedTree.t_pair_snd, SeedTree.d_9.
  exact (realizes1_triage TLeaf SeedTree.t_test (TFork TLeaf SeedTree.t_test)
           (fun x => x) (fun _ r => r)
           lift_t_test
           (realizes2_K SeedTree.t_test (fun r => r) lift_t_test)).
Qed.

Lemma lift_t_stem_child :
  Realizes1 SeedTree.t_stem_child (fun p =>
    match p with
    | TLeaf     => TLeaf
    | TStem x   => x
    | TFork l _ => l
    end).
Proof. exact lift_t_pair_fst. Qed.

Lemma lift_t_is_leaf :
  Realizes1 SeedTree.t_is_leaf (fun v => if isLeaf v then tTrue else tFalse).
Proof.
  intro v. unfold SeedTree.t_is_leaf, SeedTree.d_25, SeedTree.d_3.
  destruct v as [| c | u w]; simpl.
  - exact (evals_triage_leaf _ _ _).
  - exact (evals_triage_stem _ _ _ c tFalse (evals_K tFalse c)).
  - exact (evals_triage_fork _ _ _ u w (TFork TLeaf tFalse) tFalse
             (evals_K (TFork TLeaf tFalse) u) (evals_K tFalse w)).
Qed.

Lemma lift_t_is_stem :
  Realizes1 SeedTree.t_is_stem (fun v => if isStem v then tTrue else tFalse).
Proof.
  intro v. unfold SeedTree.t_is_stem, SeedTree.d_13, SeedTree.d_25, SeedTree.d_3.
  destruct v as [| c | u w]; simpl.
  - exact (evals_triage_leaf _ _ _).
  - exact (evals_triage_stem _ _ _ c tTrue (evals_K tTrue c)).
  - exact (evals_triage_fork _ _ _ u w (TFork TLeaf tFalse) tFalse
             (evals_K (TFork TLeaf tFalse) u) (evals_K tFalse w)).
Qed.

Lemma lift_t_is_fork :
  Realizes1 SeedTree.t_is_fork (fun v => if isFork v then tTrue else tFalse).
Proof.
  intro v. unfold SeedTree.t_is_fork, SeedTree.d_26, SeedTree.d_3, SeedTree.d_14.
  destruct v as [| c | u w]; simpl.
  - exact (evals_triage_leaf _ _ _).
  - exact (evals_triage_stem _ _ _ c tFalse (evals_K tFalse c)).
  - exact (evals_triage_fork _ _ _ u w (TFork TLeaf tTrue) tTrue
             (evals_K (TFork TLeaf tTrue) u) (evals_K tTrue w)).
Qed.

Lemma lift_t_not :
  Realizes1 SeedTree.t_not (fun a => if isLeaf a then tFalse else tTrue).
Proof.
  intro a. unfold SeedTree.t_not, SeedTree.d_13, SeedTree.d_14.
  destruct a as [| c | u w]; simpl.
  - exact (evals_triage_leaf _ _ _).
  - exact (evals_triage_stem _ _ _ c tTrue (evals_K tTrue c)).
  - exact (evals_triage_fork _ _ _ u w (TFork TLeaf tTrue) tTrue
             (evals_K (TFork TLeaf tTrue) u) (evals_K tTrue w)).
Qed.

Lemma lift_t_succ : Realizes1 SeedTree.t_succ (fun n => TFork TLeaf n).
Proof. unfold SeedTree.t_succ. exact (realizes1_stem TLeaf). Qed.

Lemma lift_t_v_conc : Realizes1 SeedTree.t_v_conc TStem.
Proof. unfold SeedTree.t_v_conc. exact realizes1_leaf. Qed.

Lemma lift_t_seed_as :
  Realizes2 SeedTree.t_seed_as
    (fun T f => TFork (TStem SeedTree.t_seed_as_apply) (TFork TLeaf (TFork T f))).
Proof.
  intros T f.
  unfold SeedTree.t_seed_as, SeedTree.d_48, SeedTree.d_47, SeedTree.d_37, SeedTree.d_36, SeedTree.d_4, SeedTree.d_3.
  exists (TFork (TStem (TFork TLeaf (TStem (TStem SeedTree.t_seed_as_apply))))
            (TFork (TStem (TFork TLeaf (TStem TLeaf))) (TStem T))).
  split.
  - assert (Hb : EvalsTo
        (TFork (TStem (TFork TLeaf (TStem (TStem (TFork TLeaf (TStem TLeaf)))))) TLeaf)
        T
        (TFork (TStem (TFork TLeaf (TStem TLeaf))) (TStem T))).
    { exact (evals_S _ _ T _ _ _ (evals_K _ T) (evals_leaf T) (evals_stem _ _)). }
    exact (evals_S _ _ T _ _ _ (evals_K _ T) Hb (evals_stem _ _)).
  - assert (Hb2 : EvalsTo
        (TFork (TStem (TFork TLeaf (TStem TLeaf))) (TStem T))
        f
        (TFork TLeaf (TFork T f))).
    { exact (evals_S _ _ f _ _ _ (evals_K _ f) (evals_stem T f) (evals_stem TLeaf (TFork T f))). }
    exact (evals_S _ _ f _ _ _ (evals_K _ f) Hb2 (evals_stem _ _)).
Qed.

(* Exact runtime identity of exported `SeedTree.t_seed_as`: 100% PROVED (zero `Admitted`). *)
Theorem seed_as_identity_proved :
  forall T f cut x v,
    EvalsTo2 SeedTree.t_seed_as T f cut ->
    (EvalsTo cut x v <-> EvalsTo f x v).
Proof.
  intros T f cut x v [r1 [Hr1 Hr2]].
  destruct (lift_t_seed_as T f) as [r1' [Hr1' Hr2']].
  assert (Heq1 : r1 = r1') by exact (evalsTo_det _ _ _ _ Hr1 Hr1').
  subst r1.
  assert (Hcut : cut = TFork (TStem SeedTree.t_seed_as_apply) (TFork TLeaf (TFork T f)))
    by exact (evalsTo_det _ _ _ _ Hr2 Hr2').
  subst cut.
  unfold EvalsTo, mStart.
  rewrite (reaches_iff_step (MRun (TFork (TStem SeedTree.t_seed_as_apply) (TFork TLeaf (TFork T f))) x nil)).
  change (mStep (MRun (TFork (TStem SeedTree.t_seed_as_apply) (TFork TLeaf (TFork T f))) x nil))
    with (MRun SeedTree.t_seed_as_apply x (FS (TFork TLeaf (TFork T f)) x :: nil)).
  rewrite (reaches_iff_step (MRun SeedTree.t_seed_as_apply x (FS (TFork TLeaf (TFork T f)) x :: nil))).
  change (mStep (MRun SeedTree.t_seed_as_apply x (FS (TFork TLeaf (TFork T f)) x :: nil)))
    with (MRun (TStem TLeaf) x
            (FRes (TStem (TStem SeedTree.t_pair_snd)) :: FS (TFork TLeaf (TFork T f)) x :: nil)).
  rewrite <- (reaches_of_settle (MRun (TStem TLeaf) x
            (FRes (TStem (TStem SeedTree.t_pair_snd)) :: FS (TFork TLeaf (TFork T f)) x :: nil))).
  rewrite mSettle_stem.
  change (mDeliver (TFork TLeaf x)
            (FRes (TStem (TStem SeedTree.t_pair_snd)) :: FS (TFork TLeaf (TFork T f)) x :: nil))
    with (MRun (TStem (TStem SeedTree.t_pair_snd)) (TFork TLeaf x)
            (FS (TFork TLeaf (TFork T f)) x :: nil)).
  rewrite mSettle_stem.
  change (mDeliver (TFork (TStem SeedTree.t_pair_snd) (TFork TLeaf x))
            (FS (TFork TLeaf (TFork T f)) x :: nil))
    with (MRun (TFork (TStem SeedTree.t_pair_snd) (TFork TLeaf x)) (TFork T f) nil).
  rewrite mSettle_fork.
  rewrite (reaches_iff_step (MRun (TFork (TStem SeedTree.t_pair_snd) (TFork TLeaf x)) (TFork T f) nil)).
  change (mStep (MRun (TFork (TStem SeedTree.t_pair_snd) (TFork TLeaf x)) (TFork T f) nil))
    with (MRun SeedTree.t_pair_snd (TFork T f) (FS (TFork TLeaf x) (TFork T f) :: nil)).
  rewrite (reaches_iff_step (MRun SeedTree.t_pair_snd (TFork T f) (FS (TFork TLeaf x) (TFork T f) :: nil))).
  change (mStep (MRun SeedTree.t_pair_snd (TFork T f) (FS (TFork TLeaf x) (TFork T f) :: nil)))
    with (MRun (TFork TLeaf SeedTree.t_test) T (FTo f :: FS (TFork TLeaf x) (TFork T f) :: nil)).
  rewrite (reaches_iff_step (MRun (TFork TLeaf SeedTree.t_test) T (FTo f :: FS (TFork TLeaf x) (TFork T f) :: nil))).
  change (mStep (MRun (TFork TLeaf SeedTree.t_test) T (FTo f :: FS (TFork TLeaf x) (TFork T f) :: nil)))
    with (MRun SeedTree.t_test f (FS (TFork TLeaf x) (TFork T f) :: nil)).
  rewrite (reaches_iff_step (MRun SeedTree.t_test f (FS (TFork TLeaf x) (TFork T f) :: nil))).
  destruct f as [| c | a b].
  - change (mStep (MRun SeedTree.t_test TLeaf (FS (TFork TLeaf x) (TFork T TLeaf) :: nil)))
      with (MRun TLeaf x nil).
    tauto.
  - change (mStep (MRun SeedTree.t_test (TStem c) (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil)))
      with (MRun TLeaf c (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil)).
    rewrite <- (reaches_of_settle (MRun TLeaf c (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil))).
    rewrite mSettle_leaf.
    rewrite (reaches_of_settle (mDeliver (TStem c) (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil))).
    change (mDeliver (TStem c) (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil))
      with (MRun (TStem c) x nil).
    tauto.
  - change (mStep (MRun SeedTree.t_test (TFork a b) (FS (TFork TLeaf x) (TFork T (TFork a b)) :: nil)))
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
(* 3. Master Proof Module Satisfying `Spec.SEED_SPEC`               *)
(* ================================================================ *)

Module SeedProofs : SEED_SPEC.

  Theorem seed_as_identity :
    forall T f cut x v,
      EvalsTo2 SeedTree.t_seed_as T f cut ->
      (EvalsTo cut x v <-> EvalsTo f x v).
  Proof. exact seed_as_identity_proved. Qed.

  (* OPEN PROOF TARGET 1: Core soundness of exported `SeedTree.t_seed_check`. *)
  Theorem seed_check_sound :
    forall depth fuel T v,
      EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) T v tTrue ->
      SemInhabits T v.
  Proof.
  Admitted.

  (* PROVED COROLLARY (zero extra `Admitted`): `Empty` is uninhabited. *)
  Theorem seed_no_empty :
    forall depth fuel v,
      ~ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) tEmpty v tTrue.
  Proof.
    intros depth fuel v H.
    exact (seed_check_sound depth fuel tEmpty v H (fun _ => False) TyEmpty).
  Qed.

  (* PROVED COROLLARY (zero extra `Admitted`): `Unit -> Empty` is uninhabited. *)
  Theorem seed_no_unit_to_empty :
    forall depth fuel f,
      ~ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) (tFn tUnit tEmpty) f tTrue.
  Proof.
    intros depth fuel f H.
    pose proof (seed_check_sound depth fuel (tFn tUnit tEmpty) f H) as Hsem.
    assert (Hty : TySem (tFn tUnit tEmpty)
      (fun g => forall a, a = TLeaf -> exists y, EvalsTo g a y /\ False)).
    { apply (TyPi tUnit (TFork TLeaf tEmpty) (fun a => a = TLeaf) (fun _ _ => False)).
      - exact TyUnit.
      - intros a _. exists tEmpty. exact (evals_K tEmpty a).
      - intros a B _ HB.
        assert (Heq : B = tEmpty) by exact (evalsTo_det _ _ _ _ HB (evals_K tEmpty a)).
        subst B. exact TyEmpty. }
    destruct (Hsem _ Hty TLeaf eq_refl) as [_ [_ Hfalse]].
    exact Hfalse.
  Qed.

  (* PROVED COROLLARY (zero extra `Admitted`): `Eq(0, 1)` is uninhabited. *)
  Theorem seed_no_false_eq :
    forall depth fuel v,
      ~ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel)
          (tEq (natToTree 0) (natToTree 1)) v tTrue.
  Proof.
    intros depth fuel v H.
    pose proof (seed_check_sound depth fuel (tEq (natToTree 0) (natToTree 1)) v H) as Hsem.
    destruct (Hsem _ (TyEq (natToTree 0) (natToTree 1))) as [_ Heq].
    discriminate Heq.
  Qed.

  (* OPEN PROOF TARGET 2: Module soundness of exported `SeedTree.t_seed_T0`. *)
  Theorem seed_check_module_sound :
    forall depth fuel entries,
      EvalsTo3 SeedTree.t_seed_T0 (natToTree depth) (natToTree fuel) entries tTrue ->
      AllInhabit entries.
  Proof.
  Admitted.

End SeedProofs.

Print Assumptions SeedProofs.seed_as_identity.
Print Assumptions SeedProofs.seed_check_sound.
Print Assumptions SeedProofs.seed_check_module_sound.
