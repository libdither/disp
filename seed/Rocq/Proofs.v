(*
  Disp Verified Seed (`T_0`): proofs of `SEED_SPEC` (Rocq 9)
  ==========================================================
  Every statement of `Spec.v`, proved with no `Admitted` and no axiom.

  How the proof is put together:
    `Lift.v`, `SeedLift.v`  each def of `seed.disp` as a host function, with a checked
                            derivation that the exported tree computes it (generated
                            by `seed/lift.ts`)
    `Sem.v`                 a reading of type codes that brackets `TySem` (`bridge`)
    `Model.v`               what the checker's helpers mean
    `Sound.v`               the engine is sound, by induction on fuel
    this file               the two entry points, and the `seed_as` identity
*)

From Corelib Require Import Init.Prelude Setoids.Setoid.
From DispSeed Require Import Tree SeedTree Lift SeedLift Spec Sem Model Sound.
Import SeedTree SeedLift.

(* ================================================================ *)
(* 1. `seed_as(T, f)` behaves as `f`                                *)
(* ================================================================ *)

Theorem seed_as_identity_proved :
  forall T f cut x v,
    EvalsTo2 SeedTree.t_seed_as T f cut ->
    (EvalsTo cut x v <-> EvalsTo f x v).
Proof.
  intros T f cut x v [r1 [Hr1 Hr2]].
  assert (Heq1 : r1 = seed_as_c1 T) by exact (evalsTo_det _ _ _ _ Hr1 (seed_as_l1 T)).
  subst r1.
  assert (Hcut : cut = TFork (TStem SeedTree.t_seed_as_apply) (TFork TLeaf (TFork T f)))
    by exact (evalsTo_det _ _ _ _ Hr2 (seed_as_l2 T f)).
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
(* 2. `seed_check` and `seed_check_module` are sound                *)
(* ================================================================ *)

Lemma seed_check_eval {depth fuel T v r : Tree}
  (h : EvalsTo4 t_seed_check depth fuel T v r) : r = seed_check_m depth fuel T v.
Proof.
  destruct h as [r3 [[r2 [[r1 [h1 h2]] h3]] h4]].
  assert (e1 : r1 = seed_check_c1 depth) by exact (evalsTo_det _ _ _ _ h1 (seed_check_l1 depth)).
  subst r1.
  assert (e2 : r2 = seed_check_c2 depth fuel)
    by exact (evalsTo_det _ _ _ _ h2 (seed_check_l2 depth fuel)).
  subst r2.
  assert (e3 : r3 = seed_check_c3 depth fuel T)
    by exact (evalsTo_det _ _ _ _ h3 (seed_check_l3 depth fuel T)).
  subst r3.
  exact (evalsTo_det _ _ _ _ h4 (seed_check_l4 depth fuel T v)).
Qed.

Lemma seed_check_m_sound {depth fuel T v : Tree}
  (h : seed_check_m depth fuel T v = TLeaf) : SemInhabits T v.
Proof.
  intros P hP.
  exact (proj1 (bridge T P hP _ v) (engine_check_sound h)).
Qed.

(* Core soundness of exported `SeedTree.t_seed_check`. *)
Theorem seed_check_sound_proved :
  forall depth fuel T v,
    EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) T v tTrue ->
    SemInhabits T v.
Proof.
  intros depth fuel T v h.
  exact (seed_check_m_sound (eq_sym (seed_check_eval h))).
Qed.

Lemma add_cert_sound {n : nat} {certs T v : Tree}
  (hC : CertsSat n certs) (hlo : BLo (S n) T v) :
  CertsSat n (add_cert_m certs T v).
Proof.
  pose proof (BLo_BUp (S n) T v hlo) as hup.
  assert (hCuts1 : EnvSat nil n
    (TFork (TFork (natToTree 11) (TFork (TFork (TStem T) (TStem v)) TLeaf)) (pair_snd_m certs)))
    by exact (ECons (LCert (DConc T) (DConc v) hup) (proj2 hC)).
  unfold add_cert_m.
  apply (@selT_ind (CertsSat n)); [intro c | intros _; exact (conj (proj1 hC) hCuts1)].
  destruct (and_inv c) as [_ c1].
  destruct (and_inv c1) as [c2 c3].
  destruct (and_inv c3) as [c4 c5].
  destruct (is_fork_inv c2) as [tg [td eT]]. subst T.
  assert (etg : tg = natToTree 8) by exact (tree_eq_inv _ _ c4). subst tg.
  destruct (is_fork_inv c5) as [TA [TF ed]].
  assert (ed' : td = TFork TA TF) by exact ed. subst td.
  pose proof (BUp_to_UpK hup) as hpi.
  exact (conj (ECons (LTotal (DConc v) (DConc TA) (DConc TF) hpi) (proj1 hC)) hCuts1).
Qed.

Lemma module_go_sound (depth fuel : Tree) :
  forall entries certs, CertsSat (flen fuel) certs ->
    seed_check_module_go_m entries certs depth fuel = TLeaf -> AllInhabit entries.
Proof.
  induction entries as [| xs IH | xl IHl xr IHr]; intros certs hC.
  - intros _. exact AllNil.
  - intro h. discriminate h.
  - change (selT (selT (selT (is_fork_m xl) (is_fork_m (pair_snd_m xl)) (TStem TLeaf))
          (TStem TLeaf) TLeaf) (TStem TLeaf)
        (selT (seed_engine_m fuel certs (TFork (TFork TLeaf TLeaf) (TFork TLeaf (TFork depth (TFork TLeaf
            (TFork (TStem (pair_fst_m (pair_snd_m xl))) (TFork (TStem (pair_snd_m (pair_snd_m xl))) TLeaf)))))))
          (seed_check_module_go_m xr (add_cert_m certs (pair_fst_m (pair_snd_m xl)) (pair_snd_m (pair_snd_m xl))) depth fuel)
          (TStem TLeaf)) = TLeaf ->
      AllInhabit (TFork xl xr)).
    intro h.
    destruct (selT_cases h) as [[_ h2] | [hg h2]]; [discriminate h2 |].
    destruct (and_inv (not_false_inv hg)) as [g1 g2].
    destruct (is_fork_inv g1) as [name [tvp e]]. subst xl.
    destruct (is_fork_inv g2) as [T [v e]].
    assert (e' : tvp = TFork T v) by exact e. subst tvp.
    destruct (and_inv h2) as [hchk hrest].
    pose proof (engine_check_in_sound certs hC hchk) as hlo.
    exact (AllCons name T v xr (fun P hP => proj1 (bridge T P hP _ v) hlo)
      (IHr _ (add_cert_sound hC hlo) hrest)).
Qed.

Lemma module_m_sound (depth fuel : Tree) :
  forall entries, seed_check_module_m depth fuel entries = TLeaf -> AllInhabit entries.
Proof. intros entries h. exact (module_go_sound depth fuel entries (TFork TLeaf TLeaf) (certsSat_nil _) h). Qed.

(* Module soundness of exported `SeedTree.t_seed_T0`. *)
Theorem seed_check_module_sound_proved :
  forall depth fuel entries,
    EvalsTo3 SeedTree.t_seed_T0 (natToTree depth) (natToTree fuel) entries tTrue ->
    AllInhabit entries.
Proof.
  intros depth fuel entries [r2 [[r1 [h1 h2]] h3]].
  assert (e1 : r1 = seed_check_module_c1 (natToTree depth))
    by exact (evalsTo_det _ _ _ _ h1 (seed_check_module_l1 _)).
  subst r1.
  assert (e2 : r2 = seed_check_module_c2 (natToTree depth) (natToTree fuel))
    by exact (evalsTo_det _ _ _ _ h2 (seed_check_module_l2 _ _)).
  subst r2.
  assert (e3 : tTrue = seed_check_module_m (natToTree depth) (natToTree fuel) entries)
    by exact (evalsTo_det _ _ _ _ h3 (seed_check_module_l3 _ _ entries)).
  exact (module_m_sound _ _ entries (eq_sym e3)).
Qed.

(* ================================================================ *)
(* 3. Master proof module satisfying `Spec.SEED_SPEC`               *)
(* ================================================================ *)

Module SeedProofs : SEED_SPEC.

  Theorem seed_as_identity :
    forall T f cut x v,
      EvalsTo2 SeedTree.t_seed_as T f cut ->
      (EvalsTo cut x v <-> EvalsTo f x v).
  Proof. exact seed_as_identity_proved. Qed.

  Theorem seed_check_sound :
    forall depth fuel T v,
      EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) T v tTrue ->
      SemInhabits T v.
  Proof. exact seed_check_sound_proved. Qed.

  (* Corollary: `Empty` is uninhabited. *)
  Theorem seed_no_empty :
    forall depth fuel v,
      ~ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) tEmpty v tTrue.
  Proof.
    intros depth fuel v H.
    exact (seed_check_sound depth fuel tEmpty v H (fun _ => False) TyEmpty).
  Qed.

  (* Corollary: `Unit -> Empty` is uninhabited. *)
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

  (* Corollary: `Eq(0, 1)` is uninhabited. *)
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

  Theorem seed_check_module_sound :
    forall depth fuel entries,
      EvalsTo3 SeedTree.t_seed_T0 (natToTree depth) (natToTree fuel) entries tTrue ->
      AllInhabit entries.
  Proof. exact seed_check_module_sound_proved. Qed.

End SeedProofs.

(* Each of these must print `Closed under the global context` (`verify.sh` checks it). *)
Print Assumptions SeedProofs.seed_as_identity.
Print Assumptions SeedProofs.seed_check_sound.
Print Assumptions SeedProofs.seed_no_empty.
Print Assumptions SeedProofs.seed_no_unit_to_empty.
Print Assumptions SeedProofs.seed_no_false_eq.
Print Assumptions SeedProofs.seed_check_module_sound.
Print Assumptions seed_as_identity_proved.
Print Assumptions seed_check_sound_proved.
Print Assumptions seed_check_module_sound_proved.
