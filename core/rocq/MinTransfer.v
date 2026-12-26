(*
  Disp Minimal Reference Kernel: Parameterized Certified Transfer & Transitive Chaining (Rocq 9)
  ==============================================================================================
  Instantiates `TransferCore.MakeTransfer` for standalone Layer 1 `core/min_kernel.disp` (zero axioms,
  ZERO dependency on `core/kernel.disp`).
*)
From Corelib Require Import Init.Prelude Lists.ListDef.
From DispCore Require Import Tree Lift Semantics Sem MinTree MinLift MinSpec MinModel MinRecursors MinSound MinProofs MinRealizability TransferCore.
Import MinTree MinLift MinCore Effects Sequencing.

Definition tData : Tree := TStem (TStem (TFork TLeaf (tree_eq_c1 tTrue))).
Definition Data_m (P : Tree) : Tree := TFork (TStem (TFork TLeaf (tree_eq_c1 tTrue))) P.
Lemma Data_l1 (P : Tree) : EvalsTo tData P (Data_m P).
Proof. exact (evals_stem _ _). Qed.

Theorem tySemEff_data (P : Tree) :
    EffTy 0 (Data_m P) (fun v => EvalsTo (Data_m P) v tTrue).
Proof.
  apply tySemEff_bool. intros v r h.
  destruct (reaches_evals_inv (reaches_S_inv h)) as [g [hg rest]].
  rewrite (evalsTo_det _ _ _ _ hg (evals_K _ _)) in rest.
  assert (hk : forall y, tree_eq_c1 tTrue <> TFork TLeaf y) by discriminate.
  destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [u [_ hu]].
  rewrite (evalsTo_det _ _ _ _ hu (tree_eq_l2 tTrue u)).
  exact (tree_eq_bool _ _).
Qed.

Definition t_ROW_ELIM : Tree :=
  TFork (TFork TLeaf TLeaf)
    (TFork (TFork (natToTree 1) TLeaf)
      (TFork (TFork (natToTree 3) TLeaf)
        (TFork (TFork (natToTree 4) TLeaf)
          (TFork (TFork (natToTree 5) TLeaf) TLeaf)))).

Definition ElimRow := RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = TLeaf).

Module MinTransferEnv <: TRANSFER_ENV.
  Definition t_id_comb := MinTree.t_id_comb.
  Definition t_tree_eq := MinTree.t_tree_eq.
  Definition t_Pair := MinTree.t_Pair.
  Definition t_Pi := MinTree.t_Pi.
  Definition t_Tree := MinTree.t_Tree.
  Definition t_Eq := MinTree.t_Eq.
  Definition t_Data := tData.
  Definition t_ROW_ELIM := t_ROW_ELIM.
  Definition tEmpty := MinCore.tEmpty.
  Definition pair_fst_m := MinLift.pair_fst_m.
  Definition pair_snd_m := MinLift.pair_snd_m.
  Definition row_has_m := MinLift.row_has_m.
  Definition row_subset_m := MinLift.row_subset_m.
  Definition compose_m := MinLift.compose_m.
  Definition delayed_c1 := MinLift.delayed_c1.
  Definition delayed_m := MinLift.delayed_m.
  Definition Data_m := Data_m.
  Definition Pair_c1 := MinLift.Pair_c1.
  Definition Pi_c1 := MinLift.Pi_c1.
  Definition Eq_c1 := MinLift.Eq_c1.
  Definition tPi := MinCore.tPi.
  Definition tPair := MinCore.tPair.
  Definition tEq := MinCore.tEq.
  Definition tree_eq_c1 := MinLift.tree_eq_c1.
  Definition tree_eq_m := MinLift.tree_eq_m.
  Definition PackedClaims := MinCore.PackedClaims.
  Definition ImportPath := MinProofs.ImportPath.
  Definition RowPolicy := MinProofs.RowPolicy.
  Definition ElimRow := ElimRow.
  Definition Formed := MinRealizability.Formed.
  Definition ExactIn := Effects.ExactIn.
  Definition SigmaSem := MinRealizability.SigmaSem.

  Lemma packed_single : forall T v, PackedClaims ((T, v) :: nil) T v.
  Proof. exact MinCore.packed_single. Qed.
  Lemma exact_iff : forall T v, ExactIn T v <-> (exists k, Formed k T) /\ SemInhabits T v.
  Proof. intros T v. exact MinRealizability.exact_iff. Qed.
  Lemma elim_row_of : forall r, RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = TLeaf) r -> ElimRow r.
  Proof. intros r h. exact h. Qed.
  Lemma elim_row_self : RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = TLeaf) t_ROW_ELIM.
  Proof. intros cap h. exact h. Qed.
  Lemma pair_fst_fork : forall a b, pair_fst_m (TFork a b) = a.
  Proof. intros a b. reflexivity. Qed.
  Lemma pair_snd_fork : forall a b, pair_snd_m (TFork a b) = b.
  Proof. intros a b. reflexivity. Qed.
  Lemma row_has_fork : forall hd tl x, row_has_m (TFork hd tl) x = selT (tree_eq_m hd x) tTrue (row_has_m tl x).
  Proof. intros hd tl x. reflexivity. Qed.
  Lemma row_has_leaf_ne : forall x, row_has_m TLeaf x <> tTrue.
  Proof. intros x h. discriminate h. Qed.
  Lemma row_has_stem_ne : forall s x, row_has_m (TStem s) x <> tTrue.
  Proof. intros s x h. discriminate h. Qed.
  Lemma row_has_allowed : forall row larger cap,
    row_subset_m row larger = tTrue -> row_has_m row cap = tTrue -> row_has_m larger cap = tTrue.
  Proof. intros row larger cap h1 h2. exact (MinSound.row_has_allowed h1 h2). Qed.
  Lemma row_policy_iff : forall P row, RowPolicy P row <-> (forall cap, row_has_m row cap = tTrue -> P cap).
  Proof. intros P row. split; exact (fun h => h). Qed.
  Lemma import_path_ind : forall (Q : Tree -> Tree -> Prop),
    (forall c, Q c c) ->
    (forall row deps T v pf dep dst,
      row_has_m deps dep = tTrue -> ImportPath dep dst -> Q dep dst ->
      Q (TFork row (TFork deps (TFork T (TFork v pf)))) dst) ->
    forall c dst, ImportPath c dst -> Q c dst.
  Proof. intros Q h1 h2 c dst p. induction p; [exact (h1 _) | exact (h2 _ _ _ _ _ _ _ edge p IHp)]. Qed.
  Lemma import_path_cases : forall row deps T v pf dst,
    ImportPath (TFork row (TFork deps (TFork T (TFork v pf)))) dst ->
    TFork row (TFork deps (TFork T (TFork v pf))) = dst \/
      exists dep, row_has_m deps dep = tTrue /\ ImportPath dep dst.
  Proof. intros row deps T v pf dst p. inversion p as [| ? ? ? ? ? dep ? hedge hpath]; subst; [left; reflexivity | right; exists dep; exact (conj hedge hpath)]. Qed.
  Lemma import_path_step : forall row deps T v pf dep dst,
    row_has_m deps dep = tTrue -> ImportPath dep dst ->
    ImportPath (TFork row (TFork deps (TFork T (TFork v pf)))) dst.
  Proof. intros row deps T v pf dep dst edge p. exact (PathStep edge p). Qed.
  Lemma evals_id : forall x, EvalsTo t_id_comb x x.
  Proof. exact evals_I. Qed.
  Lemma compose_def : forall f g, compose_m f g = TFork (TStem (TFork TLeaf f)) g.
  Proof. intros f g. reflexivity. Qed.
  Lemma delayed_l2 : forall P c, EvalsTo (delayed_c1 P) c (delayed_m P c).
  Proof. exact MinLift.delayed_l2. Qed.
  Lemma delayed_def : forall P c, delayed_m P c = TFork (TStem (TFork TLeaf P)) (TFork TLeaf c).
  Proof. intros P c. reflexivity. Qed.
  Lemma Data_l1 : forall P, EvalsTo t_Data P (Data_m P).
  Proof. exact Data_l1. Qed.
  Lemma Data_def : forall P, Data_m P = compose_m (tree_eq_c1 tTrue) P.
  Proof. intro P. reflexivity. Qed.
  Lemma Pair_l1 : forall A, EvalsTo t_Pair A (Pair_c1 A).
  Proof. exact MinLift.Pair_l1. Qed.
  Lemma Pair_l2 : forall A B, EvalsTo (Pair_c1 A) B (tPair A B).
  Proof. exact MinLift.Pair_l2. Qed.
  Lemma Pi_l1 : forall A, EvalsTo t_Pi A (Pi_c1 A).
  Proof. exact MinLift.Pi_l1. Qed.
  Lemma Pi_l2 : forall A F, EvalsTo (Pi_c1 A) F (tPi A F).
  Proof. exact MinLift.Pi_l2. Qed.
  Lemma Eq_l1 : forall a, EvalsTo t_Eq a (Eq_c1 a).
  Proof. exact MinLift.Eq_l1. Qed.
  Lemma Eq_l2 : forall a b, EvalsTo (Eq_c1 a) b (tEq a b).
  Proof. exact MinLift.Eq_l2. Qed.
  Lemma tree_eq_l1 : forall x, EvalsTo t_tree_eq x (tree_eq_c1 x).
  Proof. exact MinLift.tree_eq_l1. Qed.
  Lemma tree_eq_l2 : forall x y, EvalsTo (tree_eq_c1 x) y (tree_eq_m x y).
  Proof. exact MinLift.tree_eq_l2. Qed.
  Lemma tree_eq_c1_notK : forall x y, tree_eq_c1 x <> TFork TLeaf y.
  Proof. intros x y. destruct x; discriminate. Qed.
  Lemma tree_eq_refl : forall x, tree_eq_m x x = tTrue.
  Proof. exact MinModel.tree_eq_refl. Qed.
  Lemma tree_eq_inv : forall x y, tree_eq_m x y = tTrue -> x = y.
  Proof. exact MinModel.tree_eq_inv. Qed.
  Lemma tree_total : forall x, EvalsTo t_Tree x tTrue.
  Proof. exact MinModel.tree_total. Qed.
  Lemma tySemEff_data : forall P, EffTy 0 (Data_m P) (fun v => EvalsTo (Data_m P) v tTrue).
  Proof. exact tySemEff_data. Qed.
  Lemma tySemEff_pi : forall k A F PA Q,
    EffTy k A PA ->
    (forall a, PA a -> exists B, EvalsTo F a B) ->
    (forall a B, PA a -> EvalsTo F a B -> EffTy k B (Q a)) ->
    EffTy k (tPi A F) (ForallSem PA Q).
  Proof. intros k A F PA Q hA hF hB. exact (Sequencing.tySemEff_pi hA hF hB). Qed.
  Lemma tySemEff_pair : forall k A B PA PB,
    EffTy k A PA -> EffTy k B PB ->
    EffTy k (tPair A B) (SigmaSem PA (fun _ => PB)).
  Proof.
    intros k A B PA PB hA hB. apply MinRealizability.tySemEff_sigma.
    refine {| dom := hA; family_total := fun x _ => ex_intro _ _ (evals_K _ x); fiber := fun x _ _ e => _ |}.
    rewrite (evalsTo_det _ _ _ _ e (evals_K _ x)). exact hB.
  Qed.
  Lemma sigma_elim : forall PA Q p, SigmaSem PA Q p -> exists x y, p = TFork x y /\ PA x /\ Q x y.
  Proof.
    intros PA Q p hp. destruct p as [| |x y]; try contradiction.
    exists x, y. exact (conj eq_refl hp).
  Qed.
  Lemma tEq_tySem : forall a b, EffTy 0 (tEq a b) (fun v => EvalsTo (tEq a b) v tTrue).
  Proof. exact MinProofs.tEq_tySem. Qed.
  Lemma tEq_eval_true_inv : forall a b v, EvalsTo (tEq a b) v tTrue -> a = b.
  Proof. intros a b v h. exact (proj2 (MinModel.tEq_eval_true_inv h)). Qed.
  Lemma tEmpty_absurd : forall v, SemInhabits tEmpty v -> False.
  Proof. intros v h. exact (MinModel.K_eval_false_absurd (h 0 _ MinProofs.tEmpty_tySem)). Qed.
  Lemma reaches_S_inv : forall c b x fs r,
    Reaches (MRun (TFork (TStem c) b) x fs) r ->
    Reaches (MRun c x (FS b x :: fs)) r.
  Proof. intros c b x fs r h. exact (MinModel.reaches_S_inv h). Qed.
  Lemma reaches_evals_inv : forall f x fs r,
    Reaches (MRun f x fs) r ->
    exists v, EvalsTo f x v /\ Reaches (mDeliver v fs) r.
  Proof. intros f x fs r h. exact (MinModel.reaches_evals_inv h). Qed.
  Lemma deliver_S_notK_inv : forall t b x fs r,
    (forall w, t <> TFork TLeaf w) ->
    Reaches (mDeliver t (FS b x :: fs)) r ->
    Reaches (MRun b x (FRes t :: fs)) r.
  Proof. intros t b x fs r hk h. exact (MinModel.deliver_S_notK_inv hk h). Qed.
End MinTransferEnv.

Include MakeTransfer MinTransferEnv.

Theorem minCertified : CertifiedChecker MinTree.t_check_cert.
Proof.
  constructor.
  - intros c entries ok packed. exact (check_cert_entries_sound ok packed).
  - intros P c dst ok path safe.
    exact (import_policy path (evalsTo_det _ _ _ _ (check_cert_l1 c) ok) safe).
Qed.

Theorem minTotal : TotalChecker MinTree.t_check_cert.
Proof. intro c. exists (check_cert_m c). exact (check_cert_l1 c). Qed.

Theorem chain_unit_demo {F1 F2 D1 D2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree}
    (acc1 : EvalsTo MinTree.t_check_cert
      (TFork row1 (TFork deps1 (TFork (refinesType MinTree.t_check_cert F1 D1 t_tree_eq) (TFork v1 pf1)))) tTrue)
    (acc2 : EvalsTo F1
      (TFork row2 (TFork deps2 (TFork (refinesType F1 F2 D2 t_tree_eq) (TFork v2 pf2)))) tTrue) :
    Refines MinTree.t_check_cert F2 (compose_m D1 D2) /\ CertifiedChecker F2.
Proof. exact (certified_chain minCertified sameClaimCheck_eq sameClaimCheck_eq acc1 acc2). Qed.

Print Assumptions minCertified.
Print Assumptions sameClaim_refl.
Print Assumptions sameClaim_trans.
Print Assumptions refines_refl.
Print Assumptions refines_trans.
Print Assumptions transfer_of_refines.
Print Assumptions sameClaimCheck_eq.
Print Assumptions certRowsOk_policy.
Print Assumptions sameClaim_of_certRowsOk.
Print Assumptions sameClaim_of_same_header.
Print Assumptions refines_formed.
Print Assumptions certified_transfer.
Print Assumptions certified_chain.
Print Assumptions eqComparison_formed.
Print Assumptions certified_transfer_eq.
Print Assumptions minTotal.
Print Assumptions fnTreeTree_formed.
Print Assumptions certified_transfer_param.
Print Assumptions certified_chain_param.
Print Assumptions fnTreeTree2_formed.
Print Assumptions certified_transfer_universal.
Print Assumptions chain_unit_demo.
