(*
  Disp Verified Core: Parameterized Certified Transfer & Transitive Chaining (Rocq 9)
  ===================================================================================
  Instantiates `TransferCore.MakeTransfer` for locked `core/kernel.disp` (zero axioms).
*)
From Corelib Require Import Init.Prelude Lists.ListDef.
From DispCore Require Import Tree KernelTree Lift KernelLift Semantics Spec Sem Store Model Recursors Sound Proofs Realizability TransferCore.
Import KernelTree KernelLift Effects Sequencing.

Module KernelTransferEnv <: TRANSFER_ENV.
  Definition t_id_comb := KernelTree.t_id_comb.
  Definition t_tree_eq := KernelTree.t_tree_eq.
  Definition t_Pair := KernelTree.t_Pair.
  Definition t_Pi := KernelTree.t_Pi.
  Definition t_Tree := KernelTree.t_Tree.
  Definition t_Eq := KernelTree.t_Eq.
  Definition t_Data := KernelTree.t_Data.
  Definition t_ROW_ELIM := KernelTree.t_ROW_ELIM.
  Definition tEmpty := Spec.tEmpty.
  Definition pair_fst_m := KernelLift.pair_fst_m.
  Definition pair_snd_m := KernelLift.pair_snd_m.
  Definition row_has_m := KernelLift.row_has_m.
  Definition row_subset_m := KernelLift.row_subset_m.
  Definition compose_m := KernelLift.compose_m.
  Definition delayed_c1 := KernelLift.delayed_c1.
  Definition delayed_m := KernelLift.delayed_m.
  Definition Data_m := KernelLift.Data_m.
  Definition Pair_c1 := KernelLift.Pair_c1.
  Definition Pi_c1 := KernelLift.Pi_c1.
  Definition Eq_c1 := KernelLift.Eq_c1.
  Definition tPi := Spec.tPi.
  Definition tPair := Spec.tPair.
  Definition tEq := Spec.tEq.
  Definition tree_eq_c1 := KernelLift.tree_eq_c1.
  Definition tree_eq_m := KernelLift.tree_eq_m.
  Definition PackedClaims := Spec.PackedClaims.
  Definition ImportPath := Proofs.ImportPath.
  Definition RowPolicy := Proofs.RowPolicy.
  Definition ElimRow := Proofs.ElimRow.
  Definition Formed := Realizability.Formed.
  Definition ExactIn := Effects.ExactIn.
  Definition SigmaSem := Realizability.SigmaSem.

  Lemma packed_single : forall T v, PackedClaims ((T, v) :: nil) T v.
  Proof. exact Spec.packed_single. Qed.
  Lemma exact_iff : forall T v, ExactIn T v <-> (exists k, Formed k T) /\ SemInhabits T v.
  Proof. intros T v. exact Realizability.exact_iff. Qed.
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
  Proof. intros row larger cap h1 h2. exact (Sound.row_has_allowed h1 h2). Qed.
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
  Proof. exact KernelLift.delayed_l2. Qed.
  Lemma delayed_def : forall P c, delayed_m P c = TFork (TStem (TFork TLeaf P)) (TFork TLeaf c).
  Proof. intros P c. reflexivity. Qed.
  Lemma Data_l1 : forall P, EvalsTo t_Data P (Data_m P).
  Proof. exact KernelLift.Data_l1. Qed.
  Lemma Data_def : forall P, Data_m P = compose_m (tree_eq_c1 tTrue) P.
  Proof. intro P. reflexivity. Qed.
  Lemma Pair_l1 : forall A, EvalsTo t_Pair A (Pair_c1 A).
  Proof. exact KernelLift.Pair_l1. Qed.
  Lemma Pair_l2 : forall A B, EvalsTo (Pair_c1 A) B (tPair A B).
  Proof. exact KernelLift.Pair_l2. Qed.
  Lemma Pi_l1 : forall A, EvalsTo t_Pi A (Pi_c1 A).
  Proof. exact KernelLift.Pi_l1. Qed.
  Lemma Pi_l2 : forall A F, EvalsTo (Pi_c1 A) F (tPi A F).
  Proof. exact KernelLift.Pi_l2. Qed.
  Lemma Eq_l1 : forall a, EvalsTo t_Eq a (Eq_c1 a).
  Proof. exact KernelLift.Eq_l1. Qed.
  Lemma Eq_l2 : forall a b, EvalsTo (Eq_c1 a) b (tEq a b).
  Proof. exact KernelLift.Eq_l2. Qed.
  Lemma tree_eq_l1 : forall x, EvalsTo t_tree_eq x (tree_eq_c1 x).
  Proof. exact KernelLift.tree_eq_l1. Qed.
  Lemma tree_eq_l2 : forall x y, EvalsTo (tree_eq_c1 x) y (tree_eq_m x y).
  Proof. exact KernelLift.tree_eq_l2. Qed.
  Lemma tree_eq_c1_notK : forall x y, tree_eq_c1 x <> TFork TLeaf y.
  Proof. intros x y. destruct x; discriminate. Qed.
  Lemma tree_eq_refl : forall x, tree_eq_m x x = tTrue.
  Proof. exact Model.tree_eq_refl. Qed.
  Lemma tree_eq_inv : forall x y, tree_eq_m x y = tTrue -> x = y.
  Proof. exact Model.tree_eq_inv. Qed.
  Lemma tree_total : forall x, EvalsTo t_Tree x tTrue.
  Proof. exact Model.tree_total. Qed.
  Lemma tySemEff_data : forall P, EffTy 0 (Data_m P) (fun v => EvalsTo (Data_m P) v tTrue).
  Proof. exact Sequencing.tySemEff_data. Qed.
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
    intros k A B PA PB hA hB. apply Realizability.tySemEff_sigma.
    refine {| dom := hA; family_total := fun x _ => ex_intro _ _ (evals_K _ x); fiber := fun x _ _ e => _ |}.
    rewrite (evalsTo_det _ _ _ _ e (evals_K _ x)). exact hB.
  Qed.
  Lemma sigma_elim : forall PA Q p, SigmaSem PA Q p -> exists x y, p = TFork x y /\ PA x /\ Q x y.
  Proof.
    intros PA Q p hp. destruct p as [| |x y]; try contradiction.
    exists x, y. exact (conj eq_refl hp).
  Qed.
  Lemma tEq_tySem : forall a b, EffTy 0 (tEq a b) (fun v => EvalsTo (tEq a b) v tTrue).
  Proof. exact Proofs.tEq_tySem. Qed.
  Lemma tEq_eval_true_inv : forall a b v, EvalsTo (tEq a b) v tTrue -> a = b.
  Proof. intros a b v h. exact (proj2 (Model.tEq_eval_true_inv h)). Qed.
  Lemma tEmpty_absurd : forall v, SemInhabits tEmpty v -> False.
  Proof. intros v h. exact (Model.K_eval_false_absurd (h 0 _ Proofs.tEmpty_tySem)). Qed.
  Lemma reaches_S_inv : forall c b x fs r,
    Reaches (MRun (TFork (TStem c) b) x fs) r ->
    Reaches (MRun c x (FS b x :: fs)) r.
  Proof. intros c b x fs r h. exact (Model.reaches_S_inv h). Qed.
  Lemma reaches_evals_inv : forall f x fs r,
    Reaches (MRun f x fs) r ->
    exists v, EvalsTo f x v /\ Reaches (mDeliver v fs) r.
  Proof. intros f x fs r h. exact (Model.reaches_evals_inv h). Qed.
  Lemma deliver_S_notK_inv : forall t b x fs r,
    (forall w, t <> TFork TLeaf w) ->
    Reaches (mDeliver t (FS b x :: fs)) r ->
    Reaches (MRun b x (FRes t :: fs)) r.
  Proof. intros t b x fs r hk h. exact (Model.deliver_S_notK_inv hk h). Qed.
End KernelTransferEnv.

Include MakeTransfer KernelTransferEnv.

Theorem kernelCertified : CertifiedChecker KernelTree.t_check_cert.
Proof.
  constructor.
  - intros c entries ok packed. exact (check_cert_entries_sound ok packed).
  - intros P c dst ok path safe.
    exact (import_policy path (evalsTo_det _ _ _ _ (check_cert_l1 c) ok) safe).
Qed.

Theorem kernelTotal : TotalChecker KernelTree.t_check_cert.
Proof. intro c. exists (check_cert_m c). exact (check_cert_l1 c). Qed.

Theorem chain_unit_demo {F1 F2 D1 D2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree}
    (acc1 : EvalsTo KernelTree.t_check_cert
      (TFork row1 (TFork deps1 (TFork (refinesType KernelTree.t_check_cert F1 D1 t_tree_eq) (TFork v1 pf1)))) tTrue)
    (acc2 : EvalsTo F1
      (TFork row2 (TFork deps2 (TFork (refinesType F1 F2 D2 t_tree_eq) (TFork v2 pf2)))) tTrue) :
    Refines KernelTree.t_check_cert F2 (compose_m D1 D2) /\ CertifiedChecker F2.
Proof. exact (certified_chain kernelCertified sameClaimCheck_eq sameClaimCheck_eq acc1 acc2). Qed.

Print Assumptions kernelCertified.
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
Print Assumptions kernelTotal.
Print Assumptions fnTreeTree_formed.
Print Assumptions certified_transfer_param.
Print Assumptions certified_chain_param.
Print Assumptions fnTreeTree2_formed.
Print Assumptions certified_transfer_universal.
Print Assumptions chain_unit_demo.
