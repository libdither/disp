(*
  Disp Verified Core: Zero-Axiom External Refinement Witnesses (Rocq 9)
  =====================================================================
  100% constructive mirror of `core/lean/Witness.lean` (zero axioms).
  Independently verifies the 2-hop checker refinement chain grounded at locked `core/kernel.disp`:
    Hop 1 (Phase B2): `check_cert <- F_fast`   (`D = id`, `sc = tree_eq`)
    Hop 2 (Phase C1): `F_fast     <- F_batch`  (non-identity Poly monad morphism `D_batch`,
                                                `sc = same_claim_check` enforcing `(ty, val)` +
                                                transitive `ImportPath` `RowPolicy`).
*)
From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree KernelTree Lift KernelLift FastLift Spec Sem Store Model Recursors Sound Proofs Realizability Transfer WitnessTree WitnessLift.
Import KernelTree KernelLift FastLift WitnessTree WitnessLift.

Module Witness.

(* ================================================================ *)
(* 1. Hop 1: `check_cert <- F_fast` (`D = id_comb`, `sc = tree_eq`) *)
(* ================================================================ *)

Lemma cert_hop1_ok : check_cert_m WitnessTree.t_cert_hop1 = tTrue.
Proof. rewrite check_cert_f_eq. vm_compute. reflexivity. Qed.

Lemma cert_hop2_ok : check_cert_m WitnessTree.t_cert_hop2 = tTrue.
Proof. rewrite check_cert_f_eq. vm_compute. reflexivity. Qed.

Theorem hop1_accepted : EvalsTo KernelTree.t_check_cert WitnessTree.t_cert_hop1 tTrue.
Proof.
  rewrite <- cert_hop1_ok.
  exact (check_cert_l1 WitnessTree.t_cert_hop1).
Qed.

Lemma make_fast_at_kernel : make_fast_m KernelTree.t_check_cert = WitnessTree.t_F_fast.
Proof. reflexivity. Qed.

Lemma fam_hop1_eq (M : Tree) :
    fam_hop1_m M = refinesType M (make_fast_m M) t_id_comb t_tree_eq.
Proof. reflexivity. Qed.

Theorem hop1_certified :
    Refines KernelTree.t_check_cert WitnessTree.t_F_fast t_id_comb /\
    CertifiedChecker WitnessTree.t_F_fast.
Proof.
  pose proof (certified_transfer_param (mkF := make_fast_m)
    kernelCertified kernelTotal sameClaimCheck_eq
    (fun M _ => eq_rect_r (fun t => EvalsTo t_fam_hop1 M t) (fam_hop1_l1 M) (fam_hop1_eq M))
    hop1_accepted) as h.
  rewrite make_fast_at_kernel in h.
  exact h.
Qed.

Theorem F_fast_total : TotalChecker WitnessTree.t_F_fast.
Proof. intro c. exists (F_fast_m c). exact (F_fast_l1 c). Qed.

(* ================================================================ *)
(* 2. Computable `SameClaimCheck` witness for `same_claim_check`    *)
(* ================================================================ *)

Lemma row_subset_is_bool (r a : Tree) : row_subset_m r a = TLeaf \/ row_subset_m r a = TStem TLeaf.
Proof.
  induction r as [|xs _|c _ rest ih]; [left; reflexivity | right; reflexivity |].
  simpl. destruct (row_has_m a c); [exact ih | right; reflexivity | right; reflexivity].
Qed.

Lemma cert_rows_go_eq (node : Tree) :
    (forall allowed, cert_rows_go_m node TLeaf allowed = certRowsOk allowed node) /\
    (forall allowed, cert_rows_go_m node (TStem TLeaf) allowed = depsRowsOk allowed node).
Proof.
  induction node as [| xs _ | xl xr ihl ihr ihf _] using payloadInd.
  - split; intro allowed; [| reflexivity].
    simpl cert_rows_go_m. unfold certRowsOk, KernelTransferEnv.row_subset_m, KernelTransferEnv.pair_fst_m.
    simpl. reflexivity.
  - split; intro allowed; [| reflexivity].
    simpl cert_rows_go_m. unfold certRowsOk, KernelTransferEnv.row_subset_m, KernelTransferEnv.pair_fst_m.
    change (pair_fst_m (TStem xs)) with xs.
    destruct (row_subset_is_bool xs allowed) as [h|h]; rewrite h; reflexivity.
  - split; intro allowed.
    + simpl cert_rows_go_m. unfold certRowsOk, KernelTransferEnv.row_subset_m, KernelTransferEnv.pair_fst_m.
      change (pair_fst_m (TFork xl xr)) with xl.
      simpl selT.
      destruct (row_subset_m xl allowed); [| reflexivity | reflexivity].
      destruct xr as [| xrs | deps rest1]; [reflexivity | reflexivity |].
      destruct rest1 as [| r1s | ty rest2]; [reflexivity | reflexivity |].
      destruct rest2 as [| r2s | val pf]; [reflexivity | reflexivity |].
      simpl is_fork_m. simpl pair_snd_m. simpl selT.
      exact (proj2 ihf xl).
    + simpl cert_rows_go_m. simpl depsRowsOk. simpl selT.
      rewrite (proj1 ihl allowed), (proj2 ihr allowed).
      reflexivity.
Qed.

Theorem sameClaimCheck_witness : SameClaimCheck WitnessTree.t_same_claim_check.
Proof.
  intros c d [f [e1 e2]].
  rewrite (evalsTo_det _ _ _ _ e1 (same_claim_check_l1 c)) in e2.
  pose proof (evalsTo_det _ _ _ _ (same_claim_check_l2 c d) e2) as hm.
  unfold same_claim_check_m in hm.
  destruct (selT_cases hm) as [[hty hm1] | [_ hbad]]; [| discriminate hbad].
  destruct (selT_cases hm1) as [[hval hm2] | [_ hbad]]; [| discriminate hbad].
  destruct (selT_cases hm2) as [[hrow hdeps] | [_ hbad]]; [| discriminate hbad].
  unfold cert_rows_ok_m in hdeps.
  rewrite (proj1 (cert_rows_go_eq c) (pair_fst_m c)) in hdeps.
  exact (sameClaim_of_certRowsOk (tree_eq_inv _ _ hty) (tree_eq_inv _ _ hval) hrow hdeps).
Qed.

Lemma sameClaimCheck_total : TotalBinary WitnessTree.t_same_claim_check.
Proof.
  intro c. exists (same_claim_check_c1 c).
  refine (conj (same_claim_check_l1 c) (fun d => _)).
  exists (same_claim_check_m c d). exact (same_claim_check_l2 c d).
Qed.

Lemma D_batch_total : TotalChecker WitnessTree.t_D_batch.
Proof. intro c. exists (D_batch_m c). exact (D_batch_l1 c). Qed.

(* ================================================================ *)
(* 3. Hop 2: `F_fast <- F_batch` (non-identity `D_batch`, chained!) *)
(* ================================================================ *)

Theorem hop2_accepted : EvalsTo WitnessTree.t_F_fast WitnessTree.t_cert_hop2 tTrue.
Proof.
  assert (hrun : F_fast_m WitnessTree.t_cert_hop2 = tTrue).
  { unfold F_fast_m.
    change (is_fork_m WitnessTree.t_cert_hop2) with TLeaf.
    simpl selT.
    exact cert_hop2_ok. }
  rewrite <- hrun.
  exact (F_fast_l1 WitnessTree.t_cert_hop2).
Qed.

Lemma make_checked_at_batch :
    make_checked_m WitnessTree.t_D_batch WitnessTree.t_same_claim_check WitnessTree.t_F_fast =
    WitnessTree.t_F_batch.
Proof. reflexivity. Qed.

Lemma fam_hop2_1_eq (D : Tree) :
    fam_hop2_1_m D = tPi (tPi t_Tree (tK (tPi t_Tree (tK t_Tree)))) (fam_hop2_2_c1 D).
Proof. reflexivity. Qed.

Lemma fam_hop2_2_eq (D sc : Tree) :
    fam_hop2_2_m D sc = tPi (tPi t_Tree (tK t_Tree)) (fam_hop2_c2 D sc).
Proof. reflexivity. Qed.

Lemma fam_hop2_eq (D sc M : Tree) :
    fam_hop2_m D sc M = refinesType M (make_checked_m D sc M) D sc.
Proof. reflexivity. Qed.

Theorem hop2_chained :
    Refines KernelTree.t_check_cert WitnessTree.t_F_batch
      (compose_m t_id_comb WitnessTree.t_D_batch) /\
    CertifiedChecker WitnessTree.t_F_batch.
Proof.
  pose proof (certified_transfer_universal (mkF := make_checked_m)
    (proj2 hop1_certified) F_fast_total D_batch_total sameClaimCheck_witness sameClaimCheck_total
    (fun D _ => eq_rect_r (fun t => EvalsTo t_fam_hop2_1 D t) (fam_hop2_1_l1 D) (fam_hop2_1_eq D))
    (fun D sc _ _ => eq_rect_r (fun t => EvalsTo (fam_hop2_2_c1 D) sc t) (fam_hop2_2_l2 D sc) (fam_hop2_2_eq D sc))
    (fun D sc M _ _ _ => eq_rect_r (fun t => EvalsTo (fam_hop2_c2 D sc) M t) (fam_hop2_l3 D sc M) (fam_hop2_eq D sc M))
    hop2_accepted) as h2.
  rewrite make_checked_at_batch in h2.
  exact (conj (refines_trans (proj1 hop1_certified) (proj1 h2)) (proj2 h2)).
Qed.

Print Assumptions hop1_accepted.
Print Assumptions hop1_certified.
Print Assumptions F_fast_total.
Print Assumptions sameClaimCheck_witness.
Print Assumptions hop2_accepted.
Print Assumptions hop2_chained.

End Witness.
