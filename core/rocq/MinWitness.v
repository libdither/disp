(*
  Disp Minimal Layer 1 Reference Kernel: Zero-Axiom External Refinement Witnesses (Rocq 9)
  ========================================================================================
  1:1 constructive mirror of `core/lean/MinWitness.lean` (zero axioms).
  Grounded directly at Layer 1 `core/min_kernel.disp` (`MinTree.t_check_cert`, 819 total `.disp` LOC)
  with ZERO dependency on `core/kernel.disp`!
    Hop 1: `MinTree.t_check_cert <-[id]     F_min_fast`  (O(1) structural header guard)
    Hop 2: `F_min_fast           <-[D_prod] F_prod_min`  (production-syntax Poly translator eliminating
                                                          BOTH `StepGoal` and `MemoEval` + `SameClaimCheck`)
*)
From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree Lift Semantics Sem MinTree MinLift MinFastLift MinSpec MinModel MinRecursors MinSound MinProofs MinRealizability MinTransfer MinWitnessTree MinWitnessLift.
Import MinTree MinLift MinFastLift MinCore MinWitnessTree MinWitnessLift.

Module MinWitness.

(* ================================================================ *)
(* 1. Hop 1: `MinTree.t_check_cert <- F_min_fast` (`id`, `tree_eq`) *)
(* ================================================================ *)

Lemma cert_mhop1_ok : check_cert_m MinWitnessTree.t_cert_mhop1 = tTrue.
Proof. rewrite check_cert_f_eq. vm_compute. reflexivity. Qed.

Lemma cert_mhop2_ok : check_cert_m MinWitnessTree.t_cert_mhop2 = tTrue.
Proof. rewrite check_cert_f_eq. vm_compute. reflexivity. Qed.

Theorem mhop1_accepted : EvalsTo MinTree.t_check_cert MinWitnessTree.t_cert_mhop1 tTrue.
Proof.
  rewrite <- cert_mhop1_ok.
  exact (check_cert_l1 MinWitnessTree.t_cert_mhop1).
Qed.

Lemma make_mfast_at_min : make_mfast_m MinTree.t_check_cert = MinWitnessTree.t_F_min_fast.
Proof. reflexivity. Qed.

Lemma fam_mhop1_eq (M : Tree) :
    fam_mhop1_m M = refinesType M (make_mfast_m M) t_id_comb t_tree_eq.
Proof. reflexivity. Qed.

Theorem mhop1_certified :
    Refines MinTree.t_check_cert MinWitnessTree.t_F_min_fast t_id_comb /\
    CertifiedChecker MinWitnessTree.t_F_min_fast.
Proof.
  pose proof (certified_transfer_param (mkF := make_mfast_m)
    minCertified minTotal sameClaimCheck_eq
    (fun M _ => eq_rect_r (fun t => EvalsTo t_fam_mhop1 M t) (fam_mhop1_l1 M) (fam_mhop1_eq M))
    mhop1_accepted) as h.
  rewrite make_mfast_at_min in h.
  exact h.
Qed.

Theorem F_min_fast_total : TotalChecker MinWitnessTree.t_F_min_fast.
Proof. intro c. exists (F_min_fast_m c). exact (F_min_fast_l1 c). Qed.

(* ================================================================ *)
(* 2. Computable `SameClaimCheck` witness for `msame_claim_check`   *)
(* ================================================================ *)

Lemma row_subset_is_bool (r a : Tree) : row_subset_m r a = TLeaf \/ row_subset_m r a = TStem TLeaf.
Proof.
  induction r as [|xs _|c _ rest ih]; [left; reflexivity | right; reflexivity |].
  simpl. destruct (row_has_m a c); [exact ih | right; reflexivity | right; reflexivity].
Qed.

Lemma mcert_rows_go_eq (node : Tree) :
    (forall allowed, mcert_rows_go_m node TLeaf allowed = certRowsOk allowed node) /\
    (forall allowed, mcert_rows_go_m node (TStem TLeaf) allowed = depsRowsOk allowed node).
Proof.
  induction node as [| xs _ | xl xr ihl ihr ihf _] using payloadInd.
  - split; intro allowed; [| reflexivity].
    simpl mcert_rows_go_m. unfold certRowsOk, MinTransferEnv.row_subset_m, MinTransferEnv.pair_fst_m.
    simpl. reflexivity.
  - split; intro allowed; [| reflexivity].
    simpl mcert_rows_go_m. unfold certRowsOk, MinTransferEnv.row_subset_m, MinTransferEnv.pair_fst_m.
    change (pair_fst_m (TStem xs)) with xs.
    destruct (row_subset_is_bool xs allowed) as [h|h]; rewrite h; reflexivity.
  - split; intro allowed.
    + simpl mcert_rows_go_m. unfold certRowsOk, MinTransferEnv.row_subset_m, MinTransferEnv.pair_fst_m.
      change (pair_fst_m (TFork xl xr)) with xl.
      simpl selT.
      destruct (row_subset_m xl allowed); [| reflexivity | reflexivity].
      destruct xr as [| xrs | deps rest1]; [reflexivity | reflexivity |].
      destruct rest1 as [| r1s | ty rest2]; [reflexivity | reflexivity |].
      destruct rest2 as [| r2s | val pf]; [reflexivity | reflexivity |].
      simpl is_fork_m. simpl pair_snd_m. simpl selT.
      exact (proj2 ihf xl).
    + simpl mcert_rows_go_m. simpl depsRowsOk. simpl selT.
      rewrite (proj1 ihl allowed), (proj2 ihr allowed).
      reflexivity.
Qed.

Theorem msameClaimCheck_witness : SameClaimCheck MinWitnessTree.t_msame_claim_check.
Proof.
  intros c d [f [e1 e2]].
  rewrite (evalsTo_det _ _ _ _ e1 (msame_claim_check_l1 c)) in e2.
  pose proof (evalsTo_det _ _ _ _ (msame_claim_check_l2 c d) e2) as hm.
  unfold msame_claim_check_m in hm.
  destruct (selT_cases hm) as [[hty hm1] | [_ hbad]]; [| discriminate hbad].
  destruct (selT_cases hm1) as [[hval hm2] | [_ hbad]]; [| discriminate hbad].
  destruct (selT_cases hm2) as [[hrow hdeps] | [_ hbad]]; [| discriminate hbad].
  unfold mcert_rows_ok_m in hdeps.
  rewrite (proj1 (mcert_rows_go_eq c) (pair_fst_m c)) in hdeps.
  exact (sameClaim_of_certRowsOk (tree_eq_inv _ _ hty) (tree_eq_inv _ _ hval) hrow hdeps).
Qed.

Lemma msameClaimCheck_total : TotalBinary MinWitnessTree.t_msame_claim_check.
Proof.
  intro c. exists (msame_claim_check_c1 c).
  refine (conj (msame_claim_check_l1 c) (fun d => _)).
  exists (msame_claim_check_m c d). exact (msame_claim_check_l2 c d).
Qed.

Lemma D_prod_total : TotalChecker MinWitnessTree.t_D_prod.
Proof. intro c. exists (D_prod_m c). exact (D_prod_l1 c). Qed.

(* ================================================================ *)
(* 3. Hop 2: `F_min_fast <- F_prod_min` (non-identity `D_prod`!)    *)
(* ================================================================ *)

Theorem mhop2_accepted : EvalsTo MinWitnessTree.t_F_min_fast MinWitnessTree.t_cert_mhop2 tTrue.
Proof.
  assert (hrun : F_min_fast_m MinWitnessTree.t_cert_mhop2 = tTrue).
  { unfold F_min_fast_m.
    change (is_fork_m MinWitnessTree.t_cert_mhop2) with TLeaf.
    simpl selT.
    exact cert_mhop2_ok. }
  rewrite <- hrun.
  exact (F_min_fast_l1 MinWitnessTree.t_cert_mhop2).
Qed.

Lemma make_mchecked_at_prod :
    make_mchecked_m MinWitnessTree.t_D_prod MinWitnessTree.t_msame_claim_check MinWitnessTree.t_F_min_fast =
    MinWitnessTree.t_F_prod_min.
Proof. reflexivity. Qed.

Lemma fam_mhop2_1_eq (D : Tree) :
    fam_mhop2_1_m D = tPi (tPi t_Tree (tK (tPi t_Tree (tK t_Tree)))) (fam_mhop2_2_c1 D).
Proof. reflexivity. Qed.

Lemma fam_mhop2_2_eq (D sc : Tree) :
    fam_mhop2_2_m D sc = tPi (tPi t_Tree (tK t_Tree)) (fam_mhop2_c2 D sc).
Proof. reflexivity. Qed.

Lemma fam_mhop2_eq (D sc M : Tree) :
    fam_mhop2_m D sc M = refinesType M (make_mchecked_m D sc M) D sc.
Proof. reflexivity. Qed.

Theorem mhop2_chained :
    Refines MinTree.t_check_cert MinWitnessTree.t_F_prod_min
      (compose_m t_id_comb MinWitnessTree.t_D_prod) /\
    CertifiedChecker MinWitnessTree.t_F_prod_min.
Proof.
  pose proof (certified_transfer_universal (mkF := make_mchecked_m)
    (proj2 mhop1_certified) F_min_fast_total D_prod_total msameClaimCheck_witness msameClaimCheck_total
    (fun D _ => eq_rect_r (fun t => EvalsTo t_fam_mhop2_1 D t) (fam_mhop2_1_l1 D) (fam_mhop2_1_eq D))
    (fun D sc _ _ => eq_rect_r (fun t => EvalsTo (fam_mhop2_2_c1 D) sc t) (fam_mhop2_2_l2 D sc) (fam_mhop2_2_eq D sc))
    (fun D sc M _ _ _ => eq_rect_r (fun t => EvalsTo (fam_mhop2_c2 D sc) M t) (fam_mhop2_l3 D sc M) (fam_mhop2_eq D sc M))
    mhop2_accepted) as h2.
  rewrite make_mchecked_at_prod in h2.
  exact (conj (refines_trans (proj1 mhop1_certified) (proj1 h2)) (proj2 h2)).
Qed.

Print Assumptions mhop1_accepted.
Print Assumptions mhop1_certified.
Print Assumptions F_min_fast_total.
Print Assumptions msameClaimCheck_witness.
Print Assumptions mhop2_accepted.
Print Assumptions mhop2_chained.

End MinWitness.
