From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Store Model Proofs StoreReplay Replay Realizability Transfer FlatTree FlatLift Paired Handlers.
Import KernelTree KernelLift Sequencing.

Theorem paired_imports : ImportsAgree exportedReplay flat.
Proof. intros x y h ty v. exact (r_Ty_assume_verified_m h (same ty) (same v)). Qed.
Theorem paired_handlers : HandlersAgree exportedReplay flat.
Proof.
  intros row code code' g g' h x y hx n rest.
  exact (r_dispatch_row_m (same row) (useHandler h) (pack (pack hx (same n)) (same rest))).
Qed.
Theorem store_replay c r : EvalsTo KernelTree.t_check_cert c r <-> EvalsTo FlatTree.t_check_cert c r.
Proof. exact (replay_of_agreement paired_handlers paired_imports c r). Qed.

(* Identity translation preserves the entire tree, including all dependency rows. *)
Definition Transfer (c : Tree) : Prop :=
  exists d, EvalsTo t_id_comb c d /\ c = d /\ EvalsTo t_check_cert d tTrue /\
    (forall entries, PackedClaims entries (Cert.ty c) (Cert.val c) -> AllInhabit entries) /\
    (forall P dst, ImportPath c dst -> RowPolicy P (pair_fst_m c) -> RowPolicy P (pair_fst_m dst)).

Local Lemma transfer {c} (ok : EvalsTo t_check_cert c tTrue) : Transfer c.
Proof.
  exists c. split; [exact (evals_I c) | ]. split; [reflexivity | ]. split; [exact ok | ].
  split.
  - intros entries packed. exact (check_cert_entries_sound ok packed).
  - intros P dst path. exact (import_policy path (evalsTo_det _ _ _ _ (check_cert_l1 c) ok)).
Qed.

Theorem flat_transfer {c} (ok : EvalsTo FlatTree.t_check_cert c tTrue) : Transfer c.
Proof. exact (transfer (proj2 (store_replay c tTrue) ok)). Qed.

(* The closed claim compares the two actual results on each raw tree. *)
Definition comparison : Tree :=
  TFork (TStem (TFork (TStem (TFork TLeaf t_Eq)) FlatTree.t_check_cert)) t_check_cert.

Definition verdict (c : Tree) := tEq (FlatLift.check_cert_m c) (check_cert_m c).

Local Lemma compare_at (c : Tree) : EvalsTo comparison c (verdict c).
Proof.
  exact (evals_S (evals_S (evals_K _ _) (FlatLift.check_cert_l1 c) (Eq_l1 _))
    (check_cert_l1 c) (Eq_l2 _ _)).
Qed.

Theorem comparison_formed : EffTy 0 (tPi t_Tree comparison)
    (ForallSem (fun c => EvalsTo t_Tree c tTrue) (fun c y => EvalsTo (verdict c) y tTrue)).
Proof.
  refine (tySemEff_pi (tySemEff_bool (T := t_Tree)
    (fun x _ e => or_introl (evalsTo_det _ _ _ _ e (tree_total x)))) _ _).
  - intros c _. eexists. exact (compare_at c).
  - intros c B _ e. rewrite (evalsTo_det _ _ _ _ e (compare_at c)). exact (tEq_tySem _ _).
Qed.

(* This route requires a checked proof of the comparison. It does not use store_replay. *)
Theorem certified_transfer {row deps v pf c}
    (accepted : EvalsTo t_B (TFork row (TFork deps (TFork (tPi t_Tree comparison) (TFork v pf)))) tTrue)
    (ok : EvalsTo FlatTree.t_check_cert c tTrue) : Transfer c.
Proof.
  destruct (Transfer.certified_transfer_eq kernelCertified FlatLift.check_cert_l1 check_cert_l1 accepted) as [hr _].
  destruct (hr c ok) as [d [hd [hM _]]].
  rewrite (evalsTo_det _ _ _ _ hd (evals_I c)) in hM.
  exact (transfer hM).
Qed.

Theorem flat_certified_of_refines {row deps v pf}
    (accepted : EvalsTo t_B
      (TFork row (TFork deps (TFork (refinesType t_check_cert FlatTree.t_check_cert t_id_comb t_tree_eq) (TFork v pf)))) tTrue) :
    CertifiedChecker FlatTree.t_check_cert.
Proof. exact (proj2 (Transfer.certified_transfer kernelCertified sameClaimCheck_eq accepted)). Qed.

Print Assumptions r_passed_m.
Print Assumptions paired_imports.
Print Assumptions paired_handlers.
Print Assumptions store_replay.
Print Assumptions flat_transfer.
Print Assumptions comparison_formed.
Print Assumptions certified_transfer.
Print Assumptions flat_certified_of_refines.
