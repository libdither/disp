(*
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Theorem Specification ONLY (Rocq 9)
  =============================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `Admitted`.
  The type formers are partial applications of the exported programs.
*)
From Corelib Require Import Lists.ListDef.
From DispCore Require Export Semantics.
From DispCore Require Import Tree KernelTree KernelLift.

Definition tEq := KernelLift.Eq_c2.
Definition tSigma := KernelLift.Sigma_m.
Definition tPi := KernelLift.Pi_c2.
Definition tUniv (k : nat) := KernelLift.Universe_c1 (natToTree k).
Definition tW := KernelLift.W_c2.

Definition tPair (A B : Tree) : Tree := tSigma A (TFork TLeaf B).
Definition tFn   (A B : Tree) : Tree := tPi    A (TFork TLeaf B).

(* Standard base types are just ordinary unmarked raw tree-calculus predicates *)
Definition tAny   : Tree := KernelTree.t_Any.
Definition tEmpty : Tree := KernelTree.t_Empty.
Definition tUnit  : Tree := KernelTree.t_Unit.

(* pack_claims ends in Unit. A standalone certificate may carry one claim directly. *)
Inductive PackedClaims : list (Tree * Tree) -> Tree -> Tree -> Prop :=
  | packed_nil : PackedClaims nil KernelTree.t_Unit TLeaf
  | packed_single : forall T v, PackedClaims (cons (T, v) nil) T v
  | packed_cons : forall T v rest U w P, PackedClaims rest U w ->
      EvalsTo2 KernelTree.t_Pair T U P -> PackedClaims (cons (T, v) rest) P (TFork v w).

Module Cert.
Import KernelLift.
Definition ty (c : Tree) := pair_fst_m (pair_snd_m (pair_snd_m c)).
Definition val (c : Tree) := pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m c))).
End Cert.

(* ================================================================ *)
(* Capability rows *)
Definition RowHandler (h : Tree) : Prop := exists row, EvalsTo KernelTree.t_dispatch_row row h.

(* Master Modular Soundness Specification (`B_SPEC`)                *)
(* ================================================================ *)

Definition StackLe (h k : Tree) : Prop :=
  forall T v pf, EvalsTo4 KernelTree.t_check_eff h T v pf tTrue ->
    EvalsTo4 KernelTree.t_check_eff k T v pf tTrue.

Module Type B_SPEC.
  Parameter valid_stacks :
    RowHandler KernelTree.t_H_PURE /\
    RowHandler KernelTree.t_H_BASE /\
    RowHandler KernelTree.t_H_IND /\
    RowHandler KernelTree.t_H_DATA /\
    RowHandler KernelTree.t_H_ELIM /\
    RowHandler KernelTree.t_H_FULL /\
    RowHandler KernelTree.t_H_HYBRID /\
    RowHandler KernelTree.t_H_INTENSIONAL /\
    (forall row h, EvalsTo KernelTree.t_dispatch_row row h -> RowHandler h).

  Parameter check_eff_sound :
    forall h T v pf,
      RowHandler h ->
      EvalsTo4 KernelTree.t_check_eff h T v pf tTrue ->
      SemInhabits T v.

  Parameter no_empty :
    forall h v pf,
      RowHandler h ->
      ~ EvalsTo4 KernelTree.t_check_eff h tEmpty v pf tTrue.

  Parameter no_unit_to_empty :
    forall h f pf,
      RowHandler h ->
      ~ EvalsTo4 KernelTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue.

  Parameter no_false_eq :
    forall h v pf,
      RowHandler h ->
      ~ EvalsTo4 KernelTree.t_check_eff h
          (tEq (natToTree 0) (natToTree 1)) v pf tTrue.

  Parameter no_type_in_type :
    forall h k pf,
      RowHandler h ->
      ~ EvalsTo4 KernelTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue.

  Parameter no_inf_w :
    forall h v pf,
      RowHandler h ->
      ~ EvalsTo4 KernelTree.t_check_eff h
          (tW tUnit (TFork TLeaf tUnit)) v pf tTrue.

  Parameter no_eff_pure :
    forall h T v x,
      RowHandler h ->
      ~ EvalsTo4 KernelTree.t_check_eff h T v (tEffPure x) tTrue.

  Parameter stack_monotone :
    forall row larger h k, EvalsTo2 KernelTree.t_row_subset row larger tTrue ->
      EvalsTo KernelTree.t_dispatch_row row h -> EvalsTo KernelTree.t_dispatch_row larger k -> StackLe h k.

  Parameter check_cert_sound :
    forall row deps T v proof,
      EvalsTo KernelTree.t_B (TFork row (TFork deps (TFork T (TFork v proof)))) tTrue ->
      SemInhabits T v.
End B_SPEC.
