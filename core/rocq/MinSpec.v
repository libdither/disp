(*
  Disp Minimal Layer 1 Reference Kernel (`core/min_kernel.disp`): Specification ONLY (Rocq 9)
  ===========================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `Admitted`.
  Standalone against Layer 0 (`Tree` + `Semantics`) with ZERO dependency on `core/kernel.disp`.
*)
From Corelib Require Import Lists.ListDef.
From DispCore Require Import Tree Semantics MinTree MinLift.

Module MinCore.

Definition tEq := MinLift.Eq_c2.
Definition tSigma := MinLift.Sigma_m.
Definition tPi := MinLift.Pi_c2.
Definition tUniv (k : nat) := MinLift.Universe_c1 (natToTree k).
Definition tW := MinLift.W_c2.

Definition tPair (A B : Tree) : Tree := tSigma A (TFork TLeaf B).
Definition tFn   (A B : Tree) : Tree := tPi    A (TFork TLeaf B).

Definition tAny   : Tree := MinTree.t_Any.
Definition tEmpty : Tree := TFork TLeaf tFalse.
Definition tUnit  : Tree := MinTree.t_Unit.

Inductive PackedClaims : list (Tree * Tree) -> Tree -> Tree -> Prop :=
  | packed_nil : PackedClaims nil MinTree.t_Unit TLeaf
  | packed_single : forall T v, PackedClaims (cons (T, v) nil) T v
  | packed_cons : forall T v rest U w P, PackedClaims rest U w ->
      EvalsTo2 MinTree.t_Pair T U P -> PackedClaims (cons (T, v) rest) P (TFork v w).

Module Cert.
Import MinLift.
Definition ty (c : Tree) := pair_fst_m (pair_snd_m (pair_snd_m c)).
Definition val (c : Tree) := pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m c))).
End Cert.

Definition RowHandler (h : Tree) : Prop := exists row, EvalsTo MinTree.t_dispatch_row row h.

Definition StackLe (h k : Tree) : Prop :=
  forall T v pf, EvalsTo4 MinTree.t_check_eff h T v pf tTrue ->
    EvalsTo4 MinTree.t_check_eff k T v pf tTrue.

Module Type MIN_B_SPEC.
  Parameter valid_rows :
    forall row h, EvalsTo MinTree.t_dispatch_row row h -> RowHandler h.

  Parameter check_eff_sound :
    forall h T v pf,
      RowHandler h -> EvalsTo4 MinTree.t_check_eff h T v pf tTrue -> SemInhabits T v.

  Parameter no_empty :
    forall h v pf, RowHandler h -> ~ EvalsTo4 MinTree.t_check_eff h tEmpty v pf tTrue.

  Parameter no_unit_to_empty :
    forall h f pf, RowHandler h -> ~ EvalsTo4 MinTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue.

  Parameter no_false_eq :
    forall h v pf, RowHandler h ->
      ~ EvalsTo4 MinTree.t_check_eff h (tEq (natToTree 0) (natToTree 1)) v pf tTrue.

  Parameter no_type_in_type :
    forall h k pf, RowHandler h -> ~ EvalsTo4 MinTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue.

  Parameter no_inf_w :
    forall h v pf, RowHandler h ->
      ~ EvalsTo4 MinTree.t_check_eff h (tW tUnit (TFork TLeaf tUnit)) v pf tTrue.

  Parameter no_eff_pure :
    forall h T v x, RowHandler h -> ~ EvalsTo4 MinTree.t_check_eff h T v (tEffPure x) tTrue.

  Parameter stack_monotone :
    forall row larger h k, EvalsTo2 MinTree.t_row_subset row larger tTrue ->
      EvalsTo MinTree.t_dispatch_row row h -> EvalsTo MinTree.t_dispatch_row larger k -> StackLe h k.

  Parameter check_cert_sound :
    forall row deps T v proof,
      EvalsTo MinTree.t_B (TFork row (TFork deps (TFork T (TFork v proof)))) tTrue ->
      SemInhabits T v.
End MIN_B_SPEC.

End MinCore.
