(*
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Theorem Specification ONLY (Rocq 9)
  =============================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `Admitted`.
  The type formers are partial applications of the exported programs.
*)
From Corelib Require Import Lists.ListDef.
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

(* The unused continuation in eff_pure is the constant leaf function. *)
Definition tEffPure (x : Tree) : Tree :=
  TFork (TFork tFalse x) (TFork TLeaf TLeaf).

(* ================================================================ *)
(* Stratified Semantic Realizability (strictly positive, cumulative)*)
(* ================================================================ *)

Inductive WSem (PA : Tree -> Prop) (PB : Tree -> Tree -> Prop) : Tree -> Prop :=
  | WSup : forall a f, PA a ->
      (forall b, PB a b -> exists y, EvalsTo f b y) ->
      (forall b y, PB a b -> EvalsTo f b y -> WSem PA PB y) ->
      WSem PA PB (TFork a f).

Definition tEffOp (op k : Tree) := TFork (TFork tTrue op) k.
Definition IsEffOp (r : Tree) := exists op k, r = tEffOp op k.
Definition tTyForall (A F f : Tree) := TFork TLeaf (TFork A (TFork F f)).
Definition tTyInUniv (j : nat) (X : Tree) := TFork (natToTree 1) (TFork (natToTree j) X).
Definition tTyInW (A B w : Tree) := TFork (natToTree 2) (TFork A (TFork B w)).

Definition ForallSem (PA : Tree -> Prop) (Q : Tree -> Tree -> Prop) (f : Tree) :=
  forall a, PA a -> exists y, EvalsTo f a y /\ Q a y.

(* A positive answer witnesses termination. Every result must have a meaning,
   without deciding whether an arbitrary computation will return. *)
Inductive TySemEff (lower : nat -> Tree -> Prop) (lvl : nat) : Tree -> (Tree -> Prop) -> Prop :=
  | TyEff : forall T (P : Tree -> Prop),
      (forall v, P v -> exists r, EvalsTo T v r) ->
      (forall v r, EvalsTo T v r -> EffSem lower lvl r (P v)) ->
      TySemEff lower lvl T P
with EffSem (lower : nat -> Tree -> Prop) (lvl : nat) : Tree -> Prop -> Prop :=
  | pure_t : forall P : Prop, P -> EffSem lower lvl tTrue P
  | eff_t : forall P : Prop, P -> EffSem lower lvl (tEffPure tTrue) P
  | other : forall r P, r <> tTrue -> r <> tEffPure tTrue -> ~ IsEffOp r -> ~ P ->
      EffSem lower lvl r P
  | step_op : forall op k (H P : Prop), OpSem lower lvl op H ->
      (P -> H) -> (P -> exists r, EvalsTo k tTrue r) ->
      (H -> forall r, EvalsTo k tTrue r -> EffSem lower lvl r P) ->
      EffSem lower lvl (tEffOp op k) P
with OpSem (lower : nat -> Tree -> Prop) (lvl : nat) : Tree -> Prop -> Prop :=
  | op_forall : forall A F f PA Q,
      TySemEff lower lvl A PA ->
      (forall a, PA a -> exists B, EvalsTo F a B) ->
      (forall a B, PA a -> EvalsTo F a B -> TySemEff lower lvl B (Q a)) ->
      OpSem lower lvl (tTyForall A F f) (ForallSem PA Q f)
  | op_univ : forall j X, j < lvl -> OpSem lower lvl (tTyInUniv j X) (lower j X)
  | op_w : forall A B w PA Q,
      TySemEff lower lvl A PA ->
      (forall a, PA a -> exists T, EvalsTo B a T) ->
      (forall a T, PA a -> EvalsTo B a T -> TySemEff lower lvl T (Q a)) ->
      OpSem lower lvl (tTyInW A B w) (WSem PA Q w).

Fixpoint EffTyUpto (k j : nat) (T : Tree) : Prop :=
  match k with
  | 0 => False
  | S n => if Nat.eqb j n then exists P, TySemEff (EffTyUpto n) n T P else EffTyUpto n j T
  end.

Definition EffTy (k : nat) := TySemEff (EffTyUpto k) k.

Definition TySem := EffTy.

Definition SemInhabits (T v : Tree) : Prop :=
  forall lvl P, EffTy lvl T P -> P v.

Fixpoint AllInhabit (entries : list (Tree * Tree)) : Prop :=
  match entries with
  | nil => True
  | cons (T, v) rest => SemInhabits T v /\ AllInhabit rest
  end.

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
