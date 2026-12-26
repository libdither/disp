(*
  Disp Layer 0 Semantic Specification: Stratified Effect Realizability (Rocq 9)
  =============================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `Admitted`.
  Pure Tree Calculus realizability semantics shared by every Layer 1 checker
  (`core/kernel.disp` and `core/min_kernel.disp`), independent of any checker code.
*)
From Corelib Require Import Lists.ListDef.
From DispCore Require Import Tree.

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
