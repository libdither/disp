(*
  Disp Blessed Core (`B`): Theorem Specification ONLY (Rocq 9)
  ============================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `Admitted`.
  It states the exact semantic model of `lib_new/B.disp` — raw tree-calculus
  predicates plus the 4 stem-tagged formers (`Eq`, `Sigma`, `Pi`, `Univ`) —
  and the master soundness contract (`B_SPEC`) over the exported trees
  `KernelTree.t_B` (`b_check_module`) and `KernelTree.t_b_check`.
*)

From DispCore Require Import Tree KernelTree.

(* ================================================================ *)
(* Structured Type Formers (2 wait-forks + 3 stems)                 *)
(* ================================================================ *)

Definition tEq    (a b : Tree)   : Tree := TFork (TStem KernelTree.t_TEq_h) (TFork TLeaf (TFork a b)).
Definition tSigma (A fam : Tree) : Tree := TFork (TStem KernelTree.t_TSigma_h) (TFork TLeaf (TFork A fam)).
Definition tPi    (A fam : Tree) : Tree := TStem (TFork (natToTree 2) (TFork A fam)).
Definition tUniv  (k : nat)      : Tree := TStem (TFork (natToTree 3) (natToTree k)).
Definition tW     (A fam : Tree) : Tree := TStem (TFork (natToTree 4) (TFork A fam)).

Definition tPair (A B : Tree) : Tree := tSigma A (TFork TLeaf B).
Definition tFn   (A B : Tree) : Tree := tPi    A (TFork TLeaf B).

(* Standard base types are just ordinary unmarked raw tree-calculus predicates *)
Definition tAny   : Tree := KernelTree.t_TAny.
Definition tEmpty : Tree := KernelTree.t_TEmpty.
Definition tUnit  : Tree := KernelTree.t_TUnit.

(* Checking effect-row ordering: `r1 <= r2` pointwise on `(allow_pi, (allow_univ, allow_w))` *)
Definition tFst (t : Tree) : Tree :=
  match t with
  | TLeaf => TLeaf
  | TStem x => x
  | TFork l _ => l
  end.

Definition tSnd (t : Tree) : Tree :=
  match t with
  | TLeaf => TLeaf
  | TStem x => x
  | TFork _ r => r
  end.

Definition RowLe (r1 r2 : Tree) : Prop :=
  (tFst r1 = tTrue -> tFst r2 = tTrue) /\
  (tFst (tSnd r1) = tTrue -> tFst (tSnd r2) = tTrue) /\
  (tSnd (tSnd r1) = tTrue -> tSnd (tSnd r2) = tTrue).

(* ================================================================ *)
(* Stratified Semantic Realizability (strictly positive, cumulative)*)
(* ================================================================ *)

Inductive WSem (PA : Tree -> Prop) (PB : Tree -> Tree -> Prop) : Tree -> Prop :=
  | WSup : forall a f, PA a ->
      (forall b, PB a b -> exists y, EvalsTo f b y) ->
      (forall b y, PB a b -> EvalsTo f b y -> WSem PA PB y) ->
      WSem PA PB (TFork a f).

Inductive TySemLevel (isTy : nat -> Tree -> Prop) (lvl : nat) : Tree -> (Tree -> Prop) -> Prop :=
  | TyPred  : forall P, (forall c, P <> TStem c) ->
      (forall p, P <> TFork (TStem KernelTree.t_TEq_h) (TFork TLeaf p)) ->
      (forall p, P <> TFork (TStem KernelTree.t_TSigma_h) (TFork TLeaf p)) ->
      TySemLevel isTy lvl P (fun v => EvalsTo P v tTrue)
  | TyEq    : forall a b,
      TySemLevel isTy lvl (tEq a b) (fun v => v = TLeaf /\ a = b)
  | TySigma : forall A fam PA (PB : Tree -> Tree -> Prop),
      TySemLevel isTy lvl A PA ->
      (forall a, PA a -> exists B, EvalsTo fam a B) ->
      (forall a B, PA a -> EvalsTo fam a B -> TySemLevel isTy lvl B (PB a)) ->
      TySemLevel isTy lvl (tSigma A fam)
        (fun v => exists v1 v2, v = TFork v1 v2 /\ PA v1 /\ PB v1 v2)
  | TyPi    : forall A fam PA (PB : Tree -> Tree -> Prop),
      TySemLevel isTy lvl A PA ->
      (forall a, PA a -> exists B, EvalsTo fam a B) ->
      (forall a B, PA a -> EvalsTo fam a B -> TySemLevel isTy lvl B (PB a)) ->
      TySemLevel isTy lvl (tPi A fam)
        (fun f => forall a, PA a -> exists y, EvalsTo f a y /\ PB a y)
  | TyUniv  : forall j, j < lvl ->
      TySemLevel isTy lvl (tUniv j) (isTy j)
  | TyW     : forall A fam PA (PB : Tree -> Tree -> Prop),
      TySemLevel isTy lvl A PA ->
      (forall a, PA a -> exists B, EvalsTo fam a B) ->
      (forall a B, PA a -> EvalsTo fam a B -> TySemLevel isTy lvl B (PB a)) ->
      TySemLevel isTy lvl (tW A fam) (WSem PA PB)
  | TyExt   : forall T P Q,
      TySemLevel isTy lvl T P -> (forall v, P v <-> Q v) ->
      TySemLevel isTy lvl T Q.

Fixpoint IsTyUpto (k j : nat) (T : Tree) : Prop :=
  match k with
  | 0 => False
  | S k' => if Nat.eqb j k' then exists P, TySemLevel (IsTyUpto k') k' T P else IsTyUpto k' j T
  end.

Definition TySem (lvl : nat) (T : Tree) (P : Tree -> Prop) : Prop :=
  TySemLevel (IsTyUpto lvl) lvl T P.

Definition SemInhabits (T v : Tree) : Prop :=
  forall lvl P, TySem lvl T P -> P v.

Inductive AllInhabit : Tree -> Prop :=
  | AllNil  : AllInhabit TLeaf
  | AllCons : forall name T v rest,
      SemInhabits T v ->
      AllInhabit rest ->
      AllInhabit (TFork (TFork name (TFork T v)) rest).

(* ================================================================ *)
(* Master Soundness Specification for `KernelTree.t_B`                   *)
(* ================================================================ *)

Module Type B_SPEC.
  Parameter b_as_identity :
    forall T f cut x v,
      EvalsTo2 KernelTree.t_b_as T f cut ->
      (EvalsTo cut x v <-> EvalsTo f x v).

  Parameter b_check_sound :
    forall depth fuel T v,
      EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) T v tTrue ->
      SemInhabits T v.

  Parameter b_no_empty :
    forall depth fuel v,
      ~ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) tEmpty v tTrue.

  Parameter b_no_unit_to_empty :
    forall depth fuel f,
      ~ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) (tFn tUnit tEmpty) f tTrue.

  Parameter b_no_false_eq :
    forall depth fuel v,
      ~ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel)
          (tEq (natToTree 0) (natToTree 1)) v tTrue.

  Parameter b_no_type_in_type :
    forall depth fuel k,
      ~ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) (tUniv k) (tUniv k) tTrue.

  Parameter b_no_inf_w :
    forall depth fuel v,
      ~ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel)
          (tW tUnit (TFork TLeaf tUnit)) v tTrue.

  Parameter b_check_row_sound :
    forall row depth fuel T v,
      EvalsTo5 KernelTree.t_b_check_row row (natToTree depth) (natToTree fuel) T v tTrue ->
      SemInhabits T v.

  Parameter b_check_row_monotone :
    forall r1 r2 depth fuel T v,
      RowLe r1 r2 ->
      EvalsTo5 KernelTree.t_b_check_row r1 (natToTree depth) (natToTree fuel) T v tTrue ->
      EvalsTo5 KernelTree.t_b_check_row r2 (natToTree depth) (natToTree fuel) T v tTrue.

  Parameter b_check_module_sound :
    forall depth fuel entries,
      EvalsTo3 KernelTree.t_B (natToTree depth) (natToTree fuel) entries tTrue ->
      AllInhabit entries.
End B_SPEC.
