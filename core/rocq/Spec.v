(*
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Theorem Specification ONLY (Rocq 9)
  =============================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `Admitted`.
  It states the exact semantic model of `core/kernel.disp` — where every type is a callable
  tree-calculus program `T(v) -> Bool | Eff(Bool)` with 5 wait-closure formers (`Eq`, `Sigma`,
  `Pi`, `Universe`, `W`, only the last 3 performing floor effects) — and the master modular
  soundness contract (`B_SPEC`) over `KernelTree.t_check_eff`, `KernelTree.t_B`
  (`check_module_eff`), and the independently composable effect handlers (`h_pure`, `h_pi`,
  `h_univ`, `h_ind`, `h_w`, `h_w_data`, `h_tree_rec`, `h_w_rec` over `h_fail`).
*)

From DispCore Require Import Tree KernelTree.

(* ================================================================ *)
(* Structured Type Formers (5 callable wait-closures)               *)
(* ================================================================ *)

Definition tEq    (a b : Tree)   : Tree := TFork (TStem KernelTree.t_Eq_h)    (TFork TLeaf (TFork a b)).
Definition tSigma (A fam : Tree) : Tree := TFork (TStem KernelTree.t_Sigma_h) (TFork TLeaf (TFork A fam)).
Definition tPi    (A fam : Tree) : Tree := TFork (TStem KernelTree.t_Pi_h)    (TFork TLeaf (TFork A fam)).
Definition tUniv  (k : nat)      : Tree := TFork (TStem KernelTree.t_Univ_h)  (TFork TLeaf (natToTree k)).
Definition tW     (A fam : Tree) : Tree := TFork (TStem KernelTree.t_W_h)     (TFork TLeaf (TFork A fam)).

Definition tPair (A B : Tree) : Tree := tSigma A (TFork TLeaf B).
Definition tFn   (A B : Tree) : Tree := tPi    A (TFork TLeaf B).

(* Standard base types are just ordinary unmarked raw tree-calculus predicates *)
Definition tAny   : Tree := KernelTree.t_Any.
Definition tEmpty : Tree := KernelTree.t_Empty.
Definition tUnit  : Tree := KernelTree.t_Unit.

(* Algebraic effect `eff_pure(x) = pair(0, x)` *)
Definition tEffPure (x : Tree) : Tree := TFork TLeaf x.

(* ================================================================ *)
(* Stratified Semantic Realizability (strictly positive, cumulative)*)
(* ================================================================ *)

Inductive WSem (PA : Tree -> Prop) (PB : Tree -> Tree -> Prop) : Tree -> Prop :=
  | WSup : forall a f, PA a ->
      (forall b, PB a b -> exists y, EvalsTo f b y) ->
      (forall b y, PB a b -> EvalsTo f b y -> WSem PA PB y) ->
      WSem PA PB (TFork a f).

Definition IsPredShape (P : Tree) : Prop :=
  (forall p, P <> TFork (TStem KernelTree.t_Eq_h)    (TFork TLeaf p)) /\
  (forall p, P <> TFork (TStem KernelTree.t_Sigma_h) (TFork TLeaf p)) /\
  (forall p, P <> TFork (TStem KernelTree.t_Pi_h)    (TFork TLeaf p)) /\
  (forall p, P <> TFork (TStem KernelTree.t_Univ_h)  (TFork TLeaf p)) /\
  (forall p, P <> TFork (TStem KernelTree.t_W_h)     (TFork TLeaf p)).

Inductive TySemLevel (isTy : nat -> Tree -> Prop) (lvl : nat) : Tree -> (Tree -> Prop) -> Prop :=
  | TyPred  : forall P, IsPredShape P ->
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

(* Module entries: `List(pair(name, pair(T, v)))` (separate from untrusted proofs) *)
Inductive AllInhabit : Tree -> Prop :=
  | AllInhabitNil  : AllInhabit TLeaf
  | AllInhabitCons : forall name T v rest,
      SemInhabits T v ->
      AllInhabit rest ->
      AllInhabit (TFork (TFork name (TFork T v)) rest).

(* ================================================================ *)
(* Composable Handler Stacks (`ValidStack`)                         *)
(* ================================================================ *)

Inductive ValidStack : Tree -> Prop :=
  | VSFail : ValidStack KernelTree.t_h_fail
  | VSPure : forall h h', ValidStack h -> EvalsTo KernelTree.t_h_pure h h' -> ValidStack h'
  | VSPi   : forall h h', ValidStack h -> EvalsTo KernelTree.t_h_pi   h h' -> ValidStack h'
  | VSUniv : forall h h', ValidStack h -> EvalsTo KernelTree.t_h_univ h h' -> ValidStack h'
  | VSInd  : forall h h', ValidStack h -> EvalsTo KernelTree.t_h_ind  h h' -> ValidStack h'
  | VSW    : forall h h', ValidStack h -> EvalsTo KernelTree.t_h_w    h h' -> ValidStack h'
  | VSTreeRec : forall h h', ValidStack h -> EvalsTo KernelTree.t_h_tree_rec h h' -> ValidStack h'
  | VSWRec : forall h h', ValidStack h -> EvalsTo KernelTree.t_h_w_rec h h' -> ValidStack h'
  | VSWData : forall h h', ValidStack h -> EvalsTo KernelTree.t_h_w_data h h' -> ValidStack h'.

(* ================================================================ *)
(* Master Modular Soundness Specification (`B_SPEC`)                *)
(* ================================================================ *)

Definition StackLe (h k : Tree) : Prop :=
  forall T v pf, EvalsTo4 KernelTree.t_check_eff h T v pf tTrue ->
    EvalsTo4 KernelTree.t_check_eff k T v pf tTrue.

Module Type B_SPEC.
  Parameter b_as_identity :
    forall T f cut x v,
      EvalsTo2 KernelTree.t_b_as T f cut ->
      (EvalsTo cut x v <-> EvalsTo f x v).

  Parameter valid_stacks :
    ValidStack KernelTree.t_H_PURE /\
    ValidStack KernelTree.t_H_BASE /\
    ValidStack KernelTree.t_H_IND /\
    ValidStack KernelTree.t_H_DATA /\
    ValidStack KernelTree.t_H_ELIM /\
    ValidStack KernelTree.t_H_FULL /\
    ValidStack KernelTree.t_H_HYBRID /\
    (forall row h, EvalsTo KernelTree.t_stack_of_row row h -> ValidStack h).

  Parameter check_eff_sound :
    forall h T v pf,
      ValidStack h ->
      EvalsTo4 KernelTree.t_check_eff h T v pf tTrue ->
      SemInhabits T v.

  Parameter no_empty :
    forall h v pf,
      ValidStack h ->
      ~ EvalsTo4 KernelTree.t_check_eff h tEmpty v pf tTrue.

  Parameter no_unit_to_empty :
    forall h f pf,
      ValidStack h ->
      ~ EvalsTo4 KernelTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue.

  Parameter no_false_eq :
    forall h v pf,
      ValidStack h ->
      ~ EvalsTo4 KernelTree.t_check_eff h
          (tEq (natToTree 0) (natToTree 1)) v pf tTrue.

  Parameter no_type_in_type :
    forall h k pf,
      ValidStack h ->
      ~ EvalsTo4 KernelTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue.

  Parameter no_inf_w :
    forall h v pf,
      ValidStack h ->
      ~ EvalsTo4 KernelTree.t_check_eff h
          (tW tUnit (TFork TLeaf tUnit)) v pf tTrue.

  Parameter no_eff_pure :
    forall h T v x,
      ValidStack h ->
      ~ EvalsTo4 KernelTree.t_check_eff h T v (tEffPure x) tTrue.

  Parameter stack_monotone :
    StackLe KernelTree.t_H_PURE KernelTree.t_H_BASE /\
    StackLe KernelTree.t_H_BASE KernelTree.t_H_IND /\
    StackLe KernelTree.t_H_IND KernelTree.t_H_FULL /\
    StackLe KernelTree.t_H_BASE KernelTree.t_H_DATA /\
    StackLe KernelTree.t_H_DATA KernelTree.t_H_ELIM /\
    StackLe KernelTree.t_H_DATA KernelTree.t_H_FULL /\
    StackLe KernelTree.t_H_FULL KernelTree.t_H_HYBRID /\
    StackLe KernelTree.t_H_ELIM KernelTree.t_H_HYBRID.

  Parameter check_module_eff_sound :
    forall h entries proofs,
      ValidStack h ->
      EvalsTo3 KernelTree.t_B h entries proofs tTrue ->
      AllInhabit entries.
  Parameter check_mod_sound :
    forall row imports entries proofs,
      EvalsTo KernelTree.t_check_mod (TFork row (TFork imports (TFork entries proofs))) tTrue ->
      AllInhabit entries.
End B_SPEC.
