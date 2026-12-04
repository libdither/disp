(*
  Disp Verified Seed (`T_0`): Theorem Specification ONLY (Rocq 9)
  ===============================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `Admitted`.
  It states the exact semantic model of `seed/seed.disp`'s closed type universe
  and the exact soundness contract (`SEED_SPEC`) over the exported tree
  `SeedTree.t_seed_T0` (`seed_check_module`) and `SeedTree.t_seed_check`.

  All supporting lemmas, reverse-HOAS lifting combinators, and proofs live in
  `Proofs.v`.
*)

From DispSeed Require Import Tree SeedTree.

(* ================================================================ *)
(* Closed Seed Type Descriptors (exact match to `seed/seed.disp`)   *)
(* ================================================================ *)

Definition tAny   : Tree := TFork (natToTree 0) TLeaf.
Definition tEmpty : Tree := TFork (natToTree 1) TLeaf.
Definition tUnit  : Tree := TFork (natToTree 2) TLeaf.
Definition tBool  : Tree := TFork (natToTree 3) TLeaf.
Definition tNat   : Tree := TFork (natToTree 4) TLeaf.
Definition tTree  : Tree := TFork (natToTree 5) TLeaf.

Definition tEq    (a b : Tree)   : Tree := TFork (natToTree 6) (TFork a b).
Definition tSigma (A fam : Tree) : Tree := TFork (natToTree 7) (TFork A fam).
Definition tPi    (A fam : Tree) : Tree := TFork (natToTree 8) (TFork A fam).

Definition tPair (A B : Tree) : Tree := tSigma A (TFork TLeaf B).
Definition tFn   (A B : Tree) : Tree := tPi    A (TFork TLeaf B).

(* ================================================================ *)
(* Semantic Realizability of Closed Seed Types (strictly positive)  *)
(* ================================================================ *)

Inductive TySem : Tree -> (Tree -> Prop) -> Prop :=
  | TyAny   : TySem tAny   (fun _ => True)
  | TyEmpty : TySem tEmpty (fun _ => False)
  | TyUnit  : TySem tUnit  (fun v => v = TLeaf)
  | TyBool  : TySem tBool  (fun v => v = tTrue \/ v = tFalse)
  | TyNat   : TySem tNat   (fun v => exists n, v = natToTree n)
  | TyTree  : TySem tTree  (fun _ => True)
  | TyEq    : forall a b, TySem (tEq a b) (fun v => v = TLeaf /\ a = b)
  | TySigma : forall A fam PA (PB : Tree -> Tree -> Prop),
      TySem A PA ->
      (forall a, PA a -> exists B, EvalsTo fam a B) ->
      (forall a B, PA a -> EvalsTo fam a B -> TySem B (PB a)) ->
      TySem (tSigma A fam)
        (fun v => exists v1 v2, v = TFork v1 v2 /\ PA v1 /\ PB v1 v2)
  | TyPi    : forall A fam PA (PB : Tree -> Tree -> Prop),
      TySem A PA ->
      (forall a, PA a -> exists B, EvalsTo fam a B) ->
      (forall a B, PA a -> EvalsTo fam a B -> TySem B (PB a)) ->
      TySem (tPi A fam)
        (fun f => forall a, PA a -> exists y, EvalsTo f a y /\ PB a y).

Definition SemInhabits (T v : Tree) : Prop :=
  forall P, TySem T P -> P v.

Inductive AllInhabit : Tree -> Prop :=
  | AllNil  : AllInhabit TLeaf
  | AllCons : forall name T v rest,
      SemInhabits T v ->
      AllInhabit rest ->
      AllInhabit (TFork (TFork name (TFork T v)) rest).

(* ================================================================ *)
(* Master Soundness Specification for `SeedTree.t_seed_T0`          *)
(* ================================================================ *)

Module Type SEED_SPEC.
  (* Cut combinator `seed_as(T, f)` is extensionally identical to `f` at runtime. *)
  Parameter seed_as_identity :
    forall T f cut x v,
      EvalsTo2 SeedTree.t_seed_as T f cut ->
      (EvalsTo cut x v <-> EvalsTo f x v).

  (* Core soundness: if exported `t_seed_check` returns `true`, `v` semantically inhabits `T`. *)
  Parameter seed_check_sound :
    forall depth fuel T v,
      EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) T v tTrue ->
      SemInhabits T v.

  (* Direct consistency corollary: `Empty` is uninhabited. *)
  Parameter seed_no_empty :
    forall depth fuel v,
      ~ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) tEmpty v tTrue.

  (* Direct consistency corollary: `Unit -> Empty` is uninhabited. *)
  Parameter seed_no_unit_to_empty :
    forall depth fuel f,
      ~ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) (tFn tUnit tEmpty) f tTrue.

  (* Direct consistency corollary: `Eq(0, 1)` is uninhabited. *)
  Parameter seed_no_false_eq :
    forall depth fuel v,
      ~ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel)
          (tEq (natToTree 0) (natToTree 1)) v tTrue.

  (* Module entrypoint (`T_0`): if exported `t_seed_T0` returns `true`, every entry inhabits its type. *)
  Parameter seed_check_module_sound :
    forall depth fuel entries,
      EvalsTo3 SeedTree.t_seed_T0 (natToTree depth) (natToTree fuel) entries tTrue ->
      AllInhabit entries.
End SEED_SPEC.
