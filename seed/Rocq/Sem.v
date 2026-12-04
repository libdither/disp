(*
  Disp Verified Seed (`T_0`): step-indexed reading of the type codes (Rocq 9)
  ==========================================================================
  `TySem` (in `Spec.v`) only speaks about well-formed type codes. The checker never
  asks whether a code is well formed, so its soundness proof needs a reading that is
  defined for EVERY tree. `BLo n` ("checked at level `n`") and `BUp n` ("assumed at
  level `n`") are that reading, by recursion on a level instead of on the code:

    BLo n T ⊆ P ⊆ BUp n T      whenever `TySem T P`      (`bridge`)

  A `Pi` checked at level `n+1` takes arguments assumed at level `n` and returns results
  checked at level `n`; an assumed `Pi` is the mirror image. Level 0 checks nothing and
  assumes everything.
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano.
From DispSeed Require Import Tree SeedTree Spec.

(* A type code, by its tag. *)
Inductive TyK : Type :=
  | KAny | KEmpty | KUnit | KBool | KNat | KTree
  | KEq (a b : Tree)
  | KSigma (A F : Tree)
  | KPi (A F : Tree)
  | KJunk.

Fixpoint natOfTree (t : Tree) : option nat :=
  match t with
  | TLeaf => Some 0
  | TFork TLeaf t' =>
    match natOfTree t' with
    | Some n => Some (S n)
    | None => None
    end
  | _ => None
  end.

Definition tyKind (T : Tree) : TyK :=
  match T with
  | TFork tag dat =>
    match natOfTree tag with
    | Some 0 => KAny
    | Some 1 => KEmpty
    | Some 2 => KUnit
    | Some 3 => KBool
    | Some 4 => KNat
    | Some 5 => KTree
    | Some 6 => match dat with TFork a b => KEq a b | _ => KJunk end
    | Some 7 => match dat with TFork A F => KSigma A F | _ => KJunk end
    | Some 8 => match dat with TFork A F => KPi A F | _ => KJunk end
    | _ => KJunk
    end
  | _ => KJunk
  end.

(* One level of "checked": components are read through `lo` (checked) and `up` (assumed). *)
Definition LoK (lo up : Tree -> Tree -> Prop) (k : TyK) (v : Tree) : Prop :=
  match k with
  | KAny => True
  | KEmpty => False
  | KUnit => v = TLeaf
  | KBool => v = TLeaf \/ v = TStem TLeaf
  | KNat => exists n, v = natToTree n
  | KTree => True
  | KEq a b => v = TLeaf /\ a = b
  | KSigma A F =>
    exists v1 v2, v = TFork v1 v2 /\ lo A v1 /\ exists B, EvalsTo F v1 B /\ lo B v2
  | KPi A F => forall a, up A a -> exists B y, EvalsTo F a B /\ EvalsTo v a y /\ lo B y
  | KJunk => False
  end.

(* One level of "assumed". *)
Definition UpK (lo up : Tree -> Tree -> Prop) (k : TyK) (v : Tree) : Prop :=
  match k with
  | KAny => True
  | KEmpty => False
  | KUnit => v = TLeaf
  | KBool => v = TLeaf \/ v = TStem TLeaf
  | KNat => exists n, v = natToTree n
  | KTree => True
  | KEq a b => v = TLeaf /\ a = b
  | KSigma A F =>
    exists v1 v2, v = TFork v1 v2 /\ up A v1 /\ forall B, EvalsTo F v1 B -> up B v2
  | KPi A F => forall a, lo A a -> forall B, EvalsTo F a B -> exists y, EvalsTo v a y /\ up B y
  | KJunk => True
  end.

Fixpoint BLo (n : nat) (T v : Tree) {struct n} : Prop :=
  match n with
  | 0 => False
  | S n' => LoK (BLo n') (BUp n') (tyKind T) v
  end
with BUp (n : nat) (T v : Tree) {struct n} : Prop :=
  match n with
  | 0 => True
  | S n' => UpK (BLo n') (BUp n') (tyKind T) v
  end.

Lemma BLo_succ : forall n T v, BLo (S n) T v = LoK (BLo n) (BUp n) (tyKind T) v.
Proof. reflexivity. Qed.

Lemma BUp_succ : forall n T v, BUp (S n) T v = UpK (BLo n) (BUp n) (tyKind T) v.
Proof. reflexivity. Qed.

Lemma LoK_mono : forall (lo lo' up up' : Tree -> Tree -> Prop),
  (forall T v, lo T v -> lo' T v) -> (forall T v, up' T v -> up T v) ->
  forall k v, LoK lo up k v -> LoK lo' up' k v.
Proof.
  intros lo lo' up up' hl hu k v; destruct k; simpl; try (intro h; exact h).
  - intros [v1 [v2 [e [h1 [B [he h2]]]]]].
    exists v1, v2. split; [exact e |]. split; [apply hl; exact h1 |].
    exists B. split; [exact he | apply hl; exact h2].
  - intros h a ha.
    destruct (h a (hu _ _ ha)) as [B [y [h1 [h2 h3]]]].
    exists B, y. split; [exact h1 |]. split; [exact h2 | apply hl; exact h3].
Qed.

Lemma UpK_mono : forall (lo lo' up up' : Tree -> Tree -> Prop),
  (forall T v, lo' T v -> lo T v) -> (forall T v, up T v -> up' T v) ->
  forall k v, UpK lo up k v -> UpK lo' up' k v.
Proof.
  intros lo lo' up up' hl hu k v; destruct k; simpl; try (intro h; exact h).
  - intros [v1 [v2 [e [h1 h2]]]].
    exists v1, v2. split; [exact e |]. split; [apply hu; exact h1 |].
    intros B he. apply hu. exact (h2 B he).
  - intros h a ha B he.
    destruct (h a (hl _ _ ha) B he) as [y [h1 h2]].
    exists y. split; [exact h1 | apply hu; exact h2].
Qed.

Lemma LoK_UpK : forall (lo up : Tree -> Tree -> Prop),
  (forall T v, lo T v -> up T v) ->
  forall k v, LoK lo up k v -> UpK lo up k v.
Proof.
  intros lo up hlu k v; destruct k; simpl; try (intro h; exact h).
  - intros [v1 [v2 [e [h1 [B [he h2]]]]]].
    exists v1, v2. split; [exact e |]. split; [apply hlu; exact h1 |].
    intros B' he'. rewrite <- (evalsTo_det _ _ _ _ he he'). apply hlu. exact h2.
  - intros h a ha B he.
    destruct (h a (hlu _ _ ha)) as [B' [y [h1 [h2 h3]]]].
    exists y. split; [exact h2 |].
    rewrite <- (evalsTo_det _ _ _ _ h1 he). apply hlu. exact h3.
  - intros _. exact I.
Qed.

(* One level up: more is checked, less is assumed. *)
Lemma B_step : forall n,
  (forall T v, BLo n T v -> BLo (S n) T v) /\ (forall T v, BUp (S n) T v -> BUp n T v).
Proof.
  induction n as [| n IHn].
  - split; [intros T v h; destruct h | intros T v _; exact I].
  - split; intros T v h.
    + change (LoK (BLo (S n)) (BUp (S n)) (tyKind T) v).
      change (LoK (BLo n) (BUp n) (tyKind T) v) in h.
      exact (LoK_mono _ _ _ _ (proj1 IHn) (proj2 IHn) _ _ h).
    + change (UpK (BLo n) (BUp n) (tyKind T) v).
      change (UpK (BLo (S n)) (BUp (S n)) (tyKind T) v) in h.
      exact (UpK_mono _ _ _ _ (proj1 IHn) (proj2 IHn) _ _ h).
Qed.

Lemma BLo_le : forall m n, m <= n -> forall T v, BLo m T v -> BLo n T v.
Proof.
  intros m n h; induction h as [| n h IH]; intros T v x.
  - exact x.
  - apply (proj1 (B_step n)). apply IH. exact x.
Qed.

Lemma BUp_le : forall m n, m <= n -> forall T v, BUp n T v -> BUp m T v.
Proof.
  intros m n h; induction h as [| n h IH]; intros T v x.
  - exact x.
  - apply IH. apply (proj2 (B_step n)). exact x.
Qed.

Lemma BLo_BUp : forall n T v, BLo n T v -> BUp n T v.
Proof.
  induction n as [| n IHn]; intros T v h.
  - exact I.
  - change (UpK (BLo n) (BUp n) (tyKind T) v).
    change (LoK (BLo n) (BUp n) (tyKind T) v) in h.
    exact (LoK_UpK _ _ IHn _ _ h).
Qed.

(* The step-indexed reading brackets `TySem` at every level. *)
Lemma bridge : forall T P, TySem T P ->
  forall n v, (BLo n T v -> P v) /\ (P v -> BUp n T v).
Proof.
  intros T P h.
  induction h as [ | | | | | | a b
    | A fam PA PB hA IHA hex hB IHB | A fam PA PB hA IHA hex hB IHB ]; intros n v.
  - split; [intros _; exact I | intros _; destruct n; exact I].
  - split; [destruct n; intro h; exact h | intros []].
  - split; [destruct n; intro h; [destruct h | exact h]
           | intro h; destruct n; [exact I | exact h]].
  - split; [destruct n; intro h; [destruct h | exact h]
           | intro h; destruct n; [exact I | exact h]].
  - split; [destruct n; intro h; [destruct h | exact h]
           | intro h; destruct n; [exact I | exact h]].
  - split; [intros _; exact I | intros _; destruct n; exact I].
  - split; [destruct n; intro h; [destruct h | exact h]
           | intro h; destruct n; [exact I | exact h]].
  - split.
    + destruct n as [| n]; intro h0; [destruct h0 |].
      change (LoK (BLo n) (BUp n) (KSigma A fam) v) in h0.
      destruct h0 as [v1 [v2 [e [h1 [B [he h2]]]]]].
      assert (hPA : PA v1) by exact (proj1 (IHA n v1) h1).
      exists v1, v2. split; [exact e |]. split; [exact hPA |].
      exact (proj1 (IHB v1 B hPA he n v2) h2).
    + intro h0. destruct n as [| n]; [exact I |].
      change (UpK (BLo n) (BUp n) (KSigma A fam) v).
      destruct h0 as [v1 [v2 [e [hPA hPB]]]].
      exists v1, v2. split; [exact e |]. split; [exact (proj2 (IHA n v1) hPA) |].
      intros B he. exact (proj2 (IHB v1 B hPA he n v2) hPB).
  - split.
    + destruct n as [| n]; intro h0; [destruct h0 |].
      change (LoK (BLo n) (BUp n) (KPi A fam) v) in h0.
      intros a hPA.
      destruct (h0 a (proj2 (IHA n a) hPA)) as [B [y [h1 [h2 h3]]]].
      exists y. split; [exact h2 | exact (proj1 (IHB a B hPA h1 n y) h3)].
    + intro h0. destruct n as [| n]; [exact I |].
      change (UpK (BLo n) (BUp n) (KPi A fam) v).
      intros a ha B he.
      assert (hPA : PA a) by exact (proj1 (IHA n a) ha).
      destruct (h0 a hPA) as [y [h1 h2]].
      exists y. split; [exact h1 | exact (proj2 (IHB a B hPA he n y) h2)].
Qed.
