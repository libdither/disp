(*
  Disp Verified Seed (`T_0`): step-indexed reading of the type codes (Rocq 9)
  ==========================================================================
  `TySem` (in `Spec.v`) only speaks about well-formed type codes. The checker never
  asks whether a code is well formed, so its soundness proof needs a reading that is
  defined for EVERY tree. `BLo n` ("checked at level `n`") and `BUp n` ("assumed at
  level `n`") are that reading, by recursion on a level instead of on the code:

    BLo n T ⊆ P ⊆ BUp n T      whenever `TySem T P`      (`bridge`)

  A `Pi` checked at level `n+1` takes arguments assumed at level `n` and returns results
  checked at level `n`; an assumed `Pi` is the mirror image. On well-formed types
  (`TySemE T P`, tags 0..8), `BLo n T` and `BUp n T` both coincide with `P` at every
  level, so abstract inhabitants (`LHas`) of a `TType` variable (`LType`, tag 9) are
  exact across all fuel levels.
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano.
From DispSeed Require Import Tree SeedTree Spec.

Definition tType : Tree := TFork (natToTree 9) TLeaf.

(* `TySem` closed under extensional equivalence (keeps the Rocq proof axiom-free). *)
Inductive TySemE : Tree -> (Tree -> Prop) -> Prop :=
  | TyEAny : TySemE tAny (fun _ => True)
  | TyEEmpty : TySemE tEmpty (fun _ => False)
  | TyEUnit : TySemE tUnit (fun v => v = TLeaf)
  | TyEBool : TySemE tBool (fun v => v = tTrue \/ v = tFalse)
  | TyENat : TySemE tNat (fun v => exists n, v = natToTree n)
  | TyETree : TySemE tTree (fun _ => True)
  | TyEEq : forall a b, TySemE (tEq a b) (fun v => v = TLeaf /\ a = b)
  | TyESigma : forall A fam (PA : Tree -> Prop) (PB : Tree -> Tree -> Prop),
      TySemE A PA ->
      (forall a, PA a -> exists B, EvalsTo fam a B) ->
      (forall a B, PA a -> EvalsTo fam a B -> TySemE B (PB a)) ->
      TySemE (tSigma A fam) (fun v => exists v1 v2, v = TFork v1 v2 /\ PA v1 /\ PB v1 v2)
  | TyEPi : forall A fam (PA : Tree -> Prop) (PB : Tree -> Tree -> Prop),
      TySemE A PA ->
      (forall a, PA a -> exists B, EvalsTo fam a B) ->
      (forall a B, PA a -> EvalsTo fam a B -> TySemE B (PB a)) ->
      TySemE (tPi A fam) (fun f => forall a, PA a -> exists y, EvalsTo f a y /\ PB a y)
  | TyEEquiv : forall T (P Q : Tree -> Prop),
      TySemE T P -> (forall v, P v <-> Q v) -> TySemE T Q.

Lemma tySem_to_E : forall T P, TySem T P -> TySemE T P.
Proof.
  intros T P h.
  induction h as [ | | | | | | a b
    | A fam PA PB hA IHA hex hB IHB | A fam PA PB hA IHA hex hB IHB ].
  - exact TyEAny.
  - exact TyEEmpty.
  - exact TyEUnit.
  - exact TyEBool.
  - exact TyENat.
  - exact TyETree.
  - exact (TyEEq a b).
  - exact (TyESigma A fam PA PB IHA hex IHB).
  - exact (TyEPi A fam PA PB IHA hex IHB).
Qed.

(* A type code, by its tag. *)
Inductive TyK : Type :=
  | KAny | KEmpty | KUnit | KBool | KNat | KTree
  | KEq (a b : Tree)
  | KSigma (A F : Tree)
  | KPi (A F : Tree)
  | KType0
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
    | Some 9 => KType0
    | _ => KJunk
    end
  | _ => KJunk
  end.

Lemma no_tySemE_type0 : forall d P, TySemE (TFork (natToTree 9) d) P -> False.
Proof.
  intros d P h.
  remember (TFork (natToTree 9) d) as T eqn:e.
  induction h; try discriminate e.
  exact (IHh e).
Qed.

Lemma tySemE_nat_inv : forall d P, TySemE (TFork (natToTree 4) d) P ->
  forall v, P v -> exists m, v = natToTree m.
Proof.
  intros d P h.
  remember (TFork (natToTree 4) d) as T eqn:e.
  induction h; try discriminate e.
  - intros v hv. exact hv.
  - intros v hv. exact (IHh e v (proj2 (H v) hv)).
Qed.

Lemma tySemE_any_inv : forall P, TySemE tAny P -> forall v, P v <-> True.
Proof.
  intros P h. remember tAny as T eqn:e.
  induction h; try discriminate e.
  - intro v; split; intro; [exact I | exact I].
  - intro v; split; intro hx; [exact I | apply (proj1 (H v)); apply (proj2 (IHh e v)); exact I].
Qed.

Lemma tySemE_empty_inv : forall P, TySemE tEmpty P -> forall v, P v <-> False.
Proof.
  intros P h. remember tEmpty as T eqn:e.
  induction h; try discriminate e.
  - intro v; split; intro hx; exact hx.
  - intro v; split; intro hx; [exact (proj1 (IHh e v) (proj2 (H v) hx)) | destruct hx].
Qed.

Lemma tySemE_unit_inv : forall P, TySemE tUnit P -> forall v, P v <-> v = TLeaf.
Proof.
  intros P h. remember tUnit as T eqn:e.
  induction h; try discriminate e.
  - intro v; split; intro hx; exact hx.
  - intro v; split; intro hx;
    [exact (proj1 (IHh e v) (proj2 (H v) hx)) | exact (proj1 (H v) (proj2 (IHh e v) hx))].
Qed.

Lemma tySemE_bool_inv : forall P, TySemE tBool P -> forall v, P v <-> (v = tTrue \/ v = tFalse).
Proof.
  intros P h. remember tBool as T eqn:e.
  induction h; try discriminate e.
  - intro v; split; intro hx; exact hx.
  - intro v; split; intro hx;
    [exact (proj1 (IHh e v) (proj2 (H v) hx)) | exact (proj1 (H v) (proj2 (IHh e v) hx))].
Qed.

Lemma tySemE_nat_iff : forall P, TySemE tNat P -> forall v, P v <-> exists n, v = natToTree n.
Proof.
  intros P h. remember tNat as T eqn:e.
  induction h; try discriminate e.
  - intro v; split; intro hx; exact hx.
  - intro v; split; intro hx;
    [exact (proj1 (IHh e v) (proj2 (H v) hx)) | exact (proj1 (H v) (proj2 (IHh e v) hx))].
Qed.

Lemma tySemE_tree_inv : forall P, TySemE tTree P -> forall v, P v <-> True.
Proof.
  intros P h. remember tTree as T eqn:e.
  induction h; try discriminate e.
  - intro v; split; intro; [exact I | exact I].
  - intro v; split; intro hx; [exact I | apply (proj1 (H v)); apply (proj2 (IHh e v)); exact I].
Qed.

Lemma tySemE_eq_inv : forall a b P, TySemE (tEq a b) P -> forall v, P v <-> (v = TLeaf /\ a = b).
Proof.
  intros a b P h. remember (tEq a b) as T eqn:e.
  induction h; try discriminate e.
  - injection e as ea eb. subst a0 b0. intro v; split; intro hx; exact hx.
  - intro v; split; intro hx;
    [exact (proj1 (IHh e v) (proj2 (H v) hx)) | exact (proj1 (H v) (proj2 (IHh e v) hx))].
Qed.

Lemma tySemE_sigma_inv : forall A F P, TySemE (tSigma A F) P ->
  exists (PA : Tree -> Prop) (PB : Tree -> Tree -> Prop),
    TySemE A PA /\
    (forall a, PA a -> exists B, EvalsTo F a B) /\
    (forall a B, PA a -> EvalsTo F a B -> TySemE B (PB a)) /\
    (forall v, P v <-> exists v1 v2, v = TFork v1 v2 /\ PA v1 /\ PB v1 v2).
Proof.
  intros A F P h. remember (tSigma A F) as T eqn:e.
  induction h; try discriminate e.
  - injection e as eA eF. subst A0 fam.
    exists PA, PB. repeat split; try assumption; intro hx; exact hx.
  - destruct (IHh e) as [PA [PB [hA [htot [hB hP]]]]].
    exists PA, PB. repeat split; try assumption.
    + intro hx. exact (proj1 (hP v) (proj2 (H v) hx)).
    + intro hx. exact (proj1 (H v) (proj2 (hP v) hx)).
Qed.

Lemma tySemE_pi_inv : forall A F P, TySemE (tPi A F) P ->
  exists (PA : Tree -> Prop) (PB : Tree -> Tree -> Prop),
    TySemE A PA /\
    (forall a, PA a -> exists B, EvalsTo F a B) /\
    (forall a B, PA a -> EvalsTo F a B -> TySemE B (PB a)) /\
    (forall f, P f <-> forall a, PA a -> exists y, EvalsTo f a y /\ PB a y).
Proof.
  intros A F P h. remember (tPi A F) as T eqn:e.
  induction h; try discriminate e.
  - injection e as eA eF. subst A0 fam.
    exists PA, PB. repeat split; try assumption; intro hx; exact hx.
  - destruct (IHh e) as [PA [PB [hA [htot [hB hP]]]]].
    exists PA, PB. repeat split; try assumption.
    + intro hx. exact (proj1 (hP f) (proj2 (H f) hx)).
    + intro hx. exact (proj1 (H f) (proj2 (hP f) hx)).
Qed.

Lemma tySemE_det : forall T P, TySemE T P -> forall Q, TySemE T Q -> forall v, P v <-> Q v.
Proof.
  intros T P h1.
  induction h1 as [ | | | | | | a b
    | A fam PA PB hA IHA htot hB IHB
    | A fam PA PB hA IHA htot hB IHB
    | T P0 Q0 h0 IH0 hiff ]; intros Q h2 v.
  - pose proof (tySemE_any_inv Q h2 v) as hq. split; [intro; exact (proj2 hq I) | intro; exact I].
  - pose proof (tySemE_empty_inv Q h2 v) as hq. split; [intros [] | exact (proj1 hq)].
  - pose proof (tySemE_unit_inv Q h2 v) as hq. split; [exact (proj2 hq) | exact (proj1 hq)].
  - pose proof (tySemE_bool_inv Q h2 v) as hq. split; [exact (proj2 hq) | exact (proj1 hq)].
  - pose proof (tySemE_nat_iff Q h2 v) as hq. split; [exact (proj2 hq) | exact (proj1 hq)].
  - pose proof (tySemE_tree_inv Q h2 v) as hq. split; [intro; exact (proj2 hq I) | intro; exact I].
  - pose proof (tySemE_eq_inv a b Q h2 v) as hq. split; [exact (proj2 hq) | exact (proj1 hq)].
  - destruct (tySemE_sigma_inv A fam Q h2) as [PA' [PB' [hA' [htot' [hB' hQ]]]]].
    split; intro hv.
    + apply (proj2 (hQ v)).
      destruct hv as [v1 [v2 [ev [hp1 hp2]]]].
      assert (hp1' : PA' v1) by exact (proj1 (IHA PA' hA' v1) hp1).
      destruct (htot v1 hp1) as [B hBe].
      exists v1, v2. split; [exact ev |]. split; [exact hp1' |].
      exact (proj1 (IHB v1 B hp1 hBe (PB' v1) (hB' v1 B hp1' hBe) v2) hp2).
    + destruct (proj1 (hQ v) hv) as [v1 [v2 [ev [hp1' hp2']]]].
      assert (hp1 : PA v1) by exact (proj2 (IHA PA' hA' v1) hp1').
      destruct (htot v1 hp1) as [B hBe].
      exists v1, v2. split; [exact ev |]. split; [exact hp1 |].
      exact (proj2 (IHB v1 B hp1 hBe (PB' v1) (hB' v1 B hp1' hBe) v2) hp2').
  - destruct (tySemE_pi_inv A fam Q h2) as [PA' [PB' [hA' [htot' [hB' hQ]]]]].
    split; intro hf.
    + apply (proj2 (hQ v)). intros a hp1'.
      assert (hp1 : PA a) by exact (proj2 (IHA PA' hA' a) hp1').
      destruct (htot a hp1) as [B hBe].
      destruct (hf a hp1) as [y [hy hpb]].
      exists y. split; [exact hy |].
      exact (proj1 (IHB a B hp1 hBe (PB' a) (hB' a B hp1' hBe) y) hpb).
    + intros a hp1.
      assert (hp1' : PA' a) by exact (proj1 (IHA PA' hA' a) hp1).
      destruct (htot a hp1) as [B hBe].
      destruct (proj1 (hQ v) hf a hp1') as [y [hy hpb']].
      exists y. split; [exact hy |].
      exact (proj2 (IHB a B hp1 hBe (PB' a) (hB' a B hp1' hBe) y) hpb').
  - pose proof (IH0 Q h2 v) as h3.
    split; intro hv; [exact (proj1 h3 (proj2 (hiff v) hv)) | exact (proj1 (hiff v) (proj2 h3 hv))].
Qed.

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
  | KType0 => exists P, TySemE v P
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
  | KType0 => exists P, TySemE v P
  | KJunk => True
  end.

Fixpoint BLo (n : nat) (T v : Tree) {struct n} : Prop :=
  match n with
  | 0 => exists P, TySemE T P /\ P v
  | S n' => (exists P, TySemE T P /\ P v) \/ LoK (BLo n') (BUp n') (tyKind T) v
  end
with BUp (n : nat) (T v : Tree) {struct n} : Prop :=
  match n with
  | 0 => forall P, TySemE T P -> P v
  | S n' => (forall P, TySemE T P -> P v) /\ UpK (BLo n') (BUp n') (tyKind T) v
  end.

Lemma BLo_exact {n : nat} {T v : Tree} {P : Tree -> Prop} (hT : TySemE T P) (hv : P v) :
  BLo n T v.
Proof. destruct n; [exists P; split; assumption | left; exists P; split; assumption]. Qed.

Lemma BUp_exact {n : nat} {T v : Tree} {P : Tree -> Prop} (hT : TySemE T P) (h : BUp n T v) :
  P v.
Proof. destruct n; [exact (h P hT) | exact (proj1 h P hT)]. Qed.

Lemma BLo_of_LoK {n : nat} {T v : Tree} (h : LoK (BLo n) (BUp n) (tyKind T) v) :
  BLo (S n) T v.
Proof. right. exact h. Qed.

Lemma BUp_to_UpK {n : nat} {T v : Tree} (h : BUp (S n) T v) :
  UpK (BLo n) (BUp n) (tyKind T) v.
Proof. exact (proj2 h). Qed.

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
  - split; [intros T v h; left; exact h | intros T v h; exact (proj1 h)].
  - split; intros T v h.
    + destruct h as [hex | hlo]; [left; exact hex |].
      right. exact (LoK_mono _ _ _ _ (proj1 IHn) (proj2 IHn) _ _ hlo).
    + split; [exact (proj1 h) |].
      exact (UpK_mono _ _ _ _ (proj1 IHn) (proj2 IHn) _ _ (proj2 h)).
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

(* The step-indexed reading brackets `TySemE` at every level. *)
Lemma bridgeE : forall T P, TySemE T P ->
  forall n v, (BLo n T v -> P v) /\ (P v -> BUp n T v).
Proof.
  intros T P h.
  induction h as [ | | | | | | a b
    | A fam PA PB hA IHA hex hB IHB
    | A fam PA PB hA IHA hex hB IHB
    | T P0 Q0 h0 IH0 hiff ]; intros n v.
  - split; [intros _; exact I | intros _; destruct n;
      [intros Q hQ; exact (proj2 (tySemE_any_inv Q hQ v) I)
      | split; [intros Q hQ; exact (proj2 (tySemE_any_inv Q hQ v) I) | exact I]]].
  - split; [destruct n; [intros [Q [hQ hQv]]; exact (proj1 (tySemE_empty_inv Q hQ v) hQv)
                        | intros [[Q [hQ hQv]] | h0]; [exact (proj1 (tySemE_empty_inv Q hQ v) hQv) | exact h0]]
           | intros []].
  - split.
    + destruct n; [intros [Q [hQ hQv]]; exact (proj1 (tySemE_unit_inv Q hQ v) hQv)
                  | intros [[Q [hQ hQv]] | h0]; [exact (proj1 (tySemE_unit_inv Q hQ v) hQv) | exact h0]].
    + intro hv. destruct n; [intros Q hQ; exact (proj2 (tySemE_unit_inv Q hQ v) hv)
                            | split; [intros Q hQ; exact (proj2 (tySemE_unit_inv Q hQ v) hv) | exact hv]].
  - split.
    + destruct n; [intros [Q [hQ hQv]]; exact (proj1 (tySemE_bool_inv Q hQ v) hQv)
                  | intros [[Q [hQ hQv]] | h0]; [exact (proj1 (tySemE_bool_inv Q hQ v) hQv) | exact h0]].
    + intro hv. destruct n; [intros Q hQ; exact (proj2 (tySemE_bool_inv Q hQ v) hv)
                            | split; [intros Q hQ; exact (proj2 (tySemE_bool_inv Q hQ v) hv) | exact hv]].
  - split.
    + destruct n; [intros [Q [hQ hQv]]; exact (proj1 (tySemE_nat_iff Q hQ v) hQv)
                  | intros [[Q [hQ hQv]] | h0]; [exact (proj1 (tySemE_nat_iff Q hQ v) hQv) | exact h0]].
    + intro hv. destruct n; [intros Q hQ; exact (proj2 (tySemE_nat_iff Q hQ v) hv)
                            | split; [intros Q hQ; exact (proj2 (tySemE_nat_iff Q hQ v) hv) | exact hv]].
  - split; [intros _; exact I | intros _; destruct n;
      [intros Q hQ; exact (proj2 (tySemE_tree_inv Q hQ v) I)
      | split; [intros Q hQ; exact (proj2 (tySemE_tree_inv Q hQ v) I) | exact I]]].
  - split.
    + destruct n; [intros [Q [hQ hQv]]; exact (proj1 (tySemE_eq_inv a b Q hQ v) hQv)
                  | intros [[Q [hQ hQv]] | h0]; [exact (proj1 (tySemE_eq_inv a b Q hQ v) hQv) | exact h0]].
    + intro hv. destruct n; [intros Q hQ; exact (proj2 (tySemE_eq_inv a b Q hQ v) hv)
                            | split; [intros Q hQ; exact (proj2 (tySemE_eq_inv a b Q hQ v) hv) | exact hv]].
  - assert (hself : TySemE (tSigma A fam) (fun w => exists v1 v2, w = TFork v1 v2 /\ PA v1 /\ PB v1 v2))
      by exact (TyESigma A fam PA PB hA hex hB).
    split.
    + destruct n as [| n].
      * intros [Q [hQ hQv]]. exact (proj2 (tySemE_det _ _ hself Q hQ v) hQv).
      * intros [[Q [hQ hQv]] | h0].
        { exact (proj2 (tySemE_det _ _ hself Q hQ v) hQv). }
        change (LoK (BLo n) (BUp n) (KSigma A fam) v) in h0.
        destruct h0 as [v1 [v2 [e [h1 [B [he h2]]]]]].
        assert (hPA : PA v1) by exact (proj1 (IHA n v1) h1).
        exists v1, v2. split; [exact e |]. split; [exact hPA |].
        exact (proj1 (IHB v1 B hPA he n v2) h2).
    + intro h0. destruct n as [| n].
      * intros Q hQ. exact (proj1 (tySemE_det _ _ hself Q hQ v) h0).
      * split; [intros Q hQ; exact (proj1 (tySemE_det _ _ hself Q hQ v) h0) |].
        change (UpK (BLo n) (BUp n) (KSigma A fam) v).
        destruct h0 as [v1 [v2 [e [hPA hPB]]]].
        exists v1, v2. split; [exact e |]. split; [exact (proj2 (IHA n v1) hPA) |].
        intros B he. exact (proj2 (IHB v1 B hPA he n v2) hPB).
  - assert (hself : TySemE (tPi A fam) (fun g => forall a, PA a -> exists y, EvalsTo g a y /\ PB a y))
      by exact (TyEPi A fam PA PB hA hex hB).
    split.
    + destruct n as [| n].
      * intros [Q [hQ hQv]]. exact (proj2 (tySemE_det _ _ hself Q hQ v) hQv).
      * intros [[Q [hQ hQv]] | h0].
        { exact (proj2 (tySemE_det _ _ hself Q hQ v) hQv). }
        change (LoK (BLo n) (BUp n) (KPi A fam) v) in h0.
        intros a hPA.
        destruct (h0 a (proj2 (IHA n a) hPA)) as [B [y [h1 [h2 h3]]]].
        exists y. split; [exact h2 | exact (proj1 (IHB a B hPA h1 n y) h3)].
    + intro h0. destruct n as [| n].
      * intros Q hQ. exact (proj1 (tySemE_det _ _ hself Q hQ v) h0).
      * split; [intros Q hQ; exact (proj1 (tySemE_det _ _ hself Q hQ v) h0) |].
        change (UpK (BLo n) (BUp n) (KPi A fam) v).
        intros a ha B he.
        assert (hPA : PA a) by exact (proj1 (IHA n a) ha).
        destruct (h0 a hPA) as [y [h1 h2]].
        exists y. split; [exact h1 | exact (proj2 (IHB a B hPA he n y) h2)].
  - split.
    + intro h. exact (proj1 (hiff v) (proj1 (IH0 n v) h)).
    + intro h. exact (proj2 (IH0 n v) (proj2 (hiff v) h)).
Qed.

(* The step-indexed reading brackets `TySem` at every level. *)
Lemma bridge : forall T P, TySem T P ->
  forall n v, (BLo n T v -> P v) /\ (P v -> BUp n T v).
Proof. intros T P h. exact (bridgeE T P (tySem_to_E T P h)). Qed.

Lemma BLo_BUp : forall n T v, BLo n T v -> BUp n T v.
Proof.
  induction n as [| n IHn]; intros T v h.
  - destruct h as [P [hP hPv]]. intros Q hQ. exact (proj1 (tySemE_det _ _ hP Q hQ v) hPv).
  - destruct h as [[P [hP hPv]] | hlo].
    + exact (proj2 (bridgeE T P hP (S n) v) hPv).
    + split.
      * intros P hP. exact (proj1 (bridgeE T P hP (S n) v) (or_intror hlo)).
      * exact (LoK_UpK _ _ IHn _ _ hlo).
Qed.

Lemma BLo_type0_inv {n : nat} {d v : Tree} (h : BLo n (TFork (natToTree 9) d) v) :
  exists P, TySemE v P.
Proof.
  destruct n as [| n].
  - destruct h as [Q [hQ _]]. exfalso. exact (no_tySemE_type0 d Q hQ).
  - destruct h as [[Q [hQ _]] | hlo].
    + exfalso. exact (no_tySemE_type0 d Q hQ).
    + exact hlo.
Qed.

Lemma BLo_nat_inv {n : nat} {d v : Tree} (h : BLo (S n) (TFork (natToTree 4) d) v) :
  exists m, v = natToTree m.
Proof.
  destruct h as [[Q [hQ hQv]] | hlo].
  - exact (tySemE_nat_inv d Q hQ v hQv).
  - exact hlo.
Qed.

Lemma BLo_fam_type0 {n : nat} {A fam : Tree} {PA : Tree -> Prop}
  (hA : TySemE A PA) (hf : BLo n (tPi A (TFork TLeaf tType)) fam) :
  (forall a, PA a -> exists B, EvalsTo fam a B) /\
  (forall a B, PA a -> EvalsTo fam a B -> exists Q, TySemE B Q).
Proof.
  destruct n as [| n].
  - destruct hf as [Q [hQ _]].
    destruct (tySemE_pi_inv _ _ Q hQ) as [PA' [PB' [hA' [_ [hB' _]]]]].
    assert (hempty : forall a, ~ PA a).
    { intros a ha.
      assert (ha' : PA' a) by exact (proj1 (tySemE_det _ _ hA _ hA' a) ha).
      exact (no_tySemE_type0 TLeaf _ (hB' a tType ha' (evals_K tType a))). }
    split; [intros a ha; destruct (hempty a ha) | intros a B ha _; destruct (hempty a ha)].
  - destruct hf as [[Q [hQ _]] | hlo].
    + destruct (tySemE_pi_inv _ _ Q hQ) as [PA' [PB' [hA' [_ [hB' _]]]]].
      assert (hempty : forall a, ~ PA a).
      { intros a ha.
        assert (ha' : PA' a) by exact (proj1 (tySemE_det _ _ hA _ hA' a) ha).
        exact (no_tySemE_type0 TLeaf _ (hB' a tType ha' (evals_K tType a))). }
      split; [intros a ha; destruct (hempty a ha) | intros a B ha _; destruct (hempty a ha)].
    + change (LoK (BLo n) (BUp n) (KPi A (TFork TLeaf tType)) fam) in hlo.
      assert (hkey : forall a, PA a -> exists B, EvalsTo fam a B /\ exists Q, TySemE B Q).
      { intros a ha.
        destruct (hlo a (proj2 (bridgeE A PA hA n a) ha)) as [K0 [B [hK [hB hloB]]]].
        assert (eK : K0 = tType) by exact (evalsTo_det _ _ _ _ hK (evals_K tType a)).
        subst K0. exists B. split; [exact hB | exact (BLo_type0_inv hloB)]. }
      split.
      * intros a ha. destruct (hkey a ha) as [B [hB _]]. exists B. exact hB.
      * intros a B ha hB. destruct (hkey a ha) as [B' [hB' hQ]].
        assert (e : B' = B) by exact (evalsTo_det _ _ _ _ hB' hB). subst B'. exact hQ.
Qed.

Lemma tySemE_of_fam {A fam : Tree} {PA : Tree -> Prop}
  (hA : TySemE A PA)
  (htot : forall a, PA a -> exists B, EvalsTo fam a B)
  (hB : forall a B, PA a -> EvalsTo fam a B -> exists Q, TySemE B Q) :
  (exists P, TySemE (tSigma A fam) P) /\ (exists P, TySemE (tPi A fam) P).
Proof.
  set (PB := fun a y : Tree => exists B Q, EvalsTo fam a B /\ TySemE B Q /\ Q y).
  assert (hPB : forall a B, PA a -> EvalsTo fam a B -> TySemE B (PB a)).
  { intros a B ha hBe.
    destruct (hB a B ha hBe) as [Q hQ].
    apply (TyEEquiv B Q (PB a) hQ). intro y. split.
    - intro hy. exists B, Q. split; [exact hBe |]. split; [exact hQ | exact hy].
    - intros [B' [Q' [hBe' [hQ' hy']]]].
      assert (e : B' = B) by exact (evalsTo_det _ _ _ _ hBe' hBe). subst B'.
      exact (proj1 (tySemE_det _ _ hQ' _ hQ y) hy'). }
  split; [eexists; exact (TyESigma A fam PA PB hA htot hPB)
         | eexists; exact (TyEPi A fam PA PB hA htot hPB)].
Qed.
