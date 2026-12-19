(*
  Disp Verified Seed (`T_0`): Concrete Tree Calculus & Abstract Machine (Rocq 9)
  ==============================================================================
  Self-contained (Corelib Prelude only — zero external deps, zero Admitted,
  zero axioms: every theorem is `Closed under the global context`).

  Defines the exact operational semantics of Disp's tree calculus (`Tree`,
  `Frame`, `Machine`, `mDeliver`, `mSettle`, `mRule`, `mStep`, `mAdvance`,
  `Reaches`, `EvalsTo`) together with determinism (`mAdvance_det`),
  stack-composition (`reaches_append_iff`), and the big-step reduction rules
  used by reverse-HOAS lifting in `Proofs.v`.
*)

From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef Setoids.Setoid.

Open Scope nat_scope.
Open Scope list_scope.

(* ================================================================ *)
(* Small Corelib arithmetic helpers (zero Stdlib dependency)        *)
(* ================================================================ *)

Lemma le_trans_n : forall a b c, a <= b -> b <= c -> a <= c.
Proof.
  intros a b c Hab Hbc.
  induction Hbc; [exact Hab | apply le_S; exact IHHbc].
Qed.

Lemma lt_le_trans_n : forall a b c, a < b -> b <= c -> a < c.
Proof.
  intros a b c Hab Hbc.
  exact (le_trans_n (S a) b c Hab Hbc).
Qed.

Lemma le_S_n_inv : forall a b, S a <= S b -> a <= b.
Proof.
  intros a b H.
  inversion H; subst; [apply le_n | exact (le_trans_n a (S a) b (le_S a a (le_n a)) H1)].
Qed.

Lemma le_n_S : forall a b, a <= b -> S a <= S b.
Proof.
  intros a b H.
  induction H; [apply le_n | apply le_S; exact IHle].
Qed.

Lemma not_lt_0 : forall n, ~ (n < 0).
Proof. intros n H. inversion H. Qed.

Lemma add_0_r : forall n, n + 0 = n.
Proof. induction n; simpl; [reflexivity | rewrite IHn; reflexivity]. Qed.

Lemma add_succ_r : forall a b, a + S b = S (a + b).
Proof. induction a; intros b; simpl; [reflexivity | rewrite IHa; reflexivity]. Qed.

Lemma add_comm_n : forall a b, a + b = b + a.
Proof.
  induction a; intros b; simpl.
  - symmetry. apply add_0_r.
  - rewrite IHa, add_succ_r. reflexivity.
Qed.

Lemma andb_true_iff_n : forall a b, andb a b = true <-> a = true /\ b = true.
Proof. destruct a; destruct b; simpl; split; intro H; try tauto; try discriminate. Qed.

(* ================================================================ *)
(* Concrete Tree Calculus & Abstract Machine                        *)
(* ================================================================ *)

Inductive Tree : Type :=
  | TLeaf : Tree
  | TStem : Tree -> Tree
  | TFork : Tree -> Tree -> Tree.

Definition tTrue  : Tree := TLeaf.
Definition tFalse : Tree := TStem TLeaf.

Fixpoint natToTree (n : nat) : Tree :=
  match n with
  | 0    => TLeaf
  | S n' => TFork TLeaf (natToTree n')
  end.

Definition isLeaf (t : Tree) : bool :=
  match t with TLeaf => true | _ => false end.

Definition isStem (t : Tree) : bool :=
  match t with TStem _ => true | _ => false end.

Definition isFork (t : Tree) : bool :=
  match t with TFork _ _ => true | _ => false end.

Definition kShaped (t : Tree) : bool :=
  match t with TFork TLeaf _ => true | _ => false end.

Fixpoint treeEq (a b : Tree) : bool :=
  match a, b with
  | TLeaf, TLeaf => true
  | TStem x, TStem y => treeEq x y
  | TFork x1 x2, TFork y1 y2 => andb (treeEq x1 y1) (treeEq x2 y2)
  | _, _ => false
  end.

Lemma treeEq_refl : forall t, treeEq t t = true.
Proof.
  induction t; simpl; [reflexivity | exact IHt | rewrite IHt1, IHt2; reflexivity].
Qed.

Lemma treeEq_iff : forall a b, treeEq a b = true <-> a = b.
Proof.
  induction a; destruct b; simpl; split; intro H; try reflexivity; try discriminate.
  - f_equal. apply IHa. exact H.
  - inversion H. apply treeEq_refl.
  - apply andb_true_iff_n in H. destruct H as [H1 H2].
    f_equal; [apply IHa1; exact H1 | apply IHa2; exact H2].
  - inversion H. subst. rewrite treeEq_refl, treeEq_refl. reflexivity.
Qed.

Inductive Frame : Type :=
  | FTo  : Tree -> Frame
  | FRes : Tree -> Frame
  | FS   : Tree -> Tree -> Frame
  | FFam : Tree -> Tree -> Frame.

Inductive Machine : Type :=
  | MDone : Tree -> Machine
  | MRun  : Tree -> Tree -> list Frame -> Machine.

Definition mStart (f x : Tree) : Machine := MRun f x nil.

Definition frameWeight (fr : Frame) : nat :=
  match fr with
  | FTo _  => 1
  | FRes _ => 1
  | FS _ _ | FFam _ _ => 2
  end.

Fixpoint stackWeight (st : list Frame) : nat :=
  match st with
  | nil => 0
  | fr :: rest => frameWeight fr + stackWeight rest
  end.

Fixpoint mDeliver (v : Tree) (st : list Frame) {struct st} : Machine :=
  match st with
  | nil => MDone v
  | FTo arg :: rest => MRun v arg rest
  | FRes fn :: rest => MRun fn v rest
  | FFam f x :: rest => MRun f x (FTo v :: rest)
  | FS b x :: rest =>
    match v with
    | TFork TLeaf w => mDeliver w rest
    | _ =>
      match b with
      | TFork TLeaf u => MRun v u rest
      | _ => MRun b x (FRes v :: rest)
      end
    end
  end.

Lemma mDeliver_weight_lt : forall st v f x st',
  mDeliver v st = MRun f x st' -> stackWeight st' < stackWeight st.
Proof.
  induction st as [|fr rest IH]; intros v f x st' H; cbn in H.
  - discriminate H.
  - destruct fr as [arg | fn | b a | fam arg].
    + inversion H; subst. simpl. apply le_n.
    + inversion H; subst. simpl. apply le_n.
    + destruct v as [|vc | va vw].
      * destruct b as [|bc | ba bu]; [inversion H; subst; simpl; apply le_n_S, le_n
        | inversion H; subst; simpl; apply le_n_S, le_n
        | destruct ba; inversion H; subst; simpl; [apply le_S, le_n | apply le_n_S, le_n | apply le_n_S, le_n]].
      * destruct b as [|bc | ba bu]; [inversion H; subst; simpl; apply le_n_S, le_n
        | inversion H; subst; simpl; apply le_n_S, le_n
        | destruct ba; inversion H; subst; simpl; [apply le_S, le_n | apply le_n_S, le_n | apply le_n_S, le_n]].
      * destruct va as [|vac | val var].
        -- specialize (IH vw f x st' H). simpl.
           apply le_S, le_S. exact IH.
        -- destruct b as [|bc | ba bu]; [inversion H; subst; simpl; apply le_n_S, le_n
           | inversion H; subst; simpl; apply le_n_S, le_n
           | destruct ba; inversion H; subst; simpl; [apply le_S, le_n | apply le_n_S, le_n | apply le_n_S, le_n]].
        -- destruct b as [|bc | ba bu]; [inversion H; subst; simpl; apply le_n_S, le_n
           | inversion H; subst; simpl; apply le_n_S, le_n
           | destruct ba; inversion H; subst; simpl; [apply le_S, le_n | apply le_n_S, le_n | apply le_n_S, le_n]].
    + inversion H; subst. simpl. apply le_n.
Qed.

Fixpoint mSettleFuel (n : nat) (m : Machine) : Machine :=
  match n with
  | 0 => m
  | S n' =>
    match m with
    | MDone v => MDone v
    | MRun f x st =>
      match f with
      | TLeaf     => mSettleFuel n' (mDeliver (TStem x) st)
      | TStem c   => mSettleFuel n' (mDeliver (TFork c x) st)
      | TFork _ _ => MRun f x st
      end
    end
  end.

Definition mSettle (m : Machine) : Machine :=
  match m with
  | MDone v => MDone v
  | MRun f x st => mSettleFuel (S (stackWeight st)) (MRun f x st)
  end.

Lemma mSettleFuel_done : forall n v, mSettleFuel n (MDone v) = MDone v.
Proof. destruct n; reflexivity. Qed.

Lemma mSettleFuel_sufficient : forall k n m,
  (forall f x st, m = MRun f x st -> stackWeight st < k) ->
  k <= n ->
  mSettleFuel n m = mSettleFuel k m.
Proof.
  induction k as [|k IH]; intros n m Hlt Hle.
  - destruct m as [v | f x st].
    + rewrite mSettleFuel_done. reflexivity.
    + exfalso. apply (not_lt_0 (stackWeight st)). exact (Hlt f x st eq_refl).
  - destruct n as [|n']; [inversion Hle |].
    destruct m as [v | f x st]; [reflexivity |].
    destruct f as [|c | a b]; simpl; [| | reflexivity].
    + apply IH; [| apply le_S_n_inv; exact Hle].
      intros f' x' st' Hm.
      pose proof (mDeliver_weight_lt st (TStem x) f' x' st' Hm) as Hw.
      pose proof (Hlt TLeaf x st eq_refl) as Hst.
      exact (lt_le_trans_n (stackWeight st') (stackWeight st) k Hw (le_S_n_inv _ _ Hst)).
    + apply IH; [| apply le_S_n_inv; exact Hle].
      intros f' x' st' Hm.
      pose proof (mDeliver_weight_lt st (TFork c x) f' x' st' Hm) as Hw.
      pose proof (Hlt (TStem c) x st eq_refl) as Hst.
      exact (lt_le_trans_n (stackWeight st') (stackWeight st) k Hw (le_S_n_inv _ _ Hst)).
Qed.

Lemma mSettleFuel_is_fork : forall k m f x st,
  (forall ff xx ss, m = MRun ff xx ss -> stackWeight ss < k) ->
  mSettleFuel k m = MRun f x st ->
  exists a b, f = TFork a b.
Proof.
  induction k as [|k IH]; intros m f x st Hlt Heq.
  - destruct m as [v | ff xx ss]; [simpl in Heq; discriminate |].
    exfalso. apply (not_lt_0 (stackWeight ss)). exact (Hlt ff xx ss eq_refl).
  - destruct m as [v | ff xx ss]; [simpl in Heq; discriminate |].
    destruct ff as [|c | a b]; simpl in Heq.
    + apply (IH (mDeliver (TStem xx) ss) f x st); [| exact Heq].
      intros f1 x1 s1 H1.
      pose proof (mDeliver_weight_lt ss (TStem xx) f1 x1 s1 H1) as Hw.
      pose proof (Hlt TLeaf xx ss eq_refl) as Hs.
      exact (lt_le_trans_n _ _ _ Hw (le_S_n_inv _ _ Hs)).
    + apply (IH (mDeliver (TFork c xx) ss) f x st); [| exact Heq].
      intros f1 x1 s1 H1.
      pose proof (mDeliver_weight_lt ss (TFork c xx) f1 x1 s1 H1) as Hw.
      pose proof (Hlt (TStem c) xx ss eq_refl) as Hs.
      exact (lt_le_trans_n _ _ _ Hw (le_S_n_inv _ _ Hs)).
    + inversion Heq; subst. exists a, b. reflexivity.
Qed.

Lemma mSettle_done : forall v, mSettle (MDone v) = MDone v.
Proof. reflexivity. Qed.

Lemma mSettle_fork : forall a b x st, mSettle (MRun (TFork a b) x st) = MRun (TFork a b) x st.
Proof. reflexivity. Qed.

Lemma mSettle_is_fork : forall m f x st,
  mSettle m = MRun f x st -> exists a b, f = TFork a b.
Proof.
  intros m f x st H.
  destruct m as [v | fm xm stm]; [discriminate |].
  apply (mSettleFuel_is_fork (S (stackWeight stm)) (MRun fm xm stm) f x st).
  - intros ff xx ss H1. inversion H1; subst. apply le_n.
  - exact H.
Qed.

Lemma mSettle_idem : forall m, mSettle (mSettle m) = mSettle m.
Proof.
  intro m. destruct (mSettle m) as [v | f x st] eqn:Hs; [reflexivity |].
  destruct (mSettle_is_fork m f x st Hs) as [a [b Hf]]. subst f.
  reflexivity.
Qed.

Lemma mSettle_leaf : forall x st,
  mSettle (MRun TLeaf x st) = mSettle (mDeliver (TStem x) st).
Proof.
  intros x st. simpl.
  destruct (mDeliver (TStem x) st) as [v | f' x' st'] eqn:Hm.
  - rewrite mSettleFuel_done. reflexivity.
  - pose proof (mDeliver_weight_lt st (TStem x) f' x' st' Hm) as Hw.
    apply (mSettleFuel_sufficient (S (stackWeight st')) (stackWeight st) (MRun f' x' st')).
    + intros ff xx ss H1. inversion H1; subst. apply le_n.
    + exact Hw.
Qed.

Lemma mSettle_stem : forall c x st,
  mSettle (MRun (TStem c) x st) = mSettle (mDeliver (TFork c x) st).
Proof.
  intros c x st. simpl.
  destruct (mDeliver (TFork c x) st) as [v | f' x' st'] eqn:Hm.
  - rewrite mSettleFuel_done. reflexivity.
  - pose proof (mDeliver_weight_lt st (TFork c x) f' x' st' Hm) as Hw.
    apply (mSettleFuel_sufficient (S (stackWeight st')) (stackWeight st) (MRun f' x' st')).
    + intros ff xx ss H1. inversion H1; subst. apply le_n.
    + exact Hw.
Qed.

Definition mRule (f x : Tree) (st : list Frame) : Machine :=
  match f with
  | TFork TLeaf b => mDeliver b st
  | TFork (TStem c) b =>
    match c with
    | TFork TLeaf v =>
      match v with
      | TFork TLeaf w => mDeliver w st
      | _ =>
        match b with
        | TFork TLeaf u => MRun v u st
        | _ => MRun b x (FRes v :: st)
        end
      end
    | _ => MRun c x (FS b x :: st)
    end
  | TFork (TFork l sfn) b =>
    match x with
    | TLeaf => mDeliver l st
    | TStem c => MRun sfn c st
    | TFork u v => MRun b u (FTo v :: st)
    end
  | _ => MRun f x st
  end.

Definition mStep (m : Machine) : Machine :=
  match mSettle m with
  | MDone v => MDone v
  | MRun f x st => mRule f x st
  end.

Fixpoint mAdvance (n : nat) (m : Machine) : Machine :=
  match n with
  | 0 => m
  | S n' => mAdvance n' (mStep m)
  end.

Lemma mAdvance_done : forall n v, mAdvance n (MDone v) = MDone v.
Proof. induction n; intro v; simpl; [reflexivity | apply IHn]. Qed.

Lemma mAdvance_add : forall a b m, mAdvance (a + b) m = mAdvance b (mAdvance a m).
Proof. induction a; intros b m; simpl; [reflexivity | apply IHa]. Qed.

Definition Reaches (m : Machine) (v : Tree) : Prop :=
  exists n, mAdvance n m = MDone v.

Definition EvalsTo (f x v : Tree) : Prop :=
  Reaches (mStart f x) v.

Definition EvalsTo2 (f x1 x2 v : Tree) : Prop :=
  exists r1, EvalsTo f x1 r1 /\ EvalsTo r1 x2 v.

Definition EvalsTo3 (f x1 x2 x3 v : Tree) : Prop :=
  exists r2, EvalsTo2 f x1 x2 r2 /\ EvalsTo r2 x3 v.

Definition EvalsTo4 (f x1 x2 x3 x4 v : Tree) : Prop :=
  exists r3, EvalsTo3 f x1 x2 x3 r3 /\ EvalsTo r3 x4 v.

Definition EvalsTo5 (f x1 x2 x3 x4 x5 v : Tree) : Prop :=
  exists r4, EvalsTo4 f x1 x2 x3 x4 r4 /\ EvalsTo r4 x5 v.

Lemma reaches_done : forall v, Reaches (MDone v) v.
Proof. intro v. exists 0. reflexivity. Qed.

Lemma reaches_of_step : forall m v, Reaches (mStep m) v -> Reaches m v.
Proof. intros m v [n Hn]. exists (S n). exact Hn. Qed.

Lemma reaches_iff_step : forall m v, Reaches m v <-> Reaches (mStep m) v.
Proof.
  intros m v. split; [| apply reaches_of_step].
  intros [n Hn]. destruct n as [|n'].
  - simpl in Hn. subst m. exists 0. reflexivity.
  - exists n'. exact Hn.
Qed.

Lemma reaches_of_settle : forall m v, Reaches (mSettle m) v <-> Reaches m v.
Proof.
  intros m v.
  rewrite (reaches_iff_step (mSettle m)), (reaches_iff_step m).
  unfold mStep. rewrite mSettle_idem. tauto.
Qed.

Lemma mAdvance_det : forall m v1 v2, Reaches m v1 -> Reaches m v2 -> v1 = v2.
Proof.
  intros m v1 v2 [n1 H1] [n2 H2].
  assert (Ha : mAdvance (n1 + n2) m = MDone v1) by (rewrite mAdvance_add, H1, mAdvance_done; reflexivity).
  assert (Hb : mAdvance (n2 + n1) m = MDone v2) by (rewrite mAdvance_add, H2, mAdvance_done; reflexivity).
  rewrite add_comm_n in Hb. rewrite Ha in Hb. inversion Hb. reflexivity.
Qed.

Lemma evalsTo_det : forall f x v1 v2, EvalsTo f x v1 -> EvalsTo f x v2 -> v1 = v2.
Proof. intros f x v1 v2 H1 H2. exact (mAdvance_det (mStart f x) v1 v2 H1 H2). Qed.

(* ================================================================ *)
(* Stack Composition (`appendStack`, `reaches_append_iff`)          *)
(* ================================================================ *)

Definition appendStack (extra : list Frame) (m : Machine) : Machine :=
  match m with
  | MDone v => mDeliver v extra
  | MRun f x st => MRun f x (st ++ extra)
  end.

Lemma mDeliver_append : forall st v extra,
  mDeliver v (st ++ extra) = appendStack extra (mDeliver v st).
Proof.
  induction st as [|fr rest IH]; intros v extra; simpl; [reflexivity |].
  destruct fr as [arg | fn | b x | fam arg]; [reflexivity | reflexivity | | reflexivity].
  destruct v as [|vc | va vw]; [| | destruct va].
  - destruct b as [|bc | ba bu]; [reflexivity | reflexivity | destruct ba; reflexivity].
  - destruct b as [|bc | ba bu]; [reflexivity | reflexivity | destruct ba; reflexivity].
  - apply IH.
  - destruct b as [|bc | ba bu]; [reflexivity | reflexivity | destruct ba; reflexivity].
  - destruct b as [|bc | ba bu]; [reflexivity | reflexivity | destruct ba; reflexivity].
Qed.

Lemma mSettle_append : forall m extra,
  mSettle (appendStack extra m) =
  match mSettle m with
  | MDone v => mSettle (mDeliver v extra)
  | MRun f x st => MRun f x (st ++ extra)
  end.
Proof.
  intros m extra.
  destruct m as [v | f x st]; [reflexivity |].
  assert (Hgo : forall k m0,
    (forall ff xx ss, m0 = MRun ff xx ss -> stackWeight ss < k) ->
    mSettle (appendStack extra m0) =
    match mSettleFuel k m0 with
    | MDone v => mSettle (mDeliver v extra)
    | MRun f' x' st' => MRun f' x' (st' ++ extra)
    end).
  - induction k as [|k IH]; intros m0 Hlt.
    + destruct m0 as [v | ff xx ss]; [reflexivity |].
      exfalso. apply (not_lt_0 (stackWeight ss)). exact (Hlt ff xx ss eq_refl).
    + destruct m0 as [v | ff xx ss]; [reflexivity |].
      destruct ff as [|c | a b].
      * simpl appendStack. simpl mSettleFuel. rewrite mSettle_leaf, mDeliver_append.
        apply IH. intros f1 x1 s1 H1.
        pose proof (mDeliver_weight_lt ss (TStem xx) f1 x1 s1 H1) as Hw.
        pose proof (Hlt TLeaf xx ss eq_refl) as Hs.
        exact (lt_le_trans_n _ _ _ Hw (le_S_n_inv _ _ Hs)).
      * simpl appendStack. simpl mSettleFuel. rewrite mSettle_stem, mDeliver_append.
        apply IH. intros f1 x1 s1 H1.
        pose proof (mDeliver_weight_lt ss (TFork c xx) f1 x1 s1 H1) as Hw.
        pose proof (Hlt (TStem c) xx ss eq_refl) as Hs.
        exact (lt_le_trans_n _ _ _ Hw (le_S_n_inv _ _ Hs)).
      * reflexivity.
  - apply (Hgo (S (stackWeight st)) (MRun f x st)).
    intros ff xx ss H1. inversion H1; subst. apply le_n.
Qed.

Lemma mRule_append : forall a b x st extra,
  mRule (TFork a b) x (st ++ extra) = appendStack extra (mRule (TFork a b) x st).
Proof.
  intros a b x st extra.
  destruct a as [|c | l sfn]; simpl.
  - apply mDeliver_append.
  - destruct c as [|cc | ca v]; [reflexivity | reflexivity |].
    destruct ca; [| reflexivity | reflexivity].
    destruct v as [|vc | va w]; [| | destruct va].
    + destruct b as [|bc | ba u]; [reflexivity | reflexivity | destruct ba; reflexivity].
    + destruct b as [|bc | ba u]; [reflexivity | reflexivity | destruct ba; reflexivity].
    + apply mDeliver_append.
    + destruct b as [|bc | ba u]; [reflexivity | reflexivity | destruct ba; reflexivity].
    + destruct b as [|bc | ba u]; [reflexivity | reflexivity | destruct ba; reflexivity].
  - destruct x; [apply mDeliver_append | reflexivity | reflexivity].
Qed.

Lemma reaches_append_iff : forall m extra r,
  Reaches (appendStack extra m) r <->
  exists v, Reaches m v /\ Reaches (mDeliver v extra) r.
Proof.
  intros m extra r. split.
  - intros [n Hn]. generalize dependent m.
    induction n as [|n IH]; intros m Hn.
    + simpl in Hn. destruct m as [v | f x st]; [| discriminate].
      exists v. split; [apply reaches_done | exists 0; exact Hn].
    + simpl in Hn.
      pose proof (mSettle_append m extra) as Hset.
      destruct (mSettle m) as [v | f x st] eqn:Hs.
      * exists v. split.
        -- apply reaches_of_settle. rewrite Hs. apply reaches_done.
        -- apply reaches_of_settle. rewrite <- Hset. apply reaches_of_settle.
           exists (S n). exact Hn.
      * destruct (mSettle_is_fork m f x st Hs) as [a [b Hf]]. subst f.
        assert (Hstep_app : mStep (appendStack extra m) = appendStack extra (mStep m)).
        { unfold mStep. rewrite Hset, Hs. apply mRule_append. }
        rewrite Hstep_app in Hn.
        destruct (IH (mStep m) Hn) as [v [Hrm Hrd]].
        exists v. split; [apply reaches_of_step; exact Hrm | exact Hrd].
  - intros [v [[n Hn] Hrd]]. generalize dependent m.
    induction n as [|n IH]; intros m Hn.
    + simpl in Hn. subst m. exact Hrd.
    + simpl in Hn.
      pose proof (mSettle_append m extra) as Hset.
      destruct (mSettle m) as [w | f x st] eqn:Hs.
      * assert (Hw : w = v).
        { apply (mAdvance_det m w v).
          - apply reaches_of_settle. rewrite Hs. apply reaches_done.
          - exists (S n). exact Hn. }
        subst w.
        apply reaches_of_settle. rewrite Hset. apply reaches_of_settle. exact Hrd.
      * destruct (mSettle_is_fork m f x st Hs) as [a [b Hf]]. subst f.
        apply reaches_iff_step.
        assert (Hstep_app : mStep (appendStack extra m) = appendStack extra (mStep m)).
        { unfold mStep. rewrite Hset, Hs. apply mRule_append. }
        rewrite Hstep_app.
        apply (IH (mStep m) Hn).
Qed.

Lemma reaches_of_evalsTo : forall f x a cs r,
  EvalsTo f x a -> Reaches (mDeliver a cs) r -> Reaches (MRun f x cs) r.
Proof.
  intros f x a cs r He Hd.
  change (Reaches (appendStack cs (mStart f x)) r).
  apply reaches_append_iff. exists a. split; assumption.
Qed.

(* ================================================================ *)
(* Big-Step Tree-Calculus Rules (Foundation for Reverse-HOAS)       *)
(* ================================================================ *)

Lemma evals_leaf : forall x, EvalsTo TLeaf x (TStem x).
Proof.
  intro x. unfold EvalsTo, mStart.
  apply reaches_of_settle. rewrite mSettle_leaf.
  apply reaches_done.
Qed.

Lemma evals_stem : forall c x, EvalsTo (TStem c) x (TFork c x).
Proof.
  intros c x. unfold EvalsTo, mStart.
  apply reaches_of_settle. rewrite mSettle_stem.
  apply reaches_done.
Qed.

Lemma evals_K : forall b x, EvalsTo (TFork TLeaf b) x b.
Proof.
  intros b x. unfold EvalsTo, mStart.
  apply reaches_iff_step. apply reaches_done.
Qed.

Lemma evals_S_K : forall c b x w,
  EvalsTo c x (TFork TLeaf w) ->
  EvalsTo (TFork (TStem c) b) x w.
Proof.
  intros c b x w Hc.
  unfold EvalsTo, mStart.
  apply reaches_iff_step.
  destruct c as [|cc | ca cv]; [| | destruct ca].
  - apply (reaches_of_evalsTo TLeaf x (TFork TLeaf w) (FS b x :: nil) w Hc).
    apply reaches_done.
  - apply (reaches_of_evalsTo (TStem cc) x (TFork TLeaf w) (FS b x :: nil) w Hc).
    apply reaches_done.
  - assert (Hv : cv = TFork TLeaf w) by exact (evalsTo_det _ _ _ _ (evals_K cv x) Hc).
    subst cv. apply reaches_done.
  - apply (reaches_of_evalsTo (TFork (TStem ca) cv) x (TFork TLeaf w) (FS b x :: nil) w Hc).
    apply reaches_done.
  - apply (reaches_of_evalsTo (TFork (TFork ca1 ca2) cv) x (TFork TLeaf w) (FS b x :: nil) w Hc).
    apply reaches_done.
Qed.

Lemma deliver_S_step : forall b x v1 v2 r,
  EvalsTo b x v2 -> EvalsTo v1 v2 r ->
  Reaches (mDeliver v1 (FS b x :: nil)) r.
Proof.
  intros b x v1 v2 r Hb Ha.
  destruct v1 as [|vc | va vw]; [| | destruct va].
  - destruct b as [|bc | ba bu]; [| | destruct ba].
    + apply (reaches_of_evalsTo TLeaf x v2 (FRes TLeaf :: nil) r Hb Ha).
    + apply (reaches_of_evalsTo (TStem bc) x v2 (FRes TLeaf :: nil) r Hb Ha).
    + assert (Hv2 : v2 = bu) by exact (evalsTo_det _ _ _ _ Hb (evals_K bu x)).
      subst v2. exact Ha.
    + apply (reaches_of_evalsTo (TFork (TStem ba) bu) x v2 (FRes TLeaf :: nil) r Hb Ha).
    + apply (reaches_of_evalsTo (TFork (TFork ba1 ba2) bu) x v2 (FRes TLeaf :: nil) r Hb Ha).
  - destruct b as [|bc | ba bu]; [| | destruct ba].
    + apply (reaches_of_evalsTo TLeaf x v2 (FRes (TStem vc) :: nil) r Hb Ha).
    + apply (reaches_of_evalsTo (TStem bc) x v2 (FRes (TStem vc) :: nil) r Hb Ha).
    + assert (Hv2 : v2 = bu) by exact (evalsTo_det _ _ _ _ Hb (evals_K bu x)).
      subst v2. exact Ha.
    + apply (reaches_of_evalsTo (TFork (TStem ba) bu) x v2 (FRes (TStem vc) :: nil) r Hb Ha).
    + apply (reaches_of_evalsTo (TFork (TFork ba1 ba2) bu) x v2 (FRes (TStem vc) :: nil) r Hb Ha).
  - assert (Hr : r = vw) by exact (evalsTo_det _ _ _ _ Ha (evals_K vw v2)).
    subst r. apply reaches_done.
  - destruct b as [|bc | ba bu]; [| | destruct ba].
    + apply (reaches_of_evalsTo TLeaf x v2 (FRes (TFork (TStem va) vw) :: nil) r Hb Ha).
    + apply (reaches_of_evalsTo (TStem bc) x v2 (FRes (TFork (TStem va) vw) :: nil) r Hb Ha).
    + assert (Hv2 : v2 = bu) by exact (evalsTo_det _ _ _ _ Hb (evals_K bu x)).
      subst v2. exact Ha.
    + apply (reaches_of_evalsTo (TFork (TStem ba) bu) x v2 (FRes (TFork (TStem va) vw) :: nil) r Hb Ha).
    + apply (reaches_of_evalsTo (TFork (TFork ba1 ba2) bu) x v2 (FRes (TFork (TStem va) vw) :: nil) r Hb Ha).
  - destruct b as [|bc | ba bu]; [| | destruct ba].
    + apply (reaches_of_evalsTo TLeaf x v2 (FRes (TFork (TFork va1 va2) vw) :: nil) r Hb Ha).
    + apply (reaches_of_evalsTo (TStem bc) x v2 (FRes (TFork (TFork va1 va2) vw) :: nil) r Hb Ha).
    + assert (Hv2 : v2 = bu) by exact (evalsTo_det _ _ _ _ Hb (evals_K bu x)).
      subst v2. exact Ha.
    + apply (reaches_of_evalsTo (TFork (TStem ba) bu) x v2 (FRes (TFork (TFork va1 va2) vw) :: nil) r Hb Ha).
    + apply (reaches_of_evalsTo (TFork (TFork ba1 ba2) bu) x v2 (FRes (TFork (TFork va1 va2) vw) :: nil) r Hb Ha).
Qed.

Lemma evals_S : forall c b x v1 v2 r,
  EvalsTo c x v1 -> EvalsTo b x v2 -> EvalsTo v1 v2 r ->
  EvalsTo (TFork (TStem c) b) x r.
Proof.
  intros c b x v1 v2 r Hc Hb Ha.
  unfold EvalsTo, mStart.
  apply reaches_iff_step.
  destruct c as [|cc | ca cv]; [| | destruct ca].
  - exact (reaches_of_evalsTo TLeaf x v1 (FS b x :: nil) r Hc (deliver_S_step b x v1 v2 r Hb Ha)).
  - exact (reaches_of_evalsTo (TStem cc) x v1 (FS b x :: nil) r Hc (deliver_S_step b x v1 v2 r Hb Ha)).
  - assert (Hv1 : v1 = cv) by exact (evalsTo_det _ _ _ _ Hc (evals_K cv x)).
    subst v1.
    exact (deliver_S_step b x cv v2 r Hb Ha).
  - exact (reaches_of_evalsTo (TFork (TStem ca) cv) x v1 (FS b x :: nil) r Hc (deliver_S_step b x v1 v2 r Hb Ha)).
  - exact (reaches_of_evalsTo (TFork (TFork ca1 ca2) cv) x v1 (FS b x :: nil) r Hc (deliver_S_step b x v1 v2 r Hb Ha)).
Qed.

Lemma evals_triage_leaf : forall l s b,
  EvalsTo (TFork (TFork l s) b) TLeaf l.
Proof.
  intros l s b. unfold EvalsTo, mStart.
  apply reaches_iff_step. apply reaches_done.
Qed.

Lemma evals_triage_stem : forall l s b c r,
  EvalsTo s c r ->
  EvalsTo (TFork (TFork l s) b) (TStem c) r.
Proof.
  intros l s b c r H. unfold EvalsTo, mStart.
  apply reaches_iff_step. exact H.
Qed.

Lemma evals_triage_fork : forall l s b u v w r,
  EvalsTo b u w -> EvalsTo w v r ->
  EvalsTo (TFork (TFork l s) b) (TFork u v) r.
Proof.
  intros l s b u v w r H1 H2. unfold EvalsTo, mStart.
  apply reaches_iff_step.
  exact (reaches_of_evalsTo b u w (FTo v :: nil) r H1 H2).
Qed.
