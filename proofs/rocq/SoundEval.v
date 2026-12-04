(*
  Disp Evaluator-Map Kernel: Mechanized Soundness Proof in Rocq 9
  ===============================================================
  100% self-contained (Corelib Prelude only — zero external deps, zero Admitted,
  zero axioms: every theorem is `Closed under the global context`).

  Mirrors `lib/core/machine.disp`, `lib/kernel/{engine,formers,kernel}.disp`,
  and `proofs/lean/SoundEval.lean`:
    1. Concrete Tree Calculus (`Tree`) & Abstract Machine (`mDeliver`, `mSettle`,
       `mRule`, `mStep`, `mAdvance`) with stack-composition (`reaches_append_iff`)
    2. Cut combinator `asComb` concrete runtime identity (`asComb_evals_iff`)
    3. Boxed symbolic values (`Val`), smart constructors (`vStem`, `vFork`),
       unforgeability, and grounding homomorphism (`Grounds`)
    4. Structural subterm & lexicographic well-foundedness
       (`strictSubterm_wf`, `lexLt_wf`, `lexLt_rtl_wf`)
    5. Case derivation covering preservation (`split_branch_covers`,
       `prune_preserves_covers`, and concrete Unit/Bool/Nat/List coverings)
    6. Layered Evaluator (`Ev`), `runEv`, fuel-indexed `SoundEval`,
       base faithfulness (`sound_base`), validity of every evaluator map
       (`withSubst`, `withEq`, `withFact`, `withTreeSym`, `withData`,
        `withAbstract`, `withQuotSym`, `withAs`, plus `valid_map_comp`),
       and wall enforcement (`abstract_wall_blocks_app`, `quot_wall_blocks_tri`)
    7. Total & partial recursive `Pi` validity (`valid_with_rec_total`,
       `valid_with_rec_total_rtl`, `valid_with_rec_partial`),
       Cut soundness (`valid_as_cut`), and Global Soundness (`global_soundness_pi`)
*)

From Corelib Require Import Init.Prelude Init.Nat Init.Peano Init.Wf Lists.ListDef Setoids.Setoid.

Open Scope nat_scope.
Open Scope list_scope.

Module DispSound.

(* ================================================================ *)
(* Small Corelib arithmetic & list helpers (zero Stdlib dependency) *)
(* ================================================================ *)

Lemma le_refl_n : forall n, n <= n.
Proof. intros n. apply le_n. Qed.

Lemma le_trans_n : forall a b c, a <= b -> b <= c -> a <= c.
Proof.
  intros a b c Hab Hbc.
  induction Hbc.
  - exact Hab.
  - apply le_S. exact IHHbc.
Qed.

Lemma lt_le_trans_n : forall a b c, a < b -> b <= c -> a < c.
Proof.
  intros a b c Hab Hbc.
  apply (le_trans_n (S a) b c Hab Hbc).
Qed.

Lemma le_lt_trans_n : forall a b c, a <= b -> b < c -> a < c.
Proof.
  intros a b c Hab Hbc.
  unfold lt in *.
  apply (le_trans_n (S a) (S b) c).
  - clear Hbc. induction Hab; [apply le_n | apply le_S; exact IHHab].
  - exact Hbc.
Qed.

Lemma le_S_n_inv : forall a b, S a <= S b -> a <= b.
Proof.
  intros a b H.
  inversion H; subst.
  - apply le_n.
  - apply (le_trans_n a (S a) b (le_S a a (le_n a)) H1).
Qed.

Lemma le_0_n : forall n, 0 <= n.
Proof. induction n; [apply le_n | apply le_S; exact IHn]. Qed.

Lemma not_lt_0 : forall n, ~ (n < 0).
Proof. intros n H. inversion H. Qed.

Lemma lt_irrefl_n : forall n, ~ (n < n).
Proof. induction n; intros H; [inversion H | apply IHn; apply le_S_n_inv; exact H]. Qed.

Lemma lt_neq_n : forall a b, a < b -> a <> b.
Proof. intros a b H Heq. subst b. exact (lt_irrefl_n a H). Qed.

Lemma S_neq_n : forall n, S n <> n.
Proof. induction n; intro H; [discriminate | apply IHn; inversion H; assumption]. Qed.

Lemma le_n_S : forall a b, a <= b -> S a <= S b.
Proof. intros a b H. induction H; [apply le_n | apply le_S; exact IHle]. Qed.

Lemma le_add_r : forall a b, a <= a + b.
Proof. induction a; intros b; simpl; [apply le_0_n | apply le_n_S; apply IHa]. Qed.

Lemma le_add_l : forall a b, b <= a + b.
Proof. induction a; intros b; simpl; [apply le_n | apply le_S; apply IHa]. Qed.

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

Lemma add_le_mono_l : forall p a b, a <= b -> p + a <= p + b.
Proof. induction p; intros a b H; simpl; [exact H | apply le_n_S; apply IHp; exact H]. Qed.

Lemma add_le_mono_r : forall p a b, a <= b -> a + p <= b + p.
Proof.
  intros p a b H.
  rewrite (add_comm_n a p), (add_comm_n b p).
  apply add_le_mono_l. exact H.
Qed.

Lemma add_lt_mono_l : forall p a b, a < b -> p + a < p + b.
Proof.
  induction p; intros a b H; simpl; [exact H | apply le_n_S; apply IHp; exact H].
Qed.

Lemma le_max_l_n : forall a b, a <= Nat.max a b.
Proof.
  induction a; intros b; simpl; [apply le_0_n | destruct b; [apply le_n | apply le_n_S; apply IHa]].
Qed.

Lemma le_max_r_n : forall a b, b <= Nat.max a b.
Proof.
  induction a; intros b; simpl; [apply le_n | destruct b; [apply le_0_n | apply le_n_S; apply IHa]].
Qed.

Lemma eqb_refl_n : forall n, Nat.eqb n n = true.
Proof. induction n; simpl; [reflexivity | exact IHn]. Qed.

Lemma eqb_eq_n : forall a b, Nat.eqb a b = true <-> a = b.
Proof.
  induction a; destruct b; simpl; split; intro H; try reflexivity; try discriminate.
  - f_equal. apply IHa. exact H.
  - inversion H. apply eqb_refl_n.
Qed.

Lemma eqb_neq_false : forall a b, a <> b -> Nat.eqb a b = false.
Proof.
  intros a b Hne.
  destruct (Nat.eqb a b) eqn:Heq; [|reflexivity].
  exfalso. apply Hne. apply eqb_eq_n. exact Heq.
Qed.

Lemma ltb_lt_n : forall a b, Nat.ltb a b = true <-> a < b.
Proof.
  induction a; destruct b; simpl; split; intro H; try discriminate.
  - exfalso. apply (not_lt_0 0 H).
  - apply le_n_S, le_0_n.
  - reflexivity.
  - exfalso. apply (not_lt_0 (S a) H).
  - apply le_n_S. apply IHa. exact H.
  - apply IHa. apply le_S_n_inv. exact H.
Qed.

Lemma ltb_ge_false : forall a b, b <= a -> Nat.ltb a b = false.
Proof.
  intros a b Hle.
  destruct (Nat.ltb a b) eqn:Hlt; [|reflexivity].
  apply ltb_lt_n in Hlt.
  exfalso.
  assert (Hcontra : S b <= b) by exact (le_lt_trans_n b a b Hle Hlt).
  clear Hle Hlt a.
  induction b; [inversion Hcontra | apply IHb; apply le_S_n_inv; exact Hcontra].
Qed.

Lemma add_sub_cancel_l : forall a b, (a + b) - a = b.
Proof.
  induction a; intros b; simpl; [destruct b; reflexivity | apply IHa].
Qed.

Lemma lt_wf_n : well_founded lt.
Proof.
  intro n.
  assert (H : forall m, m <= n -> Acc lt m).
  - induction n as [|n IH]; intros m Hm.
    + constructor. intros y Hy. exfalso. apply (not_lt_0 y (lt_le_trans_n y m 0 Hy Hm)).
    + constructor. intros y Hy. apply IH. apply le_S_n_inv. exact (lt_le_trans_n y m (S n) Hy Hm).
  - apply H. apply le_n.
Qed.

Fixpoint rev_list {A : Type} (xs : list A) : list A :=
  match xs with
  | nil => nil
  | x :: rest => rev_list rest ++ (x :: nil)
  end.

Lemma app_length_n : forall {A : Type} (xs ys : list A),
  length (xs ++ ys) = length xs + length ys.
Proof.
  intros A xs ys. induction xs; simpl; [reflexivity | f_equal; exact IHxs].
Qed.

Lemma rev_length_n : forall {A : Type} (xs : list A),
  length (rev_list xs) = length xs.
Proof.
  intros A xs. induction xs; simpl; [reflexivity | rewrite app_length_n, IHxs; simpl; rewrite add_comm_n; reflexivity].
Qed.

Lemma andb_true_iff_n : forall a b, andb a b = true <-> a = true /\ b = true.
Proof. destruct a; destruct b; simpl; split; intro H; try tauto; try discriminate. Qed.

Lemma orb_true_iff_n : forall a b, orb a b = true <-> a = true \/ b = true.
Proof. destruct a; destruct b; simpl; split; intro H; try tauto; try discriminate. Qed.

Lemma wf_incl : forall {A : Type} (R1 R2 : A -> A -> Prop),
  (forall x y, R1 x y -> R2 x y) -> well_founded R2 -> well_founded R1.
Proof.
  intros A R1 R2 Hsub Hwf x.
  specialize (Hwf x).
  induction Hwf as [x _ IH].
  constructor. intros y Hy.
  apply IH. apply Hsub. exact Hy.
Qed.

Lemma wf_inv_image : forall {A B : Type} (f : A -> B) (R : B -> B -> Prop),
  well_founded R -> well_founded (fun x y => R (f x) (f y)).
Proof.
  intros A B f R Hwf x.
  remember (f x) as b eqn:Hb.
  generalize dependent x.
  induction (Hwf b) as [b _ IH].
  intros x Hfx. subst b.
  constructor. intros y Hy.
  exact (IH (f y) Hy y eq_refl).
Qed.

(* ================================================================ *)
(* 1. Concrete Tree Calculus & Abstract Machine                     *)
(* ================================================================ *)

Inductive Tree : Type :=
  | TLeaf : Tree
  | TStem : Tree -> Tree
  | TFork : Tree -> Tree -> Tree.

Definition tTrue  : Tree := TLeaf.
Definition tFalse : Tree := TStem TLeaf.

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
  | FS   : Tree -> Tree -> Frame.

Inductive Machine : Type :=
  | MDone : Tree -> Machine
  | MRun  : Tree -> Tree -> list Frame -> Machine.

Definition mStart (f x : Tree) : Machine := MRun f x nil.

Definition frameWeight (fr : Frame) : nat :=
  match fr with
  | FTo _  => 1
  | FRes _ => 1
  | FS _ _ => 2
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
  - destruct fr as [arg | fn | b a].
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

(* Stack-composition theorem *)
Definition appendStack (extra : list Frame) (m : Machine) : Machine :=
  match m with
  | MDone v => mDeliver v extra
  | MRun f x st => MRun f x (st ++ extra)
  end.

Lemma mDeliver_append : forall st v extra,
  mDeliver v (st ++ extra) = appendStack extra (mDeliver v st).
Proof.
  induction st as [|fr rest IH]; intros v extra; simpl; [reflexivity |].
  destruct fr as [arg | fn | b x]; [reflexivity | reflexivity |].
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

Lemma reaches_res_k_discard : forall tb tx w cs r,
  Reaches (MRun tb tx (FRes (TFork TLeaf w) :: cs)) r ->
  Reaches (mDeliver w cs) r.
Proof.
  intros tb tx w cs r H.
  change (Reaches (appendStack (FRes (TFork TLeaf w) :: cs) (MRun tb tx nil)) r) in H.
  apply reaches_append_iff in H.
  destruct H as [vbx [_ Hdel]].
  simpl in Hdel.
  apply reaches_iff_step in Hdel.
  exact Hdel.
Qed.

Lemma reaches_res_b_k : forall u tx tv cs r,
  Reaches (MRun (TFork TLeaf u) tx (FRes tv :: cs)) r ->
  Reaches (MRun tv u cs) r.
Proof.
  intros u tx tv cs r H.
  apply reaches_iff_step in H.
  exact H.
Qed.

Lemma reaches_of_evalsTo : forall f x a cs r,
  EvalsTo f x a -> Reaches (mDeliver a cs) r -> Reaches (MRun f x cs) r.
Proof.
  intros f x a cs r He Hd.
  change (Reaches (appendStack cs (mStart f x)) r).
  apply reaches_append_iff. exists a. split; assumption.
Qed.

(* ================================================================ *)
(* 2. Cut Combinator `asComb` Concrete Runtime Identity             *)
(* ================================================================ *)

(* Exact trees compiled by Disp for `{x} => x`, `{p} => p.snd`, `as_apply := {x, p} => p.snd(x)`, `as(T, f)`
   (bit-for-bit pinned against the live Disp compiler in `test/soundness-pin.test.ts`): *)
Definition combI : Tree := TFork (TFork TLeaf TLeaf) TLeaf.
Definition combPairSnd : Tree :=
  TFork (TFork TLeaf combI) (TFork TLeaf combI).
Definition asApply : Tree :=
  TFork (TStem (TFork TLeaf (TStem (TStem combPairSnd)))) (TStem TLeaf).
Definition asComb (T f : Tree) : Tree :=
  TFork (TStem asApply) (TFork TLeaf (TFork T f)).

Theorem asComb_evals_iff : forall T f x v,
  EvalsTo (asComb T f) x v <-> EvalsTo f x v.
Proof.
  intros T f x v.
  unfold EvalsTo, mStart.
  rewrite (reaches_iff_step (MRun (asComb T f) x nil)).
  change (mStep (MRun (asComb T f) x nil))
    with (MRun asApply x (FS (TFork TLeaf (TFork T f)) x :: nil)).
  rewrite (reaches_iff_step (MRun asApply x _)).
  change (mStep (MRun asApply x (FS (TFork TLeaf (TFork T f)) x :: nil)))
    with (MRun (TStem TLeaf) x
      (FRes (TStem (TStem combPairSnd)) :: FS (TFork TLeaf (TFork T f)) x :: nil)).
  rewrite <- (reaches_of_settle (MRun (TStem TLeaf) x _)).
  rewrite mSettle_stem.
  change (mDeliver (TFork TLeaf x) (FRes (TStem (TStem combPairSnd)) :: FS (TFork TLeaf (TFork T f)) x :: nil))
    with (MRun (TStem (TStem combPairSnd)) (TFork TLeaf x) (FS (TFork TLeaf (TFork T f)) x :: nil)).
  rewrite mSettle_stem.
  change (mDeliver (TFork (TStem combPairSnd) (TFork TLeaf x)) (FS (TFork TLeaf (TFork T f)) x :: nil))
    with (MRun (TFork (TStem combPairSnd) (TFork TLeaf x)) (TFork T f) nil).
  rewrite mSettle_fork.
  rewrite (reaches_iff_step (MRun (TFork (TStem combPairSnd) (TFork TLeaf x)) (TFork T f) nil)).
  change (mStep (MRun (TFork (TStem combPairSnd) (TFork TLeaf x)) (TFork T f) nil))
    with (MRun combPairSnd (TFork T f) (FS (TFork TLeaf x) (TFork T f) :: nil)).
  rewrite (reaches_iff_step (MRun combPairSnd (TFork T f) _)).
  change (mStep (MRun combPairSnd (TFork T f) (FS (TFork TLeaf x) (TFork T f) :: nil)))
    with (MRun (TFork TLeaf combI) T (FTo f :: FS (TFork TLeaf x) (TFork T f) :: nil)).
  rewrite (reaches_iff_step (MRun (TFork TLeaf combI) T _)).
  change (mStep (MRun (TFork TLeaf combI) T (FTo f :: FS (TFork TLeaf x) (TFork T f) :: nil)))
    with (MRun combI f (FS (TFork TLeaf x) (TFork T f) :: nil)).
  rewrite (reaches_iff_step (MRun combI f _)).
  destruct f as [|c | a b].
  - simpl. tauto.
  - change (mStep (MRun combI (TStem c) (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil)))
      with (MRun TLeaf c (FS (TFork TLeaf x) (TFork T (TStem c)) :: nil)).
    rewrite <- (reaches_of_settle (MRun TLeaf c _)).
    rewrite mSettle_leaf, reaches_of_settle.
    simpl. tauto.
  - change (mStep (MRun combI (TFork a b) (FS (TFork TLeaf x) (TFork T (TFork a b)) :: nil)))
      with (MRun TLeaf a (FTo b :: FS (TFork TLeaf x) (TFork T (TFork a b)) :: nil)).
    rewrite <- (reaches_of_settle (MRun TLeaf a _)).
    rewrite mSettle_leaf.
    change (mDeliver (TStem a) (FTo b :: FS (TFork TLeaf x) (TFork T (TFork a b)) :: nil))
      with (MRun (TStem a) b (FS (TFork TLeaf x) (TFork T (TFork a b)) :: nil)).
    rewrite mSettle_stem, reaches_of_settle.
    destruct a as [|ac | al asfn]; [| simpl; tauto | simpl; tauto].
    simpl. rewrite (reaches_iff_step (MRun (TFork TLeaf b) x nil)).
    simpl. tauto.
Qed.

(* ================================================================ *)
(* 3. Boxed Symbolic Values (`Val`), Unforgeability & Grounding     *)
(* ================================================================ *)

Inductive Val : Type :=
  | VConc : Tree -> Val
  | VStem : Val -> Val
  | VFork : Val -> Val -> Val
  | VSym  : nat -> Val
  | VCall : Val -> Val -> Val.

Fixpoint valEq (a b : Val) : bool :=
  match a, b with
  | VConc x, VConc y => treeEq x y
  | VStem x, VStem y => valEq x y
  | VFork x1 x2, VFork y1 y2 => andb (valEq x1 y1) (valEq x2 y2)
  | VSym i, VSym j => Nat.eqb i j
  | VCall f1 x1, VCall f2 x2 => andb (valEq f1 f2) (valEq x1 x2)
  | _, _ => false
  end.

Lemma valEq_refl : forall v, valEq v v = true.
Proof.
  induction v; simpl; try apply treeEq_refl; try apply eqb_refl_n;
    try exact IHv; rewrite IHv1, IHv2; reflexivity.
Qed.

Lemma valEq_iff : forall a b, valEq a b = true <-> a = b.
Proof.
  induction a; destruct b; simpl; split; intro H; try discriminate.
  - f_equal. apply treeEq_iff. exact H.
  - inversion H. apply treeEq_refl.
  - f_equal. apply IHa. exact H.
  - inversion H. apply valEq_refl.
  - apply andb_true_iff_n in H. destruct H as [H1 H2].
    f_equal; [apply IHa1; exact H1 | apply IHa2; exact H2].
  - inversion H; subst. rewrite valEq_refl, valEq_refl. reflexivity.
  - f_equal. apply eqb_eq_n. exact H.
  - inversion H. apply eqb_refl_n.
  - apply andb_true_iff_n in H. destruct H as [H1 H2].
    f_equal; [apply IHa1; exact H1 | apply IHa2; exact H2].
  - inversion H; subst. rewrite valEq_refl, valEq_refl. reflexivity.
Qed.

Definition isSym (v : Val) : bool :=
  match v with
  | VSym _    => true
  | VCall _ _ => true
  | _         => false
  end.

Definition vStem (c : Val) : Val :=
  match c with
  | VConc x => VConc (TStem x)
  | _       => VStem c
  end.

Definition vFork (l r : Val) : Val :=
  match l, r with
  | VConc xl, VConc xr => VConc (TFork xl xr)
  | _, _               => VFork l r
  end.

Definition vIsLeaf (v : Val) : bool :=
  match v with VConc TLeaf => true | _ => false end.

Definition vIsStem (v : Val) : bool :=
  match v with
  | VConc (TStem _) => true
  | VStem _         => true
  | _               => false
  end.

Definition vIsFork (v : Val) : bool :=
  match v with
  | VConc (TFork _ _) => true
  | VFork _ _         => true
  | _                 => false
  end.

Definition vChild (v : Val) : Val :=
  match v with
  | VConc (TStem c) => VConc c
  | VStem c         => c
  | _               => v
  end.

Definition vFst (v : Val) : Val :=
  match v with
  | VConc (TFork l _) => VConc l
  | VFork l _         => l
  | _                 => v
  end.

Definition vSnd (v : Val) : Val :=
  match v with
  | VConc (TFork _ r) => VConc r
  | VFork _ r         => r
  | _                 => v
  end.

Definition vKShaped (v : Val) : bool :=
  match v with
  | VConc (TFork TLeaf _) => true
  | VFork (VConc TLeaf) _ => true
  | _                     => false
  end.

Definition valToRaw (v : Val) : Tree :=
  match v with VConc x => x | _ => TLeaf end.

(* Unforgeability: combinator rules can never fabricate `Sym` *)
Theorem conc_not_sym : forall x, isSym (VConc x) = false.
Proof. reflexivity. Qed.

Theorem vStem_not_sym : forall c, isSym (vStem c) = false.
Proof. destruct c; reflexivity. Qed.

Theorem vFork_not_sym : forall l r, isSym (vFork l r) = false.
Proof. destruct l; destruct r; reflexivity. Qed.

(* Embedding / Homomorphism laws on `VConc` *)
Theorem valToRaw_conc : forall x, valToRaw (VConc x) = x.
Proof. reflexivity. Qed.

Theorem vStem_conc : forall c, vStem (VConc c) = VConc (TStem c).
Proof. reflexivity. Qed.

Theorem vFork_conc : forall l r, vFork (VConc l) (VConc r) = VConc (TFork l r).
Proof. reflexivity. Qed.

Theorem vIsLeaf_conc : forall x, vIsLeaf (VConc x) = isLeaf x.
Proof. destruct x; reflexivity. Qed.

Theorem vIsStem_conc : forall x, vIsStem (VConc x) = isStem x.
Proof. destruct x; reflexivity. Qed.

Theorem vIsFork_conc : forall x, vIsFork (VConc x) = isFork x.
Proof. destruct x; reflexivity. Qed.

Theorem vKShaped_conc : forall x, vKShaped (VConc x) = kShaped x.
Proof. destruct x; [reflexivity | reflexivity | destruct x1; reflexivity]. Qed.

(* Grounding relation `Grounds rho v t` *)
Inductive Grounds (rho : nat -> Tree) : Val -> Tree -> Prop :=
  | GConc : forall x, Grounds rho (VConc x) x
  | GStem : forall c tc, Grounds rho c tc -> Grounds rho (VStem c) (TStem tc)
  | GFork : forall l r tl tr,
      Grounds rho l tl -> Grounds rho r tr -> Grounds rho (VFork l r) (TFork tl tr)
  | GSym  : forall u, Grounds rho (VSym u) (rho u)
  | GCall : forall f x tf tx tv,
      Grounds rho f tf -> Grounds rho x tx -> EvalsTo tf tx tv -> Grounds rho (VCall f x) tv.

Lemma grounds_vStem : forall rho c tc,
  Grounds rho c tc -> Grounds rho (vStem c) (TStem tc).
Proof.
  intros rho c tc H.
  destruct H; simpl; [constructor | constructor; constructor; exact H
    | constructor; constructor; assumption | constructor; constructor
    | constructor; econstructor; eassumption].
Qed.

Lemma grounds_vFork : forall rho l r tl tr,
  Grounds rho l tl -> Grounds rho r tr -> Grounds rho (vFork l r) (TFork tl tr).
Proof.
  intros rho l r tl tr Hl Hr.
  destruct Hl.
  - destruct Hr; simpl.
    + constructor.
    + constructor; [constructor | constructor; exact Hr].
    + constructor; [constructor | constructor; assumption].
    + constructor; [constructor | constructor].
    + constructor; [constructor | econstructor; eassumption].
  - simpl. constructor; [constructor; exact Hl | exact Hr].
  - simpl. constructor; [constructor; assumption | exact Hr].
  - simpl. constructor; [constructor | exact Hr].
  - simpl. constructor; [econstructor; eassumption | exact Hr].
Qed.

Lemma grounds_det : forall rho v t1 t2,
  Grounds rho v t1 -> Grounds rho v t2 -> t1 = t2.
Proof.
  intros rho v t1 t2 H1. generalize dependent t2.
  induction H1; intros t2 H2; inversion H2; subst; try reflexivity.
  - f_equal. apply IHGrounds. assumption.
  - f_equal; [apply IHGrounds1 | apply IHGrounds2]; assumption.
  - match goal with
    | Hf2 : Grounds rho f ?tf2, Hx2 : Grounds rho x ?tx2, He2 : EvalsTo ?tf2 ?tx2 t2 |- _ =>
      pose proof (IHGrounds1 tf2 Hf2) as Hf; subst tf2;
      pose proof (IHGrounds2 tx2 Hx2) as Hx; subst tx2;
      exact (mAdvance_det _ _ _ H He2)
    end.
Qed.

Lemma grounds_vKShaped_true : forall rho v t,
  Grounds rho v t -> vKShaped v = true ->
  exists w, t = TFork TLeaf w /\ Grounds rho (vSnd v) w.
Proof.
  intros rho v t H Hk.
  destruct H; simpl in Hk; try discriminate.
  - destruct x as [|xc | xa xb]; try discriminate.
    destruct xa; try discriminate.
    exists xb. split; [reflexivity | constructor].
  - destruct H; simpl in Hk; try discriminate.
    destruct x; try discriminate.
    exists tr. split; [reflexivity | exact H0].
Qed.

Lemma grounds_non_sym_cases : forall rho v t,
  Grounds rho v t -> isSym v = false ->
  (vIsLeaf v = true /\ t = TLeaf) \/
  (vIsLeaf v = false /\ vIsStem v = true /\ exists c, t = TStem c /\ Grounds rho (vChild v) c) \/
  (vIsLeaf v = false /\ vIsStem v = false /\ vIsFork v = true /\
    exists l r, t = TFork l r /\ Grounds rho (vFst v) l /\ Grounds rho (vSnd v) r).
Proof.
  intros rho v t H Hns.
  destruct H; simpl in Hns; try discriminate.
  - destruct x as [|c | l r].
    + left. split; reflexivity.
    + right; left. repeat split; exists c; split; [reflexivity | constructor].
    + right; right. repeat split; exists l, r; repeat split; constructor.
  - right; left. repeat split. exists tc. split; [reflexivity | exact H].
  - right; right. repeat split. exists tl, tr. repeat split; assumption.
Qed.

(* ================================================================ *)
(* 4. Structural Subterm & Lexicographic Well-Foundedness           *)
(* ================================================================ *)

Fixpoint treeSize (t : Tree) : nat :=
  match t with
  | TLeaf     => 1
  | TStem c   => S (treeSize c)
  | TFork l r => S (treeSize l + treeSize r)
  end.

Fixpoint isSubterm (needle hay : Tree) : bool :=
  match hay with
  | TLeaf     => treeEq needle TLeaf
  | TStem c   => orb (treeEq needle (TStem c)) (isSubterm needle c)
  | TFork l r => orb (orb (treeEq needle (TFork l r)) (isSubterm needle l)) (isSubterm needle r)
  end.

Definition strictSubterm (needle hay : Tree) : bool :=
  match hay with
  | TLeaf     => false
  | TStem c   => isSubterm needle c
  | TFork l r => orb (isSubterm needle l) (isSubterm needle r)
  end.

Lemma isSubterm_size_le : forall a b, isSubterm a b = true -> treeSize a <= treeSize b.
Proof.
  intros a b. induction b; simpl; intro H.
  - apply treeEq_iff in H. subst a. apply le_n.
  - apply orb_true_iff_n in H. destruct H as [Heq | Hsub].
    + apply treeEq_iff in Heq. subst a. apply le_n.
    + apply le_S. apply IHb. exact Hsub.
  - apply orb_true_iff_n in H. destruct H as [H1 | Hr].
    + apply orb_true_iff_n in H1. destruct H1 as [Heq | Hl].
      * apply treeEq_iff in Heq. subst a. apply le_n.
      * apply le_S. apply (le_trans_n _ (treeSize b1) _ (IHb1 Hl) (le_add_r _ _)).
    + apply le_S. apply (le_trans_n _ (treeSize b2) _ (IHb2 Hr) (le_add_l _ _)).
Qed.

Lemma strictSubterm_size_lt : forall a b, strictSubterm a b = true -> treeSize a < treeSize b.
Proof.
  intros a b H. destruct b; simpl in *.
  - discriminate.
  - apply le_n_S. apply isSubterm_size_le. exact H.
  - apply orb_true_iff_n in H. destruct H as [Hl | Hr].
    + apply le_n_S. apply (le_trans_n _ (treeSize b1) _ (isSubterm_size_le a b1 Hl) (le_add_r _ _)).
    + apply le_n_S. apply (le_trans_n _ (treeSize b2) _ (isSubterm_size_le a b2 Hr) (le_add_l _ _)).
Qed.

Definition StrictSubRel (a b : Tree) : Prop := strictSubterm a b = true.

Theorem strictSubterm_wf : well_founded StrictSubRel.
Proof.
  apply (wf_incl StrictSubRel (fun a b => treeSize a < treeSize b)).
  - intros a b H. apply strictSubterm_size_lt. exact H.
  - apply (wf_inv_image treeSize lt lt_wf_n).
Qed.

Fixpoint lexLt (xs ys : list Tree) : bool :=
  match xs, ys with
  | nil, _ => false
  | _, nil => false
  | x :: xs', y :: ys' =>
    if strictSubterm x y then true
    else if treeEq x y then lexLt xs' ys'
    else false
  end.

Definition LexRelK (k : nat) (xs ys : list Tree) : Prop :=
  length xs = k /\ length ys = k /\ lexLt xs ys = true.

Theorem lexLt_wf : forall k, well_founded (LexRelK k).
Proof.
  induction k as [|k IH].
  - intro xs. constructor. intros ys [H1 [H2 Hlt]].
    destruct ys; destruct xs; simpl in *; discriminate.
  - assert (Hcons : forall y ys, length ys = k -> Acc (LexRelK (S k)) (y :: ys)).
    + intro y.
      induction (strictSubterm_wf y) as [y _ IHy].
      intros ys Hys.
      generalize dependent Hys.
      induction (IH ys) as [ys _ IHys].
      intro Hys.
      constructor. intros zs [Hzlen [_ Hlt]].
      destruct zs as [|z zs']; [simpl in Hzlen; discriminate |].
      assert (Hzs' : length zs' = k) by (simpl in Hzlen; inversion Hzlen; reflexivity).
      simpl in Hlt.
      destruct (strictSubterm z y) eqn:Hsub.
      * exact (IHy z Hsub zs' Hzs').
      * destruct (treeEq z y) eqn:Heq; [| discriminate].
        apply treeEq_iff in Heq. subst z.
        apply (IHys zs'); [repeat split; assumption | exact Hzs'].
    + intro xs. destruct xs as [|x xs'].
      * constructor. intros ys [_ [Hlen _]]. simpl in Hlen. discriminate.
      * destruct (Nat.eqb (length xs') k) eqn:Hlen.
        -- apply eqb_eq_n in Hlen. exact (Hcons x xs' Hlen).
        -- constructor. intros ys [_ [Hlen2 _]].
           simpl in Hlen2. inversion Hlen2.
           rewrite H0 in Hlen. rewrite eqb_refl_n in Hlen. discriminate.
Qed.

Definition LexRelRtlK (k : nat) (xs ys : list Tree) : Prop :=
  length xs = k /\ length ys = k /\ lexLt (rev_list xs) (rev_list ys) = true.

Theorem lexLt_rtl_wf : forall k, well_founded (LexRelRtlK k).
Proof.
  intro k.
  apply (wf_incl (LexRelRtlK k) (fun xs ys => LexRelK k (rev_list xs) (rev_list ys))).
  - intros xs ys [H1 [H2 Hlt]].
    unfold LexRelK. rewrite !rev_length_n. repeat split; assumption.
  - apply (wf_inv_image rev_list (LexRelK k) (lexLt_wf k)).
Qed.

(* ================================================================ *)
(* 5. Case Derivation Covering Soundness (`derive_cases`)           *)
(* ================================================================ *)

Inductive Pat : Type :=
  | PLeaf : Pat
  | PStem : Pat -> Pat
  | PFork : Pat -> Pat -> Pat
  | PHole : nat -> Pat.

Fixpoint instPat (sig : nat -> Tree) (p : Pat) : Tree :=
  match p with
  | PLeaf => TLeaf
  | PStem c => TStem (instPat sig c)
  | PFork l r => TFork (instPat sig l) (instPat sig r)
  | PHole u => sig u
  end.

Fixpoint substPat (u : nat) (rep p : Pat) : Pat :=
  match p with
  | PLeaf => PLeaf
  | PStem c => PStem (substPat u rep c)
  | PFork l r => PFork (substPat u rep l) (substPat u rep r)
  | PHole w => if Nat.eqb w u then rep else PHole w
  end.

Fixpoint patOccurs (u : nat) (p : Pat) : bool :=
  match p with
  | PLeaf => false
  | PStem c => patOccurs u c
  | PFork l r => orb (patOccurs u l) (patOccurs u r)
  | PHole w => Nat.eqb w u
  end.

Lemma instPat_subst : forall sig u rep p,
  instPat sig (substPat u rep p) =
  instPat (fun w => if Nat.eqb w u then instPat sig rep else sig w) p.
Proof.
  intros sig u rep p. induction p; simpl;
    [reflexivity | f_equal; exact IHp | f_equal; assumption | destruct (Nat.eqb n u); reflexivity].
Qed.

Lemma instPat_agree : forall s1 s2 p,
  (forall w, patOccurs w p = true -> s1 w = s2 w) ->
  instPat s1 p = instPat s2 p.
Proof.
  intros s1 s2 p. induction p; simpl; intro H.
  - reflexivity.
  - f_equal. apply IHp. exact H.
  - f_equal.
    + apply IHp1. intros w Hw. apply H. rewrite Hw. reflexivity.
    + apply IHp2. intros w Hw. apply H. rewrite Hw. destruct (patOccurs w p1); reflexivity.
  - apply H. apply eqb_refl_n.
Qed.

Record CaseBranch : Type := mkBranch {
  brShape  : Pat;
  brObligs : list ((Tree -> Prop) * nat)
}.

Fixpoint InList {A : Type} (x : A) (xs : list A) : Prop :=
  match xs with
  | nil => False
  | y :: rest => y = x \/ InList x rest
  end.

Definition BranchSat (br : CaseBranch) (t : Tree) : Prop :=
  exists sig, instPat sig (brShape br) = t /\
    forall ob, InList ob (brObligs br) -> fst ob (sig (snd ob)).

Definition Covers (P : Tree -> Prop) (cs : list CaseBranch) : Prop :=
  forall t, P t -> exists br, InList br cs /\ BranchSat br t.

Definition splitBranch (u u_s u_l u_r : nat) (br : CaseBranch) : list CaseBranch :=
  mkBranch (substPat u PLeaf (brShape br)) (brObligs br) ::
  mkBranch (substPat u (PStem (PHole u_s)) (brShape br)) (brObligs br) ::
  mkBranch (substPat u (PFork (PHole u_l) (PHole u_r)) (brShape br)) (brObligs br) :: nil.

Theorem split_branch_covers : forall u u_s u_l u_r br t,
  (patOccurs u_s (brShape br) = false /\ forall ob, InList ob (brObligs br) -> snd ob <> u_s) ->
  (patOccurs u_l (brShape br) = false /\ forall ob, InList ob (brObligs br) -> snd ob <> u_l) ->
  (patOccurs u_r (brShape br) = false /\ forall ob, InList ob (brObligs br) -> snd ob <> u_r) ->
  u_l <> u_r ->
  BranchSat br t ->
  exists br', InList br' (splitBranch u u_s u_l u_r br) /\ BranchSat br' t.
Proof.
  intros u u_s u_l u_r br t [Hfs Hfos] [Hfl Hfol] [Hfr Hfor] Hnelr [sig [Hsh Hobs]].
  destruct (sig u) as [|c | l r] eqn:Hu.
  - eexists. split; [left; reflexivity |].
    exists sig. split; [| exact Hobs].
    simpl. rewrite instPat_subst, <- Hsh.
    apply instPat_agree. intros w _.
    destruct (Nat.eqb w u) eqn:Hwu; [| reflexivity].
    apply eqb_eq_n in Hwu. subst w. simpl. symmetry. exact Hu.
  - eexists. split; [right; left; reflexivity |].
    exists (fun w => if Nat.eqb w u_s then c else sig w). split.
    + simpl. rewrite instPat_subst, <- Hsh.
      apply instPat_agree. intros w Hw.
      destruct (Nat.eqb w u) eqn:Hwu.
      * apply eqb_eq_n in Hwu. subst w. simpl. rewrite eqb_refl_n, Hu. reflexivity.
      * assert (Hws : w <> u_s).
        { intro Heq. subst w. rewrite Hfs in Hw. discriminate. }
        rewrite (eqb_neq_false w u_s Hws). reflexivity.
    + intros ob Hob.
      pose proof (Hfos ob Hob) as Hne.
      rewrite (eqb_neq_false (snd ob) u_s Hne).
      exact (Hobs ob Hob).
  - eexists. split; [right; right; left; reflexivity |].
    exists (fun w => if Nat.eqb w u_l then l else if Nat.eqb w u_r then r else sig w). split.
    + simpl. rewrite instPat_subst, <- Hsh.
      apply instPat_agree. intros w Hw.
      destruct (Nat.eqb w u) eqn:Hwu.
      * apply eqb_eq_n in Hwu. subst w. simpl.
        rewrite eqb_refl_n.
        rewrite (eqb_neq_false u_r u_l (fun H => Hnelr (eq_sym H))).
        rewrite eqb_refl_n, Hu. reflexivity.
      * assert (Hwl : w <> u_l) by (intro Heq; subst w; rewrite Hfl in Hw; discriminate).
        assert (Hwr : w <> u_r) by (intro Heq; subst w; rewrite Hfr in Hw; discriminate).
        rewrite (eqb_neq_false w u_l Hwl), (eqb_neq_false w u_r Hwr). reflexivity.
    + intros ob Hob.
      rewrite (eqb_neq_false (snd ob) u_l (Hfol ob Hob)).
      rewrite (eqb_neq_false (snd ob) u_r (Hfor ob Hob)).
      exact (Hobs ob Hob).
Qed.

Theorem prune_preserves_covers : forall P br cs,
  Covers P (br :: cs) ->
  (forall t, BranchSat br t -> ~ P t) ->
  Covers P cs.
Proof.
  intros P br cs Hcov Himp t Ht.
  destruct (Hcov t Ht) as [b [Hb Hsat]].
  destruct Hb as [Heq | Hmem].
  - subst b. exfalso. exact (Himp t Hsat Ht).
  - exists b. split; assumption.
Qed.

Definition IsUnit (t : Tree) : Prop := t = TLeaf.
Definition IsBool (t : Tree) : Prop := t = TLeaf \/ t = TStem TLeaf.

Inductive IsNat : Tree -> Prop :=
  | INZero : IsNat TLeaf
  | INSucc : forall n, IsNat n -> IsNat (TFork TLeaf n).

Inductive IsList (A : Tree -> Prop) : Tree -> Prop :=
  | ILNil  : IsList A TLeaf
  | ILCons : forall hd tl, A hd -> IsList A tl -> IsList A (TFork hd tl).

Theorem covers_unit : Covers IsUnit (mkBranch PLeaf nil :: nil).
Proof.
  intros t Ht. unfold IsUnit in Ht. subst t.
  eexists. split; [left; reflexivity |].
  exists (fun _ => TLeaf). split; [reflexivity | intros ob H; destruct H].
Qed.

Theorem covers_bool :
  Covers IsBool (mkBranch PLeaf nil :: mkBranch (PStem PLeaf) nil :: nil).
Proof.
  intros t Ht. destruct Ht as [Ht | Ht]; subst t.
  - eexists. split; [left; reflexivity |].
    exists (fun _ => TLeaf). split; [reflexivity | intros ob H; destruct H].
  - eexists. split; [right; left; reflexivity |].
    exists (fun _ => TLeaf). split; [reflexivity | intros ob H; destruct H].
Qed.

Theorem covers_nat :
  Covers IsNat (mkBranch PLeaf nil :: mkBranch (PFork PLeaf (PHole 0)) ((IsNat, 0) :: nil) :: nil).
Proof.
  intros t Ht. destruct Ht.
  - eexists. split; [left; reflexivity |].
    exists (fun _ => TLeaf). split; [reflexivity | intros ob H; destruct H].
  - eexists. split; [right; left; reflexivity |].
    exists (fun _ => n). split; [reflexivity |].
    intros ob [Hob | Hob]; [subst ob; exact Ht | destruct Hob].
Qed.

Theorem covers_list : forall A,
  Covers (IsList A) (mkBranch PLeaf nil ::
    mkBranch (PFork (PHole 0) (PHole 1)) ((A, 0) :: (IsList A, 1) :: nil) :: nil).
Proof.
  intros A t Ht. destruct Ht.
  - eexists. split; [left; reflexivity |].
    exists (fun _ => TLeaf). split; [reflexivity | intros ob H; destruct H].
  - eexists. split; [right; left; reflexivity |].
    exists (fun i => if Nat.eqb i 0 then hd else tl). split; [reflexivity |].
    intros ob [Hob | [Hob | Hob]]; [subst ob; exact H | subst ob; exact Ht | destruct Hob].
Qed.

(* ================================================================ *)
(* 5b. Verified Covering Certificates (`CoverCert`, models `derive_cases`) *)
(* ================================================================ *)

Lemma InList_app_l : forall {A : Type} (x : A) xs ys, InList x xs -> InList x (xs ++ ys).
Proof.
  intros A x xs ys H. induction xs as [|a rest IH]; simpl in *.
  - destruct H.
  - destruct H as [Heq | Hmem]; [left; exact Heq | right; exact (IH Hmem)].
Qed.

Lemma InList_app_r : forall {A : Type} (x : A) xs ys, InList x ys -> InList x (xs ++ ys).
Proof.
  intros A x xs ys H. induction xs as [|a rest IH]; simpl in *.
  - exact H.
  - right. exact IH.
Qed.

Definition rootBranch : CaseBranch := mkBranch (PHole 0) nil.

Lemma rootBranch_sat : forall t, BranchSat rootBranch t.
Proof.
  intro t. exists (fun _ => t). split; [reflexivity | intros ob H; destruct H].
Qed.

Inductive CoverCert (P : Tree -> Prop) : CaseBranch -> Type :=
  | CCKeep : forall br, CoverCert P br
  | CCPrune : forall br,
      (forall t, BranchSat br t -> ~ P t) ->
      CoverCert P br
  | CCRefine : forall br (Q : Tree -> Prop) (h : nat),
      (forall sig, P (instPat sig (brShape br)) ->
        (forall ob, InList ob (brObligs br) -> fst ob (sig (snd ob))) ->
        Q (sig h)) ->
      CoverCert P (mkBranch (brShape br) ((Q, h) :: brObligs br)) ->
      CoverCert P br
  | CCSplit : forall br u u_s u_l u_r,
      (patOccurs u_s (brShape br) = false /\ forall ob, InList ob (brObligs br) -> snd ob <> u_s) ->
      (patOccurs u_l (brShape br) = false /\ forall ob, InList ob (brObligs br) -> snd ob <> u_l) ->
      (patOccurs u_r (brShape br) = false /\ forall ob, InList ob (brObligs br) -> snd ob <> u_r) ->
      u_l <> u_r ->
      CoverCert P (mkBranch (substPat u PLeaf (brShape br)) (brObligs br)) ->
      CoverCert P (mkBranch (substPat u (PStem (PHole u_s)) (brShape br)) (brObligs br)) ->
      CoverCert P (mkBranch (substPat u (PFork (PHole u_l) (PHole u_r)) (brShape br)) (brObligs br)) ->
      CoverCert P br.

Fixpoint coverCertLeaves {P : Tree -> Prop} {br : CaseBranch} (cert : CoverCert P br) : list CaseBranch :=
  match cert with
  | CCKeep _ br => br :: nil
  | CCPrune _ _ _ => nil
  | CCRefine _ _ _ _ _ sub => coverCertLeaves sub
  | CCSplit _ _ _ _ _ _ _ _ _ _ cl cs cf =>
      coverCertLeaves cl ++ coverCertLeaves cs ++ coverCertLeaves cf
  end.

Theorem coverCert_sound : forall P br (cert : CoverCert P br) t,
  P t -> BranchSat br t -> exists b, InList b (coverCertLeaves cert) /\ BranchSat b t.
Proof.
  intros P br cert.
  induction cert as [br | br Himp | br Q h Himp sub IH | br u us ul ur Hfs Hfl Hfr Hne cl IHl cs IHs cf IHf];
    intros t HP Hsat.
  - exists br. split; [left; reflexivity | exact Hsat].
  - exfalso. exact (Himp t Hsat HP).
  - destruct Hsat as [sig [Hsh Hobs]].
    assert (HQ : Q (sig h)).
    { apply Himp; [rewrite Hsh; exact HP | exact Hobs]. }
    apply IH; [exact HP |].
    exists sig. split; [exact Hsh |].
    intros ob [Heq | Hmem]; [subst ob; exact HQ | exact (Hobs ob Hmem)].
  - destruct (split_branch_covers u us ul ur br t Hfs Hfl Hfr Hne Hsat) as [br' [Hmem Hsat']].
    simpl in Hmem.
    destruct Hmem as [Heq | [Heq | [Heq | Hbot]]]; subst.
    + destruct (IHl t HP Hsat') as [b [Hb Hsb]].
      exists b. split; [simpl; apply InList_app_l; exact Hb | exact Hsb].
    + destruct (IHs t HP Hsat') as [b [Hb Hsb]].
      exists b. split; [simpl; apply InList_app_r, InList_app_l; exact Hb | exact Hsb].
    + destruct (IHf t HP Hsat') as [b [Hb Hsb]].
      exists b. split; [simpl; apply InList_app_r, InList_app_r; exact Hb | exact Hsb].
    + destruct Hbot.
Qed.

Theorem coverCert_root_covers : forall P (cert : CoverCert P rootBranch),
  Covers P (coverCertLeaves cert).
Proof.
  intros P cert t HP.
  exact (coverCert_sound P rootBranch cert t HP (rootBranch_sat t)).
Qed.

Definition unitCoverCert : CoverCert IsUnit rootBranch.
Proof.
  apply (CCSplit IsUnit rootBranch 0 1 2 3).
  - split; [reflexivity | intros ob H; destruct H].
  - split; [reflexivity | intros ob H; destruct H].
  - split; [reflexivity | intros ob H; destruct H].
  - intro H; discriminate.
  - apply CCKeep.
  - apply CCPrune. intros t [sig [Hsh _]] HU. unfold IsUnit in HU. rewrite HU in Hsh. simpl in Hsh. discriminate.
  - apply CCPrune. intros t [sig [Hsh _]] HU. unfold IsUnit in HU. rewrite HU in Hsh. simpl in Hsh. discriminate.
Defined.

Definition natCoverCert : CoverCert IsNat rootBranch.
Proof.
  apply (CCSplit IsNat rootBranch 0 1 2 3).
  - split; [reflexivity | intros ob H; destruct H].
  - split; [reflexivity | intros ob H; destruct H].
  - split; [reflexivity | intros ob H; destruct H].
  - intro H; discriminate.
  - apply CCKeep.
  - apply CCPrune. intros t [sig [Hsh _]] HN. simpl in Hsh. rewrite <- Hsh in HN. inversion HN.
  - apply (CCSplit IsNat _ 2 4 5 6).
    + split; [reflexivity | intros ob H; destruct H].
    + split; [reflexivity | intros ob H; destruct H].
    + split; [reflexivity | intros ob H; destruct H].
    + intro H; discriminate.
    + apply (CCRefine IsNat _ IsNat 3).
      * intros sig HN _. simpl in HN. inversion HN; subst. assumption.
      * apply CCKeep.
    + apply CCPrune. intros t [sig [Hsh _]] HN. simpl in Hsh. rewrite <- Hsh in HN. inversion HN.
    + apply CCPrune. intros t [sig [Hsh _]] HN. simpl in Hsh. rewrite <- Hsh in HN. inversion HN.
Defined.

Theorem unitCoverCert_covers : Covers IsUnit (coverCertLeaves unitCoverCert).
Proof. exact (coverCert_root_covers IsUnit unitCoverCert). Qed.

Theorem natCoverCert_covers : Covers IsNat (coverCertLeaves natCoverCert).
Proof. exact (coverCert_root_covers IsNat natCoverCert). Qed.

(* ================================================================ *)
(* 6. Layered Evaluator (`Ev`), `runEv`, Fuel-Indexed `SoundEval` *)
(* ================================================================ *)

Inductive VFrame : Type :=
  | VFTo  : Val -> VFrame
  | VFRes : Val -> VFrame
  | VFS   : Val -> Val -> VFrame.

Inductive VMachine : Type :=
  | VMDone : Val -> VMachine
  | VMRun  : Val -> Val -> list VFrame -> VMachine.

Inductive GroundsFrame (rho : nat -> Tree) : VFrame -> Frame -> Prop :=
  | GFTo  : forall a ta, Grounds rho a ta -> GroundsFrame rho (VFTo a) (FTo ta)
  | GFRes : forall f tf, Grounds rho f tf -> GroundsFrame rho (VFRes f) (FRes tf)
  | GFS   : forall b x tb tx,
      Grounds rho b tb -> Grounds rho x tx -> GroundsFrame rho (VFS b x) (FS tb tx).

Inductive GroundsStack (rho : nat -> Tree) : list VFrame -> list Frame -> Prop :=
  | GSNil  : GroundsStack rho nil nil
  | GSCons : forall vf cf vs cs,
      GroundsFrame rho vf cf -> GroundsStack rho vs cs -> GroundsStack rho (vf :: vs) (cf :: cs).

Inductive GroundsMachine (rho : nat -> Tree) : VMachine -> Machine -> Prop :=
  | GMDone : forall v tv, Grounds rho v tv -> GroundsMachine rho (VMDone v) (MDone tv)
  | GMRun  : forall f x tf tx vs cs,
      Grounds rho f tf -> Grounds rho x tx -> GroundsStack rho vs cs ->
      GroundsMachine rho (VMRun f x vs) (MRun tf tx cs).

Inductive Res : Type :=
  | RYes   : Res
  | RFail  : Res
  | RFault : Res.

Definition andThen (r1 r2 : Res) : Res :=
  match r1 with RYes => r2 | _ => r1 end.

Lemma andThen_yes_iff : forall r1 r2, andThen r1 r2 = RYes <-> r1 = RYes /\ r2 = RYes.
Proof. destruct r1; simpl; split; intro H; try tauto; try discriminate; destruct H; discriminate. Qed.

Fixpoint eachBranch {A : Type} (xs : list A) (f : A -> Res) : Res :=
  match xs with
  | nil => RYes
  | x :: rest => andThen (f x) (eachBranch rest f)
  end.

Lemma eachBranch_yes : forall {A : Type} (xs : list A) (f : A -> Res),
  eachBranch xs f = RYes -> forall x, InList x xs -> f x = RYes.
Proof.
  intros A xs f. induction xs as [|a rest IH]; simpl; intros H x Hx.
  - destruct Hx.
  - apply andThen_yes_iff in H. destruct H as [Ha Hrest].
    destruct Hx as [Heq | Hmem]; [subst x; exact Ha | exact (IH Hrest x Hmem)].
Qed.

Fixpoint patToVal (offset : nat) (p : Pat) : Val :=
  match p with
  | PLeaf     => VConc TLeaf
  | PStem c   => vStem (patToVal offset c)
  | PFork l r => vFork (patToVal offset l) (patToVal offset r)
  | PHole w   => VSym (offset + w)
  end.

Lemma grounds_patToVal : forall rho offset p,
  Grounds rho (patToVal offset p) (instPat (fun w => rho (offset + w)) p).
Proof.
  intros rho offset p. induction p; simpl.
  - constructor.
  - apply grounds_vStem. exact IHp.
  - apply grounds_vFork; assumption.
  - constructor.
Qed.

Inductive Layer : Type :=
  | LSubst    : nat -> Val -> Layer
  | LEqAssm   : Val -> Val -> Layer
  | LFact     : Val -> Val -> Val -> Layer
  | LTreeSym  : nat -> Layer
  | LDataSym  : (Tree -> Prop) -> list CaseBranch -> nat -> Layer
  | LAbstract : nat -> Layer
  | LQuotSym  : Tree -> nat -> Layer
  | LCutAs    : Tree -> (Tree -> Prop) -> (Tree -> Prop) -> Layer.

Definition Ev := list Layer.
Definition EvMap := Ev -> Ev.

Definition E_base : Ev := nil.
Definition withSubst    (u : nat) (val : Val) : EvMap := fun E => LSubst u val :: E.
Definition withEq       (a b : Val) : EvMap := fun E => LEqAssm a b :: E.
Definition withFact     (f x ans : Val) : EvMap := fun E => LFact f x ans :: E.
Definition withTreeSym  (u : nat) : EvMap := fun E => LTreeSym u :: E.
Definition withData     (P : Tree -> Prop) (cs : list CaseBranch) (u : nat) : EvMap :=
  fun E => LDataSym P cs u :: E.
Definition withAbstract (u : nat) : EvMap := fun E => LAbstract u :: E.
Definition withQuotSym  (norm : Tree) (u : nat) : EvMap := fun E => LQuotSym norm u :: E.
Definition withAs       (f : Tree) (A B : Tree -> Prop) : EvMap := fun E => LCutAs f A B :: E.

Fixpoint valLt (n : nat) (v : Val) : Prop :=
  match v with
  | VConc _    => True
  | VStem c    => valLt n c
  | VFork l r  => valLt n l /\ valLt n r
  | VSym u     => u < n
  | VCall f x  => valLt n f /\ valLt n x
  end.

Definition frameLt (n : nat) (fr : VFrame) : Prop :=
  match fr with
  | VFTo a   => valLt n a
  | VFRes f  => valLt n f
  | VFS b x  => valLt n b /\ valLt n x
  end.

Definition stackLt (n : nat) (st : list VFrame) : Prop :=
  forall fr, InList fr st -> frameLt n fr.

Definition machineLt (n : nat) (m : VMachine) : Prop :=
  match m with
  | VMDone v     => valLt n v
  | VMRun f x st => valLt n f /\ valLt n x /\ stackLt n st
  end.

Definition layerLt (n : nat) (l : Layer) : Prop :=
  match l with
  | LSubst u val    => u < n /\ valLt n val
  | LEqAssm a b     => valLt n a /\ valLt n b
  | LFact f x ans   => valLt n f /\ valLt n x /\ valLt n ans
  | LTreeSym u      => u < n
  | LDataSym _ _ u  => u < n
  | LAbstract u     => u < n
  | LQuotSym _ u    => u < n
  | LCutAs _ _ _    => True
  end.

Definition evalLt (n : nat) (E : Ev) : Prop :=
  forall l, InList l E -> layerLt n l.

Lemma valLt_mono : forall m n v, m <= n -> valLt m v -> valLt n v.
Proof.
  intros m n v Hle. induction v; simpl; intro Hv; try exact I;
    try (apply IHv; exact Hv);
    try (destruct Hv; split; [apply IHv1 | apply IHv2]; assumption).
  exact (lt_le_trans_n n0 m n Hv Hle).
Qed.

Lemma valLt_vStem : forall n c, valLt n c -> valLt n (vStem c).
Proof. destruct c; simpl; intro H; try exact I; exact H. Qed.

Lemma valLt_vFork : forall n l r, valLt n l -> valLt n r -> valLt n (vFork l r).
Proof.
  destruct l; destruct r; simpl; intros Hl Hr; try exact I; split; assumption.
Qed.

Lemma valLt_vChild : forall n v, valLt n v -> valLt n (vChild v).
Proof. destruct v; simpl; intro H; [destruct t; exact I | exact H | exact H | exact H | exact H]. Qed.

Lemma valLt_vFst : forall n v, valLt n v -> valLt n (vFst v).
Proof. destruct v; simpl; intro H; [destruct t; exact I | exact H | exact (proj1 H) | exact H | exact H]. Qed.

Lemma valLt_vSnd : forall n v, valLt n v -> valLt n (vSnd v).
Proof. destruct v; simpl; intro H; [destruct t; exact I | exact H | exact (proj2 H) | exact H | exact H]. Qed.

Lemma stackLt_mono : forall m n st, m <= n -> stackLt m st -> stackLt n st.
Proof.
  intros m n st Hle Hst fr Hfr.
  specialize (Hst fr Hfr).
  destruct fr; simpl in *;
    [apply (valLt_mono m n); assumption
    | apply (valLt_mono m n); assumption
    | destruct Hst; split; apply (valLt_mono m n); assumption].
Qed.

Lemma evalLt_mono : forall m n E, m <= n -> evalLt m E -> evalLt n E.
Proof.
  intros m n E Hle HE l Hl.
  specialize (HE l Hl).
  destruct l; simpl in *;
    try (exact (lt_le_trans_n _ m n HE Hle)); try exact I.
  - destruct HE. split; [exact (lt_le_trans_n _ m n H Hle) | exact (valLt_mono m n _ Hle H0)].
  - destruct HE as [H1 H2]. split; [exact (valLt_mono m n _ Hle H1) | exact (valLt_mono m n _ Hle H2)].
  - destruct HE as [H1 [H2 H3]]. repeat split; [exact (valLt_mono m n _ Hle H1) | exact (valLt_mono m n _ Hle H2) | exact (valLt_mono m n _ Hle H3)].
Qed.

Lemma grounds_agree_below : forall r1 r2 n v t,
  (forall i, i < n -> r1 i = r2 i) -> valLt n v -> Grounds r1 v t -> Grounds r2 v t.
Proof.
  intros r1 r2 n v t Hag Hlt Hg.
  induction Hg; simpl in Hlt.
  - constructor.
  - constructor. apply IHHg. exact Hlt.
  - constructor; [apply IHHg1; exact (proj1 Hlt) | apply IHHg2; exact (proj2 Hlt)].
  - rewrite (Hag u Hlt). constructor.
  - econstructor; [apply IHHg1; exact (proj1 Hlt) | apply IHHg2; exact (proj2 Hlt) | exact H].
Qed.

Lemma groundsStack_agree_below : forall r1 r2 n vs cs,
  (forall i, i < n -> r1 i = r2 i) -> stackLt n vs -> GroundsStack r1 vs cs -> GroundsStack r2 vs cs.
Proof.
  intros r1 r2 n vs cs Hag Hlt Hg.
  induction Hg.
  - constructor.
  - assert (Hflt : frameLt n vf) by (apply Hlt; left; reflexivity).
    assert (Hrlt : stackLt n vs) by (intros z Hz; apply Hlt; right; exact Hz).
    constructor; [| apply IHHg; exact Hrlt].
    destruct H; simpl in Hflt; constructor;
      try (apply (grounds_agree_below r1 r2 n); assumption);
      apply (grounds_agree_below r1 r2 n); try assumption;
      [exact (proj1 Hflt) | exact (proj2 Hflt)].
Qed.

Definition LayerSat (rho : nat -> Tree) (l : Layer) : Prop :=
  match l with
  | LSubst u val    => Grounds rho val (rho u)
  | LEqAssm a b     => exists t, Grounds rho a t /\ Grounds rho b t
  | LFact f x a     => exists tf tx ta, Grounds rho f tf /\ Grounds rho x tx /\ Grounds rho a ta /\ EvalsTo tf tx ta
  | LTreeSym _      => True
  | LDataSym P cs u => P (rho u) /\ Covers P cs
  | LAbstract _     => True
  | LQuotSym _ _    => True
  | LCutAs f A B    => forall x, A x -> exists y, EvalsTo f x y /\ B y
  end.

Definition EnvSat (rho : nat -> Tree) (E : Ev) : Prop :=
  forall l, InList l E -> LayerSat rho l.

Lemma envSat_base : forall rho, EnvSat rho E_base.
Proof. intros rho l Hl. destruct Hl. Qed.

Lemma envSat_cons : forall rho l E, LayerSat rho l -> EnvSat rho E -> EnvSat rho (l :: E).
Proof. intros rho l E Hl HE x [Heq | Hmem]; [subst x; exact Hl | exact (HE x Hmem)]. Qed.

Lemma envSat_agree_below : forall r1 r2 n E,
  (forall i, i < n -> r1 i = r2 i) -> evalLt n E -> EnvSat r1 E -> EnvSat r2 E.
Proof.
  intros r1 r2 n E Hag Hlt Hsat l Hl.
  pose proof (Hlt l Hl) as Hll.
  pose proof (Hsat l Hl) as Hls.
  destruct l; simpl in *; try exact I; try exact Hls.
  - rewrite <- (Hag n0 (proj1 Hll)). exact (grounds_agree_below r1 r2 n _ _ Hag (proj2 Hll) Hls).
  - destruct Hls as [t [Ha Hb]].
    exists t. split; apply (grounds_agree_below r1 r2 n); try assumption; [exact (proj1 Hll) | exact (proj2 Hll)].
  - destruct Hls as [tf [tx [ta [Hf [Hx [Ha He]]]]]].
    exists tf, tx, ta. repeat split; try exact He;
      apply (grounds_agree_below r1 r2 n); try assumption;
      [exact (proj1 Hll) | exact (proj1 (proj2 Hll)) | exact (proj2 (proj2 Hll))].
  - rewrite <- (Hag n0 Hll). exact Hls.
Qed.

Fixpoint resolveHead (E : Ev) (v : Val) : Val :=
  match E with
  | nil => v
  | LSubst u val :: rest => if valEq v (VSym u) then val else resolveHead rest v
  | _ :: rest => resolveHead rest v
  end.

Lemma resolveHead_preserves_grounds : forall rho E v tv,
  EnvSat rho E -> Grounds rho v tv -> Grounds rho (resolveHead E v) tv.
Proof.
  intros rho E v tv HE Hv.
  induction E as [|l rest IH]; [exact Hv |].
  assert (Hrest : EnvSat rho rest) by (intros x Hx; apply HE; right; exact Hx).
  destruct l; simpl; try (apply IH; exact Hrest).
  destruct (valEq v (VSym n)) eqn:Heq; [| apply IH; exact Hrest].
  apply valEq_iff in Heq. subst v.
  inversion Hv; subst.
  exact (HE (LSubst n v0) (or_introl eq_refl)).
Qed.

Lemma resolveHead_preserves_lt : forall n E v,
  evalLt n E -> valLt n v -> valLt n (resolveHead E v).
Proof.
  intros n E v HE Hv.
  induction E as [|l rest IH]; [exact Hv |].
  assert (Hrest : evalLt n rest) by (intros x Hx; apply HE; right; exact Hx).
  destruct l; simpl; try (apply IH; exact Hrest).
  destruct (valEq v (VSym n0)) eqn:Heq; [| apply IH; exact Hrest].
  exact (proj2 (HE (LSubst n0 v0) (or_introl eq_refl))).
Qed.

Fixpoint eqOracle (E : Ev) (a b : Val) : bool :=
  match E with
  | nil => valEq a b
  | LEqAssm x y :: rest =>
    if orb (andb (valEq a x) (valEq b y)) (andb (valEq a y) (valEq b x)) then true
    else eqOracle rest a b
  | _ :: rest => eqOracle rest a b
  end.

Lemma eqOracle_sound : forall rho E a b ta tb,
  EnvSat rho E -> Grounds rho a ta -> Grounds rho b tb -> eqOracle E a b = true -> ta = tb.
Proof.
  intros rho E a b ta tb HE Ha Hb Heq.
  induction E as [|l rest IH].
  - simpl in Heq. apply valEq_iff in Heq. subst b. exact (grounds_det rho a ta tb Ha Hb).
  - assert (Hrest : EnvSat rho rest) by (intros x Hx; apply HE; right; exact Hx).
    destruct l; simpl in Heq; try (apply IH; assumption).
    destruct (orb (andb (valEq a v) (valEq b v0)) (andb (valEq a v0) (valEq b v))) eqn:Hc;
      [| apply IH; assumption].
    destruct (HE (LEqAssm v v0) (or_introl eq_refl)) as [t [Hx Hy]].
    apply orb_true_iff_n in Hc. destruct Hc as [H1 | H2]; apply andb_true_iff_n in H1 || apply andb_true_iff_n in H2.
    + destruct H1 as [H1a H1b]. apply valEq_iff in H1a. apply valEq_iff in H1b. subst.
      rewrite (grounds_det rho v ta t Ha Hx), (grounds_det rho v0 tb t Hb Hy). reflexivity.
    + destruct H2 as [H2a H2b]. apply valEq_iff in H2a. apply valEq_iff in H2b. subst.
      rewrite (grounds_det rho v0 ta t Ha Hy), (grounds_det rho v tb t Hb Hx). reflexivity.
Qed.

Fixpoint lookupFact (E : Ev) (f x : Val) : option Val :=
  match E with
  | nil => None
  | LFact cf cx a :: rest =>
    if andb (valEq f cf) (valEq x cx) then Some a else lookupFact rest f x
  | _ :: rest => lookupFact rest f x
  end.

Lemma lookupFact_sound : forall rho E f x ans tf tx,
  EnvSat rho E -> Grounds rho f tf -> Grounds rho x tx ->
  lookupFact E f x = Some ans ->
  exists ta, Grounds rho ans ta /\ EvalsTo tf tx ta.
Proof.
  intros rho E f x ans tf tx HE Hf Hx Hl.
  induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : EnvSat rho rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hl; try (apply IH; assumption).
  destruct (andb (valEq f v) (valEq x v0)) eqn:Hc; [| apply IH; assumption].
  inversion Hl; subst v1.
  apply andb_true_iff_n in Hc. destruct Hc as [H1 H2].
  apply valEq_iff in H1. apply valEq_iff in H2. subst v v0.
  destruct (HE (LFact f x ans) (or_introl eq_refl)) as [tf' [tx' [ta [Hcf [Hcx [Ha He]]]]]].
  rewrite (grounds_det rho f tf tf' Hf Hcf), (grounds_det rho x tx tx' Hx Hcx).
  exists ta. split; assumption.
Qed.

Lemma lookupFact_lt : forall n E f x ans,
  evalLt n E -> lookupFact E f x = Some ans -> valLt n ans.
Proof.
  intros n E f x ans HE Hl.
  induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : evalLt n rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hl; try (apply IH; assumption).
  destruct (andb (valEq f v) (valEq x v0)); [| apply IH; assumption].
  inversion Hl; subst. exact (proj2 (proj2 (HE (LFact v v0 ans) (or_introl eq_refl)))).
Qed.

Fixpoint hitsTriWall (E : Ev) (f : Val) (u : nat) : bool :=
  match E with
  | nil => false
  | LAbstract w :: rest => orb (Nat.eqb w u) (hitsTriWall rest f u)
  | LQuotSym norm w :: rest => orb (andb (Nat.eqb w u) (negb (valEq f (VConc norm)))) (hitsTriWall rest f u)
  | _ :: rest => hitsTriWall rest f u
  end.

Fixpoint hitsAppWall (E : Ev) (u : nat) : bool :=
  match E with
  | nil => false
  | LAbstract w :: rest => orb (Nat.eqb w u) (hitsAppWall rest u)
  | _ :: rest => hitsAppWall rest u
  end.

Inductive SplitInfo : Type :=
  | SNone : SplitInfo
  | STree : SplitInfo
  | SData : (Tree -> Prop) -> list CaseBranch -> SplitInfo.

Fixpoint lookupSplit (E : Ev) (u : nat) : SplitInfo :=
  match E with
  | nil => SNone
  | LTreeSym w :: rest => if Nat.eqb w u then STree else lookupSplit rest u
  | LDataSym P cs w :: rest => if Nat.eqb w u then SData P cs else lookupSplit rest u
  | _ :: rest => lookupSplit rest u
  end.

Lemma lookupSplit_data_sat : forall rho E u P cs,
  EnvSat rho E -> lookupSplit E u = SData P cs -> P (rho u) /\ Covers P cs.
Proof.
  intros rho E u P cs HE Hs.
  induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : EnvSat rho rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hs; try (apply IH; assumption).
  - destruct (Nat.eqb n u); [discriminate | apply IH; assumption].
  - destruct (Nat.eqb n u) eqn:Heq; [| apply IH; assumption].
    apply eqb_eq_n in Heq. subst n.
    inversion Hs; subst.
    exact (HE (LDataSym P cs u) (or_introl eq_refl)).
Qed.

Fixpoint vDeliver (E : Ev) (v0 : Val) (st : list VFrame) {struct st} : VMachine :=
  match st with
  | nil => VMDone v0
  | VFTo arg :: rest => VMRun v0 arg rest
  | VFRes fn :: rest => VMRun fn v0 rest
  | VFS b x :: rest =>
    let v := resolveHead E v0 in
    if vKShaped v then vDeliver E (vSnd v) rest
    else if vKShaped b then VMRun v (vSnd b) rest
    else VMRun b x (VFRes v :: rest)
  end.

Lemma vDeliver_sound : forall rho E vs cs v0 tv,
  EnvSat rho E -> Grounds rho v0 tv -> GroundsStack rho vs cs ->
  exists mc, GroundsMachine rho (vDeliver E v0 vs) mc /\
    (forall r, Reaches mc r -> Reaches (mDeliver tv cs) r).
Proof.
  intros rho E vs cs v0 tv HE Hv Hs.
  generalize dependent tv. generalize dependent v0.
  induction Hs; intros v0 tv Hv.
  - exists (MDone tv). split; [constructor; exact Hv | intros r H; exact H].
  - destruct H; simpl.
    + exists (MRun tv ta cs). split; [constructor; assumption | intros r Hr; exact Hr].
    + exists (MRun tf tv cs). split; [constructor; assumption | intros r Hr; exact Hr].
    + pose proof (resolveHead_preserves_grounds rho E v0 tv HE Hv) as Hv'.
      destruct (vKShaped (resolveHead E v0)) eqn:Hkv.
      * destruct (grounds_vKShaped_true rho _ tv Hv' Hkv) as [w [Htv Hw]]. subst tv.
        destruct (IHHs (vSnd (resolveHead E v0)) w Hw) as [mc [Hgm Himp]].
        exists mc. split; [exact Hgm | exact Himp].
      * destruct (vKShaped b) eqn:Hkb.
        -- destruct (grounds_vKShaped_true rho b tb H Hkb) as [u [Htb Hu]]. subst tb.
           exists (MRun tv u cs). split; [constructor; assumption |].
           intros r Hr. destruct tv as [|vc | va w]; [exact Hr | exact Hr |].
           destruct va; [| exact Hr | exact Hr].
           apply reaches_iff_step in Hr. exact Hr.
        -- exists (MRun tb tx (FRes tv :: cs)).
           split; [constructor; [exact H | exact H0 | constructor; [constructor; exact Hv' | exact Hs]] |].
           intros r Hr.
           destruct tv as [|vc | va w].
           ++ destruct tb as [|bc | ba u]; [exact Hr | exact Hr |].
              destruct ba; [exact (reaches_res_b_k u tx TLeaf cs r Hr) | exact Hr | exact Hr].
           ++ destruct tb as [|bc | ba u]; [exact Hr | exact Hr |].
              destruct ba; [exact (reaches_res_b_k u tx (TStem vc) cs r Hr) | exact Hr | exact Hr].
           ++ destruct va; [exact (reaches_res_k_discard tb tx w cs r Hr) | |];
              destruct tb as [|bc | ba u]; try exact Hr;
              destruct ba; try exact Hr; exact (reaches_res_b_k u tx _ cs r Hr).
Qed.

Lemma vDeliver_lt : forall n E vs v0,
  evalLt n E -> valLt n v0 -> stackLt n vs -> machineLt n (vDeliver E v0 vs).
Proof.
  intros n E vs. induction vs as [|fr rest IH]; intros v0 HE Hv Hst; simpl.
  - exact Hv.
  - assert (Hflt : frameLt n fr) by (apply Hst; left; reflexivity).
    assert (Hrlt : stackLt n rest) by (intros z Hz; apply Hst; right; exact Hz).
    destruct fr as [arg | fn | b x]; simpl in Hflt.
    + repeat split; assumption.
    + repeat split; assumption.
    + pose proof (resolveHead_preserves_lt n E v0 HE Hv) as Hv'.
      destruct (vKShaped (resolveHead E v0)) eqn:Hkv.
      * apply IH; [exact HE | apply valLt_vSnd; exact Hv' | exact Hrlt].
      * destruct (vKShaped b) eqn:Hkb.
        -- repeat split; [exact Hv' | apply valLt_vSnd; exact (proj1 Hflt) | exact Hrlt].
        -- repeat split; [exact (proj1 Hflt) | exact (proj2 Hflt) |].
           intros z [Hz | Hz]; [subst z; exact Hv' | exact (Hrlt z Hz)].
Qed.

Fixpoint patMaxHole (p : Pat) : nat :=
  match p with
  | PLeaf => 0
  | PStem c => patMaxHole c
  | PFork l r => Nat.max (patMaxHole l) (patMaxHole r)
  | PHole w => S w
  end.

Fixpoint obligsMaxHole (obs : list ((Tree -> Prop) * nat)) : nat :=
  match obs with
  | nil => 0
  | ob :: rest => Nat.max (S (snd ob)) (obligsMaxHole rest)
  end.

Definition branchSpan (br : CaseBranch) : nat :=
  Nat.max (patMaxHole (brShape br)) (obligsMaxHole (brObligs br)).

Lemma patToVal_lt : forall offset span p,
  patMaxHole p <= span -> valLt (offset + span) (patToVal offset p).
Proof.
  intros offset span p. induction p; simpl; intro H.
  - exact I.
  - apply valLt_vStem. apply IHp. exact H.
  - apply valLt_vFork.
    + apply IHp1. exact (le_trans_n _ _ _ (le_max_l_n _ _) H).
    + apply IHp2. exact (le_trans_n _ _ _ (le_max_r_n _ _) H).
  - apply add_lt_mono_l. exact H.
Qed.

(* Core symbolic evaluator `runEv` (structurally recursive on `fuel : nat`) *)
Fixpoint runEv (E : Ev) (fuel : nat) (next : nat) (m : VMachine)
               (k : Ev -> nat -> nat -> Val -> Res) : Res :=
  match m with
  | VMDone v => k E 0 next v
  | VMRun f0 x0 stack =>
    match fuel with
    | 0 => RFail
    | S fl =>
      let f := resolveHead E f0 in
      let x := resolveHead E x0 in
      match lookupFact E f x with
      | Some ans => runEv E fl next (vDeliver E ans stack) k
      | None =>
        if isSym f then
          match f with
          | VSym u => if hitsAppWall E u then RFault else RFail
          | _ => RFail
          end
        else if vIsLeaf f then
          runEv E fl next (vDeliver E (vStem x) stack) k
        else if vIsStem f then
          runEv E fl next (vDeliver E (vFork (vChild f) x) stack) k
        else
          let a := vFst f in
          let b := vSnd f in
          if isSym a then RFail
          else if vIsLeaf a then
            runEv E fl next (vDeliver E b stack) k
          else if vIsStem a then
            let c := vChild a in
            if vKShaped c then
              let v := resolveHead E (vSnd c) in
              if vKShaped v then
                runEv E fl next (vDeliver E (vSnd v) stack) k
              else if vKShaped b then
                runEv E fl next (VMRun v (vSnd b) stack) k
              else
                runEv E fl next (VMRun b x (VFRes v :: stack)) k
            else
              runEv E fl next (VMRun c x (VFS b x :: stack)) k
          else
            if isSym x then
              match x with
              | VSym u =>
                if hitsTriWall E f u then RFault
                else
                  match lookupSplit E u with
                  | SNone => RFail
                  | STree =>
                    let E_l := withSubst u (VConc TLeaf) E in
                    let c_u := VSym next in
                    let E_s := withTreeSym next (withSubst u (vStem c_u) E) in
                    let l_u := VSym next in
                    let r_u := VSym (S next) in
                    let E_f := withTreeSym (S next) (withTreeSym next (withSubst u (vFork l_u r_u) E)) in
                    andThen
                      (runEv E_l fl next (VMRun f (VConc TLeaf) stack) k)
                      (andThen
                        (runEv E_s fl (S next) (VMRun f (vStem c_u) stack) k)
                        (runEv E_f fl (S (S next)) (VMRun f (vFork l_u r_u) stack) k))
                  | SData _ cs =>
                    eachBranch cs (fun br =>
                      let span := branchSpan br in
                      let sh := patToVal next (brShape br) in
                      let E1 := withSubst u sh E in
                      runEv E1 fl (next + span) (VMRun f sh stack) k)
                  end
              | _ => RFail
              end
            else if vIsLeaf x then
              runEv E fl next (vDeliver E (vFst a) stack) k
            else if vIsStem x then
              runEv E fl next (VMRun (vSnd a) (vChild x) stack) k
            else
              runEv E fl next (VMRun b (vFst x) (VFTo (vSnd x) :: stack)) k
      end
    end
  end.

(* ================================================================ *)
(* Fuel-Indexed Soundness `SoundEval` & Main Simulation Theorem     *)
(* ================================================================ *)

Definition ContSound (P : Tree -> Prop) (next0 : nat) (rho0 : nat -> Tree)
    (k : Ev -> nat -> nat -> Val -> Res) : Prop :=
  forall E' fl' next' v_s rho' v_c,
    (forall i, i < next0 -> rho0 i = rho' i) ->
    EnvSat rho' E' ->
    Grounds rho' v_s v_c ->
    k E' fl' next' v_s = RYes ->
    P v_c.

Definition SoundEval (fuel : nat) (E : Ev) : Prop :=
  forall fl next m mc P k rho,
    fl <= fuel ->
    evalLt next E ->
    machineLt next m ->
    EnvSat rho E ->
    GroundsMachine rho m mc ->
    ContSound P next rho k ->
    runEv E fl next m k = RYes ->
    exists v_c, Reaches mc v_c /\ P v_c.

Lemma contSound_extend : forall P next0 next1 r0 r1 k,
  next0 <= next1 ->
  (forall i, i < next0 -> r0 i = r1 i) ->
  ContSound P next0 r0 k ->
  ContSound P next1 r1 k.
Proof.
  intros P next0 next1 r0 r1 k Hle Hag Hk E' fl' next' v_s rho' v_c Hag' Hsat Hg Hyes.
  apply (Hk E' fl' next' v_s rho' v_c); try assumption.
  intros i Hi. rewrite (Hag i Hi). apply Hag'. exact (lt_le_trans_n i next0 next1 Hi Hle).
Qed.

Theorem sound_eval_all : forall fuel E, SoundEval fuel E.
Proof.
  induction fuel as [|fuel IH]; intros E fl next m mc P k rho Hfl HElt Hmlt Hsat Hgm Hk Hyes.
  - inversion Hfl; subst fl.
    destruct Hgm; simpl in Hyes; [| discriminate].
    exists tv. split; [apply reaches_done | exact (Hk E 0 next v rho tv (fun _ _ => eq_refl) Hsat H Hyes)].
  - destruct fl as [|fl'].
    + destruct Hgm; simpl in Hyes; [| discriminate].
      exists tv. split; [apply reaches_done | exact (Hk E 0 next v rho tv (fun _ _ => eq_refl) Hsat H Hyes)].
    + assert (Hfl'_le : fl' <= fuel) by (apply le_S_n_inv; exact Hfl).
      destruct Hgm; simpl in Hyes.
      * exists tv. split; [apply reaches_done | exact (Hk E 0 next v rho tv (fun _ _ => eq_refl) Hsat H Hyes)].
      * destruct Hmlt as [Hf0_lt [Hx0_lt Hst_lt]].
        pose proof (resolveHead_preserves_grounds rho E f tf Hsat H) as Hf1.
        pose proof (resolveHead_preserves_grounds rho E x tx Hsat H0) as Hx1.
        pose proof (resolveHead_preserves_lt next E f HElt Hf0_lt) as Hf1_lt.
        pose proof (resolveHead_preserves_lt next E x HElt Hx0_lt) as Hx1_lt.
        set (f1 := resolveHead E f) in *. clearbody f1.
        set (x1 := resolveHead E x) in *. clearbody x1.
        (* 1. Fact shortcut *)
        destruct (lookupFact E f1 x1) as [ans|] eqn:Hfact.
        -- destruct (lookupFact_sound rho E f1 x1 ans tf tx Hsat Hf1 Hx1 Hfact) as [ta [Hans Hev]].
           pose proof (lookupFact_lt next E f1 x1 ans HElt Hfact) as Hans_lt.
           destruct (vDeliver_sound rho E vs cs ans ta Hsat Hans H1) as [mc' [Hgm' Himp]].
           pose proof (vDeliver_lt next E vs ans HElt Hans_lt Hst_lt) as Hdel_lt.
           destruct (IH E fl' next _ mc' P k rho Hfl'_le HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
           exists vc. split; [exact (reaches_of_evalsTo tf tx ta cs vc Hev (Himp vc Hrc)) | exact HP].
        -- (* 2. Symbolic head *)
           destruct (isSym f1) eqn:Hsymf.
           ++ destruct f1; try discriminate.
              destruct (hitsAppWall E n); discriminate.
           ++ destruct (grounds_non_sym_cases rho f1 tf Hf1 Hsymf)
                as [[Hleaf Htf] | [[Hnl [Hstem [ct [Htf Hcg]]]] | [Hnl [Hns [Hfork [at_ [bt [Htf [Hag Hbg]]]]]]]]];
              subst tf.
              ** (* Leaf build *)
                 rewrite Hleaf in Hyes.
                 destruct (vDeliver_sound rho E vs cs (vStem x1) (TStem tx) Hsat (grounds_vStem rho x1 tx Hx1) H1) as [mc' [Hgm' Himp]].
                 pose proof (vDeliver_lt next E vs (vStem x1) HElt (valLt_vStem next x1 Hx1_lt) Hst_lt) as Hdel_lt.
                 destruct (IH E fl' next _ mc' P k rho Hfl'_le HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                 exists vc. split; [| exact HP].
                 rewrite <- reaches_of_settle, mSettle_leaf, reaches_of_settle. exact (Himp vc Hrc).
              ** (* Stem build *)
                 rewrite Hnl, Hstem in Hyes.
                 destruct (vDeliver_sound rho E vs cs (vFork (vChild f1) x1) (TFork ct tx)
                   Hsat (grounds_vFork rho _ _ ct tx Hcg Hx1) H1) as [mc' [Hgm' Himp]].
                 pose proof (vDeliver_lt next E vs (vFork (vChild f1) x1)
                   HElt (valLt_vFork next _ _ (valLt_vChild next f1 Hf1_lt) Hx1_lt) Hst_lt) as Hdel_lt.
                 destruct (IH E fl' next _ mc' P k rho Hfl'_le HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                 exists vc. split; [| exact HP].
                 rewrite <- reaches_of_settle, mSettle_stem, reaches_of_settle. exact (Himp vc Hrc).
              ** (* Fork head `TFork at_ bt` *)
                 rewrite Hnl, Hns in Hyes.
                 pose proof (valLt_vFst next f1 Hf1_lt) as Ha_lt.
                 pose proof (valLt_vSnd next f1 Hf1_lt) as Hb_lt.
                 rename Hag into Ha_g. rename Hbg into Hb_g.
                 set (a := vFst f1) in *. clearbody a.
                 set (b := vSnd f1) in *. clearbody b.
                 destruct (isSym a) eqn:Hsyma; [discriminate |].
                 destruct (grounds_non_sym_cases rho a at_ Ha_g Hsyma)
                   as [[Hal Hat] | [[Hanl [Has [ct [Hat Hcg]]]] | [Hanl [Hans [_ [lt_ [st_ [Hat [Hlg Hsg]]]]]]]]];
                 subst at_.
                 --- (* K rule *)
                     rewrite Hal in Hyes.
                     destruct (vDeliver_sound rho E vs cs b bt Hsat Hb_g H1) as [mc' [Hgm' Himp]].
                     pose proof (vDeliver_lt next E vs b HElt Hb_lt Hst_lt) as Hdel_lt.
                     destruct (IH E fl' next _ mc' P k rho Hfl'_le HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                     exists vc. split; [| exact HP].
                     apply reaches_of_step. exact (Himp vc Hrc).
                 --- (* S rule *)
                     rewrite Hanl, Has in Hyes.
                     pose proof (valLt_vChild next a Ha_lt) as Hc_lt.
                     set (c := vChild a) in *. clearbody c.
                     destruct (vKShaped c) eqn:Hkc.
                     +++ destruct (grounds_vKShaped_true rho c ct Hcg Hkc) as [vt [Hct Hvg0]]. subst ct.
                         pose proof (resolveHead_preserves_grounds rho E (vSnd c) vt Hsat Hvg0) as Hvg.
                         pose proof (resolveHead_preserves_lt next E (vSnd c) HElt (valLt_vSnd next c Hc_lt)) as Hv_lt.
                         set (v := resolveHead E (vSnd c)) in *. clearbody v.
                         destruct (vKShaped v) eqn:Hkv.
                         *** destruct (grounds_vKShaped_true rho v vt Hvg Hkv) as [wt [Hvt Hwg]]. subst vt.
                             destruct (vDeliver_sound rho E vs cs (vSnd v) wt Hsat Hwg H1) as [mc' [Hgm' Himp]].
                             pose proof (vDeliver_lt next E vs (vSnd v) HElt (valLt_vSnd next v Hv_lt) Hst_lt) as Hdel_lt.
                             destruct (IH E fl' next _ mc' P k rho Hfl'_le HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                             exists vc. split; [| exact HP].
                             apply reaches_of_step. exact (Himp vc Hrc).
                         *** destruct (vKShaped b) eqn:Hkb.
                             ---- destruct (grounds_vKShaped_true rho b bt Hb_g Hkb) as [ut [Hbt Hug]]. subst bt.
                                  assert (Hmlt' : machineLt next (VMRun v (vSnd b) vs))
                                    by (repeat split; [exact Hv_lt | apply valLt_vSnd; exact Hb_lt | exact Hst_lt]).
                                  assert (Hgm' : GroundsMachine rho (VMRun v (vSnd b) vs) (MRun vt ut cs))
                                    by (constructor; assumption).
                                  destruct (IH E fl' next _ _ P k rho Hfl'_le HElt Hmlt' Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                                  exists vc. split; [| exact HP].
                                  apply reaches_of_step.
                                  destruct vt as [|vc1 | va w]; [exact Hrc | exact Hrc |].
                                  destruct va; [apply reaches_iff_step in Hrc; exact Hrc | exact Hrc | exact Hrc].
                             ---- assert (Hmlt' : machineLt next (VMRun b x1 (VFRes v :: vs))).
                                  { repeat split; [exact Hb_lt | exact Hx1_lt |].
                                    intros z [Hz | Hz]; [subst z; exact Hv_lt | exact (Hst_lt z Hz)]. }
                                  assert (Hgm' : GroundsMachine rho (VMRun b x1 (VFRes v :: vs)) (MRun bt tx (FRes vt :: cs)))
                                    by (constructor; [exact Hb_g | exact Hx1 | constructor; [constructor; exact Hvg | exact H1]]).
                                  destruct (IH E fl' next _ _ P k rho Hfl'_le HElt Hmlt' Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                                  exists vc. split; [| exact HP].
                                  apply reaches_of_step.
                                  destruct vt as [|vc1 | va w].
                                  ++++ destruct bt as [|bc | ba u]; [exact Hrc | exact Hrc |].
                                       destruct ba; [exact (reaches_res_b_k u tx TLeaf cs vc Hrc) | exact Hrc | exact Hrc].
                                  ++++ destruct bt as [|bc | ba u]; [exact Hrc | exact Hrc |].
                                       destruct ba; [exact (reaches_res_b_k u tx (TStem vc1) cs vc Hrc) | exact Hrc | exact Hrc].
                                  ++++ destruct va; [exact (reaches_res_k_discard bt tx w cs vc Hrc) | |];
                                       destruct bt as [|bc | ba u]; try exact Hrc;
                                       destruct ba; try exact Hrc; exact (reaches_res_b_k u tx _ cs vc Hrc).
                     +++ (* General S rule *)
                         assert (Hmlt' : machineLt next (VMRun c x1 (VFS b x1 :: vs))).
                         { repeat split; [exact Hc_lt | exact Hx1_lt |].
                           intros z [Hz | Hz]; [subst z; split; assumption | exact (Hst_lt z Hz)]. }
                         assert (Hgm' : GroundsMachine rho (VMRun c x1 (VFS b x1 :: vs)) (MRun ct tx (FS bt tx :: cs)))
                           by (constructor; [exact Hcg | exact Hx1 | constructor; [constructor; assumption | exact H1]]).
                         destruct (IH E fl' next _ _ P k rho Hfl'_le HElt Hmlt' Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                         exists vc. split; [| exact HP].
                         apply reaches_of_step.
                         destruct ct as [|cc | ca vt]; [exact Hrc | exact Hrc |].
                         destruct ca; [| exact Hrc | exact Hrc].
                         apply reaches_iff_step in Hrc.
                         destruct vt as [|vc1 | va w]; [| | destruct va].
                         *** destruct bt as [|bc | ba u]; [exact Hrc | exact Hrc | destruct ba; exact Hrc].
                         *** destruct bt as [|bc | ba u]; [exact Hrc | exact Hrc | destruct ba; exact Hrc].
                         *** exact Hrc.
                         *** destruct bt as [|bc | ba u]; [exact Hrc | exact Hrc | destruct ba; exact Hrc].
                         *** destruct bt as [|bc | ba u]; [exact Hrc | exact Hrc | destruct ba; exact Hrc].
                 --- (* Triage rule *)
                     rewrite Hanl, Hans in Hyes.
                     destruct (isSym x1) eqn:Hsymx.
                     +++ destruct x1 as [| | | u |]; try discriminate.
                         inversion Hx1; subst tx.
                         destruct (hitsTriWall E f1 u) eqn:Hwall; [discriminate |].
                         destruct (lookupSplit E u) as [| | Pd csd] eqn:Hsp; [discriminate | |].
                         *** (* 3-way Tree split *)
                             apply andThen_yes_iff in Hyes. destruct Hyes as [Hy_l Hy_sf].
                             apply andThen_yes_iff in Hy_sf. destruct Hy_sf as [Hy_s Hy_f].
                             destruct (rho u) as [|c0 | l0 r0] eqn:Hru.
                             ---- assert (HE_lt : evalLt next (withSubst u (VConc TLeaf) E)).
                                  { intros ly [Hly | Hly]; [subst ly; split; [exact Hx1_lt | exact I] | exact (HElt ly Hly)]. }
                                  assert (HE_sat : EnvSat rho (withSubst u (VConc TLeaf) E)).
                                  { apply envSat_cons; [simpl; rewrite Hru; constructor | exact Hsat]. }
                                  assert (Hmlt' : machineLt next (VMRun f1 (VConc TLeaf) vs))
                                    by (split; [exact Hf1_lt | split; [exact I | exact Hst_lt]]).
                                  assert (Hgm' : GroundsMachine rho (VMRun f1 (VConc TLeaf) vs) (MRun (TFork (TFork lt_ st_) bt) TLeaf cs))
                                    by (constructor; [exact Hf1 | constructor | exact H1]).
                                  exact (IH _ fl' next _ _ P k rho Hfl'_le HE_lt Hmlt' HE_sat Hgm' Hk Hy_l).
                             ---- set (rho' := fun i => if Nat.eqb i next then c0 else rho i).
                                  assert (Hag : forall i, i < next -> rho i = rho' i).
                                  { intros i Hi. unfold rho'.
                                    rewrite (eqb_neq_false i next (lt_neq_n i next Hi)). reflexivity. }
                                  assert (Hle1 : next <= S next) by (apply le_S, le_n).
                                  assert (HE_lt : evalLt (S next) (withTreeSym next (withSubst u (vStem (VSym next)) E))).
                                  { intros ly [Hly | [Hly | Hly]].
                                    - subst ly. apply le_n.
                                    - subst ly. split; [exact (lt_le_trans_n u next (S next) Hx1_lt Hle1) | apply le_n].
                                    - exact (evalLt_mono next (S next) E Hle1 HElt ly Hly). }
                                  assert (HE_sat : EnvSat rho' (withTreeSym next (withSubst u (vStem (VSym next)) E))).
                                  { apply envSat_cons; [exact I |].
                                    apply envSat_cons; [| exact (envSat_agree_below rho rho' next E Hag HElt Hsat)].
                                    simpl. rewrite <- (Hag u Hx1_lt), Hru.
                                    assert (Hc0 : rho' next = c0) by (unfold rho'; rewrite eqb_refl_n; reflexivity).
                                    rewrite <- Hc0. constructor. constructor. }
                                  assert (Hmlt' : machineLt (S next) (VMRun f1 (vStem (VSym next)) vs))
                                    by (repeat split; [exact (valLt_mono next (S next) f1 Hle1 Hf1_lt) | apply le_n | exact (stackLt_mono next (S next) vs Hle1 Hst_lt)]).
                                  assert (Hgm' : GroundsMachine rho' (VMRun f1 (vStem (VSym next)) vs)
                                      (MRun (TFork (TFork lt_ st_) bt) (TStem c0) cs)).
                                  { constructor.
                                    - exact (grounds_agree_below rho rho' next f1 _ Hag Hf1_lt Hf1).
                                    - assert (Hc0 : rho' next = c0) by (unfold rho'; rewrite eqb_refl_n; reflexivity).
                                      rewrite <- Hc0. constructor. constructor.
                                    - exact (groundsStack_agree_below rho rho' next vs cs Hag Hst_lt H1). }
                                  exact (IH _ fl' (S next) _ _ P k rho' Hfl'_le HE_lt Hmlt' HE_sat Hgm'
                                    (contSound_extend P next (S next) rho rho' k Hle1 Hag Hk) Hy_s).
                             ---- set (rho' := fun i => if Nat.eqb i next then l0 else if Nat.eqb i (S next) then r0 else rho i).
                                  assert (Hle2 : next <= S (S next)) by (apply le_S, le_S, le_n).
                                  assert (Hag : forall i, i < next -> rho i = rho' i).
                                  { intros i Hi. unfold rho'.
                                    rewrite (eqb_neq_false i next (lt_neq_n i next Hi)).
                                    rewrite (eqb_neq_false i (S next) (lt_neq_n i (S next) (le_S _ _ Hi))).
                                    reflexivity. }
                                  assert (HE_lt : evalLt (S (S next))
                                      (withTreeSym (S next) (withTreeSym next (withSubst u (vFork (VSym next) (VSym (S next))) E)))).
                                  { intros ly [Hly | [Hly | [Hly | Hly]]].
                                    - subst ly. apply le_n.
                                    - subst ly. apply le_S, le_n.
                                    - subst ly. split; [exact (lt_le_trans_n u next _ Hx1_lt Hle2) | split; [apply le_S, le_n | apply le_n]].
                                    - exact (evalLt_mono next (S (S next)) E Hle2 HElt ly Hly). }
                                  assert (Hl0 : rho' next = l0) by (unfold rho'; rewrite eqb_refl_n; reflexivity).
                                  assert (Hr0 : rho' (S next) = r0).
                                  { unfold rho'.
                                    rewrite (eqb_neq_false (S next) next (S_neq_n next)), eqb_refl_n. reflexivity. }
                                  assert (Hfg : Grounds rho' (vFork (VSym next) (VSym (S next))) (TFork l0 r0)).
                                  { rewrite <- Hl0, <- Hr0. constructor; constructor. }
                                  assert (HE_sat : EnvSat rho'
                                      (withTreeSym (S next) (withTreeSym next (withSubst u (vFork (VSym next) (VSym (S next))) E)))).
                                  { apply envSat_cons; [exact I |].
                                    apply envSat_cons; [exact I |].
                                    apply envSat_cons; [simpl; rewrite <- (Hag u Hx1_lt), Hru; exact Hfg
                                      | exact (envSat_agree_below rho rho' next E Hag HElt Hsat)]. }
                                  assert (Hmlt' : machineLt (S (S next)) (VMRun f1 (vFork (VSym next) (VSym (S next))) vs))
                                    by (repeat split; [exact (valLt_mono next _ f1 Hle2 Hf1_lt) | apply le_S, le_n | apply le_n | exact (stackLt_mono next _ vs Hle2 Hst_lt)]).
                                  assert (Hgm' : GroundsMachine rho' (VMRun f1 (vFork (VSym next) (VSym (S next))) vs)
                                      (MRun (TFork (TFork lt_ st_) bt) (TFork l0 r0) cs))
                                    by (constructor; [exact (grounds_agree_below rho rho' next f1 _ Hag Hf1_lt Hf1) | exact Hfg | exact (groundsStack_agree_below rho rho' next vs cs Hag Hst_lt H1)]).
                                  exact (IH _ fl' (S (S next)) _ _ P k rho' Hfl'_le HE_lt Hmlt' HE_sat Hgm'
                                    (contSound_extend P next (S (S next)) rho rho' k Hle2 Hag Hk) Hy_f).
                         *** (* Derived-cases `withData` split via `Covers Pd csd` *)
                             destruct (lookupSplit_data_sat rho E u Pd csd Hsat Hsp) as [HPu Hcov].
                             destruct (Hcov (rho u) HPu) as [br [Hbr_mem [sig [Hsh_eq _]]]].
                             pose proof (eachBranch_yes csd _ Hyes br Hbr_mem) as Hy_br.
                             set (span := branchSpan br).
                             set (rho' := fun i => if Nat.ltb i next then rho i else sig (i - next)).
                             assert (Hag : forall i, i < next -> rho i = rho' i).
                             { intros i Hi. unfold rho'.
                               destruct (Nat.ltb i next) eqn:Hltb; [reflexivity |].
                               exfalso. apply ltb_lt_n in Hi. rewrite Hi in Hltb. discriminate. }
                             assert (Hlesp : next <= next + span) by apply le_add_r.
                             assert (Hsh_lt : valLt (next + span) (patToVal next (brShape br)))
                               by (apply patToVal_lt; apply le_max_l_n).
                             assert (HE1_lt : evalLt (next + span) (withSubst u (patToVal next (brShape br)) E)).
                             { intros ly [Hly | Hly].
                               - subst ly. split; [exact (lt_le_trans_n u next _ Hx1_lt Hlesp) | exact Hsh_lt].
                               - exact (evalLt_mono next _ E Hlesp HElt ly Hly). }
                             assert (Hpat_g : Grounds rho' (patToVal next (brShape br)) (rho u)).
                             { pose proof (grounds_patToVal rho' next (brShape br)) as Hpg.
                               assert (Hinst : instPat (fun w => rho' (next + w)) (brShape br) = instPat sig (brShape br)).
                               { apply instPat_agree. intros w _. unfold rho'.
                                 rewrite (ltb_ge_false (next + w) next (le_add_r next w)).
                                 rewrite add_sub_cancel_l. reflexivity. }
                               rewrite Hinst, Hsh_eq in Hpg. exact Hpg. }
                             assert (HE1_sat : EnvSat rho' (withSubst u (patToVal next (brShape br)) E)).
                             { apply envSat_cons; [simpl; rewrite <- (Hag u Hx1_lt); exact Hpat_g
                                 | exact (envSat_agree_below rho rho' next E Hag HElt Hsat)]. }
                             assert (Hmlt' : machineLt (next + span) (VMRun f1 (patToVal next (brShape br)) vs))
                               by (repeat split; [exact (valLt_mono next _ f1 Hlesp Hf1_lt) | exact Hsh_lt | exact (stackLt_mono next _ vs Hlesp Hst_lt)]).
                             assert (Hgm' : GroundsMachine rho' (VMRun f1 (patToVal next (brShape br)) vs)
                                 (MRun (TFork (TFork lt_ st_) bt) (rho u) cs))
                               by (constructor; [exact (grounds_agree_below rho rho' next f1 _ Hag Hf1_lt Hf1) | exact Hpat_g | exact (groundsStack_agree_below rho rho' next vs cs Hag Hst_lt H1)]).
                             exact (IH _ fl' (next + span) _ _ P k rho' Hfl'_le HE1_lt Hmlt' HE1_sat Hgm'
                               (contSound_extend P next (next + span) rho rho' k Hlesp Hag Hk) Hy_br).
                     +++ (* Concrete triage dispatch *)
                         destruct (grounds_non_sym_cases rho x1 tx Hx1 Hsymx)
                           as [[Hxl Htx] | [[Hxnl [Hxs [cxt [Htx Hcxg]]]] | [Hxnl [Hxns [_ [lxt [rxt [Htx [Hlxg Hrxg]]]]]]]]];
                         subst tx.
                         *** (* Triage-leaf *)
                             rewrite Hxl in Hyes.
                             destruct (vDeliver_sound rho E vs cs (vFst a) lt_ Hsat Hlg H1) as [mc' [Hgm' Himp]].
                             pose proof (vDeliver_lt next E vs (vFst a) HElt (valLt_vFst next a Ha_lt) Hst_lt) as Hdel_lt.
                             destruct (IH E fl' next _ mc' P k rho Hfl'_le HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                             exists vc. split; [apply reaches_of_step; exact (Himp vc Hrc) | exact HP].
                         *** (* Triage-stem *)
                             rewrite Hxnl, Hxs in Hyes.
                             assert (Hmlt' : machineLt next (VMRun (vSnd a) (vChild x1) vs))
                               by (repeat split; [apply valLt_vSnd; exact Ha_lt | apply valLt_vChild; exact Hx1_lt | exact Hst_lt]).
                             assert (Hgm' : GroundsMachine rho (VMRun (vSnd a) (vChild x1) vs) (MRun st_ cxt cs))
                               by (constructor; assumption).
                             destruct (IH E fl' next _ _ P k rho Hfl'_le HElt Hmlt' Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                             exists vc. split; [apply reaches_of_step; exact Hrc | exact HP].
                         *** (* Triage-fork *)
                             rewrite Hxnl, Hxns in Hyes.
                             assert (Hmlt' : machineLt next (VMRun b (vFst x1) (VFTo (vSnd x1) :: vs))).
                             { repeat split; [exact Hb_lt | apply valLt_vFst; exact Hx1_lt |].
                               intros z [Hz | Hz]; [subst z; apply valLt_vSnd; exact Hx1_lt | exact (Hst_lt z Hz)]. }
                             assert (Hgm' : GroundsMachine rho (VMRun b (vFst x1) (VFTo (vSnd x1) :: vs))
                                 (MRun bt lxt (FTo rxt :: cs)))
                               by (constructor; [exact Hb_g | exact Hlxg | constructor; [constructor; exact Hrxg | exact H1]]).
                             destruct (IH E fl' next _ _ P k rho Hfl'_le HElt Hmlt' Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                             exists vc. split; [apply reaches_of_step; exact Hrc | exact HP].
Qed.

(* ================================================================ *)
(* Evaluator-Map Validity Theorems (`Ev -> Ev` Morphisms)       *)
(* ================================================================ *)

Definition ValidMap (M : EvMap) : Prop :=
  forall n E, SoundEval n E -> SoundEval n (M E).

Theorem sound_base : forall n, SoundEval n E_base.
Proof. intro n. apply sound_eval_all. Qed.

Theorem valid_with_subst : forall u val, ValidMap (withSubst u val).
Proof. intros u val n E _. apply sound_eval_all. Qed.

Theorem valid_with_eq : forall a b, ValidMap (withEq a b).
Proof. intros a b n E _. apply sound_eval_all. Qed.

Theorem valid_with_fact : forall f x ans, ValidMap (withFact f x ans).
Proof. intros f x ans n E _. apply sound_eval_all. Qed.

Theorem valid_with_tree_sym : forall u, ValidMap (withTreeSym u).
Proof. intros u n E _. apply sound_eval_all. Qed.

Theorem valid_with_data : forall P cs u, ValidMap (withData P cs u).
Proof. intros P cs u n E _. apply sound_eval_all. Qed.

Theorem valid_with_abstract : forall u, ValidMap (withAbstract u).
Proof. intros u n E _. apply sound_eval_all. Qed.

Theorem valid_with_quot_sym : forall norm u, ValidMap (withQuotSym norm u).
Proof. intros norm u n E _. apply sound_eval_all. Qed.

Theorem valid_with_as : forall f A B, ValidMap (withAs f A B).
Proof. intros f A B n E _. apply sound_eval_all. Qed.

Theorem valid_map_id : ValidMap (fun E => E).
Proof. intros n E H. exact H. Qed.

Theorem valid_map_comp : forall M1 M2,
  ValidMap M1 -> ValidMap M2 -> ValidMap (fun E => M2 (M1 E)).
Proof. intros M1 M2 H1 H2 n E HE. apply H2, H1, HE. Qed.

(* Wall enforcement theorems *)
Theorem abstract_wall_blocks_app : forall u E fl next x st k,
  lookupFact (withAbstract u E) (VSym u) (resolveHead (withAbstract u E) x) = None ->
  resolveHead (withAbstract u E) (VSym u) = VSym u ->
  runEv (withAbstract u E) (S fl) next (VMRun (VSym u) x st) k = RFault.
Proof.
  intros u E fl next x st k Hnf Hres.
  cbn [runEv]. rewrite Hres, Hnf. simpl. rewrite eqb_refl_n. reflexivity.
Qed.

Theorem quot_wall_blocks_tri : forall norm l s b u E fl next st k,
  TFork (TFork l s) b <> norm ->
  lookupFact (withQuotSym norm u E) (VConc (TFork (TFork l s) b)) (VSym u) = None ->
  resolveHead (withQuotSym norm u E) (VConc (TFork (TFork l s) b)) = VConc (TFork (TFork l s) b) ->
  resolveHead (withQuotSym norm u E) (VSym u) = VSym u ->
  runEv (withQuotSym norm u E) (S fl) next (VMRun (VConc (TFork (TFork l s) b)) (VSym u) st) k = RFault.
Proof.
  intros norm l s b u E fl next st k Hne Hnf Hrf Hru.
  cbn [runEv]. rewrite Hrf, Hru, Hnf.
  cbn [isSym vIsLeaf vIsStem vFst vSnd withQuotSym hitsTriWall].
  assert (Hveq : valEq (VConc (TFork (TFork l s) b)) (VConc norm) = false).
  { destruct (valEq (VConc (TFork (TFork l s) b)) (VConc norm)) eqn:Heq; [| reflexivity].
    exfalso. apply Hne. apply valEq_iff in Heq. inversion Heq. reflexivity. }
  rewrite eqb_refl_n, Hveq. reflexivity.
Qed.

(* ================================================================ *)
(* 7. Recursive `Pi` Soundness (`with_rec`), Cut & Global Soundness *)
(* ================================================================ *)

Theorem valid_with_rec_total : forall k (P : list Tree -> Prop) (Q : list Tree -> Tree -> Prop)
    (f : list Tree -> Tree -> Prop),
  (forall xs, length xs = k -> P xs ->
    (forall ys, LexRelK k ys xs -> P ys -> exists v, f ys v /\ Q ys v) ->
    exists v, f xs v /\ Q xs v) ->
  forall xs, length xs = k -> P xs -> exists v, f xs v /\ Q xs v.
Proof.
  intros k P Q f Hstep xs.
  induction (lexLt_wf k xs) as [xs _ IH].
  intros Hlen HP.
  apply Hstep; [exact Hlen | exact HP |].
  intros ys Hlt HPy.
  apply (IH ys Hlt (proj1 Hlt) HPy).
Qed.

Theorem valid_with_rec_total_rtl : forall k (P : list Tree -> Prop) (Q : list Tree -> Tree -> Prop)
    (f : list Tree -> Tree -> Prop),
  (forall xs, length xs = k -> P xs ->
    (forall ys, LexRelRtlK k ys xs -> P ys -> exists v, f ys v /\ Q ys v) ->
    exists v, f xs v /\ Q xs v) ->
  forall xs, length xs = k -> P xs -> exists v, f xs v /\ Q xs v.
Proof.
  intros k P Q f Hstep xs.
  induction (lexLt_rtl_wf k xs) as [xs _ IH].
  intros Hlen HP.
  apply Hstep; [exact Hlen | exact HP |].
  intros ys Hlt HPy.
  apply (IH ys Hlt (proj1 Hlt) HPy).
Qed.

Theorem valid_with_rec_partial : forall (A B : Tree -> Prop) (f : Tree),
  (forall n, (forall k, k < n -> forall x v, A x -> mAdvance k (mStart f x) = MDone v -> B v) ->
             forall x v, A x -> mAdvance n (mStart f x) = MDone v -> B v) ->
  forall x v, A x -> EvalsTo f x v -> B v.
Proof.
  intros A B f Hstep x v HA [n Hn].
  assert (Hall : forall m, forall x0 v0, A x0 -> mAdvance m (mStart f x0) = MDone v0 -> B v0).
  - intro m. induction (lt_wf_n m) as [m _ IH].
    exact (Hstep m IH).
  - exact (Hall n x v HA Hn).
Qed.

Theorem valid_as_cut : forall T f (A B : Tree -> Prop),
  (forall x, A x -> exists y, EvalsTo f x y /\ B y) ->
  forall x, A x -> exists y, EvalsTo (asComb T f) x y /\ B y.
Proof.
  intros T f A B Hf x Hx.
  destruct (Hf x Hx) as [y [Hev HB]].
  exists y. split; [apply asComb_evals_iff; exact Hev | exact HB].
Qed.

Inductive Ty : Type :=
  | TyAny       : Ty
  | TyTree      : Ty
  | TyData      : (Tree -> Prop) -> list CaseBranch -> Ty
  | TyPi        : Ty -> Ty -> Ty
  | TyPartialPi : Ty -> Ty -> Ty
  | TySigma     : Ty -> Ty -> Ty
  | TyRefine    : Ty -> (Tree -> Prop) -> Ty
  | TyEq        : Tree -> Tree -> Ty.

Fixpoint SemInhab (v : Tree) (T : Ty) : Prop :=
  match T with
  | TyAny           => True
  | TyTree          => True
  | TyData P _      => P v
  | TyPi A B        => forall x, SemInhab x A -> exists y, EvalsTo v x y /\ SemInhab y B
  | TyPartialPi A B => forall x y, SemInhab x A -> EvalsTo v x y -> SemInhab y B
  | TySigma A B     => exists a b, v = TFork a b /\ SemInhab a A /\ SemInhab b B
  | TyRefine A P    => SemInhab v A /\ P v
  | TyEq a b        => v = TLeaf /\ a = b
  end.

Definition Refuted (v : Tree) (T : Ty) : Prop :=
  match T with
  | TyAny           => False
  | TyTree          => False
  | TyData P _      => ~ P v
  | TyPi A B        => exists x, SemInhab x A /\ ~ (exists y, EvalsTo v x y /\ SemInhab y B)
  | TyPartialPi A B => exists x y, SemInhab x A /\ EvalsTo v x y /\ ~ SemInhab y B
  | TySigma A B     => ~ (exists a b, v = TFork a b /\ SemInhab a A /\ SemInhab b B)
  | TyRefine A P    => ~ (SemInhab v A /\ P v)
  | TyEq a b        => ~ (v = TLeaf /\ a = b)
  end.

Theorem sem_inhab_not_refuted : forall v T, SemInhab v T -> ~ Refuted v T.
Proof.
  intros v T H. destruct T; simpl in *; intro Hr; try exact Hr; try (exact (Hr H)).
  - destruct Hr as [x [HA Hbad]]. exact (Hbad (H x HA)).
  - destruct Hr as [x [y [HA [Hev Hbad]]]]. exact (Hbad (H x y HA Hev)).
Qed.

Theorem global_soundness_pi : forall fuel f A B cs kB,
  Covers (fun x => SemInhab x A) cs ->
  (forall E' fl' next' v_s rho' v_c,
    EnvSat rho' E' -> Grounds rho' v_s v_c -> kB E' fl' next' v_s = RYes -> SemInhab v_c B) ->
  runEv (withData (fun x => SemInhab x A) cs 0 E_base) fuel 1
        (VMRun (VConc f) (VSym 0) nil) kB = RYes ->
  SemInhab f (TyPi A B) /\ ~ Refuted f (TyPi A B).
Proof.
  intros fuel f A B cs kB Hcov HkB Hchk.
  assert (Hsem : SemInhab f (TyPi A B)).
  - intros x Hx.
    set (rho := fun (_ : nat) => x).
    assert (Hsat : EnvSat rho (withData (fun y => SemInhab y A) cs 0 E_base)).
    { apply envSat_cons; [split; assumption | apply envSat_base]. }
    assert (HElt : evalLt 1 (withData (fun y => SemInhab y A) cs 0 E_base)).
    { intros l [Hl | Hl]; [subst l; apply le_n | destruct Hl]. }
    assert (Hmlt : machineLt 1 (VMRun (VConc f) (VSym 0) nil)).
    { split; [exact I | split; [apply le_n | intros fr H; destruct H]]. }
    assert (Hgm : GroundsMachine rho (VMRun (VConc f) (VSym 0) nil) (mStart f x)).
    { constructor; [constructor | constructor | constructor]. }
    assert (Hcs : ContSound (fun y => SemInhab y B) 1 rho kB).
    { intros E' fl' next' v_s rho' v_c _ HE' Hg Hy. exact (HkB E' fl' next' v_s rho' v_c HE' Hg Hy). }
    exact (sound_eval_all fuel _ fuel 1 _ _ _ _ rho (le_n fuel) HElt Hmlt Hsat Hgm Hcs Hchk).
  - split; [exact Hsem | exact (sem_inhab_not_refuted f (TyPi A B) Hsem)].
Qed.

(* ================================================================ *)
(* 8. Extensible `meta.ext` Layers: Usage, Effects, Sensitivity, Cap*)
(* ================================================================ *)

Lemma leb_le_n : forall a b, Nat.leb a b = true <-> a <= b.
Proof.
  induction a; destruct b; simpl; split; intro H; try discriminate.
  - apply le_0_n.
  - reflexivity.
  - apply le_0_n.
  - reflexivity.
  - inversion H.
  - apply le_n_S. apply IHa. exact H.
  - apply IHa. apply le_S_n_inv. exact H.
Qed.

Lemma add_le_add_n : forall a b c d, a <= b -> c <= d -> a + c <= b + d.
Proof.
  intros a b c d H1 H2.
  apply (le_trans_n (a + c) (b + c) (b + d)).
  - apply add_le_mono_r. exact H1.
  - apply add_le_mono_l. exact H2.
Qed.

Lemma mul_le_mono_l_n : forall p a b, a <= b -> p * a <= p * b.
Proof.
  induction p; intros a b H; simpl; [apply le_n | apply add_le_add_n; [exact H | apply IHp; exact H]].
Qed.

Lemma add_assoc_n : forall x y z, x + (y + z) = (x + y) + z.
Proof.
  induction x; intros y z; simpl; [reflexivity | f_equal; apply IHx].
Qed.

Lemma mul_n_Sm : forall a b, a * S b = a + a * b.
Proof.
  induction a; intros b; simpl; [reflexivity |].
  f_equal. rewrite IHa.
  rewrite !add_assoc_n. f_equal. apply add_comm_n.
Qed.

Lemma mul_comm_n : forall a b, a * b = b * a.
Proof.
  induction a; intros b; simpl.
  - induction b; simpl; [reflexivity | exact IHb].
  - rewrite IHa, mul_n_Sm. reflexivity.
Qed.

Lemma mul_le_mono_r_n : forall p a b, a <= b -> a * p <= b * p.
Proof.
  intros p a b H. rewrite (mul_comm_n a p), (mul_comm_n b p). apply mul_le_mono_l_n. exact H.
Qed.

Lemma mul_le_mul_n : forall a b c d, a <= b -> c <= d -> a * c <= b * d.
Proof.
  intros a b c d H1 H2.
  apply (le_trans_n (a * c) (b * c) (b * d)).
  - apply mul_le_mono_r_n. exact H1.
  - apply mul_le_mono_l_n. exact H2.
Qed.

Lemma mul_add_distr_r_n : forall a b c, (a + b) * c = a * c + b * c.
Proof.
  induction a; intros b c; simpl; [reflexivity |].
  rewrite IHa.
  assert (Hassoc : forall x y z, x + (y + z) = (x + y) + z).
  { induction x; intros y z; simpl; [reflexivity | f_equal; apply IHx]. }
  apply Hassoc.
Qed.

Lemma mul_assoc_n : forall a b c, (a * b) * c = a * (b * c).
Proof.
  induction a; intros b c; simpl; [reflexivity |].
  rewrite mul_add_distr_r_n, IHa. reflexivity.
Qed.

(* 8a. Substructural Usage Ledger (`usage_pi`: `AffineFn`, `LinearFn`, `GradedFn`) *)
Record UsageState : Type := mkUsage {
  uUsed : nat;
  uLive : nat
}.

Definition usageStep (maxU : nat) (st : UsageState) (extra : nat) : option UsageState :=
  let nextUsed := S (uUsed st + extra) in
  if Nat.leb nextUsed maxU then Some (mkUsage nextUsed 0) else None.

Theorem usageStep_preserves_bound : forall maxU st st' extra,
  usageStep maxU st extra = Some st' ->
  uUsed st' <= maxU /\ uUsed st < uUsed st'.
Proof.
  intros maxU st st' extra H. unfold usageStep in H.
  destruct (Nat.leb (S (uUsed st + extra)) maxU) eqn:Hle; [| discriminate].
  inversion H; subst st'. simpl.
  split.
  - apply leb_le_n. exact Hle.
  - apply le_n_S. apply le_add_r.
Qed.

Definition usageCheckFinal (minU maxU used live : nat) : bool :=
  andb (Nat.leb minU (used + live)) (Nat.leb (used + live) maxU).

Theorem valid_usage_bounds : forall minU maxU used live,
  usageCheckFinal minU maxU used live = true ->
  minU <= used + live /\ used + live <= maxU.
Proof.
  intros minU maxU used live H. unfold usageCheckFinal in H.
  apply andb_true_iff_n in H. destruct H as [H1 H2].
  split; apply leb_le_n; assumption.
Qed.

Theorem valid_usage_ho_comp : forall min1 max1 min2 max2 u1 u2,
  (min1 <= u1 /\ u1 <= max1) -> (min2 <= u2 /\ u2 <= max2) ->
  min1 * min2 <= u1 * u2 /\ u1 * u2 <= max1 * max2.
Proof.
  intros min1 max1 min2 max2 u1 u2 [H1a H1b] [H2a H2b].
  split; apply mul_le_mul_n; assumption.
Qed.

(* 8b. Stateful Capability / Effect Protocol (`effect_pi` / `effect_fn`) *)
Inductive EffOutcome (S : Type) : Type :=
  | EffOk  : S -> EffOutcome S
  | EffErr : EffOutcome S.

Arguments EffOk {S} _.
Arguments EffErr {S}.

Inductive EffTrace {S A : Type} (step : S -> A -> EffOutcome S) : S -> list A -> S -> Prop :=
  | ETNil  : forall s, EffTrace step s nil s
  | ETCons : forall s s1 s2 a rest,
      step s a = EffOk s1 ->
      EffTrace step s1 rest s2 ->
      EffTrace step s (a :: rest) s2.

Fixpoint checkEffTrace {S A : Type} (step : S -> A -> EffOutcome S) (post : S -> bool)
    (s : S) (calls : list A) : bool :=
  match calls with
  | nil => post s
  | a :: rest =>
    match step s a with
    | EffOk s1 => checkEffTrace step post s1 rest
    | EffErr   => false
    end
  end.

Theorem valid_effect_protocol : forall {S A : Type} (step : S -> A -> EffOutcome S)
    (post : S -> bool) (init : S) (calls : list A),
  checkEffTrace step post init calls = true ->
  exists fin, EffTrace step init calls fin /\ post fin = true.
Proof.
  intros S A step post init calls. generalize dependent init.
  induction calls as [|a rest IH]; intros init H; simpl in H.
  - exists init. split; [constructor | exact H].
  - destruct (step init a) as [s1 |] eqn:Hs; [| discriminate].
    destruct (IH s1 H) as [fin [Htr Hpost]].
    exists fin. split; [econstructor; eassumption | exact Hpost].
Qed.

(* 8c. Graded Lipschitz Sensitivity (`sensitive_nat`: Fuzz) *)
Fixpoint natDist (a b : nat) : nat :=
  match a, b with
  | 0, y => y
  | x, 0 => x
  | S x, S y => natDist x y
  end.

Definition Lipschitz (r : nat) (f : nat -> nat) : Prop :=
  forall x y, natDist (f x) (f y) <= r * natDist x y.

Lemma natDist_refl : forall a, natDist a a = 0.
Proof. induction a; simpl; [reflexivity | exact IHa]. Qed.

Lemma natDist_symm : forall a b, natDist a b = natDist b a.
Proof. induction a; destruct b; simpl; [reflexivity | reflexivity | reflexivity | apply IHa]. Qed.

Lemma natDist_pred_le : forall a b, natDist (pred a) (pred b) <= natDist a b.
Proof.
  destruct a; destruct b; simpl; try apply le_n.
  - destruct b; simpl; [apply le_0_n | apply le_S, le_n].
  - destruct a; simpl; [apply le_0_n | apply le_S, le_n].
Qed.

Lemma natDist_add_l : forall c a b, natDist (c + a) (c + b) = natDist a b.
Proof. induction c; intros a b; simpl; [reflexivity | apply IHc]. Qed.

Lemma le_add_natDist_r : forall b c, c <= b + natDist b c.
Proof.
  induction b; destruct c; simpl; [apply le_0_n | apply le_n | apply le_0_n | apply le_n_S, IHb].
Qed.

Lemma natDist_le_add : forall a c, natDist a c <= a + c.
Proof.
  induction a; destruct c; simpl; [apply le_0_n | apply le_n | rewrite add_0_r; apply le_n |].
  apply (le_trans_n _ (a + c) _ (IHa c)).
  apply le_S. rewrite add_succ_r. apply le_S, le_n.
Qed.

Lemma natDist_tri : forall a b c, natDist a c <= natDist a b + natDist b c.
Proof.
  induction a; destruct b; destruct c; simpl; try apply le_0_n; try apply le_n.
  - apply le_n_S, le_add_natDist_r.
  - rewrite add_0_r. apply le_n.
  - apply (le_trans_n _ (a + c) _ (natDist_le_add a c)).
    apply le_S. rewrite add_succ_r. apply le_S, le_n.
  - rewrite add_comm_n. simpl. apply le_n_S.
    rewrite natDist_symm. apply le_add_natDist_r.
  - apply IHa.
Qed.

Lemma natDist_add_r : forall c a b, natDist (a + c) (b + c) = natDist a b.
Proof. intros c a b. rewrite (add_comm_n a c), (add_comm_n b c). apply natDist_add_l. Qed.

Lemma natDist_add_le : forall a1 a2 b1 b2,
  natDist (a1 + b1) (a2 + b2) <= natDist a1 a2 + natDist b1 b2.
Proof.
  intros a1 a2 b1 b2.
  apply (le_trans_n _ (natDist (a1 + b1) (a2 + b1) + natDist (a2 + b1) (a2 + b2))).
  - apply natDist_tri.
  - rewrite natDist_add_r, natDist_add_l. apply le_n.
Qed.

Theorem lipschitz_const : forall c, Lipschitz 0 (fun _ => c).
Proof. intros c x y. rewrite natDist_refl. apply le_0_n. Qed.

Theorem lipschitz_id : Lipschitz 1 (fun x => x).
Proof. intros x y. simpl. rewrite add_0_r. apply le_n. Qed.

Theorem lipschitz_succ : forall r f, Lipschitz r f -> Lipschitz r (fun x => S (f x)).
Proof. intros r f Hf x y. simpl. apply Hf. Qed.

Theorem lipschitz_pred : forall r f, Lipschitz r f -> Lipschitz r (fun x => pred (f x)).
Proof. intros r f Hf x y. apply (le_trans_n _ (natDist (f x) (f y)) _ (natDist_pred_le _ _) (Hf x y)). Qed.

Theorem lipschitz_add : forall r1 r2 f g,
  Lipschitz r1 f -> Lipschitz r2 g -> Lipschitz (r1 + r2) (fun x => f x + g x).
Proof.
  intros r1 r2 f g Hf Hg x y.
  rewrite mul_add_distr_r_n.
  apply (le_trans_n _ (natDist (f x) (f y) + natDist (g x) (g y)) _ (natDist_add_le _ _ _ _)).
  apply add_le_add_n; [apply Hf | apply Hg].
Qed.

Theorem lipschitz_comp : forall r1 r2 f g,
  Lipschitz r1 f -> Lipschitz r2 g -> Lipschitz (r1 * r2) (fun x => f (g x)).
Proof.
  intros r1 r2 f g Hf Hg x y.
  apply (le_trans_n _ (r1 * natDist (g x) (g y)) _ (Hf (g x) (g y))).
  rewrite mul_assoc_n. apply mul_le_mono_l_n. apply Hg.
Qed.

Theorem lipschitz_weaken : forall r1 r2 f,
  r1 <= r2 -> Lipschitz r1 f -> Lipschitz r2 f.
Proof.
  intros r1 r2 f Hle Hf x y.
  apply (le_trans_n _ (r1 * natDist x y) _ (Hf x y)).
  apply mul_le_mono_r_n. exact Hle.
Qed.

(* 8d. Step-Bounded Totality (`bounded_pi` / `cost_t`) *)
Definition BoundedInhab (A B : Tree -> Prop) (bound : Tree -> nat) (f : Tree) : Prop :=
  forall x, A x -> exists v, mAdvance (bound x) (mStart f x) = MDone v /\ B v.

Theorem valid_bounded_implies_sem : forall A B bound f,
  BoundedInhab A B bound f ->
  forall x, A x -> exists v, EvalsTo f x v /\ B v.
Proof.
  intros A B bound f Hb x Hx.
  destruct (Hb x Hx) as [v [Hm HB]].
  exists v. split; [exists (bound x); exact Hm | exact HB].
Qed.

Theorem valid_bounded_comp : forall A B C bf bg f g,
  BoundedInhab A B bf f -> BoundedInhab B C bg g ->
  forall x, A x -> exists y z,
    mAdvance (bf x) (mStart f x) = MDone y /\
    mAdvance (bg y) (mStart g y) = MDone z /\ C z.
Proof.
  intros A B C bf bg f g Hf Hg x Hx.
  destruct (Hf x Hx) as [y [Hfy HBy]].
  destruct (Hg y HBy) as [z [Hgz HCz]].
  exists y, z. repeat split; assumption.
Qed.

(* ================================================================ *)
(* 9. Stratified Cumulative Universes (`Type_0 : Type_1 : ...`)     *)
(* ================================================================ *)

Record UnivType : Type := mkUniv {
  uLevel : nat;
  uSem   : Tree -> Prop
}.

Definition InUniv (lvl : nat) (U : UnivType) : Prop := uLevel U <= lvl.
Definition universeTy (lvl : nat) : UnivType := mkUniv (S lvl) (fun _ => True).
Definition forallAtLevel (lvl : nat) (sem : Tree -> Prop) : UnivType := mkUniv (S lvl) sem.

Theorem univ_cumulative : forall i j U, i <= j -> InUniv i U -> InUniv j U.
Proof. intros i j U Hij H. exact (le_trans_n (uLevel U) i j H Hij). Qed.

Theorem univ_in_succ : forall i, InUniv (S i) (universeTy i).
Proof. intro i. apply le_n. Qed.

Theorem no_self_universe : forall i, ~ InUniv i (universeTy i).
Proof. intro i. unfold InUniv, universeTy. simpl. apply lt_irrefl_n. Qed.

Theorem forall_at_in_succ : forall i sem, InUniv (S i) (forallAtLevel i sem).
Proof. intros i sem. apply le_n. Qed.

Theorem forall_at_not_below : forall i sem, ~ InUniv i (forallAtLevel i sem).
Proof. intros i sem. unfold InUniv, forallAtLevel. simpl. apply lt_irrefl_n. Qed.

(* ================================================================ *)
(* 10. Callable-Type Equivalence (`drive_type`) & Refuter Soundness *)
(* ================================================================ *)

Definition isYesBool (r : Res) : bool :=
  match r with RYes => true | _ => false end.

Definition driveType (chk : Tree -> Res) (v : Tree) : bool := isYesBool (chk v).

Theorem drive_type_iff : forall chk v, driveType chk v = true <-> chk v = RYes.
Proof.
  intros chk v. unfold driveType, isYesBool.
  destruct (chk v); split; intro H; try reflexivity; try discriminate.
Qed.

Fixpoint refuteSweep (testCand : Tree -> option Tree) (tried : list Tree) : option Tree :=
  match tried with
  | nil => None
  | c :: rest =>
    match testCand c with
    | Some w => Some w
    | None   => refuteSweep testCand rest
    end
  end.

Theorem refute_kit_never_faults : forall testCand tried,
  (forall c, testCand c = None) -> refuteSweep testCand tried = None.
Proof.
  intros testCand tried Hno. induction tried as [|c rest IH]; simpl; [reflexivity |].
  rewrite (Hno c). exact IH.
Qed.

Theorem check_implies_refute_sweep_none : forall fuel f A B cs kB testCand tried,
  Covers (fun x => SemInhab x A) cs ->
  (forall E' fl' next' v_s rho' v_c,
    EnvSat rho' E' -> Grounds rho' v_s v_c -> kB E' fl' next' v_s = RYes -> SemInhab v_c B) ->
  runEv (withData (fun x => SemInhab x A) cs 0 E_base) fuel 1
        (VMRun (VConc f) (VSym 0) nil) kB = RYes ->
  (forall c w, testCand c = Some w -> SemInhab c A /\ ~ (exists y, EvalsTo f c y /\ SemInhab y B)) ->
  refuteSweep testCand tried = None.
Proof.
  intros fuel f A B cs kB testCand tried Hcov HkB Hchk Href.
  destruct (global_soundness_pi fuel f A B cs kB Hcov HkB Hchk) as [Hsem _].
  apply refute_kit_never_faults. intro c.
  destruct (testCand c) as [w|] eqn:Ht; [| reflexivity].
  destruct (Href c w Ht) as [HcA Hbad].
  exfalso. exact (Hbad (Hsem c HcA)).
Qed.

(* ================================================================ *)
(* 11. Full Wired Core Kernel (`coreRunEv` + `coreCheckTy` + `coreAssumeTy`) *)
(*     Wires `withEq`/`v_teq`, `br.obligs`, `sigmaSym`, `fnAssm`,   *)
(*     `cutAs`/`asComb`, `recGuard` into mutual Check/Assume engine *)
(* ================================================================ *)

(* 11a. Symbolic structural subterm predicate (`valSubterm` / `valStrictSubterm`) *)
Fixpoint valSubterm (needle hay : Val) : bool :=
  if valEq needle hay then true
  else
    match hay with
    | VConc t =>
        match needle with
        | VConc nt => isSubterm nt t
        | _ => false
        end
    | VStem c   => valSubterm needle c
    | VFork l r => orb (valSubterm needle l) (valSubterm needle r)
    | VSym _    => false
    | VCall _ _ => false
    end.

Definition valStrictSubterm (needle hay : Val) : bool :=
  match hay with
  | VConc t =>
      match needle with
      | VConc nt => strictSubterm nt t
      | _ => false
      end
  | VStem c   => valSubterm needle c
  | VFork l r => orb (valSubterm needle l) (valSubterm needle r)
  | VSym _    => false
  | VCall _ _ => false
  end.

Lemma isSubterm_refl : forall t, isSubterm t t = true.
Proof.
  destruct t; simpl; try reflexivity; rewrite !treeEq_refl; reflexivity.
Qed.

Lemma valSubterm_sound : forall rho needle hay tn th,
  Grounds rho needle tn -> Grounds rho hay th ->
  valSubterm needle hay = true -> isSubterm tn th = true.
Proof.
  intros rho needle hay. induction hay as [t | c IH | l IHl r IHr | u | f _ x _];
    intros tn th Hn Hh Hsub; simpl in Hsub.
  - destruct (valEq needle (VConc t)) eqn:Heq.
    + apply valEq_iff in Heq. subst needle.
      inversion Hn; inversion Hh; subst. apply isSubterm_refl.
    + destruct needle as [nt | | | |]; try discriminate.
      inversion Hn; inversion Hh; subst. exact Hsub.
  - destruct (valEq needle (VStem c)) eqn:Heq.
    + apply valEq_iff in Heq. subst needle.
      rewrite (grounds_det rho (VStem c) tn th Hn Hh). apply isSubterm_refl.
    + inversion Hh as [| ? tc Hgc | | |]; subst.
      simpl. rewrite (IH tn tc Hn Hgc Hsub). destruct (treeEq tn (TStem tc)); reflexivity.
  - destruct (valEq needle (VFork l r)) eqn:Heq.
    + apply valEq_iff in Heq. subst needle.
      rewrite (grounds_det rho (VFork l r) tn th Hn Hh). apply isSubterm_refl.
    + inversion Hh as [| | ? ? tl tr Hgl Hgr | |]; subst.
      apply orb_true_iff_n in Hsub. simpl.
      destruct Hsub as [Hl | Hr].
      * rewrite (IHl tn tl Hn Hgl Hl). destruct (treeEq tn (TFork tl tr)); reflexivity.
      * rewrite (IHr tn tr Hn Hgr Hr).
        destruct (treeEq tn (TFork tl tr)); destruct (isSubterm tn tl); reflexivity.
  - destruct (valEq needle (VSym u)) eqn:Heq; [| discriminate].
    apply valEq_iff in Heq. subst needle.
    rewrite (grounds_det rho (VSym u) tn th Hn Hh). apply isSubterm_refl.
  - destruct (valEq needle (VCall f x)) eqn:Heq; [| discriminate].
    apply valEq_iff in Heq. subst needle.
    rewrite (grounds_det rho (VCall f x) tn th Hn Hh). apply isSubterm_refl.
Qed.

Lemma valStrictSubterm_sound : forall rho needle hay tn th,
  Grounds rho needle tn -> Grounds rho hay th ->
  valStrictSubterm needle hay = true -> strictSubterm tn th = true.
Proof.
  intros rho needle hay tn th Hn Hh Hsub.
  destruct hay as [t | c | l r | u | f x]; simpl in Hsub; try discriminate.
  - destruct needle as [nt | | | |]; try discriminate.
    inversion Hn; inversion Hh; subst. exact Hsub.
  - inversion Hh as [| ? tc Hgc | | |]; subst. simpl. exact (valSubterm_sound rho needle c tn tc Hn Hgc Hsub).
  - inversion Hh as [| | ? ? tl tr Hgl Hgr | |]; subst. simpl.
    apply orb_true_iff_n in Hsub. destruct Hsub as [Hl | Hr].
    + rewrite (valSubterm_sound rho needle l tn tl Hn Hgl Hl). reflexivity.
    + rewrite (valSubterm_sound rho needle r tn tr Hn Hgr Hr). destruct (isSubterm tn tl); reflexivity.
Qed.

Fixpoint valNoCall (v : Val) : bool :=
  match v with
  | VConc _   => true
  | VStem c   => valNoCall c
  | VFork l r => andb (valNoCall l) (valNoCall r)
  | VSym _    => true
  | VCall _ _ => false
  end.

Lemma valNoCall_grounds : forall rho v,
  valNoCall v = true -> exists t, Grounds rho v t.
Proof.
  intros rho v. induction v; simpl; intro H; try discriminate.
  - exists t. constructor.
  - destruct (IHv H) as [tc Hc]. exists (TStem tc). constructor. exact Hc.
  - apply andb_true_iff_n in H. destruct H as [H1 H2].
    destruct (IHv1 H1) as [tl Hl]. destruct (IHv2 H2) as [tr Hr].
    exists (TFork tl tr). constructor; assumption.
  - exists (rho n). constructor.
Qed.

(* Specification of the `tree_eq` combinator `teqComb` *)
Record TeqSpec (teqComb : Tree) (teqPartial : Tree -> Tree) : Prop := mkTeqSpec {
  teq_stage1 : forall a, EvalsTo teqComb a (teqPartial a);
  teq_stage2 : forall a b, EvalsTo (teqPartial a) b (if treeEq a b then tTrue else tFalse)
}.

(* 11b. Dependent Core Type Universe (`CoreTy`) *)
Inductive CoreTy : Type :=
  | CTAny       : CoreTy
  | CTEmpty     : CoreTy
  | CTTree      : CoreTy
  | CTData      : (Tree -> Prop) -> list CaseBranch -> CoreTy
  | CTRefine    : CoreTy -> (Tree -> Prop) -> CoreTy
  | CTThe       : CoreTy -> Val -> CoreTy
  | CTEq        : Val -> Val -> CoreTy
  | CTSigma     : CoreTy -> (Val -> CoreTy) -> CoreTy
  | CTPi        : CoreTy -> (Val -> CoreTy) -> CoreTy
  | CTPartialPi : CoreTy -> (Val -> CoreTy) -> CoreTy.

Fixpoint CoreSemInhab (rho : nat -> Tree) (v : Tree) (T : CoreTy) : Prop :=
  match T with
  | CTAny           => True
  | CTEmpty         => False
  | CTTree          => True
  | CTData P _      => P v
  | CTRefine A P    => CoreSemInhab rho v A /\ P v
  | CTThe A tgt     => CoreSemInhab rho v A /\ Grounds rho tgt v
  | CTEq a b        => v = TLeaf /\ exists t, Grounds rho a t /\ Grounds rho b t
  | CTSigma A B     => exists a b, v = TFork a b /\ CoreSemInhab rho a A /\ CoreSemInhab rho b (B (VConc a))
  | CTPi A B        => forall x, CoreSemInhab rho x A -> exists y, EvalsTo v x y /\ CoreSemInhab rho y (B (VConc x))
  | CTPartialPi A B => forall x y, CoreSemInhab rho x A -> EvalsTo v x y -> CoreSemInhab rho y (B (VConc x))
  end.

Definition CoreRefuted (rho : nat -> Tree) (v : Tree) (T : CoreTy) : Prop :=
  ~ CoreSemInhab rho v T.

Definition CoreTyFamCoherent (B : Val -> CoreTy) : Prop :=
  forall rho a ta y, Grounds rho a ta ->
    (CoreSemInhab rho y (B a) <-> CoreSemInhab rho y (B (VConc ta))).

Fixpoint CoreTyWf (T : CoreTy) : Prop :=
  match T with
  | CTAny           => True
  | CTEmpty         => True
  | CTTree          => True
  | CTData P cs     => Covers P cs
  | CTRefine A _    => CoreTyWf A
  | CTThe A _       => CoreTyWf A
  | CTEq a _        => valNoCall a = true
  | CTSigma A B     => CoreTyWf A /\ (forall a, CoreTyWf (B a)) /\ CoreTyFamCoherent B
  | CTPi A B        => CoreTyWf A /\ (forall a, CoreTyWf (B a)) /\ CoreTyFamCoherent B
  | CTPartialPi A B => CoreTyWf A /\ (forall a, CoreTyWf (B a)) /\ CoreTyFamCoherent B
  end.

Fixpoint coreTyLt (n : nat) (T : CoreTy) : Prop :=
  match T with
  | CTAny           => True
  | CTEmpty         => True
  | CTTree          => True
  | CTData _ _      => True
  | CTRefine A _    => coreTyLt n A
  | CTThe A tgt     => coreTyLt n A /\ valLt n tgt
  | CTEq a b        => valLt n a /\ valLt n b
  | CTSigma A B     => coreTyLt n A /\ (forall m v, n <= m -> valLt m v -> coreTyLt m (B v))
  | CTPi A B        => coreTyLt n A /\ (forall m v, n <= m -> valLt m v -> coreTyLt m (B v))
  | CTPartialPi A B => coreTyLt n A /\ (forall m v, n <= m -> valLt m v -> coreTyLt m (B v))
  end.

Lemma coreTyLt_mono : forall m n T, m <= n -> coreTyLt m T -> coreTyLt n T.
Proof.
  intros m n T. generalize dependent n. generalize dependent m.
  induction T; intros m n Hle Hlt; simpl in *; try exact I; try (apply (IHT m n Hle Hlt)).
  - destruct Hlt as [HA Htgt]. split; [exact (IHT m n Hle HA) | exact (valLt_mono m n _ Hle Htgt)].
  - destruct Hlt as [Ha Hb]. split; exact (valLt_mono m n _ Hle Ha) || exact (valLt_mono m n _ Hle Hb).
  - destruct Hlt as [HA HB]. split; [exact (IHT m n Hle HA) | intros k v Hnk Hv; exact (HB k v (le_trans_n m n k Hle Hnk) Hv)].
  - destruct Hlt as [HA HB]. split; [exact (IHT m n Hle HA) | intros k v Hnk Hv; exact (HB k v (le_trans_n m n k Hle Hnk) Hv)].
  - destruct Hlt as [HA HB]. split; [exact (IHT m n Hle HA) | intros k v Hnk Hv; exact (HB k v (le_trans_n m n k Hle Hnk) Hv)].
Qed.

Lemma coreSemInhab_agree_below : forall r1 r2 n T,
  (forall i, i < n -> r1 i = r2 i) -> coreTyLt n T ->
  forall tv, CoreSemInhab r1 tv T <-> CoreSemInhab r2 tv T.
Proof.
  intros r1 r2 n T. generalize dependent n.
  induction T; intros n Hag Hlt tv; simpl in *; try tauto.
  - specialize (IHT n Hag Hlt tv). tauto.
  - destruct Hlt as [HA Htgt]. specialize (IHT n Hag HA tv).
    split; intros [H1 H2]; split; try tauto.
    + exact (grounds_agree_below r1 r2 n _ _ Hag Htgt H2).
    + exact (grounds_agree_below r2 r1 n _ _ (fun i hi => eq_sym (Hag i hi)) Htgt H2).
  - destruct Hlt as [Ha Hb].
    split; intros [Hv [t [H1 H2]]]; split; try exact Hv; exists t; split.
    + exact (grounds_agree_below r1 r2 n _ _ Hag Ha H1).
    + exact (grounds_agree_below r1 r2 n _ _ Hag Hb H2).
    + exact (grounds_agree_below r2 r1 n _ _ (fun i hi => eq_sym (Hag i hi)) Ha H1).
    + exact (grounds_agree_below r2 r1 n _ _ (fun i hi => eq_sym (Hag i hi)) Hb H2).
  - destruct Hlt as [HA HB].
    split; intros [a [b [Hv [Ha Hb]]]]; exists a, b; repeat split; try exact Hv.
    + apply (IHT n Hag HA a). exact Ha.
    + apply (H (VConc a) n Hag (HB n (VConc a) (le_n n) I) b). exact Hb.
    + apply (IHT n Hag HA a). exact Ha.
    + apply (H (VConc a) n Hag (HB n (VConc a) (le_n n) I) b). exact Hb.
  - destruct Hlt as [HA HB].
    split; intros Hf x Hx.
    + destruct (Hf x (proj2 (IHT n Hag HA x) Hx)) as [y [Hev Hy]].
      exists y. split; [exact Hev | apply (H (VConc x) n Hag (HB n (VConc x) (le_n n) I) y); exact Hy].
    + destruct (Hf x (proj1 (IHT n Hag HA x) Hx)) as [y [Hev Hy]].
      exists y. split; [exact Hev | apply (H (VConc x) n Hag (HB n (VConc x) (le_n n) I) y); exact Hy].
  - destruct Hlt as [HA HB].
    split; intros Hf x y Hx Hev.
    + apply (H (VConc x) n Hag (HB n (VConc x) (le_n n) I) y).
      exact (Hf x y (proj2 (IHT n Hag HA x) Hx) Hev).
    + apply (H (VConc x) n Hag (HB n (VConc x) (le_n n) I) y).
      exact (Hf x y (proj1 (IHT n Hag HA x) Hx) Hev).
Qed.

(* 11c. Full Wired Evaluator Stack (`CoreLayer` & `CoreEval`) *)
Inductive CoreLayer : Type :=
  | CLSubst    : nat -> Val -> CoreLayer
  | CLEqAssm   : Val -> Val -> CoreLayer
  | CLFact     : Val -> Val -> Val -> CoreLayer
  | CLPredAssm : Val -> (Tree -> Prop) -> CoreLayer
  | CLTreeSym  : nat -> CoreLayer
  | CLDataSym  : (Tree -> Prop) -> list CaseBranch -> nat -> CoreLayer
  | CLAbstract : nat -> CoreLayer
  | CLQuotSym  : Tree -> nat -> CoreLayer
  | CLAbsurd   : CoreLayer
  | CLSigmaSym : nat -> CoreTy -> (Val -> CoreTy) -> CoreLayer
  | CLFnAssm   : nat -> CoreTy -> (Val -> CoreTy) -> CoreLayer
  | CLCutAs    : Tree -> CoreTy -> (Val -> CoreTy) -> CoreLayer
  | CLRecGuard : Tree -> Val -> CoreTy -> (Val -> CoreTy) -> CoreLayer.

Definition CoreEval := list CoreLayer.

Definition CoreLayerSat (rho : nat -> Tree) (l : CoreLayer) : Prop :=
  match l with
  | CLSubst u val    => Grounds rho val (rho u)
  | CLEqAssm a b     => exists t, Grounds rho a t /\ Grounds rho b t
  | CLFact f x ans   => exists tf tx ta, Grounds rho f tf /\ Grounds rho x tx /\ Grounds rho ans ta /\ EvalsTo tf tx ta
  | CLPredAssm v P   => exists tv, Grounds rho v tv /\ P tv
  | CLTreeSym _      => True
  | CLDataSym P cs u => P (rho u) /\ Covers P cs
  | CLAbstract _     => True
  | CLQuotSym _ _    => True
  | CLAbsurd         => False
  | CLSigmaSym u A B =>
      (exists a b, rho u = TFork a b /\ CoreSemInhab rho a A /\ CoreSemInhab rho b (B (VConc a))) /\
      CoreTyWf A /\ (forall a, CoreTyWf (B a)) /\ CoreTyFamCoherent B
  | CLFnAssm u A B   =>
      (forall x, CoreSemInhab rho x A -> exists y, EvalsTo (rho u) x y /\ CoreSemInhab rho y (B (VConc x))) /\
      CoreTyWf A /\ (forall a, CoreTyWf (B a)) /\ CoreTyFamCoherent B
  | CLCutAs f A B    =>
      (forall x, CoreSemInhab rho x A -> exists y, EvalsTo f x y /\ CoreSemInhab rho y (B (VConc x))) /\
      CoreTyWf A /\ (forall a, CoreTyWf (B a)) /\ CoreTyFamCoherent B
  | CLRecGuard f orig A B =>
      (exists tOrig, Grounds rho orig tOrig) /\
      (forall tOrig, Grounds rho orig tOrig ->
        forall x, strictSubterm x tOrig = true -> CoreSemInhab rho x A ->
          exists y, EvalsTo f x y /\ CoreSemInhab rho y (B (VConc x))) /\
      CoreTyWf A /\ (forall a, CoreTyWf (B a)) /\ CoreTyFamCoherent B
  end.

Definition CoreEnvSat (rho : nat -> Tree) (E : CoreEval) : Prop :=
  forall l, InList l E -> CoreLayerSat rho l.

Lemma coreEnvSat_cons : forall rho l E,
  CoreLayerSat rho l -> CoreEnvSat rho E -> CoreEnvSat rho (l :: E).
Proof. intros rho l E Hl HE x [Heq | Hmem]; [subst x; exact Hl | exact (HE x Hmem)]. Qed.

Definition coreLayerLt (n : nat) (l : CoreLayer) : Prop :=
  match l with
  | CLSubst u val         => u < n /\ valLt n val
  | CLEqAssm a b          => valLt n a /\ valLt n b
  | CLFact f x ans        => valLt n f /\ valLt n x /\ valLt n ans
  | CLPredAssm v _        => valLt n v
  | CLTreeSym u           => u < n
  | CLDataSym _ _ u       => u < n
  | CLAbstract u          => u < n
  | CLQuotSym _ u         => u < n
  | CLAbsurd              => True
  | CLSigmaSym u A B      => u < n /\ coreTyLt n A /\ (forall m v, n <= m -> valLt m v -> coreTyLt m (B v))
  | CLFnAssm u A B        => u < n /\ coreTyLt n A /\ (forall m v, n <= m -> valLt m v -> coreTyLt m (B v))
  | CLCutAs _ A B         => coreTyLt n A /\ (forall m v, n <= m -> valLt m v -> coreTyLt m (B v))
  | CLRecGuard _ orig A B => valLt n orig /\ coreTyLt n A /\ (forall m v, n <= m -> valLt m v -> coreTyLt m (B v))
  end.

Definition coreEvalLt (n : nat) (E : CoreEval) : Prop :=
  forall l, InList l E -> coreLayerLt n l.

Lemma coreEvalLt_mono : forall m n E, m <= n -> coreEvalLt m E -> coreEvalLt n E.
Proof.
  intros m n E Hle HE l Hl. specialize (HE l Hl).
  destruct l; simpl in *; try exact I; try (exact (lt_le_trans_n _ m n HE Hle)).
  - destruct HE as [H1 H2]. split; [exact (lt_le_trans_n _ m n H1 Hle) | exact (valLt_mono m n _ Hle H2)].
  - destruct HE as [H1 H2]. split; [exact (valLt_mono m n _ Hle H1) | exact (valLt_mono m n _ Hle H2)].
  - destruct HE as [H1 [H2 H3]]. repeat split; [exact (valLt_mono m n _ Hle H1) | exact (valLt_mono m n _ Hle H2) | exact (valLt_mono m n _ Hle H3)].
  - exact (valLt_mono m n _ Hle HE).
  - destruct HE as [Hu [HA HB]]. repeat split;
      [exact (lt_le_trans_n _ m n Hu Hle) | exact (coreTyLt_mono m n _ Hle HA) |
       intros k v Hnk Hv; exact (HB k v (le_trans_n m n k Hle Hnk) Hv)].
  - destruct HE as [Hu [HA HB]]. repeat split;
      [exact (lt_le_trans_n _ m n Hu Hle) | exact (coreTyLt_mono m n _ Hle HA) |
       intros k v Hnk Hv; exact (HB k v (le_trans_n m n k Hle Hnk) Hv)].
  - destruct HE as [HA HB]. split;
      [exact (coreTyLt_mono m n _ Hle HA) |
       intros k v Hnk Hv; exact (HB k v (le_trans_n m n k Hle Hnk) Hv)].
  - destruct HE as [Ho [HA HB]]. repeat split;
      [exact (valLt_mono m n _ Hle Ho) | exact (coreTyLt_mono m n _ Hle HA) |
       intros k w Hnk Hw; exact (HB k w (le_trans_n m n k Hle Hnk) Hw)].
Qed.

Lemma coreEnvSat_agree_below : forall r1 r2 n E,
  (forall i, i < n -> r1 i = r2 i) -> coreEvalLt n E -> CoreEnvSat r1 E -> CoreEnvSat r2 E.
Proof.
  intros r1 r2 n E Hag Hlt Hsat l Hl.
  pose proof (Hlt l Hl) as Hll. pose proof (Hsat l Hl) as Hls.
  destruct l; simpl in *; try exact I; try exact Hls.
  - rewrite <- (Hag n0 (proj1 Hll)). exact (grounds_agree_below r1 r2 n _ _ Hag (proj2 Hll) Hls).
  - destruct Hls as [t [Ha Hb]]. exists t. split; apply (grounds_agree_below r1 r2 n); try assumption; [exact (proj1 Hll) | exact (proj2 Hll)].
  - destruct Hls as [tf [tx [ta [Hf [Hx [Ha He]]]]]].
    exists tf, tx, ta. repeat split; try exact He;
      apply (grounds_agree_below r1 r2 n); try assumption;
      [exact (proj1 Hll) | exact (proj1 (proj2 Hll)) | exact (proj2 (proj2 Hll))].
  - destruct Hls as [tv [Hg HP]]. exists tv. split; [exact (grounds_agree_below r1 r2 n _ _ Hag Hll Hg) | exact HP].
  - rewrite <- (Hag n0 Hll). exact Hls.
  - destruct Hll as [Hu [HA HB]]. destruct Hls as [[a [b [Hru [Ha Hb]]]] Hwf].
    split; [| exact Hwf]. exists a, b. repeat split.
    + rewrite <- (Hag n0 Hu). exact Hru.
    + exact (proj1 (coreSemInhab_agree_below r1 r2 n c Hag HA a) Ha).
    + exact (proj1 (coreSemInhab_agree_below r1 r2 n (c0 (VConc a)) Hag (HB n (VConc a) (le_n n) I) b) Hb).
  - destruct Hll as [Hu [HA HB]]. destruct Hls as [Hf Hwf].
    split; [| exact Hwf]. intros x Hx.
    rewrite <- (Hag n0 Hu).
    destruct (Hf x (proj2 (coreSemInhab_agree_below r1 r2 n c Hag HA x) Hx)) as [y [Hev Hy]].
    exists y. split; [exact Hev | exact (proj1 (coreSemInhab_agree_below r1 r2 n (c0 (VConc x)) Hag (HB n (VConc x) (le_n n) I) y) Hy)].
  - destruct Hll as [HA HB]. destruct Hls as [Hf Hwf].
    split; [| exact Hwf]. intros x Hx.
    destruct (Hf x (proj2 (coreSemInhab_agree_below r1 r2 n c Hag HA x) Hx)) as [y [Hev Hy]].
    exists y. split; [exact Hev | exact (proj1 (coreSemInhab_agree_below r1 r2 n (c0 (VConc x)) Hag (HB n (VConc x) (le_n n) I) y) Hy)].
  - destruct Hll as [Ho [HA HB]]. destruct Hls as [[tO HtO] [Hrec Hwf]].
    split; [exists tO; exact (grounds_agree_below r1 r2 n _ _ Hag Ho HtO) |].
    split; [| exact Hwf].
    intros tO' HtO' x Hsub Hx.
    pose proof (grounds_agree_below r2 r1 n _ _ (fun i hi => eq_sym (Hag i hi)) Ho HtO') as HtO1.
    destruct (Hrec tO' HtO1 x Hsub (proj2 (coreSemInhab_agree_below r1 r2 n c Hag HA x) Hx)) as [y [Hev Hy]].
    exists y. split; [exact Hev | exact (proj1 (coreSemInhab_agree_below r1 r2 n (c0 (VConc x)) Hag (HB n (VConc x) (le_n n) I) y) Hy)].
Qed.

(* 11d. Queries & Symmetric-Transitive Equality Closure *)
Fixpoint coreResolve (E : CoreEval) (v : Val) : Val :=
  match E with
  | nil => v
  | CLSubst u val :: rest => if valEq v (VSym u) then val else coreResolve rest v
  | _ :: rest => coreResolve rest v
  end.

Lemma coreResolve_grounds : forall rho E v tv,
  CoreEnvSat rho E -> Grounds rho v tv -> Grounds rho (coreResolve E v) tv.
Proof.
  intros rho E v tv HE Hv. induction E as [|l rest IH]; [exact Hv |].
  assert (Hrest : CoreEnvSat rho rest) by (intros x Hx; apply HE; right; exact Hx).
  destruct l; simpl; try (apply IH; exact Hrest).
  destruct (valEq v (VSym n)) eqn:Heq; [| apply IH; exact Hrest].
  apply valEq_iff in Heq. subst v. inversion Hv; subst.
  exact (HE (CLSubst n v0) (or_introl eq_refl)).
Qed.

Lemma coreResolve_grounds_rev : forall rho E v tv,
  CoreEnvSat rho E -> Grounds rho (coreResolve E v) tv -> Grounds rho v tv.
Proof.
  intros rho E v tv HE Hv. induction E as [|l rest IH]; [exact Hv |].
  assert (Hrest : CoreEnvSat rho rest) by (intros x Hx; apply HE; right; exact Hx).
  destruct l; simpl in Hv; try (apply IH; assumption).
  destruct (valEq v (VSym n)) eqn:Heq; [| apply IH; assumption].
  apply valEq_iff in Heq. subst v.
  pose proof (HE (CLSubst n v0) (or_introl eq_refl)) as Hsub.
  rewrite (grounds_det rho v0 tv (rho n) Hv Hsub). constructor.
Qed.

Lemma coreResolve_lt : forall n E v,
  coreEvalLt n E -> valLt n v -> valLt n (coreResolve E v).
Proof.
  intros n E v HE Hv. induction E as [|l rest IH]; [exact Hv |].
  assert (Hrest : coreEvalLt n rest) by (intros x Hx; apply HE; right; exact Hx).
  destruct l; simpl; try (apply IH; assumption).
  destruct (valEq v (VSym n0)); [| apply IH; assumption].
  exact (proj2 (HE (CLSubst n0 v0) (or_introl eq_refl))).
Qed.

Fixpoint coreEqStep (E : CoreEval) (a b : Val) : bool :=
  match E with
  | nil => valEq a b
  | CLEqAssm x y :: rest =>
    if orb (andb (valEq a x) (valEq b y)) (andb (valEq a y) (valEq b x)) then true
    else coreEqStep rest a b
  | _ :: rest => coreEqStep rest a b
  end.

Lemma coreEqStep_grounds_right : forall rho E a b ta,
  CoreEnvSat rho E -> Grounds rho a ta -> coreEqStep E a b = true -> Grounds rho b ta.
Proof.
  intros rho E a b ta HE Ha Hst. induction E as [|l rest IH].
  - simpl in Hst. apply valEq_iff in Hst. subst b. exact Ha.
  - assert (Hrest : CoreEnvSat rho rest) by (intros z Hz; apply HE; right; exact Hz).
    destruct l; simpl in Hst; try (apply IH; assumption).
    destruct (orb (andb (valEq a v) (valEq b v0)) (andb (valEq a v0) (valEq b v))) eqn:Hc;
      [| apply IH; assumption].
    destruct (HE (CLEqAssm v v0) (or_introl eq_refl)) as [t [Hx Hy]].
    apply orb_true_iff_n in Hc. destruct Hc as [H1 | H2].
    + apply andb_true_iff_n in H1. destruct H1 as [H1a H1b].
      apply valEq_iff in H1a. apply valEq_iff in H1b. subst.
      rewrite (grounds_det rho v ta t Ha Hx). exact Hy.
    + apply andb_true_iff_n in H2. destruct H2 as [H2a H2b].
      apply valEq_iff in H2a. apply valEq_iff in H2b. subst.
      rewrite (grounds_det rho v0 ta t Ha Hy). exact Hx.
Qed.

Fixpoint coreEqClosure (fuel : nat) (E : CoreEval) (a b : Val) : bool :=
  if coreEqStep E a b then true
  else
    match fuel with
    | 0 => false
    | S fl =>
      let fix scan (ls : CoreEval) : bool :=
        match ls with
        | nil => false
        | CLEqAssm x y :: rest =>
          if andb (valEq a x) (coreEqClosure fl E y b) then true
          else if andb (valEq a y) (coreEqClosure fl E x b) then true
          else scan rest
        | _ :: rest => scan rest
        end
      in scan E
    end.

Lemma coreEqClosure_grounds_right : forall fuel rho E a b ta,
  CoreEnvSat rho E -> Grounds rho a ta -> coreEqClosure fuel E a b = true -> Grounds rho b ta.
Proof.
  induction fuel as [|fl IH]; intros rho E a b ta HE Ha Hcl; simpl in Hcl.
  - destruct (coreEqStep E a b) eqn:Hst; [exact (coreEqStep_grounds_right rho E a b ta HE Ha Hst) | discriminate].
  - destruct (coreEqStep E a b) eqn:Hst; [exact (coreEqStep_grounds_right rho E a b ta HE Ha Hst) |].
    assert (Hscan : forall ls, (forall l, InList l ls -> CoreLayerSat rho l) ->
      (fix scan (xs : CoreEval) : bool :=
        match xs with
        | nil => false
        | CLEqAssm x y :: rest =>
          if andb (valEq a x) (coreEqClosure fl E y b) then true
          else if andb (valEq a y) (coreEqClosure fl E x b) then true
          else scan rest
        | _ :: rest => scan rest
        end) ls = true -> Grounds rho b ta).
    + induction ls as [|l rest IHl]; intros Hls Hs; [discriminate |].
      assert (Hrest : forall z, InList z rest -> CoreLayerSat rho z) by (intros z Hz; apply Hls; right; exact Hz).
      destruct l; try (exact (IHl Hrest Hs)).
      destruct (andb (valEq a v) (coreEqClosure fl E v0 b)) eqn:H1.
      * apply andb_true_iff_n in H1. destruct H1 as [Hav Hrec].
        apply valEq_iff in Hav. subst v.
        destruct (Hls (CLEqAssm a v0) (or_introl eq_refl)) as [t [Hx Hy]].
        rewrite (grounds_det rho a ta t Ha Hx). exact (IH rho E v0 b t HE Hy Hrec).
      * destruct (andb (valEq a v0) (coreEqClosure fl E v b)) eqn:H2.
        -- apply andb_true_iff_n in H2. destruct H2 as [Hav Hrec].
           apply valEq_iff in Hav. subst v0.
           destruct (Hls (CLEqAssm v a) (or_introl eq_refl)) as [t [Hx Hy]].
           rewrite (grounds_det rho a ta t Ha Hy). exact (IH rho E v b t HE Hx Hrec).
        -- exact (IHl Hrest Hs).
    + exact (Hscan E HE Hcl).
Qed.

Lemma coreEqClosure_sound : forall fuel rho E a b ta tb,
  CoreEnvSat rho E -> Grounds rho a ta -> Grounds rho b tb ->
  coreEqClosure fuel E a b = true -> ta = tb.
Proof.
  intros fuel rho E a b ta tb HE Ha Hb Hcl.
  pose proof (coreEqClosure_grounds_right fuel rho E a b ta HE Ha Hcl) as Hb'.
  exact (grounds_det rho b ta tb Hb' Hb).
Qed.

Fixpoint coreLookupFact (E : CoreEval) (f x : Val) : option Val :=
  match E with
  | nil => None
  | CLFact cf cx a :: rest =>
      if andb (valEq f cf) (valEq x cx) then Some a else coreLookupFact rest f x
  | _ :: rest => coreLookupFact rest f x
  end.

Lemma coreLookupFact_sound : forall rho E f x ans tf tx,
  CoreEnvSat rho E -> Grounds rho f tf -> Grounds rho x tx ->
  coreLookupFact E f x = Some ans ->
  exists ta, Grounds rho ans ta /\ EvalsTo tf tx ta.
Proof.
  intros rho E f x ans tf tx HE Hf Hx Hl.
  induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : CoreEnvSat rho rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hl; try (apply IH; assumption).
  destruct (andb (valEq f v) (valEq x v0)) eqn:Hc; [| apply IH; assumption].
  inversion Hl; subst v1. apply andb_true_iff_n in Hc. destruct Hc as [H1 H2].
  apply valEq_iff in H1. apply valEq_iff in H2. subst v v0.
  destruct (HE (CLFact f x ans) (or_introl eq_refl)) as [tf' [tx' [ta [Hcf [Hcx [Ha He]]]]]].
  rewrite (grounds_det rho f tf tf' Hf Hcf), (grounds_det rho x tx tx' Hx Hcx).
  exists ta. split; assumption.
Qed.

Lemma coreLookupFact_lt : forall n E f x ans,
  coreEvalLt n E -> coreLookupFact E f x = Some ans -> valLt n ans.
Proof.
  intros n E f x ans HE Hl. induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : coreEvalLt n rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hl; try (apply IH; assumption).
  destruct (andb (valEq f v) (valEq x v0)); [| apply IH; assumption].
  inversion Hl; subst. exact (proj2 (proj2 (HE (CLFact v v0 ans) (or_introl eq_refl)))).
Qed.

Fixpoint coreHasAbsurd (E : CoreEval) : bool :=
  match E with
  | nil => false
  | CLAbsurd :: _ => true
  | _ :: rest => coreHasAbsurd rest
  end.

Lemma coreHasAbsurd_false : forall rho E, CoreEnvSat rho E -> coreHasAbsurd E = true -> False.
Proof.
  intros rho E HE H. induction E as [|l rest IH]; [discriminate |].
  destruct l; simpl in H; try (apply IH; [intros z Hz; apply HE; right; exact Hz | exact H]).
  exact (HE CLAbsurd (or_introl eq_refl)).
Qed.

Fixpoint coreHitsTriWall (E : CoreEval) (f : Val) (u : nat) : bool :=
  match E with
  | nil => false
  | CLAbstract w :: rest => orb (Nat.eqb w u) (coreHitsTriWall rest f u)
  | CLQuotSym norm w :: rest => orb (andb (Nat.eqb w u) (negb (valEq f (VConc norm)))) (coreHitsTriWall rest f u)
  | _ :: rest => coreHitsTriWall rest f u
  end.

Fixpoint coreHitsAppWall (E : CoreEval) (u : nat) : bool :=
  match E with
  | nil => false
  | CLAbstract w :: rest => orb (Nat.eqb w u) (coreHitsAppWall rest u)
  | _ :: rest => coreHitsAppWall rest u
  end.

Definition coreHitsEqWall (E : CoreEval) (v : Val) : bool :=
  match v with
  | VSym u => coreHitsAppWall E u
  | _ => false
  end.

Inductive CoreSplitInfo : Type :=
  | CSNone  : CoreSplitInfo
  | CSTree  : CoreSplitInfo
  | CSData  : (Tree -> Prop) -> list CaseBranch -> CoreSplitInfo
  | CSSigma : CoreTy -> (Val -> CoreTy) -> CoreSplitInfo.

Fixpoint coreLookupSplit (E : CoreEval) (u : nat) : CoreSplitInfo :=
  match E with
  | nil => CSNone
  | CLTreeSym w :: rest => if Nat.eqb w u then CSTree else coreLookupSplit rest u
  | CLDataSym P cs w :: rest => if Nat.eqb w u then CSData P cs else coreLookupSplit rest u
  | CLSigmaSym w A B :: rest => if Nat.eqb w u then CSSigma A B else coreLookupSplit rest u
  | _ :: rest => coreLookupSplit rest u
  end.

Lemma coreLookupSplit_data_sat : forall rho E u P cs,
  CoreEnvSat rho E -> coreLookupSplit E u = CSData P cs -> P (rho u) /\ Covers P cs.
Proof.
  intros rho E u P cs HE Hs. induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : CoreEnvSat rho rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hs; try (apply IH; assumption);
    destruct (Nat.eqb n u) eqn:Heq; try discriminate; try (apply IH; assumption).
  apply eqb_eq_n in Heq. subst n. inversion Hs; subst.
  exact (HE (CLDataSym P cs u) (or_introl eq_refl)).
Qed.

Lemma coreLookupSplit_sigma_sat : forall rho E u A B,
  CoreEnvSat rho E -> coreLookupSplit E u = CSSigma A B ->
  (exists a b, rho u = TFork a b /\ CoreSemInhab rho a A /\ CoreSemInhab rho b (B (VConc a))) /\
  CoreTyWf A /\ (forall a, CoreTyWf (B a)) /\ CoreTyFamCoherent B.
Proof.
  intros rho E u A B HE Hs. induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : CoreEnvSat rho rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hs; try (apply IH; assumption);
    destruct (Nat.eqb n u) eqn:Heq; try discriminate; try (apply IH; assumption).
  apply eqb_eq_n in Heq. subst n. inversion Hs; subst.
  exact (HE (CLSigmaSym u A B) (or_introl eq_refl)).
Qed.

Lemma coreLookupSplit_sigma_lt : forall n E u A B,
  coreEvalLt n E -> coreLookupSplit E u = CSSigma A B ->
  coreTyLt n A /\ (forall m v, n <= m -> valLt m v -> coreTyLt m (B v)).
Proof.
  intros n E u A B HE Hs. induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : coreEvalLt n rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hs; try (apply IH; assumption);
    destruct (Nat.eqb n0 u) eqn:Heq; try discriminate; try (apply IH; assumption).
  apply eqb_eq_n in Heq. subst n0. inversion Hs; subst.
  exact (proj2 (HE (CLSigmaSym u A B) (or_introl eq_refl))).
Qed.

Fixpoint coreLookupFn (E : CoreEval) (u : nat) : option (CoreTy * (Val -> CoreTy)) :=
  match E with
  | nil => None
  | CLFnAssm w A B :: rest => if Nat.eqb w u then Some (A, B) else coreLookupFn rest u
  | _ :: rest => coreLookupFn rest u
  end.

Lemma coreLookupFn_sat : forall rho E u A B,
  CoreEnvSat rho E -> coreLookupFn E u = Some (A, B) ->
  (forall x, CoreSemInhab rho x A -> exists y, EvalsTo (rho u) x y /\ CoreSemInhab rho y (B (VConc x))) /\
  CoreTyWf A /\ (forall a, CoreTyWf (B a)) /\ CoreTyFamCoherent B.
Proof.
  intros rho E u A B HE Hs. induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : CoreEnvSat rho rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hs; try (apply IH; assumption).
  destruct (Nat.eqb n u) eqn:Heq; [| apply IH; assumption].
  apply eqb_eq_n in Heq. subst n. inversion Hs; subst.
  exact (HE (CLFnAssm u A B) (or_introl eq_refl)).
Qed.

Lemma coreLookupFn_lt : forall n E u A B,
  coreEvalLt n E -> coreLookupFn E u = Some (A, B) ->
  coreTyLt n A /\ (forall m v, n <= m -> valLt m v -> coreTyLt m (B v)).
Proof.
  intros n E u A B HE Hs. induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : coreEvalLt n rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hs; try (apply IH; assumption).
  destruct (Nat.eqb n0 u) eqn:Heq; [| apply IH; assumption].
  apply eqb_eq_n in Heq. subst n0. inversion Hs; subst.
  exact (proj2 (HE (CLFnAssm u A B) (or_introl eq_refl))).
Qed.

Fixpoint coreLookupCut (E : CoreEval) (f : Tree) : option (CoreTy * (Val -> CoreTy)) :=
  match E with
  | nil => None
  | CLCutAs fc A B :: rest => if treeEq f fc then Some (A, B) else coreLookupCut rest f
  | _ :: rest => coreLookupCut rest f
  end.

Lemma coreLookupCut_sat : forall rho E f A B,
  CoreEnvSat rho E -> coreLookupCut E f = Some (A, B) ->
  (forall x, CoreSemInhab rho x A -> exists y, EvalsTo f x y /\ CoreSemInhab rho y (B (VConc x))) /\
  CoreTyWf A /\ (forall a, CoreTyWf (B a)) /\ CoreTyFamCoherent B.
Proof.
  intros rho E f A B HE Hs. induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : CoreEnvSat rho rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hs; try (apply IH; assumption).
  destruct (treeEq f t) eqn:Heq; [| apply IH; assumption].
  apply treeEq_iff in Heq. subst t. inversion Hs; subst.
  exact (HE (CLCutAs f A B) (or_introl eq_refl)).
Qed.

Lemma coreLookupCut_lt : forall n E f A B,
  coreEvalLt n E -> coreLookupCut E f = Some (A, B) ->
  coreTyLt n A /\ (forall m v, n <= m -> valLt m v -> coreTyLt m (B v)).
Proof.
  intros n E f A B HE Hs. induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : coreEvalLt n rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hs; try (apply IH; assumption).
  destruct (treeEq f t) eqn:Heq; [| apply IH; assumption].
  apply treeEq_iff in Heq. subst t. inversion Hs; subst.
  exact (HE (CLCutAs f A B) (or_introl eq_refl)).
Qed.

Fixpoint coreLookupRec (E : CoreEval) (f : Tree) : option (Val * CoreTy * (Val -> CoreTy)) :=
  match E with
  | nil => None
  | CLRecGuard fc orig A B :: rest => if treeEq f fc then Some (orig, A, B) else coreLookupRec rest f
  | _ :: rest => coreLookupRec rest f
  end.

Lemma coreLookupRec_sat : forall rho E f orig A B,
  CoreEnvSat rho E -> coreLookupRec E f = Some (orig, A, B) ->
  (exists tOrig, Grounds rho orig tOrig) /\
  (forall tOrig, Grounds rho orig tOrig ->
    forall x, strictSubterm x tOrig = true -> CoreSemInhab rho x A ->
      exists y, EvalsTo f x y /\ CoreSemInhab rho y (B (VConc x))) /\
  CoreTyWf A /\ (forall a, CoreTyWf (B a)) /\ CoreTyFamCoherent B.
Proof.
  intros rho E f orig A B HE Hs. induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : CoreEnvSat rho rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hs; try (apply IH; assumption).
  destruct (treeEq f t) eqn:Heq; [| apply IH; assumption].
  apply treeEq_iff in Heq. subst t. inversion Hs; subst.
  exact (HE (CLRecGuard f orig A B) (or_introl eq_refl)).
Qed.

Lemma coreLookupRec_lt : forall n E f orig A B,
  coreEvalLt n E -> coreLookupRec E f = Some (orig, A, B) ->
  valLt n orig /\ coreTyLt n A /\ (forall m v, n <= m -> valLt m v -> coreTyLt m (B v)).
Proof.
  intros n E f orig A B HE Hs. induction E as [|l rest IH]; [discriminate |].
  assert (Hrest : coreEvalLt n rest) by (intros z Hz; apply HE; right; exact Hz).
  destruct l; simpl in Hs; try (apply IH; assumption).
  destruct (treeEq f t) eqn:Heq; [| apply IH; assumption].
  apply treeEq_iff in Heq. subst t. inversion Hs; subst.
  exact (HE (CLRecGuard f orig A B) (or_introl eq_refl)).
Qed.

(* Installing ALL `brObligs` on a `CSData` split *)
Fixpoint installObligs (offset : nat) (obs : list ((Tree -> Prop) * nat)) (E : CoreEval) : CoreEval :=
  match obs with
  | nil => E
  | ob :: rest => CLPredAssm (VSym (offset + snd ob)) (fst ob) :: installObligs offset rest E
  end.

Lemma installObligs_sat : forall rho offset obs E,
  (forall ob, InList ob obs -> fst ob (rho (offset + snd ob))) ->
  CoreEnvSat rho E ->
  CoreEnvSat rho (installObligs offset obs E).
Proof.
  intros rho offset obs E Hobs HE. induction obs as [|ob rest IH]; simpl; [exact HE |].
  apply coreEnvSat_cons.
  - exists (rho (offset + snd ob)). split; [constructor | exact (Hobs ob (or_introl eq_refl))].
  - apply IH. intros z Hz. apply Hobs. right. exact Hz.
Qed.

Lemma installObligs_lt : forall offset span obs E,
  obligsMaxHole obs <= span ->
  coreEvalLt (offset + span) E ->
  coreEvalLt (offset + span) (installObligs offset obs E).
Proof.
  intros offset span obs E Hle HE. induction obs as [|ob rest IH]; [exact HE |].
  change (Nat.max (S (snd ob)) (obligsMaxHole rest) <= span) in Hle.
  intros l [Hl | Hmem].
  - subst l. simpl. apply add_lt_mono_l. exact (le_trans_n _ _ _ (le_max_l_n _ _) Hle).
  - exact (IH (le_trans_n _ _ _ (le_max_r_n _ _) Hle) l Hmem).
Qed.

(* Core Assume (`assume(T, u, E)`) *)
Fixpoint coreAssumeTy (T : CoreTy) (u : nat) (E : CoreEval) : CoreEval :=
  match T with
  | CTAny           => E
  | CTEmpty         => CLAbsurd :: E
  | CTTree          => CLTreeSym u :: E
  | CTData P cs     => CLDataSym P cs u :: CLPredAssm (VSym u) P :: E
  | CTRefine A P    => CLPredAssm (VSym u) P :: coreAssumeTy A u E
  | CTThe A tgt     => CLEqAssm (VSym u) tgt :: coreAssumeTy A u E
  | CTEq a b        => CLEqAssm a b :: CLSubst u (VConc TLeaf) :: E
  | CTSigma A B     => CLSigmaSym u A B :: E
  | CTPi A B        => CLFnAssm u A B :: E
  | CTPartialPi _ _ => E
  end.

Lemma coreAssumeTy_sound : forall rho T u E,
  CoreTyWf T -> CoreSemInhab rho (rho u) T -> CoreEnvSat rho E ->
  CoreEnvSat rho (coreAssumeTy T u E).
Proof.
  intros rho T u E. generalize dependent E. induction T; intros E Hwf Hsem HE; simpl in *; try exact HE.
  - destruct Hsem.
  - apply coreEnvSat_cons; [exact I | exact HE].
  - apply coreEnvSat_cons; [split; assumption |].
    apply coreEnvSat_cons; [exists (rho u); split; [constructor | exact Hsem] | exact HE].
  - destruct Hsem as [HA HP].
    apply coreEnvSat_cons; [exists (rho u); split; [constructor | exact HP] | exact (IHT E Hwf HA HE)].
  - destruct Hsem as [HA Htgt].
    apply coreEnvSat_cons; [exists (rho u); split; [constructor | exact Htgt] | exact (IHT E Hwf HA HE)].
  - destruct Hsem as [Hleaf [t [Ha Hb]]].
    apply coreEnvSat_cons; [exists t; split; assumption |].
    apply coreEnvSat_cons; [simpl; rewrite Hleaf; constructor | exact HE].
  - destruct Hwf as [HwA [HwB Hcoh]].
    apply coreEnvSat_cons; [exact (conj Hsem (conj HwA (conj HwB Hcoh))) | exact HE].
  - destruct Hwf as [HwA [HwB Hcoh]].
    apply coreEnvSat_cons; [exact (conj Hsem (conj HwA (conj HwB Hcoh))) | exact HE].
Qed.

Lemma coreAssumeTy_lt : forall n T u E,
  u < n -> coreTyLt n T -> coreEvalLt n E -> coreEvalLt n (coreAssumeTy T u E).
Proof.
  intros n T u E Hu. generalize dependent E. induction T; intros E HT HE; simpl in *; try exact HE.
  - intros ly [Hl | Hm]; [subst ly; exact I | exact (HE ly Hm)].
  - intros ly [Hl | Hm]; [subst ly; exact Hu | exact (HE ly Hm)].
  - intros ly [Hl | [Hl | Hm]]; [subst ly; exact Hu | subst ly; exact Hu | exact (HE ly Hm)].
  - intros ly [Hl | Hm]; [subst ly; exact Hu | exact (IHT E HT HE ly Hm)].
  - destruct HT as [HA Htgt].
    intros ly [Hl | Hm]; [subst ly; split; assumption | exact (IHT E HA HE ly Hm)].
  - destruct HT as [Ha Hb].
    intros ly [Hl | [Hl | Hm]]; [subst ly; split; assumption | subst ly; split; [exact Hu | exact I] | exact (HE ly Hm)].
  - destruct HT as [HA HB].
    intros ly [Hl | Hm]; [subst ly; exact (conj Hu (conj HA HB)) | exact (HE ly Hm)].
  - destruct HT as [HA HB].
    intros ly [Hl | Hm]; [subst ly; exact (conj Hu (conj HA HB)) | exact (HE ly Hm)].
Qed.

(* Delivery for `CoreEval` *)
Fixpoint coreDeliver (E : CoreEval) (v0 : Val) (st : list VFrame) {struct st} : VMachine :=
  match st with
  | nil => VMDone v0
  | VFTo arg :: rest => VMRun v0 arg rest
  | VFRes fn :: rest => VMRun fn v0 rest
  | VFS b x :: rest =>
    let v := coreResolve E v0 in
    if vKShaped v then coreDeliver E (vSnd v) rest
    else if vKShaped b then VMRun v (vSnd b) rest
    else VMRun b x (VFRes v :: rest)
  end.

Lemma coreDeliver_sound : forall rho E vs cs v0 tv,
  CoreEnvSat rho E -> Grounds rho v0 tv -> GroundsStack rho vs cs ->
  exists mc, GroundsMachine rho (coreDeliver E v0 vs) mc /\
    (forall r, Reaches mc r -> Reaches (mDeliver tv cs) r).
Proof.
  intros rho E vs cs v0 tv HE Hv Hs.
  generalize dependent tv. generalize dependent v0.
  induction Hs; intros v0 tv Hv.
  - exists (MDone tv). split; [constructor; exact Hv | intros r H; exact H].
  - destruct H; simpl.
    + exists (MRun tv ta cs). split; [constructor; assumption | intros r Hr; exact Hr].
    + exists (MRun tf tv cs). split; [constructor; assumption | intros r Hr; exact Hr].
    + pose proof (coreResolve_grounds rho E v0 tv HE Hv) as Hv'.
      destruct (vKShaped (coreResolve E v0)) eqn:Hkv.
      * destruct (grounds_vKShaped_true rho _ tv Hv' Hkv) as [w [Htv Hw]]. subst tv.
        destruct (IHHs (vSnd (coreResolve E v0)) w Hw) as [mc [Hgm Himp]].
        exists mc. split; [exact Hgm | exact Himp].
      * destruct (vKShaped b) eqn:Hkb.
        -- destruct (grounds_vKShaped_true rho b tb H Hkb) as [u [Htb Hu]]. subst tb.
           exists (MRun tv u cs). split; [constructor; assumption |].
           intros r Hr. destruct tv as [|vc | va w]; [exact Hr | exact Hr |].
           destruct va; [| exact Hr | exact Hr].
           apply reaches_iff_step in Hr. exact Hr.
        -- exists (MRun tb tx (FRes tv :: cs)).
           split; [constructor; [exact H | exact H0 | constructor; [constructor; exact Hv' | exact Hs]] |].
           intros r Hr.
           destruct tv as [|vc | va w].
           ++ destruct tb as [|bc | ba u]; [exact Hr | exact Hr |].
              destruct ba; [exact (reaches_res_b_k u tx TLeaf cs r Hr) | exact Hr | exact Hr].
           ++ destruct tb as [|bc | ba u]; [exact Hr | exact Hr |].
              destruct ba; [exact (reaches_res_b_k u tx (TStem vc) cs r Hr) | exact Hr | exact Hr].
           ++ destruct va; [exact (reaches_res_k_discard tb tx w cs r Hr) | |];
              destruct tb as [|bc | ba u]; try exact Hr;
              destruct ba; try exact Hr; exact (reaches_res_b_k u tx _ cs r Hr).
Qed.

Lemma coreDeliver_lt : forall n E vs v0,
  coreEvalLt n E -> valLt n v0 -> stackLt n vs -> machineLt n (coreDeliver E v0 vs).
Proof.
  intros n E vs. induction vs as [|fr rest IH]; intros v0 HE Hv Hst; simpl.
  - exact Hv.
  - assert (Hflt : frameLt n fr) by (apply Hst; left; reflexivity).
    assert (Hrlt : stackLt n rest) by (intros z Hz; apply Hst; right; exact Hz).
    destruct fr as [arg | fn | b x]; simpl in Hflt.
    + repeat split; assumption.
    + repeat split; assumption.
    + pose proof (coreResolve_lt n E v0 HE Hv) as Hv'.
      destruct (vKShaped (coreResolve E v0)) eqn:Hkv.
      * apply IH; [exact HE | apply valLt_vSnd; exact Hv' | exact Hrlt].
      * destruct (vKShaped b) eqn:Hkb.
        -- repeat split; [exact Hv' | apply valLt_vSnd; exact (proj1 Hflt) | exact Hrlt].
        -- repeat split; [exact (proj1 Hflt) | exact (proj2 Hflt) |].
           intros z [Hz | Hz]; [subst z; exact Hv' | exact (Hrlt z Hz)].
Qed.

(* Unpack `asComb T fn` *)
Definition unpackAsComb (t : Tree) : option (Tree * Tree) :=
  match t with
  | TFork (TStem asA) (TFork TLeaf (TFork T0 fn0)) =>
      if treeEq asA asApply then Some (T0, fn0) else None
  | _ => None
  end.

Lemma unpackAsComb_sound : forall t T0 fn0,
  unpackAsComb t = Some (T0, fn0) -> t = asComb T0 fn0.
Proof.
  intros t T0 fn0 H.
  destruct t as [|c | l r]; try discriminate.
  destruct l as [|asA |]; try discriminate.
  destruct r as [|rc | rl rr]; try discriminate.
  destruct rl; try discriminate.
  destruct rr as [|rrc | T1 fn1]; try discriminate.
  simpl in H. destruct (treeEq asA asApply) eqn:Heq; [| discriminate].
  apply treeEq_iff in Heq. subst asA. inversion H; subst. reflexivity.
Qed.

(* Predicate oracle soundness interface *)
Definition PredOracleSound (predChk : CoreEval -> Val -> (Tree -> Prop) -> bool) : Prop :=
  forall rho E v tv P, CoreEnvSat rho E -> Grounds rho v tv -> predChk E v P = true -> P tv.

(* 11e. Structurally Recursive Wired `mkCoreEngines` (`coreRunEv` + `coreCheckTy`) *)
Record CoreEngines : Type := mkCoreEng {
  ceRun : CoreEval -> nat -> VMachine -> (CoreEval -> nat -> Val -> Res) -> Res;
  ceChk : CoreEval -> nat -> Val -> CoreTy -> Res
}.

Definition coreStepBaseWith
    (prevRun : CoreEval -> nat -> VMachine -> (CoreEval -> nat -> Val -> Res) -> Res)
    (E : CoreEval) (next : nat) (f x : Val) (stack : list VFrame)
    (k : CoreEval -> nat -> Val -> Res) : Res :=
  if isSym f then RFail
  else if vIsLeaf f then
    prevRun E next (coreDeliver E (vStem x) stack) k
  else if vIsStem f then
    prevRun E next (coreDeliver E (vFork (vChild f) x) stack) k
  else
    let a := vFst f in
    let b := vSnd f in
    if isSym a then RFail
    else if vIsLeaf a then
      prevRun E next (coreDeliver E b stack) k
    else if vIsStem a then
      let c := vChild a in
      if vKShaped c then
        let v := coreResolve E (vSnd c) in
        if vKShaped v then
          prevRun E next (coreDeliver E (vSnd v) stack) k
        else if vKShaped b then
          prevRun E next (VMRun v (vSnd b) stack) k
        else
          prevRun E next (VMRun b x (VFRes v :: stack)) k
      else
        prevRun E next (VMRun c x (VFS b x :: stack)) k
    else
      if isSym x then
        match x with
        | VSym u =>
          if coreHitsTriWall E f u then RFault
          else
            match coreLookupSplit E u with
            | CSNone => RFail
            | CSTree =>
              let E_l := CLSubst u (VConc TLeaf) :: E in
              let c_u := VSym next in
              let E_s := CLTreeSym next :: CLSubst u (vStem c_u) :: E in
              let l_u := VSym next in
              let r_u := VSym (S next) in
              let E_f := CLTreeSym (S next) :: CLTreeSym next :: CLSubst u (vFork l_u r_u) :: E in
              andThen
                (prevRun E_l next (VMRun f (VConc TLeaf) stack) k)
                (andThen
                  (prevRun E_s (S next) (VMRun f (vStem c_u) stack) k)
                  (prevRun E_f (S (S next)) (VMRun f (vFork l_u r_u) stack) k))
            | CSData _ cs =>
              eachBranch cs (fun br =>
                let span := branchSpan br in
                let sh := patToVal next (brShape br) in
                let E1 := installObligs next (brObligs br) (CLSubst u sh :: E) in
                prevRun E1 (next + span) (VMRun f sh stack) k)
            | CSSigma A B =>
              let a_u := VSym next in
              let b_u := VSym (S next) in
              let ab := vFork a_u b_u in
              let E1 := coreAssumeTy (B a_u) (S next) (coreAssumeTy A next (CLSubst u ab :: E)) in
              prevRun E1 (S (S next)) (VMRun f ab stack) k
            end
        | _ => RFail
        end
      else if vIsLeaf x then
        prevRun E next (coreDeliver E (vFst a) stack) k
      else if vIsStem x then
        prevRun E next (VMRun (vSnd a) (vChild x) stack) k
      else
        prevRun E next (VMRun b (vFst x) (VFTo (vSnd x) :: stack)) k.

Fixpoint mkCoreEngines (teqComb : Tree) (predChk : CoreEval -> Val -> (Tree -> Prop) -> bool)
    (fuel : nat) : CoreEngines :=
  match fuel with
  | 0 =>
    mkCoreEng
      (fun E next m k =>
        match m with
        | VMDone v => k E next v
        | VMRun _ _ _ => if coreHasAbsurd E then RYes else RFail
        end)
      (fun E _ _ _ => if coreHasAbsurd E then RYes else RFail)
  | S fl =>
    let prev := mkCoreEngines teqComb predChk fl in
    mkCoreEng
      (fun E next m k =>
        match m with
        | VMDone v => k E next v
        | VMRun f0 x0 stack =>
          if coreHasAbsurd E then RYes
          else
            let f := coreResolve E f0 in
            let x := coreResolve E x0 in
            match coreLookupFact E f x with
            | Some ans => ceRun prev E next (coreDeliver E ans stack) k
            | None =>
              if valEq f (VConc teqComb) then
                ceRun prev E next (coreDeliver E (VCall (VConc teqComb) x) stack) k
              else
                match f with
                | VCall (VConc tc) a =>
                  if treeEq tc teqComb then
                    if orb (coreHitsEqWall E a) (coreHitsEqWall E x) then RFault
                    else if coreEqClosure (S fl) E a x then
                      ceRun prev E next (coreDeliver E (VConc tTrue) stack) k
                    else
                      match a, x with
                      | VConc ca, VConc cx =>
                        if treeEq ca cx then
                          ceRun prev E next (coreDeliver E (VConc tTrue) stack) k
                        else
                          ceRun prev E next (coreDeliver E (VConc tFalse) stack) k
                      | _, _ => RFail
                      end
                  else RFail
                | VSym g =>
                  if coreHitsAppWall E g then RFault
                  else
                    match coreLookupFn E g with
                    | Some (A, B) =>
                      andThen (ceChk prev E next x A)
                        (let r := VSym next in
                         let E1 := coreAssumeTy (B x) next E in
                         ceRun prev E1 (S next) (coreDeliver E1 r stack) k)
                    | None => RFail
                    end
                | VConc cf =>
                  match unpackAsComb cf with
                  | Some (_, fn) =>
                    match coreLookupCut E fn with
                    | Some (A, B) =>
                      andThen (ceChk prev E next x A)
                        (let r := VSym next in
                         let E1 := coreAssumeTy (B x) next E in
                         ceRun prev E1 (S next) (coreDeliver E1 r stack) k)
                    | None =>
                      ceRun prev E next (VMRun (VConc fn) x stack) k
                    end
                  | None =>
                    match coreLookupRec E cf with
                    | Some (orig, A, B) =>
                      if valStrictSubterm x (coreResolve E orig) then
                        andThen (ceChk prev E next x A)
                          (let r := VSym next in
                           let E1 := coreAssumeTy (B x) next E in
                           ceRun prev E1 (S next) (coreDeliver E1 r stack) k)
                      else RFail
                    | None => coreStepBaseWith (ceRun prev) E next f x stack k
                    end
                  end
                | _ => coreStepBaseWith (ceRun prev) E next f x stack k
                end
            end
        end)
      (fun E next v0 T =>
        if coreHasAbsurd E then RYes
        else
          let v := coreResolve E v0 in
          match T with
          | CTAny           => RYes
          | CTEmpty         => RFail
          | CTTree          => RYes
          | CTData P _      => if predChk E v P then RYes else RFail
          | CTRefine A P    =>
              andThen (ceChk prev E next v A)
                      (if predChk E v P then RYes else RFail)
          | CTThe A tgt     =>
              andThen (ceChk prev E next v A)
                      (if coreEqClosure (S fl) E v (coreResolve E tgt) then RYes else RFail)
          | CTEq a b        =>
              if andb (vIsLeaf v) (coreEqClosure (S fl) E (coreResolve E a) (coreResolve E b)) then RYes else RFail
          | CTSigma A B     =>
              if isSym v then RFail
              else if vIsFork v then
                andThen (ceChk prev E next (vFst v) A) (ceChk prev E next (vSnd v) (B (vFst v)))
              else RFail
          | CTPi A B        =>
              let u := VSym next in
              let E1 := coreAssumeTy A next E in
              ceRun prev E1 (S next) (VMRun v u nil)
                (fun E' next' res => ceChk prev E' next' res (B u))
          | CTPartialPi _ _ => RFail
          end)
  end.

Definition coreRunEv (teqComb : Tree) (predChk : CoreEval -> Val -> (Tree -> Prop) -> bool)
    (E : CoreEval) (fl next : nat) (m : VMachine) (k : CoreEval -> nat -> Val -> Res) : Res :=
  ceRun (mkCoreEngines teqComb predChk fl) E next m k.

Definition coreCheckTy (teqComb : Tree) (predChk : CoreEval -> Val -> (Tree -> Prop) -> bool)
    (E : CoreEval) (fl next : nat) (v : Val) (T : CoreTy) : Res :=
  ceChk (mkCoreEngines teqComb predChk fl) E next v T.

(* Mutual fuel-indexed soundness invariant *)
Definition CoreContSound (P : Tree -> Prop) (next0 : nat) (rho0 : nat -> Tree)
    (k : CoreEval -> nat -> Val -> Res) : Prop :=
  forall E' next' v_s rho' v_c,
    next0 <= next' ->
    (forall i, i < next0 -> rho0 i = rho' i) ->
    coreEvalLt next' E' ->
    valLt next' v_s ->
    CoreEnvSat rho' E' ->
    Grounds rho' v_s v_c ->
    k E' next' v_s = RYes ->
    P v_c.

Definition CoreSoundEval (teqComb : Tree) (predChk : CoreEval -> Val -> (Tree -> Prop) -> bool) (fuel : nat) : Prop :=
  forall E next m mc P k rho,
    coreEvalLt next E ->
    machineLt next m ->
    CoreEnvSat rho E ->
    GroundsMachine rho m mc ->
    CoreContSound P next rho k ->
    coreRunEv teqComb predChk E fuel next m k = RYes ->
    exists v_c, Reaches mc v_c /\ P v_c.

Definition CoreCheckSound (teqComb : Tree) (predChk : CoreEval -> Val -> (Tree -> Prop) -> bool) (fuel : nat) : Prop :=
  forall E next v tv T rho,
    coreEvalLt next E ->
    valLt next v ->
    coreTyLt next T ->
    CoreTyWf T ->
    CoreEnvSat rho E ->
    Grounds rho v tv ->
    coreCheckTy teqComb predChk E fuel next v T = RYes ->
    CoreSemInhab rho tv T.

Lemma coreContSound_extend : forall P next0 next1 r0 r1 k,
  next0 <= next1 ->
  (forall i, i < next0 -> r0 i = r1 i) ->
  CoreContSound P next0 r0 k ->
  CoreContSound P next1 r1 k.
Proof.
  intros P next0 next1 r0 r1 k Hle Hag Hk E' next' v_s rho' v_c Hnx' Hag' HElt Hvlt Hsat Hg Hyes.
  apply (Hk E' next' v_s rho' v_c (le_trans_n next0 next1 next' Hle Hnx')); try assumption.
  intros i Hi. rewrite (Hag i Hi). apply Hag'. exact (lt_le_trans_n i next0 next1 Hi Hle).
Qed.

Lemma coreStepBase_sound : forall teqComb predChk fuel,
  CoreSoundEval teqComb predChk fuel ->
  forall E next f x tf tx vs cs P k rho,
    coreEvalLt next E ->
    valLt next f -> valLt next x -> stackLt next vs ->
    CoreEnvSat rho E ->
    Grounds rho f tf -> Grounds rho x tx -> GroundsStack rho vs cs ->
    CoreContSound P next rho k ->
    coreStepBaseWith (ceRun (mkCoreEngines teqComb predChk fuel)) E next f x vs k = RYes ->
    exists v_c, Reaches (MRun tf tx cs) v_c /\ P v_c.
Proof.
  intros teqComb predChk fuel IHE E next f x tf tx vs cs P k rho HElt Hflt Hxlt Hstlt Hsat Hf Hx Hst Hk Hyes.
  unfold coreStepBaseWith in Hyes.
  destruct (isSym f) eqn:Hsymf; [discriminate |].
  destruct (grounds_non_sym_cases rho f tf Hf Hsymf)
    as [[Hleaf Htf] | [[Hnl [Hstem [ct [Htf Hcg]]]] | [Hnl [Hns [Hfork [at_ [bt [Htf [Hag Hbg]]]]]]]]];
    subst tf.
  - rewrite Hleaf in Hyes.
    destruct (coreDeliver_sound rho E vs cs (vStem x) (TStem tx) Hsat (grounds_vStem rho x tx Hx) Hst) as [mc' [Hgm' Himp]].
    pose proof (coreDeliver_lt next E vs (vStem x) HElt (valLt_vStem next x Hxlt) Hstlt) as Hdel_lt.
    destruct (IHE E next _ mc' P k rho HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
    exists vc. split; [rewrite <- reaches_of_settle, mSettle_leaf, reaches_of_settle; exact (Himp vc Hrc) | exact HP].
  - rewrite Hnl, Hstem in Hyes.
    destruct (coreDeliver_sound rho E vs cs (vFork (vChild f) x) (TFork ct tx) Hsat (grounds_vFork rho _ _ ct tx Hcg Hx) Hst) as [mc' [Hgm' Himp]].
    pose proof (coreDeliver_lt next E vs (vFork (vChild f) x) HElt (valLt_vFork next _ _ (valLt_vChild next f Hflt) Hxlt) Hstlt) as Hdel_lt.
    destruct (IHE E next _ mc' P k rho HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
    exists vc. split; [rewrite <- reaches_of_settle, mSettle_stem, reaches_of_settle; exact (Himp vc Hrc) | exact HP].
  - rewrite Hnl, Hns in Hyes.
    pose proof (valLt_vFst next f Hflt) as Halt.
    pose proof (valLt_vSnd next f Hflt) as Hblt.
    set (a := vFst f) in *. set (b := vSnd f) in *. clearbody a b.
    destruct (isSym a) eqn:Hsyma; [discriminate |].
    destruct (grounds_non_sym_cases rho a at_ Hag Hsyma)
      as [[Hal Hat] | [[Hanl [Has [ct [Hat Hcg]]]] | [Hanl [Hans [Haf [lt_ [st_ [Hat [Hlg Hsg]]]]]]]]];
      subst at_.
    + rewrite Hal in Hyes.
      destruct (coreDeliver_sound rho E vs cs b bt Hsat Hbg Hst) as [mc' [Hgm' Himp]].
      pose proof (coreDeliver_lt next E vs b HElt Hblt Hstlt) as Hdel_lt.
      destruct (IHE E next _ mc' P k rho HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
      exists vc. split; [rewrite reaches_iff_step; exact (Himp vc Hrc) | exact HP].
    + rewrite Hanl, Has in Hyes.
      pose proof (valLt_vChild next a Halt) as Hclt.
      set (c := vChild a) in *. clearbody c.
      destruct (vKShaped c) eqn:Hkc.
      * destruct (grounds_vKShaped_true rho c ct Hcg Hkc) as [vt [Hct Hvg0]]. subst ct.
        pose proof (coreResolve_grounds rho E (vSnd c) vt Hsat Hvg0) as Hvg.
        pose proof (coreResolve_lt next E (vSnd c) HElt (valLt_vSnd next c Hclt)) as Hvlt.
        set (v := coreResolve E (vSnd c)) in *. clearbody v.
        destruct (vKShaped v) eqn:Hkv.
        -- destruct (grounds_vKShaped_true rho v vt Hvg Hkv) as [wt [Hvt Hwg]]. subst vt.
           destruct (coreDeliver_sound rho E vs cs (vSnd v) wt Hsat Hwg Hst) as [mc' [Hgm' Himp]].
           pose proof (coreDeliver_lt next E vs (vSnd v) HElt (valLt_vSnd next v Hvlt) Hstlt) as Hdel_lt.
           destruct (IHE E next _ mc' P k rho HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
           exists vc. split; [rewrite reaches_iff_step; exact (Himp vc Hrc) | exact HP].
        -- destruct (vKShaped b) eqn:Hkb.
           ++ destruct (grounds_vKShaped_true rho b bt Hbg Hkb) as [ut [Hbt Hug]]. subst bt.
              assert (Hmlt' : machineLt next (VMRun v (vSnd b) vs)) by (repeat split; [exact Hvlt | exact (valLt_vSnd next b Hblt) | exact Hstlt]).
              assert (Hgm' : GroundsMachine rho (VMRun v (vSnd b) vs) (MRun vt ut cs)) by (constructor; assumption).
              destruct (IHE E next _ _ P k rho HElt Hmlt' Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
              exists vc. split; [| exact HP].
              rewrite reaches_iff_step.
              destruct vt as [|vc0 | va w]; [exact Hrc | exact Hrc |].
              destruct va; [apply reaches_iff_step in Hrc; exact Hrc | exact Hrc | exact Hrc].
           ++ assert (Hstlt' : stackLt next (VFRes v :: vs)) by (intros z [Hz | Hz]; [subst z; exact Hvlt | exact (Hstlt z Hz)]).
              assert (Hmlt' : machineLt next (VMRun b x (VFRes v :: vs))) by (repeat split; assumption).
              assert (Hgm' : GroundsMachine rho (VMRun b x (VFRes v :: vs)) (MRun bt tx (FRes vt :: cs))) by (constructor; [exact Hbg | exact Hx | constructor; [constructor; exact Hvg | exact Hst]]).
              destruct (IHE E next _ _ P k rho HElt Hmlt' Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
              exists vc. split; [| exact HP].
              rewrite reaches_iff_step.
              destruct vt as [|vc0 | va w].
              ** destruct bt as [|bc | ba u]; [exact Hrc | exact Hrc |].
                 destruct ba; [exact (reaches_res_b_k u tx TLeaf cs vc Hrc) | exact Hrc | exact Hrc].
              ** destruct bt as [|bc | ba u]; [exact Hrc | exact Hrc |].
                 destruct ba; [exact (reaches_res_b_k u tx (TStem vc0) cs vc Hrc) | exact Hrc | exact Hrc].
              ** destruct va; [exact (reaches_res_k_discard bt tx w cs vc Hrc) | |];
                 destruct bt as [|bc | ba u]; try exact Hrc;
                 destruct ba; try exact Hrc; exact (reaches_res_b_k u tx _ cs vc Hrc).
      * assert (Hstlt' : stackLt next (VFS b x :: vs)) by (intros z [Hz | Hz]; [subst z; split; assumption | exact (Hstlt z Hz)]).
        assert (Hmlt' : machineLt next (VMRun c x (VFS b x :: vs))) by (repeat split; assumption).
        assert (Hgm' : GroundsMachine rho (VMRun c x (VFS b x :: vs)) (MRun ct tx (FS bt tx :: cs))) by (constructor; [exact Hcg | exact Hx | constructor; [constructor; assumption | exact Hst]]).
        destruct (IHE E next _ _ P k rho HElt Hmlt' Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
        exists vc. split; [| exact HP].
        rewrite reaches_iff_step.
        destruct ct as [|cc | ca vt]; [exact Hrc | exact Hrc |].
        destruct ca; [| exact Hrc | exact Hrc].
        rewrite reaches_iff_step in Hrc. simpl in Hrc.
        destruct vt as [|vc0 | va w].
        -- destruct bt as [|bc | ba u]; [exact Hrc | exact Hrc |]; destruct ba; exact Hrc.
        -- destruct bt as [|bc | ba u]; [exact Hrc | exact Hrc |]; destruct ba; exact Hrc.
        -- destruct va; [exact Hrc | |];
           destruct bt as [|bc | ba u]; try exact Hrc; destruct ba; exact Hrc.
    + rewrite Hanl, Hans in Hyes.
      destruct (isSym x) eqn:Hsymx.
      * destruct x as [| | | u |]; try discriminate.
        inversion Hx; subst tx.
        destruct (coreHitsTriWall E f u) eqn:Hwall; [discriminate |].
        destruct (coreLookupSplit E u) as [| | Ps cs_d | A B] eqn:Hsp; [discriminate | | |].
        -- (* CSTree *)
           apply andThen_yes_iff in Hyes. destruct Hyes as [Hyl Hyrest].
           apply andThen_yes_iff in Hyrest. destruct Hyrest as [Hys Hyf].
           destruct (rho u) as [|c0 | l0 r0] eqn:Hru.
           ++ assert (HEl_lt : coreEvalLt next (CLSubst u (VConc TLeaf) :: E)).
              { intros ly [Hly | Hm]; [subst ly; split; [exact Hxlt | exact I] | exact (HElt ly Hm)]. }
              assert (HEl_sat : CoreEnvSat rho (CLSubst u (VConc TLeaf) :: E)).
              { apply coreEnvSat_cons; [simpl; rewrite Hru; constructor | exact Hsat]. }
              assert (Hmlt' : machineLt next (VMRun f (VConc TLeaf) vs)) by (exact (conj Hflt (conj I Hstlt))).
              exact (IHE _ next _ _ P k rho HEl_lt Hmlt' HEl_sat (GMRun rho f (VConc TLeaf) (TFork (TFork lt_ st_) bt) TLeaf vs cs Hf (GConc rho TLeaf) Hst) Hk Hyl).
           ++ set (rho' := fun i => if Nat.eqb i next then c0 else rho i).
              assert (Hagr : forall i, i < next -> rho i = rho' i).
              { intros i Hi. unfold rho'. rewrite (eqb_neq_false i next (lt_neq_n i next Hi)). reflexivity. }
              assert (Hle1 : next <= S next) by (apply le_S, le_n).
              assert (HEs_lt : coreEvalLt (S next) (CLTreeSym next :: CLSubst u (vStem (VSym next)) :: E)).
              { intros ly [Hly | [Hly | Hm]];
                  [subst ly; apply le_n
                  | subst ly; split; [exact (lt_le_trans_n u next (S next) Hxlt Hle1) | apply valLt_vStem; apply le_n]
                  | exact (coreEvalLt_mono next (S next) E Hle1 HElt ly Hm)]. }
              assert (Hru' : rho' u = TStem c0) by (rewrite <- (Hagr u Hxlt); exact Hru).
              assert (Hc0' : rho' next = c0) by (unfold rho'; rewrite eqb_refl_n; reflexivity).
              assert (Hgs : Grounds rho' (vStem (VSym next)) (TStem c0)).
              { rewrite <- Hc0'. apply grounds_vStem. constructor. }
              assert (HEs_sat : CoreEnvSat rho' (CLTreeSym next :: CLSubst u (vStem (VSym next)) :: E)).
              { apply coreEnvSat_cons; [exact I | apply coreEnvSat_cons; [simpl; rewrite Hru'; exact Hgs | exact (coreEnvSat_agree_below rho rho' next E Hagr HElt Hsat)]]. }
              assert (Hmlt' : machineLt (S next) (VMRun f (vStem (VSym next)) vs)).
              { repeat split; [exact (valLt_mono next (S next) f Hle1 Hflt) | apply valLt_vStem; apply le_n | exact (stackLt_mono next (S next) vs Hle1 Hstlt)]. }
              assert (Hgm' : GroundsMachine rho' (VMRun f (vStem (VSym next)) vs) (MRun (TFork (TFork lt_ st_) bt) (TStem c0) cs)).
              { constructor; [exact (grounds_agree_below rho rho' next f _ Hagr Hflt Hf) | exact Hgs | exact (groundsStack_agree_below rho rho' next vs cs Hagr Hstlt Hst)]. }
              exact (IHE _ (S next) _ _ P k rho' HEs_lt Hmlt' HEs_sat Hgm' (coreContSound_extend P next (S next) rho rho' k Hle1 Hagr Hk) Hys).
           ++ set (rho' := fun i => if Nat.eqb i next then l0 else if Nat.eqb i (S next) then r0 else rho i).
              assert (Hagr : forall i, i < next -> rho i = rho' i).
              { intros i Hi. unfold rho'.
                rewrite (eqb_neq_false i next (lt_neq_n i next Hi)).
                rewrite (eqb_neq_false i (S next) (lt_neq_n i (S next) (le_S _ _ Hi))). reflexivity. }
              assert (Hle2 : next <= S (S next)) by (apply le_S, le_S, le_n).
              assert (HEf_lt : coreEvalLt (S (S next)) (CLTreeSym (S next) :: CLTreeSym next :: CLSubst u (vFork (VSym next) (VSym (S next))) :: E)).
              { intros ly [Hly | [Hly | [Hly | Hm]]];
                  [subst ly; apply le_n
                  | subst ly; apply le_S, le_n
                  | subst ly; split; [exact (lt_le_trans_n u next (S (S next)) Hxlt Hle2) | apply valLt_vFork; [apply le_S, le_n | apply le_n]]
                  | exact (coreEvalLt_mono next (S (S next)) E Hle2 HElt ly Hm)]. }
              assert (Hru' : rho' u = TFork l0 r0) by (rewrite <- (Hagr u Hxlt); exact Hru).
              assert (Hl0' : rho' next = l0) by (unfold rho'; rewrite eqb_refl_n; reflexivity).
              assert (Hr0' : rho' (S next) = r0).
              { unfold rho'. rewrite (eqb_neq_false (S next) next (S_neq_n next)), eqb_refl_n. reflexivity. }
              assert (Hgf : Grounds rho' (vFork (VSym next) (VSym (S next))) (TFork l0 r0)).
              { rewrite <- Hl0', <- Hr0'. apply grounds_vFork; constructor. }
              assert (HEf_sat : CoreEnvSat rho' (CLTreeSym (S next) :: CLTreeSym next :: CLSubst u (vFork (VSym next) (VSym (S next))) :: E)).
              { apply coreEnvSat_cons; [exact I | apply coreEnvSat_cons; [exact I | apply coreEnvSat_cons; [simpl; rewrite Hru'; exact Hgf | exact (coreEnvSat_agree_below rho rho' next E Hagr HElt Hsat)]]]. }
              assert (Hmlt' : machineLt (S (S next)) (VMRun f (vFork (VSym next) (VSym (S next))) vs)).
              { split; [exact (valLt_mono next (S (S next)) f Hle2 Hflt) | split; [apply valLt_vFork; [apply le_S, le_n | apply le_n] | exact (stackLt_mono next (S (S next)) vs Hle2 Hstlt)]]. }
              assert (Hgm' : GroundsMachine rho' (VMRun f (vFork (VSym next) (VSym (S next))) vs) (MRun (TFork (TFork lt_ st_) bt) (TFork l0 r0) cs)).
              { constructor; [exact (grounds_agree_below rho rho' next f _ Hagr Hflt Hf) | exact Hgf | exact (groundsStack_agree_below rho rho' next vs cs Hagr Hstlt Hst)]. }
              exact (IHE _ (S (S next)) _ _ P k rho' HEf_lt Hmlt' HEf_sat Hgm' (coreContSound_extend P next (S (S next)) rho rho' k Hle2 Hagr Hk) Hyf).
        -- (* CSData WITH `installObligs`! *)
           destruct (coreLookupSplit_data_sat rho E u Ps cs_d Hsat Hsp) as [Hpu Hcov].
           destruct (Hcov (rho u) Hpu) as [br [Hbr_mem [sig [Hsh Hobs]]]].
           pose proof (eachBranch_yes cs_d _ Hyes br Hbr_mem) as Hbr_yes.
           set (span := branchSpan br) in *.
           set (sh := patToVal next (brShape br)) in *.
           set (rho' := fun i => if Nat.ltb i next then rho i else sig (i - next)).
           assert (Hagr : forall i, i < next -> rho i = rho' i).
           { intros i Hi. unfold rho'. rewrite (proj2 (ltb_lt_n i next) Hi). reflexivity. }
           assert (Hle_sp : next <= next + span) by apply le_add_r.
           assert (Hsh_lt : valLt (next + span) sh) by (apply patToVal_lt; apply le_max_l_n).
           assert (Hsub_lt : coreEvalLt (next + span) (CLSubst u sh :: E)).
           { intros ly [Hly | Hm]; [subst ly; split; [exact (lt_le_trans_n u next (next + span) Hxlt Hle_sp) | exact Hsh_lt] | exact (coreEvalLt_mono next (next + span) E Hle_sp HElt ly Hm)]. }
           assert (HE1_lt : coreEvalLt (next + span) (installObligs next (brObligs br) (CLSubst u sh :: E))).
           { apply installObligs_lt; [apply le_max_r_n | exact Hsub_lt]. }
           assert (Hrho_off : forall w, rho' (next + w) = sig w).
           { intro w. unfold rho'. rewrite (ltb_ge_false (next + w) next (le_add_r next w)), add_sub_cancel_l. reflexivity. }
           assert (Hsh_g : Grounds rho' sh (rho u)).
           { rewrite <- Hsh.
             replace (instPat sig (brShape br)) with (instPat (fun w => rho' (next + w)) (brShape br)).
             - apply grounds_patToVal.
             - apply instPat_agree. intros w _. apply Hrho_off. }
           assert (Hsub_sat : CoreEnvSat rho' (CLSubst u sh :: E)).
           { apply coreEnvSat_cons; [simpl; rewrite <- (Hagr u Hxlt); exact Hsh_g | exact (coreEnvSat_agree_below rho rho' next E Hagr HElt Hsat)]. }
           assert (HE1_sat : CoreEnvSat rho' (installObligs next (brObligs br) (CLSubst u sh :: E))).
           { apply installObligs_sat; [intros ob Hob; rewrite Hrho_off; exact (Hobs ob Hob) | exact Hsub_sat]. }
           assert (Hmlt' : machineLt (next + span) (VMRun f sh vs)).
           { repeat split; [exact (valLt_mono next (next + span) f Hle_sp Hflt) | exact Hsh_lt | exact (stackLt_mono next (next + span) vs Hle_sp Hstlt)]. }
           assert (Hgm' : GroundsMachine rho' (VMRun f sh vs) (MRun (TFork (TFork lt_ st_) bt) (rho u) cs)).
           { constructor; [exact (grounds_agree_below rho rho' next f _ Hagr Hflt Hf) | exact Hsh_g | exact (groundsStack_agree_below rho rho' next vs cs Hagr Hstlt Hst)]. }
           exact (IHE _ (next + span) _ _ P k rho' HE1_lt Hmlt' HE1_sat Hgm' (coreContSound_extend P next (next + span) rho rho' k Hle_sp Hagr Hk) Hbr_yes).
        -- (* CSSigma *)
           destruct (coreLookupSplit_sigma_sat rho E u A B Hsat Hsp) as [[a0 [b0 [Hru [Ha0 Hb0]]]] [HwfA [HwfB HcohB]]].
           destruct (coreLookupSplit_sigma_lt next E u A B HElt Hsp) as [HAlt HBlt].
           set (rho' := fun i => if Nat.eqb i next then a0 else if Nat.eqb i (S next) then b0 else rho i).
           assert (Hagr : forall i, i < next -> rho i = rho' i).
           { intros i Hi. unfold rho'.
             rewrite (eqb_neq_false i next (lt_neq_n i next Hi)).
             rewrite (eqb_neq_false i (S next) (lt_neq_n i (S next) (le_S _ _ Hi))). reflexivity. }
           assert (Hle2 : next <= S (S next)) by (apply le_S, le_S, le_n).
           assert (Ha0' : rho' next = a0) by (unfold rho'; rewrite eqb_refl_n; reflexivity).
           assert (Hb0' : rho' (S next) = b0) by (unfold rho'; rewrite (eqb_neq_false (S next) next (S_neq_n next)), eqb_refl_n; reflexivity).
           assert (Hru' : rho' u = TFork a0 b0) by (rewrite <- (Hagr u Hxlt); exact Hru).
           assert (Hab_g : Grounds rho' (vFork (VSym next) (VSym (S next))) (TFork a0 b0)).
           { rewrite <- Ha0', <- Hb0'. apply grounds_vFork; constructor. }
           assert (Hsub_lt : coreEvalLt (S (S next)) (CLSubst u (vFork (VSym next) (VSym (S next))) :: E)).
           { intros ly [Hly | Hm]; [subst ly; split; [exact (lt_le_trans_n u next (S (S next)) Hxlt Hle2) | apply valLt_vFork; [apply le_S, le_n | apply le_n]] | exact (coreEvalLt_mono next (S (S next)) E Hle2 HElt ly Hm)]. }
           assert (HE1_lt : coreEvalLt (S (S next)) (coreAssumeTy (B (VSym next)) (S next) (coreAssumeTy A next (CLSubst u (vFork (VSym next) (VSym (S next))) :: E)))).
           { apply coreAssumeTy_lt; [apply le_n | exact (HBlt (S (S next)) (VSym next) Hle2 (le_S _ _ (le_n (S next)))) |].
             apply coreAssumeTy_lt; [apply le_S, le_n | exact (coreTyLt_mono next (S (S next)) A Hle2 HAlt) | exact Hsub_lt]. }
           assert (Hsub_sat : CoreEnvSat rho' (CLSubst u (vFork (VSym next) (VSym (S next))) :: E)).
           { apply coreEnvSat_cons; [simpl; rewrite Hru'; exact Hab_g | exact (coreEnvSat_agree_below rho rho' next E Hagr HElt Hsat)]. }
           assert (Ha0_sem : CoreSemInhab rho' (rho' next) A).
           { rewrite Ha0'. exact (proj1 (coreSemInhab_agree_below rho rho' next A Hagr HAlt a0) Ha0). }
           assert (Hb0_sem : CoreSemInhab rho' (rho' (S next)) (B (VSym next))).
           { rewrite Hb0'. apply (HcohB rho' (VSym next) a0 b0).
             - rewrite <- Ha0'. constructor.
             - exact (proj1 (coreSemInhab_agree_below rho rho' next (B (VConc a0)) Hagr (HBlt next (VConc a0) (le_n next) I) b0) Hb0). }
           assert (HE1_sat : CoreEnvSat rho' (coreAssumeTy (B (VSym next)) (S next) (coreAssumeTy A next (CLSubst u (vFork (VSym next) (VSym (S next))) :: E)))).
           { apply coreAssumeTy_sound; [exact (HwfB (VSym next)) | exact Hb0_sem |].
             apply coreAssumeTy_sound; [exact HwfA | exact Ha0_sem | exact Hsub_sat]. }
           assert (Hmlt' : machineLt (S (S next)) (VMRun f (vFork (VSym next) (VSym (S next))) vs)).
           { split; [exact (valLt_mono next (S (S next)) f Hle2 Hflt) | split; [apply valLt_vFork; [apply le_S, le_n | apply le_n] | exact (stackLt_mono next (S (S next)) vs Hle2 Hstlt)]]. }
           assert (Hgm' : GroundsMachine rho' (VMRun f (vFork (VSym next) (VSym (S next))) vs) (MRun (TFork (TFork lt_ st_) bt) (TFork a0 b0) cs)).
           { constructor; [exact (grounds_agree_below rho rho' next f _ Hagr Hflt Hf) | exact Hab_g | exact (groundsStack_agree_below rho rho' next vs cs Hagr Hstlt Hst)]. }
           rewrite Hru.
           exact (IHE _ (S (S next)) _ _ P k rho' HE1_lt Hmlt' HE1_sat Hgm' (coreContSound_extend P next (S (S next)) rho rho' k Hle2 Hagr Hk) Hyes).
      * (* Concrete/constructor `x` *)
        destruct (grounds_non_sym_cases rho x tx Hx Hsymx)
          as [[Hxl Htx] | [[Hxnl [Hxs [xc [Htx Hxcg]]]] | [Hxnl [Hxns [Hxf [xl [xr [Htx [Hxlg Hxrg]]]]]]]]];
          subst tx.
        -- rewrite Hxl in Hyes.
           destruct (coreDeliver_sound rho E vs cs (vFst a) lt_ Hsat Hlg Hst) as [mc' [Hgm' Himp]].
           pose proof (coreDeliver_lt next E vs (vFst a) HElt (valLt_vFst next a Halt) Hstlt) as Hdel_lt.
           destruct (IHE E next _ mc' P k rho HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
           exists vc. split; [rewrite reaches_iff_step; exact (Himp vc Hrc) | exact HP].
        -- rewrite Hxnl, Hxs in Hyes.
           assert (Hmlt' : machineLt next (VMRun (vSnd a) (vChild x) vs)) by (repeat split; [exact (valLt_vSnd next a Halt) | exact (valLt_vChild next x Hxlt) | exact Hstlt]).
           assert (Hgm' : GroundsMachine rho (VMRun (vSnd a) (vChild x) vs) (MRun st_ xc cs)) by (constructor; assumption).
           destruct (IHE E next _ _ P k rho HElt Hmlt' Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
           exists vc. split; [rewrite reaches_iff_step; exact Hrc | exact HP].
        -- rewrite Hxnl, Hxns in Hyes.
           assert (Hstlt' : stackLt next (VFTo (vSnd x) :: vs)) by (intros z [Hz | Hz]; [subst z; exact (valLt_vSnd next x Hxlt) | exact (Hstlt z Hz)]).
           assert (Hmlt' : machineLt next (VMRun b (vFst x) (VFTo (vSnd x) :: vs))) by (repeat split; [exact Hblt | exact (valLt_vFst next x Hxlt) | exact Hstlt']).
           assert (Hgm' : GroundsMachine rho (VMRun b (vFst x) (VFTo (vSnd x) :: vs)) (MRun bt xl (FTo xr :: cs))) by (constructor; [exact Hbg | exact Hxlg | constructor; [constructor; exact Hxrg | exact Hst]]).
           destruct (IHE E next _ _ P k rho HElt Hmlt' Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
           exists vc. split; [rewrite reaches_iff_step; exact Hrc | exact HP].
Qed.

(* MAIN MUTUAL SOUNDNESS THEOREM FOR FULL WIRED CORE KERNEL! *)
Theorem core_sound_eval_and_check : forall teqComb teqPartial predChk,
  TeqSpec teqComb teqPartial ->
  PredOracleSound predChk ->
  forall fuel, CoreSoundEval teqComb predChk fuel /\ CoreCheckSound teqComb predChk fuel.
Proof.
  intros teqComb teqPartial predChk Hteq Hpred fuel.
  induction fuel as [|fl [IHE IHC]].
  - split.
    + intros E next m mc P k rho HElt Hmlt Hsat Hgm Hk Hyes.
      destruct Hgm; unfold coreRunEv in Hyes; simpl in Hyes.
      * exists tv. split; [apply reaches_done | exact (Hk E next v rho tv (le_n next) (fun _ _ => eq_refl) HElt Hmlt Hsat H Hyes)].
      * destruct (coreHasAbsurd E) eqn:Ha; [exfalso; exact (coreHasAbsurd_false rho E Hsat Ha) | discriminate].
    + intros E next v tv T rho _ _ _ _ Hsat _ Hyes.
      unfold coreCheckTy in Hyes; simpl in Hyes. destruct (coreHasAbsurd E) eqn:Ha; [exfalso; exact (coreHasAbsurd_false rho E Hsat Ha) | discriminate].
  - split.
    + (* Part 1: CoreSoundEval (S fl) *)
      intros E next m mc P k rho HElt Hmlt Hsat Hgm Hk Hyes.
      destruct Hgm; unfold coreRunEv in Hyes; cbn [mkCoreEngines ceRun] in Hyes.
      * exists tv. split; [apply reaches_done | exact (Hk E next v rho tv (le_n next) (fun _ _ => eq_refl) HElt Hmlt Hsat H Hyes)].
      * destruct (coreHasAbsurd E) eqn:Ha; [exfalso; exact (coreHasAbsurd_false rho E Hsat Ha) |].
        destruct Hmlt as [Hf0lt [Hx0lt Hstlt]].
        pose proof (coreResolve_grounds rho E f tf Hsat H) as Hf1.
        pose proof (coreResolve_grounds rho E x tx Hsat H0) as Hx1.
        pose proof (coreResolve_lt next E f HElt Hf0lt) as Hf1_lt.
        pose proof (coreResolve_lt next E x HElt Hx0lt) as Hx1_lt.
        set (f1 := coreResolve E f) in *. clearbody f1.
        set (x1 := coreResolve E x) in *. clearbody x1.
        (* 1. Fact shortcut *)
        destruct (coreLookupFact E f1 x1) as [ans|] eqn:Hfact.
        -- destruct (coreLookupFact_sound rho E f1 x1 ans tf tx Hsat Hf1 Hx1 Hfact) as [ta [Hans Hev]].
           pose proof (coreLookupFact_lt next E f1 x1 ans HElt Hfact) as Hans_lt.
           destruct (coreDeliver_sound rho E vs cs ans ta Hsat Hans H1) as [mc' [Hgm' Himp]].
           pose proof (coreDeliver_lt next E vs ans HElt Hans_lt Hstlt) as Hdel_lt.
           destruct (IHE E next _ mc' P k rho HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
           exists vc. split; [exact (reaches_of_evalsTo tf tx ta cs vc Hev (Himp vc Hrc)) | exact HP].
        -- (* 2. tree_eq stage 1 *)
           destruct (valEq f1 (VConc teqComb)) eqn:Hteq1.
           ++ apply valEq_iff in Hteq1. subst f1. inversion Hf1; subst tf.
              pose proof (teq_stage1 teqComb teqPartial Hteq tx) as Hev1.
              assert (Hgcall : Grounds rho (VCall (VConc teqComb) x1) (teqPartial tx)).
              { econstructor; [constructor | exact Hx1 | exact Hev1]. }
              destruct (coreDeliver_sound rho E vs cs (VCall (VConc teqComb) x1) (teqPartial tx) Hsat Hgcall H1) as [mc' [Hgm' Himp]].
              pose proof (coreDeliver_lt next E vs (VCall (VConc teqComb) x1) HElt (conj I Hx1_lt) Hstlt) as Hdel_lt.
              destruct (IHE E next _ mc' P k rho HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
              exists vc. split; [exact (reaches_of_evalsTo teqComb tx (teqPartial tx) cs vc Hev1 (Himp vc Hrc)) | exact HP].
           ++ (* 3. Dispatch on f1 *)
              destruct f1 as [cf | cf1 | fl1 fr1 | g | fc fa].
              ** (* VConc cf: cutAs / recGuard / base *)
                 inversion Hf1; subst.
                 destruct (unpackAsComb tf) as [[T0 fn0]|] eqn:Hup.
                 --- pose proof (unpackAsComb_sound tf T0 fn0 Hup) as Htf_as.
                     destruct (coreLookupCut E fn0) as [[A B]|] eqn:Hcut.
                     +++ apply andThen_yes_iff in Hyes. destruct Hyes as [HchkA Hcont].
                         destruct (coreLookupCut_sat rho E fn0 A B Hsat Hcut) as [Hfn_sem [HwfA [HwfB HcohB]]].
                         destruct (coreLookupCut_lt next E fn0 A B HElt Hcut) as [HAlt HBlt].
                         pose proof (IHC E next x1 tx A rho HElt Hx1_lt HAlt HwfA Hsat Hx1 HchkA) as HxA.
                         destruct (Hfn_sem tx HxA) as [yr [Hev_fn HyrB]].
                         assert (Hev_as : EvalsTo tf tx yr).
                         { rewrite Htf_as. apply asComb_evals_iff. exact Hev_fn. }
                         set (rho' := fun i => if Nat.eqb i next then yr else rho i).
                         assert (Hag : forall i, i < next -> rho i = rho' i) by (intros i Hi; unfold rho'; rewrite (eqb_neq_false i next (lt_neq_n i next Hi)); reflexivity).
                         assert (Hle1 : next <= S next) by (apply le_S, le_n).
                         assert (Hyr' : rho' next = yr) by (unfold rho'; rewrite eqb_refl_n; reflexivity).
                         assert (Hx1' : Grounds rho' x1 tx) by (exact (grounds_agree_below rho rho' next x1 tx Hag Hx1_lt Hx1)).
                         assert (HyrB' : CoreSemInhab rho' (rho' next) (B x1)).
                         { rewrite Hyr'. apply (HcohB rho' x1 tx yr Hx1').
                           exact (proj1 (coreSemInhab_agree_below rho rho' next (B (VConc tx)) Hag (HBlt next (VConc tx) (le_n next) I) yr) HyrB). }
                         assert (HE1_lt : coreEvalLt (S next) (coreAssumeTy (B x1) next E)).
                         { apply coreAssumeTy_lt; [apply le_n | exact (HBlt (S next) x1 Hle1 (valLt_mono next (S next) x1 Hle1 Hx1_lt)) | exact (coreEvalLt_mono next (S next) E Hle1 HElt)]. }
                         assert (HE1_sat : CoreEnvSat rho' (coreAssumeTy (B x1) next E)).
                         { apply coreAssumeTy_sound; [exact (HwfB x1) | exact HyrB' | exact (coreEnvSat_agree_below rho rho' next E Hag HElt Hsat)]. }
                         assert (Hgsym : Grounds rho' (VSym next) yr) by (rewrite <- Hyr'; constructor).
                         destruct (coreDeliver_sound rho' _ vs cs (VSym next) yr HE1_sat Hgsym (groundsStack_agree_below rho rho' next vs cs Hag Hstlt H1)) as [mc' [Hgm' Himp]].
                         pose proof (coreDeliver_lt (S next) _ vs (VSym next) HE1_lt (le_n (S next)) (stackLt_mono next (S next) vs Hle1 Hstlt)) as Hdel_lt.
                         destruct (IHE _ (S next) _ mc' P k rho' HE1_lt Hdel_lt HE1_sat Hgm' (coreContSound_extend P next (S next) rho rho' k Hle1 Hag Hk) Hcont) as [vc [Hrc HP]].
                         exists vc. split; [exact (reaches_of_evalsTo tf tx yr cs vc Hev_as (Himp vc Hrc)) | exact HP].
                     +++ (* Unregistered asComb: transparent beta *)
                         assert (Hmlt' : machineLt next (VMRun (VConc fn0) x1 vs)) by (exact (conj I (conj Hx1_lt Hstlt))).
                         assert (Hgm' : GroundsMachine rho (VMRun (VConc fn0) x1 vs) (MRun fn0 tx cs)) by (constructor; [constructor | exact Hx1 | exact H1]).
                         destruct (IHE E next _ _ P k rho HElt Hmlt' Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                         exists vc. split; [| exact HP].
                         change (Reaches (appendStack cs (mStart fn0 tx)) vc) in Hrc.
                         apply reaches_append_iff in Hrc. destruct Hrc as [y [Hev Hdel]].
                         assert (Hev_as : EvalsTo tf tx y) by (rewrite Htf_as; apply asComb_evals_iff; exact Hev).
                         exact (reaches_of_evalsTo tf tx y cs vc Hev_as Hdel).
                 --- (* Not asComb: check recGuard *)
                     destruct (coreLookupRec E tf) as [[[orig A] B]|] eqn:Hrec.
                     +++ destruct (valStrictSubterm x1 (coreResolve E orig)) eqn:Hsub; [| discriminate].
                         apply andThen_yes_iff in Hyes. destruct Hyes as [HchkA Hcont].
                         destruct (coreLookupRec_sat rho E tf orig A B Hsat Hrec) as [[tOrig HtOrig] [Hrec_sem [HwfA [HwfB HcohB]]]].
                         destruct (coreLookupRec_lt next E tf orig A B HElt Hrec) as [Hol_lt [HAlt HBlt]].
                         pose proof (coreResolve_grounds rho E orig tOrig Hsat HtOrig) as Hres_orig.
                         pose proof (valStrictSubterm_sound rho x1 (coreResolve E orig) tx tOrig Hx1 Hres_orig Hsub) as Hstrict.
                         pose proof (IHC E next x1 tx A rho HElt Hx1_lt HAlt HwfA Hsat Hx1 HchkA) as HxA.
                         destruct (Hrec_sem tOrig HtOrig tx Hstrict HxA) as [yr [Hev_rec HyrB]].
                         set (rho' := fun i => if Nat.eqb i next then yr else rho i).
                         assert (Hag : forall i, i < next -> rho i = rho' i) by (intros i Hi; unfold rho'; rewrite (eqb_neq_false i next (lt_neq_n i next Hi)); reflexivity).
                         assert (Hle1 : next <= S next) by (apply le_S, le_n).
                         assert (Hyr' : rho' next = yr) by (unfold rho'; rewrite eqb_refl_n; reflexivity).
                         assert (Hx1' : Grounds rho' x1 tx) by (exact (grounds_agree_below rho rho' next x1 tx Hag Hx1_lt Hx1)).
                         assert (HyrB' : CoreSemInhab rho' (rho' next) (B x1)).
                         { rewrite Hyr'. apply (HcohB rho' x1 tx yr Hx1').
                           exact (proj1 (coreSemInhab_agree_below rho rho' next (B (VConc tx)) Hag (HBlt next (VConc tx) (le_n next) I) yr) HyrB). }
                         assert (HE1_lt : coreEvalLt (S next) (coreAssumeTy (B x1) next E)).
                         { apply coreAssumeTy_lt; [apply le_n | exact (HBlt (S next) x1 Hle1 (valLt_mono next (S next) x1 Hle1 Hx1_lt)) | exact (coreEvalLt_mono next (S next) E Hle1 HElt)]. }
                         assert (HE1_sat : CoreEnvSat rho' (coreAssumeTy (B x1) next E)).
                         { apply coreAssumeTy_sound; [exact (HwfB x1) | exact HyrB' | exact (coreEnvSat_agree_below rho rho' next E Hag HElt Hsat)]. }
                         assert (Hgsym : Grounds rho' (VSym next) yr) by (rewrite <- Hyr'; constructor).
                         destruct (coreDeliver_sound rho' _ vs cs (VSym next) yr HE1_sat Hgsym (groundsStack_agree_below rho rho' next vs cs Hag Hstlt H1)) as [mc' [Hgm' Himp]].
                         pose proof (coreDeliver_lt (S next) _ vs (VSym next) HE1_lt (le_n (S next)) (stackLt_mono next (S next) vs Hle1 Hstlt)) as Hdel_lt.
                         destruct (IHE _ (S next) _ mc' P k rho' HE1_lt Hdel_lt HE1_sat Hgm' (coreContSound_extend P next (S next) rho rho' k Hle1 Hag Hk) Hcont) as [vc [Hrc HP]].
                         exists vc. split; [exact (reaches_of_evalsTo tf tx yr cs vc Hev_rec (Himp vc Hrc)) | exact HP].
                     +++ exact (coreStepBase_sound teqComb predChk fl IHE E next (VConc tf) x1 tf tx vs cs P k rho HElt I Hx1_lt Hstlt Hsat (GConc rho tf) Hx1 H1 Hk Hyes).
              ** (* VStem cf1 *)
                 exact (coreStepBase_sound teqComb predChk fl IHE E next (VStem cf1) x1 tf tx vs cs P k rho HElt Hf1_lt Hx1_lt Hstlt Hsat Hf1 Hx1 H1 Hk Hyes).
              ** (* VFork fl1 fr1 *)
                 exact (coreStepBase_sound teqComb predChk fl IHE E next (VFork fl1 fr1) x1 tf tx vs cs P k rho HElt Hf1_lt Hx1_lt Hstlt Hsat Hf1 Hx1 H1 Hk Hyes).
              ** (* VSym g: app wall + fnAssm *)
                 inversion Hf1; subst tf.
                 destruct (coreHitsAppWall E g) eqn:Hwall; [discriminate |].
                 destruct (coreLookupFn E g) as [[A B]|] eqn:Hfn; [| discriminate].
                 apply andThen_yes_iff in Hyes. destruct Hyes as [HchkA Hcont].
                 destruct (coreLookupFn_sat rho E g A B Hsat Hfn) as [Hfn_sem [HwfA [HwfB HcohB]]].
                 destruct (coreLookupFn_lt next E g A B HElt Hfn) as [HAlt HBlt].
                 pose proof (IHC E next x1 tx A rho HElt Hx1_lt HAlt HwfA Hsat Hx1 HchkA) as HxA.
                 destruct (Hfn_sem tx HxA) as [yr [Hev_fn HyrB]].
                 set (rho' := fun i => if Nat.eqb i next then yr else rho i).
                 assert (Hag : forall i, i < next -> rho i = rho' i) by (intros i Hi; unfold rho'; rewrite (eqb_neq_false i next (lt_neq_n i next Hi)); reflexivity).
                 assert (Hle1 : next <= S next) by (apply le_S, le_n).
                 assert (Hyr' : rho' next = yr) by (unfold rho'; rewrite eqb_refl_n; reflexivity).
                 assert (Hx1' : Grounds rho' x1 tx) by (exact (grounds_agree_below rho rho' next x1 tx Hag Hx1_lt Hx1)).
                 assert (HyrB' : CoreSemInhab rho' (rho' next) (B x1)).
                 { rewrite Hyr'. apply (HcohB rho' x1 tx yr Hx1').
                   exact (proj1 (coreSemInhab_agree_below rho rho' next (B (VConc tx)) Hag (HBlt next (VConc tx) (le_n next) I) yr) HyrB). }
                 assert (HE1_lt : coreEvalLt (S next) (coreAssumeTy (B x1) next E)).
                 { apply coreAssumeTy_lt; [apply le_n | exact (HBlt (S next) x1 Hle1 (valLt_mono next (S next) x1 Hle1 Hx1_lt)) | exact (coreEvalLt_mono next (S next) E Hle1 HElt)]. }
                 assert (HE1_sat : CoreEnvSat rho' (coreAssumeTy (B x1) next E)).
                 { apply coreAssumeTy_sound; [exact (HwfB x1) | exact HyrB' | exact (coreEnvSat_agree_below rho rho' next E Hag HElt Hsat)]. }
                 assert (Hgsym : Grounds rho' (VSym next) yr) by (rewrite <- Hyr'; constructor).
                 destruct (coreDeliver_sound rho' _ vs cs (VSym next) yr HE1_sat Hgsym (groundsStack_agree_below rho rho' next vs cs Hag Hstlt H1)) as [mc' [Hgm' Himp]].
                 pose proof (coreDeliver_lt (S next) _ vs (VSym next) HE1_lt (le_n (S next)) (stackLt_mono next (S next) vs Hle1 Hstlt)) as Hdel_lt.
                 destruct (IHE _ (S next) _ mc' P k rho' HE1_lt Hdel_lt HE1_sat Hgm' (coreContSound_extend P next (S next) rho rho' k Hle1 Hag Hk) Hcont) as [vc [Hrc HP]].
                 exists vc. split; [exact (reaches_of_evalsTo (rho g) tx yr cs vc Hev_fn (Himp vc Hrc)) | exact HP].
              ** (* VCall fc fa: tree_eq stage 2 *)
                 destruct fc as [tc | | | |]; try discriminate.
                 destruct (treeEq tc teqComb) eqn:Htc; [| discriminate].
                 apply treeEq_iff in Htc. subst tc.
                 destruct (orb (coreHitsEqWall E fa) (coreHitsEqWall E x1)) eqn:Hwall; [discriminate |].
                 inversion Hf1; subst.
                 match goal with
                 | Hfc : Grounds rho (VConc teqComb) ?tf0, Hfa : Grounds rho fa ?ta, Hev1 : EvalsTo ?tf0 ?ta tf |- _ =>
                   inversion Hfc; subst tf0;
                   pose proof (mAdvance_det _ _ _ Hev1 (teq_stage1 teqComb teqPartial Hteq ta)) as Htf_eq;
                   subst tf;
                   pose proof (teq_stage2 teqComb teqPartial Hteq ta tx) as Hev2
                 end.
                 destruct (coreEqClosure (S fl) E fa x1) eqn:Hcl.
                 --- match goal with
                     | Hfa : Grounds rho fa ?ta, Hev2 : EvalsTo (teqPartial ?ta) tx _ |- _ =>
                       pose proof (coreEqClosure_sound (S fl) rho E fa x1 ta tx Hsat Hfa Hx1 Hcl) as Heq_ax;
                       subst tx; rewrite treeEq_refl in Hev2
                     end.
                     destruct (coreDeliver_sound rho E vs cs (VConc tTrue) tTrue Hsat (GConc rho tTrue) H1) as [mc' [Hgm' Himp]].
                     pose proof (coreDeliver_lt next E vs (VConc tTrue) HElt I Hstlt) as Hdel_lt.
                     destruct (IHE E next _ mc' P k rho HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                     exists vc. split; [exact (reaches_of_evalsTo _ _ tTrue cs vc Hev2 (Himp vc Hrc)) | exact HP].
                 --- destruct fa as [ca | | | |]; try discriminate.
                     destruct x1 as [cx | | | |]; try discriminate.
                     match goal with
                     | Hfa : Grounds rho (VConc ca) ?ta |- _ => inversion Hfa; subst
                     end.
                     inversion Hx1; subst.
                     match type of Hev2 with
                     | EvalsTo (teqPartial ?a0) ?b0 _ => destruct (treeEq a0 b0) eqn:Hcacx
                     end.
                     +++ destruct (coreDeliver_sound rho E vs cs (VConc tTrue) tTrue Hsat (GConc rho tTrue) H1) as [mc' [Hgm' Himp]].
                         pose proof (coreDeliver_lt next E vs (VConc tTrue) HElt I Hstlt) as Hdel_lt.
                         destruct (IHE E next _ mc' P k rho HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                         exists vc. split; [exact (reaches_of_evalsTo _ _ tTrue cs vc Hev2 (Himp vc Hrc)) | exact HP].
                     +++ destruct (coreDeliver_sound rho E vs cs (VConc tFalse) tFalse Hsat (GConc rho tFalse) H1) as [mc' [Hgm' Himp]].
                         pose proof (coreDeliver_lt next E vs (VConc tFalse) HElt I Hstlt) as Hdel_lt.
                         destruct (IHE E next _ mc' P k rho HElt Hdel_lt Hsat Hgm' Hk Hyes) as [vc [Hrc HP]].
                         exists vc. split; [exact (reaches_of_evalsTo _ _ tFalse cs vc Hev2 (Himp vc Hrc)) | exact HP].
    + (* Part 2: CoreCheckSound (S fl) *)
      intros E next v0 tv T rho HElt Hv0lt HTlt HTwf Hsat Hv0 Hyes.
      unfold coreCheckTy in Hyes; cbn [mkCoreEngines ceChk] in Hyes.
      destruct (coreHasAbsurd E) eqn:Ha; [exfalso; exact (coreHasAbsurd_false rho E Hsat Ha) |].
      pose proof (coreResolve_grounds rho E v0 tv Hsat Hv0) as Hv.
      pose proof (coreResolve_lt next E v0 HElt Hv0lt) as Hvlt.
      set (v := coreResolve E v0) in *. clearbody v.
      destruct T; cbn [CoreSemInhab coreTyLt CoreTyWf] in *.
      * exact I.
      * discriminate.
      * exact I.
      * destruct (predChk E v P) eqn:Hp; [exact (Hpred rho E v tv P Hsat Hv Hp) | discriminate].
      * apply andThen_yes_iff in Hyes. destruct Hyes as [HA HP].
        split; [exact (IHC E next v tv T rho HElt Hvlt HTlt HTwf Hsat Hv HA) |].
        destruct (predChk E v P) eqn:Hp; [exact (Hpred rho E v tv P Hsat Hv Hp) | discriminate].
      * apply andThen_yes_iff in Hyes. destruct Hyes as [HA Heq].
        destruct HTlt as [HAlt Htgtlt].
        split; [exact (IHC E next v tv T rho HElt Hvlt HAlt HTwf Hsat Hv HA) |].
        destruct (coreEqClosure (S fl) E v (coreResolve E v1)) eqn:Hcl; [| discriminate].
        exact (coreResolve_grounds_rev rho E v1 tv Hsat (coreEqClosure_grounds_right (S fl) rho E v (coreResolve E v1) tv Hsat Hv Hcl)).
      * destruct (vIsLeaf v) eqn:Hleaf; [| discriminate].
        cbn [andb] in Hyes. destruct (coreEqClosure (S fl) E (coreResolve E v1) (coreResolve E v2)) eqn:Hcl; [| discriminate].
        assert (Htv : tv = TLeaf).
        { destruct Hv; simpl in Hleaf; try discriminate. destruct x; [reflexivity | discriminate | discriminate]. }
        destruct (valNoCall_grounds rho v1 HTwf) as [ta Hga].
        pose proof (coreResolve_grounds rho E v1 ta Hsat Hga) as Hga_res.
        pose proof (coreEqClosure_grounds_right (S fl) rho E (coreResolve E v1) (coreResolve E v2) ta Hsat Hga_res Hcl) as Hgb_res.
        split; [exact Htv | exists ta; split; [exact Hga | exact (coreResolve_grounds_rev rho E v2 ta Hsat Hgb_res)]].
      * destruct (isSym v) eqn:Hsymv; [discriminate |].
        destruct (vIsFork v) eqn:Hfk; [| discriminate].
        apply andThen_yes_iff in Hyes. destruct Hyes as [HA HB].
        destruct HTlt as [HAlt HBlt]. destruct HTwf as [HwfA [HwfB HcohB]].
        destruct (grounds_non_sym_cases rho v tv Hv Hsymv)
          as [[Hvl Htv] | [[_ [Hvs [ct [Htv _]]]] | [_ [_ [_ [at_ [bt [Htv [Hag Hbg]]]]]]]]]; subst tv.
        -- destruct v as [t | | | |]; simpl in Hvl, Hfk; try discriminate. destruct t; discriminate.
        -- destruct v as [t | | | |]; simpl in Hvs, Hfk; try discriminate. destruct t; discriminate.
        -- pose proof (IHC E next (vFst v) at_ T rho HElt (valLt_vFst next v Hvlt) HAlt HwfA Hsat Hag HA) as HAsem.
           pose proof (IHC E next (vSnd v) bt (c (vFst v)) rho HElt (valLt_vSnd next v Hvlt) (HBlt next (vFst v) (le_n next) (valLt_vFst next v Hvlt)) (HwfB (vFst v)) Hsat Hbg HB) as HBsem.
           exists at_, bt. repeat split; [exact HAsem | exact (proj1 (HcohB rho (vFst v) at_ bt Hag) HBsem)].
      * destruct HTlt as [HAlt HBlt]. destruct HTwf as [HwfA [HwfB HcohB]].
        intros x HxA.
        set (rho' := fun i => if Nat.eqb i next then x else rho i).
        assert (Hag : forall i, i < next -> rho i = rho' i) by (intros i Hi; unfold rho'; rewrite (eqb_neq_false i next (lt_neq_n i next Hi)); reflexivity).
        assert (Hle1 : next <= S next) by (apply le_S, le_n).
        assert (Hx0 : rho' next = x) by (unfold rho'; rewrite eqb_refl_n; reflexivity).
        assert (HE1_lt : coreEvalLt (S next) (coreAssumeTy T next E)).
        { apply coreAssumeTy_lt; [apply le_n | exact (coreTyLt_mono next (S next) T Hle1 HAlt) | exact (coreEvalLt_mono next (S next) E Hle1 HElt)]. }
        assert (HxA' : CoreSemInhab rho' (rho' next) T).
        { rewrite Hx0. exact (proj1 (coreSemInhab_agree_below rho rho' next T Hag HAlt x) HxA). }
        assert (HE1_sat : CoreEnvSat rho' (coreAssumeTy T next E)).
        { apply coreAssumeTy_sound; [exact HwfA | exact HxA' | exact (coreEnvSat_agree_below rho rho' next E Hag HElt Hsat)]. }
        assert (Hmlt' : machineLt (S next) (VMRun v (VSym next) nil)).
        { repeat split; [exact (valLt_mono next (S next) v Hle1 Hvlt) | apply le_n | intros fr Hfr; destruct Hfr]. }
        assert (Hgm' : GroundsMachine rho' (VMRun v (VSym next) nil) (mStart tv x)).
        { constructor; [exact (grounds_agree_below rho rho' next v tv Hag Hvlt Hv) | rewrite <- Hx0; constructor | constructor]. }
        assert (Hk_sound : CoreContSound (fun y => CoreSemInhab rho y (c (VConc x))) (S next) rho'
            (fun E' next' res => ceChk (mkCoreEngines teqComb predChk fl) E' next' res (c (VSym next)))).
        { intros E' next' res rho2 y Hlen Hag2 HE'lt Hreslt HE'sat Hresg HchkB.
          assert (Hlt_u : next < next') by exact (le_trans_n (S next) (S next) next' (le_n (S next)) Hlen).
          pose proof (IHC E' next' res y (c (VSym next)) rho2 HE'lt Hreslt (HBlt next' (VSym next) (le_trans_n next (S next) next' Hle1 Hlen) Hlt_u) (HwfB (VSym next)) HE'sat Hresg HchkB) as HBy1.
          assert (Hrho2x : rho2 next = x) by (rewrite <- (Hag2 next (le_n (S next))); exact Hx0).
          assert (HBy2 : CoreSemInhab rho2 y (c (VConc x))).
          { apply (HcohB rho2 (VSym next) x y); [rewrite <- Hrho2x; constructor | exact HBy1]. }
          assert (Hag_tot : forall i, i < next -> rho i = rho2 i).
          { intros i Hi. rewrite (Hag i Hi). apply Hag2. apply le_S. exact Hi. }
          exact (proj2 (coreSemInhab_agree_below rho rho2 next (c (VConc x)) Hag_tot (HBlt next (VConc x) (le_n next) I) y) HBy2). }
        exact (IHE _ (S next) _ _ _ _ rho' HE1_lt Hmlt' HE1_sat Hgm' Hk_sound Hyes).
      * discriminate.
Qed.

(* Global Soundness for every core type former *)
Theorem core_global_soundness : forall teqComb teqPartial predChk,
  TeqSpec teqComb teqPartial ->
  PredOracleSound predChk ->
  forall fuel v T rho,
    coreTyLt 0 T -> CoreTyWf T ->
    coreCheckTy teqComb predChk nil fuel 0 (VConc v) T = RYes ->
    CoreSemInhab rho v T /\ ~ CoreRefuted rho v T.
Proof.
  intros teqComb teqPartial predChk Hteq Hpred fuel v T rho HTlt HTwf Hchk.
  assert (Hsem : CoreSemInhab rho v T).
  - exact (proj2 (core_sound_eval_and_check teqComb teqPartial predChk Hteq Hpred fuel)
      nil 0 (VConc v) v T rho (fun _ h => match h with end) I HTlt HTwf (fun _ h => match h with end) (GConc rho v) Hchk).
  - split; [exact Hsem | intro Hr; exact (Hr Hsem)].
Qed.

(* End-to-End Total Recursive Pi Soundness WITH recGuard ARMED INSIDE coreRunEv *)
Theorem core_global_soundness_rec_pi : forall teqComb teqPartial predChk,
  TeqSpec teqComb teqPartial ->
  PredOracleSound predChk ->
  forall fuel f A B rho0,
    coreTyLt 0 (CTPi A B) -> CoreTyWf (CTPi A B) ->
    coreRunEv teqComb predChk
      (CLRecGuard f (VSym 0) A B :: coreAssumeTy A 0 nil)
      fuel 1 (VMRun (VConc f) (VSym 0) nil)
      (fun E' next' res => coreCheckTy teqComb predChk E' fuel next' res (B (VSym 0))) = RYes ->
    CoreSemInhab rho0 f (CTPi A B) /\ ~ CoreRefuted rho0 f (CTPi A B).
Proof.
  intros teqComb teqPartial predChk Hteq Hpred fuel f A B rho0 [HAlt HBlt] [HwfA [HwfB HcohB]] Hchk.
  assert (Hsem : CoreSemInhab rho0 f (CTPi A B)).
  - intro x.
    induction (strictSubterm_wf x) as [x _ IHx].
    intro HxA.
    set (rho := fun (_ : nat) => x).
    assert (Hag0 : forall i, i < 0 -> rho0 i = rho i) by (intros i Hi; exfalso; exact (not_lt_0 i Hi)).
    assert (HElt : coreEvalLt 1 (CLRecGuard f (VSym 0) A B :: coreAssumeTy A 0 nil)).
    { intros l [Hl | Hm].
      - subst l. repeat split; [apply le_n | exact (coreTyLt_mono 0 1 A (le_0_n 1) HAlt) | intros m v _ Hv; exact (HBlt m v (le_0_n m) Hv)].
      - exact (coreAssumeTy_lt 1 A 0 nil (le_n 1) (coreTyLt_mono 0 1 A (le_0_n 1) HAlt) (fun _ h => match h with end) l Hm). }
    assert (HxA_rho : CoreSemInhab rho (rho 0) A) by (exact (proj1 (coreSemInhab_agree_below rho0 rho 0 A Hag0 HAlt x) HxA)).
    assert (Hrec_sat : CoreLayerSat rho (CLRecGuard f (VSym 0) A B)).
    { split; [exists x; constructor |].
      split; [| exact (conj HwfA (conj HwfB HcohB))].
      intros tO HtO x' Hsub Hx'A. inversion HtO; subst tO.
      pose proof (proj2 (coreSemInhab_agree_below rho0 rho 0 A Hag0 HAlt x') Hx'A) as Hx'0.
      destruct (IHx x' Hsub Hx'0) as [y [Hev HyB0]].
      exists y. split; [exact Hev | exact (proj1 (coreSemInhab_agree_below rho0 rho 0 (B (VConc x')) Hag0 (HBlt 0 (VConc x') (le_n 0) I) y) HyB0)]. }
    assert (HEsat : CoreEnvSat rho (CLRecGuard f (VSym 0) A B :: coreAssumeTy A 0 nil)).
    { apply coreEnvSat_cons; [exact Hrec_sat | exact (coreAssumeTy_sound rho A 0 nil HwfA HxA_rho (fun _ h => match h with end))]. }
    assert (Hmlt : machineLt 1 (VMRun (VConc f) (VSym 0) nil)) by (split; [exact I | split; [apply le_n | intros fr Hfr; destruct Hfr]]).
    assert (Hgm : GroundsMachine rho (VMRun (VConc f) (VSym 0) nil) (mStart f x)) by (constructor; [constructor | constructor | constructor]).
    assert (Hk_sound : CoreContSound (fun y => CoreSemInhab rho0 y (B (VConc x))) 1 rho
        (fun E' next' res => coreCheckTy teqComb predChk E' fuel next' res (B (VSym 0)))).
    { intros E' next' res rho' y Hnx' Hag' HE'lt Hreslt HE'sat Hresg HchkB.
      pose proof (proj2 (core_sound_eval_and_check teqComb teqPartial predChk Hteq Hpred fuel)
        E' next' res y (B (VSym 0)) rho' HE'lt Hreslt (HBlt next' (VSym 0) (le_0_n next') Hnx') (HwfB (VSym 0)) HE'sat Hresg HchkB) as HBy1.
      assert (Hrho'0 : rho' 0 = x) by (symmetry; exact (Hag' 0 (le_n 1))).
      assert (HBy2 : CoreSemInhab rho' y (B (VConc x))).
      { apply (HcohB rho' (VSym 0) x y); [rewrite <- Hrho'0; constructor | exact HBy1]. }
      exact (proj2 (coreSemInhab_agree_below rho0 rho' 0 (B (VConc x)) (fun i hi => match not_lt_0 i hi with end) (HBlt 0 (VConc x) (le_n 0) I) y) HBy2). }
    exact (proj1 (core_sound_eval_and_check teqComb teqPartial predChk Hteq Hpred fuel)
      _ 1 _ _ _ _ rho HElt Hmlt HEsat Hgm Hk_sound Hchk).
  - split; [exact Hsem | intro Hr; exact (Hr Hsem)].
Qed.

(* End-to-End asComb Cut Soundness INSIDE coreRunEv *)
Theorem core_global_soundness_as_cut : forall teqComb teqPartial predChk,
  TeqSpec teqComb teqPartial ->
  PredOracleSound predChk ->
  forall fuel T_raw fn g A C B D rho,
    coreTyLt 0 (CTPi A B) -> CoreTyWf (CTPi A B) ->
    coreTyLt 0 (CTPi C D) -> CoreTyWf (CTPi C D) ->
    coreCheckTy teqComb predChk nil fuel 0 (VConc fn) (CTPi A B) = RYes ->
    coreCheckTy teqComb predChk (CLCutAs fn A B :: nil) fuel 0 (VConc g) (CTPi C D) = RYes ->
    CoreSemInhab rho (asComb T_raw fn) (CTPi A B) /\ CoreSemInhab rho g (CTPi C D).
Proof.
  intros teqComb teqPartial predChk Hteq Hpred fuel T_raw fn g A C B D rho Hfnlt Hfnwf Hglt Hgwf Hchk_fn Hchk_g.
  destruct (core_global_soundness teqComb teqPartial predChk Hteq Hpred fuel fn (CTPi A B) rho Hfnlt Hfnwf Hchk_fn) as [Hfn_sem _].
  assert (Has_sem : CoreSemInhab rho (asComb T_raw fn) (CTPi A B)).
  { intros x HxA. destruct (Hfn_sem x HxA) as [y [Hev HyB]].
    exists y. split; [apply asComb_evals_iff; exact Hev | exact HyB]. }
  assert (HElt : coreEvalLt 0 (CLCutAs fn A B :: nil)) by (intros l [Hl | Hm]; [subst l; exact Hfnlt | destruct Hm]).
  destruct Hfnwf as [HwfA [HwfB HcohB]].
  assert (HEsat : CoreEnvSat rho (CLCutAs fn A B :: nil)) by (apply coreEnvSat_cons; [exact (conj Hfn_sem (conj HwfA (conj HwfB HcohB))) | intros l H; destruct H]).
  pose proof (proj2 (core_sound_eval_and_check teqComb teqPartial predChk Hteq Hpred fuel)
    (CLCutAs fn A B :: nil) 0 (VConc g) g (CTPi C D) rho HElt I Hglt Hgwf HEsat (GConc rho g) Hchk_g) as Hg_sem.
  split; assumption.
Qed.

(* ================================================================ *)
(* 12. Instrumented Concrete Semantics: Step-Bounds, Usage, Effects, Sensitivity *)
(* ================================================================ *)

(* 12a. Operational Step-Cap Soundness (`ev_set_cap` / `bounded_pi`) *)
Definition ReachesIn (b : nat) (m : Machine) (v : Tree) : Prop :=
  exists n, n <= b /\ mAdvance n m = MDone v.

Lemma le_exists_add : forall n b, n <= b -> exists d, n + d = b.
Proof.
  intros n b H. induction H.
  - exists 0. apply add_0_r.
  - destruct IHle as [d Hd]. exists (S d). rewrite add_succ_r, Hd. reflexivity.
Qed.

Lemma reachesIn_done : forall b v, ReachesIn b (MDone v) v.
Proof. intros b v. exists 0. split; [apply le_0_n | reflexivity]. Qed.

Lemma reachesIn_mono : forall b1 b2 m v, b1 <= b2 -> ReachesIn b1 m v -> ReachesIn b2 m v.
Proof. intros b1 b2 m v Hle [n [Hn Hm]]. exists n. split; [exact (le_trans_n n b1 b2 Hn Hle) | exact Hm]. Qed.

Lemma reachesIn_to_advance : forall b m v, ReachesIn b m v -> mAdvance b m = MDone v.
Proof.
  intros b m v [n [Hn Hm]].
  destruct (le_exists_add n b Hn) as [d Hd].
  rewrite <- Hd, mAdvance_add, Hm, mAdvance_done. reflexivity.
Qed.

Lemma reachesIn_of_step : forall b m v, ReachesIn b (mStep m) v -> ReachesIn (S b) m v.
Proof. intros b m v [n [Hn Hm]]. exists (S n). split; [apply le_n_S; exact Hn | exact Hm]. Qed.

Lemma reachesIn_of_settle : forall b m v, ReachesIn b (mSettle m) v -> ReachesIn (S b) m v.
Proof.
  intros b m v [n [Hn Hm]].
  destruct n as [|n'].
  - simpl in Hm. destruct m.
    + simpl in Hm. inversion Hm; subst. exists 0. split; [apply le_0_n | reflexivity].
    + exists 1. split; [apply le_n_S, le_0_n | simpl; unfold mStep; rewrite Hm; reflexivity].
  - simpl in Hm. unfold mStep in Hm. rewrite mSettle_idem in Hm.
    exists (S n'). split; [apply le_S; exact Hn | exact Hm].
Qed.

Fixpoint cappedRun (cap : nat) (m : Machine) (k : Tree -> Res) : Res :=
  match m with
  | MDone v => k v
  | MRun f x st =>
    match cap with
    | 0 => RFail
    | S c =>
      match mSettle (MRun f x st) with
      | MDone v => k v
      | MRun f' x' s' => cappedRun c (mRule f' x' s') k
      end
    end
  end.

Theorem cappedRun_sound : forall cap m P k,
  (forall vc, k vc = RYes -> P vc) ->
  cappedRun cap m k = RYes ->
  exists vc, ReachesIn cap m vc /\ mAdvance cap m = MDone vc /\ P vc.
Proof.
  induction cap as [|c IH]; intros m P k Hk Hyes.
  - destruct m; [exists t; split; [apply reachesIn_done | split; [reflexivity | exact (Hk t Hyes)]] | discriminate].
  - destruct m as [v | f x st].
    + exists v. split; [apply reachesIn_done | split; [apply mAdvance_done | exact (Hk v Hyes)]].
    + cbn [cappedRun] in Hyes. destruct (mSettle (MRun f x st)) as [v | f' x' s'] eqn:Hs.
      * assert (Hr : ReachesIn (S c) (MRun f x st) v).
        { exists 1. split; [apply le_n_S, le_0_n | simpl; unfold mStep; rewrite Hs; reflexivity]. }
        exists v. split; [exact Hr | split; [exact (reachesIn_to_advance _ _ _ Hr) | exact (Hk v Hyes)]].
      * destruct (IH (mRule f' x' s') P k Hk Hyes) as [vc [Hrc [_ HP]]].
        assert (Hr : ReachesIn (S c) (MRun f x st) vc).
        { apply reachesIn_of_step. unfold mStep. rewrite Hs. exact Hrc. }
        exists vc. split; [exact Hr | split; [exact (reachesIn_to_advance _ _ _ Hr) | exact HP]].
Qed.

(* 12b. Instrumented Usage Machine *)
Inductive UsageOp : Type :=
  | UOElim : UsageOp
  | UOPure : UsageOp.

Record UsageTrace : Type := mkUsageTrace {
  utSteps : nat;
  utElims : nat
}.

Fixpoint runUsageTrace (ops : list UsageOp) : UsageTrace :=
  match ops with
  | nil => mkUsageTrace 0 0
  | UOElim :: rest => let t := runUsageTrace rest in mkUsageTrace (S (utSteps t)) (S (utElims t))
  | UOPure :: rest => let t := runUsageTrace rest in mkUsageTrace (S (utSteps t)) (utElims t)
  end.

Fixpoint checkUsageOps (maxU used : nat) (ops : list UsageOp) : option nat :=
  match ops with
  | nil => Some used
  | UOPure :: rest => checkUsageOps maxU used rest
  | UOElim :: rest => if Nat.leb (S used) maxU then checkUsageOps maxU (S used) rest else None
  end.

Lemma checkUsageOps_sound : forall maxU ops used fin,
  used <= maxU ->
  checkUsageOps maxU used ops = Some fin ->
  fin = used + utElims (runUsageTrace ops) /\ fin <= maxU.
Proof.
  intros maxU ops. induction ops as [|op rest IH]; intros used fin Hle H.
  - simpl in *. inversion H; subst. rewrite add_0_r. split; [reflexivity | exact Hle].
  - destruct op; cbn [checkUsageOps runUsageTrace utElims] in *.
    + destruct (Nat.leb (S used) maxU) eqn:Hlb; [| discriminate].
      apply leb_le_n in Hlb.
      destruct (IH (S used) fin Hlb H) as [Hfin Hmx].
      split; [rewrite Hfin, add_succ_r; reflexivity | exact Hmx].
    + exact (IH used fin Hle H).
Qed.

Theorem usage_machine_sound : forall minU maxU ops fin,
  checkUsageOps maxU 0 ops = Some fin ->
  minU <= fin ->
  minU <= utElims (runUsageTrace ops) /\ utElims (runUsageTrace ops) <= maxU.
Proof.
  intros minU maxU ops fin Hchk Hmin.
  destruct (checkUsageOps_sound maxU ops 0 fin (le_0_n maxU) Hchk) as [Hfin Hmx].
  simpl in Hfin. subst fin. split; assumption.
Qed.

(* 12c. Instrumented Effect Machine *)
Fixpoint runEffMachine {S A : Type} (step : S -> A -> EffOutcome S) (s : S) (calls : list A) : option S :=
  match calls with
  | nil => Some s
  | a :: rest =>
      match step s a with
      | EffOk s1 => runEffMachine step s1 rest
      | EffErr   => None
      end
  end.

Theorem effMachine_sound : forall {S A : Type} (step : S -> A -> EffOutcome S) (post : S -> bool)
    (init : S) (calls : list A),
  checkEffTrace step post init calls = true ->
  exists fin, runEffMachine step init calls = Some fin /\ EffTrace step init calls fin /\ post fin = true.
Proof.
  intros S A step post init calls. generalize dependent init.
  induction calls as [|a rest IH]; intros init H; simpl in *.
  - exists init. split; [reflexivity | split; [constructor | exact H]].
  - destruct (step init a) as [s1 |] eqn:Hs; [| discriminate].
    destruct (IH s1 H) as [fin [Hrun [Htr Hpost]]].
    exists fin. split; [exact Hrun | split; [econstructor; eassumption | exact Hpost]].
Qed.

(* 12d. Relational Sensitivity Soundness over Concrete EvalsTo Pairs *)
Fixpoint natToTree (n : nat) : Tree :=
  match n with
  | 0   => TLeaf
  | S k => TFork TLeaf (natToTree k)
  end.

Lemma natToTree_inj : forall a b, natToTree a = natToTree b -> a = b.
Proof.
  induction a; destruct b; simpl; intro H; try reflexivity; try discriminate.
  inversion H. f_equal. apply IHa. exact H1.
Qed.

Definition TreeLipschitz (r : nat) (f : Tree) : Prop :=
  forall x y vx vy,
    EvalsTo f (natToTree x) (natToTree vx) ->
    EvalsTo f (natToTree y) (natToTree vy) ->
    natDist vx vy <= r * natDist x y.

Theorem treeLipschitz_comp : forall r1 r2 f g fg,
  TreeLipschitz r1 f -> TreeLipschitz r2 g ->
  (forall x, exists gx y, EvalsTo g (natToTree x) (natToTree gx) /\
                          EvalsTo f (natToTree gx) (natToTree y) /\
                          EvalsTo fg (natToTree x) (natToTree y)) ->
  TreeLipschitz (r1 * r2) fg.
Proof.
  intros r1 r2 f g fg Hf Hg Hcomp x y vx vy Hvx Hvy.
  destruct (Hcomp x) as [gx [vx' [Hgx [Hfx Hfgx]]]].
  destruct (Hcomp y) as [gy [vy' [Hgy [Hfy Hfgy]]]].
  pose proof (natToTree_inj vx vx' (mAdvance_det _ _ _ Hvx Hfgx)) as Hvx_eq. subst vx'.
  pose proof (natToTree_inj vy vy' (mAdvance_det _ _ _ Hvy Hfgy)) as Hvy_eq. subst vy'.
  pose proof (Hf gx gy vx vy Hfx Hfy) as H1.
  pose proof (mul_le_mono_l_n r1 _ _ (Hg x y gx gy Hgx Hgy)) as H2.
  rewrite <- mul_assoc_n in H2.
  exact (le_trans_n _ _ _ H1 H2).
Qed.

(* ================================================================ *)
(* 13. Indexed Cumulative Universes (`UTy`) & World Soundness       *)
(* ================================================================ *)

Inductive WorldTag : Type :=
  | WTTotal  : WorldTag
  | WTPure   : WorldTag
  | WTLinear : WorldTag
  | WTFin    : WorldTag
  | WTSet    : WorldTag.

Inductive UTy : nat -> Type :=
  | UTAny       : UTy 0
  | UTEmpty     : UTy 0
  | UTFin       : list Tree -> UTy 0
  | UTTree      : UTy 0
  | UTHigher    : UTy 0
  | UTPi        : forall {i}, UTy i -> UTy i -> UTy i
  | UTPartialPi : forall {i}, UTy i -> UTy i -> UTy i
  | UTEffectPi  : forall {i}, UTy i -> UTy i -> UTy i
  | UTUsagePi   : forall {i}, nat -> nat -> UTy i -> UTy i -> UTy i
  | UTSigma     : forall {i}, UTy i -> UTy i -> UTy i
  | UTLift      : forall {i j}, i <= j -> UTy i -> UTy j
  | UTUniv      : forall k, UTy (S k).

Fixpoint ElUTy {i : nat} (U : UTy i) : Tree -> Prop :=
  match U with
  | UTAny              => fun _ => True
  | UTEmpty            => fun _ => False
  | UTFin ms           => fun t => InList t ms
  | UTTree             => fun _ => True
  | UTHigher           => fun _ => True
  | UTPi A B           => fun f => forall x, ElUTy A x -> exists y, EvalsTo f x y /\ ElUTy B y
  | UTPartialPi A B    => fun f => forall x y, ElUTy A x -> EvalsTo f x y -> ElUTy B y
  | UTEffectPi A B     => fun f => forall x, ElUTy A x -> exists y, EvalsTo f x y /\ ElUTy B y
  | UTUsagePi _ _ A B  => fun f => forall x, ElUTy A x -> exists y, EvalsTo f x y /\ ElUTy B y
  | UTSigma A B        => fun p => exists a b, p = TFork a b /\ ElUTy A a /\ ElUTy B b
  | UTLift _ U0        => ElUTy U0
  | UTUniv _           => fun _ => True
  end.

Fixpoint IsTotalUTy {i : nat} (U : UTy i) : Prop :=
  match U with
  | UTPartialPi _ _   => False
  | UTPi A B          => IsTotalUTy A /\ IsTotalUTy B
  | UTEffectPi A B    => IsTotalUTy A /\ IsTotalUTy B
  | UTUsagePi _ _ A B => IsTotalUTy A /\ IsTotalUTy B
  | UTSigma A B       => IsTotalUTy A /\ IsTotalUTy B
  | UTLift _ U0       => IsTotalUTy U0
  | _                 => True
  end.

Fixpoint IsPureUTy {i : nat} (U : UTy i) : Prop :=
  match U with
  | UTEffectPi _ _    => False
  | UTPi A B          => IsPureUTy A /\ IsPureUTy B
  | UTPartialPi A B   => IsPureUTy A /\ IsPureUTy B
  | UTUsagePi _ _ A B => IsPureUTy A /\ IsPureUTy B
  | UTSigma A B       => IsPureUTy A /\ IsPureUTy B
  | UTLift _ U0       => IsPureUTy U0
  | _                 => True
  end.

Fixpoint IsLinearUTy {i : nat} (U : UTy i) : Prop :=
  match U with
  | UTPi _ _            => False
  | UTPartialPi _ _     => False
  | UTEffectPi _ _      => False
  | UTUsagePi mn mx A B => mn <= mx /\ IsLinearUTy A /\ IsLinearUTy B
  | UTSigma A B         => IsLinearUTy A /\ IsLinearUTy B
  | UTLift _ U0         => IsLinearUTy U0
  | _                   => True
  end.

(* 0-truncated set predicate (`SetType` / `is_set_type_v`): forbids `"Higher"` formers & universes *)
Fixpoint IsSetUTy {i : nat} (U : UTy i) : Prop :=
  match U with
  | UTHigher          => False
  | UTUniv _          => False
  | UTPi _ B          => IsSetUTy B
  | UTPartialPi _ B   => IsSetUTy B
  | UTEffectPi _ B    => IsSetUTy B
  | UTUsagePi _ _ _ B => IsSetUTy B
  | UTSigma A B       => IsSetUTy A /\ IsSetUTy B
  | UTLift _ U0       => IsSetUTy U0
  | _                 => True
  end.

Fixpoint worldCheck (w : WorldTag) {i : nat} (U : UTy i) : bool :=
  match w with
  | WTTotal =>
    match U with
    | UTPartialPi _ _   => false
    | UTPi A B          => andb (worldCheck WTTotal A) (worldCheck WTTotal B)
    | UTEffectPi A B    => andb (worldCheck WTTotal A) (worldCheck WTTotal B)
    | UTUsagePi _ _ A B => andb (worldCheck WTTotal A) (worldCheck WTTotal B)
    | UTSigma A B       => andb (worldCheck WTTotal A) (worldCheck WTTotal B)
    | UTLift _ U0       => worldCheck WTTotal U0
    | _                 => true
    end
  | WTPure =>
    match U with
    | UTEffectPi _ _    => false
    | UTPi A B          => andb (worldCheck WTPure A) (worldCheck WTPure B)
    | UTPartialPi A B   => andb (worldCheck WTPure A) (worldCheck WTPure B)
    | UTUsagePi _ _ A B => andb (worldCheck WTPure A) (worldCheck WTPure B)
    | UTSigma A B       => andb (worldCheck WTPure A) (worldCheck WTPure B)
    | UTLift _ U0       => worldCheck WTPure U0
    | _                 => true
    end
  | WTLinear =>
    match U with
    | UTPi _ _            => false
    | UTPartialPi _ _     => false
    | UTEffectPi _ _      => false
    | UTUsagePi mn mx A B => andb (Nat.leb mn mx) (andb (worldCheck WTLinear A) (worldCheck WTLinear B))
    | UTSigma A B         => andb (worldCheck WTLinear A) (worldCheck WTLinear B)
    | UTLift _ U0         => worldCheck WTLinear U0
    | _                   => true
    end
  | WTFin =>
    match U with
    | UTEmpty     => true
    | UTFin _     => true
    | UTSigma A B => andb (worldCheck WTFin A) (worldCheck WTFin B)
    | UTLift _ U0 => worldCheck WTFin U0
    | _           => false
    end
  | WTSet =>
    match U with
    | UTHigher          => false
    | UTUniv _          => false
    | UTPi _ B          => worldCheck WTSet B
    | UTPartialPi _ B   => worldCheck WTSet B
    | UTEffectPi _ B    => worldCheck WTSet B
    | UTUsagePi _ _ _ B => worldCheck WTSet B
    | UTSigma A B       => andb (worldCheck WTSet A) (worldCheck WTSet B)
    | UTLift _ U0       => worldCheck WTSet U0
    | _                 => true
    end
  end.

Theorem worldCheck_set_sound : forall {i} (U : UTy i), worldCheck WTSet U = true -> IsSetUTy U.
Proof.
  intros i U. induction U; simpl; intro H; try exact I; try discriminate; try (exact (IHU H));
    try (exact (IHU2 H)).
  apply andb_true_iff_n in H. destruct H. split; [apply IHU1 | apply IHU2]; assumption.
Qed.

Theorem set_pi_from_higher_ok :
  worldCheck WTSet (UTPi UTHigher (UTFin (tTrue :: tFalse :: nil))) = true /\
  worldCheck WTSet UTHigher = false /\
  worldCheck WTSet (UTSigma (UTFin (tTrue :: nil)) UTHigher) = false.
Proof. repeat split; reflexivity. Qed.

Theorem worldCheck_total_sound : forall {i} (U : UTy i), worldCheck WTTotal U = true -> IsTotalUTy U.
Proof.
  intros i U. induction U; simpl; intro H; try exact I; try discriminate; try (exact (IHU H));
    (apply andb_true_iff_n in H; destruct H; split; [apply IHU1 | apply IHU2]; assumption).
Qed.

Theorem worldCheck_pure_sound : forall {i} (U : UTy i), worldCheck WTPure U = true -> IsPureUTy U.
Proof.
  intros i U. induction U; simpl; intro H; try exact I; try discriminate; try (exact (IHU H));
    (apply andb_true_iff_n in H; destruct H; split; [apply IHU1 | apply IHU2]; assumption).
Qed.

Theorem worldCheck_linear_sound : forall {i} (U : UTy i), worldCheck WTLinear U = true -> IsLinearUTy U.
Proof.
  intros i U. induction U; simpl; intro H; try exact I; try discriminate; try (exact (IHU H)).
  - apply andb_true_iff_n in H. destruct H as [Hmn Hrest].
    apply andb_true_iff_n in Hrest. destruct Hrest as [HA HB].
    repeat split; [apply leb_le_n; exact Hmn | apply IHU1; exact HA | apply IHU2; exact HB].
  - apply andb_true_iff_n in H. destruct H as [HA HB].
    split; [apply IHU1; exact HA | apply IHU2; exact HB].
Qed.

Fixpoint mapTree (f : Tree -> Tree) (xs : list Tree) : list Tree :=
  match xs with nil => nil | x :: r => f x :: mapTree f r end.

Lemma InList_mapTree : forall f xs y,
  InList y (mapTree f xs) <-> exists x, y = f x /\ InList x xs.
Proof.
  intros f xs y. induction xs as [|a rest IH]; simpl; split; intro H.
  - destruct H.
  - destruct H as [x [_ Hx]]. destruct Hx.
  - destruct H as [Heq | Hmem].
    + exists a. split; [symmetry; exact Heq | left; reflexivity].
    + destruct (proj1 IH Hmem) as [x [Hx Hxm]]. exists x. split; [exact Hx | right; exact Hxm].
  - destruct H as [x [Hx [Heq | Hxm]]].
    + subst x. left. symmetry. exact Hx.
    + right. apply (proj2 IH). exists x. split; assumption.
Qed.

Lemma InList_app_iff : forall {A : Type} (x : A) xs ys,
  InList x (xs ++ ys) <-> InList x xs \/ InList x ys.
Proof.
  intros A x xs ys. induction xs as [|a rest IH]; simpl; split; intro H.
  - right. exact H.
  - destruct H as [H | H]; [destruct H | exact H].
  - destruct H as [Heq | Hmem]; [left; left; exact Heq |].
    destruct (proj1 IH Hmem) as [Hl | Hr]; [left; right; exact Hl | right; exact Hr].
  - destruct H as [[Heq | Hl] | Hr]; [left; exact Heq | right; apply (proj2 IH); left; exact Hl | right; apply (proj2 IH); right; exact Hr].
Qed.

Fixpoint listProduct (xs ys : list Tree) : list Tree :=
  match xs with
  | nil => nil
  | a :: rest => mapTree (fun b => TFork a b) ys ++ listProduct rest ys
  end.

Lemma InList_listProduct : forall xs ys p,
  InList p (listProduct xs ys) <-> exists a b, p = TFork a b /\ InList a xs /\ InList b ys.
Proof.
  intros xs ys p. induction xs as [|a0 rest IH]; simpl; split; intro H.
  - destruct H.
  - destruct H as [a [b [_ [Ha _]]]]. destruct Ha.
  - apply InList_app_iff in H. destruct H as [Hm | Hr].
    + apply InList_mapTree in Hm. destruct Hm as [b [Hp Hb]].
      exists a0, b. repeat split; [exact Hp | left; reflexivity | exact Hb].
    + destruct (proj1 IH Hr) as [a [b [Hp [Ha Hb]]]].
      exists a, b. repeat split; [exact Hp | right; exact Ha | exact Hb].
  - destruct H as [a [b [Hp [[Heq | Ha] Hb]]]].
    + subst a. apply InList_app_iff. left. apply InList_mapTree. exists b. split; assumption.
    + apply InList_app_iff. right. apply (proj2 IH). exists a, b. repeat split; assumption.
Qed.

Theorem worldCheck_fin_sound : forall {i} (U : UTy i),
  worldCheck WTFin U = true -> exists ms : list Tree, forall t, ElUTy U t <-> InList t ms.
Proof.
  intros i U. induction U; simpl; intro H; try discriminate.
  - exists nil. intro t. simpl. tauto.
  - exists l. intro t. tauto.
  - apply andb_true_iff_n in H. destruct H as [HA HB].
    destruct (IHU1 HA) as [mA HmA]. destruct (IHU2 HB) as [mB HmB].
    exists (listProduct mA mB). intro p. rewrite InList_listProduct.
    split; intros [a [b [Hp [Ha Hb]]]]; exists a, b; repeat split; try exact Hp;
      [apply (proj1 (HmA a)); exact Ha | apply (proj1 (HmB b)); exact Hb
      | apply (proj2 (HmA a)); exact Ha | apply (proj2 (HmB b)); exact Hb].
  - exact (IHU H).
Qed.

(* ================================================================ *)
(* 14. Binary Logical Relations: Parametricity & Quotient Respectfulness *)
(* ================================================================ *)

Inductive RelGrounds (r1 r2 : nat -> Tree) (R : nat -> Tree -> Tree -> Prop) : Val -> Tree -> Tree -> Prop :=
  | RGConc : forall x, RelGrounds r1 r2 R (VConc x) x x
  | RGStem : forall c t1 t2, RelGrounds r1 r2 R c t1 t2 -> RelGrounds r1 r2 R (VStem c) (TStem t1) (TStem t2)
  | RGFork : forall l r l1 l2 r1' r2',
      RelGrounds r1 r2 R l l1 l2 -> RelGrounds r1 r2 R r r1' r2' ->
      RelGrounds r1 r2 R (VFork l r) (TFork l1 r1') (TFork l2 r2')
  | RGSym : forall u, R u (r1 u) (r2 u) -> RelGrounds r1 r2 R (VSym u) (r1 u) (r2 u).

Lemma relGrounds_of_eq : forall r1 r2 R v t1 t2,
  Grounds r1 v t1 -> Grounds r2 v t2 -> (forall u, R u (r1 u) (r2 u)) ->
  valNoCall v = true -> RelGrounds r1 r2 R v t1 t2.
Proof.
  intros r1 r2 R v t1 t2 H1. generalize dependent t2.
  induction H1; intros t2 H2 HR Hnc; simpl in Hnc; try discriminate.
  - inversion H2; subst. constructor.
  - inversion H2; subst. constructor. apply IHGrounds; assumption.
  - apply andb_true_iff_n in Hnc. destruct Hnc as [Hnc1 Hnc2].
    inversion H2; subst. constructor; [apply IHGrounds1 | apply IHGrounds2]; assumption.
  - inversion H2; subst. constructor. apply HR.
Qed.

(* Parametricity Free Theorem: `∀ α. α → α` is the identity *)
Theorem forall_free_theorem_id : forall fuel f,
  runEv (withAbstract 0 E_base) fuel 1 (VMRun (VConc f) (VSym 0) nil)
    (fun _ _ _ res => if valEq res (VSym 0) then RYes else RFail) = RYes ->
  forall x, EvalsTo f x x.
Proof.
  intros fuel f Hchk x.
  set (rho := fun (_ : nat) => x).
  assert (Hsat : EnvSat rho (withAbstract 0 E_base)) by (apply envSat_cons; [exact I | apply envSat_base]).
  assert (HElt : evalLt 1 (withAbstract 0 E_base)) by (intros l [Hl | Hm]; [subst l; apply le_n | destruct Hm]).
  assert (Hmlt : machineLt 1 (VMRun (VConc f) (VSym 0) nil)) by (split; [exact I | split; [apply le_n | intros fr H; destruct H]]).
  assert (Hgm : GroundsMachine rho (VMRun (VConc f) (VSym 0) nil) (mStart f x)) by (constructor; [constructor | constructor | constructor]).
  assert (Hk : ContSound (fun y => y = x) 1 rho (fun _ _ _ res => if valEq res (VSym 0) then RYes else RFail)).
  { intros E' fl' next' v_s rho' v_c Hag _ Hg Hyes.
    destruct (valEq v_s (VSym 0)) eqn:Heq; [| discriminate].
    apply valEq_iff in Heq. subst v_s. inversion Hg; subst. symmetry. exact (Hag 0 (le_n 1)). }
  destruct (sound_eval_all fuel _ fuel 1 _ _ _ _ rho (le_n fuel) HElt Hmlt Hsat Hgm Hk Hchk) as [vc [Hrc Heq]].
  subst vc. exact Hrc.
Qed.

(* Binary Parametricity Theorem: `withAbstract` preserves EVERY binary relation R *)
Theorem abstract_parametric_preserves_rel : forall fuel f outVal,
  valNoCall outVal = true -> valLt 1 outVal ->
  runEv (withAbstract 0 E_base) fuel 1 (VMRun (VConc f) (VSym 0) nil)
    (fun _ _ _ res => if valEq res outVal then RYes else RFail) = RYes ->
  forall (R : Tree -> Tree -> Prop) x1 x2, R x1 x2 ->
    exists y1 y2, EvalsTo f x1 y1 /\ EvalsTo f x2 y2 /\
      RelGrounds (fun _ => x1) (fun _ => x2) (fun _ => R) outVal y1 y2.
Proof.
  intros fuel f outVal Hnc Hlt_out Hchk R x1 x2 HR.
  assert (Hrun : forall x, exists y, EvalsTo f x y /\ Grounds (fun _ => x) outVal y).
  { intro x. set (rho := fun (_ : nat) => x).
    assert (Hsat : EnvSat rho (withAbstract 0 E_base)) by (apply envSat_cons; [exact I | apply envSat_base]).
    assert (HElt : evalLt 1 (withAbstract 0 E_base)) by (intros l [Hl | Hm]; [subst l; apply le_n | destruct Hm]).
    assert (Hmlt : machineLt 1 (VMRun (VConc f) (VSym 0) nil)) by (split; [exact I | split; [apply le_n | intros fr H; destruct H]]).
    assert (Hgm : GroundsMachine rho (VMRun (VConc f) (VSym 0) nil) (mStart f x)) by (constructor; [constructor | constructor | constructor]).
    assert (Hk : ContSound (fun y => Grounds rho outVal y) 1 rho (fun _ _ _ res => if valEq res outVal then RYes else RFail)).
    { intros E' fl' next' v_s rho' v_c Hag _ Hg Hyes.
      destruct (valEq v_s outVal) eqn:Heq; [| discriminate].
      apply valEq_iff in Heq. subst v_s.
      exact (grounds_agree_below rho' rho 1 outVal v_c (fun i hi => eq_sym (Hag i hi)) Hlt_out Hg). }
    exact (sound_eval_all fuel _ fuel 1 _ _ _ _ rho (le_n fuel) HElt Hmlt Hsat Hgm Hk Hchk). }
  destruct (Hrun x1) as [y1 [Hev1 Hg1]].
  destruct (Hrun x2) as [y2 [Hev2 Hg2]].
  exists y1, y2. repeat split; [exact Hev1 | exact Hev2 | exact (relGrounds_of_eq _ _ _ outVal y1 y2 Hg1 Hg2 (fun _ => HR) Hnc)].
Qed.

(* Quotient Respectfulness Theorem (`withQuotSym`) *)
Theorem quot_respectful : forall fuel norm f outTree,
  (forall nv, runEv (withFact (VConc norm) (VSym 0) (VConc nv) (withQuotSym norm 0 E_base)) fuel 1
    (VMRun (VConc f) (VSym 0) nil)
    (fun _ _ _ res => if valEq res (VConc outTree) then RYes else RFail) = RYes) ->
  forall x1 x2 nv, EvalsTo norm x1 nv -> EvalsTo norm x2 nv ->
    exists y, EvalsTo f x1 y /\ EvalsTo f x2 y.
Proof.
  intros fuel norm f outTree Hchk x1 x2 nv Hn1 Hn2.
  assert (Hrun : forall x, EvalsTo norm x nv -> EvalsTo f x outTree).
  { intros x Hnx. set (rho := fun (_ : nat) => x).
    set (E := withFact (VConc norm) (VSym 0) (VConc nv) (withQuotSym norm 0 E_base)).
    assert (Hsat : EnvSat rho E).
    { apply envSat_cons; [exists norm, x, nv; repeat split; try constructor; exact Hnx | apply envSat_cons; [exact I | apply envSat_base]]. }
    assert (HElt : evalLt 1 E).
    { intros l [Hl | [Hl | Hm]]; [subst l; repeat split; try exact I; apply le_n | subst l; apply le_n | destruct Hm]. }
    assert (Hmlt : machineLt 1 (VMRun (VConc f) (VSym 0) nil)) by (split; [exact I | split; [apply le_n | intros fr H; destruct H]]).
    assert (Hgm : GroundsMachine rho (VMRun (VConc f) (VSym 0) nil) (mStart f x)) by (constructor; [constructor | constructor | constructor]).
    assert (Hk : ContSound (fun y => y = outTree) 1 rho (fun _ _ _ res => if valEq res (VConc outTree) then RYes else RFail)).
    { intros E' fl' next' v_s rho' v_c _ _ Hg Hyes.
      destruct (valEq v_s (VConc outTree)) eqn:Heq; [| discriminate].
      apply valEq_iff in Heq. subst v_s. inversion Hg. reflexivity. }
    destruct (sound_eval_all fuel E fuel 1 _ _ _ _ rho (le_n fuel) HElt Hmlt Hsat Hgm Hk (Hchk nv)) as [vc [Hrc Heq]].
    subst vc. exact Hrc. }
  exists outTree. split; [exact (Hrun x1 Hn1) | exact (Hrun x2 Hn2)].
Qed.

(* ================================================================ *)
(* 15. Parametric Ring-2 `ObsEval` Combinator Soundness             *)
(* ================================================================ *)

Definition obsSeal (u : nat) : EvMap := withAbstract u.

Definition obsExposeOp (op : Tree) (A B : Tree -> Prop) (u : nat) : EvMap :=
  fun E => withAs op A B (withQuotSym op u E).

Theorem obsSeal_valid : forall u, ValidMap (obsSeal u).
Proof. intro u. exact (valid_with_abstract u). Qed.

Theorem obsExposeOp_valid : forall op A B u, ValidMap (obsExposeOp op A B u).
Proof. intros op A B u. exact (valid_map_comp _ _ (valid_with_quot_sym op u) (valid_with_as op A B)). Qed.

Theorem obsExposeOp_sound : forall fuel op f outTree (A B : Tree -> Prop),
  (forall x, A x -> exists r, EvalsTo op x r /\ B r) ->
  (forall r, B r ->
    runEv (withFact (VConc op) (VSym 0) (VConc r) (obsExposeOp op A B 0 E_base)) fuel 1
      (VMRun (VConc f) (VSym 0) nil)
      (fun _ _ _ res => if valEq res (VConc outTree) then RYes else RFail) = RYes) ->
  (forall x, A x -> EvalsTo f x outTree) /\
  (forall x1 x2 r, A x1 -> A x2 -> B r -> EvalsTo op x1 r -> EvalsTo op x2 r ->
    exists y, EvalsTo f x1 y /\ EvalsTo f x2 y).
Proof.
  intros fuel op f outTree A B Hop Hchk.
  assert (Hrun : forall x r, A x -> B r -> EvalsTo op x r -> EvalsTo f x outTree).
  { intros x r _ HBr Hopx.
    set (rho := fun (_ : nat) => x).
    set (E := withFact (VConc op) (VSym 0) (VConc r) (obsExposeOp op A B 0 E_base)).
    assert (Hsat : EnvSat rho E).
    { apply envSat_cons; [exists op, x, r; repeat split; try constructor; exact Hopx |
        apply envSat_cons; [exact Hop | apply envSat_cons; [exact I | apply envSat_base]]]. }
    assert (HElt : evalLt 1 E).
    { intros l [Hl | [Hl | [Hl | Hm]]];
        [subst l; repeat split; try exact I; apply le_n
        | subst l; exact I
        | subst l; apply le_n
        | destruct Hm]. }
    assert (Hmlt : machineLt 1 (VMRun (VConc f) (VSym 0) nil))
      by (split; [exact I | split; [apply le_n | intros fr H; destruct H]]).
    assert (Hgm : GroundsMachine rho (VMRun (VConc f) (VSym 0) nil) (mStart f x))
      by (constructor; [constructor | constructor | constructor]).
    assert (Hk : ContSound (fun y => y = outTree) 1 rho
        (fun _ _ _ res => if valEq res (VConc outTree) then RYes else RFail)).
    { intros E' fl' next' v_s rho' v_c _ _ Hg Hyes.
      destruct (valEq v_s (VConc outTree)) eqn:Heq; [| discriminate].
      apply valEq_iff in Heq. subst v_s. inversion Hg. reflexivity. }
    destruct (sound_eval_all fuel E fuel 1 _ _ _ _ rho (le_n fuel) HElt Hmlt Hsat Hgm Hk (Hchk r HBr))
      as [vc [Hrc Heq]].
    subst vc. exact Hrc. }
  split.
  - intros x HAx. destruct (Hop x HAx) as [r [Hopx HBr]]. exact (Hrun x r HAx HBr Hopx).
  - intros x1 x2 r HA1 HA2 HBr H1 H2. exists outTree. split; [exact (Hrun x1 r HA1 HBr H1) | exact (Hrun x2 r HA2 HBr H2)].
Qed.

Definition runObsGuarded (allow : Ev -> VMachine -> bool) (E : Ev) (fuel next : nat)
  (m : VMachine) (k : Ev -> nat -> nat -> Val -> Res) : Res :=
  if allow E m then runEv E fuel next m k else RFail.

Theorem obsGuardCall_sound : forall allow E fuel next m k,
  runObsGuarded allow E fuel next m k = RYes ->
  runEv E fuel next m k = RYes.
Proof.
  intros allow E fuel next m k H.
  unfold runObsGuarded in H.
  destruct (allow E m); [exact H | discriminate].
Qed.

Theorem obsGuardCall_preserves_soundness : forall allow E fl next m_s m_c P k rho,
  evalLt next E -> machineLt next m_s -> EnvSat rho E ->
  GroundsMachine rho m_s m_c -> ContSound P next rho k ->
  runObsGuarded allow E fl next m_s k = RYes ->
  exists v, Reaches m_c v /\ P v.
Proof.
  intros allow E fl next m_s m_c P k rho HElt Hmlt Hsat Hgm Hk Hchk.
  exact (sound_eval_all fl E fl next m_s m_c P k rho (le_n fl) HElt Hmlt Hsat Hgm Hk
    (obsGuardCall_sound allow E fl next m_s k Hchk)).
Qed.

Inductive ObsStep : Type :=
  | OSSeal     : nat -> ObsStep
  | OSExposeOp : Tree -> (Tree -> Prop) -> (Tree -> Prop) -> nat -> ObsStep.

Definition applyObsStep (s : ObsStep) : EvMap :=
  match s with
  | OSSeal u => obsSeal u
  | OSExposeOp op A B u => obsExposeOp op A B u
  end.

Fixpoint applyObsPipeline (steps : list ObsStep) : EvMap :=
  match steps with
  | nil => fun E => E
  | s :: rest => fun E => applyObsPipeline rest (applyObsStep s E)
  end.

Theorem obsPipeline_valid : forall steps, ValidMap (applyObsPipeline steps).
Proof.
  induction steps as [|s rest IH].
  - exact valid_map_id.
  - simpl. apply valid_map_comp; [| exact IH].
    destruct s as [u | op A B u].
    + exact (obsSeal_valid u).
    + exact (obsExposeOp_valid op A B u).
Qed.

End DispSound.

(* Verify 100% constructive, axiom-free proofs: `Closed under the global context`! *)
Print Assumptions DispSound.asComb_evals_iff.
Print Assumptions DispSound.strictSubterm_wf.
Print Assumptions DispSound.lexLt_wf.
Print Assumptions DispSound.lexLt_rtl_wf.
Print Assumptions DispSound.split_branch_covers.
Print Assumptions DispSound.sound_eval_all.
Print Assumptions DispSound.valid_with_rec_total.
Print Assumptions DispSound.valid_as_cut.
Print Assumptions DispSound.global_soundness_pi.
Print Assumptions DispSound.valid_usage_ho_comp.
Print Assumptions DispSound.valid_effect_protocol.
Print Assumptions DispSound.lipschitz_comp.
Print Assumptions DispSound.valid_bounded_comp.
Print Assumptions DispSound.no_self_universe.
Print Assumptions DispSound.drive_type_iff.
Print Assumptions DispSound.check_implies_refute_sweep_none.
Print Assumptions DispSound.coverCert_root_covers.
Print Assumptions DispSound.natCoverCert_covers.
Print Assumptions DispSound.core_sound_eval_and_check.
Print Assumptions DispSound.core_global_soundness.
Print Assumptions DispSound.core_global_soundness_rec_pi.
Print Assumptions DispSound.core_global_soundness_as_cut.
Print Assumptions DispSound.cappedRun_sound.
Print Assumptions DispSound.usage_machine_sound.
Print Assumptions DispSound.effMachine_sound.
Print Assumptions DispSound.treeLipschitz_comp.
Print Assumptions DispSound.worldCheck_total_sound.
Print Assumptions DispSound.worldCheck_pure_sound.
Print Assumptions DispSound.worldCheck_linear_sound.
Print Assumptions DispSound.worldCheck_fin_sound.
Print Assumptions DispSound.worldCheck_set_sound.
Print Assumptions DispSound.set_pi_from_higher_ok.
Print Assumptions DispSound.forall_free_theorem_id.
Print Assumptions DispSound.abstract_parametric_preserves_rel.
Print Assumptions DispSound.quot_respectful.
Print Assumptions DispSound.obsSeal_valid.
Print Assumptions DispSound.obsExposeOp_valid.
Print Assumptions DispSound.obsExposeOp_sound.
Print Assumptions DispSound.obsGuardCall_preserves_soundness.
Print Assumptions DispSound.obsPipeline_valid.
