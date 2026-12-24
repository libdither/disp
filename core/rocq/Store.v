From Corelib Require Import Init.Prelude Init.Nat Lists.ListDef.
From DispCore Require Import Tree KernelTree Lift KernelLift.
Import KernelTree KernelLift.
Open Scope list_scope.

(* Logical views may share a log. Updates preserve the order within every view. *)
Inductive Bucket := Subst | Memo | Pred | Eqs | Facts.

Record SoundStore := {
  initial : Tree;
  read : Bucket -> Tree -> Tree;
  push : Bucket -> Tree -> Tree -> Tree;
  shares : Bucket -> Bucket -> bool;
  clear : pair_fst_m initial = tFalse;
  start : forall i, read i initial = TLeaf;
  flag : forall i e l, pair_fst_m (push i e l) = pair_fst_m e;
  prune_read : forall i e, read i (TFork tTrue (pair_snd_m e)) = read i e;
  self : forall i, shares i i = true;
  update : forall i j e l, read j (push i e l) =
    if shares i j then TFork l (read j e) else read j e
}.

Definition flatStore : SoundStore.
Proof.
  refine {| initial := TFork tFalse TLeaf; read := fun _ => pair_snd_m;
            push := fun _ e l => TFork (pair_fst_m e) (TFork l (pair_snd_m e));
            shares := fun _ _ => true |}; reflexivity.
Defined.

Definition index (i : Bucket) :=
  match i with Subst => 1 | Memo => 2 | Pred => 3 | Eqs => 4 | Facts => 5 end.
Fixpoint tail (n : nat) (e : Tree) :=
  match n with 0 => e | S k => tail k (pair_snd_m e) end.
Fixpoint put (n : nat) (e x : Tree) :=
  match n with 0 => x | S k => TFork (pair_fst_m e) (put k (pair_snd_m e) x) end.
Definition field (i : Bucket) (e : Tree) :=
  let xs := tail (index i) e in match i with Facts => xs | _ => pair_fst_m xs end.
Definition bucketStore : SoundStore.
Proof.
  refine {| initial := TFork tFalse (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))));
            read := field;
            push := fun i e l =>
              let xs := TFork l (field i e) in
              put (index i) e (match i with Facts => xs | _ => TFork xs (tail (S (index i)) e) end);
            shares := fun i j => Nat.eqb (index i) (index j) |};
    try reflexivity; intros []; try reflexivity; intros []; reflexivity.
Defined.

Definition activeStore := match pair_snd_m t_empty_env with TLeaf => flatStore | _ => bucketStore end.

Ltac fold_subst e :=
  lazymatch eval cbv in (pair_snd_m t_empty_env) with
  | TLeaf => change (pair_snd_m e) with (read activeStore Subst e) in *
  | _ => change (pair_fst_m (pair_snd_m e)) with (read activeStore Subst e) in *
  end.

Fixpoint tagLog (keep : Tree -> bool) (xs : Tree) :=
  match xs with
  | TFork l rest => if keep (pair_fst_m l) then TFork l (tagLog keep rest) else tagLog keep rest
  | _ => xs
  end.

Lemma empty_log s i keep : tagLog keep (read s i (initial s)) = TLeaf.
Proof. rewrite start. reflexivity. Qed.

Lemma log_hit s i e l keep (h : keep (pair_fst_m l) = true) :
  tagLog keep (read s i (push s i e l)) = TFork l (tagLog keep (read s i e)).
Proof. rewrite update, self. cbn [tagLog]. rewrite h. reflexivity. Qed.

Lemma log_frame s i j e l keep (h : keep (pair_fst_m l) = false) :
  tagLog keep (read s j (push s i e l)) = tagLog keep (read s j e).
Proof. rewrite update. destruct (shares s i j); [cbn [tagLog]; rewrite h |]; reflexivity. Qed.

Definition matchesTag (tag other : Tree) : bool :=
  match tree_eq_m other tag with TLeaf => true | _ => false end.

Lemma log_readers xs tag k v :
  env_lookup_tagged_m (tagLog (matchesTag tag) xs) tag k = env_lookup_tagged_m xs tag k /\
  env_has_pair_m (tagLog (matchesTag tag) xs) tag k v = env_has_pair_m xs tag k v.
Proof.
  induction xs as [| |l _ rest [get has]]; try (split; reflexivity).
  cbn [tagLog].
  remember (matchesTag tag (pair_fst_m l)) as pick eqn:hp.
  unfold matchesTag in hp.
  destruct (tree_eq_m (pair_fst_m l) tag) eqn:h;
    subst pick; cbn [env_lookup_tagged_m env_has_pair_m]; rewrite h; cbn [selT];
    rewrite get, has; split; reflexivity.
Qed.

Inductive SameHistory (s t : SoundStore) (home : Tree -> Bucket) : Tree -> Tree -> Prop :=
  | HistEmpty : SameHistory s t home (initial s) (initial t)
  | HistPrune {x y} (h : SameHistory s t home x y) :
    SameHistory s t home (TFork tTrue (pair_snd_m x)) (TFork tTrue (pair_snd_m y))
  | HistPush {x y} (h : SameHistory s t home x y) (l : Tree) :
    SameHistory s t home (push s (home (pair_fst_m l)) x l) (push t (home (pair_fst_m l)) y l).

Lemma history_project {s t home x y} (h : SameHistory s t home x y)
    (keep : Tree -> bool) i (route : forall k, keep k = true -> home k = i) :
    tagLog keep (read s i x) = tagLog keep (read t i y).
Proof.
  induction h as [|x y h ih|x y h ih l].
  - rewrite !empty_log. reflexivity.
  - rewrite !prune_read. exact ih.
  - destruct (keep (pair_fst_m l)) eqn:k.
    + rewrite (route _ k), !(log_hit _ _ _ _ _ k), ih. reflexivity.
    + rewrite !(log_frame _ _ _ _ _ _ k), ih. reflexivity.
Qed.
