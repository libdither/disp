From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree KernelTree Lift KernelLift Store Model Proofs StoreReplay Replay FlatTree FlatLift.
Import KernelTree KernelLift.

Definition flat : Replay flatStore.
Proof.
  refine {| root := FlatTree.t_check_cert; check := FlatLift.check_cert_m;
            deps := fun row e => FlatLift.cert_walk_m (TStem (TFork row e));
            ingest := FlatLift.Ty_assume_verified_m; handler := FlatLift.dispatch_row_c1;
            partialHandler := FlatLift.dispatch_row_c2; dispatch := FlatLift.dispatch_row_m;
            computes := FlatLift.check_cert_l1 |}.
  - intros [| |l [| |ds [| |ty [| |v pf]]]]; reflexivity.
  - intros row e []; reflexivity.
Defined.

Definition E := Related bucketStore flatStore.
Definition V := @eq Tree.
Definition Rel := Tree -> Tree -> Prop.
Inductive P (R S : Rel) : Rel :=
 | pack {a b c d} (x : R a b) (y : S c d) : P R S (TFork a c) (TFork b d).
Arguments pack {R S a b c d}.

Section Combinators.
Context {R S : Rel} {x y a b c d e f : Tree}.

Lemma first (h : P R S x y) : R (pair_fst_m x) (pair_fst_m y).
Proof. destruct h. assumption. Qed.
Lemma second (h : P R S x y) : S (pair_snd_m x) (pair_snd_m y).
Proof. destruct h. assumption. Qed.
Lemma pick (h : V x y) (i : R a b) (j : R c d) : R (selT x a c) (selT y b d).
Proof. destruct h, x; assumption. Qed.

Lemma same (z : Tree) : V z z.
Proof. reflexivity. Qed.
Lemma lift1 (g : Tree -> Tree) (h : V x y) : V (g x) (g y).
Proof. destruct h. reflexivity. Qed.
Lemma lift2 (g : Tree -> Tree -> Tree) (h : V x y) (i : V a b) : V (g x a) (g y b).
Proof. destruct h, i. reflexivity. Qed.
Lemma lift3 (g : Tree -> Tree -> Tree -> Tree) (h : V x y) (i : V a b) (j : V c d) :
    V (g x a c) (g y b d).
Proof. destruct h, i, j. reflexivity. Qed.
Lemma lift4 (g : Tree -> Tree -> Tree -> Tree -> Tree) (h : V x y) (i : V a b) (j : V c d) (k : V e f) :
    V (g x a c e) (g y b d f).
Proof. destruct h, i, j, k. reflexivity. Qed.

Lemma readFlag (h : E x y) : V (pair_fst_m x) (pair_fst_m y).
Proof. exact (proj1 (store_observations h TLeaf TLeaf TLeaf TLeaf TLeaf)). Qed.
Lemma recordEntry (h : E x y) (i : V a b) :
    E (push bucketStore (historyBucket (pair_fst_m a)) x a) (push flatStore Facts y b).
Proof. destruct i. exact (HistPush _ _ _ h a). Qed.
Lemma prune (h : E x y) : E (TFork TLeaf (pair_snd_m x)) (TFork TLeaf (pair_snd_m y)).
Proof. exact (HistPrune _ _ _ h). Qed.
Lemma resolve (h : E x y) (i : V a b) :
    V (resolve_head_m (read bucketStore Subst x) a) (resolve_head_m (pair_snd_m y) b).
Proof. destruct i. exact (proj1 (proj2 (proj2 (proj2 (proj2 (store_observations h TLeaf TLeaf a TLeaf TLeaf)))))). Qed.
Lemma deep (h : E x y) (i : V a b) :
    V (deep_resolve_m (read bucketStore Subst x) a) (deep_resolve_m (pair_snd_m y) b).
Proof. destruct i. exact (proj2 (proj2 (proj2 (proj2 (proj2 (store_observations h TLeaf TLeaf a TLeaf TLeaf)))))). Qed.
Lemma lookup (h : E x y) (i : V a b) (j : V c d) :
    V (env_lookup_tagged_m (read bucketStore (historyBucket a) x) a c)
      (env_lookup_tagged_m (pair_snd_m y) b d).
Proof. destruct i, j. exact (proj1 (proj2 (proj2 (store_observations h a c TLeaf TLeaf TLeaf)))). Qed.
Lemma hasPair (h : E x y) (i : V a b) (j : V c d) (k : V e f) :
    V (env_has_pair_m (read bucketStore (historyBucket a) x) a c e)
      (env_has_pair_m (pair_snd_m y) b d f).
Proof. destruct i, j, k. exact (proj1 (proj2 (proj2 (proj2 (store_observations h a c e TLeaf TLeaf))))). Qed.

Local Lemma flatMemo z g u xs :
    memoWith (storeEq flatStore z) g u xs = FlatLift.env_lookup_memo_m xs z g u.
Proof.
  induction xs as [| |l _ rest ih]; try reflexivity.
  cbn [memoWith FlatLift.env_lookup_memo_m]. rewrite ih. reflexivity.
Qed.

Local Lemma flatStep z inv m : storeStep flatStore z inv m = FlatLift.m_step_env_m z inv m.
Proof. unfold storeStep. rewrite flatMemo. reflexivity. Qed.

Lemma step (h : E x y) (i : V a b) (j : V c d) :
    V (m_step_env_m x a c) (FlatLift.m_step_env_m y b d).
Proof. destruct i, j. rewrite <- step_specialization, <- flatStep. exact (history_step h a c). Qed.
Lemma compare (h : E x y) (i : V a b) (j : V c d) :
    V (check_eq_go_m x a c) (FlatLift.check_eq_go_m y b d).
Proof. destruct i, j. exact (history_eq h a c). Qed.

Local Lemma flatAnc z g u xs :
    ancestors flatStore z g u xs = FlatLift.valid_ancestors_m xs z g u.
Proof.
  induction xs as [| |l _ rest ih]; try reflexivity.
  cbn [ancestors FlatLift.valid_ancestors_m]. rewrite ih. reflexivity.
Qed.
Lemma anc (h : E x y) (i : V a b) (j : V c d) :
    E (valid_ancestors_m (read bucketStore Facts x) x a c)
      (FlatLift.valid_ancestors_m (pair_snd_m y) y b d).
Proof. destruct i, j. rewrite <- ancestors_specialization, <- flatAnc. exact (history_ancestors h a c). Qed.

Local Notation N1 := (TFork TLeaf TLeaf).
Local Notation N2 := (TFork TLeaf N1).
Local Notation N7 := (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf N2))))).
Lemma dirty (h : E x y) :
    read bucketStore Subst x = FlatLift.project_changes_m (pair_snd_m y) tTrue /\
    read bucketStore Eqs x = FlatLift.project_changes_m (pair_snd_m y) tFalse.
Proof.
  induction h as [|x y h ih|x y h [isub ieq] l].
  - split; reflexivity.
  - exact ih.
  - change (pair_snd_m (push flatStore (historyBucket (pair_fst_m l)) y l)) with (TFork l (pair_snd_m y)).
    rewrite !update. cbn [FlatLift.project_changes_m]. rewrite <- isub, <- ieq.
    generalize (pair_fst_m l). intro tag. unfold historyBucket, matchesTag.
    change (natToTree 1) with N1. change (natToTree 2) with N2.
    destruct (tree_eq_bool tag N1) as [p|p].
    + apply tree_eq_inv in p. subst tag. split; reflexivity.
    + destruct (tree_eq_bool tag N2) as [q|q].
      * apply tree_eq_inv in q. subst tag. split; reflexivity.
      * destruct (tree_eq_bool tag (natToTree 10)) as [r|r].
        -- apply tree_eq_inv in r. subst tag. split; reflexivity.
        -- rewrite p, q, r. destruct (tree_eq_m tag (natToTree 9)), (tree_eq_m tag (natToTree 3)); split; reflexivity.
Qed.

Lemma univ (h : E x y) (i : V a b) (j : V c d) :
    V (env_has_univ_le_m (read bucketStore Facts x) a c)
      (env_has_univ_le_m (pair_snd_m y) b d).
Proof.
  destruct i, j. unfold V.
  induction h as [|x y h ih|x y h ih l]; try reflexivity.
  - exact ih.
  - change (pair_snd_m (push flatStore (historyBucket (pair_fst_m l)) y l)) with (TFork l (pair_snd_m y)).
    rewrite update. cbn [env_has_univ_le_m]. rewrite <- ih.
    destruct (tree_eq_m (pair_fst_m l) N7) eqn:p.
    + rewrite (tree_eq_inv _ _ p).
      change (historyBucket N7) with Facts. rewrite self.
      cbn [env_has_univ_le_m]. rewrite p. reflexivity.
    + destruct (shares bucketStore (historyBucket (pair_fst_m l)) Facts); [cbn [env_has_univ_le_m]; rewrite p |]; reflexivity.
    + destruct (shares bucketStore (historyBucket (pair_fst_m l)) Facts); [cbn [env_has_univ_le_m]; rewrite p |]; reflexivity.
Qed.

Definition C := P E V.
Definition F := P C V.
Definition Callback (Q T : Rel) (g g' : Tree -> Tree) := forall u v, Q u v -> T (g u) (g' v).

Lemma splitInput
    (scan : forall {l r}, V l r -> forall {u v}, C u v -> forall {a b}, E a b ->
      E (Ops_split_facts_m l u a) (FlatLift.Ops_split_facts_m r v b))
    (h : E x y) (i : C a b) (j : E c d) :
    E (Ops_split_facts_m (read bucketStore Facts x) a c)
      (FlatLift.Ops_split_facts_m (pair_snd_m y) b d).
Proof.
  destruct i as [u v m n he hn]. rewrite (history_split_input h).
  exact (scan _ _ (same _) _ _ (pack he hn) _ _ j).
Qed.

Lemma useHandler {g g'} (h : Agree bucketStore flatStore g g') : Callback F V g g'.
Proof.
  intros u v [a1 b1 c1 d1 hc ht].
  destruct hc as [a2 b2 c2 d2 he hn]. destruct hn, ht. exact (h _ _ he _ _).
Qed.
Lemma call {g g'} (h : Callback R S g g') (i : R x y) : S (g x) (g' y).
Proof. exact (h _ _ i). Qed.

Lemma substLog (h : E x y) :
    V (read bucketStore Subst x) (FlatLift.project_changes_m (pair_snd_m y) tTrue).
Proof. exact (proj1 (dirty h)). Qed.
Lemma eqLog (h : E x y) :
    V (read bucketStore Eqs x) (FlatLift.project_changes_m (pair_snd_m y) tFalse).
Proof. exact (proj2 (dirty h)). Qed.
End Combinators.
