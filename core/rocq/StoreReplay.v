From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree KernelTree Lift KernelLift Store Model Proofs.
Import KernelTree KernelLift.
Local Transparent env_has_sym_m compare_head_m compare_val_m.

Definition historyBucket (k : Tree) : Bucket :=
  if matchesTag (natToTree 1) k then Subst
  else if matchesTag (natToTree 9) k then Memo
  else if matchesTag (natToTree 3) k then Pred
  else if orb (matchesTag (natToTree 2) k) (matchesTag (natToTree 10) k) then Eqs
  else Facts.

Definition Related s t := SameHistory s t historyBucket.

Definition storeEq s e a b :=
  selT (tree_eq_m a b) TLeaf
    (compare_val_m (deep_resolve_m (read s Subst e) a) (TStem TLeaf)
      (read s Eqs e) (deep_resolve_m (read s Subst e) b)).

Fixpoint memoWith (eq : Tree -> Tree -> Tree) f x xs :=
  match xs with
  | TFork l rest =>
    let k := pair_fst_m (pair_snd_m l) in
    selT (selT (tree_eq_m (pair_fst_m l) (natToTree 9))
      (selT (tree_eq_m (eq (pair_fst_m k) f) TLeaf)
        (tree_eq_m (eq (pair_snd_m k) x) TLeaf) (TStem TLeaf)) (TStem TLeaf))
      (TStem (pair_snd_m (pair_snd_m l))) (memoWith eq f x rest)
  | _ => TLeaf
  end.

Theorem memo_specialization e f x xs :
  memoWith (storeEq activeStore e) f x xs = env_lookup_memo_m xs e f x.
Proof.
  induction xs as [| |l _ rest ih]; try reflexivity.
  cbn [memoWith env_lookup_memo_m]. rewrite ih. reflexivity.
Qed.

Section History.
Context {s t : SoundStore} {x y : Tree} (h : Related s t x y).

Local Lemma compare_heads a b :
    compare_head_m (read s Eqs x) a b = compare_head_m (read t Eqs y) a b.
Proof.
  assert (sym : forall tag, historyBucket tag = Eqs ->
      env_has_sym_m (read s Eqs x) tag a b = env_has_sym_m (read t Eqs y) tag a b).
  { intros tag atEq.
    pose proof (fun u v => proj1 (proj2 (proj2 (proj2 (store_observations h tag u v TLeaf TLeaf))))) as pair.
    rewrite atEq in pair. unfold env_has_sym_m. rewrite !pair. reflexivity. }
  unfold compare_head_m. rewrite (sym (TFork TLeaf (TFork TLeaf TLeaf)) eq_refl),
    (sym (natToTree 10) eq_refl). reflexivity.
Qed.

Local Lemma compare_values a boxed b :
    compare_val_m a boxed (read s Eqs x) b = compare_val_m a boxed (read t Eqs y) b.
Proof.
  revert boxed b. induction a as [|c ih|l r il ir iu iw] using payloadInd; intros boxed b.
  - cbn [compare_val_m]. rewrite !compare_heads. reflexivity.
  - cbn [compare_val_m]. rewrite !compare_heads, !ih. reflexivity.
  - cbn [compare_val_m]. destruct r; cbn [triT] in iu, iw;
      rewrite !compare_heads, ?il, ?ir, ?iu, ?iw; reflexivity.
Qed.

Theorem history_eq a b : storeEq s x a b = storeEq t y a b.
Proof.
  assert (deep : forall z, deep_resolve_m (read s Subst x) z = deep_resolve_m (read t Subst y) z).
  { intro z. exact (proj2 (proj2 (proj2 (proj2 (proj2 (store_observations h TLeaf TLeaf z TLeaf TLeaf)))))). }
  unfold storeEq. rewrite !deep, compare_values. reflexivity.
Qed.

Local Lemma memo_project eq f a xs :
    memoWith eq f a (tagLog (matchesTag (natToTree 9)) xs) = memoWith eq f a xs.
Proof.
  induction xs as [| |l _ rest ih]; try reflexivity.
  cbn [tagLog]. unfold matchesTag in *.
  destruct (tree_eq_m (pair_fst_m l) (natToTree 9)) eqn:e;
    cbn [memoWith]; rewrite ?e, !ih; reflexivity.
Qed.

Theorem history_memo f a :
    memoWith (storeEq s x) f a (read s Memo x) =
    memoWith (storeEq t y) f a (read t Memo y).
Proof.
  assert (route : forall k, matchesTag (natToTree 9) k = true -> historyBucket k = Memo).
  { intros k e. unfold matchesTag in e.
    destruct (tree_eq_m k (natToTree 9)) eqn:tag; try discriminate.
    rewrite (tree_eq_inv _ _ tag). reflexivity. }
  rewrite <- (memo_project _ _ _ (read s Memo x)), (history_project h _ _ route), memo_project.
  generalize (read t Memo y). intro xs. induction xs as [| |l _ rest ih]; try reflexivity.
  cbn [memoWith]. rewrite !history_eq, ih. reflexivity.
Qed.
End History.
Local Notation N2 := (TFork TLeaf (TFork TLeaf TLeaf)).
Local Notation N4 := (TFork TLeaf (TFork TLeaf N2)).
Local Notation N8 := (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf N4)))).
Local Notation N1 := (TFork TLeaf TLeaf).
Local Notation N3 := (TFork TLeaf N2).
Local Transparent m_step_env_m m_steps_env_go_m returns_bool_m.

Definition storeStep s e inv m :=
  let resolve := resolve_head_m (read s Subst e) in
  let f := resolve (pair_fst_m (pair_snd_m m)) in
  let a := resolve (pair_fst_m (pair_snd_m (pair_snd_m m))) in
  let st := pair_snd_m (pair_snd_m (pair_snd_m m)) in
  let deliver := m_deliver_go_m st inv in
  let stuck := fun g => TFork N2 (TFork g (TFork a st)) in
  let memo := memoWith (storeEq s e) f a (read s Memo e) in
  let lhs := selT (v_is_eq1_m f) (pair_snd_m f) tFalse in
  let eq := storeEq s e lhs a in
  let fallback := selT (selT inv (selT (is_fix_val_m f) (v_is_sym_m a) tFalse) tFalse)
    (stuck f) (m_step_core_go_m inv f a st) in
  let compare := selT (tree_eq_m eq TLeaf) (deliver tFalse)
    (selT (tree_eq_m eq N1) (deliver (TStem tFalse)) (stuck (TFork N3 lhs))) in
  selT (selT (is_fork_m m) (tree_eq_m (pair_fst_m m) N1) tFalse)
    (selT (is_stem_m memo) (deliver (TFork N2 (pair_fst_m memo)))
    (selT (env_has_pair_m (read s Pred e) N3 a f) (deliver tFalse)
    (selT (tree_eq_m f (TStem t_id_comb)) (deliver a)
    (selT (selT (tree_eq_m f (TStem t_Tree)) (is_stem_m a) tFalse) (deliver tFalse)
    (selT (tree_eq_m f (TStem t_tree_eq)) (deliver (TFork N3 a))
    (selT (returns_bool_m TLeaf f) compare fallback)))))) m.

Theorem step_specialization e inv m :
    storeStep activeStore e inv m = m_step_env_m e inv m.
Proof. unfold storeStep. rewrite !memo_specialization. reflexivity. Qed.

Theorem history_step {s t x y} (h : Related s t x y) inv m :
    storeStep s x inv m = storeStep t y inv m.
Proof.
  assert (head : forall a, resolve_head_m (read s Subst x) a = resolve_head_m (read t Subst y) a).
  { intro a. exact (proj1 (proj2 (proj2 (proj2 (proj2 (store_observations h TLeaf TLeaf a TLeaf TLeaf)))))). }
  assert (pred : forall a f, env_has_pair_m (read s Pred x) N3 a f = env_has_pair_m (read t Pred y) N3 a f).
  { intros a f. exact (proj1 (proj2 (proj2 (proj2 (store_observations h N3 a f TLeaf TLeaf))))). }
  unfold storeStep. rewrite !head, !pred, !(history_memo h), !(history_eq h). reflexivity.
Qed.

Fixpoint storeSteps s e inv n m :=
  match n with
  | TLeaf => m
  | TStem k | TFork _ k =>
    selT (tree_eq_m (pair_fst_m m) N1) (storeSteps s e inv k (storeStep s e inv m)) m
  end.

Theorem steps_specialization e inv n m :
    storeSteps activeStore e inv n m = m_steps_env_go_m n e inv m.
Proof.
  revert m. induction n as [|k ih|l _ k ih]; intro m; try reflexivity;
    cbn [storeSteps m_steps_env_go_m]; rewrite ih, step_specialization; reflexivity.
Qed.

Theorem history_steps {s t x y} (h : Related s t x y) inv n m :
    storeSteps s x inv n m = storeSteps t y inv n m.
Proof.
  revert m. induction n as [|k ih|l _ k ih]; intro m; try reflexivity;
    cbn [storeSteps]; rewrite ih, (history_step h); reflexivity.
Qed.

Print Assumptions step_specialization.
Print Assumptions history_step.
Print Assumptions steps_specialization.
Print Assumptions history_steps.
Local Transparent valid_ancestors_m Ops_split_facts_m Env_push_fact_m.

Local Lemma project_tag {s t x y} (h : Related s t x y) tag i (route : historyBucket tag = i) :
    tagLog (matchesTag tag) (read s i x) = tagLog (matchesTag tag) (read t i y).
Proof.
  apply (history_project h). intros k e. unfold matchesTag in e.
  destruct (tree_eq_m k tag) eqn:ht; try discriminate. rewrite (tree_eq_inv _ _ ht). exact route.
Qed.

Local Lemma split_log xs e n before :
    Ops_split_facts_m (tagLog (matchesTag N8) xs) (TFork e n) before =
    Ops_split_facts_m xs (TFork e n) before.
Proof.
  revert e n. induction xs as [| |l _ rest ih]; intros e n; try reflexivity.
  pose proof (fun k v => proj2 (log_readers rest N8 k v)) as has.
  cbn [tagLog]. unfold matchesTag in *.
  destruct (tree_eq_m (pair_fst_m l) N8) eqn:tag;
    cbn [Ops_split_facts_m]; rewrite ?tag, ?has; apply ih.
Qed.

Theorem history_split_input {s t x y} (h : Related s t x y) e n before :
    Ops_split_facts_m (read s Facts x) (TFork e n) before =
    Ops_split_facts_m (read t Facts y) (TFork e n) before.
Proof.
  rewrite <- (split_log (read s Facts x)), (project_tag h N8 Facts eq_refl), split_log. reflexivity.
Qed.

Fixpoint ancestors s e a u xs :=
  match xs with
  | TFork l rest =>
    let prev := ancestors s e a u rest in
    let deep := deep_resolve_m (read s Subst e) in
    let data := pair_snd_m l in
    selT (selT (tree_eq_m (pair_fst_m l) N4)
      (v_strict_subterm_m (deep a) (deep (pair_snd_m data))) (TStem TLeaf))
      (push s Facts prev (TFork N4 (TFork (pair_fst_m data) (TFork N2 u)))) prev
  | _ => e
  end.

Theorem ancestors_specialization e a u xs :
    ancestors activeStore e a u xs = valid_ancestors_m xs e a u.
Proof.
  induction xs as [| |l _ rest ih]; try reflexivity.
  cbn [ancestors valid_ancestors_m]. rewrite ih. reflexivity.
Qed.

Local Lemma ancestors_log s e a u xs :
    ancestors s e a u (tagLog (matchesTag N4) xs) = ancestors s e a u xs.
Proof.
  induction xs as [| |l _ rest ih]; try reflexivity.
  cbn [tagLog]. unfold matchesTag in *.
  destruct (tree_eq_m (pair_fst_m l) N4) eqn:tag; cbn [ancestors]; rewrite ?tag, !ih; reflexivity.
Qed.

Theorem history_ancestors {s t x y} (h : Related s t x y) a u :
    Related s t (ancestors s x a u (read s Facts x)) (ancestors t y a u (read t Facts y)).
Proof.
  rewrite <- (ancestors_log _ _ _ _ (read s Facts x)), (project_tag h N4 Facts eq_refl), ancestors_log.
  assert (deep : forall z, deep_resolve_m (read s Subst x) z = deep_resolve_m (read t Subst y) z).
  { intro z. exact (proj2 (proj2 (proj2 (proj2 (proj2 (store_observations h TLeaf TLeaf z TLeaf TLeaf)))))). }
  generalize (read t Facts y). intro xs. induction xs as [| |l _ rest ih]; try exact h.
  cbn [ancestors]. rewrite !deep.
  destruct (selT (tree_eq_m (pair_fst_m l) N4)
    (v_strict_subterm_m (deep_resolve_m (read t Subst y) a)
      (deep_resolve_m (read t Subst y) (pair_snd_m (pair_snd_m l)))) (TStem TLeaf)); try exact ih.
  exact (HistPush _ _ _ ih (TFork N4 (TFork (pair_fst_m (pair_snd_m l)) (TFork N2 u)))).
Qed.

Print Assumptions history_split_input.
Print Assumptions ancestors_specialization.
Print Assumptions history_ancestors.

Print Assumptions memo_specialization.
Print Assumptions history_eq.
Print Assumptions history_memo.
