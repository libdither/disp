(*
  Disp Power-Hierarchy Extension Kernels (`core/power_kernels.disp`): Proofs of `EXT_SPEC` (Rocq 9)
  ==================================================================================================
  100% constructive mirror of `core/lean/ExtProofs.lean`, directly on the compiled binary trees in
  `ExtTree.v` running inside `core/kernel.disp`'s `check_eff` (`eff_engine`).
  Zero `Admitted`, zero custom axioms (`Closed under the global context` for all 22 `EXT_SPEC` fields).
*)

From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Model Sound Proofs
                             ExtTree ExtLift ExtSpec.
Import KernelTree KernelLift ExtTree ExtLift.
Open Scope list_scope.

Strategy opaque [
  v_wf_m deep_resolve_m v_subterm_eq_m
  env_w_desc_m is_fix_val_m is_opaque_sym_m v_is_opaque_m v_k_shaped_m
].

Local Notation N1  := (TFork TLeaf TLeaf).
Local Notation N2  := (TFork TLeaf (TFork TLeaf TLeaf)).
Local Notation N3  := (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))).
Local Notation N4  := (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf)))).
Local Notation N5  := (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))))).
Local Notation N6  := (TFork TLeaf N5).
Local Notation N7  := (TFork TLeaf N6).
Local Notation N8  := (TFork TLeaf N7).
Local Notation N9  := (TFork TLeaf N8).
Local Notation N10 := (TFork TLeaf N9).
Local Notation N11 := (TFork TLeaf N10).

Ltac cbn_p := cbn [pair_fst_m pair_snd_m triT].
Ltac cbn_p_in H := cbn [pair_fst_m pair_snd_m triT] in H.
Ltac sel_hyp_ h hr := let hc := fresh "_hc" in destruct (selT_cases h) as [[hc hr] | [hc hr]]; clear h.

Lemma selT_ne' {c a b : Tree} (h : c <> TLeaf) : selT c a b = b.
Proof. destruct c; [exfalso; exact (h eq_refl) | reflexivity | reflexivity]. Qed.

Lemma selT_congr {f : Tree -> Tree} {c a b a' b' : Tree}
  (ht : c = TLeaf -> f a = a') (hf : c <> TLeaf -> f b = b') :
  f (selT c a b) = selT c a' b'.
Proof.
  destruct c; [exact (ht eq_refl) | exact (hf (fun e => match e with end)) | exact (hf (fun e => match e with end))].
Qed.

Lemma nat_not_le_of_gt {a b : nat} (h : b < a) : ~ (a <= b).
Proof. intro hle. exact (nat_lt_irrefl b (nat_le_trans _ _ _ h hle)). Qed.

Lemma nat_le_of_lt {a b : nat} (h : a < b) : a <= b.
Proof. exact (nat_le_trans _ _ _ (le_S _ _ (le_n a)) h). Qed.

Lemma nat_ne_of_gt {a b : nat} (h : b < a) : a <> b.
Proof. intro e. subst. exact (nat_lt_irrefl _ h). Qed.

Lemma nat_add_0_r (n : nat) : n + 0 = n.
Proof. induction n as [| n IH]; [reflexivity | simpl; rewrite IH; reflexivity]. Qed.

Lemma nat_add_succ_r (m n : nat) : m + S n = S (m + n).
Proof. induction m as [| m IH]; [reflexivity | simpl; rewrite IH; reflexivity]. Qed.

Lemma nat_exists_eq_add_of_le {a b : nat} (h : a <= b) : exists d, b = a + d.
Proof.
  induction h as [| b h [d hd]].
  - exists 0. rewrite nat_add_0_r. reflexivity.
  - exists (S d). rewrite nat_add_succ_r, hd. reflexivity.
Qed.

Lemma nat_le_of_succ_le {a b : nat} (h : S a <= b) : a <= b.
Proof. exact (nat_le_trans _ _ _ (le_S _ _ (le_n a)) h). Qed.

Lemma not_stem_of_leaf : forall s, TLeaf <> TStem s.
Proof. intros s e. discriminate e. Qed.

Lemma not_stem_of_fork (a b : Tree) : forall s, TFork a b <> TStem s.
Proof. intros s e. discriminate e. Qed.

Lemma tree_eq_natToTree_refl (k : nat) : tree_eq_m (natToTree k) (natToTree k) = TLeaf.
Proof. exact (tree_eq_refl (natToTree k)). Qed.

(* ================================================================ *)
(* 1. Disjointness of `tExtTy` from Core Types & Predicates         *)
(* ================================================================ *)


Lemma wait_eq_inv {h1 h2 d1 d2 : Tree}
  (e : TFork (TStem h1) (TFork TLeaf d1) = TFork (TStem h2) (TFork TLeaf d2)) :
  h1 = h2 /\ d1 = d2.
Proof. inversion e. exact (conj eq_refl eq_refl). Qed.

Lemma wait_pair_inv {h a1 b1 a2 b2 : Tree}
  (e : TFork (TStem h) (TFork TLeaf (TFork a1 b1)) = TFork (TStem h) (TFork TLeaf (TFork a2 b2))) :
  a1 = a2 /\ b1 = b2.
Proof. inversion e. exact (conj eq_refl eq_refl). Qed.

Lemma extTy_inj {t1 t2 : nat} {d1 d2 : Tree}
  (h : tExtTy t1 d1 = tExtTy t2 d2) : t1 = t2 /\ d1 = d2.
Proof.
  unfold tExtTy in h. destruct (wait_eq_inv h) as [_ h1]. injection h1 as ht hd.
  split; [exact (natToTree_inj _ _ ht) | exact hd].
Qed.

Lemma extTy_ne_univ (tag : nat) (dat : Tree) (k : nat) : tExtTy tag dat <> tUniv k.
Proof.
  unfold tExtTy, tUniv. intro h. destruct (wait_eq_inv h) as [_ hdat].
  destruct k; discriminate hdat.
Qed.

Lemma extTy_ne_eq (tag : nat) (dat a b : Tree) : tExtTy tag dat <> tEq a b.
Proof.
  unfold tExtTy, tEq. intro h. exact (t_Eq_h_ne_t_Univ_h (eq_sym (proj1 (wait_eq_inv h)))).
Qed.

Lemma extTy_ne_sigma (tag : nat) (dat A F : Tree) : tExtTy tag dat <> tSigma A F.
Proof.
  unfold tExtTy, tSigma. intro h. exact (t_Sigma_h_ne_t_Univ_h (eq_sym (proj1 (wait_eq_inv h)))).
Qed.

Lemma extTy_ne_pi (tag : nat) (dat A F : Tree) : tExtTy tag dat <> tPi A F.
Proof.
  unfold tExtTy, tPi. intro h. exact (t_Pi_h_ne_t_Univ_h (eq_sym (proj1 (wait_eq_inv h)))).
Qed.

Lemma extTy_ne_w (tag : nat) (dat A F : Tree) : tExtTy tag dat <> tW A F.
Proof.
  unfold tExtTy, tW. intro h. exact (t_Univ_h_ne_t_W_h (proj1 (wait_eq_inv h))).
Qed.

Lemma extTy_not_pred (tag : nat) (dat : Tree) : ~ IsPredShape (tExtTy tag dat).
Proof.
  unfold tExtTy, IsPredShape.
  intros [_ [_ [_ [hU _]]]].
  exact (hU (TFork (TStem (natToTree tag)) dat) eq_refl).
Qed.

Lemma extTy_ne_tEmpty (tag : nat) (dat : Tree) : tExtTy tag dat <> tEmpty.
Proof. unfold tExtTy, tEmpty. intro h. discriminate h. Qed.

Lemma extTy_not_tySem (tag : nat) (dat : Tree) {lvl : nat} {P : Tree -> Prop}
  (h : TySem lvl (tExtTy tag dat) P) : False.
Proof.
  remember (tExtTy tag dat) as T eqn:heq.
  induction h as [T0 hP | a b | A F PA Q _ _ _ _ _ | A F PA Q _ _ _ _ _
                 | j hlt | A F PA PB _ _ _ _ _ | T0 P0 P1 _ IH _].
  - subst T0. exact (extTy_not_pred tag dat hP).
  - exact (extTy_ne_eq tag dat a b (eq_sym heq)).
  - exact (extTy_ne_sigma tag dat A F (eq_sym heq)).
  - exact (extTy_ne_pi tag dat A F (eq_sym heq)).
  - exact (extTy_ne_univ tag dat j (eq_sym heq)).
  - exact (extTy_ne_w tag dat A F (eq_sym heq)).
  - exact (IH heq).
Qed.

Lemma extTy_not_BLo {n : nat} (tag : nat) (dat v : Tree)
  (h : BLo n (tExtTy tag dat) v) : False.
Proof.
  destruct n as [| n].
  - destruct h as [lvl [P [hP _]]]. exact (extTy_not_tySem tag dat hP).
  - rewrite BLo_succ in h. destruct h as [hlo | [lvl [P [hP _]]]].
    + unfold tyKind, tExtTy in hlo.
      assert (heq : treeEq KernelTree.t_Univ_h KernelTree.t_Eq_h = false) by exact treeEq_Univ_Eq_false.
      assert (hsig : treeEq KernelTree.t_Univ_h KernelTree.t_Sigma_h = false) by exact treeEq_Univ_Sigma_false.
      assert (hpi : treeEq KernelTree.t_Univ_h KernelTree.t_Pi_h = false) by exact treeEq_Univ_Pi_false.
      assert (hu : treeEq KernelTree.t_Univ_h KernelTree.t_Univ_h = true) by (vm_compute; reflexivity).
      rewrite heq, hsig, hpi, hu in hlo. simpl in hlo. exact hlo.
    + exact (extTy_not_tySem tag dat hP).
Qed.

Lemma tUnit_isPred : IsPredShape tUnit.
Proof.
  unfold IsPredShape, tUnit, KernelTree.t_is_leaf.
  repeat split; intros y he; discriminate he.
Qed.

Lemma tEmpty_isPred : IsPredShape tEmpty.
Proof.
  unfold IsPredShape, tEmpty.
  repeat split; intros y he; discriminate he.
Qed.

Lemma tFn_unit_empty_ne_lem (P : Tree) :
  tFn tUnit tEmpty <> tFn (tFn (tFn P tEmpty) tEmpty) P.
Proof.
  unfold tFn, tPi, tUnit, tEmpty. intro h. pose proof (proj1 (wait_pair_inv h)) as h1. discriminate h1.
Qed.

(* ================================================================ *)
(* 2. `strip_ext_env_m` Congruence with Core Environment Operations *)
(* ================================================================ *)

Strategy 0 [
  env_pruned_m env_lookup_tagged_m env_has_pair_m env_has_eq_m env_has_neq_m
  resolve_head_m check_eq_go_m env_lookup_memo_m m_steps_env_go_m m_steps_env_m
  eval_mach_m eval_goal_m Ty_wait_dat_m Ty_wait_pair_m Ty_univ_level_m
  Ty_is_pred_go_m assume_eq_pair_m Ty_assume_m strip_ext_env_m v_k_shaped_m
].

Inductive IsEnvList : Tree -> Prop :=
  | IEL_Nil  : IsEnvList TLeaf
  | IEL_Cons : forall hd tl, IsEnvList tl -> IsEnvList (TFork hd tl).

Lemma strip_ext_env_leaf : strip_ext_env_m TLeaf = TLeaf.
Proof. reflexivity. Qed.

Lemma strip_ext_env_cons_stem (s d tl : Tree) :
  strip_ext_env_m (TFork (TFork (TStem s) d) tl) = strip_ext_env_m tl.
Proof. reflexivity. Qed.

Lemma strip_ext_env_cons_nonstem {a d tl : Tree} (h : forall s, a <> TStem s) :
  strip_ext_env_m (TFork (TFork a d) tl) = TFork (TFork a d) (strip_ext_env_m tl).
Proof.
  destruct a as [| s | l r]; [reflexivity | exfalso; exact (h s eq_refl) | reflexivity].
Qed.

Lemma strip_ext_env_cons_leaf (tl : Tree) :
  strip_ext_env_m (TFork TLeaf tl) = TFork TLeaf (strip_ext_env_m tl).
Proof. reflexivity. Qed.

Lemma strip_ext_env_cons_hd_stem (c tl : Tree) :
  strip_ext_env_m (TFork (TStem c) tl) = TFork (TStem c) (strip_ext_env_m tl).
Proof. reflexivity. Qed.

Lemma isEnvList_strip {env : Tree} (hl : IsEnvList env) : IsEnvList (strip_ext_env_m env).
Proof.
  induction hl as [| hd tl hl IH].
  - exact IEL_Nil.
  - destruct hd as [| c | a d].
    + exact (IEL_Cons _ _ IH).
    + exact (IEL_Cons _ _ IH).
    + destruct a as [| s | l r]; [exact (IEL_Cons _ _ IH) | exact IH | exact (IEL_Cons _ _ IH)].
Qed.

Lemma env_pruned_strip {env : Tree} (hl : IsEnvList env) :
  env_pruned_m env = env_pruned_m (strip_ext_env_m env).
Proof.
  induction hl as [| hd tl hl IH]; [reflexivity |].
  destruct hd as [| c | a d]; simpl.
  - reflexivity.
  - rewrite IH. reflexivity.
  - destruct a as [| s | l r]; [reflexivity | exact IH | exact IH].
Qed.

Lemma env_lookup_tagged_strip {env : Tree} (tag k : Tree) (hl : IsEnvList env)
  (hns : forall s, tag <> TStem s) :
  env_lookup_tagged_m env tag k = env_lookup_tagged_m (strip_ext_env_m env) tag k.
Proof.
  induction hl as [| hd tl hl IH]; [reflexivity |].
  destruct hd as [| c | a d].
  - simpl. rewrite IH. reflexivity.
  - simpl. rewrite IH. reflexivity.
  - destruct a as [| s | l r].
    + simpl. rewrite IH. reflexivity.
    + change (selT (selT (tree_eq_m (TStem s) tag) (tree_eq_m (pair_fst_m d) k) (TStem TLeaf))
                (TStem (pair_snd_m d)) (env_lookup_tagged_m tl tag k) =
              env_lookup_tagged_m (strip_ext_env_m tl) tag k).
      rewrite (tree_eq_ne (fun e => hns s (eq_sym e))). exact IH.
    + simpl. rewrite IH. reflexivity.
Qed.

Lemma env_has_pair_strip {env : Tree} (tag a b : Tree) (hl : IsEnvList env)
  (hns : forall s, tag <> TStem s) :
  env_has_pair_m env tag a b = env_has_pair_m (strip_ext_env_m env) tag a b.
Proof.
  induction hl as [| hd tl hl IH]; [reflexivity |].
  destruct hd as [| c | u d].
  - simpl. rewrite IH. reflexivity.
  - simpl. rewrite IH. reflexivity.
  - destruct u as [| s | l r].
    + simpl. rewrite IH. reflexivity.
    + change (selT (selT (tree_eq_m (TStem s) tag)
                     (selT (tree_eq_m (pair_fst_m d) a) (tree_eq_m (pair_snd_m d) b) (TStem TLeaf))
                     (TStem TLeaf)) TLeaf (env_has_pair_m tl tag a b) =
              env_has_pair_m (strip_ext_env_m tl) tag a b).
      rewrite (tree_eq_ne (fun e => hns s (eq_sym e))). exact IH.
    + simpl. rewrite IH. reflexivity.
Qed.

Lemma env_has_eq_strip {env : Tree} (a b : Tree) (hl : IsEnvList env) :
  env_has_eq_m env a b = env_has_eq_m (strip_ext_env_m env) a b.
Proof.
  induction hl as [| hd tl hl IH]; [reflexivity |].
  destruct hd as [| c | u d]; [simpl; rewrite IH; reflexivity | simpl; rewrite IH; reflexivity |].
  destruct u as [| s | l r]; [simpl; rewrite IH; reflexivity | simpl; exact IH | simpl; rewrite IH; reflexivity].
Qed.

Lemma env_has_neq_strip {env : Tree} (a b : Tree) (hl : IsEnvList env) :
  env_has_neq_m env a b = env_has_neq_m (strip_ext_env_m env) a b.
Proof.
  induction hl as [| hd tl hl IH]; [reflexivity |].
  destruct hd as [| c | u d]; [simpl; rewrite IH; reflexivity | simpl; rewrite IH; reflexivity |].
  destruct u as [| s | l r]; [simpl; rewrite IH; reflexivity | simpl; exact IH | simpl; rewrite IH; reflexivity].
Qed.

Lemma resolve_head_strip (fuel : Tree) {env : Tree} (v : Tree) (hl : IsEnvList env) :
  resolve_head_m fuel env v = resolve_head_m fuel (strip_ext_env_m env) v.
Proof.
  revert v. induction fuel as [| c IH | l _ r IH]; intro v; [reflexivity | |].
  - cbn [resolve_head_m]. rewrite (env_lookup_tagged_strip N1 _ hl (not_stem_of_fork _ _)).
    destruct (v_is_sym_m v); [| reflexivity | reflexivity].
    destruct (is_stem_m (env_lookup_tagged_m (strip_ext_env_m env) N1 (pair_snd_m v)));
      [exact (IH _) | reflexivity | reflexivity].
  - cbn [resolve_head_m]. rewrite (env_lookup_tagged_strip N1 _ hl (not_stem_of_fork _ _)).
    destruct (v_is_sym_m v); [| reflexivity | reflexivity].
    destruct (is_stem_m (env_lookup_tagged_m (strip_ext_env_m env) N1 (pair_snd_m v)));
      [exact (IH _) | reflexivity | reflexivity].
Qed.

Lemma check_eq_go_strip (fuel : Tree) {env : Tree} (a b : Tree) (hl : IsEnvList env) :
  check_eq_go_m fuel env a b = check_eq_go_m fuel (strip_ext_env_m env) a b.
Proof.
  revert a b. induction fuel as [| c IH | l _ r IH]; intros a b; [reflexivity | |].
  - cbn [check_eq_go_m]. rewrite (resolve_head_strip _ a hl), (resolve_head_strip _ b hl),
      (env_has_eq_strip _ _ hl), (env_has_neq_strip _ _ hl).
    repeat match goal with
    | |- context [check_eq_go_m c env ?x ?y] => rewrite (IH x y)
    end. reflexivity.
  - cbn [check_eq_go_m]. rewrite (resolve_head_strip _ a hl), (resolve_head_strip _ b hl),
      (env_has_eq_strip _ _ hl), (env_has_neq_strip _ _ hl).
    repeat match goal with
    | |- context [check_eq_go_m r env ?x ?y] => rewrite (IH x y)
    end. reflexivity.
Qed.

Lemma env_lookup_memo_strip {cur : Tree} (fl : Tree) {full_env : Tree} (f x : Tree)
  (hlc : IsEnvList cur) (hlf : IsEnvList full_env) :
  env_lookup_memo_m cur fl full_env f x =
  env_lookup_memo_m (strip_ext_env_m cur) fl (strip_ext_env_m full_env) f x.
Proof.
  induction hlc as [| hd tl hlc IH]; [reflexivity |].
  destruct hd as [| c | a b].
  - rewrite strip_ext_env_cons_leaf. exact IH.
  - rewrite strip_ext_env_cons_hd_stem. exact IH.
  - destruct a as [| s | a1 a2].
    + rewrite (strip_ext_env_cons_nonstem not_stem_of_leaf). exact IH.
    + rewrite strip_ext_env_cons_stem. exact IH.
    + rewrite (strip_ext_env_cons_nonstem (not_stem_of_fork a1 a2)).
      change (selT (tree_eq_m (TFork a1 a2) N9)
                (selT (selT (selT (tree_eq_m (pair_fst_m (pair_fst_m b)) f)
                              (tree_eq_m (pair_snd_m (pair_fst_m b)) x) (TStem TLeaf))
                        TLeaf
                        (selT (tree_eq_m (check_eq_go_m fl full_env (pair_fst_m (pair_fst_m b)) f) TLeaf)
                              (tree_eq_m (check_eq_go_m fl full_env (pair_snd_m (pair_fst_m b)) x) TLeaf)
                              (TStem TLeaf)))
                      (TStem (pair_snd_m b))
                      (env_lookup_memo_m tl fl full_env f x))
                (env_lookup_memo_m tl fl full_env f x) =
              selT (tree_eq_m (TFork a1 a2) N9)
                (selT (selT (selT (tree_eq_m (pair_fst_m (pair_fst_m b)) f)
                              (tree_eq_m (pair_snd_m (pair_fst_m b)) x) (TStem TLeaf))
                        TLeaf
                        (selT (tree_eq_m (check_eq_go_m fl (strip_ext_env_m full_env) (pair_fst_m (pair_fst_m b)) f) TLeaf)
                              (tree_eq_m (check_eq_go_m fl (strip_ext_env_m full_env) (pair_snd_m (pair_fst_m b)) x) TLeaf)
                              (TStem TLeaf)))
                      (TStem (pair_snd_m b))
                      (env_lookup_memo_m (strip_ext_env_m tl) fl (strip_ext_env_m full_env) f x))
                (env_lookup_memo_m (strip_ext_env_m tl) fl (strip_ext_env_m full_env) f x)).
      rewrite (check_eq_go_strip fl _ f hlf), (check_eq_go_strip fl _ x hlf), IH.
      reflexivity.
Qed.

Lemma m_step_env_strip {env : Tree} (hl : IsEnvList env) (fl pf m : Tree) :
  m_step_env_m fl env pf m = m_step_env_m fl (strip_ext_env_m env) pf m.
Proof.
  unfold m_step_env_m.
  repeat rewrite (resolve_head_strip _ _ hl).
  repeat rewrite (env_lookup_memo_strip fl _ _ hl hl).
  repeat rewrite (env_has_pair_strip N3 _ _ hl (not_stem_of_fork _ _)).
  repeat rewrite (check_eq_go_strip _ _ _ hl).
  reflexivity.
Qed.

Lemma m_steps_env_go_strip (n : Tree) {env : Tree} (hl : IsEnvList env) (fl pf m : Tree) :
  m_steps_env_go_m n fl env pf m = m_steps_env_go_m n fl (strip_ext_env_m env) pf m.
Proof.
  revert m. induction n as [| n1 IH | l _ n1 IH]; intro m; [reflexivity | |].
  - cbn [m_steps_env_go_m]. rewrite (m_step_env_strip hl), IH. reflexivity.
  - cbn [m_steps_env_go_m]. rewrite (m_step_env_strip hl), IH. reflexivity.
Qed.

Lemma eval_mach_strip {env : Tree} (hl : IsEnvList env) (fl steps m : Tree) :
  eval_mach_m fl env steps m = eval_mach_m fl (strip_ext_env_m env) steps m.
Proof.
  unfold eval_mach_m, m_steps_env_m.
  rewrite (m_steps_env_go_strip _ hl).
  repeat rewrite (resolve_head_strip _ _ hl).
  reflexivity.
Qed.

Lemma eval_goal_strip {env : Tree} (hl : IsEnvList env) (fl goal steps : Tree) :
  eval_goal_m fl env goal steps = eval_goal_m fl (strip_ext_env_m env) goal steps.
Proof.
  unfold eval_goal_m. repeat rewrite (eval_mach_strip hl). reflexivity.
Qed.

Lemma Ty_wait_dat_strip {env : Tree} (hl : IsEnvList env) (tv : Tree) :
  Ty_wait_dat_m env tv = Ty_wait_dat_m (strip_ext_env_m env) tv.
Proof. unfold Ty_wait_dat_m. exact (resolve_head_strip _ _ hl). Qed.

Lemma Ty_wait_pair_strip {env : Tree} (hl : IsEnvList env) (h tv : Tree) :
  Ty_wait_pair_m env h tv = Ty_wait_pair_m (strip_ext_env_m env) h tv.
Proof. unfold Ty_wait_pair_m. rewrite (Ty_wait_dat_strip hl). reflexivity. Qed.

Lemma Ty_univ_level_strip {env : Tree} (hl : IsEnvList env) (tv : Tree) :
  Ty_univ_level_m env tv = Ty_univ_level_m (strip_ext_env_m env) tv.
Proof. unfold Ty_univ_level_m. rewrite (Ty_wait_dat_strip hl). reflexivity. Qed.

Lemma strip_ext_env_assume_eq_pair {env : Tree} (hl : IsEnvList env) (a b : Tree) :
  strip_ext_env_m (assume_eq_pair_m env a b) = assume_eq_pair_m (strip_ext_env_m env) a b.
Proof.
  unfold assume_eq_pair_m.
  rewrite (resolve_head_strip _ a hl), (resolve_head_strip _ b hl), (check_eq_go_strip _ _ _ hl).
  refine (selT_congr (fun _ => strip_ext_env_cons_nonstem not_stem_of_leaf) (fun _ => _)).
  refine (selT_congr (fun _ => eq_refl) (fun _ => _)).
  refine (selT_congr (fun _ => selT_congr
    (fun _ => eq_trans (strip_ext_env_cons_nonstem (not_stem_of_fork _ _))
                       (f_equal (TFork _) (strip_ext_env_cons_nonstem (not_stem_of_fork _ _))))
    (fun _ => strip_ext_env_cons_nonstem (not_stem_of_fork _ _))) (fun _ => _)).
  exact (selT_congr (fun _ => selT_congr
    (fun _ => eq_trans (strip_ext_env_cons_nonstem (not_stem_of_fork _ _))
                       (f_equal (TFork _) (strip_ext_env_cons_nonstem (not_stem_of_fork _ _))))
    (fun _ => strip_ext_env_cons_nonstem (not_stem_of_fork _ _)))
    (fun _ => strip_ext_env_cons_nonstem (not_stem_of_fork _ _))).
Qed.

Lemma isEnvList_assume_eq_pair {env : Tree} (hl : IsEnvList env) (a b : Tree) :
  IsEnvList (assume_eq_pair_m env a b).
Proof.
  unfold assume_eq_pair_m.
  refine (selT_ind (P := IsEnvList) (fun _ => IEL_Cons _ _ hl) (fun _ => _)).
  refine (selT_ind (P := IsEnvList) (fun _ => hl) (fun _ => _)).
  refine (selT_ind (P := IsEnvList) (fun _ => selT_ind (P := IsEnvList) (fun _ => IEL_Cons _ _ (IEL_Cons _ _ hl)) (fun _ => IEL_Cons _ _ hl)) (fun _ => _)).
  exact (selT_ind (P := IsEnvList) (fun _ => selT_ind (P := IsEnvList) (fun _ => IEL_Cons _ _ (IEL_Cons _ _ hl)) (fun _ => IEL_Cons _ _ hl)) (fun _ => IEL_Cons _ _ hl)).
Qed.

Lemma isEnvList_Ty_assume {env : Tree} (hl : IsEnvList env) (tv u : Tree) :
  IsEnvList (Ty_assume_m env tv u).
Proof.
  unfold Ty_assume_m.
  refine (selT_ind (P := IsEnvList) (fun _ => hl) (fun _ => _)).
  refine (selT_ind (P := IsEnvList) (fun _ => selT_ind (P := IsEnvList) (fun _ => IEL_Cons _ _ hl) (fun _ => hl)) (fun _ => _)).
  refine (selT_ind (P := IsEnvList) (fun _ => IEL_Cons _ _ (isEnvList_assume_eq_pair hl _ _)) (fun _ => _)).
  refine (selT_ind (P := IsEnvList) (fun _ => IEL_Cons _ _ hl) (fun _ => _)).
  refine (selT_ind (P := IsEnvList) (fun _ => IEL_Cons _ _ hl) (fun _ => _)).
  refine (selT_ind (P := IsEnvList) (fun _ => IEL_Cons _ _ hl) (fun _ => _)).
  refine (selT_ind (P := IsEnvList) (fun _ => IEL_Cons _ _ hl) (fun _ => _)).
  exact (selT_ind (P := IsEnvList)
    (fun _ => selT_ind (P := IsEnvList) (fun _ => IEL_Cons _ _ hl)
      (fun _ => selT_ind (P := IsEnvList) (fun _ => hl) (fun _ => IEL_Cons _ _ hl)))
    (fun _ => hl)).
Qed.

Lemma Ty_assume_strip {env : Tree} (hl : IsEnvList env) (tv u : Tree) :
  strip_ext_env_m (Ty_assume_m env tv u) = Ty_assume_m (strip_ext_env_m env) tv u.
Proof.
  unfold Ty_assume_m.
  rewrite (env_pruned_strip hl), (resolve_head_strip _ tv hl).
  generalize (resolve_head_m (natToTree 16) (strip_ext_env_m env) tv). intro r.
  rewrite (env_lookup_tagged_strip N7 _ hl (not_stem_of_fork _ _)),
          (Ty_wait_pair_strip hl KernelTree.t_Eq_h r),
          (Ty_wait_pair_strip hl KernelTree.t_Sigma_h r),
          (Ty_wait_pair_strip hl KernelTree.t_Pi_h r),
          (Ty_univ_level_strip hl r),
          (Ty_wait_pair_strip hl KernelTree.t_W_h r).
  refine (selT_congr (fun _ => eq_refl) (fun _ => _)).
  refine (selT_congr (fun _ => selT_congr (fun _ => strip_ext_env_cons_nonstem (not_stem_of_fork _ _)) (fun _ => eq_refl)) (fun _ => _)).
  refine (selT_congr (fun _ => eq_trans (strip_ext_env_cons_nonstem (not_stem_of_fork _ _))
                                        (f_equal (TFork _) (strip_ext_env_assume_eq_pair hl _ _))) (fun _ => _)).
  refine (selT_congr (fun _ => strip_ext_env_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  refine (selT_congr (fun _ => strip_ext_env_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  refine (selT_congr (fun _ => strip_ext_env_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  refine (selT_congr (fun _ => strip_ext_env_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  exact (selT_congr
    (fun _ => selT_congr (fun _ => strip_ext_env_cons_nonstem not_stem_of_leaf)
      (fun _ => selT_congr (fun _ => eq_refl) (fun _ => strip_ext_env_cons_nonstem (not_stem_of_fork _ _))))
    (fun _ => eq_refl)).
Qed.

Lemma env_pruned_nil : env_pruned_m TLeaf = TStem TLeaf.
Proof. reflexivity. Qed.

Lemma env_has_pair_nil (t u v : Tree) : env_has_pair_m TLeaf t u v = TStem TLeaf.
Proof. reflexivity. Qed.

Lemma env_lookup_tagged_nil (t u : Tree) : env_lookup_tagged_m TLeaf t u = TLeaf.
Proof. reflexivity. Qed.

Lemma env_has_pair_cons_fork (a b1 b2 tl t u v : Tree) :
  env_has_pair_m (TFork (TFork a (TFork b1 b2)) tl) t u v =
  selT (selT (tree_eq_m a t) (selT (tree_eq_m b1 u) (tree_eq_m b2 v) (TStem TLeaf)) (TStem TLeaf))
    TLeaf (env_has_pair_m tl t u v).
Proof. reflexivity. Qed.

Lemma env_lookup_tagged_cons_fork (a b1 b2 tl t u : Tree) :
  env_lookup_tagged_m (TFork (TFork a (TFork b1 b2)) tl) t u =
  selT (selT (tree_eq_m a t) (tree_eq_m b1 u) (TStem TLeaf))
    (TStem b2) (env_lookup_tagged_m tl t u).
Proof. reflexivity. Qed.

Lemma env_has_pair_stem_cons_nonstem {s a b tl u v : Tree} (hns : forall s', a <> TStem s') :
  env_has_pair_m (TFork (TFork a b) tl) (TStem s) u v = env_has_pair_m tl (TStem s) u v.
Proof.
  cbn [env_has_pair_m is_fork_m pair_fst_m pair_snd_m triT].
  rewrite (tree_eq_ne (hns s)). reflexivity.
Qed.

Lemma env_lookup_stem_cons_nonstem {s a b tl u : Tree} (hns : forall s', a <> TStem s') :
  env_lookup_tagged_m (TFork (TFork a b) tl) (TStem s) u = env_lookup_tagged_m tl (TStem s) u.
Proof.
  cbn [env_lookup_tagged_m is_fork_m pair_fst_m pair_snd_m triT].
  rewrite (tree_eq_ne (hns s)). reflexivity.
Qed.

Lemma eval_goal_done_2 (T v : Tree) :
  eval_goal_m (natToTree 1) TLeaf
    (TFork (TFork TLeaf (TStem T)) (TFork TLeaf (TStem v))) (natToTree 2) =
  TStem (TFork (TStem T) (TStem v)).
Proof.
  change (eval_goal_m (natToTree 1) TLeaf
    (TFork (TFork TLeaf (TStem T)) (TFork TLeaf (TStem v))) (natToTree 2))
    with (TStem (TFork (TStem T) (TStem v))).
  reflexivity.
Qed.

Lemma check_eq_go_refl_1 (v : Tree) :
  check_eq_go_m (natToTree 1) TLeaf (TStem v) (TStem v) = TLeaf.
Proof.
  cbn [check_eq_go_m natToTree resolve_head_m v_is_sym_m is_fork_m pair_fst_m pair_snd_m triT selT].
  rewrite tree_eq_refl. reflexivity.
Qed.

Lemma Ty_univ_level_conc_0 :
  Ty_univ_level_m TLeaf (TStem (tUniv 0)) = TStem TLeaf.
Proof. vm_compute. reflexivity. Qed.

Lemma Ty_is_pred_tEmpty : Ty_is_pred_m (TStem tEmpty) = TLeaf.
Proof. reflexivity. Qed.

Lemma Ty_wait_dat_conc (h d : Tree) :
  Ty_wait_dat_m TLeaf (TStem (TFork (TStem h) (TFork TLeaf d))) = TStem d.
Proof. reflexivity. Qed.

Lemma v_k_shaped_conc (d : Tree) :
  v_k_shaped_m (TStem (TFork TLeaf d)) = TLeaf.
Proof. reflexivity. Qed.

Strategy opaque [
  resolve_head_m check_eq_go_m m_steps_env_go_m m_steps_env_m eval_mach_m eval_goal_m
  Ty_wait_dat_m Ty_wait_pair_m Ty_univ_level_m Ty_is_pred_go_m v_k_shaped_m
  env_lookup_tagged_m env_has_pair_m env_has_eq_m env_has_neq_m env_pruned_m
  env_lookup_memo_m strip_ext_env_m
].

(* ================================================================ *)
(* 3. `H_FULL_m` Soundness & `run_full_m` Equivalence               *)
(* ================================================================ *)

Lemma H_FULL_m_sound : SoundHandler H_FULL_m.
Proof.
  exact (dispatch_h_sound Ops_pure_step_sound
    (dispatch_h_sound Ops_pi_step_sound
      (dispatch_h_sound Ops_univ_step_sound
        (dispatch_h_sound Ops_ind_step_sound
          (dispatch_h_sound Ops_w_step_sound h_fail_sound))))).
Qed.

Lemma Ops_w_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  Ops_w_step_m g1 m1 fr = TLeaf -> Ops_w_step_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold Ops_w_step_m in h |- *.
  sel_hyp h hfk h0; [| discriminate h0]. rewrite hfk.
  sel_hyp h0 t0 hr.
  - (* Check *)
    rewrite t0. sel_hyp hr hdg hb; [| discriminate hb]. rewrite hdg.
    sel_hyp hb hw hW.
    + rewrite hw. sel_hyp hW hvf hW1.
      * rewrite hvf. destruct (and_inv hW1) as [c1 c2].
        rewrite (Ops_call_k_mono (g2 := g2) hle c1). cbn [selT].
        sel_hyp c2 hba c2'; [rewrite hba; exact (Ops_call_k_mono (g2 := g2) hle c2') | discriminate c2'].
      * rewrite (selT_ne hvf).
        sel_hyp hW1 hsym hW2; [rewrite hsym | discriminate hW2].
        sel_hyp hW2 hhit hW3; [rewrite hhit | discriminate hW3].
        sel_hyp hW3 heqA hW4; [rewrite heqA | discriminate hW4].
        sel_hyp hW4 heqB hW5; [rewrite heqB | discriminate hW5].
        sel_hyp hW5 hpf hW6; [rewrite hpf | discriminate hW6].
        sel_hyp hW6 hg0 hW6b; [rewrite (hle _ hg0); reflexivity |].
        sel_hyp hW6b hg1 hg2; [apply selT_or_right; rewrite (hle _ hg1); reflexivity |].
        apply selT_or_right; apply selT_or_right; exact (hle _ hg2).
    + rewrite (selT_ne hw). sel_hyp hW hfix hWrec.
      * rewrite hfix. sel_hyp hWrec hpi hWrec2; [rewrite hpi | discriminate hWrec2].
        sel_hyp hWrec2 hw2 hck; [rewrite hw2; exact (Ops_call_k_mono (g2 := g2) hle hck) | discriminate hck].
      * rewrite (selT_ne hfix). exact (Ops_univ_of_mono hle hWrec).
  - rewrite (selT_ne t0). sel_hyp hr t2 h2.
    + (* Unpack / SplitW *)
      rewrite t2. sel_hyp h2 hhit hck; [rewrite hhit; exact (Ops_call_k_mono (g2 := g2) hle hck) | discriminate hck].
    + rewrite (selT_ne t2). sel_hyp h2 t1 happ; [| discriminate happ].
      (* App / AppWIH or WChild *)
      rewrite t1. sel_hyp happ hhit hbody.
      * rewrite hhit. sel_hyp hbody hsym hb1; [rewrite hsym | discriminate hb1].
        sel_hyp hb1 hnat hb2; [rewrite hnat | discriminate hb2].
        sel_hyp hb2 hlt hb3; [rewrite hlt | discriminate hb3].
        sel_hyp hb3 hdesc hcf; [rewrite hdesc; exact (Ops_fn_call_mono hle hcf) | discriminate hcf].
      * rewrite (selT_ne hhit). sel_hyp hbody hsym h1a; [rewrite hsym | discriminate h1a].
        sel_hyp h1a hwf h1b; [rewrite hwf | discriminate h1b].
        sel_hyp h1b hhit2 h2a; [rewrite hhit2 | discriminate h2a].
        sel_hyp h2a hb1 h3a; [rewrite hb1 | discriminate h3a].
        sel_hyp h3a hgoB hck; [rewrite (hle _ hgoB); exact (Ops_call_k_mono (g2 := g2) hle hck) | discriminate hck].
Qed.

Lemma H_FULL_self_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  H_FULL_m g1 m1 fr = TLeaf -> H_FULL_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold H_FULL_m in h |- *.
  sel_hyp h c1 r1; [rewrite c1; exact (Ops_pure_step_mono hle _ r1) | rewrite (selT_ne c1)].
  sel_hyp r1 c2 r2; [rewrite c2; exact (Ops_pi_step_mono hle _ r2) | rewrite (selT_ne c2)].
  sel_hyp r2 c3 r3; [rewrite c3; exact (Ops_univ_step_mono hle _ r3) | rewrite (selT_ne c3)].
  sel_hyp r3 c4 r4; [rewrite c4; exact (Ops_ind_step_mono hle _ r4) | rewrite (selT_ne c4)].
  sel_hyp r4 c5 r5; [rewrite c5; exact (Ops_w_step_mono hle _ r5) | discriminate r5].
Qed.

Lemma eff_le_run_full (fuel : Tree) :
  GoLe (eff_engine_m KernelTree.t_H_FULL H_FULL_c1 H_FULL_m fuel) (run_full_m fuel).
Proof.
  induction fuel as [| f1 IH | l _ f1 IH]; intros req h; [discriminate h | |].
  - simpl in h |- *.
    sel_hyp h hp h1; [rewrite hp; exact h1 | rewrite (selT_ne hp)].
    sel_hyp h1 ho h2; [rewrite ho; exact (H_FULL_self_mono IH _ h2) | discriminate h2].
  - simpl in h |- *.
    sel_hyp h hp h1; [rewrite hp; exact h1 | rewrite (selT_ne hp)].
    sel_hyp h1 ho h2; [rewrite ho; exact (H_FULL_self_mono IH _ h2) | discriminate h2].
Qed.

Lemma run_full_goOk (fuel : Tree) : GoOk (flen fuel) (run_full_m fuel).
Proof.
  induction fuel as [| f1 IH | l _ f1 IH]; intros rho env goal pf h M_T M_v hE hST hSv;
    [discriminate h | |];
    (simpl in h; cbn_p_in h;
     sel_hyp h hp h1; [exfalso; exact (env_not_pruned hE hp) |];
     sel_hyp h1 ho h2; [| discriminate h2];
     exact (H_FULL_m_sound (flen f1) (S (flen f1)) (run_full_c1 f1) (run_full_m f1) f1 rho env goal _ _
       (nat_lt_succ_self _) IH h2 M_T M_v hE hST hSv)).
Qed.

(* ================================================================ *)
(* 4. Extension Semantic Element Relation, `ExtEnvSat`, Engine      *)
(* ================================================================ *)

Definition BaseElem (U : Tree -> Tree -> Prop) (allowLem : Prop) (N : nat) (T v : Tree) : Prop :=
  BLo (S N) T v \/
  U T v \/
  (allowLem /\ exists P, IPropSem P /\ T = tFn (tFn (tFn P tEmpty) tEmpty) P /\ v = tLemWitness).

Inductive ExtElem (U : Tree -> Tree -> Prop) (allowLem : Prop) (N : nat) : Tree -> Tree -> Prop :=
  | EE_Base   : forall T v, BaseElem U allowLem N T v -> ExtElem U allowLem N T v
  | EE_PiUniv : forall A F v,
      (exists tag dat, A = tExtTy tag dat) ->
      (forall a, U A a -> exists B, EvalsTo F a B) ->
      (forall a, U A a -> exists y, EvalsTo v a y) ->
      (forall a B y, U A a -> EvalsTo F a B -> EvalsTo v a y -> ExtElem U allowLem N B y) ->
      ExtElem U allowLem N (tPi A F) v
  | EE_PiAbs  : forall A F v,
      (forall a, BaseElem U allowLem N A a -> exists B, EvalsTo F a B) ->
      (forall a, BaseElem U allowLem N A a -> exists y, EvalsTo v a y) ->
      (forall a B y, BaseElem U allowLem N A a -> EvalsTo F a B -> EvalsTo v a y -> ExtElem U allowLem N B y) ->
      ExtElem U allowLem N (tPi A F) v.

Lemma extElem_extTy_inv {U : Tree -> Tree -> Prop} {allowLem : Prop} {N tag : nat} {dat v : Tree}
  (h : ExtElem U allowLem N (tExtTy tag dat) v) : U (tExtTy tag dat) v.
Proof.
  remember (tExtTy tag dat) as T eqn:heq.
  destruct h as [T v hb | A F v _ _ _ _ | A F v _ _ _].
  - subst T. destruct hb as [hlo | [hu | [_ [P [_ [he _]]]]]].
    + exfalso. exact (extTy_not_BLo tag dat v hlo).
    + exact hu.
    + exfalso. exact (extTy_ne_pi tag dat _ _ he).
  - exfalso. exact (extTy_ne_pi tag dat A F (eq_sym heq)).
  - exfalso. exact (extTy_ne_pi tag dat A F (eq_sym heq)).
Qed.

Lemma extElem_semInhabits {U : Tree -> Tree -> Prop} {N : nat}
  (hU_ext : forall T v, U T v -> exists tag dat, T = tExtTy tag dat)
  {T v : Tree} (h : ExtElem U False N T v) : SemInhabits T v.
Proof.
  induction h as [T v hb | A F v hA _ _ _ | A F v hFtot hvtot hfn IH].
  - intros lvl P hP.
    destruct hb as [hlo | [hu | [hf _]]].
    + exact (proj1 (bridge (S N) lvl T P hP v) hlo).
    + destruct (hU_ext T v hu) as [tag [dat he]]. subst T.
      exfalso. exact (extTy_not_tySem tag dat hP).
    + exfalso. exact hf.
  - intros lvl P hP.
    destruct hA as [tag [dat he]]. subst A.
    remember (tPi (tExtTy tag dat) F) as T0 eqn:heq.
    induction hP as [T1 hpr | a b | A1 F1 PA Q _ _ _ _ _ | A1 F1 PA Q hPA _ _ _ _
                    | j _ | A1 F1 PA PB _ _ _ _ _ | T1 P0 P1 _ IHP hext].
    + subst T1. unfold tPi, IsPredShape in hpr.
      destruct hpr as [_ [_ [hpi _]]]. exfalso. exact (hpi _ eq_refl).
    + unfold tPi, tEq in heq. exfalso. exact (t_Eq_h_ne_t_Pi_h (proj1 (wait_eq_inv heq))).
    + unfold tPi, tSigma in heq. exfalso. exact (t_Sigma_h_ne_t_Pi_h (proj1 (wait_eq_inv heq))).
    + unfold tPi in heq. destruct (wait_pair_inv heq) as [h1 _]. subst A1.
      exfalso. exact (extTy_not_tySem tag dat hPA).
    + unfold tPi, tUniv in heq. exfalso. exact (t_Pi_h_ne_t_Univ_h (eq_sym (proj1 (wait_eq_inv heq)))).
    + unfold tPi, tW in heq. exfalso. exact (t_Pi_h_ne_t_W_h (eq_sym (proj1 (wait_eq_inv heq)))).
    + exact (proj1 (hext v) (IHP heq)).
  - intros lvl P hP.
    remember (tPi A F) as T0 eqn:heq.
    induction hP as [T1 hpr | a b | A1 F1 PA Q _ _ _ _ _ | A1 F1 PA Q hPA _ htot hQ _
                    | j _ | A1 F1 PA PB _ _ _ _ _ | T1 P0 P1 _ IHP hext].
    + subst T1. unfold tPi, IsPredShape in hpr.
      destruct hpr as [_ [_ [hpi _]]]. exfalso. exact (hpi _ eq_refl).
    + unfold tPi, tEq in heq. exfalso. exact (t_Eq_h_ne_t_Pi_h (proj1 (wait_eq_inv heq))).
    + unfold tPi, tSigma in heq. exfalso. exact (t_Sigma_h_ne_t_Pi_h (proj1 (wait_eq_inv heq))).
    + unfold tPi in heq. destruct (wait_pair_inv heq) as [h1 h2]. subst A1 F1.
      intros a ha.
      assert (hba : BaseElem U False N A a).
      { left. rewrite BLo_succ. right. exists lvl, PA. exact (conj hPA ha). }
      destruct (hFtot a hba) as [B hFB].
      destruct (hvtot a hba) as [y hvy].
      exists y. split; [exact hvy |].
      exact (IH a B y hba hFB hvy lvl (Q a) (hQ a B ha hFB)).
    + unfold tPi, tUniv in heq. exfalso. exact (t_Pi_h_ne_t_Univ_h (eq_sym (proj1 (wait_eq_inv heq)))).
    + unfold tPi, tW in heq. exfalso. exact (t_Pi_h_ne_t_W_h (eq_sym (proj1 (wait_eq_inv heq)))).
    + exact (proj1 (hext v) (IHP heq)).
Qed.

Lemma extElem_no_empty {U : Tree -> Tree -> Prop} {allowLem : Prop} {N : nat}
  (hU_ext : forall T v, U T v -> exists tag dat, T = tExtTy tag dat)
  {v : Tree} (h : ExtElem U allowLem N tEmpty v) : False.
Proof.
  remember tEmpty as T eqn:heq.
  destruct h as [T v hb | A F v _ _ _ _ | A F v _ _ _].
  - subst T. destruct hb as [hlo | [hu | [_ [P [_ [he _]]]]]].
    + exact (K_eval_false_absurd (proj1 (bridge (S N) 0 tEmpty _ tEmpty_tySem v) hlo)).
    + destruct (hU_ext tEmpty v hu) as [tag [dat he]]. exact (extTy_ne_tEmpty tag dat (eq_sym he)).
    + discriminate he.
  - discriminate heq.
  - discriminate heq.
Qed.

Lemma extElem_no_unit_to_empty {U : Tree -> Tree -> Prop} {allowLem : Prop} {N : nat}
  (hU_ext : forall T v, U T v -> exists tag dat, T = tExtTy tag dat)
  {f : Tree} (h : ExtElem U allowLem N (tFn tUnit tEmpty) f) : False.
Proof.
  remember (tFn tUnit tEmpty) as T eqn:heq.
  destruct h as [T v hb | A F v hA _ _ _ | A F v _ hvtot hfn].
  - subst T. destruct hb as [hlo | [hu | [_ [P [_ [he _]]]]]].
    + assert (hTy : TySem 0 (tFn tUnit tEmpty)
          (fun g => forall a, EvalsTo tUnit a tTrue -> exists y, EvalsTo g a y /\ EvalsTo tEmpty y tTrue)).
      { refine (TyPi _ 0 tUnit (TFork TLeaf tEmpty) _ (fun _ y => EvalsTo tEmpty y tTrue)
          tUnit_tySem (fun a _ => ex_intro _ tEmpty (evals_K tEmpty a)) _).
        intros a B _ he. rewrite (evalsTo_det _ _ _ _ he (evals_K tEmpty a)). exact tEmpty_tySem. }
      pose proof (proj1 (bridge (S N) 0 _ _ hTy v) hlo) as hf.
      destruct (hf TLeaf (is_leaf_l1 TLeaf)) as [y [_ hy]].
      exact (K_eval_false_absurd hy).
    + destruct (hU_ext _ v hu) as [tag [dat he]]. exact (extTy_ne_pi tag dat _ _ (eq_sym he)).
    + exact (tFn_unit_empty_ne_lem P he).
  - unfold tFn, tPi in heq. destruct (wait_pair_inv heq) as [h1 _]. subst A.
    destruct hA as [tag [dat he]]. exact (extTy_not_pred tag dat (eq_ind _ IsPredShape tUnit_isPred _ he)).
  - unfold tFn, tPi in heq. destruct (wait_pair_inv heq) as [h1 h2]. subst A F.
    assert (hu : BaseElem U allowLem N tUnit TLeaf).
    { left. rewrite BLo_succ. right. exists 0, (fun a => EvalsTo tUnit a tTrue).
      exact (conj tUnit_tySem (is_leaf_l1 TLeaf)). }
    destruct (hvtot TLeaf hu) as [y hvy].
    exact (extElem_no_empty hU_ext (hfn TLeaf tEmpty y hu (evals_K tEmpty TLeaf) hvy)).
Qed.

Lemma extElem_no_false_eq {U : Tree -> Tree -> Prop} {allowLem : Prop} {N : nat}
  (hU_ext : forall T v, U T v -> exists tag dat, T = tExtTy tag dat)
  {v : Tree} (h : ExtElem U allowLem N (tEq (natToTree 0) (natToTree 1)) v) : False.
Proof.
  remember (tEq (natToTree 0) (natToTree 1)) as T eqn:heq.
  destruct h as [T v hb | A F v _ _ _ _ | A F v _ _ _].
  - subst T. destruct hb as [hlo | [hu | [_ [P [_ [he _]]]]]].
    + pose proof (proj1 (bridge (S N) 0 _ _ (TyEq (IsTyUpto 0) 0 (natToTree 0) (natToTree 1)) v) hlo) as [_ heq01].
      discriminate heq01.
    + destruct (hU_ext _ v hu) as [tag [dat he]]. exact (extTy_ne_eq tag dat _ _ (eq_sym he)).
    + unfold tFn, tPi, tEq in he. exact (t_Eq_h_ne_t_Pi_h (proj1 (wait_eq_inv he))).
  - unfold tPi, tEq in heq. exact (t_Eq_h_ne_t_Pi_h (eq_sym (proj1 (wait_eq_inv heq)))).
  - unfold tPi, tEq in heq. exact (t_Eq_h_ne_t_Pi_h (eq_sym (proj1 (wait_eq_inv heq)))).
Qed.

Record ExtEnvSat (U : Tree -> Tree -> Prop) (allowLem : Prop) (rho : list Tree) (N : nat) (env : Tree) : Prop := mkExtEnvSat {
  ees_list : IsEnvList env;
  ees_core : EnvSat rho N (strip_ext_env_m env);
  ees_univ : forall u U_v, env_has_pair_m env (TStem TLeaf) u U_v = TLeaf ->
      exists tU TU, symAt rho u = Some tU /\ Den rho U_v TU /\ U TU tU;
  ees_abs  : forall u x, env_has_pair_m env (TStem N1) u x = TLeaf ->
      exists tu tx, symAt rho u = Some tu /\ symAt rho x = Some tx /\ BaseElem U allowLem N tx tu;
  ees_u_in : forall u U_v, env_lookup_tagged_m env (TStem TLeaf) u = TStem U_v ->
      exists tU TU, symAt rho u = Some tU /\ Den rho U_v TU /\ U TU tU
}.

Lemma extEnvSat_nil {U allowLem rho N} : ExtEnvSat U allowLem rho N TLeaf.
Proof.
  refine (mkExtEnvSat _ _ _ _ _ IEL_Nil _ _ _ _).
  - rewrite strip_ext_env_leaf. exact (ESNil rho).
  - intros u v h. rewrite env_has_pair_nil in h. discriminate h.
  - intros u v h. rewrite env_has_pair_nil in h. discriminate h.
  - intros u v h. rewrite env_lookup_tagged_nil in h. discriminate h.
Qed.

Lemma extEnvSat_ext {U allowLem rho rho' N env} (he : Ext rho rho') (hE : ExtEnvSat U allowLem rho N env) :
  ExtEnvSat U allowLem rho' N env.
Proof.
  refine (mkExtEnvSat _ _ _ _ _ (ees_list _ _ _ _ _ hE) (envSat_ext he (ees_core _ _ _ _ _ hE)) _ _ _).
  - intros u U_v hp. destruct (ees_univ _ _ _ _ _ hE u U_v hp) as [tU [TU [hu [hUv hU]]]].
    exists tU, TU. exact (conj (symAt_ext he hu) (conj (den_ext he hUv) hU)).
  - intros u x hp. destruct (ees_abs _ _ _ _ _ hE u x hp) as [tu [tx [hu [hx hb]]]].
    exists tu, tx. exact (conj (symAt_ext he hu) (conj (symAt_ext he hx) hb)).
  - intros u U_v hp. destruct (ees_u_in _ _ _ _ _ hE u U_v hp) as [tU [TU [hu [hUv hU]]]].
    exists tU, TU. exact (conj (symAt_ext he hu) (conj (den_ext he hUv) hU)).
Qed.

Lemma extEnvSat_cons_univ {U allowLem rho N env u U_v tU TU}
  (hE : ExtEnvSat U allowLem rho N env)
  (hu : symAt rho u = Some tU) (hUv : Den rho U_v TU) (hU : U TU tU) :
  ExtEnvSat U allowLem rho N (TFork (TFork (TStem TLeaf) (TFork u U_v)) env).
Proof.
  refine (mkExtEnvSat _ _ _ _ _ (IEL_Cons _ _ (ees_list _ _ _ _ _ hE)) _ _ _ _).
  - rewrite strip_ext_env_cons_stem. exact (ees_core _ _ _ _ _ hE).
  - intros u' U_v' hp.
    rewrite env_has_pair_cons_fork, tree_eq_refl in hp. cbn [selT] in hp.
    sel_hyp hp heq htl.
    + destruct (and_inv heq) as [e1 e2].
      rewrite (tree_eq_inv _ _ e1) in hu. rewrite (tree_eq_inv _ _ e2) in hUv.
      exists tU, TU. exact (conj hu (conj hUv hU)).
    + exact (ees_univ _ _ _ _ _ hE u' U_v' htl).
  - intros u' x' hp.
    rewrite env_has_pair_cons_fork in hp.
    cbn [tree_eq_m selT] in hp.
    exact (ees_abs _ _ _ _ _ hE u' x' hp).
  - intros u' U_v' hp.
    rewrite env_lookup_tagged_cons_fork, tree_eq_refl in hp. cbn [selT] in hp.
    sel_hyp hp heq hst.
    + rewrite (tree_eq_inv _ _ heq) in hu. injection hst as ->.
      exists tU, TU. exact (conj hu (conj hUv hU)).
    + exact (ees_u_in _ _ _ _ _ hE u' U_v' hst).
Qed.

Lemma extEnvSat_cons_abs {U allowLem rho N env u x tu tx}
  (hE : ExtEnvSat U allowLem rho N env)
  (hu : symAt rho u = Some tu) (hx : symAt rho x = Some tx) (hb : BaseElem U allowLem N tx tu) :
  ExtEnvSat U allowLem rho N (TFork (TFork (TStem N1) (TFork u x)) env).
Proof.
  refine (mkExtEnvSat _ _ _ _ _ (IEL_Cons _ _ (ees_list _ _ _ _ _ hE)) _ _ _ _).
  - rewrite strip_ext_env_cons_stem. exact (ees_core _ _ _ _ _ hE).
  - intros u' U_v' hp.
    rewrite env_has_pair_cons_fork in hp.
    cbn [tree_eq_m selT] in hp.
    exact (ees_univ _ _ _ _ _ hE u' U_v' hp).
  - intros u' x' hp.
    rewrite env_has_pair_cons_fork, tree_eq_refl in hp. cbn [selT] in hp.
    sel_hyp hp heq htl.
    + destruct (and_inv heq) as [e1 e2].
      rewrite (tree_eq_inv _ _ e1) in hu. rewrite (tree_eq_inv _ _ e2) in hx.
      exists tu, tx. exact (conj hu (conj hx hb)).
    + exact (ees_abs _ _ _ _ _ hE u' x' htl).
  - intros u' U_v' hp.
    rewrite env_lookup_tagged_cons_fork in hp.
    cbn [tree_eq_m selT] in hp.
    exact (ees_u_in _ _ _ _ _ hE u' U_v' hp).
Qed.

Lemma env_has_pair_stem_assume_eq_pair {s env a b u v : Tree} :
  env_has_pair_m (assume_eq_pair_m env a b) (TStem s) u v = env_has_pair_m env (TStem s) u v.
Proof.
  set (P := fun x => env_has_pair_m x (TStem s) u v = env_has_pair_m env (TStem s) u v).
  unfold assume_eq_pair_m.
  refine (selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem not_stem_of_leaf) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => eq_refl) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => selT_ind (P := P)
    (fun _ => eq_trans (env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _))
                       (env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)))
    (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _))) (fun _ => _)).
  exact (selT_ind (P := P) (fun _ => selT_ind (P := P)
    (fun _ => eq_trans (env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _))
                       (env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)))
    (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)))
    (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _))).
Qed.

Lemma env_lookup_stem_assume_eq_pair {s env a b u : Tree} :
  env_lookup_tagged_m (assume_eq_pair_m env a b) (TStem s) u = env_lookup_tagged_m env (TStem s) u.
Proof.
  set (P := fun x => env_lookup_tagged_m x (TStem s) u = env_lookup_tagged_m env (TStem s) u).
  unfold assume_eq_pair_m.
  refine (selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem not_stem_of_leaf) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => eq_refl) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => selT_ind (P := P)
    (fun _ => eq_trans (env_lookup_stem_cons_nonstem (not_stem_of_fork _ _))
                       (env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)))
    (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _))) (fun _ => _)).
  exact (selT_ind (P := P) (fun _ => selT_ind (P := P)
    (fun _ => eq_trans (env_lookup_stem_cons_nonstem (not_stem_of_fork _ _))
                       (env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)))
    (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)))
    (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _))).
Qed.

Lemma env_has_pair_stem_Ty_assume {s env tv u k1 k2 : Tree} :
  env_has_pair_m (Ty_assume_m env tv u) (TStem s) k1 k2 = env_has_pair_m env (TStem s) k1 k2.
Proof.
  set (P := fun x => env_has_pair_m x (TStem s) k1 k2 = env_has_pair_m env (TStem s) k1 k2).
  unfold Ty_assume_m.
  refine (selT_ind (P := P) (fun _ => eq_refl) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => eq_refl)) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => eq_trans (env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)) env_has_pair_stem_assume_eq_pair) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  exact (selT_ind (P := P)
    (fun _ => selT_ind (P := P) (fun _ => env_has_pair_stem_cons_nonstem not_stem_of_leaf)
      (fun _ => selT_ind (P := P) (fun _ => eq_refl) (fun _ => env_has_pair_stem_cons_nonstem (not_stem_of_fork _ _))))
    (fun _ => eq_refl)).
Qed.

Lemma env_lookup_stem_Ty_assume {s env tv u k : Tree} :
  env_lookup_tagged_m (Ty_assume_m env tv u) (TStem s) k = env_lookup_tagged_m env (TStem s) k.
Proof.
  set (P := fun x => env_lookup_tagged_m x (TStem s) k = env_lookup_tagged_m env (TStem s) k).
  unfold Ty_assume_m.
  refine (selT_ind (P := P) (fun _ => eq_refl) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => eq_refl)) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => eq_trans (env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)) env_lookup_stem_assume_eq_pair) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  refine (selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _)) (fun _ => _)).
  exact (selT_ind (P := P)
    (fun _ => selT_ind (P := P) (fun _ => env_lookup_stem_cons_nonstem not_stem_of_leaf)
      (fun _ => selT_ind (P := P) (fun _ => eq_refl) (fun _ => env_lookup_stem_cons_nonstem (not_stem_of_fork _ _))))
    (fun _ => eq_refl)).
Qed.

Lemma extEnvSat_Ty_assume_core {U allowLem rho N env tv u a T}
  (hE : ExtEnvSat U allowLem rho N env) (hu : symAt rho u = Some a)
  (hT : Den rho tv T) (hB : BUp (S N) T a) :
  ExtEnvSat U allowLem rho N (Ty_assume_m env tv u).
Proof.
  refine (mkExtEnvSat _ _ _ _ _ (isEnvList_Ty_assume (ees_list _ _ _ _ _ hE) tv u) _ _ _ _).
  - rewrite (Ty_assume_strip (ees_list _ _ _ _ _ hE)).
    exact (Ty_assume_sound (ees_core _ _ _ _ _ hE) hu hT hB).
  - intros u' U' hp. rewrite env_has_pair_stem_Ty_assume in hp. exact (ees_univ _ _ _ _ _ hE u' U' hp).
  - intros u' x' hp. rewrite env_has_pair_stem_Ty_assume in hp. exact (ees_abs _ _ _ _ _ hE u' x' hp).
  - intros u' U' hp. rewrite env_lookup_stem_Ty_assume in hp. exact (ees_u_in _ _ _ _ _ hE u' U' hp).
Qed.

Lemma Ty_assume_extTy_noop {rho N env tv u tag dat}
  (hE : EnvSat rho N env) (hT : Den rho tv (tExtTy tag dat)) :
  Ty_assume_m env tv u = env.
Proof.
  unfold Ty_assume_m.
  refine (selT_ind (P := fun r => r = env) (fun _ => eq_refl) (fun _ => _)).
  pose proof (resolve_sound hE (natToTree 16) hT) as hT'.
  generalize (resolve_head_m (natToTree 16) env tv) hT'. clear hT'. intros r hT'.
  refine (selT_ind (P := fun x => x = env) (fun h1 => _) (fun _ => _)).
  - destruct (v_is_sym_inv h1) as [X ->].
    refine (selT_ind (P := fun x => x = env) (fun h2 => _) (fun _ => eq_refl)).
    destruct (is_stem_inv h2) as [lv hlv].
    cbn_p_in hlv.
    destruct (lookup_tagged_sat hE hlv ltac:(discriminate)) as [l [hL [hf [hk hv]]]].
    destruct (layer_inv7 hL hf) as [X0 [tX [k [h1' [h3' [P h5']]]]]].
    subst l. cbn_p_in hk. subst X0.
    pose proof (den_sym_inv hT') as hsym. rewrite h3' in hsym. injection hsym as he. subst tX.
    exfalso. exact (extTy_not_tySem tag dat h5').
  - refine (selT_ind (P := fun x => x = env) (fun h2 => _) (fun _ => _)).
    + destruct (is_stem_inv h2) as [p hp].
      destruct (Ty_wait_pair_sound hE hp hT') as [_ [_ [ta [tb [_ [he _]]]]]].
      exfalso. exact (extTy_ne_eq tag dat ta tb he).
    + refine (selT_ind (P := fun x => x = env) (fun h2 => _) (fun _ => _)).
      * destruct (is_stem_inv h2) as [p hp].
        destruct (Ty_wait_pair_sound hE hp hT') as [_ [_ [ta [tb [_ [he _]]]]]].
        exfalso. exact (extTy_ne_sigma tag dat ta tb he).
      * refine (selT_ind (P := fun x => x = env) (fun h2 => _) (fun _ => _)).
        -- destruct (is_stem_inv h2) as [p hp].
           destruct (Ty_wait_pair_sound hE hp hT') as [_ [_ [ta [tb [_ [he _]]]]]].
           exfalso. exact (extTy_ne_pi tag dat ta tb he).
        -- refine (selT_ind (P := fun x => x = env) (fun h2 => _) (fun _ => _)).
           ++ destruct (is_stem_inv h2) as [p hp].
              destruct (Ty_univ_level_sound hE hp hT') as [k [_ he]].
              exfalso. exact (extTy_ne_univ tag dat k he).
           ++ refine (selT_ind (P := fun x => x = env) (fun h2 => _) (fun _ => _)).
              ** destruct (is_stem_inv h2) as [p hp].
                 destruct (Ty_wait_pair_sound hE hp hT') as [_ [_ [ta [tb [_ [he _]]]]]].
                 exfalso. exact (extTy_ne_w tag dat ta tb he).
              ** refine (selT_ind (P := fun x => x = env) (fun h2 => _) (fun _ => eq_refl)).
                 exfalso. exact (extTy_not_pred tag dat (Ty_is_pred_sound h2 hT')).
Qed.

Lemma extEnvSat_Ty_assume_extTy {U allowLem rho N env tv u tag dat}
  (hE : ExtEnvSat U allowLem rho N env) (hT : Den rho tv (tExtTy tag dat)) :
  ExtEnvSat U allowLem rho N (Ty_assume_m env tv u).
Proof.
  refine (mkExtEnvSat _ _ _ _ _ (isEnvList_Ty_assume (ees_list _ _ _ _ _ hE) tv u) _ _ _ _).
  - rewrite (Ty_assume_strip (ees_list _ _ _ _ _ hE)), (Ty_assume_extTy_noop (ees_core _ _ _ _ _ hE) hT).
    exact (ees_core _ _ _ _ _ hE).
  - intros u' U' hp. rewrite env_has_pair_stem_Ty_assume in hp. exact (ees_univ _ _ _ _ _ hE u' U' hp).
  - intros u' x' hp. rewrite env_has_pair_stem_Ty_assume in hp. exact (ees_abs _ _ _ _ _ hE u' x' hp).
  - intros u' U' hp. rewrite env_lookup_stem_Ty_assume in hp. exact (ees_u_in _ _ _ _ _ hE u' U' hp).
Qed.

Definition ExtGoalOk (U : Tree -> Tree -> Prop) (allowLem : Prop) (N : nat) (rho : list Tree) (env goal : Tree) : Prop :=
  forall M_T M_v,
    ExtEnvSat U allowLem rho N env ->
    Sim rho (pair_fst_m goal) M_T ->
    Sim rho (pair_snd_m goal) M_v ->
    exists T t, Reaches M_T T /\ Reaches M_v t /\ ExtElem U allowLem N T t.

Definition ExtGoOk (U : Tree -> Tree -> Prop) (allowLem : Prop) (N : nat) (goM : Tree -> Tree) : Prop :=
  forall rho env goal pf,
    goM (TFork (TFork env (lenT rho)) (TFork goal pf)) = TLeaf ->
    ExtGoalOk U allowLem N rho env goal.

Definition ExtSoundHandler (U : Tree -> Tree -> Prop) (allowLem : Prop)
    (hM : Tree -> (Tree -> Tree) -> Tree -> Tree) : Prop :=
  forall N go goM fl1 rho env goal op k,
    flen fl1 < N ->
    ExtGoOk U allowLem N goM ->
    hM go goM (TFork fl1 (TFork (TFork env (lenT rho)) (TFork goal (TFork op k)))) = TLeaf ->
    ExtGoalOk U allowLem N rho env goal.

Lemma eff_engine_ext_step_sound {U allowLem} {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree} {fl1 : Tree} {N : nat}
  (hh : ExtSoundHandler U allowLem hM) (hflt : flen fl1 < N)
  (hgo : ExtGoOk U allowLem N (eff_engine_m h hC1 hM fl1)) :
  forall rho env goal pf,
    selT (env_pruned_m env) TLeaf
      (selT (is_eff_op_m pf)
        (hM (eff_engine_c2 h hC1 hM fl1) (eff_engine_m h hC1 hM fl1)
          (TFork fl1 (TFork (TFork env (lenT rho)) (TFork goal (TFork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf))))))
        (TStem TLeaf)) = TLeaf ->
    ExtGoalOk U allowLem N rho env goal.
Proof.
  intros rho env goal pf hreq M_T M_v hE hST hSv.
  sel_hyp hreq hp h1.
  - rewrite (env_pruned_strip (ees_list _ _ _ _ _ hE)) in hp.
    exfalso. exact (env_not_pruned (ees_core _ _ _ _ _ hE) hp).
  - sel_hyp h1 hop h2; [| discriminate h2].
    exact (hh N _ _ fl1 rho env goal _ _ hflt hgo h2 M_T M_v hE hST hSv).
Qed.

Lemma eff_engine_ext_sound {U allowLem} (h : Tree) (hC1 : Tree -> (Tree -> Tree) -> Tree)
  (hM : Tree -> (Tree -> Tree) -> Tree -> Tree)
  (hh : ExtSoundHandler U allowLem hM) (fuel : Tree) :
  forall N, flen fuel <= N -> ExtGoOk U allowLem N (eff_engine_m h hC1 hM fuel).
Proof.
  induction fuel as [| f1 IH | l _ f1 IH]; intros N hle rho env goal pf hreq.
  - discriminate hreq.
  - simpl in hreq. cbn_p_in hreq.
    exact (eff_engine_ext_step_sound hh hle (IH N (nat_le_of_lt hle)) rho env goal pf hreq).
  - simpl in hreq. cbn_p_in hreq.
    exact (eff_engine_ext_step_sound hh hle (IH N (nat_le_of_lt hle)) rho env goal pf hreq).
Qed.

Lemma check_eff_ext_m_sound {U allowLem} {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree} {fuel T v pf : Tree}
  (hh : ExtSoundHandler U allowLem hM)
  (heq : check_eff_m h hC1 hM fuel T v pf = TLeaf) :
  ExtElem U allowLem (flen fuel) T v.
Proof.
  unfold check_eff_m in heq.
  pose proof (eff_engine_ext_sound h hC1 hM hh fuel (flen fuel) (nat_le_refl _) nil TLeaf _ pf heq
    (MDone T) (MDone v) extEnvSat_nil
    (sim_den (DMDone nil (DConc nil T)))
    (sim_den (DMDone nil (DConc nil v)))) as [T' [t' [hRT [hRt hel]]]].
  rewrite (mAdvance_det _ _ _ hRT (reaches_done T)) in hel.
  rewrite (mAdvance_det _ _ _ hRt (reaches_done v)) in hel.
  exact hel.
Qed.

Lemma Ops_call_k_ext_sound {U allowLem N} {go : Tree} {goM : Tree -> Tree}
  {fl env goal k arg : Tree} {rho : list Tree}
  (hgo : ExtGoOk U allowLem N goM)
  (h : Ops_call_k_m go goM fl (TFork env (lenT rho)) goal k arg = TLeaf) :
  ExtGoalOk U allowLem N rho env goal.
Proof.
  unfold Ops_call_k_m in h.
  sel_hyp h hreq h1; [exact (hgo rho env goal _ h1) | discriminate h1].
Qed.

Lemma h_ext_core_sound {U allowLem} :
  ExtSoundHandler U allowLem (fun _ _ frame =>
    H_FULL_m (run_full_c1 (pair_fst_m frame)) (run_full_m (pair_fst_m frame))
      (TFork (pair_fst_m frame)
        (TFork (TFork (strip_ext_env_m (pair_fst_m (pair_fst_m (pair_snd_m frame))))
                      (pair_snd_m (pair_fst_m (pair_snd_m frame))))
          (TFork (pair_fst_m (pair_snd_m (pair_snd_m frame)))
            (TFork (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m frame))))
                   (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m frame))))))))).
Proof.
  intros N go goM fl1 rho env goal op k hflt _ h M_T M_v hE hST hSv.
  cbn_p_in h.
  destruct (H_FULL_m_sound (flen fl1) N _ _ fl1 rho (strip_ext_env_m env) goal op k
    hflt (run_full_goOk fl1) h M_T M_v (ees_core _ _ _ _ _ hE) hST hSv)
    as [T [t [hRT [hRt hlo]]]].
  exists T, t. exact (conj hRT (conj hRt (EE_Base _ _ _ T t (or_introl hlo)))).
Qed.

Lemma handle_ext_sound {U allowLem} {tag : Tree}
  {stepM nextM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hs : ExtSoundHandler U allowLem stepM) (hn : ExtSoundHandler U allowLem nextM) :
  ExtSoundHandler U allowLem (fun go goM fr =>
    selT (selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
           (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
             (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) tag)
             (TStem TLeaf))
           (TStem TLeaf))
      (stepM go goM (TFork (pair_fst_m fr) (TFork (pair_fst_m (pair_snd_m fr))
        (TFork (pair_fst_m (pair_snd_m (pair_snd_m fr)))
          (TFork (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
            (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))))))
      (nextM go goM fr)).
Proof.
  intros N go goM fl1 rho env goal op k hflt hgo h.
  sel_hyp_ h h1.
  - cbn_p_in h1. exact (hs N go goM fl1 rho env goal _ k hflt hgo h1).
  - exact (hn N go goM fl1 rho env goal op k hflt hgo h1).
Qed.

(* ================================================================ *)
(* 5. Shared Extension Helpers Soundness                            *)
(* ================================================================ *)

Lemma ext_ty_dat_sound {rho N env tag tv T datv}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : ext_ty_dat_m env (natToTree tag) tv = TStem datv) (hDT : Den rho tv T) :
  exists dat, Den rho datv dat /\ T = tExtTy tag dat.
Proof.
  unfold ext_ty_dat_m in h.
  sel_hyp h hiw h1; [| discriminate h1].
  assert (hiw' : is_wait_of_m KernelTree.t_Univ_h tv = TLeaf) by exact hiw.
  rewrite (Ty_wait_dat_strip hl) in h1.
  destruct (Ty_wait_dat_sound hE hiw' hDT) as [dp [-> hdp]].
  sel_hyp h1 hc hst; [| discriminate hst].
  destruct (and_inv hc) as [hfk hc1]. destruct (and_inv hc1) as [hstL hteq].
  destruct (v_is_fork_sound hfk hdp) as [tl [tr [-> [hdl hdr]]]].
  destruct (v_is_stem_sound hstL hdl) as [ts [-> hds]].
  rewrite (tree_eq_inv _ _ hteq) in hds.
  pose proof (den_conc_inv hds) as ->.
  injection hst as <-.
  exists tr. exact (conj hdr eq_refl).
Qed.

Lemma is_ext_val_sound {rho N env tag tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_ext_val_m env (natToTree tag) tv = TLeaf) (hDT : Den rho tv T) :
  exists dat, T = tExtTy tag dat.
Proof.
  unfold is_ext_val_m in h. destruct (is_stem_inv h) as [dv hdv].
  destruct (ext_ty_dat_sound hl hE hdv hDT) as [dat [_ he]]. exists dat. exact he.
Qed.

Lemma is_ext_unit_sound {rho N env tag tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_ext_unit_m env (natToTree tag) tv = TLeaf) (hDT : Den rho tv T) :
  T = tExtTy tag TLeaf.
Proof.
  unfold is_ext_unit_m in h.
  sel_hyp h hs hleaf; [| discriminate hleaf].
  destruct (is_stem_inv hs) as [dv hdv].
  destruct (ext_ty_dat_sound hl hE hdv hDT) as [d [hd ->]].
  rewrite hdv in hleaf. cbn_p_in hleaf.
  pose proof (v_is_leaf_sound hleaf hd) as ->. reflexivity.
Qed.

Lemma ext_set_level_sound {rho N env tv T lv}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : ext_set_level_m env tv = TStem lv) (hDT : Den rho tv T) :
  exists k, lv = natToTree k /\ T = tSetUniv k.
Proof.
  unfold ext_set_level_m in h.
  sel_hyp h hs h1; [| discriminate h1].
  destruct (is_stem_inv hs) as [dv hdv].
  destruct (ext_ty_dat_sound (tag := 6) hl hE hdv hDT) as [d [hd ->]].
  rewrite hdv in h1. cbn_p_in h1.
  sel_hyp h1 hc hst; [| discriminate hst].
  destruct (and_inv hc) as [hconc hnat].
  destruct (is_stem_inv hconc) as [kv0 ->]. cbn_p_in hnat. cbn_p_in hst.
  pose proof (den_conc_inv hd) as ->.
  destruct (Nat_inv _ hnat) as [k ->].
  injection hst as <-.
  exists k. exact (conj eq_refl eq_refl).
Qed.

Lemma is_core_univ_v_sound {rho N env tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_core_univ_v_m env tv = TLeaf) (hDT : Den rho tv T) :
  exists k, T = tUniv k.
Proof.
  unfold is_core_univ_v_m in h. destruct (is_stem_inv h) as [kv hkv].
  rewrite (Ty_univ_level_strip hl) in hkv.
  destruct (Ty_univ_level_sound hE hkv hDT) as [k [_ he]]. exists k. exact he.
Qed.

Lemma is_small_or_sup_v_sound {rho N env tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_small_or_sup_v_m env tv = TLeaf) (hDT : Den rho tv T) :
  IsLowerPredic T.
Proof.
  unfold is_small_or_sup_v_m in h.
  destruct (or_inv h) as [h1 | h2].
  - left. exact (is_core_univ_v_sound hl hE h1 hDT).
  - right. exact (is_ext_unit_sound (tag := 1) hl hE h2 hDT).
Qed.

Lemma is_upto_mahlo_v_sound {rho N env tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_upto_mahlo_v_m env tv = TLeaf) (hDT : Den rho tv T) :
  IsUptoMahlo T.
Proof.
  unfold is_upto_mahlo_v_m in h.
  destruct (or_inv h) as [h1 | h2].
  - left. exact (is_small_or_sup_v_sound hl hE h1 hDT).
  - right. exact (is_ext_unit_sound (tag := 3) hl hE h2 hDT).
Qed.

Lemma is_upto_pi3_v_sound {rho N env tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_upto_pi3_v_m env tv = TLeaf) (hDT : Den rho tv T) :
  IsUptoPi3 T.
Proof.
  unfold is_upto_pi3_v_m in h.
  destruct (or_inv h) as [h1 | h2].
  - left. exact (is_upto_mahlo_v_sound hl hE h1 hDT).
  - right. exact (is_ext_unit_sound (tag := 4) hl hE h2 hDT).
Qed.

Lemma is_upto_iprop_v_sound {rho N env tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_upto_iprop_v_m env tv = TLeaf) (hDT : Den rho tv T) :
  IsUptoIProp T.
Proof.
  unfold is_upto_iprop_v_m in h.
  destruct (or_inv h) as [h1 | h2].
  - left. exact (is_upto_pi3_v_sound hl hE h1 hDT).
  - right. exact (is_ext_unit_sound (tag := 5) hl hE h2 hDT).
Qed.

Lemma is_upto_set_v_sound {rho N env tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_upto_set_v_m env tv = TLeaf) (hDT : Den rho tv T) :
  IsUptoSet T.
Proof.
  unfold is_upto_set_v_m in h.
  destruct (or_inv h) as [h1 | h2].
  - left. exact (is_upto_iprop_v_sound hl hE h1 hDT).
  - right. unfold is_set_univ_v_m in h2. destruct (is_stem_inv h2) as [lv hlv].
    destruct (ext_set_level_sound hl hE hlv hDT) as [k [_ he]]. exists k. exact he.
Qed.

Lemma is_upto_big_mahlo_v_sound {rho N env tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_upto_bm_v_m env tv = TLeaf) (hDT : Den rho tv T) :
  IsUptoBigMahlo T.
Proof.
  unfold is_upto_bm_v_m in h.
  destruct (or_inv h) as [h1 | h2].
  - left. exact (is_upto_set_v_sound hl hE h1 hDT).
  - right. exact (is_ext_unit_sound (tag := 8) hl hE h2 hDT).
Qed.

Lemma is_upto_meas_v_sound {rho N env tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_upto_meas_v_m env tv = TLeaf) (hDT : Den rho tv T) :
  IsUptoMeas T.
Proof.
  unfold is_upto_meas_v_m in h.
  destruct (or_inv h) as [h1 | h2].
  - left. exact (is_upto_big_mahlo_v_sound hl hE h1 hDT).
  - right. exact (is_ext_unit_sound (tag := 9) hl hE h2 hDT).
Qed.

Lemma is_upto_woodin_v_sound {rho N env tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_upto_woodin_v_m env tv = TLeaf) (hDT : Den rho tv T) :
  IsUptoWoodin T.
Proof.
  unfold is_upto_woodin_v_m in h.
  destruct (or_inv h) as [h1 | h2].
  - left. exact (is_upto_meas_v_sound hl hE h1 hDT).
  - right. exact (is_ext_unit_sound (tag := 10) hl hE h2 hDT).
Qed.

Lemma is_ext_self_univ_sound {rho N env tv T}
  (hl : IsEnvList env) (hE : EnvSat rho N (strip_ext_env_m env))
  (h : is_ext_self_univ_m env tv = TLeaf) (hDT : Den rho tv T) :
  exists tag dat, T = tExtTy tag dat.
Proof.
  unfold is_ext_self_univ_m in h.
  destruct (or_inv h) as [h1 | r1]; [exists 1, TLeaf; exact (is_ext_unit_sound (tag := 1) hl hE h1 hDT) |].
  destruct (or_inv r1) as [h1 | r2]; [exists 3, TLeaf; exact (is_ext_unit_sound (tag := 3) hl hE h1 hDT) |].
  destruct (or_inv r2) as [h1 | r3]; [exists 4, TLeaf; exact (is_ext_unit_sound (tag := 4) hl hE h1 hDT) |].
  destruct (or_inv r3) as [h1 | r4]; [exists 5, TLeaf; exact (is_ext_unit_sound (tag := 5) hl hE h1 hDT) |].
  destruct (or_inv r4) as [h1 | r5]; [unfold is_set_univ_v_m in h1; destruct (is_stem_inv h1) as [lv hlv]; destruct (ext_set_level_sound hl hE hlv hDT) as [k [_ he]]; exists 6, (natToTree k); exact he |].
  destruct (or_inv r5) as [h1 | r6]; [destruct (is_ext_val_sound (tag := 7) hl hE h1 hDT) as [d hd]; exists 7, d; exact hd |].
  destruct (or_inv r6) as [h1 | r7]; [exists 8, TLeaf; exact (is_ext_unit_sound (tag := 8) hl hE h1 hDT) |].
  destruct (or_inv r7) as [h1 | r8]; [exists 9, TLeaf; exact (is_ext_unit_sound (tag := 9) hl hE h1 hDT) |].
  destruct (or_inv r8) as [h1 | h2]; [exists 10, TLeaf; exact (is_ext_unit_sound (tag := 10) hl hE h1 hDT) |].
  exists 11, TLeaf; exact (is_ext_unit_sound (tag := 11) hl hE h2 hDT).
Qed.

Lemma ext_ty_dat_conc (tag : nat) (dat : Tree) :
  ext_ty_dat_m TLeaf (natToTree tag) (TStem (tExtTy tag dat)) = TStem (TStem dat).
Proof.
  unfold ext_ty_dat_m, tExtTy.
  cbn [v_is_fork_m v_is_stem_m v_left_m v_right_m v_child_m
       is_fork_m is_stem_m is_leaf_m pair_fst_m pair_snd_m triT selT].
  rewrite tree_eq_refl, v_k_shaped_conc, Ty_wait_dat_conc.
  cbn [v_is_fork_m v_is_stem_m v_left_m v_right_m v_child_m
       is_fork_m is_stem_m is_leaf_m pair_fst_m pair_snd_m triT selT].
  rewrite tree_eq_refl. reflexivity.
Qed.

Lemma is_ext_unit_conc (tag : nat) :
  is_ext_unit_m TLeaf (natToTree tag) (TStem (tExtTy tag TLeaf)) = TLeaf.
Proof.
  unfold is_ext_unit_m. rewrite ext_ty_dat_conc. reflexivity.
Qed.

Lemma ext_set_level_conc (k : nat) :
  ext_set_level_m TLeaf (TStem (tSetUniv k)) = TStem (natToTree k).
Proof.
  unfold ext_set_level_m, tSetUniv.
  change (ext_ty_dat_m TLeaf N6 (TStem (tExtTy 6 (natToTree k))))
    with (ext_ty_dat_m TLeaf (natToTree 6) (TStem (tExtTy 6 (natToTree k)))).
  rewrite ext_ty_dat_conc.
  cbn [is_stem_m pair_fst_m triT selT].
  assert (hnat : Nat_m (natToTree k) = TLeaf) by (induction k as [| k IH]; [reflexivity | exact IH]).
  rewrite hnat. reflexivity.
Qed.

Lemma is_core_univ_v_conc_0 :
  is_core_univ_v_m TLeaf (TStem (tUniv 0)) = TLeaf.
Proof. unfold is_core_univ_v_m. rewrite Ty_univ_level_conc_0. reflexivity. Qed.

Lemma is_small_or_sup_v_super : is_small_or_sup_v_m TLeaf (TStem tSuperUniv) = TLeaf.
Proof. unfold is_small_or_sup_v_m, tSuperUniv. apply selT_or_right. exact (is_ext_unit_conc 1). Qed.

Lemma is_upto_mahlo_v_mahlo : is_upto_mahlo_v_m TLeaf (TStem tMahlo) = TLeaf.
Proof. unfold is_upto_mahlo_v_m, tMahlo. apply selT_or_right. exact (is_ext_unit_conc 3). Qed.

Lemma is_upto_iprop_v_iprop : is_upto_iprop_v_m TLeaf (TStem tIProp) = TLeaf.
Proof. unfold is_upto_iprop_v_m, tIProp. apply selT_or_right. exact (is_ext_unit_conc 5). Qed.

Lemma is_upto_set_v_set0 : is_upto_set_v_m TLeaf (TStem (tSetUniv 0)) = TLeaf.
Proof. unfold is_upto_set_v_m, is_set_univ_v_m. apply selT_or_right. rewrite ext_set_level_conc. reflexivity. Qed.

Lemma is_upto_bm_v_bm : is_upto_bm_v_m TLeaf (TStem tBigMahlo) = TLeaf.
Proof. unfold is_upto_bm_v_m, tBigMahlo. apply selT_or_right. exact (is_ext_unit_conc 8). Qed.

Lemma is_upto_meas_v_meas : is_upto_meas_v_m TLeaf (TStem tMeasUniv) = TLeaf.
Proof. unfold is_upto_meas_v_m, tMeasUniv. apply selT_or_right. exact (is_ext_unit_conc 9). Qed.

Lemma is_upto_woodin_v_woodin : is_upto_woodin_v_m TLeaf (TStem tWoodinUniv) = TLeaf.
Proof. unfold is_upto_woodin_v_m, tWoodinUniv. apply selT_or_right. exact (is_ext_unit_conc 10). Qed.

Strategy opaque [
  ext_ty_dat_m ext_set_level_m is_ext_val_m is_ext_unit_m is_set_univ_v_m
  is_core_univ_v_m is_small_or_sup_v_m is_upto_mahlo_v_m is_upto_pi3_v_m
  is_upto_iprop_v_m is_upto_set_v_m is_upto_bm_v_m is_upto_meas_v_m
  is_upto_woodin_v_m is_ext_self_univ_m
].

Lemma ext_assume_sound {U allowLem rho N env tv u a TA}
  (hU_ext : forall T v, U T v -> exists tag dat, T = tExtTy tag dat)
  (hE : ExtEnvSat U allowLem rho N env) (hu : symAt rho u = Some a)
  (hA : Den rho tv TA) (hdom : CoreElem TA a \/ U TA a) :
  ExtEnvSat U allowLem rho N (ext_assume_m env tv u).
Proof.
  unfold ext_assume_m.
  refine (selT_ind (P := ExtEnvSat U allowLem rho N) (fun _ => hE) (fun _ => _)).
  assert (hAr : Den rho (resolve_head_m (natToTree 16) env tv) TA).
  { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
    exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hA). }
  generalize (resolve_head_m (natToTree 16) env tv) hAr. clear hAr. intros r hAr.
  refine (selT_ind (P := ExtEnvSat U allowLem rho N) (fun hsym => _) (fun _ => _)).
  - destruct (v_is_sym_inv hsym) as [x ->].
    refine (selT_ind (P := ExtEnvSat U allowLem rho N) (fun _ => _) (fun _ => _)).
    + assert (hbase : BaseElem U allowLem N TA a).
      { destruct hdom as [[lvl [P [hP hPa]]] | hUa].
        - left. rewrite BLo_succ. right. exists lvl, P. exact (conj hP hPa).
        - right. left. exact hUa. }
      exact (extEnvSat_cons_abs hE hu (den_sym_inv hAr) hbase).
    + destruct hdom as [[lvl [P [hP hPa]]] | hUa].
      * exact (extEnvSat_Ty_assume_core hE hu hAr (proj2 (bridge (S N) lvl TA P hP a) hPa)).
      * destruct (hU_ext TA a hUa) as [tag [dat ->]].
        exact (extEnvSat_Ty_assume_extTy hE hAr).
  - refine (selT_ind (P := ExtEnvSat U allowLem rho N) (fun hsu => _) (fun _ => _)).
    + destruct hdom as [[lvl [P [hP _]]] | hUa].
      * destruct (is_ext_self_univ_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hsu hAr) as [tag [dat ->]].
        exfalso. exact (extTy_not_tySem tag dat hP).
      * exact (extEnvSat_cons_univ hE hu hAr hUa).
    + destruct hdom as [[lvl [P [hP hPa]]] | hUa].
      * exact (extEnvSat_Ty_assume_core hE hu hAr (proj2 (bridge (S N) lvl TA P hP a) hPa)).
      * destruct (hU_ext TA a hUa) as [tag [dat ->]].
        exact (extEnvSat_Ty_assume_extTy hE hAr).
Qed.

Lemma ext_univ_fam_sound {U allowLem N tag} {go : Tree} {goM : Tree -> Tree}
  {fl env U_v A fam k dat TA TF : Tree} {rho : list Tree}
  (hU_ext : forall T v, U T v -> exists tg d, T = tExtTy tg d)
  (hgo : ExtGoOk U allowLem N goM) (hE : ExtEnvSat U allowLem rho N env)
  (hU : Den rho U_v (tExtTy tag dat)) (hA : Den rho A TA) (hF : Den rho fam TF)
  (h : ext_univ_fam_m go goM fl (TFork env (lenT rho)) U_v A fam k = TLeaf) :
  U (tExtTy tag dat) TA /\
  (forall a B, (CoreElem TA a \/ U TA a) -> EvalsTo TF a B -> U (tExtTy tag dat) B).
Proof.
  unfold ext_univ_fam_m in h. cbn_p_in h.
  destruct (and_inv h) as [h1 h2].
  destruct (Ops_call_k_ext_sound hgo h1 (MDone (tExtTy tag dat)) (MDone TA)
    hE (sim_den (DMDone rho hU)) (sim_den (DMDone rho hA))) as [Tu [TA' [hTu [hTA' helA]]]].
  rewrite (mAdvance_det _ _ _ hTu (reaches_done _)) in helA.
  rewrite (mAdvance_det _ _ _ hTA' (reaches_done _)) in helA.
  split; [exact (extElem_extTy_inv helA) |].
  intros a B hdom hFB.
  sel_hyp h2 hk hgoB.
  - destruct (v_k_shaped_sound hk hF) as [TB [-> hTB]].
    rewrite (evalsTo_det _ _ _ _ hFB (evals_K TB a)).
    destruct (Ops_call_k_ext_sound hgo hgoB (MDone (tExtTy tag dat)) (MDone TB)
      hE (sim_den (DMDone rho hU)) (sim_den (DMDone rho hTB))) as [Tu2 [TB' [hTu2 [hTB' helB]]]].
    rewrite (mAdvance_det _ _ _ hTu2 (reaches_done _)) in helB.
    rewrite (mAdvance_det _ _ _ hTB' (reaches_done _)) in helB.
    exact (extElem_extTy_inv helB).
  - assert (hE1 : ExtEnvSat U allowLem (rho ++ a :: nil) N (ext_assume_m env A (lenT rho))).
    { exact (ext_assume_sound hU_ext (extEnvSat_ext (ext_app rho (a :: nil)) hE)
        (symAt_len rho a nil) (den_ext (ext_app rho (a :: nil)) hA) hdom). }
    rewrite <- (lenT_snoc rho a) in hgoB.
    destruct (Ops_call_k_ext_sound hgo hgoB (MDone (tExtTy tag dat)) (MRun TF a nil)
      hE1 (sim_den (DMDone _ (den_ext (ext_app rho (a :: nil)) hU)))
      (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hF) (DSym _ (symAt_len rho a nil)) (DSNil _))))
      as [Tu2 [B' [hTu2 [hB' helB]]]].
    rewrite (mAdvance_det _ _ _ hTu2 (reaches_done _)) in helB.
    rewrite (evalsTo_det _ _ _ _ hB' hFB) in helB.
    exact (extElem_extTy_inv helB).
Qed.

Lemma ext_pi_intro_step_sound {U allowLem N} {go : Tree} {goM : Tree -> Tree}
  {fl env tv vv u_ok k T t : Tree} {rho : list Tree}
  (hgo : ExtGoOk U allowLem N goM) (hE : ExtEnvSat U allowLem rho N env)
  (hDT : Den rho tv T) (hDt : Den rho vv t)
  (hu_ok : u_ok = TLeaf -> forall A F, T = tPi A F -> exists tag dat, A = tExtTy tag dat)
  (h : ext_pi_intro_step_m go goM fl (TFork env (lenT rho)) tv vv u_ok k = TLeaf) :
  ExtElem U allowLem N T t.
Proof.
  unfold ext_pi_intro_step_m in h. cbn_p_in h.
  sel_hyp h hpi h1; [| discriminate h1].
  destruct (is_stem_inv hpi) as [p hp].
  assert (hp' : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem p).
  { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hp. }
  destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hp' hDT) as [va [vf [TA [TF [-> [-> [hda hdf]]]]]]].
  rewrite hp in h1. cbn_p_in h1.
  assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
  { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
    exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
  sel_hyp h1 huok h2.
  - assert (hstep : forall a, U TA a -> exists B y, EvalsTo TF a B /\ EvalsTo t a y /\ ExtElem U allowLem N B y).
    { intros a ha.
      pose proof (extEnvSat_cons_univ (extEnvSat_ext (ext_app rho (a :: nil)) hE)
        (symAt_len rho a nil) (den_ext (ext_app rho (a :: nil)) hdar) ha) as hE1.
      rewrite <- (lenT_snoc rho a) in h2.
      exact (Ops_call_k_ext_sound hgo h2 (MRun TF a nil) (MRun t a nil)
        hE1 (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hdf) (DSym _ (symAt_len rho a nil)) (DSNil _)))
        (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hDt) (DSym _ (symAt_len rho a nil)) (DSNil _)))). }
    refine (EE_PiUniv _ _ _ TA TF t (hu_ok huok TA TF eq_refl) _ _ _).
    + intros a ha. destruct (hstep a ha) as [B [_ [hB _]]]. exists B. exact hB.
    + intros a ha. destruct (hstep a ha) as [_ [y [_ [hy _]]]]. exists y. exact hy.
    + intros a B y ha hFB hvy. destruct (hstep a ha) as [B0 [y0 [hB0 [hy0 hel]]]].
      rewrite (evalsTo_det _ _ _ _ hB0 hFB) in hel.
      rewrite (evalsTo_det _ _ _ _ hy0 hvy) in hel. exact hel.
  - sel_hyp h2 hsym h3; [| discriminate h3].
    destruct (v_is_sym_inv hsym) as [x hx].
    rewrite hx in h3, hdar. cbn_p_in h3.
    sel_hyp_ h3 hgo2; [| discriminate hgo2].
    assert (hstep : forall a, BaseElem U allowLem N TA a ->
        exists B y, EvalsTo TF a B /\ EvalsTo t a y /\ ExtElem U allowLem N B y).
    { intros a ha.
      pose proof (extEnvSat_cons_abs (extEnvSat_ext (ext_app rho (a :: nil)) hE)
        (symAt_len rho a nil) (symAt_ext (ext_app rho (a :: nil)) (den_sym_inv hdar)) ha) as hE1.
      rewrite <- (lenT_snoc rho a) in hgo2.
      exact (Ops_call_k_ext_sound hgo hgo2 (MRun TF a nil) (MRun t a nil)
        hE1 (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hdf) (DSym _ (symAt_len rho a nil)) (DSNil _)))
        (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hDt) (DSym _ (symAt_len rho a nil)) (DSNil _)))). }
    refine (EE_PiAbs _ _ _ TA TF t _ _ _).
    + intros a ha. destruct (hstep a ha) as [B [_ [hB _]]]. exists B. exact hB.
    + intros a ha. destruct (hstep a ha) as [_ [y [_ [hy _]]]]. exists y. exact hy.
    + intros a B y ha hFB hvy. destruct (hstep a ha) as [B0 [y0 [hB0 [hy0 hel]]]].
      rewrite (evalsTo_det _ _ _ _ hB0 hFB) in hel.
      rewrite (evalsTo_det _ _ _ _ hy0 hvy) in hel. exact hel.
Qed.

Lemma ext_abs_var_sound {U allowLem N} {env tv vv T t : Tree} {rho : list Tree}
  (hE : ExtEnvSat U allowLem rho N env) (hDT : Den rho tv T) (hDt : Den rho vv t)
  (h : ext_abs_var_m (TFork env (lenT rho)) tv vv = TLeaf) :
  ExtElem U allowLem N T t.
Proof.
  unfold ext_abs_var_m in h. cbn_p_in h.
  sel_hyp h hx h1; [| discriminate h1].
  destruct (v_is_sym_inv hx) as [x ->]. cbn_p_in h1.
  sel_hyp_ h1 h2; [| discriminate h2].
  sel_hyp h2 hy hhas; [| discriminate hhas].
  destruct (v_is_sym_inv hy) as [y ->]. cbn_p_in hhas.
  destruct (ees_abs _ _ _ _ _ hE y x hhas) as [tu [tx [htu [htx hb]]]].
  pose proof (den_sym_inv hDT) as htx'. rewrite htx in htx'. injection htx' as <-.
  pose proof (den_sym_inv hDt) as htu'. rewrite htu in htu'. injection htu' as <-.
  exact (EE_Base _ _ _ _ _ hb).
Qed.

Record UnivClosed (U : Tree -> Tree -> Prop) (TU : Tree) : Prop := mkUnivClosed {
  uc_pred  : forall P, IsPredShape P -> U TU P;
  uc_eq    : forall a b, U TU (tEq a b);
  uc_sigma : forall A F, U TU A -> (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U TU B) -> U TU (tSigma A F);
  uc_pi    : forall A F, U TU A -> (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U TU B) -> U TU (tPi A F);
  uc_w     : forall A F, U TU A -> (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U TU B) -> U TU (tW A F)
}.

Lemma ext_univ_closure_sound {U allowLem N tag} {go : Tree} {goM : Tree -> Tree}
  {fl env U_v vv sub k dat t : Tree} {rho : list Tree}
  (hU_ext : forall T v, U T v -> exists tg d, T = tExtTy tg d)
  (hC : UnivClosed U (tExtTy tag dat))
  (hgo : ExtGoOk U allowLem N goM) (hE : ExtEnvSat U allowLem rho N env)
  (hDU : Den rho U_v (tExtTy tag dat)) (hDt : Den rho vv t)
  (h : ext_univ_closure_m go goM fl (TFork env (lenT rho)) U_v vv sub k = TLeaf) :
  U (tExtTy tag dat) t.
Proof.
  unfold ext_univ_closure_m in h. cbn_p_in h.
  sel_hyp_ h hp; [exact (uc_pred _ _ hC t (Ty_is_pred_sound hp hDt)) |].
  sel_hyp_ hp heq.
  - destruct (is_stem_inv heq) as [p hp'].
    rewrite (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)) in hp'.
    destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hp' hDt) as [_ [_ [ta [tb [_ [-> _]]]]]].
    exact (uc_eq _ _ hC ta tb).
  - sel_hyp_ heq hsig.
    + sel_hyp hsig hp' hfam; [| discriminate hfam].
      destruct (is_stem_inv hp') as [p hp0].
      assert (hp1 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Sigma_h vv = TStem p).
      { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hp0. }
      destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hp1 hDt) as [va [vf [TA [TF [-> [-> [hda hdf]]]]]]].
      rewrite hp0 in hfam. cbn_p_in hfam.
      destruct (ext_univ_fam_sound hU_ext hgo hE hDU hda hdf hfam) as [hA hB].
      exact (uc_sigma _ _ hC TA TF hA hB).
    + sel_hyp_ hsig hpi.
      * sel_hyp hpi hp' hfam; [| discriminate hfam].
        destruct (is_stem_inv hp') as [p hp0].
        assert (hp1 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h vv = TStem p).
        { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hp0. }
        destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hp1 hDt) as [va [vf [TA [TF [-> [-> [hda hdf]]]]]]].
        rewrite hp0 in hfam. cbn_p_in hfam.
        destruct (ext_univ_fam_sound hU_ext hgo hE hDU hda hdf hfam) as [hA hB].
        exact (uc_pi _ _ hC TA TF hA hB).
      * sel_hyp_ hpi hw.
        -- sel_hyp hw hp' hfam; [| discriminate hfam].
           destruct (is_stem_inv hp') as [p hp0].
           assert (hp1 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_W_h vv = TStem p).
           { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hp0. }
           destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hp1 hDt) as [va [vf [TA [TF [-> [-> [hda hdf]]]]]]].
           rewrite hp0 in hfam. cbn_p_in hfam.
           destruct (ext_univ_fam_sound hU_ext hgo hE hDU hda hdf hfam) as [hA hB].
           exact (uc_w _ _ hC TA TF hA hB).
        -- sel_hyp_ hw hvar; [| discriminate hvar].
           sel_hyp hvar hsym hhas; [| discriminate hhas].
           destruct (v_is_sym_inv hsym) as [y ->]. cbn_p_in hhas.
           destruct (ees_univ _ _ _ _ _ hE y U_v hhas) as [tU [TU [hy [hUv hU]]]].
           pose proof (den_sym_inv hDt) as hy'. rewrite hy in hy'. injection hy' as <-.
           rewrite (den_det hUv hDU) in hU. exact hU.
Qed.

Lemma ext_subuniv_form_sound {U allowLem N tag} {go : Tree} {goM : Tree -> Tree}
  {fl env U_v vv k dat t : Tree} {rho : list Tree}
  (hgo : ExtGoOk U allowLem N goM) (hE : ExtEnvSat U allowLem rho N env)
  (hDU : Den rho U_v (tExtTy tag dat)) (hDt : Den rho vv t)
  (h : ext_subuniv_form_m go goM fl (TFork env (lenT rho)) U_v vv k = TLeaf) :
  exists A B, t = tSubUniv A B /\ U (tExtTy tag dat) A /\ U (tExtTy tag dat) B.
Proof.
  unfold ext_subuniv_form_m in h. cbn_p_in h.
  sel_hyp h hs h1; [| discriminate h1].
  destruct (is_stem_inv hs) as [ab hab].
  destruct (ext_ty_dat_sound (tag := 0) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hab hDt) as [dab [hdab ->]].
  rewrite hab in h1. cbn_p_in h1.
  destruct (and_inv h1) as [hfk h2]. destruct (and_inv h2) as [hgo1 hgo2].
  destruct (v_is_fork_sound hfk hdab) as [A [B [-> [hA hB]]]].
  destruct (Ops_call_k_ext_sound hgo hgo1 (MDone (tExtTy tag dat)) (MDone A)
    hE (sim_den (DMDone rho hDU)) (sim_den (DMDone rho hA))) as [Tu1 [A' [h1a [h1b helA]]]].
  rewrite (mAdvance_det _ _ _ h1a (reaches_done _)) in helA.
  rewrite (mAdvance_det _ _ _ h1b (reaches_done _)) in helA.
  destruct (Ops_call_k_ext_sound hgo hgo2 (MDone (tExtTy tag dat)) (MDone B)
    hE (sim_den (DMDone rho hDU)) (sim_den (DMDone rho hB))) as [Tu2 [B' [h2a [h2b helB]]]].
  rewrite (mAdvance_det _ _ _ h2a (reaches_done _)) in helB.
  rewrite (mAdvance_det _ _ _ h2b (reaches_done _)) in helB.
  exists A, B. exact (conj eq_refl (conj (extElem_extTy_inv helA) (extElem_extTy_inv helB))).
Qed.

Lemma ext_groth_form_sound {U allowLem N tag} {go : Tree} {goM : Tree -> Tree}
  {fl env U_v vv k dat t : Tree} {rho : list Tree}
  (hgo : ExtGoOk U allowLem N goM) (hE : ExtEnvSat U allowLem rho N env)
  (hDU : Den rho U_v (tExtTy tag dat)) (hDt : Den rho vv t)
  (h : ext_groth_form_m go goM fl (TFork env (lenT rho)) U_v vv k = TLeaf) :
  exists X, t = tGrothUniv X /\ U (tExtTy tag dat) X.
Proof.
  unfold ext_groth_form_m in h. cbn_p_in h.
  sel_hyp h hs h1; [| discriminate h1].
  destruct (is_stem_inv hs) as [Xv hXv].
  destruct (ext_ty_dat_sound (tag := 7) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hXv hDt) as [X [hX ->]].
  rewrite hXv in h1. cbn_p_in h1.
  destruct (Ops_call_k_ext_sound hgo h1 (MDone (tExtTy tag dat)) (MDone X)
    hE (sim_den (DMDone rho hDU)) (sim_den (DMDone rho hX))) as [Tu [X' [h1a [h1b helX]]]].
  rewrite (mAdvance_det _ _ _ h1a (reaches_done _)) in helX.
  rewrite (mAdvance_det _ _ _ h1b (reaches_done _)) in helX.
  exists X. exact (conj eq_refl (extElem_extTy_inv helX)).
Qed.



(* ================================================================ *)
(* 6. Modular Soundness of Each of the 10 Extension Steps           *)
(* ================================================================ *)

Record SuperClosed (U : Tree -> Tree -> Prop) : Prop := mkSuperClosed {
  sc_ext_only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat;
  sc_sup_cl   : UnivClosed U tSuperUniv;
  sc_sup_univ : forall k, U tSuperUniv (tUniv k);
  sc_sup_sub  : forall A B, U tSuperUniv A -> U tSuperUniv B -> U tSuperUniv (tSubUniv A B);
  sc_sub_cl   : forall A B, UnivClosed U (tSubUniv A B);
  sc_sub_l    : forall A B, U (tSubUniv A B) A;
  sc_sub_r    : forall A B, U (tSubUniv A B) B
}.

Lemma step_super_sound {U allowLem} (hS : SuperClosed U) : ExtSoundHandler U allowLem step_super_m.
Proof.
  intros N go goM fl1 rho env goal op k _ hgo h M_T M_v hE hST hSv.
  unfold step_super_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 heg h1; [| discriminate h1].
  destruct (is_stem_inv heg) as [p hp].
  assert (hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = TStem p).
  { rewrite <- (eval_goal_strip (ees_list _ _ _ _ _ hE)). exact hp. }
  destruct (eval_goal_sim (ees_core _ _ _ _ _ hE) hST hSv hp0) as [tv [vv [T [t [-> [hRT [hDT [hRt hDt]]]]]]]].
  rewrite hp in h1. cbn_p_in h1.
  exists T, t. split; [exact hRT | split; [exact hRt |]].
  sel_hyp_ h1 h2.
  - sel_hyp h2 hwp hstep; [| discriminate hstep].
    destruct (is_stem_inv hwp) as [pp hpp].
    assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem pp).
    { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
    destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDT) as [va [vf [TA [TF [-> [-> [hda _]]]]]]].
    rewrite hpp in hstep. cbn_p_in hstep.
    refine (ext_pi_intro_step_sound hgo hE hDT hDt _ hstep).
    intros huok A F hEq. unfold tPi in hEq. destruct (wait_pair_inv hEq) as [eA _]. subst A.
    assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
    { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
      exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
    exists 1, TLeaf. exact (is_ext_unit_sound (tag := 1) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) huok hdar).
  - sel_hyp_ h2 h3; [exact (ext_abs_var_sound hE hDT hDt h3) |].
    sel_hyp h3 hsup h4.
    + pose proof (is_ext_unit_sound (tag := 1) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hsup hDT) as ->.
      apply EE_Base. right. left.
      sel_hyp_ h4 h5.
      * destruct (is_core_univ_v_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) h5 hDt) as [k0 ->].
        exact (sc_sup_univ _ hS k0).
      * sel_hyp_ h5 h6.
        -- destruct (ext_subuniv_form_sound hgo hE hDT hDt h6) as [A [B [-> [hA hB]]]].
           exact (sc_sup_sub _ hS A B hA hB).
        -- exact (ext_univ_closure_sound (sc_ext_only _ hS) (sc_sup_cl _ hS) hgo hE hDT hDt h6).
    + sel_hyp h4 hsub h5; [| discriminate h5].
      destruct (is_stem_inv hsub) as [ab hab].
      destruct (ext_ty_dat_sound (tag := 0) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hab hDT) as [dab [hdab ->]].
      rewrite hab in h5. cbn_p_in h5.
      sel_hyp h5 hfk h6; [| discriminate h6].
      destruct (v_is_fork_sound hfk hdab) as [A [B [-> [hA hB]]]].
      apply EE_Base. right. left.
      sel_hyp_ h6 h7.
      * destruct (or_inv h7) as [hl | hr].
        -- pose proof (tree_eq_inv _ _ hl) as heq. rewrite (check_eq_go_strip _ _ _ (ees_list _ _ _ _ _ hE)) in heq.
           rewrite (proj1 (check_eq_sound (ees_core _ _ _ _ _ hE) fl1 hDt hA) heq). exact (sc_sub_l _ hS A B).
        -- pose proof (tree_eq_inv _ _ hr) as heq. rewrite (check_eq_go_strip _ _ _ (ees_list _ _ _ _ _ hE)) in heq.
           rewrite (proj1 (check_eq_sound (ees_core _ _ _ _ _ hE) fl1 hDt hB) heq). exact (sc_sub_r _ hS A B).
      * exact (ext_univ_closure_sound (sc_ext_only _ hS) (sc_sub_cl _ hS A B) hgo hE hDT hDt h7).
Qed.

Record MahloClosed (U : Tree -> Tree -> Prop) : Prop := mkMahloClosed {
  mc_ext_only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat;
  mc_m_cl     : UnivClosed U tMahlo;
  mc_m_lower  : forall X, IsLowerPredic X -> U tMahlo X;
  mc_m_sub    : forall A B, U tMahlo A -> U tMahlo B -> U tMahlo (tSubUniv A B);
  mc_m_sm     : forall F, U tMahlo (tSubMahlo F);
  mc_sm_cl    : forall F, UnivClosed U (tSubMahlo F);
  mc_sm_lower : forall F X, IsLowerPredic X -> U (tSubMahlo F) X;
  mc_sm_refl  : forall F X Y, U (tSubMahlo F) X -> EvalsTo F X Y -> U (tSubMahlo F) Y
}.

Lemma step_mahlo_sound {U allowLem} (hM : MahloClosed U) : ExtSoundHandler U allowLem step_mahlo_m.
Proof.
  intros N go goM fl1 rho env goal op k _ hgo h M_T M_v hE hST hSv.
  unfold step_mahlo_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 heg h1; [| discriminate h1].
  destruct (is_stem_inv heg) as [p hp].
  rewrite (eval_goal_strip (ees_list _ _ _ _ _ hE)) in hp.
  destruct (eval_goal_sim (ees_core _ _ _ _ _ hE) hST hSv hp) as [tv [vv [T [t [-> [hRT [hDT [hRt hDt]]]]]]]].
  rewrite <- (eval_goal_strip (ees_list _ _ _ _ _ hE)) in hp.
  rewrite hp in h1. cbn_p_in h1.
  exists T, t. split; [exact hRT | split; [exact hRt |]].
  sel_hyp_ h1 h2.
  - sel_hyp h2 hwp hstep; [| discriminate hstep].
    destruct (is_stem_inv hwp) as [pp hpp].
    assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem pp).
    { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
    destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDT) as [va [vf [TA [TF [-> [-> [hda _]]]]]]].
    rewrite hpp in hstep. cbn_p_in hstep.
    refine (ext_pi_intro_step_sound hgo hE hDT hDt _ hstep).
    intros huok A F hEq. unfold tPi in hEq. destruct (wait_pair_inv hEq) as [eA _]. subst A.
    assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
    { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
      exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
    exists 3, TLeaf. exact (is_ext_unit_sound (tag := 3) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) huok hdar).
  - sel_hyp_ h2 h3; [exact (ext_abs_var_sound hE hDT hDt h3) |].
    sel_hyp h3 hm h4.
    + pose proof (is_ext_unit_sound (tag := 3) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hm hDT) as ->.
      apply EE_Base. right. left.
      sel_hyp_ h4 h5; [exact (mc_m_lower _ hM t (is_small_or_sup_v_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) h5 hDt)) |].
      sel_hyp_ h5 h6.
      * destruct (ext_subuniv_form_sound hgo hE hDT hDt h6) as [A [B [-> [hA hB]]]].
        exact (mc_m_sub _ hM A B hA hB).
      * sel_hyp_ h6 h7.
        -- sel_hyp h7 hs h7f; [| discriminate h7f].
           destruct (is_stem_inv hs) as [Fv hFv].
           destruct (ext_ty_dat_sound (tag := 2) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hFv hDt) as [F [_ ->]].
           exact (mc_m_sm _ hM F).
        -- exact (ext_univ_closure_sound (mc_ext_only _ hM) (mc_m_cl _ hM) hgo hE hDT hDt h7).
    + sel_hyp h4 hsm h5; [| discriminate h5].
      destruct (is_stem_inv hsm) as [Fv hFv].
      destruct (ext_ty_dat_sound (tag := 2) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hFv hDT) as [F [hF ->]].
      rewrite hFv in h5. cbn_p_in h5.
      apply EE_Base. right. left.
      sel_hyp_ h5 h6; [exact (mc_sm_lower _ hM F t (is_small_or_sup_v_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) h6 hDt)) |].
      sel_hyp_ h6 h7.
      * sel_hyp h7 hem hrest; [| discriminate hrest].
        destruct (is_stem_inv hem) as [fx hfx].
        rewrite (eval_mach_strip (ees_list _ _ _ _ _ hE)) in hfx.
        destruct (eval_mach_sim (ees_core _ _ _ _ _ hE)
          (sim_den (DMRun rho hF (DConc rho (pair_snd_m (pair_snd_m op))) (DSNil _))) hfx) as [Y [hFY hDfx]].
        rewrite <- (eval_mach_strip (ees_list _ _ _ _ _ hE)) in hfx.
        rewrite hfx in hrest. cbn_p_in hrest.
        destruct (and_inv hrest) as [heqc hgoX].
        pose proof (tree_eq_inv _ _ heqc) as heq. rewrite (check_eq_go_strip _ _ _ (ees_list _ _ _ _ _ hE)) in heq.
        rewrite (proj1 (check_eq_sound (ees_core _ _ _ _ _ hE) fl1 hDt hDfx) heq).
        destruct (Ops_call_k_ext_sound hgo hgoX (MDone (tSubMahlo F))
          (MDone (pair_snd_m (pair_snd_m op))) hE
          (sim_den (DMDone rho hDT)) (sim_den (DMDone rho (DConc rho _)))) as [Tu [X' [h1a [h1b helX]]]].
        rewrite (mAdvance_det _ _ _ h1a (reaches_done _)) in helX.
        rewrite (mAdvance_det _ _ _ h1b (reaches_done _)) in helX.
        exact (mc_sm_refl _ hM F _ Y (extElem_extTy_inv helX) hFY).
      * exact (ext_univ_closure_sound (mc_ext_only _ hM) (mc_sm_cl _ hM F) hgo hE hDT hDt h7).
Qed.

Record Pi3Closed (U : Tree -> Tree -> Prop) : Prop := mkPi3Closed {
  p3_ext_only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat;
  p3_cl       : UnivClosed U tPi3Univ;
  p3_lower    : forall X, IsUptoMahlo X -> U tPi3Univ X;
  p3_sub      : forall A B, U tPi3Univ A -> U tPi3Univ B -> U tPi3Univ (tSubUniv A B);
  p3_sm       : forall F, U tPi3Univ (tSubMahlo F)
}.

Lemma step_pi3_sound {U allowLem} (hP : Pi3Closed U) : ExtSoundHandler U allowLem step_pi3_m.
Proof.
  intros N go goM fl1 rho env goal op k _ hgo h M_T M_v hE hST hSv.
  unfold step_pi3_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 heg h1; [| discriminate h1].
  destruct (is_stem_inv heg) as [p hp].
  assert (hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = TStem p).
  { rewrite <- (eval_goal_strip (ees_list _ _ _ _ _ hE)). exact hp. }
  destruct (eval_goal_sim (ees_core _ _ _ _ _ hE) hST hSv hp0) as [tv [vv [T [t [-> [hRT [hDT [hRt hDt]]]]]]]].
  rewrite hp in h1. cbn_p_in h1.
  exists T, t. split; [exact hRT | split; [exact hRt |]].
  sel_hyp_ h1 h2.
  - sel_hyp h2 hwp hstep; [| discriminate hstep].
    destruct (is_stem_inv hwp) as [pp hpp].
    assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem pp).
    { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
    destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDT) as [va [vf [TA [TF [-> [-> [hda _]]]]]]].
    rewrite hpp in hstep. cbn_p_in hstep.
    refine (ext_pi_intro_step_sound hgo hE hDT hDt _ hstep).
    intros huok A F hEq. unfold tPi in hEq. destruct (wait_pair_inv hEq) as [eA _]. subst A.
    assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
    { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
      exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
    exists 4, TLeaf. exact (is_ext_unit_sound (tag := 4) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) huok hdar).
  - sel_hyp_ h2 h3; [exact (ext_abs_var_sound hE hDT hDt h3) |].
    sel_hyp h3 hp3 h4; [| discriminate h4].
    pose proof (is_ext_unit_sound (tag := 4) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hp3 hDT) as ->.
    apply EE_Base. right. left.
    sel_hyp_ h4 h5; [exact (p3_lower _ hP t (is_upto_mahlo_v_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) h5 hDt)) |].
    sel_hyp_ h5 h6.
    + destruct (ext_subuniv_form_sound hgo hE hDT hDt h6) as [A [B [-> [hA hB]]]].
      exact (p3_sub _ hP A B hA hB).
    + sel_hyp_ h6 h7.
      * sel_hyp h7 hs h7f; [| discriminate h7f].
        destruct (is_stem_inv hs) as [Fv hFv].
        destruct (ext_ty_dat_sound (tag := 2) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hFv hDt) as [F [_ ->]].
        exact (p3_sm _ hP F).
      * exact (ext_univ_closure_sound (p3_ext_only _ hP) (p3_cl _ hP) hgo hE hDT hDt h7).
Qed.

Record ImpredClosed (U : Tree -> Tree -> Prop) : Prop := mkImpredClosed {
  ic_ext_only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat;
  ic_pred     : forall P, IsPredShape P -> U tIProp P;
  ic_eq       : forall a b, U tIProp (tEq a b);
  ic_sigma    : forall A F, U tIProp A -> (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U tIProp B) -> U tIProp (tSigma A F);
  ic_pi       : forall A F, (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U tIProp B) -> U tIProp (tPi A F)
}.

Lemma step_impred_sound {U allowLem} (hI : ImpredClosed U) : ExtSoundHandler U allowLem step_impred_m.
Proof.
  intros N go goM fl1 rho env goal op k _ hgo h M_T M_v hE hST hSv.
  unfold step_impred_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 heg h1; [| discriminate h1].
  destruct (is_stem_inv heg) as [p hp].
  assert (hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = TStem p).
  { rewrite <- (eval_goal_strip (ees_list _ _ _ _ _ hE)). exact hp. }
  destruct (eval_goal_sim (ees_core _ _ _ _ _ hE) hST hSv hp0) as [tv [vv [T [t [-> [hRT [hDT [hRt hDt]]]]]]]].
  rewrite hp in h1. cbn_p_in h1.
  exists T, t. split; [exact hRT | split; [exact hRt |]].
  sel_hyp_ h1 h2.
  - sel_hyp h2 hwp hstep; [| discriminate hstep].
    destruct (is_stem_inv hwp) as [pp hpp].
    assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem pp).
    { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
    destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDT) as [va [vf [TA [TF [-> [-> [hda _]]]]]]].
    rewrite hpp in hstep. cbn_p_in hstep.
    refine (ext_pi_intro_step_sound hgo hE hDT hDt _ hstep).
    intros huok A F hEq. unfold tPi in hEq. destruct (wait_pair_inv hEq) as [eA _]. subst A.
    assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
    { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
      exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
    exists 5, TLeaf. exact (is_ext_unit_sound (tag := 5) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) huok hdar).
  - sel_hyp_ h2 h3; [exact (ext_abs_var_sound hE hDT hDt h3) |].
    sel_hyp h3 hip h4; [| discriminate h4].
    pose proof (is_ext_unit_sound (tag := 5) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hip hDT) as ->.
    apply EE_Base. right. left.
    sel_hyp_ h4 h5; [exact (ic_pred _ hI t (Ty_is_pred_sound h5 hDt)) |].
    sel_hyp_ h5 h6.
    + destruct (is_stem_inv h6) as [pp hpp].
      rewrite (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)) in hpp.
      destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp hDt) as [_ [_ [ta [tb [_ [-> _]]]]]].
      exact (ic_eq _ hI ta tb).
    + sel_hyp_ h6 h7.
      * sel_hyp h7 hwp hfam; [| discriminate hfam].
        destruct (is_stem_inv hwp) as [pp hpp].
        assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Sigma_h vv = TStem pp).
        { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
        destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDt) as [va [vf [TA [TF [-> [-> [hda hdf]]]]]]].
        rewrite hpp in hfam. cbn_p_in hfam.
        destruct (ext_univ_fam_sound (ic_ext_only _ hI) hgo hE hDT hda hdf hfam) as [hA hB].
        exact (ic_sigma _ hI TA TF hA hB).
      * sel_hyp_ h7 h8.
        -- sel_hyp h8 hsym hhas; [| discriminate hhas].
           destruct (v_is_sym_inv hsym) as [y ->]. cbn_p_in hhas.
           destruct (ees_univ _ _ _ _ _ hE y tv hhas) as [tU [TU [hy [hUv hU]]]].
           pose proof (den_sym_inv hDt) as hy'. rewrite hy in hy'. injection hy' as <-.
           rewrite (den_det hUv hDT) in hU. exact hU.
        -- sel_hyp_ h8 h8b; [| discriminate h8b].
           sel_hyp h8b hwp hpi; [| discriminate hpi].
           destruct (is_stem_inv hwp) as [pp hpp].
           assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h vv = TStem pp).
           { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
           destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDt) as [va [vf [TA [TF [-> [-> [hda hdf]]]]]]].
           rewrite hpp in hpi. cbn_p_in hpi.
           refine (ic_pi _ hI TA TF (fun a B hdom hFB => _)).
           sel_hyp_ hpi hpi2; [| discriminate hpi2].
           sel_hyp hpi2 hk hgoB.
           ++ destruct (v_k_shaped_sound hk hdf) as [TB [-> hTB]].
              rewrite (evalsTo_det _ _ _ _ hFB (evals_K TB a)).
              destruct (Ops_call_k_ext_sound hgo hgoB (MDone tIProp) (MDone TB)
                hE (sim_den (DMDone rho hDT)) (sim_den (DMDone rho hTB))) as [Tu [TB' [h1a [h1b helB]]]].
              rewrite (mAdvance_det _ _ _ h1a (reaches_done _)) in helB.
              rewrite (mAdvance_det _ _ _ h1b (reaches_done _)) in helB.
              exact (extElem_extTy_inv helB).
           ++ assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
              { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
                exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
              assert (hE1 : ExtEnvSat U allowLem (rho ++ a :: nil) N (ext_assume_m env (resolve_head_m (natToTree 16) env va) (lenT rho))).
              { exact (ext_assume_sound (ic_ext_only _ hI) (extEnvSat_ext (ext_app rho (a :: nil)) hE)
                  (symAt_len rho a nil) (den_ext (ext_app rho (a :: nil)) hdar) hdom). }
              rewrite <- (lenT_snoc rho a) in hgoB.
              destruct (Ops_call_k_ext_sound hgo hgoB (MDone tIProp) (MRun TF a nil)
                hE1 (sim_den (DMDone _ (den_ext (ext_app rho (a :: nil)) hDT)))
                (sim_den (DMRun _ (den_ext (ext_app rho (a :: nil)) hdf) (DSym _ (symAt_len rho a nil)) (DSNil _))))
                as [Tu [B' [h1a [h1b helB]]]].
              rewrite (mAdvance_det _ _ _ h1a (reaches_done _)) in helB.
              rewrite (evalsTo_det _ _ _ _ h1b hFB) in helB.
              exact (extElem_extTy_inv helB).
Qed.

Record ClassicalClosed (U : Tree -> Tree -> Prop) (allowLem : Prop) : Prop := mkClassicalClosed {
  cc_ext_only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat;
  cc_s_cl     : forall j, UnivClosed U (tSetUniv j);
  cc_s_lower  : forall j X, IsUptoIProp X -> U (tSetUniv j) X;
  cc_s_cumul  : forall i j, i < j -> U (tSetUniv j) (tSetUniv i);
  cc_lem_ok   : allowLem;
  cc_ip_sound : forall P, U tIProp P -> IPropSem P
}.

Lemma den_Ty_v_fn {rho : list Tree} {a b ta tb : Tree} (ha : Den rho a ta) (hb : Den rho b tb) :
  Den rho (Ty_v_fn_m a b) (tFn ta tb).
Proof.
  assert (hk_den : forall x tx, Den rho x tx ->
      Den rho (selT (is_stem_m x) (TStem (TFork TLeaf (pair_fst_m x))) (TFork N1 (TFork (TStem TLeaf) x)))
              (TFork TLeaf tx)).
  { intros x tx hx.
    refine (selT_ind (P := fun r => Den rho r (TFork TLeaf tx)) (fun hs => _) (fun _ => DFork rho (DConc rho TLeaf) hx)).
    destruct (is_stem_inv hs) as [c ->]. rewrite (den_conc_inv hx). exact (DConc rho _). }
  pose proof (den_v_fork ha (hk_den b tb hb)) as h1.
  pose proof (hk_den _ _ h1) as h2.
  unfold Ty_v_fn_m.
  refine (selT_ind (P := fun r => Den rho r (tFn ta tb)) (fun hs => _) (fun _ => DFork rho (DConc rho (TStem KernelTree.t_Pi_h)) h2)).
  destruct (is_stem_inv hs) as [c hc].
  rewrite hc in h2 |- *. unfold tFn, tPi. rewrite (den_conc_inv h2). exact (DConc rho _).
Qed.

Lemma step_classical_sound {U allowLem} (hC : ClassicalClosed U allowLem) :
  ExtSoundHandler U allowLem step_classical_m.
Proof.
  intros N go goM fl1 rho env goal op k _ hgo h M_T M_v hE hST hSv.
  unfold step_classical_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 heg h1; [| discriminate h1].
  destruct (is_stem_inv heg) as [p hp].
  assert (hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = TStem p).
  { rewrite <- (eval_goal_strip (ees_list _ _ _ _ _ hE)). exact hp. }
  destruct (eval_goal_sim (ees_core _ _ _ _ _ hE) hST hSv hp0) as [tv [vv [T [t [-> [hRT [hDT [hRt hDt]]]]]]]].
  rewrite hp in h1. cbn_p_in h1.
  exists T, t. split; [exact hRT | split; [exact hRt |]].
  sel_hyp_ h1 h2.
  - sel_hyp h2 hwp hstep; [| discriminate hstep].
    destruct (is_stem_inv hwp) as [pp hpp].
    assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem pp).
    { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
    destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDT) as [va [vf [TA [TF [-> [-> [hda _]]]]]]].
    rewrite hpp in hstep. cbn_p_in hstep.
    refine (ext_pi_intro_step_sound hgo hE hDT hDt _ hstep).
    intros huok A F hEq. unfold tPi in hEq. destruct (wait_pair_inv hEq) as [eA _]. subst A.
    assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
    { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
      exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
    destruct (is_stem_inv huok) as [lv hlv].
    destruct (ext_set_level_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hlv hdar) as [j [_ he]].
    exists 6, (natToTree j). exact he.
  - sel_hyp_ h2 h3; [exact (ext_abs_var_sound hE hDT hDt h3) |].
    sel_hyp h3 hset h4.
    + destruct (is_stem_inv hset) as [lv hlv].
      destruct (ext_set_level_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hlv hDT) as [lvl [-> ->]].
      rewrite hlv in h4. cbn_p_in h4.
      apply EE_Base. right. left.
      sel_hyp_ h4 h5; [exact (cc_s_lower _ _ hC lvl t (is_upto_iprop_v_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) h5 hDt)) |].
      sel_hyp_ h5 h6.
      * sel_hyp h6 hs hlt; [| discriminate hlt].
        destruct (is_stem_inv hs) as [lvj hlvj].
        destruct (ext_set_level_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hlvj hDt) as [j [-> ->]].
        rewrite hlvj in hlt. cbn_p_in hlt.
        exact (cc_s_cumul _ _ hC j lvl (nat_lt_sound _ _ hlt)).
      * exact (ext_univ_closure_sound (cc_ext_only _ _ hC) (cc_s_cl _ _ hC lvl) hgo hE hDT hDt h6).
    + sel_hyp_ h4 hlem; [| discriminate hlem].
      sel_hyp hlem hwp h6; [| discriminate h6].
      destruct (is_stem_inv hwp) as [pp hpp].
      assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem pp).
      { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
      destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDT) as [vdom [vfam [Tdom [Tfam [-> [-> [hddom hdfam]]]]]]].
      rewrite hpp in h6. cbn_p_in h6.
      destruct (and_inv h6) as [hk h7].
      destruct (v_k_shaped_sound hk hdfam) as [TP [-> hDP]].
      destruct (and_inv h7) as [heq1 h8]. destruct (and_inv h8) as [heq2 hgoP].
      pose proof (tree_eq_inv _ _ heq1) as e1. rewrite (check_eq_go_strip _ _ _ (ees_list _ _ _ _ _ hE)) in e1.
      pose proof (den_Ty_v_fn (den_Ty_v_fn hDP (DConc rho tEmpty)) (DConc rho tEmpty)) as hDexp.
      rewrite (proj1 (check_eq_sound (ees_core _ _ _ _ _ hE) fl1 hddom hDexp) e1).
      pose proof (tree_eq_inv _ _ heq2) as e2. rewrite (check_eq_go_strip _ _ _ (ees_list _ _ _ _ _ hE)) in e2.
      rewrite (proj1 (check_eq_sound (ees_core _ _ _ _ _ hE) fl1 hDt (DConc rho tLemWitness)) e2).
      destruct (Ops_call_k_ext_sound hgo hgoP (MDone tIProp) (MDone TP)
        hE (sim_den (DMDone rho (DConc rho tIProp))) (sim_den (DMDone rho hDP))) as [Tu [TP' [h1a [h1b helP]]]].
      rewrite (mAdvance_det _ _ _ h1a (reaches_done _)) in helP.
      rewrite (mAdvance_det _ _ _ h1b (reaches_done _)) in helP.
      apply EE_Base. right. right.
      split; [exact (cc_lem_ok _ _ hC) |].
      exists TP. exact (conj (cc_ip_sound _ _ hC TP (extElem_extTy_inv helP)) (conj eq_refl eq_refl)).
Qed.

Record TGClosed (U : Tree -> Tree -> Prop) : Prop := mkTGClosed {
  tg_ext_only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat;
  tg_cl       : forall X, UnivClosed U (tGrothUniv X);
  tg_seed_cl  : forall X, (IsUptoSet X \/ exists Y, X = tGrothUniv Y) -> U (tGrothUniv X) X;
  tg_lower_cl : forall X v, IsUptoSet v -> U (tGrothUniv X) v;
  tg_cumul_cl : forall Y v, U (tGrothUniv Y) v -> U (tGrothUniv (tGrothUniv Y)) v
}.

Lemma step_tg_sound {U allowLem} (hG : TGClosed U) : ExtSoundHandler U allowLem step_tg_m.
Proof.
  intros N go goM fl1 rho env goal op k _ hgo h M_T M_v hE hST hSv.
  unfold step_tg_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 heg h1; [| discriminate h1].
  destruct (is_stem_inv heg) as [p hp].
  assert (hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = TStem p).
  { rewrite <- (eval_goal_strip (ees_list _ _ _ _ _ hE)). exact hp. }
  destruct (eval_goal_sim (ees_core _ _ _ _ _ hE) hST hSv hp0) as [tv [vv [T [t [-> [hRT [hDT [hRt hDt]]]]]]]].
  rewrite hp in h1. cbn_p_in h1.
  exists T, t. split; [exact hRT | split; [exact hRt |]].
  sel_hyp_ h1 h2.
  - sel_hyp h2 hwp hstep; [| discriminate hstep].
    destruct (is_stem_inv hwp) as [pp hpp].
    assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem pp).
    { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
    destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDT) as [va [vf [TA [TF [-> [-> [hda _]]]]]]].
    rewrite hpp in hstep. cbn_p_in hstep.
    refine (ext_pi_intro_step_sound hgo hE hDT hDt _ hstep).
    intros huok A F hEq. unfold tPi in hEq. destruct (wait_pair_inv hEq) as [eA _]. subst A.
    assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
    { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
      exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
    destruct (is_ext_val_sound (tag := 7) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) huok hdar) as [d hd].
    exists 7, d. exact hd.
  - sel_hyp_ h2 h3; [exact (ext_abs_var_sound hE hDT hDt h3) |].
    sel_hyp h3 hg h4; [| discriminate h4].
    destruct (is_stem_inv hg) as [sv hsv].
    destruct (ext_ty_dat_sound (tag := 7) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hsv hDT) as [X [hX ->]].
    rewrite hsv in h4. cbn_p_in h4.
    apply EE_Base. right. left.
    sel_hyp_ h4 h5.
    + destruct (and_inv h5) as [heqc hor].
      pose proof (tree_eq_inv _ _ heqc) as heq. rewrite (check_eq_go_strip _ _ _ (ees_list _ _ _ _ _ hE)) in heq.
      rewrite (proj1 (check_eq_sound (ees_core _ _ _ _ _ hE) fl1 hDt hX) heq).
      destruct (or_inv hor) as [hs1 | hs2].
      * exact (tg_seed_cl _ hG X (or_introl (is_upto_set_v_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hs1 hX))).
      * destruct (is_ext_val_sound (tag := 7) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hs2 hX) as [Y hY].
        exact (tg_seed_cl _ hG X (or_intror (ex_intro _ Y hY))).
    + sel_hyp_ h5 h6; [exact (tg_lower_cl _ hG X t (is_upto_set_v_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) h6 hDt)) |].
      sel_hyp_ h6 h7.
      * destruct (and_inv h7) as [hgX hgo1].
        destruct (is_ext_val_sound (tag := 7) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hgX hX) as [Y ->].
        destruct (Ops_call_k_ext_sound hgo hgo1 (MDone (tGrothUniv Y)) (MDone t)
          hE (sim_den (DMDone rho hX)) (sim_den (DMDone rho hDt))) as [Tu [t' [h1a [h1b helt]]]].
        rewrite (mAdvance_det _ _ _ h1a (reaches_done _)) in helt.
        rewrite (mAdvance_det _ _ _ h1b (reaches_done _)) in helt.
        exact (tg_cumul_cl _ hG Y t (extElem_extTy_inv helt)).
      * exact (ext_univ_closure_sound (tg_ext_only _ hG) (tg_cl _ hG X) hgo hE hDT hDt h7).
Qed.

Record LCUnivClosed (U : Tree -> Tree -> Prop) (tag : nat) (Lower : Tree -> Prop) : Prop := mkLCUnivClosed {
  lc_ext_only : forall T v, U T v -> exists tg d, T = tExtTy tg d;
  lc_cl       : UnivClosed U (tExtTy tag TLeaf);
  lc_lower    : forall X, Lower X -> U (tExtTy tag TLeaf) X;
  lc_groth    : forall X, U (tExtTy tag TLeaf) X -> U (tExtTy tag TLeaf) (tGrothUniv X)
}.

Lemma step_lc_mahlo_sound {U allowLem} (hL : LCUnivClosed U 8 IsUptoSet) :
  ExtSoundHandler U allowLem step_lc_mahlo_m.
Proof.
  intros N go goM fl1 rho env goal op k _ hgo h M_T M_v hE hST hSv.
  unfold step_lc_mahlo_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 heg h1; [| discriminate h1].
  destruct (is_stem_inv heg) as [p hp].
  assert (hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = TStem p).
  { rewrite <- (eval_goal_strip (ees_list _ _ _ _ _ hE)). exact hp. }
  destruct (eval_goal_sim (ees_core _ _ _ _ _ hE) hST hSv hp0) as [tv [vv [T [t [-> [hRT [hDT [hRt hDt]]]]]]]].
  rewrite hp in h1. cbn_p_in h1.
  exists T, t. split; [exact hRT | split; [exact hRt |]].
  sel_hyp_ h1 h2.
  - sel_hyp h2 hwp hstep; [| discriminate hstep].
    destruct (is_stem_inv hwp) as [pp hpp].
    assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem pp).
    { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
    destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDT) as [va [vf [TA [TF [-> [-> [hda _]]]]]]].
    rewrite hpp in hstep. cbn_p_in hstep.
    refine (ext_pi_intro_step_sound hgo hE hDT hDt _ hstep).
    intros huok A F hEq. unfold tPi in hEq. destruct (wait_pair_inv hEq) as [eA _]. subst A.
    assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
    { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
      exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
    exists 8, TLeaf. exact (is_ext_unit_sound (tag := 8) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) huok hdar).
  - sel_hyp_ h2 h3; [exact (ext_abs_var_sound hE hDT hDt h3) |].
    sel_hyp h3 hu h4; [| discriminate h4].
    pose proof (is_ext_unit_sound (tag := 8) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hu hDT) as ->.
    apply EE_Base. right. left.
    sel_hyp_ h4 h5; [exact (lc_lower _ _ _ hL t (is_upto_set_v_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) h5 hDt)) |].
    sel_hyp_ h5 h6.
    + destruct (ext_groth_form_sound hgo hE hDT hDt h6) as [X [-> hX]]. exact (lc_groth _ _ _ hL X hX).
    + exact (ext_univ_closure_sound (lc_ext_only _ _ _ hL) (lc_cl _ _ _ hL) hgo hE hDT hDt h6).
Qed.

Lemma step_meas_sound {U allowLem} (hL : LCUnivClosed U 9 IsUptoBigMahlo) :
  ExtSoundHandler U allowLem step_meas_m.
Proof.
  intros N go goM fl1 rho env goal op k _ hgo h M_T M_v hE hST hSv.
  unfold step_meas_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 heg h1; [| discriminate h1].
  destruct (is_stem_inv heg) as [p hp].
  assert (hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = TStem p).
  { rewrite <- (eval_goal_strip (ees_list _ _ _ _ _ hE)). exact hp. }
  destruct (eval_goal_sim (ees_core _ _ _ _ _ hE) hST hSv hp0) as [tv [vv [T [t [-> [hRT [hDT [hRt hDt]]]]]]]].
  rewrite hp in h1. cbn_p_in h1.
  exists T, t. split; [exact hRT | split; [exact hRt |]].
  sel_hyp_ h1 h2.
  - sel_hyp h2 hwp hstep; [| discriminate hstep].
    destruct (is_stem_inv hwp) as [pp hpp].
    assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem pp).
    { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
    destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDT) as [va [vf [TA [TF [-> [-> [hda _]]]]]]].
    rewrite hpp in hstep. cbn_p_in hstep.
    refine (ext_pi_intro_step_sound hgo hE hDT hDt _ hstep).
    intros huok A F hEq. unfold tPi in hEq. destruct (wait_pair_inv hEq) as [eA _]. subst A.
    assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
    { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
      exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
    exists 9, TLeaf. exact (is_ext_unit_sound (tag := 9) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) huok hdar).
  - sel_hyp_ h2 h3; [exact (ext_abs_var_sound hE hDT hDt h3) |].
    sel_hyp h3 hu h4; [| discriminate h4].
    pose proof (is_ext_unit_sound (tag := 9) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hu hDT) as ->.
    apply EE_Base. right. left.
    sel_hyp_ h4 h5; [exact (lc_lower _ _ _ hL t (is_upto_big_mahlo_v_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) h5 hDt)) |].
    sel_hyp_ h5 h6.
    + destruct (ext_groth_form_sound hgo hE hDT hDt h6) as [X [-> hX]]. exact (lc_groth _ _ _ hL X hX).
    + exact (ext_univ_closure_sound (lc_ext_only _ _ _ hL) (lc_cl _ _ _ hL) hgo hE hDT hDt h6).
Qed.

Lemma step_woodin_sound {U allowLem} (hL : LCUnivClosed U 10 IsUptoMeas) :
  ExtSoundHandler U allowLem step_woodin_m.
Proof.
  intros N go goM fl1 rho env goal op k _ hgo h M_T M_v hE hST hSv.
  unfold step_woodin_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 heg h1; [| discriminate h1].
  destruct (is_stem_inv heg) as [p hp].
  assert (hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = TStem p).
  { rewrite <- (eval_goal_strip (ees_list _ _ _ _ _ hE)). exact hp. }
  destruct (eval_goal_sim (ees_core _ _ _ _ _ hE) hST hSv hp0) as [tv [vv [T [t [-> [hRT [hDT [hRt hDt]]]]]]]].
  rewrite hp in h1. cbn_p_in h1.
  exists T, t. split; [exact hRT | split; [exact hRt |]].
  sel_hyp_ h1 h2.
  - sel_hyp h2 hwp hstep; [| discriminate hstep].
    destruct (is_stem_inv hwp) as [pp hpp].
    assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem pp).
    { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
    destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDT) as [va [vf [TA [TF [-> [-> [hda _]]]]]]].
    rewrite hpp in hstep. cbn_p_in hstep.
    refine (ext_pi_intro_step_sound hgo hE hDT hDt _ hstep).
    intros huok A F hEq. unfold tPi in hEq. destruct (wait_pair_inv hEq) as [eA _]. subst A.
    assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
    { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
      exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
    exists 10, TLeaf. exact (is_ext_unit_sound (tag := 10) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) huok hdar).
  - sel_hyp_ h2 h3; [exact (ext_abs_var_sound hE hDT hDt h3) |].
    sel_hyp h3 hu h4; [| discriminate h4].
    pose proof (is_ext_unit_sound (tag := 10) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hu hDT) as ->.
    apply EE_Base. right. left.
    sel_hyp_ h4 h5; [exact (lc_lower _ _ _ hL t (is_upto_meas_v_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) h5 hDt)) |].
    sel_hyp_ h5 h6.
    + destruct (ext_groth_form_sound hgo hE hDT hDt h6) as [X [-> hX]]. exact (lc_groth _ _ _ hL X hX).
    + exact (ext_univ_closure_sound (lc_ext_only _ _ _ hL) (lc_cl _ _ _ hL) hgo hE hDT hDt h6).
Qed.

Lemma step_vopenka_sound {U allowLem} (hL : LCUnivClosed U 11 IsUptoWoodin) :
  ExtSoundHandler U allowLem step_vopenka_m.
Proof.
  intros N go goM fl1 rho env goal op k _ hgo h M_T M_v hE hST hSv.
  unfold step_vopenka_m in h. cbn_p_in h.
  sel_hyp_ h h0; [| discriminate h0].
  sel_hyp h0 heg h1; [| discriminate h1].
  destruct (is_stem_inv heg) as [p hp].
  assert (hp0 : eval_goal_m fl1 (strip_ext_env_m env) goal (pair_snd_m op) = TStem p).
  { rewrite <- (eval_goal_strip (ees_list _ _ _ _ _ hE)). exact hp. }
  destruct (eval_goal_sim (ees_core _ _ _ _ _ hE) hST hSv hp0) as [tv [vv [T [t [-> [hRT [hDT [hRt hDt]]]]]]]].
  rewrite hp in h1. cbn_p_in h1.
  exists T, t. split; [exact hRT | split; [exact hRt |]].
  sel_hyp_ h1 h2.
  - sel_hyp h2 hwp hstep; [| discriminate hstep].
    destruct (is_stem_inv hwp) as [pp hpp].
    assert (hpp0 : Ty_wait_pair_m (strip_ext_env_m env) KernelTree.t_Pi_h tv = TStem pp).
    { rewrite <- (Ty_wait_pair_strip (ees_list _ _ _ _ _ hE)). exact hpp. }
    destruct (Ty_wait_pair_sound (ees_core _ _ _ _ _ hE) hpp0 hDT) as [va [vf [TA [TF [-> [-> [hda _]]]]]]].
    rewrite hpp in hstep. cbn_p_in hstep.
    refine (ext_pi_intro_step_sound hgo hE hDT hDt _ hstep).
    intros huok A F hEq. unfold tPi in hEq. destruct (wait_pair_inv hEq) as [eA _]. subst A.
    assert (hdar : Den rho (resolve_head_m (natToTree 16) env va) TA).
    { rewrite (resolve_head_strip _ _ (ees_list _ _ _ _ _ hE)).
      exact (resolve_sound (ees_core _ _ _ _ _ hE) (natToTree 16) hda). }
    exists 11, TLeaf. exact (is_ext_unit_sound (tag := 11) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) huok hdar).
  - sel_hyp_ h2 h3; [exact (ext_abs_var_sound hE hDT hDt h3) |].
    sel_hyp h3 hu h4; [| discriminate h4].
    pose proof (is_ext_unit_sound (tag := 11) (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) hu hDT) as ->.
    apply EE_Base. right. left.
    sel_hyp_ h4 h5; [exact (lc_lower _ _ _ hL t (is_upto_woodin_v_sound (ees_list _ _ _ _ _ hE) (ees_core _ _ _ _ _ hE) h5 hDt)) |].
    sel_hyp_ h5 h6.
    + destruct (ext_groth_form_sound hgo hE hDT hDt h6) as [X [-> hX]]. exact (lc_groth _ _ _ hL X hX).
    + exact (ext_univ_closure_sound (lc_ext_only _ _ _ hL) (lc_cl _ _ _ hL) hgo hE hDT hDt h6).
Qed.

(* ================================================================ *)
(* 7. Unconditional Soundness for Tiers 1-4 (`H_SUPER .. H_IMPRED`) *)
(* ================================================================ *)

Definition UncondUniv (T v : Tree) : Prop :=
  (T = tSuperUniv /\ SuperSem v) \/
  (exists A B, T = tSubUniv A B /\ SubUnivSem A B v) \/
  (T = tMahlo /\ MahloSem v) \/
  (exists F, T = tSubMahlo F /\ SubMahloSem F v) \/
  (T = tPi3Univ /\ Pi3Sem v) \/
  (T = tIProp /\ IPropSem v).

Lemma uncondUniv_ext_only : forall T v, UncondUniv T v -> exists tag dat, T = tExtTy tag dat.
Proof.
  intros T v [[-> _] | [[A [B [-> _]]] | [[-> _] | [[F [-> _]] | [[-> _] | [-> _]]]]]].
  - exists 1, TLeaf. reflexivity.
  - exists 0, (TFork A B). reflexivity.
  - exists 3, TLeaf. reflexivity.
  - exists 2, F. reflexivity.
  - exists 4, TLeaf. reflexivity.
  - exists 5, TLeaf. reflexivity.
Qed.

Ltac inv_extTy e := destruct (extTy_inj e) as [? ?]; subst; try discriminate.

Lemma uncond_super_inv {v} (h : UncondUniv tSuperUniv v) : SuperSem v.
Proof.
  destruct h as [[_ h] | [[A [B [e _]]] | [[e _] | [[F [e _]] | [[e _] | [e _]]]]]];
    [exact h | ..]; exfalso; inv_extTy e.
Qed.

Lemma uncond_subuniv_inv {A B v} (h : UncondUniv (tSubUniv A B) v) : SubUnivSem A B v.
Proof.
  destruct h as [[e _] | [[A' [B' [e h]]] | [[e _] | [[F [e _]] | [[e _] | [e _]]]]]];
    [exfalso; inv_extTy e | | exfalso; inv_extTy e | exfalso; inv_extTy e | exfalso; inv_extTy e | exfalso; inv_extTy e].
  destruct (extTy_inj e) as [_ hfk]. injection hfk as <- <-. exact h.
Qed.

Lemma uncond_mahlo_inv {v} (h : UncondUniv tMahlo v) : MahloSem v.
Proof.
  destruct h as [[e _] | [[A [B [e _]]] | [[_ h] | [[F [e _]] | [[e _] | [e _]]]]]];
    [.. | exact h | | |]; try (exfalso; inv_extTy e).
Qed.

Lemma uncond_submahlo_inv {F v} (h : UncondUniv (tSubMahlo F) v) : SubMahloSem F v.
Proof.
  destruct h as [[e _] | [[A [B [e _]]] | [[e _] | [[F' [e h]] | [[e _] | [e _]]]]]];
    [exfalso; inv_extTy e | exfalso; inv_extTy e | exfalso; inv_extTy e | | exfalso; inv_extTy e | exfalso; inv_extTy e].
  destruct (extTy_inj e) as [_ he]. subst F'. exact h.
Qed.

Lemma uncond_pi3_inv {v} (h : UncondUniv tPi3Univ v) : Pi3Sem v.
Proof.
  destruct h as [[e _] | [[A [B [e _]]] | [[e _] | [[F [e _]] | [[_ h] | [e _]]]]]];
    try (exfalso; inv_extTy e).
  exact h.
Qed.

Lemma uncond_iprop_inv {v} (h : UncondUniv tIProp v) : IPropSem v.
Proof.
  destruct h as [[e _] | [[A [B [e _]]] | [[e _] | [[F [e _]] | [[e _] | [_ h]]]]]];
    try (exfalso; inv_extTy e).
  exact h.
Qed.

Lemma uncond_superClosed : SuperClosed UncondUniv.
Proof.
  refine (mkSuperClosed _ uncondUniv_ext_only _ _ _ _ _ _).
  - refine (mkUnivClosed _ _ (fun P h => or_introl (conj eq_refl (SS_Pred P h)))
      (fun a b => or_introl (conj eq_refl (SS_Eq a b))) _ _ _).
    + intros A F hA hB. left. split; [reflexivity |].
      exact (SS_Sigma A F (uncond_super_inv hA) (fun a B hc hFB => uncond_super_inv (hB a B (or_introl hc) hFB))).
    + intros A F hA hB. left. split; [reflexivity |].
      exact (SS_Pi A F (uncond_super_inv hA) (fun a B hc hFB => uncond_super_inv (hB a B (or_introl hc) hFB))).
    + intros A F hA hB. left. split; [reflexivity |].
      exact (SS_W A F (uncond_super_inv hA) (fun a B hc hFB => uncond_super_inv (hB a B (or_introl hc) hFB))).
  - intro k. left. exact (conj eq_refl (SS_Univ k)).
  - intros A B hA hB. left. exact (conj eq_refl (SS_SubUniv A B (uncond_super_inv hA) (uncond_super_inv hB))).
  - intros A B.
    refine (mkUnivClosed _ _ (fun P h => or_intror (or_introl (ex_intro _ A (ex_intro _ B (conj eq_refl (SUS_Pred A B P h))))))
      (fun a b => or_intror (or_introl (ex_intro _ A (ex_intro _ B (conj eq_refl (SUS_Eq A B a b)))))) _ _ _).
    + intros A0 F hA hB. right. left. exists A, B. split; [reflexivity |].
      exact (SUS_Sigma A B A0 F (uncond_subuniv_inv hA) (fun a B0 hc hFB => uncond_subuniv_inv (hB a B0 (or_introl hc) hFB))).
    + intros A0 F hA hB. right. left. exists A, B. split; [reflexivity |].
      exact (SUS_Pi A B A0 F (uncond_subuniv_inv hA) (fun a B0 hc hFB => uncond_subuniv_inv (hB a B0 (or_introl hc) hFB))).
    + intros A0 F hA hB. right. left. exists A, B. split; [reflexivity |].
      exact (SUS_W A B A0 F (uncond_subuniv_inv hA) (fun a B0 hc hFB => uncond_subuniv_inv (hB a B0 (or_introl hc) hFB))).
  - intros A B. right. left. exists A, B. exact (conj eq_refl (SUS_SeedL A B)).
  - intros A B. right. left. exists A, B. exact (conj eq_refl (SUS_SeedR A B)).
Qed.

Lemma uncond_mahloClosed : MahloClosed UncondUniv.
Proof.
  refine (mkMahloClosed _ uncondUniv_ext_only _ _ _ _ _ _ _).
  - refine (mkUnivClosed _ _
      (fun P h => or_intror (or_intror (or_introl (conj eq_refl (MS_Pred P h)))))
      (fun a b => or_intror (or_intror (or_introl (conj eq_refl (MS_Eq a b))))) _ _ _).
    + intros A F hA hB. right. right. left. split; [reflexivity |].
      refine (MS_Sigma A F (uncond_mahlo_inv hA) (fun a B hd hFB => uncond_mahlo_inv (hB a B _ hFB))).
      destruct hd as [hc | [-> hs]]; [left; exact hc | right; left; exact (conj eq_refl hs)].
    + intros A F hA hB. right. right. left. split; [reflexivity |].
      refine (MS_Pi A F (uncond_mahlo_inv hA) (fun a B hd hFB => uncond_mahlo_inv (hB a B _ hFB))).
      destruct hd as [hc | [-> hs]]; [left; exact hc | right; left; exact (conj eq_refl hs)].
    + intros A F hA hB. right. right. left. split; [reflexivity |].
      refine (MS_W A F (uncond_mahlo_inv hA) (fun a B hd hFB => uncond_mahlo_inv (hB a B _ hFB))).
      destruct hd as [hc | [-> hs]]; [left; exact hc | right; left; exact (conj eq_refl hs)].
  - intros X hX. right. right. left. exact (conj eq_refl (MS_Lower X hX)).
  - intros A B hA hB. right. right. left. exact (conj eq_refl (MS_SubUniv A B (uncond_mahlo_inv hA) (uncond_mahlo_inv hB))).
  - intro F. right. right. left. exact (conj eq_refl (MS_SubMahlo F)).
  - intro F.
    refine (mkUnivClosed _ _
      (fun P h => or_intror (or_intror (or_intror (or_introl (ex_intro _ F (conj eq_refl (SMS_Pred F P h)))))))
      (fun a b => or_intror (or_intror (or_intror (or_introl (ex_intro _ F (conj eq_refl (SMS_Eq F a b))))))) _ _ _).
    + intros A G hA hB. right. right. right. left. exists F. split; [reflexivity |].
      refine (SMS_Sigma F A G (uncond_submahlo_inv hA) (fun a B hd hFB => uncond_submahlo_inv (hB a B _ hFB))).
      destruct hd as [hc | [-> hs]]; [left; exact hc | right; left; exact (conj eq_refl hs)].
    + intros A G hA hB. right. right. right. left. exists F. split; [reflexivity |].
      refine (SMS_Pi F A G (uncond_submahlo_inv hA) (fun a B hd hFB => uncond_submahlo_inv (hB a B _ hFB))).
      destruct hd as [hc | [-> hs]]; [left; exact hc | right; left; exact (conj eq_refl hs)].
    + intros A G hA hB. right. right. right. left. exists F. split; [reflexivity |].
      refine (SMS_W F A G (uncond_submahlo_inv hA) (fun a B hd hFB => uncond_submahlo_inv (hB a B _ hFB))).
      destruct hd as [hc | [-> hs]]; [left; exact hc | right; left; exact (conj eq_refl hs)].
  - intros F X hX. right. right. right. left. exists F. exact (conj eq_refl (SMS_Lower F X hX)).
  - intros F X Y hX hFY. right. right. right. left. exists F. exact (conj eq_refl (SMS_Reflect F X Y (uncond_submahlo_inv hX) hFY)).
Qed.

Lemma uncond_pi3Closed : Pi3Closed UncondUniv.
Proof.
  refine (mkPi3Closed _ uncondUniv_ext_only _ _ _ _).
  - refine (mkUnivClosed _ _
      (fun P h => or_intror (or_intror (or_intror (or_intror (or_introl (conj eq_refl (P3S_Pred P h)))))))
      (fun a b => or_intror (or_intror (or_intror (or_intror (or_introl (conj eq_refl (P3S_Eq a b))))))) _ _ _).
    + intros A F hA hB. right. right. right. right. left. split; [reflexivity |].
      refine (P3S_Sigma A F (uncond_pi3_inv hA) (fun a B hd hFB => uncond_pi3_inv (hB a B _ hFB))).
      destruct hd as [hc | [[-> hs] | [-> hm]]];
        [left; exact hc | right; left; exact (conj eq_refl hs) | right; right; right; left; exact (conj eq_refl hm)].
    + intros A F hA hB. right. right. right. right. left. split; [reflexivity |].
      refine (P3S_Pi A F (uncond_pi3_inv hA) (fun a B hd hFB => uncond_pi3_inv (hB a B _ hFB))).
      destruct hd as [hc | [[-> hs] | [-> hm]]];
        [left; exact hc | right; left; exact (conj eq_refl hs) | right; right; right; left; exact (conj eq_refl hm)].
    + intros A F hA hB. right. right. right. right. left. split; [reflexivity |].
      refine (P3S_W A F (uncond_pi3_inv hA) (fun a B hd hFB => uncond_pi3_inv (hB a B _ hFB))).
      destruct hd as [hc | [[-> hs] | [-> hm]]];
        [left; exact hc | right; left; exact (conj eq_refl hs) | right; right; right; left; exact (conj eq_refl hm)].
  - intros X hX. right. right. right. right. left. exact (conj eq_refl (P3S_Lower X hX)).
  - intros A B hA hB. right. right. right. right. left. exact (conj eq_refl (P3S_SubUniv A B (uncond_pi3_inv hA) (uncond_pi3_inv hB))).
  - intro F. right. right. right. right. left. exact (conj eq_refl (P3S_SubMahlo F)).
Qed.

Lemma uncond_impredClosed : ImpredClosed UncondUniv.
Proof.
  refine (mkImpredClosed _ uncondUniv_ext_only
    (fun P h => or_intror (or_intror (or_intror (or_intror (or_intror (conj eq_refl (IPS_Pred P h)))))))
    (fun a b => or_intror (or_intror (or_intror (or_intror (or_intror (conj eq_refl (IPS_Eq a b))))))) _ _).
  - intros A F hA hB. right. right. right. right. right. split; [reflexivity |].
    exact (IPS_Sigma A F (uncond_iprop_inv hA) (fun a B hc hFB => uncond_iprop_inv (hB a B (or_introl hc) hFB))).
  - intros A F hB. right. right. right. right. right. split; [reflexivity |].
    refine (IPS_Pi A F (fun a B hd hFB => uncond_iprop_inv (hB a B _ hFB))).
    destruct hd as [hc | [[-> hs] | [[-> hm] | [[-> hp3] | [-> hpr]]]]].
    + left. exact hc.
    + right. left. exact (conj eq_refl hs).
    + right. right. right. left. exact (conj eq_refl hm).
    + right. right. right. right. right. left. exact (conj eq_refl hp3).
    + right. right. right. right. right. right. exact (conj eq_refl (IPS_Pred a hpr)).
Qed.

Lemma H_SUPER_uncond_sound  : ExtSoundHandler UncondUniv False H_SUPER_m.
Proof. exact (handle_ext_sound (step_super_sound uncond_superClosed) h_ext_core_sound). Qed.

Lemma H_MAHLO_uncond_sound  : ExtSoundHandler UncondUniv False H_MAHLO_m.
Proof. exact (handle_ext_sound (step_mahlo_sound uncond_mahloClosed) H_SUPER_uncond_sound). Qed.

Lemma H_PI3_uncond_sound    : ExtSoundHandler UncondUniv False H_PI3_m.
Proof. exact (handle_ext_sound (step_pi3_sound uncond_pi3Closed) H_MAHLO_uncond_sound). Qed.

Lemma H_IMPRED_uncond_sound : ExtSoundHandler UncondUniv False H_IMPRED_m.
Proof. exact (handle_ext_sound (step_impred_sound uncond_impredClosed) H_PI3_uncond_sound). Qed.

Lemma power_uncond_elem {tier fuel T v pf} (hle : tierLe tier pImpred)
  (h : PowerChecks tier fuel T v pf) :
  ExtElem UncondUniv False (flen (natToTree fuel)) T v.
Proof.
  destruct tier; unfold tierLe, tierRank in hle;
    try now (exfalso; repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end; inversion hle).
  - exact (check_eff_ext_m_sound H_SUPER_uncond_sound (eq_sym (check_eff_eval H_SUPER_l1 H_SUPER_l2 h))).
  - exact (check_eff_ext_m_sound H_MAHLO_uncond_sound (eq_sym (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h))).
  - exact (check_eff_ext_m_sound H_PI3_uncond_sound (eq_sym (check_eff_eval H_PI3_l1 H_PI3_l2 h))).
  - exact (check_eff_ext_m_sound H_IMPRED_uncond_sound (eq_sym (check_eff_eval H_IMPRED_l1 H_IMPRED_l2 h))).
Qed.

Lemma no_self_superSem : ~ SuperSem tSuperUniv.
Proof.
  intro h. remember tSuperUniv as T eqn:heq. destruct h as [k | P hP | a b | A F _ _ | A F _ _ | A F _ _ | A B _ _].
  - exact (extTy_ne_univ 1 TLeaf k (eq_sym heq)).
  - subst P. exact (extTy_not_pred 1 TLeaf hP).
  - exact (extTy_ne_eq 1 TLeaf a b (eq_sym heq)).
  - exact (extTy_ne_sigma 1 TLeaf A F (eq_sym heq)).
  - exact (extTy_ne_pi 1 TLeaf A F (eq_sym heq)).
  - exact (extTy_ne_w 1 TLeaf A F (eq_sym heq)).
  - inv_extTy heq.
Qed.

Lemma no_self_mahloSem : ~ MahloSem tMahlo.
Proof.
  intro h. remember tMahlo as T eqn:heq. destruct h as [X hX | P hP | a b | A F _ _ | A F _ _ | A F _ _ | A B _ _ | F].
  - subst X. destruct hX as [[k hk] | hs]; [exact (extTy_ne_univ 3 TLeaf k hk) | inv_extTy hs].
  - subst P. exact (extTy_not_pred 3 TLeaf hP).
  - exact (extTy_ne_eq 3 TLeaf a b (eq_sym heq)).
  - exact (extTy_ne_sigma 3 TLeaf A F (eq_sym heq)).
  - exact (extTy_ne_pi 3 TLeaf A F (eq_sym heq)).
  - exact (extTy_ne_w 3 TLeaf A F (eq_sym heq)).
  - inv_extTy heq.
  - inv_extTy heq.
Qed.

Lemma no_self_pi3Sem : ~ Pi3Sem tPi3Univ.
Proof.
  intro h. remember tPi3Univ as T eqn:heq. destruct h as [X hX | P hP | a b | A F _ _ | A F _ _ | A F _ _ | A B _ _ | F].
  - subst X. destruct hX as [[[k hk] | hs] | hm];
      [exact (extTy_ne_univ 4 TLeaf k hk) | inv_extTy hs | inv_extTy hm].
  - subst P. exact (extTy_not_pred 4 TLeaf hP).
  - exact (extTy_ne_eq 4 TLeaf a b (eq_sym heq)).
  - exact (extTy_ne_sigma 4 TLeaf A F (eq_sym heq)).
  - exact (extTy_ne_pi 4 TLeaf A F (eq_sym heq)).
  - exact (extTy_ne_w 4 TLeaf A F (eq_sym heq)).
  - inv_extTy heq.
  - inv_extTy heq.
Qed.

Lemma no_self_ipropSem : ~ IPropSem tIProp.
Proof.
  intro h. remember tIProp as T eqn:heq. destruct h as [P hP | a b | A F _ _ | A F _].
  - subst P. exact (extTy_not_pred 5 TLeaf hP).
  - exact (extTy_ne_eq 5 TLeaf a b (eq_sym heq)).
  - exact (extTy_ne_sigma 5 TLeaf A F (eq_sym heq)).
  - exact (extTy_ne_pi 5 TLeaf A F (eq_sym heq)).
Qed.

Lemma power_no_eff_pure (tier : PowerTier) (fuel : nat) (T v x : Tree) :
  ~ PowerChecks tier fuel T v (tEffPure x).
Proof.
  intro h.
  assert (hm : check_eff_m (tierHandler tier)
      (match tier with
       | pSuper => H_SUPER_c1 | pMahlo => H_MAHLO_c1 | pPi3 => H_PI3_c1 | pImpred => H_IMPRED_c1
       | pClassical => H_CLASSICAL_c1 | pTG => H_TG_c1 | pLCMahlo => H_LC_MAHLO_c1
       | pMeas => H_MEAS_c1 | pWoodin => H_WOODIN_c1 | pVopenka => H_VOPENKA_c1 end)
      (match tier with
       | pSuper => H_SUPER_m | pMahlo => H_MAHLO_m | pPi3 => H_PI3_m | pImpred => H_IMPRED_m
       | pClassical => H_CLASSICAL_m | pTG => H_TG_m | pLCMahlo => H_LC_MAHLO_m
       | pMeas => H_MEAS_m | pWoodin => H_WOODIN_m | pVopenka => H_VOPENKA_m end)
      (natToTree fuel) T v (tEffPure x) = TLeaf).
  { destruct tier;
      [exact (eq_sym (check_eff_eval H_SUPER_l1 H_SUPER_l2 h))
      | exact (eq_sym (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h))
      | exact (eq_sym (check_eff_eval H_PI3_l1 H_PI3_l2 h))
      | exact (eq_sym (check_eff_eval H_IMPRED_l1 H_IMPRED_l2 h))
      | exact (eq_sym (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h))
      | exact (eq_sym (check_eff_eval H_TG_l1 H_TG_l2 h))
      | exact (eq_sym (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h))
      | exact (eq_sym (check_eff_eval H_MEAS_l1 H_MEAS_l2 h))
      | exact (eq_sym (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h))
      | exact (eq_sym (check_eff_eval H_VOPENKA_l1 H_VOPENKA_l2 h))]. }
  destruct fuel as [| fl1]; [discriminate hm |].
  unfold check_eff_m, eff_engine_m, tEffPure in hm. simpl in hm. discriminate hm.
Qed.

Theorem sound_uncond_proved : forall tier fuel T v pf,
    tierLe tier pImpred -> PowerChecks tier fuel T v pf -> ExtUncondInhabits T v.
Proof.
  intros tier fuel T v pf hle h.
  pose proof (power_uncond_elem hle h) as hel.
  repeat split.
  - exact (extElem_semInhabits uncondUniv_ext_only hel).
  - intros ->. exact (uncond_super_inv (extElem_extTy_inv hel)).
  - intros A B ->. exact (uncond_subuniv_inv (extElem_extTy_inv hel)).
  - intros ->. exact (uncond_mahlo_inv (extElem_extTy_inv hel)).
  - intros F ->. exact (uncond_submahlo_inv (extElem_extTy_inv hel)).
  - intros ->. exact (uncond_pi3_inv (extElem_extTy_inv hel)).
  - intros ->. exact (uncond_iprop_inv (extElem_extTy_inv hel)).
Qed.

Theorem no_empty_uncond_proved : forall tier fuel v pf,
    tierLe tier pImpred -> ~ PowerChecks tier fuel tEmpty v pf.
Proof. intros tier fuel v pf hle h. exact (extElem_no_empty uncondUniv_ext_only (power_uncond_elem hle h)). Qed.

Theorem no_unit_to_empty_proved : forall tier fuel f pf,
    tierLe tier pImpred -> ~ PowerChecks tier fuel (tFn tUnit tEmpty) f pf.
Proof. intros tier fuel f pf hle h. exact (extElem_no_unit_to_empty uncondUniv_ext_only (power_uncond_elem hle h)). Qed.

Theorem no_false_eq_proved : forall tier fuel v pf,
    tierLe tier pImpred -> ~ PowerChecks tier fuel (tEq (natToTree 0) (natToTree 1)) v pf.
Proof. intros tier fuel v pf hle h. exact (extElem_no_false_eq uncondUniv_ext_only (power_uncond_elem hle h)). Qed.

Theorem no_eff_pure_uncond_proved : forall tier fuel T v x,
    tierLe tier pImpred -> ~ PowerChecks tier fuel T v (tEffPure x).
Proof. intros tier fuel T v x _. exact (power_no_eff_pure tier fuel T v x). Qed.

Theorem no_self_super_proved : forall tier fuel pf,
    tierLe tier pImpred -> ~ PowerChecks tier fuel tSuperUniv tSuperUniv pf.
Proof.
  intros tier fuel pf hle h.
  exact (no_self_superSem (proj1 (proj2 (sound_uncond_proved tier fuel tSuperUniv tSuperUniv pf hle h)) eq_refl)).
Qed.

Theorem no_self_mahlo_proved : forall tier fuel pf,
    tierLe tier pImpred -> ~ PowerChecks tier fuel tMahlo tMahlo pf.
Proof.
  intros tier fuel pf hle h.
  destruct (sound_uncond_proved tier fuel tMahlo tMahlo pf hle h) as [_ [_ [_ [hm _]]]].
  exact (no_self_mahloSem (hm eq_refl)).
Qed.

Theorem no_self_pi3_proved : forall tier fuel pf,
    tierLe tier pImpred -> ~ PowerChecks tier fuel tPi3Univ tPi3Univ pf.
Proof.
  intros tier fuel pf hle h.
  destruct (sound_uncond_proved tier fuel tPi3Univ tPi3Univ pf hle h) as [_ [_ [_ [_ [_ [hp _]]]]]].
  exact (no_self_pi3Sem (hp eq_refl)).
Qed.

Theorem no_self_iprop_proved : forall tier fuel pf,
    tierLe tier pImpred -> ~ PowerChecks tier fuel tIProp tIProp pf.
Proof.
  intros tier fuel pf hle h.
  destruct (sound_uncond_proved tier fuel tIProp tIProp pf hle h) as [_ [_ [_ [_ [_ [_ hi]]]]]].
  exact (no_self_ipropSem (hi eq_refl)).
Qed.

Theorem no_super_in_type0_proved : forall tier fuel pf,
    tierLe tier pImpred -> ~ PowerChecks tier fuel (tUniv 0) tSuperUniv pf.
Proof.
  intros tier fuel pf hle h.
  destruct (sound_uncond_proved tier fuel (tUniv 0) tSuperUniv pf hle h) as [hsem _].
  pose proof (hsem 1 (IsTyUpto 1 0) (TyUniv (IsTyUpto 1) 1 0 (nat_lt_succ_self 0))) as [P hP].
  exact (extTy_not_tySem 1 TLeaf hP).
Qed.

(* ================================================================ *)
(* 8. Monotonicity (`H_FULL ⊆ H_SUPER ⊆ ... ⊆ H_VOPENKA`)           *)
(* ================================================================ *)

Lemma H_FULL_never_extTy {fuel tag dat v pf}
  (h : EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel) (tExtTy tag dat) v pf tTrue) : False.
Proof.
  pose proof (eq_sym (check_eff_eval H_FULL_l1 H_FULL_l2 h)) as hchk.
  destruct (eff_engine_sound KernelTree.t_H_FULL H_FULL_c1 H_FULL_m H_FULL_m_sound
      (natToTree fuel) nil TLeaf (TFork (TFork TLeaf (TStem (tExtTy tag dat))) (TFork TLeaf (TStem v))) pf hchk
      (MDone (tExtTy tag dat)) (MDone v) (ESNil nil)
      (sim_den (DMDone nil (DConc nil _))) (sim_den (DMDone nil (DConc nil v))))
    as [T' [v' [hT' [hv' hlo]]]].
  rewrite (mAdvance_det _ _ _ hT' (reaches_done _)) in hlo.
  exact (extTy_not_BLo tag dat v' hlo).
Qed.

Lemma ext_univ_fam_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  (fl ctx U_v A fam k : Tree) :
  ext_univ_fam_m g1 m1 fl ctx U_v A fam k = TLeaf ->
  ext_univ_fam_m g2 m2 fl ctx U_v A fam k = TLeaf.
Proof.
  intro h. unfold ext_univ_fam_m in h |- *.
  destruct (and_inv h) as [h1 h2].
  rewrite (Ops_call_k_mono (g2 := g2) hle h1). cbn [selT].
  sel_hyp h2 hk h3; [rewrite hk; exact (Ops_call_k_mono (g2 := g2) hle h3) |].
  rewrite (selT_ne hk). exact (Ops_call_k_mono (g2 := g2) hle h3).
Qed.

Lemma ext_univ_closure_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  (fl ctx U_v vv sub k : Tree) :
  ext_univ_closure_m g1 m1 fl ctx U_v vv sub k = TLeaf ->
  ext_univ_closure_m g2 m2 fl ctx U_v vv sub k = TLeaf.
Proof.
  intro h. unfold ext_univ_closure_m in h |- *.
  sel_hyp h c1 r; [rewrite c1; exact r | rewrite (selT_ne c1)].
  sel_hyp r c2 r1; [rewrite c2; exact r1 | rewrite (selT_ne c2)].
  sel_hyp r1 c3 r2.
  - rewrite c3. sel_hyp r2 c4 r3; [rewrite c4; exact (ext_univ_fam_mono hle _ _ _ _ _ _ r3) | discriminate r3].
  - rewrite (selT_ne c3). sel_hyp r2 c4 r3.
    + rewrite c4. sel_hyp r3 c5 r4; [rewrite c5; exact (ext_univ_fam_mono hle _ _ _ _ _ _ r4) | discriminate r4].
    + rewrite (selT_ne c4). sel_hyp r3 c5 r4.
      * rewrite c5. sel_hyp r4 c6 r5; [rewrite c6; exact (ext_univ_fam_mono hle _ _ _ _ _ _ r5) | discriminate r5].
      * rewrite (selT_ne c5). exact r4.
Qed.

Lemma ext_pi_intro_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  (fl ctx tv vv u_ok k : Tree) :
  ext_pi_intro_step_m g1 m1 fl ctx tv vv u_ok k = TLeaf ->
  ext_pi_intro_step_m g2 m2 fl ctx tv vv u_ok k = TLeaf.
Proof.
  intro h. unfold ext_pi_intro_step_m in h |- *.
  sel_hyp h c1 r; [rewrite c1 | discriminate r].
  sel_hyp r c2 r1; [rewrite c2; exact (Ops_call_k_mono (g2 := g2) hle r1) | rewrite (selT_ne c2)].
  sel_hyp r1 c3 r2; [rewrite c3 | discriminate r2].
  sel_hyp r2 c4 r3; [rewrite c4; exact (Ops_call_k_mono (g2 := g2) hle r3) | discriminate r3].
Qed.

Lemma ext_subuniv_form_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  (fl ctx U_v vv k : Tree) :
  ext_subuniv_form_m g1 m1 fl ctx U_v vv k = TLeaf ->
  ext_subuniv_form_m g2 m2 fl ctx U_v vv k = TLeaf.
Proof.
  intro h. unfold ext_subuniv_form_m in h |- *.
  sel_hyp h c1 r; [rewrite c1 | discriminate r].
  destruct (and_inv r) as [h1 r2]. destruct (and_inv r2) as [h2 h3].
  rewrite h1, (Ops_call_k_mono (g2 := g2) hle h2), (Ops_call_k_mono (g2 := g2) hle h3). reflexivity.
Qed.

Lemma ext_groth_form_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2)
  (fl ctx U_v vv k : Tree) :
  ext_groth_form_m g1 m1 fl ctx U_v vv k = TLeaf ->
  ext_groth_form_m g2 m2 fl ctx U_v vv k = TLeaf.
Proof.
  intro h. unfold ext_groth_form_m in h |- *.
  sel_hyp h c1 r; [rewrite c1; exact (Ops_call_k_mono (g2 := g2) hle r) | discriminate r].
Qed.

Lemma step_super_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  step_super_m g1 m1 fr = TLeaf -> step_super_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold step_super_m in h |- *.
  sel_hyp h c1 h1; [rewrite c1 | discriminate h1].
  sel_hyp h1 c2 h2; [rewrite c2 | discriminate h2].
  sel_hyp h2 c3 h3.
  - rewrite c3. sel_hyp h3 c4 r; [rewrite c4; exact (ext_pi_intro_step_mono hle _ _ _ _ _ _ r) | discriminate r].
  - rewrite (selT_ne c3). sel_hyp h3 c4 r; [rewrite c4; exact r | rewrite (selT_ne c4)].
    sel_hyp r c5 h4.
    + rewrite c5. sel_hyp h4 c6 r1; [rewrite c6; exact r1 | rewrite (selT_ne c6)].
      sel_hyp r1 c7 r2; [rewrite c7; exact (ext_subuniv_form_mono hle _ _ _ _ _ r2) | rewrite (selT_ne c7); exact (ext_univ_closure_mono hle _ _ _ _ _ _ r2)].
    + rewrite (selT_ne c5). sel_hyp h4 c6 h4b; [rewrite c6 | discriminate h4b].
      sel_hyp h4b c7 h5; [rewrite c7 | discriminate h5].
      sel_hyp h5 c8 r1; [rewrite c8; exact r1 | rewrite (selT_ne c8); exact (ext_univ_closure_mono hle _ _ _ _ _ _ r1)].
Qed.

Lemma step_mahlo_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  step_mahlo_m g1 m1 fr = TLeaf -> step_mahlo_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold step_mahlo_m in h |- *.
  sel_hyp h c1 h1; [rewrite c1 | discriminate h1].
  sel_hyp h1 c2 h2; [rewrite c2 | discriminate h2].
  sel_hyp h2 c3 h3.
  - rewrite c3. sel_hyp h3 c4 r; [rewrite c4; exact (ext_pi_intro_step_mono hle _ _ _ _ _ _ r) | discriminate r].
  - rewrite (selT_ne c3). sel_hyp h3 c4 r; [rewrite c4; exact r | rewrite (selT_ne c4)].
    sel_hyp r c5 h4.
    + rewrite c5. sel_hyp h4 c6 r1; [rewrite c6; exact r1 | rewrite (selT_ne c6)].
      sel_hyp r1 c7 r2; [rewrite c7; exact (ext_subuniv_form_mono hle _ _ _ _ _ r2) | rewrite (selT_ne c7)].
      sel_hyp r2 c8 h5.
      * rewrite c8. sel_hyp h5 c9 r3; [rewrite c9; exact (Ops_call_k_mono (g2 := g2) hle r3) | discriminate r3].
      * rewrite (selT_ne c8). exact (ext_univ_closure_mono hle _ _ _ _ _ _ h5).
    + rewrite (selT_ne c5). sel_hyp h4 c6 h4b; [rewrite c6 | discriminate h4b].
      sel_hyp h4b c7 r1; [rewrite c7; exact r1 | rewrite (selT_ne c7)].
      sel_hyp r1 c8 h5.
      * rewrite c8 in h5 |- *. sel_hyp h5 c9 h6; [rewrite c9 | discriminate h6].
        destruct (and_inv h6) as [ha hb]. rewrite (selT_pos ha). exact (Ops_call_k_mono (g2 := g2) hle hb).
      * rewrite (selT_ne c8). exact (ext_univ_closure_mono hle _ _ _ _ _ _ h5).
Qed.

Lemma step_pi3_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  step_pi3_m g1 m1 fr = TLeaf -> step_pi3_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold step_pi3_m in h |- *.
  sel_hyp h c1 h1; [rewrite c1 | discriminate h1].
  sel_hyp h1 c2 h2; [rewrite c2 | discriminate h2].
  sel_hyp h2 c3 h3.
  - rewrite c3. sel_hyp h3 c4 r; [rewrite c4; exact (ext_pi_intro_step_mono hle _ _ _ _ _ _ r) | discriminate r].
  - rewrite (selT_ne c3). sel_hyp h3 c4 r; [rewrite c4; exact r | rewrite (selT_ne c4)].
    sel_hyp r c5 h4; [rewrite c5 | discriminate h4].
    sel_hyp h4 c6 r1; [rewrite c6; exact r1 | rewrite (selT_ne c6)].
    sel_hyp r1 c7 r2; [rewrite c7; exact (ext_subuniv_form_mono hle _ _ _ _ _ r2) | rewrite (selT_ne c7)].
    sel_hyp r2 c8 h5.
    + rewrite c8. sel_hyp h5 c9 r3; [rewrite c9; exact (Ops_call_k_mono (g2 := g2) hle r3) | discriminate r3].
    + rewrite (selT_ne c8). exact (ext_univ_closure_mono hle _ _ _ _ _ _ h5).
Qed.

Lemma step_impred_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  step_impred_m g1 m1 fr = TLeaf -> step_impred_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold step_impred_m in h |- *.
  sel_hyp h c1 h1; [rewrite c1 | discriminate h1].
  sel_hyp h1 c2 h2; [rewrite c2 | discriminate h2].
  sel_hyp h2 c3 h3.
  - rewrite c3. sel_hyp h3 c4 r; [rewrite c4; exact (ext_pi_intro_step_mono hle _ _ _ _ _ _ r) | discriminate r].
  - rewrite (selT_ne c3). sel_hyp h3 c4 r; [rewrite c4; exact r | rewrite (selT_ne c4)].
    sel_hyp r c5 h4; [rewrite c5 | discriminate h4].
    sel_hyp h4 c6 r1; [rewrite c6; exact r1 | rewrite (selT_ne c6)].
    sel_hyp r1 c7 r2; [rewrite c7; exact r2 | rewrite (selT_ne c7)].
    sel_hyp r2 c8 h5.
    + rewrite c8. sel_hyp h5 c9 r3; [rewrite c9; exact (ext_univ_fam_mono hle _ _ _ _ _ _ r3) | discriminate r3].
    + rewrite (selT_ne c8). sel_hyp h5 c9 h6; [rewrite c9; exact h6 | rewrite (selT_ne c9)].
      sel_hyp h6 c10 h7; [rewrite c10 | discriminate h7].
      sel_hyp h7 c11 h8; [rewrite c11 | discriminate h8].
      sel_hyp h8 c12 h9; [rewrite c12 | discriminate h9].
      sel_hyp h9 c13 r3; [rewrite c13; exact (Ops_call_k_mono (g2 := g2) hle r3) | rewrite (selT_ne c13); exact (Ops_call_k_mono (g2 := g2) hle r3)].
Qed.

Lemma step_classical_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  step_classical_m g1 m1 fr = TLeaf -> step_classical_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold step_classical_m in h |- *.
  sel_hyp h c1 h1; [rewrite c1 | discriminate h1].
  sel_hyp h1 c2 h2; [rewrite c2 | discriminate h2].
  sel_hyp h2 c3 h3.
  - rewrite c3. sel_hyp h3 c4 r; [rewrite c4; exact (ext_pi_intro_step_mono hle _ _ _ _ _ _ r) | discriminate r].
  - rewrite (selT_ne c3). sel_hyp h3 c4 r; [rewrite c4; exact r | rewrite (selT_ne c4)].
    sel_hyp r c5 h4.
    + rewrite c5. sel_hyp h4 c6 r1; [rewrite c6; exact r1 | rewrite (selT_ne c6)].
      sel_hyp r1 c7 r2; [rewrite c7; exact r2 | rewrite (selT_ne c7); exact (ext_univ_closure_mono hle _ _ _ _ _ _ r2)].
    + rewrite (selT_ne c5). sel_hyp h4 c6 h4b; [rewrite c6 | discriminate h4b].
      sel_hyp h4b c7 h5; [rewrite c7 | discriminate h5].
      destruct (and_inv h5) as [a1 h6]. destruct (and_inv h6) as [a2 h7]. destruct (and_inv h7) as [a3 h8].
      rewrite a1, a2, a3. exact (Ops_call_k_mono (g2 := g2) hle h8).
Qed.

Lemma step_tg_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  step_tg_m g1 m1 fr = TLeaf -> step_tg_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold step_tg_m in h |- *.
  sel_hyp h c1 h1; [rewrite c1 | discriminate h1].
  sel_hyp h1 c2 h2; [rewrite c2 | discriminate h2].
  sel_hyp h2 c3 h3.
  - rewrite c3. sel_hyp h3 c4 r; [rewrite c4; exact (ext_pi_intro_step_mono hle _ _ _ _ _ _ r) | discriminate r].
  - rewrite (selT_ne c3). sel_hyp h3 c4 r; [rewrite c4; exact r | rewrite (selT_ne c4)].
    sel_hyp r c5 h4; [rewrite c5 | discriminate h4].
    sel_hyp h4 c6 r1; [rewrite c6; exact r1 | rewrite (selT_ne c6)].
    sel_hyp r1 c7 r2; [rewrite c7; exact r2 | rewrite (selT_ne c7)].
    sel_hyp r2 c8 h5.
    + rewrite c8. destruct (and_inv h5) as [ha hb]. rewrite ha. exact (Ops_call_k_mono (g2 := g2) hle hb).
    + rewrite (selT_ne c8). exact (ext_univ_closure_mono hle _ _ _ _ _ _ h5).
Qed.

Lemma step_lc_mahlo_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  step_lc_mahlo_m g1 m1 fr = TLeaf -> step_lc_mahlo_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold step_lc_mahlo_m in h |- *.
  sel_hyp h c1 h1; [rewrite c1 | discriminate h1].
  sel_hyp h1 c2 h2; [rewrite c2 | discriminate h2].
  sel_hyp h2 c3 h3.
  - rewrite c3. sel_hyp h3 c4 r; [rewrite c4; exact (ext_pi_intro_step_mono hle _ _ _ _ _ _ r) | discriminate r].
  - rewrite (selT_ne c3). sel_hyp h3 c4 r; [rewrite c4; exact r | rewrite (selT_ne c4)].
    sel_hyp r c5 h4; [rewrite c5 | discriminate h4].
    sel_hyp h4 c6 r1; [rewrite c6; exact r1 | rewrite (selT_ne c6)].
    sel_hyp r1 c7 r2; [rewrite c7; exact (ext_groth_form_mono hle _ _ _ _ _ r2) | rewrite (selT_ne c7); exact (ext_univ_closure_mono hle _ _ _ _ _ _ r2)].
Qed.

Lemma step_meas_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  step_meas_m g1 m1 fr = TLeaf -> step_meas_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold step_meas_m in h |- *.
  sel_hyp h c1 h1; [rewrite c1 | discriminate h1].
  sel_hyp h1 c2 h2; [rewrite c2 | discriminate h2].
  sel_hyp h2 c3 h3.
  - rewrite c3. sel_hyp h3 c4 r; [rewrite c4; exact (ext_pi_intro_step_mono hle _ _ _ _ _ _ r) | discriminate r].
  - rewrite (selT_ne c3). sel_hyp h3 c4 r; [rewrite c4; exact r | rewrite (selT_ne c4)].
    sel_hyp r c5 h4; [rewrite c5 | discriminate h4].
    sel_hyp h4 c6 r1; [rewrite c6; exact r1 | rewrite (selT_ne c6)].
    sel_hyp r1 c7 r2; [rewrite c7; exact (ext_groth_form_mono hle _ _ _ _ _ r2) | rewrite (selT_ne c7); exact (ext_univ_closure_mono hle _ _ _ _ _ _ r2)].
Qed.

Lemma step_woodin_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  step_woodin_m g1 m1 fr = TLeaf -> step_woodin_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold step_woodin_m in h |- *.
  sel_hyp h c1 h1; [rewrite c1 | discriminate h1].
  sel_hyp h1 c2 h2; [rewrite c2 | discriminate h2].
  sel_hyp h2 c3 h3.
  - rewrite c3. sel_hyp h3 c4 r; [rewrite c4; exact (ext_pi_intro_step_mono hle _ _ _ _ _ _ r) | discriminate r].
  - rewrite (selT_ne c3). sel_hyp h3 c4 r; [rewrite c4; exact r | rewrite (selT_ne c4)].
    sel_hyp r c5 h4; [rewrite c5 | discriminate h4].
    sel_hyp h4 c6 r1; [rewrite c6; exact r1 | rewrite (selT_ne c6)].
    sel_hyp r1 c7 r2; [rewrite c7; exact (ext_groth_form_mono hle _ _ _ _ _ r2) | rewrite (selT_ne c7); exact (ext_univ_closure_mono hle _ _ _ _ _ _ r2)].
Qed.

Lemma step_vopenka_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  step_vopenka_m g1 m1 fr = TLeaf -> step_vopenka_m g2 m2 fr = TLeaf.
Proof.
  intro h. unfold step_vopenka_m in h |- *.
  sel_hyp h c1 h1; [rewrite c1 | discriminate h1].
  sel_hyp h1 c2 h2; [rewrite c2 | discriminate h2].
  sel_hyp h2 c3 h3.
  - rewrite c3. sel_hyp h3 c4 r; [rewrite c4; exact (ext_pi_intro_step_mono hle _ _ _ _ _ _ r) | discriminate r].
  - rewrite (selT_ne c3). sel_hyp h3 c4 r; [rewrite c4; exact r | rewrite (selT_ne c4)].
    sel_hyp r c5 h4; [rewrite c5 | discriminate h4].
    sel_hyp h4 c6 r1; [rewrite c6; exact r1 | rewrite (selT_ne c6)].
    sel_hyp r1 c7 r2; [rewrite c7; exact (ext_groth_form_mono hle _ _ _ _ _ r2) | rewrite (selT_ne c7); exact (ext_univ_closure_mono hle _ _ _ _ _ _ r2)].
Qed.

Lemma H_FULL_m_rejects_stem_op {g : Tree} {f : Tree -> Tree} {fr : Tree}
  (hs : is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) = TLeaf)
  (hst : is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))) = TLeaf)
  (h : H_FULL_m g f fr = TLeaf) : False.
Proof.
  destruct (is_fork_inv hs) as [op1 [op2 hop]].
  destruct (is_stem_inv hst) as [tg htg].
  unfold H_FULL_m in h.
  rewrite hop in htg, h. cbn_p_in htg. subst op1.
  unfold proj_pure_m, proj_pi_m, proj_univ_m, proj_ind_m, proj_w_m in h.
  simpl in h. discriminate h.
Qed.

Lemma op_tag_disjoint {a b : nat} (hne : a <> b) {op : Tree}
  (h1 : selT (is_fork_m op) (selT (is_stem_m (pair_fst_m op)) (tree_eq_m (pair_fst_m (pair_fst_m op)) (natToTree a)) (TStem TLeaf)) (TStem TLeaf) = TLeaf)
  (h2 : selT (is_fork_m op) (selT (is_stem_m (pair_fst_m op)) (tree_eq_m (pair_fst_m (pair_fst_m op)) (natToTree b)) (TStem TLeaf)) (TStem TLeaf) = TLeaf) : False.
Proof.
  destruct (and_inv h1) as [_ h1']. destruct (and_inv h1') as [_ eq1].
  destruct (and_inv h2) as [_ h2']. destruct (and_inv h2') as [_ eq2].
  exact (hne (natToTree_inj _ _ (eq_trans (eq_sym (tree_eq_inv _ _ eq1)) (tree_eq_inv _ _ eq2)))).
Qed.

Lemma handle_ext_self_mono {tag : nat}
  {stepM nextM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hs : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr, stepM g1 f1 fr = TLeaf -> stepM g2 f2 fr = TLeaf)
  (hn : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr, nextM g1 f1 fr = TLeaf -> nextM g2 f2 fr = TLeaf) :
  forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr,
    selT (selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
           (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
             (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree tag))
             (TStem TLeaf))
           (TStem TLeaf))
      (stepM g1 f1 (TFork (pair_fst_m fr) (TFork (pair_fst_m (pair_snd_m fr))
        (TFork (pair_fst_m (pair_snd_m (pair_snd_m fr)))
          (TFork (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
            (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))))))
      (nextM g1 f1 fr) = TLeaf ->
    selT (selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
           (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
             (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree tag))
             (TStem TLeaf))
           (TStem TLeaf))
      (stepM g2 f2 (TFork (pair_fst_m fr) (TFork (pair_fst_m (pair_snd_m fr))
        (TFork (pair_fst_m (pair_snd_m (pair_snd_m fr)))
          (TFork (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
            (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))))))
      (nextM g2 f2 fr) = TLeaf.
Proof.
  intros g1 g2 f1 f2 hle fr h.
  sel_hyp h hc h1; [rewrite hc; exact (hs g1 g2 f1 f2 hle _ h1) | rewrite (selT_ne hc); exact (hn g1 g2 f1 f2 hle fr h1)].
Qed.

Lemma handle_ext_lift_mono {tag : nat}
  {stepM nextM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hnext_mono : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr, nextM g1 f1 fr = TLeaf -> nextM g2 f2 fr = TLeaf)
  (hnext_rej : forall g f fr,
    selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
      (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
        (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree tag))
        (TStem TLeaf)) (TStem TLeaf) = TLeaf ->
    nextM g f fr = TLeaf -> False) :
  forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr,
    nextM g1 f1 fr = TLeaf ->
    selT (selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
           (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
             (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree tag))
             (TStem TLeaf))
           (TStem TLeaf))
      (stepM g2 f2 (TFork (pair_fst_m fr) (TFork (pair_fst_m (pair_snd_m fr))
        (TFork (pair_fst_m (pair_snd_m (pair_snd_m fr)))
          (TFork (pair_snd_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
            (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))))))
      (nextM g2 f2 fr) = TLeaf.
Proof.
  intros g1 g2 f1 f2 hle fr h.
  refine (selT_ind (P := fun r => r = TLeaf) (fun hc => False_rect _ (hnext_rej g1 f1 fr hc h)) (fun _ => hnext_mono g1 g2 f1 f2 hle fr h)).
Qed.

Lemma H_SUPER_self_mono : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr,
  H_SUPER_m g1 f1 fr = TLeaf -> H_SUPER_m g2 f2 fr = TLeaf.
Proof. unfold H_SUPER_m. refine (handle_ext_self_mono (tag := 0) (fun _ _ _ _ hle fr => step_super_mono hle fr) _). intros _ _ _ _ _ fr h. exact h. Qed.

Lemma H_SUPER_rej {k : nat} (hk : 0 < k) : forall g f fr,
  selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
    (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
      (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
      (TStem TLeaf)) (TStem TLeaf) = TLeaf ->
  H_SUPER_m g f fr = TLeaf -> False.
Proof.
  intros g f fr hc h. unfold H_SUPER_m in h.
  sel_hyp h hc2 h2; [exact (op_tag_disjoint (a := k) (b := 0) (nat_ne_of_gt hk) hc hc2) |].
  destruct (and_inv hc) as [hf h1]. destruct (and_inv h1) as [hs _].
  exact (H_FULL_m_rejects_stem_op
    (fr := TFork (pair_fst_m fr) (TFork (TFork (strip_ext_env_m (pair_fst_m (pair_fst_m (pair_snd_m fr)))) (pair_snd_m (pair_fst_m (pair_snd_m fr)))) (TFork (pair_fst_m (pair_snd_m (pair_snd_m fr))) (TFork (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))) (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))))
    hf hs h2).
Qed.

Lemma H_MAHLO_self_mono : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr,
  H_MAHLO_m g1 f1 fr = TLeaf -> H_MAHLO_m g2 f2 fr = TLeaf.
Proof. exact (handle_ext_self_mono (tag := 1) (fun _ _ _ _ hle fr => step_mahlo_mono hle fr) H_SUPER_self_mono). Qed.

Lemma H_MAHLO_rej {k : nat} (hk : 1 < k) : forall g f fr,
  selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
    (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
      (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
      (TStem TLeaf)) (TStem TLeaf) = TLeaf ->
  H_MAHLO_m g f fr = TLeaf -> False.
Proof.
  intros g f fr hc h. unfold H_MAHLO_m in h.
  sel_hyp h hc2 h2; [exact (op_tag_disjoint (a := k) (b := 1) (nat_ne_of_gt hk) hc hc2) |].
  exact (H_SUPER_rej (nat_le_trans _ _ _ (le_S _ _ (le_n 1)) hk) g f fr hc h2).
Qed.

Lemma H_PI3_self_mono : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr,
  H_PI3_m g1 f1 fr = TLeaf -> H_PI3_m g2 f2 fr = TLeaf.
Proof. exact (handle_ext_self_mono (tag := 2) (fun _ _ _ _ hle fr => step_pi3_mono hle fr) H_MAHLO_self_mono). Qed.

Lemma H_PI3_rej {k : nat} (hk : 2 < k) : forall g f fr,
  selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
    (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
      (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
      (TStem TLeaf)) (TStem TLeaf) = TLeaf ->
  H_PI3_m g f fr = TLeaf -> False.
Proof.
  intros g f fr hc h. unfold H_PI3_m in h.
  sel_hyp h hc2 h2; [exact (op_tag_disjoint (a := k) (b := 2) (nat_ne_of_gt hk) hc hc2) |].
  exact (H_MAHLO_rej (nat_le_trans _ _ _ (le_S _ _ (le_n 2)) hk) g f fr hc h2).
Qed.

Lemma H_IMPRED_self_mono : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr,
  H_IMPRED_m g1 f1 fr = TLeaf -> H_IMPRED_m g2 f2 fr = TLeaf.
Proof. exact (handle_ext_self_mono (tag := 3) (fun _ _ _ _ hle fr => step_impred_mono hle fr) H_PI3_self_mono). Qed.

Lemma H_IMPRED_rej {k : nat} (hk : 3 < k) : forall g f fr,
  selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
    (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
      (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
      (TStem TLeaf)) (TStem TLeaf) = TLeaf ->
  H_IMPRED_m g f fr = TLeaf -> False.
Proof.
  intros g f fr hc h. unfold H_IMPRED_m in h.
  sel_hyp h hc2 h2; [exact (op_tag_disjoint (a := k) (b := 3) (nat_ne_of_gt hk) hc hc2) |].
  exact (H_PI3_rej (nat_le_trans _ _ _ (le_S _ _ (le_n 3)) hk) g f fr hc h2).
Qed.

Lemma H_CLASSICAL_self_mono : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr,
  H_CLASSICAL_m g1 f1 fr = TLeaf -> H_CLASSICAL_m g2 f2 fr = TLeaf.
Proof. exact (handle_ext_self_mono (tag := 4) (fun _ _ _ _ hle fr => step_classical_mono hle fr) H_IMPRED_self_mono). Qed.

Lemma H_CLASSICAL_rej {k : nat} (hk : 4 < k) : forall g f fr,
  selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
    (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
      (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
      (TStem TLeaf)) (TStem TLeaf) = TLeaf ->
  H_CLASSICAL_m g f fr = TLeaf -> False.
Proof.
  intros g f fr hc h. unfold H_CLASSICAL_m in h.
  sel_hyp h hc2 h2; [exact (op_tag_disjoint (a := k) (b := 4) (nat_ne_of_gt hk) hc hc2) |].
  exact (H_IMPRED_rej (nat_le_trans _ _ _ (le_S _ _ (le_n 4)) hk) g f fr hc h2).
Qed.

Lemma H_TG_self_mono : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr,
  H_TG_m g1 f1 fr = TLeaf -> H_TG_m g2 f2 fr = TLeaf.
Proof. exact (handle_ext_self_mono (tag := 5) (fun _ _ _ _ hle fr => step_tg_mono hle fr) H_CLASSICAL_self_mono). Qed.

Lemma H_TG_rej {k : nat} (hk : 5 < k) : forall g f fr,
  selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
    (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
      (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
      (TStem TLeaf)) (TStem TLeaf) = TLeaf ->
  H_TG_m g f fr = TLeaf -> False.
Proof.
  intros g f fr hc h. unfold H_TG_m in h.
  sel_hyp h hc2 h2; [exact (op_tag_disjoint (a := k) (b := 5) (nat_ne_of_gt hk) hc hc2) |].
  exact (H_CLASSICAL_rej (nat_le_trans _ _ _ (le_S _ _ (le_n 5)) hk) g f fr hc h2).
Qed.

Lemma H_LC_MAHLO_self_mono : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr,
  H_LC_MAHLO_m g1 f1 fr = TLeaf -> H_LC_MAHLO_m g2 f2 fr = TLeaf.
Proof. exact (handle_ext_self_mono (tag := 6) (fun _ _ _ _ hle fr => step_lc_mahlo_mono hle fr) H_TG_self_mono). Qed.

Lemma H_LC_MAHLO_rej {k : nat} (hk : 6 < k) : forall g f fr,
  selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
    (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
      (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
      (TStem TLeaf)) (TStem TLeaf) = TLeaf ->
  H_LC_MAHLO_m g f fr = TLeaf -> False.
Proof.
  intros g f fr hc h. unfold H_LC_MAHLO_m in h.
  sel_hyp h hc2 h2; [exact (op_tag_disjoint (a := k) (b := 6) (nat_ne_of_gt hk) hc hc2) |].
  exact (H_TG_rej (nat_le_trans _ _ _ (le_S _ _ (le_n 6)) hk) g f fr hc h2).
Qed.

Lemma H_MEAS_self_mono : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr,
  H_MEAS_m g1 f1 fr = TLeaf -> H_MEAS_m g2 f2 fr = TLeaf.
Proof. exact (handle_ext_self_mono (tag := 7) (fun _ _ _ _ hle fr => step_meas_mono hle fr) H_LC_MAHLO_self_mono). Qed.

Lemma H_MEAS_rej {k : nat} (hk : 7 < k) : forall g f fr,
  selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
    (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
      (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
      (TStem TLeaf)) (TStem TLeaf) = TLeaf ->
  H_MEAS_m g f fr = TLeaf -> False.
Proof.
  intros g f fr hc h. unfold H_MEAS_m in h.
  sel_hyp h hc2 h2; [exact (op_tag_disjoint (a := k) (b := 7) (nat_ne_of_gt hk) hc hc2) |].
  exact (H_LC_MAHLO_rej (nat_le_trans _ _ _ (le_S _ _ (le_n 7)) hk) g f fr hc h2).
Qed.

Lemma H_WOODIN_self_mono : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 -> forall fr,
  H_WOODIN_m g1 f1 fr = TLeaf -> H_WOODIN_m g2 f2 fr = TLeaf.
Proof. exact (handle_ext_self_mono (tag := 8) (fun _ _ _ _ hle fr => step_woodin_mono hle fr) H_MEAS_self_mono). Qed.

Lemma H_WOODIN_rej {k : nat} (hk : 8 < k) : forall g f fr,
  selT (is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))
    (selT (is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr))))))
      (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m fr)))))) (natToTree k))
      (TStem TLeaf)) (TStem TLeaf) = TLeaf ->
  H_WOODIN_m g f fr = TLeaf -> False.
Proof.
  intros g f fr hc h. unfold H_WOODIN_m in h.
  sel_hyp h hc2 h2; [exact (op_tag_disjoint (a := k) (b := 8) (nat_ne_of_gt hk) hc hc2) |].
  exact (H_MEAS_rej (nat_le_trans _ _ _ (le_S _ _ (le_n 8)) hk) g f fr hc h2).
Qed.

Theorem core_le_super_proved : forall fuel T v pf,
    EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel) T v pf tTrue ->
    PowerChecks pSuper fuel T v pf.
Proof.
  intros fuel T v pf h.
  pose proof (eq_sym (check_eff_eval H_FULL_l1 H_FULL_l2 h)) as hm.
  unfold PowerChecks, tierHandler.
  assert (hsup : check_eff_m t_H_SUPER H_SUPER_c1 H_SUPER_m (natToTree fuel) T v pf = TLeaf).
  { destruct fuel as [| fl1]; [discriminate hm |].
    unfold check_eff_m in hm |- *. cbn [eff_engine_m natToTree] in hm |- *.
    cbn_p_in hm. rewrite env_pruned_nil in hm. cbn [selT] in hm.
    cbn_p. rewrite env_pruned_nil. cbn [selT].
    sel_hyp hm hop hfull; [| discriminate hfull].
    rewrite hop. cbn [selT]. unfold H_SUPER_m. cbn_p. rewrite strip_ext_env_leaf.
    refine (selT_ind (P := fun r => r = TLeaf) (fun hc => _) (fun _ => _)).
    - destruct (and_inv hc) as [hf0 h1]. destruct (and_inv h1) as [hs0 _].
      exfalso. exact (H_FULL_m_rejects_stem_op
        (fr := TFork (natToTree fl1) (TFork (TFork TLeaf TLeaf)
          (TFork (TFork (TFork TLeaf (TStem T)) (TFork TLeaf (TStem v)))
            (TFork (pair_snd_m (pair_fst_m pf)) (pair_snd_m pf)))))
        hf0 hs0 hfull).
    - exact (H_FULL_self_mono (eff_le_run_full (natToTree fl1)) _ hfull). }
  unfold tTrue. rewrite <- hsup. exact (check_eff_run H_SUPER_l1 H_SUPER_l2 (natToTree fuel) T v pf).
Qed.

Lemma step_mono_adj (t1 t2 : PowerTier) (hnext : tierRank t2 = S (tierRank t1)) :
  forall fuel T v pf, PowerChecks t1 fuel T v pf -> PowerChecks t2 fuel T v pf.
Proof.
  intros fuel T v pf h.
  destruct t1, t2; unfold tierRank in hnext; try discriminate hnext.
  - pose proof (eq_sym (check_eff_eval H_SUPER_l1 H_SUPER_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_SUPER t_H_MAHLO H_SUPER_c1 H_MAHLO_c1 H_SUPER_m H_MAHLO_m
      (handle_ext_lift_mono (tag := 1) H_SUPER_self_mono (H_SUPER_rej (k := 1) (le_n 1))) (natToTree fuel) _ hm) as hm2.
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hm2. exact (check_eff_run H_MAHLO_l1 H_MAHLO_l2 _ T v pf).
  - pose proof (eq_sym (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_MAHLO t_H_PI3 H_MAHLO_c1 H_PI3_c1 H_MAHLO_m H_PI3_m
      (handle_ext_lift_mono (tag := 2) H_MAHLO_self_mono (H_MAHLO_rej (k := 2) (le_n 2))) (natToTree fuel) _ hm) as hm2.
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hm2. exact (check_eff_run H_PI3_l1 H_PI3_l2 _ T v pf).
  - pose proof (eq_sym (check_eff_eval H_PI3_l1 H_PI3_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_PI3 t_H_IMPRED H_PI3_c1 H_IMPRED_c1 H_PI3_m H_IMPRED_m
      (handle_ext_lift_mono (tag := 3) H_PI3_self_mono (H_PI3_rej (k := 3) (le_n 3))) (natToTree fuel) _ hm) as hm2.
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hm2. exact (check_eff_run H_IMPRED_l1 H_IMPRED_l2 _ T v pf).
  - pose proof (eq_sym (check_eff_eval H_IMPRED_l1 H_IMPRED_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_IMPRED t_H_CLASSICAL H_IMPRED_c1 H_CLASSICAL_c1 H_IMPRED_m H_CLASSICAL_m
      (handle_ext_lift_mono (tag := 4) H_IMPRED_self_mono (H_IMPRED_rej (k := 4) (le_n 4))) (natToTree fuel) _ hm) as hm2.
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hm2. exact (check_eff_run H_CLASSICAL_l1 H_CLASSICAL_l2 _ T v pf).
  - pose proof (eq_sym (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_CLASSICAL t_H_TG H_CLASSICAL_c1 H_TG_c1 H_CLASSICAL_m H_TG_m
      (handle_ext_lift_mono (tag := 5) H_CLASSICAL_self_mono (H_CLASSICAL_rej (k := 5) (le_n 5))) (natToTree fuel) _ hm) as hm2.
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hm2. exact (check_eff_run H_TG_l1 H_TG_l2 _ T v pf).
  - pose proof (eq_sym (check_eff_eval H_TG_l1 H_TG_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_TG t_H_LC_MAHLO H_TG_c1 H_LC_MAHLO_c1 H_TG_m H_LC_MAHLO_m
      (handle_ext_lift_mono (tag := 6) H_TG_self_mono (H_TG_rej (k := 6) (le_n 6))) (natToTree fuel) _ hm) as hm2.
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hm2. exact (check_eff_run H_LC_MAHLO_l1 H_LC_MAHLO_l2 _ T v pf).
  - pose proof (eq_sym (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_LC_MAHLO t_H_MEAS H_LC_MAHLO_c1 H_MEAS_c1 H_LC_MAHLO_m H_MEAS_m
      (handle_ext_lift_mono (tag := 7) H_LC_MAHLO_self_mono (H_LC_MAHLO_rej (k := 7) (le_n 7))) (natToTree fuel) _ hm) as hm2.
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hm2. exact (check_eff_run H_MEAS_l1 H_MEAS_l2 _ T v pf).
  - pose proof (eq_sym (check_eff_eval H_MEAS_l1 H_MEAS_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_MEAS t_H_WOODIN H_MEAS_c1 H_WOODIN_c1 H_MEAS_m H_WOODIN_m
      (handle_ext_lift_mono (tag := 8) H_MEAS_self_mono (H_MEAS_rej (k := 8) (le_n 8))) (natToTree fuel) _ hm) as hm2.
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hm2. exact (check_eff_run H_WOODIN_l1 H_WOODIN_l2 _ T v pf).
  - pose proof (eq_sym (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h)) as hm.
    pose proof (eff_engine_mono t_H_WOODIN t_H_VOPENKA H_WOODIN_c1 H_VOPENKA_c1 H_WOODIN_m H_VOPENKA_m
      (handle_ext_lift_mono (tag := 9) H_WOODIN_self_mono (H_WOODIN_rej (k := 9) (le_n 9))) (natToTree fuel) _ hm) as hm2.
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hm2. exact (check_eff_run H_VOPENKA_l1 H_VOPENKA_l2 _ T v pf).
Qed.

Definition tierOfRank (n : nat) : PowerTier :=
  match n with
  | 0 => pSuper | 1 => pMahlo | 2 => pPi3 | 3 => pImpred | 4 => pClassical
  | 5 => pTG | 6 => pLCMahlo | 7 => pMeas | 8 => pWoodin | _ => pVopenka
  end.

Lemma tierOfRank_rank (t : PowerTier) : tierOfRank (tierRank t) = t.
Proof. destruct t; reflexivity. Qed.

Lemma tierRank_ofRank {n : nat} (h : n <= 9) : tierRank (tierOfRank n) = n.
Proof.
  do 10 (destruct n as [| n]; [reflexivity |]).
  exfalso. repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end. match goal with H : S _ <= 0 |- _ => inversion H end.
Qed.

Theorem power_monotone : forall t1 t2 fuel T v pf,
    tierLe t1 t2 -> PowerChecks t1 fuel T v pf -> PowerChecks t2 fuel T v pf.
Proof.
  intros t1 t2 fuel T v pf hle h.
  destruct (nat_exists_eq_add_of_le hle) as [d hd].
  assert (hgo : forall k, tierRank t1 + k <= 9 -> PowerChecks (tierOfRank (tierRank t1 + k)) fuel T v pf).
  { induction k as [| k' IH]; intro hbd.
    - rewrite nat_add_0_r, tierOfRank_rank. exact h.
    - assert (hbd' : tierRank t1 + k' <= 9) by (rewrite nat_add_succ_r in hbd; exact (nat_le_of_succ_le hbd)).
      pose proof (IH hbd') as hprev.
      pose proof (tierRank_ofRank hbd') as h1.
      pose proof (tierRank_ofRank hbd) as h2.
      refine (step_mono_adj _ _ _ fuel T v pf hprev).
      rewrite h1, h2, nat_add_succ_r. reflexivity. }
  assert (hbd2 : tierRank t2 <= 9).
  { destruct t2; unfold tierRank; repeat constructor. }
  rewrite hd in hbd2. pose proof (hgo d hbd2) as hr.
  rewrite <- hd, tierOfRank_rank in hr. exact hr.
Qed.

(* ================================================================ *)
(* 9. `WithUpper`, Strict Separation & Relative Soundness           *)
(* ================================================================ *)

Definition WithUpper (Upper : Tree -> Tree -> Prop) (T v : Tree) : Prop :=
  UncondUniv T v \/ Upper T v.

Lemma withUpper_ext_only {Upper : Tree -> Tree -> Prop}
  (hUp : forall T v, Upper T v -> exists tag dat, T = tExtTy tag dat /\ 6 <= tag) :
  forall T v, WithUpper Upper T v -> exists tag dat, T = tExtTy tag dat.
Proof.
  intros T v [hu | hup]; [exact (uncondUniv_ext_only T v hu) |].
  destruct (hUp T v hup) as [tag [dat [he _]]]. exists tag, dat. exact he.
Qed.

Lemma withUpper_low_inv {Upper : Tree -> Tree -> Prop}
  (hUp : forall T v, Upper T v -> exists tag dat, T = tExtTy tag dat /\ 6 <= tag)
  {tg : nat} (hlt : tg < 6) {dat v : Tree}
  (h : WithUpper Upper (tExtTy tg dat) v) : UncondUniv (tExtTy tg dat) v.
Proof.
  destruct h as [hu | hup]; [exact hu |].
  destruct (hUp _ v hup) as [tag [d [he hge]]].
  destruct (extTy_inj he) as [-> _].
  exfalso. exact (nat_not_le_of_gt hlt hge).
Qed.

Lemma withUpper_high_inv {Upper : Tree -> Tree -> Prop}
  {tg : nat} (hge : 6 <= tg) {dat v : Tree}
  (h : WithUpper Upper (tExtTy tg dat) v) : Upper (tExtTy tg dat) v.
Proof.
  destruct h as [hu | hup]; [| exact hup].
  exfalso.
  destruct hu as [[e _] | [[A [B [e _]]] | [[e _] | [[F [e _]] | [[e _] | [e _]]]]]];
    destruct (extTy_inj e) as [et _]; subst tg;
    repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end; match goal with H : S _ <= 0 |- _ => inversion H end.
Qed.

Lemma withUpper_univClosed_low {Upper : Tree -> Tree -> Prop}
  (hUp : forall T v, Upper T v -> exists tag dat, T = tExtTy tag dat /\ 6 <= tag)
  {tg : nat} (hlt : tg < 6) {dat : Tree} (hC : UnivClosed UncondUniv (tExtTy tg dat)) :
  UnivClosed (WithUpper Upper) (tExtTy tg dat).
Proof.
  refine (mkUnivClosed _ _ (fun P hp => or_introl (uc_pred _ _ hC P hp))
    (fun a b => or_introl (uc_eq _ _ hC a b)) _ _ _).
  - intros A F hA hB. left.
    refine (uc_sigma _ _ hC A F (withUpper_low_inv hUp hlt hA) (fun a B hd hFB => withUpper_low_inv hUp hlt (hB a B _ hFB))).
    destruct hd as [hc | hu]; [left; exact hc | right; left; exact hu].
  - intros A F hA hB. left.
    refine (uc_pi _ _ hC A F (withUpper_low_inv hUp hlt hA) (fun a B hd hFB => withUpper_low_inv hUp hlt (hB a B _ hFB))).
    destruct hd as [hc | hu]; [left; exact hc | right; left; exact hu].
  - intros A F hA hB. left.
    refine (uc_w _ _ hC A F (withUpper_low_inv hUp hlt hA) (fun a B hd hFB => withUpper_low_inv hUp hlt (hB a B _ hFB))).
    destruct hd as [hc | hu]; [left; exact hc | right; left; exact hu].
Qed.

Lemma withUpper_H_IMPRED_sound {Upper : Tree -> Tree -> Prop} {allowLem : Prop}
  (hUp : forall T v, Upper T v -> exists tag dat, T = tExtTy tag dat /\ 6 <= tag) :
  ExtSoundHandler (WithUpper Upper) allowLem H_IMPRED_m.
Proof.
  assert (hS : SuperClosed (WithUpper Upper)).
  { refine (mkSuperClosed _ (withUpper_ext_only hUp)
      (withUpper_univClosed_low (tg := 1) hUp (ltac:(repeat constructor)) (sc_sup_cl _ uncond_superClosed))
      (fun k => or_introl (sc_sup_univ _ uncond_superClosed k))
      (fun A B hA hB => or_introl (sc_sup_sub _ uncond_superClosed A B
        (withUpper_low_inv (tg := 1) hUp (ltac:(repeat constructor)) hA)
        (withUpper_low_inv (tg := 1) hUp (ltac:(repeat constructor)) hB)))
      (fun A B => withUpper_univClosed_low (tg := 0) hUp (ltac:(repeat constructor)) (sc_sub_cl _ uncond_superClosed A B))
      (fun A B => or_introl (sc_sub_l _ uncond_superClosed A B))
      (fun A B => or_introl (sc_sub_r _ uncond_superClosed A B))). }
  assert (hM : MahloClosed (WithUpper Upper)).
  { refine (mkMahloClosed _ (withUpper_ext_only hUp)
      (withUpper_univClosed_low (tg := 3) hUp (ltac:(repeat constructor)) (mc_m_cl _ uncond_mahloClosed))
      (fun X hX => or_introl (mc_m_lower _ uncond_mahloClosed X hX))
      (fun A B hA hB => or_introl (mc_m_sub _ uncond_mahloClosed A B
        (withUpper_low_inv (tg := 3) hUp (ltac:(repeat constructor)) hA)
        (withUpper_low_inv (tg := 3) hUp (ltac:(repeat constructor)) hB)))
      (fun F => or_introl (mc_m_sm _ uncond_mahloClosed F))
      (fun F => withUpper_univClosed_low (tg := 2) hUp (ltac:(repeat constructor)) (mc_sm_cl _ uncond_mahloClosed F))
      (fun F X hX => or_introl (mc_sm_lower _ uncond_mahloClosed F X hX))
      (fun F X Y hX hFY => or_introl (mc_sm_refl _ uncond_mahloClosed F X Y
        (withUpper_low_inv (tg := 2) hUp (ltac:(repeat constructor)) hX) hFY))). }
  assert (hP : Pi3Closed (WithUpper Upper)).
  { refine (mkPi3Closed _ (withUpper_ext_only hUp)
      (withUpper_univClosed_low (tg := 4) hUp (ltac:(repeat constructor)) (p3_cl _ uncond_pi3Closed))
      (fun X hX => or_introl (p3_lower _ uncond_pi3Closed X hX))
      (fun A B hA hB => or_introl (p3_sub _ uncond_pi3Closed A B
        (withUpper_low_inv (tg := 4) hUp (ltac:(repeat constructor)) hA)
        (withUpper_low_inv (tg := 4) hUp (ltac:(repeat constructor)) hB)))
      (fun F => or_introl (p3_sm _ uncond_pi3Closed F))). }
  assert (hI : ImpredClosed (WithUpper Upper)).
  { refine (mkImpredClosed _ (withUpper_ext_only hUp)
      (fun P hp => or_introl (ic_pred _ uncond_impredClosed P hp))
      (fun a b => or_introl (ic_eq _ uncond_impredClosed a b)) _ _).
    - intros A F hA hB. left.
      refine (ic_sigma _ uncond_impredClosed A F (withUpper_low_inv (tg := 5) hUp (ltac:(repeat constructor)) hA)
        (fun a B hd hFB => withUpper_low_inv (tg := 5) hUp (ltac:(repeat constructor)) (hB a B _ hFB))).
      destruct hd as [hc | hu]; [left; exact hc | right; left; exact hu].
    - intros A F hB. left.
      refine (ic_pi _ uncond_impredClosed A F
        (fun a B hd hFB => withUpper_low_inv (tg := 5) hUp (ltac:(repeat constructor)) (hB a B _ hFB))).
      destruct hd as [hc | hu]; [left; exact hc | right; left; exact hu]. }
  exact (handle_ext_sound (step_impred_sound hI)
    (handle_ext_sound (step_pi3_sound hP)
      (handle_ext_sound (step_mahlo_sound hM)
        (handle_ext_sound (step_super_sound hS) h_ext_core_sound)))).
Qed.

(* ---- 9a. Unconditional Fuel/Proof-Independent Strict Separation ---- *)


Lemma le_1_3  : 1 <= 3.  Proof. repeat constructor. Qed.
Lemma le_6_7  : 6 <= 7.  Proof. repeat constructor. Qed.
Lemma le_6_8  : 6 <= 8.  Proof. repeat constructor. Qed.
Lemma le_6_9  : 6 <= 9.  Proof. repeat constructor. Qed.
Lemma le_6_10 : 6 <= 10. Proof. repeat constructor. Qed.
Lemma le_6_11 : 6 <= 11. Proof. repeat constructor. Qed.
Lemma le_8_10 : 8 <= 10. Proof. repeat constructor. Qed.
Lemma le_8_11 : 8 <= 11. Proof. repeat constructor. Qed.
Lemma lt_5_6  : 5 < 6.   Proof. repeat constructor. Qed.

Definition HighMask (bound : nat) (T _v : Tree) : Prop :=
  exists tag dat, T = tExtTy tag dat /\ 6 <= tag /\ tag <= bound.

Lemma highMask_ext (b : nat) : forall T v, HighMask b T v -> exists tag dat, T = tExtTy tag dat /\ 6 <= tag.
Proof. intros T v [tag [dat [he [h6 _]]]]. exists tag, dat. exact (conj he h6). Qed.

Lemma mask_cl (b tg : nat) (h6 : 6 <= tg) (hle : tg <= b) (dat : Tree) :
  UnivClosed (WithUpper (HighMask b)) (tExtTy tg dat).
Proof.
  refine (mkUnivClosed _ _ (fun _ _ => or_intror (ex_intro _ tg (ex_intro _ dat (conj eq_refl (conj h6 hle)))))
    (fun _ _ => or_intror (ex_intro _ tg (ex_intro _ dat (conj eq_refl (conj h6 hle)))))
    (fun _ _ _ _ => or_intror (ex_intro _ tg (ex_intro _ dat (conj eq_refl (conj h6 hle)))))
    (fun _ _ _ _ => or_intror (ex_intro _ tg (ex_intro _ dat (conj eq_refl (conj h6 hle)))))
    (fun _ _ _ _ => or_intror (ex_intro _ tg (ex_intro _ dat (conj eq_refl (conj h6 hle)))))).
Qed.

Lemma mask_H_CLASSICAL (b : nat) (h6 : 6 <= b) :
  ExtSoundHandler (WithUpper (HighMask b)) True H_CLASSICAL_m.
Proof.
  exact (handle_ext_sound (step_classical_sound (mkClassicalClosed _ _
    (withUpper_ext_only (highMask_ext b))
    (fun j => mask_cl b 6 (le_n 6) h6 (natToTree j))
    (fun j _ _ => or_intror (ex_intro _ 6 (ex_intro _ (natToTree j) (conj eq_refl (conj (le_n 6) h6)))))
    (fun _ j _ => or_intror (ex_intro _ 6 (ex_intro _ (natToTree j) (conj eq_refl (conj (le_n 6) h6)))))
    I
    (fun P hP => uncond_iprop_inv (withUpper_low_inv (tg := 5) (highMask_ext b) lt_5_6 hP))))
    (withUpper_H_IMPRED_sound (highMask_ext b))).
Qed.

Lemma mask_H_TG (b : nat) (h7 : 7 <= b) :
  ExtSoundHandler (WithUpper (HighMask b)) True H_TG_m.
Proof.
  exact (handle_ext_sound (step_tg_sound (mkTGClosed _
    (withUpper_ext_only (highMask_ext b))
    (fun X => mask_cl b 7 (le_S _ _ (le_n 6)) h7 X)
    (fun X _ => or_intror (ex_intro _ 7 (ex_intro _ X (conj eq_refl (conj (le_S _ _ (le_n 6)) h7)))))
    (fun X _ _ => or_intror (ex_intro _ 7 (ex_intro _ X (conj eq_refl (conj (le_S _ _ (le_n 6)) h7)))))
    (fun Y _ _ => or_intror (ex_intro _ 7 (ex_intro _ (tGrothUniv Y) (conj eq_refl (conj (le_S _ _ (le_n 6)) h7)))))))
    (mask_H_CLASSICAL b (nat_le_trans _ _ _ (le_S _ _ (le_n 6)) h7))).
Qed.

Lemma mask_H_LC_MAHLO (b : nat) (h8 : 8 <= b) :
  ExtSoundHandler (WithUpper (HighMask b)) True H_LC_MAHLO_m.
Proof.
  exact (handle_ext_sound (step_lc_mahlo_sound (mkLCUnivClosed _ _ _
    (withUpper_ext_only (highMask_ext b))
    (mask_cl b 8 le_6_8 h8 TLeaf)
    (fun _ _ => or_intror (ex_intro _ 8 (ex_intro _ TLeaf (conj eq_refl (conj le_6_8 h8)))))
    (fun _ _ => or_intror (ex_intro _ 8 (ex_intro _ TLeaf (conj eq_refl (conj le_6_8 h8)))))))
    (mask_H_TG b (nat_le_trans _ _ _ (le_S _ _ (le_n 7)) h8))).
Qed.

Lemma mask_H_MEAS (b : nat) (h9 : 9 <= b) :
  ExtSoundHandler (WithUpper (HighMask b)) True H_MEAS_m.
Proof.
  exact (handle_ext_sound (step_meas_sound (mkLCUnivClosed _ _ _
    (withUpper_ext_only (highMask_ext b))
    (mask_cl b 9 le_6_9 h9 TLeaf)
    (fun _ _ => or_intror (ex_intro _ 9 (ex_intro _ TLeaf (conj eq_refl (conj le_6_9 h9)))))
    (fun _ _ => or_intror (ex_intro _ 9 (ex_intro _ TLeaf (conj eq_refl (conj le_6_9 h9)))))))
    (mask_H_LC_MAHLO b (nat_le_trans _ _ _ (le_S _ _ (le_n 8)) h9))).
Qed.

Lemma mask_H_WOODIN (b : nat) (h10 : 10 <= b) :
  ExtSoundHandler (WithUpper (HighMask b)) True H_WOODIN_m.
Proof.
  exact (handle_ext_sound (step_woodin_sound (mkLCUnivClosed _ _ _
    (withUpper_ext_only (highMask_ext b))
    (mask_cl b 10 le_6_10 h10 TLeaf)
    (fun _ _ => or_intror (ex_intro _ 10 (ex_intro _ TLeaf (conj eq_refl (conj le_6_10 h10)))))
    (fun _ _ => or_intror (ex_intro _ 10 (ex_intro _ TLeaf (conj eq_refl (conj le_6_10 h10)))))))
    (mask_H_MEAS b (nat_le_trans _ _ _ (le_S _ _ (le_n 9)) h10))).
Qed.

Lemma mask_H_VOPENKA (b : nat) (h11 : 11 <= b) :
  ExtSoundHandler (WithUpper (HighMask b)) True H_VOPENKA_m.
Proof.
  exact (handle_ext_sound (step_vopenka_sound (mkLCUnivClosed _ _ _
    (withUpper_ext_only (highMask_ext b))
    (mask_cl b 11 le_6_11 h11 TLeaf)
    (fun _ _ => or_intror (ex_intro _ 11 (ex_intro _ TLeaf (conj eq_refl (conj le_6_11 h11)))))
    (fun _ _ => or_intror (ex_intro _ 11 (ex_intro _ TLeaf (conj eq_refl (conj le_6_11 h11)))))))
    (mask_H_WOODIN b (nat_le_trans _ _ _ (le_S _ _ (le_n 10)) h11))).
Qed.

Definition LowMask (bound : nat) (T _v : Tree) : Prop :=
  exists t d, T = tExtTy t d /\ t <= bound.

Lemma lowMask_cl (b tg : nat) (hle : tg <= b) (dat : Tree) :
  UnivClosed (LowMask b) (tExtTy tg dat).
Proof.
  refine (mkUnivClosed _ _ (fun _ _ => ex_intro _ tg (ex_intro _ dat (conj eq_refl hle)))
    (fun _ _ => ex_intro _ tg (ex_intro _ dat (conj eq_refl hle)))
    (fun _ _ _ _ => ex_intro _ tg (ex_intro _ dat (conj eq_refl hle)))
    (fun _ _ _ _ => ex_intro _ tg (ex_intro _ dat (conj eq_refl hle)))
    (fun _ _ _ _ => ex_intro _ tg (ex_intro _ dat (conj eq_refl hle)))).
Qed.

Lemma lowMask_H_SUPER (b : nat) (h1 : 1 <= b) :
  ExtSoundHandler (LowMask b) False H_SUPER_m.
Proof.
  exact (handle_ext_sound (step_super_sound (mkSuperClosed _
    (fun _ _ '(ex_intro _ t (ex_intro _ d (conj e _))) => ex_intro _ t (ex_intro _ d e))
    (lowMask_cl b 1 h1 TLeaf)
    (fun _ => ex_intro _ 1 (ex_intro _ TLeaf (conj eq_refl h1)))
    (fun _ _ _ _ => ex_intro _ 1 (ex_intro _ TLeaf (conj eq_refl h1)))
    (fun A B => lowMask_cl b 0 (nat_le_0_l _) (TFork A B))
    (fun A B => ex_intro _ 0 (ex_intro _ (TFork A B) (conj eq_refl (nat_le_0_l _))))
    (fun A B => ex_intro _ 0 (ex_intro _ (TFork A B) (conj eq_refl (nat_le_0_l _))))))
    h_ext_core_sound).
Qed.

Lemma lowMask_H_MAHLO (b : nat) (h3 : 3 <= b) :
  ExtSoundHandler (LowMask b) False H_MAHLO_m.
Proof.
  exact (handle_ext_sound (step_mahlo_sound (mkMahloClosed _
    (fun _ _ '(ex_intro _ t (ex_intro _ d (conj e _))) => ex_intro _ t (ex_intro _ d e))
    (lowMask_cl b 3 h3 TLeaf)
    (fun _ _ => ex_intro _ 3 (ex_intro _ TLeaf (conj eq_refl h3)))
    (fun _ _ _ _ => ex_intro _ 3 (ex_intro _ TLeaf (conj eq_refl h3)))
    (fun _ => ex_intro _ 3 (ex_intro _ TLeaf (conj eq_refl h3)))
    (fun F => lowMask_cl b 2 (nat_le_trans _ _ _ (le_S _ _ (le_n 2)) h3) F)
    (fun F _ _ => ex_intro _ 2 (ex_intro _ F (conj eq_refl (nat_le_trans _ _ _ (le_S _ _ (le_n 2)) h3))))
    (fun F _ _ _ _ => ex_intro _ 2 (ex_intro _ F (conj eq_refl (nat_le_trans _ _ _ (le_S _ _ (le_n 2)) h3))))))
    (lowMask_H_SUPER b (nat_le_trans _ _ _ le_1_3 h3))).
Qed.

Lemma lowMask_H_PI3 (b : nat) (h4 : 4 <= b) :
  ExtSoundHandler (LowMask b) False H_PI3_m.
Proof.
  exact (handle_ext_sound (step_pi3_sound (mkPi3Closed _
    (fun _ _ '(ex_intro _ t (ex_intro _ d (conj e _))) => ex_intro _ t (ex_intro _ d e))
    (lowMask_cl b 4 h4 TLeaf)
    (fun _ _ => ex_intro _ 4 (ex_intro _ TLeaf (conj eq_refl h4)))
    (fun _ _ _ _ => ex_intro _ 4 (ex_intro _ TLeaf (conj eq_refl h4)))
    (fun _ => ex_intro _ 4 (ex_intro _ TLeaf (conj eq_refl h4)))))
    (lowMask_H_MAHLO b (nat_le_trans _ _ _ (le_S _ _ (le_n 3)) h4))).
Qed.

Lemma tier_rejects_high_tag {tier : PowerTier} {tg : nat} {dat v pf : Tree} {fuel : nat}
  (h : PowerChecks tier fuel (tExtTy tg dat) v pf)
  (hgt : match tier with
    | pSuper => 1 < tg | pMahlo => 3 < tg | pPi3 => 4 < tg | pImpred => 5 < tg
    | pClassical => 6 < tg | pTG => 7 < tg | pLCMahlo => 8 < tg
    | pMeas => 9 < tg | pWoodin => 10 < tg | pVopenka => 11 < tg end) : False.
Proof.
  destruct tier.
  - destruct (extElem_extTy_inv (check_eff_ext_m_sound (lowMask_H_SUPER 1 (le_n 1))
      (eq_sym (check_eff_eval H_SUPER_l1 H_SUPER_l2 h)))) as [t [d [he hle]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (extElem_extTy_inv (check_eff_ext_m_sound (lowMask_H_MAHLO 3 (le_n 3))
      (eq_sym (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h)))) as [t [d [he hle]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (extElem_extTy_inv (check_eff_ext_m_sound (lowMask_H_PI3 4 (le_n 4))
      (eq_sym (check_eff_eval H_PI3_l1 H_PI3_l2 h)))) as [t [d [he hle]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - pose proof (extElem_extTy_inv (power_uncond_elem (tier := pImpred) (le_n 3) h)) as hu.
    destruct hu as [[e _] | [[A [B [e _]]] | [[e _] | [[F [e _]] | [[e _] | [e _]]]]]];
      destruct (extTy_inj e) as [et _]; subst tg; unfold lt in hgt;
      repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end; match goal with H : S _ <= 0 |- _ => inversion H end.
  - destruct (withUpper_high_inv (nat_le_of_lt hgt) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_CLASSICAL 6 (le_n 6))
        (eq_sym (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h))))) as [t [d [he [_ hle]]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (withUpper_high_inv (nat_le_trans _ _ _ (le_S _ _ (le_n 6)) (nat_le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_TG 7 (le_n 7))
        (eq_sym (check_eff_eval H_TG_l1 H_TG_l2 h))))) as [t [d [he [_ hle]]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (withUpper_high_inv (nat_le_trans _ _ _ le_6_8 (nat_le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_LC_MAHLO 8 (le_n 8))
        (eq_sym (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h))))) as [t [d [he [_ hle]]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (withUpper_high_inv (nat_le_trans _ _ _ le_6_9 (nat_le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_MEAS 9 (le_n 9))
        (eq_sym (check_eff_eval H_MEAS_l1 H_MEAS_l2 h))))) as [t [d [he [_ hle]]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (withUpper_high_inv (nat_le_trans _ _ _ le_6_10 (nat_le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_WOODIN 10 (le_n 10))
        (eq_sym (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h))))) as [t [d [he [_ hle]]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (withUpper_high_inv (nat_le_trans _ _ _ le_6_11 (nat_le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (mask_H_VOPENKA 11 (le_n 11))
        (eq_sym (check_eff_eval H_VOPENKA_l1 H_VOPENKA_l2 h))))) as [t [d [he [_ hle]]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
Qed.

Definition mkExtPf0 (opTag subTag : nat) : Tree :=
  TFork (TFork TLeaf
    (TFork (TStem (natToTree opTag)) (TFork (natToTree subTag) (natToTree 2))))
    TLeaf.

Ltac solve_tier_lt t1 hlt :=
  destruct t1; unfold tierRank, lt in hlt;
  repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end;
  try (match goal with H : S _ <= 0 |- _ => inversion H end); repeat constructor.

Ltac step_ext_witness :=
  unfold check_eff_m, mkExtPf0;
  cbn [eff_engine_m natToTree pair_fst_m pair_snd_m triT];
  rewrite env_pruned_nil;
  cbn [selT is_eff_op_m is_fork_m is_stem_m is_leaf_m pair_fst_m pair_snd_m triT].

Theorem strict_sep_core_proved : exists fuel T v pf,
    PowerChecks pSuper fuel T v pf /\
    forall fuel' pf', ~ EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel') T v pf' tTrue.
Proof.
  exists 2, tSuperUniv, (tUniv 0), (mkExtPf0 0 0).
  split; [| intros fl' pf' h; exact (H_FULL_never_extTy h)].
  assert (hchk : check_eff_m t_H_SUPER H_SUPER_c1 H_SUPER_m (natToTree 2) tSuperUniv (tUniv 0) (mkExtPf0 0 0) = TLeaf).
  { step_ext_witness. unfold H_SUPER_m. cbn [is_fork_m is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
    unfold step_super_m. cbn [is_fork_m pair_fst_m pair_snd_m triT selT].
    rewrite eval_goal_done_2. cbn [is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
    change (is_ext_unit_m TLeaf N1 (TStem tSuperUniv)) with (is_ext_unit_m TLeaf (natToTree 1) (TStem (tExtTy 1 TLeaf))).
    rewrite is_ext_unit_conc. cbn [selT]. exact is_core_univ_v_conc_0. }
  unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
  exact (check_eff_run H_SUPER_l1 H_SUPER_l2 (natToTree 2) tSuperUniv (tUniv 0) (mkExtPf0 0 0)).
Qed.

Theorem power_strict_sep : forall t1 t2,
    lt (tierRank t1) (tierRank t2) ->
    exists fuel T v pf, PowerChecks t2 fuel T v pf /\ forall fuel' pf', ~ PowerChecks t1 fuel' T v pf'.
Proof.
  intros t1 t2 hlt.
  destruct t2.
  - exfalso. inversion hlt.
  - exists 2, tMahlo, tSuperUniv, (mkExtPf0 1 16).
    split; [| intros fl' pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_MAHLO H_MAHLO_c1 H_MAHLO_m (natToTree 2) tMahlo tSuperUniv (mkExtPf0 1 16) = TLeaf).
    { step_ext_witness. unfold H_MAHLO_m. cbn [is_fork_m is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      unfold step_mahlo_m. cbn [is_fork_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      rewrite eval_goal_done_2. cbn [is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      change (is_ext_unit_m TLeaf N3 (TStem tMahlo)) with (is_ext_unit_m TLeaf (natToTree 3) (TStem (tExtTy 3 TLeaf))).
      rewrite is_ext_unit_conc. cbn [selT]. exact is_small_or_sup_v_super. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_MAHLO_l1 H_MAHLO_l2 (natToTree 2) tMahlo tSuperUniv (mkExtPf0 1 16)).
  - exists 2, tPi3Univ, tMahlo, (mkExtPf0 2 16).
    split; [| intros fl' pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_PI3 H_PI3_c1 H_PI3_m (natToTree 2) tPi3Univ tMahlo (mkExtPf0 2 16) = TLeaf).
    { step_ext_witness. unfold H_PI3_m. cbn [is_fork_m is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      unfold step_pi3_m. cbn [is_fork_m pair_fst_m pair_snd_m triT selT].
      rewrite eval_goal_done_2. cbn [is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      change (is_ext_unit_m TLeaf N4 (TStem tPi3Univ)) with (is_ext_unit_m TLeaf (natToTree 4) (TStem (tExtTy 4 TLeaf))).
      rewrite is_ext_unit_conc. cbn [selT]. exact is_upto_mahlo_v_mahlo. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_PI3_l1 H_PI3_l2 (natToTree 2) tPi3Univ tMahlo (mkExtPf0 2 16)).
  - exists 2, tIProp, tEmpty, (mkExtPf0 3 1).
    split; [| intros fl' pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_IMPRED H_IMPRED_c1 H_IMPRED_m (natToTree 2) tIProp tEmpty (mkExtPf0 3 1) = TLeaf).
    { step_ext_witness. unfold H_IMPRED_m. cbn [is_fork_m is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      unfold step_impred_m. cbn [is_fork_m pair_fst_m pair_snd_m triT selT].
      rewrite eval_goal_done_2. cbn [is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      change (is_ext_unit_m TLeaf N5 (TStem tIProp)) with (is_ext_unit_m TLeaf (natToTree 5) (TStem (tExtTy 5 TLeaf))).
      rewrite is_ext_unit_conc. cbn [selT]. exact Ty_is_pred_tEmpty. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_IMPRED_l1 H_IMPRED_l2 (natToTree 2) tIProp tEmpty (mkExtPf0 3 1)).
  - exists 2, (tSetUniv 0), tIProp, (mkExtPf0 4 16).
    split; [| intros fl' pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_CLASSICAL H_CLASSICAL_c1 H_CLASSICAL_m (natToTree 2) (tSetUniv 0) tIProp (mkExtPf0 4 16) = TLeaf).
    { step_ext_witness. unfold H_CLASSICAL_m. cbn [is_fork_m is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      unfold step_classical_m. cbn [is_fork_m pair_fst_m pair_snd_m triT selT].
      rewrite eval_goal_done_2. cbn [is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      rewrite ext_set_level_conc. cbn [is_stem_m pair_fst_m pair_snd_m triT selT].
      exact is_upto_iprop_v_iprop. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_CLASSICAL_l1 H_CLASSICAL_l2 (natToTree 2) (tSetUniv 0) tIProp (mkExtPf0 4 16)).
  - exists 2, (tGrothUniv (tSetUniv 0)), (tSetUniv 0), (mkExtPf0 5 14).
    split; [| intros fl' pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_TG H_TG_c1 H_TG_m (natToTree 2) (tGrothUniv (tSetUniv 0)) (tSetUniv 0) (mkExtPf0 5 14) = TLeaf).
    { step_ext_witness. unfold H_TG_m. cbn [is_fork_m is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      unfold step_tg_m. cbn [is_fork_m pair_fst_m pair_snd_m triT selT].
      rewrite eval_goal_done_2. cbn [is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      change (ext_ty_dat_m TLeaf N7 (TStem (tGrothUniv (tSetUniv 0))))
        with (ext_ty_dat_m TLeaf (natToTree 7) (TStem (tExtTy 7 (tSetUniv 0)))).
      rewrite ext_ty_dat_conc. cbn [is_stem_m pair_fst_m pair_snd_m triT selT].
      rewrite check_eq_go_refl_1. cbn [tree_eq_m selT].
      rewrite is_upto_set_v_set0. reflexivity. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_TG_l1 H_TG_l2 (natToTree 2) (tGrothUniv (tSetUniv 0)) (tSetUniv 0) (mkExtPf0 5 14)).
  - exists 2, tBigMahlo, (tSetUniv 0), (mkExtPf0 6 16).
    split; [| intros fl' pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_LC_MAHLO H_LC_MAHLO_c1 H_LC_MAHLO_m (natToTree 2) tBigMahlo (tSetUniv 0) (mkExtPf0 6 16) = TLeaf).
    { step_ext_witness. unfold H_LC_MAHLO_m. cbn [is_fork_m is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      unfold step_lc_mahlo_m. cbn [is_fork_m pair_fst_m pair_snd_m triT selT].
      rewrite eval_goal_done_2. cbn [is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      change (is_ext_unit_m TLeaf N8 (TStem tBigMahlo)) with (is_ext_unit_m TLeaf (natToTree 8) (TStem (tExtTy 8 TLeaf))).
      rewrite is_ext_unit_conc. cbn [selT]. exact is_upto_set_v_set0. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_LC_MAHLO_l1 H_LC_MAHLO_l2 (natToTree 2) tBigMahlo (tSetUniv 0) (mkExtPf0 6 16)).
  - exists 2, tMeasUniv, tBigMahlo, (mkExtPf0 7 16).
    split; [| intros fl' pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_MEAS H_MEAS_c1 H_MEAS_m (natToTree 2) tMeasUniv tBigMahlo (mkExtPf0 7 16) = TLeaf).
    { step_ext_witness. unfold H_MEAS_m. cbn [is_fork_m is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      unfold step_meas_m. cbn [is_fork_m pair_fst_m pair_snd_m triT selT].
      rewrite eval_goal_done_2. cbn [is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      change (is_ext_unit_m TLeaf (natToTree 9) (TStem tMeasUniv)) with (is_ext_unit_m TLeaf (natToTree 9) (TStem (tExtTy 9 TLeaf))).
      rewrite is_ext_unit_conc. cbn [selT]. exact is_upto_bm_v_bm. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_MEAS_l1 H_MEAS_l2 (natToTree 2) tMeasUniv tBigMahlo (mkExtPf0 7 16)).
  - exists 2, tWoodinUniv, tMeasUniv, (mkExtPf0 8 16).
    split; [| intros fl' pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_WOODIN H_WOODIN_c1 H_WOODIN_m (natToTree 2) tWoodinUniv tMeasUniv (mkExtPf0 8 16) = TLeaf).
    { step_ext_witness. unfold H_WOODIN_m. cbn [is_fork_m is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      unfold step_woodin_m. cbn [is_fork_m pair_fst_m pair_snd_m triT selT].
      rewrite eval_goal_done_2. cbn [is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      change (is_ext_unit_m TLeaf (natToTree 10) (TStem tWoodinUniv)) with (is_ext_unit_m TLeaf (natToTree 10) (TStem (tExtTy 10 TLeaf))).
      rewrite is_ext_unit_conc. cbn [selT]. exact is_upto_meas_v_meas. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_WOODIN_l1 H_WOODIN_l2 (natToTree 2) tWoodinUniv tMeasUniv (mkExtPf0 8 16)).
  - exists 2, tVopenkaUniv, tWoodinUniv, (mkExtPf0 9 16).
    split; [| intros fl' pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_VOPENKA H_VOPENKA_c1 H_VOPENKA_m (natToTree 2) tVopenkaUniv tWoodinUniv (mkExtPf0 9 16) = TLeaf).
    { step_ext_witness. unfold H_VOPENKA_m. cbn [is_fork_m is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      unfold step_vopenka_m. cbn [is_fork_m pair_fst_m pair_snd_m triT selT].
      rewrite eval_goal_done_2. cbn [is_stem_m pair_fst_m pair_snd_m triT tree_eq_m selT].
      change (is_ext_unit_m TLeaf (natToTree 11) (TStem tVopenkaUniv)) with (is_ext_unit_m TLeaf (natToTree 11) (TStem (tExtTy 11 TLeaf))).
      rewrite is_ext_unit_conc. cbn [selT]. exact is_upto_woodin_v_woodin. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_VOPENKA_l1 H_VOPENKA_l2 (natToTree 2) tVopenkaUniv tWoodinUniv (mkExtPf0 9 16)).
Qed.

(* ================================================================ *)
(* 10. Relative Soundness of Classical & Large-Cardinal Tiers       *)
(* ================================================================ *)

Lemma mkRelSound {tier : PowerTier} {U : Tree -> Tree -> Prop} {allowLem : Prop}
  (hU_ext : forall T v, U T v -> exists tag dat, T = tExtTy tag dat)
  (helem : forall fuel T v pf, PowerChecks tier fuel T v pf -> ExtElem U allowLem (flen (natToTree fuel)) T v) :
  RelSound tier.
Proof.
  repeat split.
  - intros fuel v pf h. exact (extElem_no_empty hU_ext (helem fuel _ _ _ h)).
  - intros fuel f pf h. exact (extElem_no_unit_to_empty hU_ext (helem fuel _ _ _ h)).
  - intros fuel v pf h. exact (extElem_no_false_eq hU_ext (helem fuel _ _ _ h)).
  - intros fuel T v x. exact (power_no_eff_pure tier fuel T v x).
Qed.

Definition ClassicalUpper (M : OmegaInaccModel) (T v : Tree) : Prop :=
  exists j, T = tSetUniv j /\ SetUnivIn M j v.

Lemma classicalUpper_ext (M : OmegaInaccModel) :
  forall T v, ClassicalUpper M T v -> exists tag dat, T = tExtTy tag dat /\ 6 <= tag.
Proof.
  intros T v [j [he _]]. exists 6, (natToTree j). exact (conj he (le_n 6)).
Qed.

Lemma classical_set_inv {M : OmegaInaccModel} {j v}
  (h : WithUpper (ClassicalUpper M) (tSetUniv j) v) : SetUnivIn M j v.
Proof.
  destruct (withUpper_high_inv (tg := 6) (le_n 6) h) as [j' [e hS]].
  pose proof (natToTree_inj _ _ (proj2 (extTy_inj e))) as ->. exact hS.
Qed.

Lemma classical_H_sound (M : OmegaInaccModel) :
  ExtSoundHandler (WithUpper (ClassicalUpper M)) True H_CLASSICAL_m.
Proof.
  refine (handle_ext_sound (step_classical_sound (mkClassicalClosed _ _
    (withUpper_ext_only (classicalUpper_ext M))
    (fun j => mkUnivClosed _ _
      (fun P hp => or_intror (ex_intro _ j (conj eq_refl (om_set_pred M j P hp))))
      (fun a b => or_intror (ex_intro _ j (conj eq_refl (om_set_eq M j a b))))
      (fun A F hA hB => or_intror (ex_intro _ j (conj eq_refl (om_set_sigma M j A F (classical_set_inv hA) (fun a B hc hFB => classical_set_inv (hB a B (or_introl hc) hFB))))))
      (fun A F hA hB => or_intror (ex_intro _ j (conj eq_refl (om_set_pi M j A F (classical_set_inv hA) (fun a B hc hFB => classical_set_inv (hB a B (or_introl hc) hFB))))))
      (fun A F hA hB => or_intror (ex_intro _ j (conj eq_refl (om_set_w M j A F (classical_set_inv hA) (fun a B hc hFB => classical_set_inv (hB a B (or_introl hc) hFB)))))))
    (fun j X hX => or_intror (ex_intro _ j (conj eq_refl (om_set_lower M j X hX))))
    (fun i j hlt => or_intror (ex_intro _ j (conj eq_refl (om_set_cumul M i j hlt))))
    I
    (fun P hP => uncond_iprop_inv (withUpper_low_inv (tg := 5) (classicalUpper_ext M) lt_5_6 hP))))
    (withUpper_H_IMPRED_sound (classicalUpper_ext M))).
Qed.

Theorem sound_classical_proved : forall M : OmegaInaccModel,
    RelSound pClassical /\
    (forall fuel k pf, ~ PowerChecks pClassical fuel (tSetUniv k) (tSetUniv k) pf) /\
    (forall fuel P v pf, PowerChecks pClassical fuel (tFn (tFn (tFn P tEmpty) tEmpty) P) v pf ->
      forall Q, TySem 0 P Q -> ~ (~ exists x, Q x) -> exists x, Q x).
Proof.
  intro M.
  assert (helem : forall fuel T v pf, PowerChecks pClassical fuel T v pf ->
      ExtElem (WithUpper (ClassicalUpper M)) True (flen (natToTree fuel)) T v).
  { intros fuel T v pf h.
    exact (check_eff_ext_m_sound (classical_H_sound M) (eq_sym (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h))). }
  split; [exact (mkRelSound (withUpper_ext_only (classicalUpper_ext M)) helem) |].
  split.
  - intros fuel k pf h.
    destruct (withUpper_high_inv (le_n 6) (extElem_extTy_inv (helem fuel _ _ _ h))) as [j [e hS]].
    pose proof (natToTree_inj _ _ (proj2 (extTy_inj e))) as ->.
    exact (om_no_self M j hS).
  - intros fuel P v pf _ Q _ hn.
    destruct (om_em M (exists x, Q x)) as [hex | hnex]; [exact hex | exfalso; exact (hn hnex)].
Qed.

Definition TGUpper (M : TGModel) (T v : Tree) : Prop :=
  ClassicalUpper (tg_base M) T v \/ (exists X, T = tGrothUniv X /\ GrothIn M X v).

Lemma tgUpper_ext (M : TGModel) :
  forall T v, TGUpper M T v -> exists tag dat, T = tExtTy tag dat /\ 6 <= tag.
Proof.
  intros T v [hc | [X [he _]]]; [exact (classicalUpper_ext (tg_base M) T v hc) |].
  exists 7, X. exact (conj he (le_S _ _ (le_n 6))).
Qed.

Lemma tg_set_inv {M : TGModel} {j v} (h : WithUpper (TGUpper M) (tSetUniv j) v) : SetUnivIn (tg_base M) j v.
Proof.
  destruct (withUpper_high_inv (le_n 6) h) as [[j' [e hS]] | [X [e _]]].
  - pose proof (natToTree_inj _ _ (proj2 (extTy_inj e))) as ->. exact hS.
  - exfalso. inv_extTy e.
Qed.

Lemma tg_groth_inv {M : TGModel} {X v} (h : WithUpper (TGUpper M) (tGrothUniv X) v) : GrothIn M X v.
Proof.
  destruct (withUpper_high_inv (le_S _ _ (le_n 6)) h) as [[j [e _]] | [X' [e hG]]].
  - exfalso. inv_extTy e.
  - destruct (extTy_inj e) as [_ ->]. exact hG.
Qed.

Lemma tg_H_sound (M : TGModel) : ExtSoundHandler (WithUpper (TGUpper M)) True H_TG_m.
Proof.
  assert (hCl : ExtSoundHandler (WithUpper (TGUpper M)) True H_CLASSICAL_m).
  { exact (handle_ext_sound (step_classical_sound (mkClassicalClosed _ _
      (withUpper_ext_only (tgUpper_ext M))
      (fun j => mkUnivClosed _ _
        (fun P hp => or_intror (or_introl (ex_intro _ j (conj eq_refl (om_set_pred (tg_base M) j P hp)))))
        (fun a b => or_intror (or_introl (ex_intro _ j (conj eq_refl (om_set_eq (tg_base M) j a b)))))
        (fun A F hA hB => or_intror (or_introl (ex_intro _ j (conj eq_refl (om_set_sigma (tg_base M) j A F (tg_set_inv hA) (fun a B hc hFB => tg_set_inv (hB a B (or_introl hc) hFB)))))))
        (fun A F hA hB => or_intror (or_introl (ex_intro _ j (conj eq_refl (om_set_pi (tg_base M) j A F (tg_set_inv hA) (fun a B hc hFB => tg_set_inv (hB a B (or_introl hc) hFB)))))))
        (fun A F hA hB => or_intror (or_introl (ex_intro _ j (conj eq_refl (om_set_w (tg_base M) j A F (tg_set_inv hA) (fun a B hc hFB => tg_set_inv (hB a B (or_introl hc) hFB))))))))
      (fun j X hX => or_intror (or_introl (ex_intro _ j (conj eq_refl (om_set_lower (tg_base M) j X hX)))))
      (fun i j hlt => or_intror (or_introl (ex_intro _ j (conj eq_refl (om_set_cumul (tg_base M) i j hlt)))))
      I
      (fun P hP => uncond_iprop_inv (withUpper_low_inv (tg := 5) (tgUpper_ext M) lt_5_6 hP))))
      (withUpper_H_IMPRED_sound (tgUpper_ext M))). }
  exact (handle_ext_sound (step_tg_sound (mkTGClosed _
    (withUpper_ext_only (tgUpper_ext M))
    (fun X => mkUnivClosed _ _
      (fun P hp => or_intror (or_intror (ex_intro _ X (conj eq_refl (tg_pred M X P hp)))))
      (fun a b => or_intror (or_intror (ex_intro _ X (conj eq_refl (tg_eq M X a b)))))
      (fun A F hA hB => or_intror (or_intror (ex_intro _ X (conj eq_refl (tg_sigma M X A F (tg_groth_inv hA) (fun a B hc hFB => tg_groth_inv (hB a B (or_introl hc) hFB)))))))
      (fun A F hA hB => or_intror (or_intror (ex_intro _ X (conj eq_refl (tg_pi M X A F (tg_groth_inv hA) (fun a B hc hFB => tg_groth_inv (hB a B (or_introl hc) hFB)))))))
      (fun A F hA hB => or_intror (or_intror (ex_intro _ X (conj eq_refl (tg_w M X A F (tg_groth_inv hA) (fun a B hc hFB => tg_groth_inv (hB a B (or_introl hc) hFB))))))))
    (fun X hs => or_intror (or_intror (ex_intro _ X (conj eq_refl (tg_seed M X hs)))))
    (fun X v hv => or_intror (or_intror (ex_intro _ X (conj eq_refl (tg_lower M X v hv)))))
    (fun Y v hv => or_intror (or_intror (ex_intro _ (tGrothUniv Y) (conj eq_refl (tg_cumul M Y v (tg_groth_inv hv))))))))
    hCl).
Qed.

Theorem sound_tg_proved : forall M : TGModel,
    RelSound pTG /\ (forall fuel X pf, ~ PowerChecks pTG fuel (tGrothUniv X) (tGrothUniv X) pf).
Proof.
  intro M.
  assert (helem : forall fuel T v pf, PowerChecks pTG fuel T v pf ->
      ExtElem (WithUpper (TGUpper M)) True (flen (natToTree fuel)) T v).
  { intros fuel T v pf h. exact (check_eff_ext_m_sound (tg_H_sound M) (eq_sym (check_eff_eval H_TG_l1 H_TG_l2 h))). }
  split; [exact (mkRelSound (withUpper_ext_only (tgUpper_ext M)) helem) |].
  intros fuel X pf h. exact (tg_no_self M X (tg_groth_inv (extElem_extTy_inv (helem fuel _ _ _ h)))).
Qed.

(* Generic lifting of a `TGModel` by a top predicate `Top` on tags `>= 8` *)
Definition PlusTop (M : TGModel) (Top : Tree -> Tree -> Prop) (T v : Tree) : Prop :=
  TGUpper M T v \/ Top T v.

Lemma plusTop_ext {M : TGModel} {Top : Tree -> Tree -> Prop}
  (hTop : forall T v, Top T v -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag) :
  forall T v, PlusTop M Top T v -> exists tag dat, T = tExtTy tag dat /\ 6 <= tag.
Proof.
  intros T v [htg | ht]; [exact (tgUpper_ext M T v htg) |].
  destruct (hTop T v ht) as [tag [dat [he h8]]].
  exists tag, dat. exact (conj he (nat_le_trans _ _ _ le_6_8 h8)).
Qed.

Lemma plusTop_tg_H_sound {M : TGModel} {Top : Tree -> Tree -> Prop}
  (hTop : forall T v, Top T v -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag) :
  ExtSoundHandler (WithUpper (PlusTop M Top)) True H_TG_m.
Proof.
  assert (hset : forall j v, WithUpper (PlusTop M Top) (tSetUniv j) v -> SetUnivIn (tg_base M) j v).
  { intros j v h. destruct (withUpper_high_inv (le_n 6) h) as [[[j' [e hS]] | [X [e _]]] | ht].
    - pose proof (natToTree_inj _ _ (proj2 (extTy_inj e))) as ->. exact hS.
    - exfalso. inv_extTy e.
    - destruct (hTop _ _ ht) as [tg [d [e h8]]]. destruct (extTy_inj e) as [et _]; subst tg.
      repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end; match goal with H : S _ <= 0 |- _ => inversion H end. }
  assert (hgr : forall X v, WithUpper (PlusTop M Top) (tGrothUniv X) v -> GrothIn M X v).
  { intros X v h. destruct (withUpper_high_inv (le_S _ _ (le_n 6)) h) as [[[j [e _]] | [X' [e hG]]] | ht].
    - exfalso. inv_extTy e.
    - destruct (extTy_inj e) as [_ ->]. exact hG.
    - destruct (hTop _ _ ht) as [tg [d [e h8]]]. destruct (extTy_inj e) as [et _]; subst tg.
      repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end; match goal with H : S _ <= 0 |- _ => inversion H end. }
  assert (hCl : ExtSoundHandler (WithUpper (PlusTop M Top)) True H_CLASSICAL_m).
  { exact (handle_ext_sound (step_classical_sound (mkClassicalClosed _ _
      (withUpper_ext_only (plusTop_ext hTop))
      (fun j => mkUnivClosed _ _
        (fun P hp => or_intror (or_introl (or_introl (ex_intro _ j (conj eq_refl (om_set_pred (tg_base M) j P hp))))))
        (fun a b => or_intror (or_introl (or_introl (ex_intro _ j (conj eq_refl (om_set_eq (tg_base M) j a b))))))
        (fun A F hA hB => or_intror (or_introl (or_introl (ex_intro _ j (conj eq_refl (om_set_sigma (tg_base M) j A F (hset j A hA) (fun a B hc hFB => hset j B (hB a B (or_introl hc) hFB))))))))
        (fun A F hA hB => or_intror (or_introl (or_introl (ex_intro _ j (conj eq_refl (om_set_pi (tg_base M) j A F (hset j A hA) (fun a B hc hFB => hset j B (hB a B (or_introl hc) hFB))))))))
        (fun A F hA hB => or_intror (or_introl (or_introl (ex_intro _ j (conj eq_refl (om_set_w (tg_base M) j A F (hset j A hA) (fun a B hc hFB => hset j B (hB a B (or_introl hc) hFB)))))))))
      (fun j X hX => or_intror (or_introl (or_introl (ex_intro _ j (conj eq_refl (om_set_lower (tg_base M) j X hX))))))
      (fun i j hlt => or_intror (or_introl (or_introl (ex_intro _ j (conj eq_refl (om_set_cumul (tg_base M) i j hlt))))))
      I
      (fun P hP => uncond_iprop_inv (withUpper_low_inv (tg := 5) (plusTop_ext hTop) lt_5_6 hP))))
      (withUpper_H_IMPRED_sound (plusTop_ext hTop))). }
  exact (handle_ext_sound (step_tg_sound (mkTGClosed _
    (withUpper_ext_only (plusTop_ext hTop))
    (fun X => mkUnivClosed _ _
      (fun P hp => or_intror (or_introl (or_intror (ex_intro _ X (conj eq_refl (tg_pred M X P hp))))))
      (fun a b => or_intror (or_introl (or_intror (ex_intro _ X (conj eq_refl (tg_eq M X a b))))))
      (fun A F hA hB => or_intror (or_introl (or_intror (ex_intro _ X (conj eq_refl (tg_sigma M X A F (hgr X A hA) (fun a B hc hFB => hgr X B (hB a B (or_introl hc) hFB))))))))
      (fun A F hA hB => or_intror (or_introl (or_intror (ex_intro _ X (conj eq_refl (tg_pi M X A F (hgr X A hA) (fun a B hc hFB => hgr X B (hB a B (or_introl hc) hFB))))))))
      (fun A F hA hB => or_intror (or_introl (or_intror (ex_intro _ X (conj eq_refl (tg_w M X A F (hgr X A hA) (fun a B hc hFB => hgr X B (hB a B (or_introl hc) hFB)))))))))
    (fun X hs => or_intror (or_introl (or_intror (ex_intro _ X (conj eq_refl (tg_seed M X hs))))))
    (fun X v hv => or_intror (or_introl (or_intror (ex_intro _ X (conj eq_refl (tg_lower M X v hv))))))
    (fun Y v hv => or_intror (or_introl (or_intror (ex_intro _ (tGrothUniv Y) (conj eq_refl (tg_cumul M Y v (hgr Y v hv)))))))))
    hCl).
Qed.

Definition LCMahloTop (M : ClassicalMahloModel) (T v : Tree) : Prop := T = tBigMahlo /\ BigMahloIn M v.

Lemma lcMahloTop_ext (M : ClassicalMahloModel) :
  forall T v, LCMahloTop M T v -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag.
Proof. intros T v [-> _]. exists 8, TLeaf. exact (conj eq_refl (le_n 8)). Qed.

Lemma lcMahlo_inv {M : ClassicalMahloModel} {Top : Tree -> Tree -> Prop}
  (hTop : forall T v, Top T v -> exists tag dat, T = tExtTy tag dat /\ 9 <= tag)
  {v} (h : WithUpper (PlusTop (cm_base M) (fun T w => LCMahloTop M T w \/ Top T w)) tBigMahlo v) :
  BigMahloIn M v.
Proof.
  destruct (withUpper_high_inv (tg := 8) le_6_8 h) as [[[j [e _]] | [X [e _]]] | [[_ hb] | ht]].
  - exfalso. inv_extTy e.
  - exfalso. inv_extTy e.
  - exact hb.
  - destruct (hTop _ _ ht) as [tg [d [e h9]]]. destruct (extTy_inj e) as [et _]; subst tg.
    repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end; match goal with H : S _ <= 0 |- _ => inversion H end.
Qed.

Lemma lcMahlo_H_sound_gen (M : ClassicalMahloModel) {Top : Tree -> Tree -> Prop}
  (hTop : forall T v, Top T v -> exists tag dat, T = tExtTy tag dat /\ 9 <= tag) :
  ExtSoundHandler (WithUpper (PlusTop (cm_base M) (fun T w => LCMahloTop M T w \/ Top T w))) True H_LC_MAHLO_m.
Proof.
  assert (hExt : forall T v, (LCMahloTop M T v \/ Top T v) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | ht]; [exact (lcMahloTop_ext M T v hl) |].
    destruct (hTop T v ht) as [tg [d [he h9]]]. exists tg, d. exact (conj he (nat_le_trans _ _ _ (le_S _ _ (le_n 8)) h9)). }
  exact (handle_ext_sound (step_lc_mahlo_sound (mkLCUnivClosed _ _ _
    (withUpper_ext_only (plusTop_ext hExt))
    (mkUnivClosed _ _
      (fun P hp => or_intror (or_intror (or_introl (conj eq_refl (cm_pred M P hp)))))
      (fun a b => or_intror (or_intror (or_introl (conj eq_refl (cm_eq M a b)))))
      (fun A F hA hB => or_intror (or_intror (or_introl (conj eq_refl (cm_sigma M A F (lcMahlo_inv hTop hA) (fun a B hc hFB => lcMahlo_inv hTop (hB a B (or_introl hc) hFB)))))))
      (fun A F hA hB => or_intror (or_intror (or_introl (conj eq_refl (cm_pi M A F (lcMahlo_inv hTop hA) (fun a B hc hFB => lcMahlo_inv hTop (hB a B (or_introl hc) hFB)))))))
      (fun A F hA hB => or_intror (or_intror (or_introl (conj eq_refl (cm_w M A F (lcMahlo_inv hTop hA) (fun a B hc hFB => lcMahlo_inv hTop (hB a B (or_introl hc) hFB))))))))
    (fun X hX => or_intror (or_intror (or_introl (conj eq_refl (cm_lower M X hX)))))
    (fun X hX => or_intror (or_intror (or_introl (conj eq_refl (cm_groth M X (lcMahlo_inv hTop hX))))))))
    (plusTop_tg_H_sound hExt)).
Qed.

Theorem sound_lc_mahlo_proved : forall M : ClassicalMahloModel,
    RelSound pLCMahlo /\ (forall fuel pf, ~ PowerChecks pLCMahlo fuel tBigMahlo tBigMahlo pf).
Proof.
  intro M.
  assert (hTop : forall T (v : Tree), False -> exists tag dat, T = tExtTy tag dat /\ 9 <= tag) by (intros T v f; destruct f).
  assert (hExt : forall T v, (LCMahloTop M T v \/ False) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | f]; [exact (lcMahloTop_ext M T v hl) | destruct f]. }
  assert (helem : forall fuel T v pf, PowerChecks pLCMahlo fuel T v pf ->
      ExtElem (WithUpper (PlusTop (cm_base M) (fun T w => LCMahloTop M T w \/ False))) True (flen (natToTree fuel)) T v).
  { intros fuel T v pf h. exact (check_eff_ext_m_sound (lcMahlo_H_sound_gen M hTop) (eq_sym (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h))). }
  split; [exact (mkRelSound (withUpper_ext_only (plusTop_ext hExt)) helem) |].
  intros fuel pf h. exact (cm_no_self M (lcMahlo_inv hTop (extElem_extTy_inv (helem fuel _ _ _ h)))).
Qed.

Definition MeasTop (M : MeasurableModel) (T v : Tree) : Prop := T = tMeasUniv /\ MeasIn M v.

Lemma meas_inv {M : MeasurableModel} {Top : Tree -> Tree -> Prop}
  (hTop : forall T v, Top T v -> exists tag dat, T = tExtTy tag dat /\ 10 <= tag)
  {v} (h : WithUpper (PlusTop (cm_base (mm_base M)) (fun T w => LCMahloTop (mm_base M) T w \/ (MeasTop M T w \/ Top T w))) tMeasUniv v) :
  MeasIn M v.
Proof.
  destruct (withUpper_high_inv (tg := 9) le_6_9 h) as [[[j [e _]] | [X [e _]]] | [[e _] | [[_ hm] | ht]]].
  - exfalso. inv_extTy e.
  - exfalso. inv_extTy e.
  - exfalso. inv_extTy e.
  - exact hm.
  - destruct (hTop _ _ ht) as [tg [d [e h10]]]. destruct (extTy_inj e) as [et _]; subst tg.
    repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end; match goal with H : S _ <= 0 |- _ => inversion H end.
Qed.

Lemma meas_H_sound_gen (M : MeasurableModel) {Top : Tree -> Tree -> Prop}
  (hTop : forall T v, Top T v -> exists tag dat, T = tExtTy tag dat /\ 10 <= tag) :
  ExtSoundHandler (WithUpper (PlusTop (cm_base (mm_base M)) (fun T w => LCMahloTop (mm_base M) T w \/ (MeasTop M T w \/ Top T w)))) True H_MEAS_m.
Proof.
  assert (h9 : forall T v, (MeasTop M T v \/ Top T v) -> exists tag dat, T = tExtTy tag dat /\ 9 <= tag).
  { intros T v [[-> _] | ht]; [exists 9, TLeaf; exact (conj eq_refl (le_n 9)) |].
    destruct (hTop T v ht) as [tg [d [he h10]]]. exists tg, d. exact (conj he (nat_le_trans _ _ _ (le_S _ _ (le_n 9)) h10)). }
  assert (h8 : forall T v, (LCMahloTop (mm_base M) T v \/ (MeasTop M T v \/ Top T v)) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | hr]; [exact (lcMahloTop_ext (mm_base M) T v hl) |].
    destruct (h9 T v hr) as [tg [d [he h9']]]. exists tg, d. exact (conj he (nat_le_trans _ _ _ (le_S _ _ (le_n 8)) h9')). }
  exact (handle_ext_sound (step_meas_sound (mkLCUnivClosed _ _ _
    (withUpper_ext_only (plusTop_ext h8))
    (mkUnivClosed _ _
      (fun P hp => or_intror (or_intror (or_intror (or_introl (conj eq_refl (mm_pred M P hp))))))
      (fun a b => or_intror (or_intror (or_intror (or_introl (conj eq_refl (mm_eq M a b))))))
      (fun A F hA hB => or_intror (or_intror (or_intror (or_introl (conj eq_refl (mm_sigma M A F (meas_inv hTop hA) (fun a B hc hFB => meas_inv hTop (hB a B (or_introl hc) hFB))))))))
      (fun A F hA hB => or_intror (or_intror (or_intror (or_introl (conj eq_refl (mm_pi M A F (meas_inv hTop hA) (fun a B hc hFB => meas_inv hTop (hB a B (or_introl hc) hFB))))))))
      (fun A F hA hB => or_intror (or_intror (or_intror (or_introl (conj eq_refl (mm_w M A F (meas_inv hTop hA) (fun a B hc hFB => meas_inv hTop (hB a B (or_introl hc) hFB)))))))))
    (fun X hX => or_intror (or_intror (or_intror (or_introl (conj eq_refl (mm_lower M X hX))))))
    (fun X hX => or_intror (or_intror (or_intror (or_introl (conj eq_refl (mm_groth M X (meas_inv hTop hX)))))))))
    (lcMahlo_H_sound_gen (mm_base M) h9)).
Qed.

Theorem sound_meas_proved : forall M : MeasurableModel,
    RelSound pMeas /\ (forall fuel pf, ~ PowerChecks pMeas fuel tMeasUniv tMeasUniv pf).
Proof.
  intro M.
  assert (hTop : forall T (v : Tree), False -> exists tag dat, T = tExtTy tag dat /\ 10 <= tag) by (intros T v f; destruct f).
  assert (h8 : forall T v, (LCMahloTop (mm_base M) T v \/ (MeasTop M T v \/ False)) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | [[-> _] | f]]; [exact (lcMahloTop_ext (mm_base M) T v hl) | exists 9, TLeaf; exact (conj eq_refl (le_S _ _ (le_n 8))) | destruct f]. }
  assert (helem : forall fuel T v pf, PowerChecks pMeas fuel T v pf ->
      ExtElem (WithUpper (PlusTop (cm_base (mm_base M)) (fun T w => LCMahloTop (mm_base M) T w \/ (MeasTop M T w \/ False)))) True (flen (natToTree fuel)) T v).
  { intros fuel T v pf h. exact (check_eff_ext_m_sound (meas_H_sound_gen M hTop) (eq_sym (check_eff_eval H_MEAS_l1 H_MEAS_l2 h))). }
  split; [exact (mkRelSound (withUpper_ext_only (plusTop_ext h8)) helem) |].
  intros fuel pf h. exact (mm_no_self M (meas_inv hTop (extElem_extTy_inv (helem fuel _ _ _ h)))).
Qed.

Definition WoodinTop (M : WoodinModel) (T v : Tree) : Prop := T = tWoodinUniv /\ WoodinIn M v.

Lemma woodin_inv {M : WoodinModel} {Top : Tree -> Tree -> Prop}
  (hTop : forall T v, Top T v -> exists tag dat, T = tExtTy tag dat /\ 11 <= tag)
  {v} (h : WithUpper (PlusTop (cm_base (mm_base (wm_base M)))
              (fun T w => LCMahloTop (mm_base (wm_base M)) T w \/ (MeasTop (wm_base M) T w \/ (WoodinTop M T w \/ Top T w)))) tWoodinUniv v) :
  WoodinIn M v.
Proof.
  destruct (withUpper_high_inv (tg := 10) le_6_10 h) as [[[j [e _]] | [X [e _]]] | [[e _] | [[e _] | [[_ hw] | ht]]]].
  - exfalso. inv_extTy e.
  - exfalso. inv_extTy e.
  - exfalso. inv_extTy e.
  - exfalso. inv_extTy e.
  - exact hw.
  - destruct (hTop _ _ ht) as [tg [d [e h11]]]. destruct (extTy_inj e) as [et _]; subst tg.
    repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end; match goal with H : S _ <= 0 |- _ => inversion H end.
Qed.

Lemma woodin_H_sound_gen (M : WoodinModel) {Top : Tree -> Tree -> Prop}
  (hTop : forall T v, Top T v -> exists tag dat, T = tExtTy tag dat /\ 11 <= tag) :
  ExtSoundHandler (WithUpper (PlusTop (cm_base (mm_base (wm_base M)))
    (fun T w => LCMahloTop (mm_base (wm_base M)) T w \/ (MeasTop (wm_base M) T w \/ (WoodinTop M T w \/ Top T w))))) True H_WOODIN_m.
Proof.
  assert (h10 : forall T v, (WoodinTop M T v \/ Top T v) -> exists tag dat, T = tExtTy tag dat /\ 10 <= tag).
  { intros T v [[-> _] | ht]; [exists 10, TLeaf; exact (conj eq_refl (le_n 10)) |].
    destruct (hTop T v ht) as [tg [d [he h11]]]. exists tg, d. exact (conj he (nat_le_trans _ _ _ (le_S _ _ (le_n 10)) h11)). }
  assert (h8 : forall T v, (LCMahloTop (mm_base (wm_base M)) T v \/ (MeasTop (wm_base M) T v \/ (WoodinTop M T v \/ Top T v))) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | [[-> _] | hr]];
      [exact (lcMahloTop_ext _ T v hl) | exists 9, TLeaf; exact (conj eq_refl (le_S _ _ (le_n 8))) |].
    destruct (h10 T v hr) as [tg [d [he h10']]]. exists tg, d. exact (conj he (nat_le_trans _ _ _ le_8_10 h10')). }
  exact (handle_ext_sound (step_woodin_sound (mkLCUnivClosed _ _ _
    (withUpper_ext_only (plusTop_ext h8))
    (mkUnivClosed _ _
      (fun P hp => or_intror (or_intror (or_intror (or_intror (or_introl (conj eq_refl (wm_pred M P hp)))))))
      (fun a b => or_intror (or_intror (or_intror (or_intror (or_introl (conj eq_refl (wm_eq M a b)))))))
      (fun A F hA hB => or_intror (or_intror (or_intror (or_intror (or_introl (conj eq_refl (wm_sigma M A F (woodin_inv hTop hA) (fun a B hc hFB => woodin_inv hTop (hB a B (or_introl hc) hFB)))))))))
      (fun A F hA hB => or_intror (or_intror (or_intror (or_intror (or_introl (conj eq_refl (wm_pi M A F (woodin_inv hTop hA) (fun a B hc hFB => woodin_inv hTop (hB a B (or_introl hc) hFB)))))))))
      (fun A F hA hB => or_intror (or_intror (or_intror (or_intror (or_introl (conj eq_refl (wm_w M A F (woodin_inv hTop hA) (fun a B hc hFB => woodin_inv hTop (hB a B (or_introl hc) hFB))))))))))
    (fun X hX => or_intror (or_intror (or_intror (or_intror (or_introl (conj eq_refl (wm_lower M X hX)))))))
    (fun X hX => or_intror (or_intror (or_intror (or_intror (or_introl (conj eq_refl (wm_groth M X (woodin_inv hTop hX))))))))))
    (meas_H_sound_gen (wm_base M) h10)).
Qed.

Theorem sound_woodin_proved : forall M : WoodinModel,
    RelSound pWoodin /\ (forall fuel pf, ~ PowerChecks pWoodin fuel tWoodinUniv tWoodinUniv pf).
Proof.
  intro M.
  assert (hTop : forall T (v : Tree), False -> exists tag dat, T = tExtTy tag dat /\ 11 <= tag) by (intros T v f; destruct f).
  assert (h8 : forall T v, (LCMahloTop (mm_base (wm_base M)) T v \/ (MeasTop (wm_base M) T v \/ (WoodinTop M T v \/ False))) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | [[-> _] | [[-> _] | f]]];
      [exact (lcMahloTop_ext _ T v hl) | exists 9, TLeaf; exact (conj eq_refl (le_S _ _ (le_n 8)))
      | exists 10, TLeaf; exact (conj eq_refl le_8_10) | destruct f]. }
  assert (helem : forall fuel T v pf, PowerChecks pWoodin fuel T v pf ->
      ExtElem (WithUpper (PlusTop (cm_base (mm_base (wm_base M)))
        (fun T w => LCMahloTop (mm_base (wm_base M)) T w \/ (MeasTop (wm_base M) T w \/ (WoodinTop M T w \/ False))))) True (flen (natToTree fuel)) T v).
  { intros fuel T v pf h. exact (check_eff_ext_m_sound (woodin_H_sound_gen M hTop) (eq_sym (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h))). }
  split; [exact (mkRelSound (withUpper_ext_only (plusTop_ext h8)) helem) |].
  intros fuel pf h. exact (wm_no_self M (woodin_inv hTop (extElem_extTy_inv (helem fuel _ _ _ h)))).
Qed.

Definition VopenkaTop (M : VopenkaModel) (T v : Tree) : Prop := T = tVopenkaUniv /\ VopenkaIn M v.

Lemma vopenka_inv {M : VopenkaModel} {v}
  (h : WithUpper (PlusTop (cm_base (mm_base (wm_base (vm_base M))))
         (fun T w => LCMahloTop (mm_base (wm_base (vm_base M))) T w \/
           (MeasTop (wm_base (vm_base M)) T w \/ (WoodinTop (vm_base M) T w \/ VopenkaTop M T w)))) tVopenkaUniv v) :
  VopenkaIn M v.
Proof.
  destruct (withUpper_high_inv (tg := 11) le_6_11 h) as [[[j [e _]] | [X [e _]]] | [[e _] | [[e _] | [[e _] | [_ hv]]]]].
  - exfalso. inv_extTy e.
  - exfalso. inv_extTy e.
  - exfalso. inv_extTy e.
  - exfalso. inv_extTy e.
  - exfalso. inv_extTy e.
  - exact hv.
Qed.

Theorem sound_vopenka_proved : forall M : VopenkaModel,
    RelSound pVopenka /\ (forall fuel pf, ~ PowerChecks pVopenka fuel tVopenkaUniv tVopenkaUniv pf).
Proof.
  intro M.
  assert (h11 : forall T v, VopenkaTop M T v -> exists tag dat, T = tExtTy tag dat /\ 11 <= tag).
  { intros T v [-> _]. exists 11, TLeaf. exact (conj eq_refl (le_n 11)). }
  assert (h8 : forall T v, (LCMahloTop (mm_base (wm_base (vm_base M))) T v \/
      (MeasTop (wm_base (vm_base M)) T v \/ (WoodinTop (vm_base M) T v \/ VopenkaTop M T v))) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | [[-> _] | [[-> _] | [-> _]]]];
      [exact (lcMahloTop_ext _ T v hl) | exists 9, TLeaf; exact (conj eq_refl (le_S _ _ (le_n 8)))
      | exists 10, TLeaf; exact (conj eq_refl le_8_10)
      | exists 11, TLeaf; exact (conj eq_refl le_8_11)]. }
  assert (hS : ExtSoundHandler (WithUpper (PlusTop (cm_base (mm_base (wm_base (vm_base M))))
      (fun T w => LCMahloTop (mm_base (wm_base (vm_base M))) T w \/
        (MeasTop (wm_base (vm_base M)) T w \/ (WoodinTop (vm_base M) T w \/ VopenkaTop M T w))))) True H_VOPENKA_m).
  { exact (handle_ext_sound (step_vopenka_sound (mkLCUnivClosed _ _ _
      (withUpper_ext_only (plusTop_ext h8))
      (mkUnivClosed _ _
        (fun P hp => or_intror (or_intror (or_intror (or_intror (or_intror (conj eq_refl (vm_pred M P hp)))))))
        (fun a b => or_intror (or_intror (or_intror (or_intror (or_intror (conj eq_refl (vm_eq M a b)))))))
        (fun A F hA hB => or_intror (or_intror (or_intror (or_intror (or_intror (conj eq_refl (vm_sigma M A F (vopenka_inv hA) (fun a B hc hFB => vopenka_inv (hB a B (or_introl hc) hFB)))))))))
        (fun A F hA hB => or_intror (or_intror (or_intror (or_intror (or_intror (conj eq_refl (vm_pi M A F (vopenka_inv hA) (fun a B hc hFB => vopenka_inv (hB a B (or_introl hc) hFB)))))))))
        (fun A F hA hB => or_intror (or_intror (or_intror (or_intror (or_intror (conj eq_refl (vm_w M A F (vopenka_inv hA) (fun a B hc hFB => vopenka_inv (hB a B (or_introl hc) hFB))))))))))
      (fun X hX => or_intror (or_intror (or_intror (or_intror (or_intror (conj eq_refl (vm_lower M X hX)))))))
      (fun X hX => or_intror (or_intror (or_intror (or_intror (or_intror (conj eq_refl (vm_groth M X (vopenka_inv hX))))))))))
      (woodin_H_sound_gen (vm_base M) h11)). }
  assert (helem : forall fuel T v pf, PowerChecks pVopenka fuel T v pf ->
      ExtElem (WithUpper (PlusTop (cm_base (mm_base (wm_base (vm_base M))))
        (fun T w => LCMahloTop (mm_base (wm_base (vm_base M))) T w \/
          (MeasTop (wm_base (vm_base M)) T w \/ (WoodinTop (vm_base M) T w \/ VopenkaTop M T w))))) True (flen (natToTree fuel)) T v).
  { intros fuel T v pf h. exact (check_eff_ext_m_sound hS (eq_sym (check_eff_eval H_VOPENKA_l1 H_VOPENKA_l2 h))). }
  split; [exact (mkRelSound (withUpper_ext_only (plusTop_ext h8)) helem) |].
  intros fuel pf h. exact (vm_no_self M (vopenka_inv (extElem_extTy_inv (helem fuel _ _ _ h)))).
Qed.

(* ================================================================ *)
(* 11. Module Implementation of `EXT_SPEC` + Axiom Audit            *)
(* ================================================================ *)

Module ExtProofs <: EXT_SPEC.
  Definition ext_not_pred       := extTy_not_pred.
  Definition ext_ne_univ        := extTy_ne_univ.
  Definition sound_uncond       := sound_uncond_proved.
  Definition no_empty_uncond    := no_empty_uncond_proved.
  Definition no_unit_to_empty   := no_unit_to_empty_proved.
  Definition no_false_eq        := no_false_eq_proved.
  Definition no_eff_pure_uncond := no_eff_pure_uncond_proved.
  Definition no_self_super      := no_self_super_proved.
  Definition no_self_mahlo      := no_self_mahlo_proved.
  Definition no_self_pi3        := no_self_pi3_proved.
  Definition no_self_iprop      := no_self_iprop_proved.
  Definition no_super_in_type0  := no_super_in_type0_proved.
  Definition core_le_super      := core_le_super_proved.
  Definition monotone           := power_monotone.
  Definition strict_sep_core    := strict_sep_core_proved.
  Definition strict_sep         := power_strict_sep.
  Definition sound_classical    := sound_classical_proved.
  Definition sound_tg           := sound_tg_proved.
  Definition sound_lc_mahlo     := sound_lc_mahlo_proved.
  Definition sound_meas         := sound_meas_proved.
  Definition sound_woodin       := sound_woodin_proved.
  Definition sound_vopenka      := sound_vopenka_proved.
End ExtProofs.

Print Assumptions ExtProofs.ext_not_pred.
Print Assumptions ExtProofs.ext_ne_univ.
Print Assumptions ExtProofs.sound_uncond.
Print Assumptions ExtProofs.no_empty_uncond.
Print Assumptions ExtProofs.no_unit_to_empty.
Print Assumptions ExtProofs.no_false_eq.
Print Assumptions ExtProofs.no_eff_pure_uncond.
Print Assumptions ExtProofs.no_self_super.
Print Assumptions ExtProofs.no_self_mahlo.
Print Assumptions ExtProofs.no_self_pi3.
Print Assumptions ExtProofs.no_self_iprop.
Print Assumptions ExtProofs.no_super_in_type0.
Print Assumptions ExtProofs.core_le_super.
Print Assumptions ExtProofs.monotone.
Print Assumptions ExtProofs.strict_sep_core.
Print Assumptions ExtProofs.strict_sep.
Print Assumptions ExtProofs.sound_classical.
Print Assumptions ExtProofs.sound_tg.
Print Assumptions ExtProofs.sound_lc_mahlo.
Print Assumptions ExtProofs.sound_meas.
Print Assumptions ExtProofs.sound_woodin.
Print Assumptions ExtProofs.sound_vopenka.

