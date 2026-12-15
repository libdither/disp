(*
  Disp Blessed Core (`B`): what the checker's helper functions mean (Rocq 9)
  ==========================================================================
  100% constructive mirror of `lib_new/Lean/Model.lean` (zero axioms).
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Store.
Import KernelTree KernelLift.
Open Scope list_scope.

Local Notation N1 := (TFork TLeaf TLeaf).
Local Notation N2 := (TFork TLeaf (TFork TLeaf TLeaf)).
Local Notation N3 := (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))).
Local Notation N4 := (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf)))).
Local Notation N5 := (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))))).
Local Notation N6 :=
  (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf)))))).
Local Notation N7 :=
  (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf
    (TFork TLeaf TLeaf))))))).
Local Notation N8 :=
  (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf
    (TFork TLeaf (TFork TLeaf TLeaf)))))))).
Local Notation N9 :=
  (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf
    (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))))))))).
Local Notation N10 :=
  (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf
    (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf)))))))))).
Local Notation N11 := (TFork TLeaf N10).
Local Notation N12 := (TFork TLeaf N11).
Local Notation N13 := (TFork TLeaf N12).
Local Notation N14 := (TFork TLeaf N13).
Local Notation N15 := (TFork TLeaf N14).

(* ================================================================ *)
(* Booleans, selection, `Nat`, `nat_lt`, `tree_eq`, `Tree_eq_dec`  *)
(* ================================================================ *)

Lemma Tree_eq_dec : forall a b : Tree, {a = b} + {a <> b}.
Proof. decide equality. Qed.

Lemma selT_cases {c a b r : Tree} (h : selT c a b = r) :
  (c = TLeaf /\ a = r) \/ (c <> TLeaf /\ b = r).
Proof.
  destruct c; [left | right | right]; (split; [first [reflexivity | discriminate] | exact h]).
Qed.

Lemma selT_pos {c a b : Tree} (h : c = TLeaf) : selT c a b = a.
Proof. subst c. reflexivity. Qed.

Lemma selT_neg {c a b : Tree} (h : c <> TLeaf) : selT c a b = b.
Proof. destruct c; [exfalso; apply h; reflexivity | reflexivity | reflexivity]. Qed.

Lemma selT_ind {P : Tree -> Prop} {c a b : Tree}
  (h1 : c = TLeaf -> P a) (h2 : c <> TLeaf -> P b) : P (selT c a b).
Proof. destruct c; [apply h1; reflexivity | apply h2; discriminate | apply h2; discriminate]. Qed.

Ltac sel_goal hc :=
  match goal with
  | |- context [selT ?c ?a ?b] => pattern (selT c a b); apply selT_ind; intro hc; cbv beta
  end.

Ltac sel_hyp h hc hr := destruct (selT_cases h) as [[hc hr] | [hc hr]]; clear h.

Lemma and_inv {c x : Tree} (h : selT c x (TStem TLeaf) = TLeaf) : c = TLeaf /\ x = TLeaf.
Proof. destruct c; [split; [reflexivity | exact h] | discriminate h | discriminate h]. Qed.

Lemma or_inv {c x : Tree} (h : selT c TLeaf x = TLeaf) : c = TLeaf \/ x = TLeaf.
Proof. destruct c; [left; reflexivity | right; exact h | right; exact h]. Qed.

Lemma not_inv {c : Tree} (h : selT c (TStem TLeaf) TLeaf = TLeaf) : c <> TLeaf.
Proof. destruct c; [discriminate h | discriminate | discriminate]. Qed.

Lemma not_false_inv {c : Tree} (h : selT c (TStem TLeaf) TLeaf <> TLeaf) : c = TLeaf.
Proof. destruct c; [reflexivity | exfalso; exact (h eq_refl) | exfalso; exact (h eq_refl)]. Qed.

Lemma is_leaf_inv {v : Tree} (h : is_leaf_m v = TLeaf) : v = TLeaf.
Proof. destruct v; [reflexivity | discriminate h | discriminate h]. Qed.

Lemma is_stem_inv {v : Tree} (h : is_stem_m v = TLeaf) : exists c, v = TStem c.
Proof. destruct v as [| c | l r]; [discriminate h | exists c; reflexivity | discriminate h]. Qed.

Lemma is_fork_inv {v : Tree} (h : is_fork_m v = TLeaf) : exists a b, v = TFork a b.
Proof. destruct v as [| c | a b]; [discriminate h | discriminate h | exists a, b; reflexivity]. Qed.

Lemma Nat_inv : forall v, Nat_m v = TLeaf -> exists n : nat, v = natToTree n.
Proof.
  induction v as [| c _ | l _ r IHr]; simpl; intro H.
  - exists 0. reflexivity.
  - discriminate H.
  - destruct (and_inv H) as [Hl Hr]. apply is_leaf_inv in Hl. subst l.
    destruct (IHr Hr) as [n ->]. exists (S n). reflexivity.
Qed.

Lemma nat_lt_sound : forall a b, nat_lt_m (natToTree a) (natToTree b) = TLeaf -> a < b.
Proof.
  induction a as [| a IH]; destruct b as [| b]; simpl; intro H; try discriminate H.
  - exact (le_n_S 0 b (nat_le_0_l b)).
  - exact (le_n_S _ _ (IH b H)).
Qed.

Lemma nat_not_lt_le : forall a b, nat_lt_m (natToTree a) (natToTree b) <> TLeaf -> b <= a.
Proof.
  induction a as [| a IH]; destruct b as [| b]; simpl; intro H.
  - exact (le_n 0).
  - exfalso. exact (H eq_refl).
  - exact (nat_le_0_l (S a)).
  - exact (le_n_S _ _ (IH b H)).
Qed.

Lemma tree_eq_refl : forall a, tree_eq_m a a = TLeaf.
Proof.
  induction a as [| c IH | l IHl r IHr]; simpl; [reflexivity | exact IH |].
  rewrite IHl, IHr. reflexivity.
Qed.

Lemma tree_eq_inv : forall a b, tree_eq_m a b = TLeaf -> a = b.
Proof.
  induction a as [| c IH | l IHl r IHr]; destruct b as [| c' | l' r']; simpl; intro H;
    try reflexivity; try discriminate H.
  - f_equal. exact (IH c' H).
  - destruct (and_inv H) as [Hl Hr]. f_equal; [exact (IHl l' Hl) | exact (IHr r' Hr)].
Qed.

Lemma tree_eq_bool : forall a b, tree_eq_m a b = TLeaf \/ tree_eq_m a b = TStem TLeaf.
Proof.
  induction a as [| c IH | l IHl r IHr]; destruct b as [| c' | l' r']; simpl;
    try (left; reflexivity); try (right; reflexivity).
  - exact (IH c').
  - destruct (IHl l') as [H | H]; rewrite H; [exact (IHr r') | right; reflexivity].
Qed.

Lemma tree_eq_ne {a b : Tree} (h : a <> b) : tree_eq_m a b = TStem TLeaf.
Proof.
  destruct (tree_eq_bool a b) as [H | H]; [exfalso; exact (h (tree_eq_inv a b H)) | exact H].
Qed.

(* ================================================================ *)
(* Groundings and denotation of symbolic values                     *)
(* ================================================================ *)

Fixpoint symAt (rho : list Tree) (u : Tree) : option Tree :=
  match rho with
  | nil => None
  | a :: r =>
    match u with
    | TLeaf => Some a
    | TFork TLeaf u' => symAt r u'
    | _ => None
    end
  end.

Fixpoint lenT (rho : list Tree) : Tree :=
  match rho with
  | nil => TLeaf
  | _ :: r => TFork TLeaf (lenT r)
  end.

Lemma symAt_not_stem : forall rho c t, symAt rho (TStem c) <> Some t.
Proof. intros [| a r] c t H; discriminate H. Qed.

Lemma symAt_append : forall rho u e t, symAt rho u = Some t -> symAt (rho ++ e) u = Some t.
Proof.
  induction rho as [| a r IH]; intros u e t H; [discriminate H |].
  destruct u as [| c | l u']; simpl in *; try exact H; try discriminate H.
  destruct l; try discriminate H. exact (IH u' e t H).
Qed.

Lemma symAt_len : forall rho a e, symAt (rho ++ a :: e) (lenT rho) = Some a.
Proof. induction rho as [| h r IH]; intros a e; simpl; [reflexivity | exact (IH a e)]. Qed.

Lemma symAt_len1 : forall rho a b e, symAt (rho ++ a :: b :: e) (TFork TLeaf (lenT rho)) = Some b.
Proof. induction rho as [| h r IH]; intros a b e; simpl; [reflexivity | exact (IH a b e)]. Qed.

Lemma lenT_snoc : forall rho a, lenT (rho ++ a :: nil) = TFork TLeaf (lenT rho).
Proof. induction rho as [| h r IH]; intro a; simpl; [reflexivity | rewrite IH; reflexivity]. Qed.

Lemma lenT_snoc2 : forall rho a b, lenT (rho ++ a :: b :: nil) = TFork TLeaf (TFork TLeaf (lenT rho)).
Proof. induction rho as [| h r IH]; intros a b; simpl; [reflexivity | rewrite IH; reflexivity]. Qed.

Lemma app_nil_r_l : forall (l : list Tree), l ++ nil = l.
Proof. induction l as [| h r IH]; simpl; [reflexivity | rewrite IH; reflexivity]. Qed.

Lemma app_assoc_l : forall (l1 l2 l3 : list Tree), (l1 ++ l2) ++ l3 = l1 ++ (l2 ++ l3).
Proof. induction l1 as [| h r IH]; intros l2 l3; simpl; [reflexivity | rewrite IH; reflexivity]. Qed.

Definition Ext (rho rho' : list Tree) : Prop := exists e, rho' = rho ++ e.

Lemma ext_refl (rho : list Tree) : Ext rho rho.
Proof. exists nil. symmetry. exact (app_nil_r_l rho). Qed.

Lemma ext_app (rho e : list Tree) : Ext rho (rho ++ e).
Proof. exists e. reflexivity. Qed.

Lemma ext_trans {rho1 rho2 rho3 : list Tree} (h1 : Ext rho1 rho2) (h2 : Ext rho2 rho3) : Ext rho1 rho3.
Proof.
  destruct h1 as [e1 ->]. destruct h2 as [e2 ->].
  exists (e1 ++ e2). exact (app_assoc_l rho1 e1 e2).
Qed.

Lemma symAt_ext {rho rho' : list Tree} (he : Ext rho rho') {u t : Tree}
  (h : symAt rho u = Some t) : symAt rho' u = Some t.
Proof. destruct he as [e ->]. exact (symAt_append rho u e t h). Qed.

Inductive Den (rho : list Tree) : Tree -> Tree -> Prop :=
  | DConc (t : Tree) : Den rho (TStem t) t
  | DStem {c t : Tree} : Den rho c t -> Den rho (TFork TLeaf c) (TStem t)
  | DFork {l r a b : Tree} : Den rho l a -> Den rho r b -> Den rho (TFork N1 (TFork l r)) (TFork a b)
  | DSym {u t : Tree} : symAt rho u = Some t -> Den rho (TFork N2 u) t
  | DCall {f x tf tx t : Tree} : Den rho f tf -> Den rho x tx -> EvalsTo tf tx t ->
      Den rho (TFork N3 (TFork f x)) t.

Lemma den_ext {rho rho' : list Tree} (he : Ext rho rho') {v t : Tree} (h : Den rho v t) : Den rho' v t.
Proof.
  induction h as [t | c t _ IH | l r a b _ IHl _ IHr | u t hu | f x tf tx t _ IHf _ IHx hev].
  - exact (DConc rho' t).
  - exact (DStem rho' IH).
  - exact (DFork rho' IHl IHr).
  - exact (DSym rho' (symAt_ext he hu)).
  - exact (DCall rho' IHf IHx hev).
Qed.

Lemma den_det {rho : list Tree} {v t1 : Tree} (h1 : Den rho v t1) :
  forall {t2 : Tree}, Den rho v t2 -> t1 = t2.
Proof.
  induction h1 as [t | c t _ IH | l r a b _ IHl _ IHr | u t hu | f x tf tx t _ IHf _ IHx hev];
    intros t2 h2; inversion h2; subst; try reflexivity.
  - f_equal. apply IH; assumption.
  - f_equal; [apply IHl | apply IHr]; assumption.
  - rewrite hu in *. congruence.
  - assert (Ef : tf = tf0) by (apply IHf; assumption).
    assert (Ex : tx = tx0) by (apply IHx; assumption).
    subst. eapply evalsTo_det; [exact hev | assumption].
Qed.

Lemma den_conc_inv {rho : list Tree} {c t : Tree} (h : Den rho (TStem c) t) : t = c.
Proof. inversion h. reflexivity. Qed.

Lemma den_stemv_inv {rho : list Tree} {c t : Tree} (h : Den rho (TFork TLeaf c) t) :
  exists t', t = TStem t' /\ Den rho c t'.
Proof. inversion h; subst. exists t0. split; [reflexivity | assumption]. Qed.

Lemma den_forkv_inv {rho : list Tree} {p t : Tree} (h : Den rho (TFork N1 p) t) :
  exists l r a b, p = TFork l r /\ t = TFork a b /\ Den rho l a /\ Den rho r b.
Proof. inversion h; subst. exists l, r, a, b. repeat split; assumption. Qed.

Lemma den_sym_inv {rho : list Tree} {u t : Tree} (h : Den rho (TFork N2 u) t) : symAt rho u = Some t.
Proof. inversion h; subst. assumption. Qed.

Lemma den_call_inv {rho : list Tree} {p t : Tree} (h : Den rho (TFork N3 p) t) :
  exists f x tf tx, p = TFork f x /\ Den rho f tf /\ Den rho x tx /\ EvalsTo tf tx t.
Proof. inversion h; subst. exists f, x, tf, tx. repeat split; assumption. Qed.

Lemma den_symAt_none {rho : list Tree} {f tf : Tree} (hf : Den rho f tf) :
  forall rho', symAt rho' f = None.
Proof.
  induction hf as [t | c t _ IH | l r a b _ _ _ _ | u t _ | f x tf tx t _ _ _ _ _];
    intros [| h r']; simpl; try reflexivity.
  exact (IH r').
Qed.

(* ================================================================ *)
(* Shape tests on symbolic values                                   *)
(* ================================================================ *)

Lemma v_is_stem_v_inv {v : Tree} (h : v_is_stem_v_m v = TLeaf) : exists c, v = TFork TLeaf c.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_fork_inv h1) as [a [b ->]].
  simpl in h2. apply tree_eq_inv in h2. subst a. exists b. reflexivity.
Qed.

Lemma v_is_fork_v_inv {v : Tree} (h : v_is_fork_v_m v = TLeaf) : exists p, v = TFork N1 p.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_fork_inv h1) as [a [b ->]].
  simpl in h2. apply tree_eq_inv in h2. subst a. exists b. reflexivity.
Qed.

Lemma v_is_sym_inv {v : Tree} (h : v_is_sym_m v = TLeaf) : exists u, v = TFork N2 u.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_fork_inv h1) as [a [b ->]].
  simpl in h2. apply tree_eq_inv in h2. subst a. exists b. reflexivity.
Qed.

Lemma v_is_call_inv {v : Tree} (h : v_is_call_m v = TLeaf) : exists p, v = TFork N3 p.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_fork_inv h1) as [a [b ->]].
  simpl in h2. apply tree_eq_inv in h2. subst a. exists b. reflexivity.
Qed.

Lemma v_is_leaf_sound {rho : list Tree} {v t : Tree}
  (h : v_is_leaf_m v = TLeaf) (hd : Den rho v t) : t = TLeaf.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_stem_inv h1) as [c ->].
  simpl in h2. apply is_leaf_inv in h2. subst c. exact (den_conc_inv hd).
Qed.

Lemma v_is_stem_sound {rho : list Tree} {v t : Tree}
  (h : v_is_stem_m v = TLeaf) (hd : Den rho v t) :
  exists c, t = TStem c /\ Den rho (v_child_m v) c.
Proof.
  destruct (or_inv h) as [h1 | h2].
  - destruct (v_is_stem_v_inv h1) as [c ->].
    destruct (den_stemv_inv hd) as [t' [-> hc]]. exists t'. split; [reflexivity | exact hc].
  - destruct (and_inv h2) as [h3 h4]. destruct (is_stem_inv h3) as [c ->].
    simpl in h4. destruct (is_stem_inv h4) as [c' ->].
    pose proof (den_conc_inv hd) as ->. exists c'. split; [reflexivity | exact (DConc rho c')].
Qed.

Lemma v_is_fork_sound {rho : list Tree} {v t : Tree}
  (h : v_is_fork_m v = TLeaf) (hd : Den rho v t) :
  exists a b, t = TFork a b /\ Den rho (v_left_m v) a /\ Den rho (v_right_m v) b.
Proof.
  destruct (or_inv h) as [h1 | h2].
  - destruct (v_is_fork_v_inv h1) as [p ->].
    destruct (den_forkv_inv hd) as [l [r [a [b [-> [-> [hl hr]]]]]]].
    exists a, b. repeat split; assumption.
  - destruct (and_inv h2) as [h3 h4]. destruct (is_stem_inv h3) as [c ->].
    simpl in h4. destruct (is_fork_inv h4) as [a [b ->]].
    pose proof (den_conc_inv hd) as ->. exists a, b. repeat split; constructor.
Qed.

Lemma v_k_shaped_sound {rho : list Tree} {v t : Tree}
  (h : v_k_shaped_m v = TLeaf) (hd : Den rho v t) :
  exists w, t = TFork TLeaf w /\ Den rho (v_right_m v) w.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (v_is_fork_sound h1 hd) as [a [b [-> [hl hr]]]].
  pose proof (v_is_leaf_sound h2 hl) as ->. exists b. split; [reflexivity | exact hr].
Qed.

Lemma v_not_k_sound {rho : list Tree} {v t : Tree}
  (h : v_not_k_m v = TLeaf) (hd : Den rho v t) :
  forall w, t <> TFork TLeaf w.
Proof.
  intros w E.
  destruct (or_inv h) as [h1 | h1].
  - rewrite (v_is_leaf_sound h1 hd) in E. discriminate E.
  - destruct (or_inv h1) as [h2 | h2].
    + destruct (v_is_stem_sound h2 hd) as [c [-> _]]. discriminate E.
    + destruct (and_inv h2) as [h3 h4]. destruct (v_is_fork_sound h3 hd) as [a [b [-> [ha _]]]].
      injection E as Ea _. subst a.
      destruct (or_inv h4) as [h5 | h5].
      * destruct (v_is_stem_sound h5 ha) as [c [Hc _]]. discriminate Hc.
      * destruct (v_is_fork_sound h5 ha) as [x [y [Hxy _]]]. discriminate Hxy.
Qed.

Lemma den_v_stem {rho : list Tree} {c t : Tree} (h : Den rho c t) : Den rho (v_stem_m c) (TStem t).
Proof.
  destruct c as [| c0 | l r].
  - inversion h.
  - pose proof (den_conc_inv h) as ->. exact (DConc rho _).
  - exact (DStem rho h).
Qed.

Lemma den_v_fork {rho : list Tree} {l r a b : Tree} (hl : Den rho l a) (hr : Den rho r b) :
  Den rho (v_fork_m l r) (TFork a b).
Proof.
  destruct l as [| l0 | ll lr]; [inversion hl | | exact (DFork rho hl hr)].
  destruct r as [| r0 | rl rr]; [inversion hr | | exact (DFork rho hl hr)].
  pose proof (den_conc_inv hl) as ->. pose proof (den_conc_inv hr) as ->. exact (DConc rho _).
Qed.

(* ================================================================ *)
(* Symbolic machine states & forward/backward simulation            *)
(* ================================================================ *)

Inductive DenStack (rho : list Tree) : Tree -> list Frame -> Prop :=
  | DSNil : DenStack rho TLeaf nil
  | DSTo {a ta st : Tree} {fs : list Frame} : Den rho a ta -> DenStack rho st fs ->
      DenStack rho (TFork (TFork TLeaf a) st) (FTo ta :: fs)
  | DSRes {fn tfn st : Tree} {fs : list Frame} : Den rho fn tfn -> DenStack rho st fs ->
      DenStack rho (TFork (TFork N1 fn) st) (FRes tfn :: fs)
  | DSS {b x tb tx st : Tree} {fs : list Frame} : Den rho b tb -> Den rho x tx -> DenStack rho st fs ->
      DenStack rho (TFork (TFork N2 (TFork b x)) st) (FS tb tx :: fs).

Inductive DenMach (rho : list Tree) : Tree -> Machine -> Prop :=
  | DMDone {v t : Tree} : Den rho v t -> DenMach rho (TFork TLeaf v) (MDone t)
  | DMRun {f x st tf tx : Tree} {fs : list Frame} : Den rho f tf -> Den rho x tx -> DenStack rho st fs ->
      DenMach rho (TFork N1 (TFork f (TFork x st))) (MRun tf tx fs)
  | DMStuck {f x st tf tx : Tree} {fs : list Frame} : Den rho f tf -> Den rho x tx -> DenStack rho st fs ->
      DenMach rho (TFork N2 (TFork f (TFork x st))) (MRun tf tx fs).

Definition Sim (rho : list Tree) (mach : Tree) (M : Machine) : Prop :=
  exists M', DenMach rho mach M' /\ forall r, Reaches M' r -> Reaches M r.

Definition InvSim (rho : list Tree) (mach : Tree) : Prop :=
  mach = t_m_halt \/ exists M', DenMach rho mach M' /\ Reaches M' tTrue.

Lemma denStack_ext {rho rho' : list Tree} (he : Ext rho rho') {st : Tree} {fs : list Frame}
  (h : DenStack rho st fs) : DenStack rho' st fs.
Proof.
  induction h; [constructor | exact (DSTo _ (den_ext he H) IHh) | exact (DSRes _ (den_ext he H) IHh) |
    exact (DSS _ (den_ext he H) (den_ext he H0) IHh)].
Qed.

Lemma denMach_ext {rho rho' : list Tree} (he : Ext rho rho') {m : Tree} {M : Machine}
  (h : DenMach rho m M) : DenMach rho' m M.
Proof.
  destruct h;
    [exact (DMDone _ (den_ext he H)) |
     exact (DMRun _ (den_ext he H) (den_ext he H0) (denStack_ext he H1)) |
     exact (DMStuck _ (den_ext he H) (den_ext he H0) (denStack_ext he H1))].
Qed.

Lemma sim_ext {rho rho' : list Tree} (he : Ext rho rho') {m : Tree} {M : Machine}
  (h : Sim rho m M) : Sim rho' m M.
Proof. destruct h as [M' [hd hr]]. exists M'. split; [exact (denMach_ext he hd) | exact hr]. Qed.

Lemma invSim_ext {rho rho' : list Tree} (he : Ext rho rho') {m : Tree}
  (h : InvSim rho m) : InvSim rho' m.
Proof. destruct h as [-> | [M' [hd hr]]]; [left; reflexivity | right; exists M'; split; [exact (denMach_ext he hd) | exact hr]]. Qed.

Lemma sim_den {rho : list Tree} {m : Tree} {M : Machine} (h : DenMach rho m M) : Sim rho m M.
Proof. exists M. split; [exact h | intros r hr; exact hr]. Qed.

Lemma sim_trans {rho : list Tree} {m : Tree} {M M2 : Machine} (h : Sim rho m M)
  (h2 : forall r, Reaches M r -> Reaches M2 r) : Sim rho m M2.
Proof. destruct h as [M' [hd hr]]. exists M'. split; [exact hd | intros r x; exact (h2 r (hr r x))]. Qed.

Lemma reaches_run_leaf {x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (mDeliver (TStem x) fs) r) : Reaches (MRun TLeaf x fs) r.
Proof. rewrite <- reaches_of_settle, mSettle_leaf, reaches_of_settle. exact h. Qed.

Lemma reaches_run_leaf_inv {x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun TLeaf x fs) r) : Reaches (mDeliver (TStem x) fs) r.
Proof. rewrite <- reaches_of_settle, mSettle_leaf, reaches_of_settle in h. exact h. Qed.

Lemma reaches_run_stem {c x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (mDeliver (TFork c x) fs) r) : Reaches (MRun (TStem c) x fs) r.
Proof. rewrite <- reaches_of_settle, mSettle_stem, reaches_of_settle. exact h. Qed.

Lemma reaches_run_stem_inv {c x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun (TStem c) x fs) r) : Reaches (mDeliver (TFork c x) fs) r.
Proof. rewrite <- reaches_of_settle, mSettle_stem, reaches_of_settle in h. exact h. Qed.

Lemma reaches_run_fork {a b x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (mRule (TFork a b) x fs) r) : Reaches (MRun (TFork a b) x fs) r.
Proof. exact (reaches_of_step (MRun (TFork a b) x fs) r h). Qed.

Lemma reaches_run_fork_inv {a b x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun (TFork a b) x fs) r) : Reaches (mRule (TFork a b) x fs) r.
Proof. exact (proj1 (reaches_iff_step (MRun (TFork a b) x fs) r) h). Qed.

Lemma reaches_done_inv {v r : Tree} (h : Reaches (MDone v) r) : v = r.
Proof.
  destruct h as [n Hn]. induction n as [| n IH]; simpl in Hn; [injection Hn; auto | exact (IH Hn)].
Qed.

Lemma mRule_SK (v b x : Tree) (fs : list Frame) :
  mRule (TFork (TStem (TFork TLeaf v)) b) x fs = mDeliver v (FS b x :: fs).
Proof. destruct v as [| | [| |]]; destruct b as [| | [| |]]; reflexivity. Qed.

Lemma reaches_S {c b x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun c x (FS b x :: fs)) r) : Reaches (MRun (TFork (TStem c) b) x fs) r.
Proof.
  apply reaches_run_fork.
  destruct c as [| | [| |]]; try exact h.
  rewrite mRule_SK. exact (reaches_run_fork_inv h).
Qed.

Lemma reaches_S_inv {c b x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun (TFork (TStem c) b) x fs) r) : Reaches (MRun c x (FS b x :: fs)) r.
Proof.
  pose proof (reaches_run_fork_inv h) as h1.
  destruct c as [| | [| |]]; try exact h1.
  rewrite mRule_SK in h1. apply reaches_run_fork. exact h1.
Qed.

Lemma deliver_S_K {t u x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun t u fs) r) : Reaches (mDeliver t (FS (TFork TLeaf u) x :: fs)) r.
Proof. destruct t as [| | [| |]]; try exact h. exact (reaches_run_fork_inv h). Qed.

Lemma deliver_S_K_inv {t u x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (mDeliver t (FS (TFork TLeaf u) x :: fs)) r) : Reaches (MRun t u fs) r.
Proof. destruct t as [| | [| |]]; try exact h. apply reaches_run_fork. exact h. Qed.

Lemma deliver_S_lazy {t b x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun b x (FRes t :: fs)) r) : Reaches (mDeliver t (FS b x :: fs)) r.
Proof.
  destruct (proj1 (reaches_append_iff (mStart b x) (FRes t :: fs) r) h) as [v2 [_ hd']].
  destruct t as [| | [| |]]; destruct b as [| | [| |]];
    try exact h; try exact (reaches_run_fork_inv hd'); exact (reaches_run_fork_inv h).
Qed.

Lemma deliver_S_notK_inv {t b x : Tree} {fs : list Frame} {r : Tree}
  (hnk : forall w, t <> TFork TLeaf w)
  (h : Reaches (mDeliver t (FS b x :: fs)) r) : Reaches (MRun b x (FRes t :: fs)) r.
Proof.
  destruct t as [| | [| |]];
    try (destruct b as [| | [| |]]; try exact h; apply reaches_run_fork; exact h).
  exfalso. exact (hnk _ eq_refl).
Qed.

Lemma sim_deliver {rho : list Tree} {st : Tree} {fs : list Frame} (hst : DenStack rho st fs) :
  forall {v t : Tree}, Den rho v t -> Sim rho (m_deliver_m st v) (mDeliver t fs).
Proof.
  unfold m_deliver_m.
  induction hst as [| a ta st fs ha hst _ | fn tfn st fs hfn hst _ | b x tb tx st fs hb hx hst IH];
    intros v t hv.
  - exact (sim_den (DMDone _ hv)).
  - exact (sim_den (DMRun _ hv ha hst)).
  - exact (sim_den (DMRun _ hfn hv hst)).
  - change (Sim rho
      (selT (v_k_shaped_m v) (m_deliver_go_m st (TStem TLeaf) (v_right_m v))
        (selT (v_k_shaped_m b)
          (TFork N1 (TFork v (TFork (v_right_m b) st)))
          (selT (selT (TStem TLeaf) (selT (v_not_k_m v) (TStem TLeaf) TLeaf) (TStem TLeaf))
            t_m_halt
            (TFork N1 (TFork b (TFork x (TFork (TFork N1 v) st)))))))
      (mDeliver t (FS tb tx :: fs))).
    sel_goal hk.
    + destruct (v_k_shaped_sound hk hv) as [w [-> hw]]. exact (IH _ _ hw).
    + sel_goal hkb.
      * destruct (v_k_shaped_sound hkb hb) as [u [-> hu]].
        exists (MRun t u fs). split; [exact (DMRun _ hv hu hst) | intros r h; exact (deliver_S_K h)].
      * exists (MRun tb tx (FRes t :: fs)). split; [exact (DMRun _ hb hx (DSRes _ hv hst)) |
          intros r h; exact (deliver_S_lazy h)].
Qed.

Lemma sim_s_mach {rho : list Tree} {c b x st tc tb tx : Tree} {fs : list Frame}
  (hc : Den rho c tc) (hb : Den rho b tb) (hx : Den rho x tx) (hst : DenStack rho st fs) :
  Sim rho (m_s_mach_m c b x st) (MRun (TFork (TStem tc) tb) tx fs).
Proof.
  unfold m_s_mach_m, m_s_mach_go_m. sel_goal hk.
  - destruct (v_k_shaped_sound hk hc) as [w [-> hw]].
    refine (sim_trans (sim_deliver (DSS _ hb hx hst) hw) _).
    intros r h. apply reaches_run_fork. rewrite mRule_SK. exact h.
  - exists (MRun tc tx (FS tb tx :: fs)). split; [exact (DMRun _ hc hx (DSS _ hb hx hst)) |
      intros r h; exact (reaches_S h)].
Qed.

Lemma inv_deliver {rho : list Tree} {st : Tree} {fs : list Frame} (hst : DenStack rho st fs) :
  forall {v t : Tree}, Den rho v t -> Reaches (mDeliver t fs) tTrue -> InvSim rho (m_deliver_inv_m st v).
Proof.
  unfold m_deliver_inv_m.
  induction hst as [| a ta st fs ha hst _ | fn tfn st fs hfn hst _ | b x tb tx st fs hb hx hst IH];
    intros v t hv hr.
  - right. exists (MDone t). split; [exact (DMDone _ hv) | exact hr].
  - right. exists (MRun t ta fs). split; [exact (DMRun _ hv ha hst) | exact hr].
  - right. exists (MRun tfn t fs). split; [exact (DMRun _ hfn hv hst) | exact hr].
  - change (InvSim rho
      (selT (v_k_shaped_m v) (m_deliver_go_m st TLeaf (v_right_m v))
        (selT (v_k_shaped_m b)
          (TFork N1 (TFork v (TFork (v_right_m b) st)))
          (selT (selT TLeaf (selT (v_not_k_m v) (TStem TLeaf) TLeaf) (TStem TLeaf))
            t_m_halt
            (TFork N1 (TFork b (TFork x (TFork (TFork N1 v) st)))))))).
    sel_goal hk.
    + destruct (v_k_shaped_sound hk hv) as [w [-> hw]]. exact (IH _ _ hw hr).
    + sel_goal hkb.
      * destruct (v_k_shaped_sound hkb hb) as [u [-> hu]].
        right. exists (MRun t u fs). split; [exact (DMRun _ hv hu hst) | exact (deliver_S_K_inv hr)].
      * simpl. sel_goal hnk; [left; reflexivity |].
        right. exists (MRun tb tx (FRes t :: fs)). split; [exact (DMRun _ hb hx (DSRes _ hv hst)) |
          exact (deliver_S_notK_inv (v_not_k_sound (not_false_inv hnk) hv) hr)].
Qed.

Lemma inv_s_mach {rho : list Tree} {c b x st tc tb tx : Tree} {fs : list Frame}
  (hc : Den rho c tc) (hb : Den rho b tb) (hx : Den rho x tx) (hst : DenStack rho st fs)
  (hr : Reaches (MRun (TFork (TStem tc) tb) tx fs) tTrue) : InvSim rho (m_s_mach_go_m TLeaf c b x st).
Proof.
  unfold m_s_mach_go_m. sel_goal hk.
  - destruct (v_k_shaped_sound hk hc) as [w [-> hw]].
    pose proof (reaches_run_fork_inv hr) as h1. rewrite mRule_SK in h1.
    exact (inv_deliver (DSS _ hb hx hst) hw h1).
  - right. exists (MRun tc tx (FS tb tx :: fs)). split;
      [exact (DMRun _ hc hx (DSS _ hb hx hst)) | exact (reaches_S_inv hr)].
Qed.

(* ================================================================ *)
(* `decode_branch_fn` evaluation lemma (handles `cond` natively)    *)
(* ================================================================ *)

Lemma decode_branch_fn_sound {rho : list Tree} {sf tsf tv_br fv_br : Tree}
  (h : decode_branch_fn_m sf = TStem (TFork tv_br fv_br)) (hsf : Den rho sf tsf) :
  exists tth tel,
    Den rho tv_br tth /\ Den rho fv_br tel /\
    EvalsTo tsf TLeaf tth /\ (forall r, r <> TLeaf -> EvalsTo tsf r tel).
Proof.
  unfold decode_branch_fn_m in h.
  sel_hyp h hff h1; [| discriminate h1].
  destruct (and_inv hff) as [hf hfl].
  sel_hyp h1 hkall h2; [| discriminate h2].
  injection h2 as <- <-.
  destruct (and_inv hkall) as [hk1 hk23].
  destruct (and_inv hk23) as [hk2 hk3e].
  destruct (and_inv hk3e) as [hk3 heq].
  destruct (v_is_fork_sound hf hsf) as [fl [fr [-> [hdl hdr]]]].
  destruct (v_is_fork_sound hfl hdl) as [fll [flr [-> [hdll hdlr]]]].
  destruct (v_k_shaped_sound hk1 hdlr) as [el1 [-> hel1]].
  destruct (v_k_shaped_sound hk2 hdr) as [frr [-> hfrr]].
  destruct (v_k_shaped_sound hk3 hfrr) as [el2 [-> hel2]].
  apply tree_eq_inv in heq.
  assert (hel1' : Den rho (v_right_m (v_right_m (v_right_m sf))) el1) by (rewrite <- heq; exact hel1).
  pose proof (den_det hel1' hel2) as <-.
  exists fll, el1. repeat split; try assumption.
  - exact (evals_triage_leaf _ _ _).
  - intros r hr. destruct r as [| c | a b].
    + exfalso. exact (hr eq_refl).
    + exact (evals_triage_stem (evals_K el1 c)).
    + exact (evals_triage_fork (evals_K _ a) (evals_K el1 b)).
Qed.

Lemma v_teq_lhs_sound {rho : list Tree} {v tv lhs : Tree}
  (h : v_teq_lhs_m v = TStem lhs) (hv : Den rho v tv) :
  exists tb, Den rho lhs tb /\ tv = tree_eq_c1 tb.
Proof.
  unfold v_teq_lhs_m in h.
  sel_hyp h hc h1; [| discriminate h1].
  sel_hyp h1 heqc h2; [| discriminate h2].
  destruct (v_is_call_inv hc) as [p ->].
  destruct (den_call_inv hv) as [fa [fb [ta [tb [-> [hfa [hfb heva]]]]]]].
  simpl in heqc, h2. injection h2 as <-.
  apply tree_eq_inv in heqc. rewrite heqc in hfa.
  pose proof (den_conc_inv hfa) as ->.
  exists tb. split; [exact hfb | exact (evalsTo_det _ _ _ _ heva (tree_eq_l1 tb))].
Qed.

Lemma K_eval_true (v : Tree) : EvalsTo (TFork TLeaf TLeaf) v tTrue.
Proof. exact (evals_K TLeaf v). Qed.

Lemma K_eval_false_absurd {v : Tree} (h : EvalsTo (TFork TLeaf (TStem TLeaf)) v tTrue) : False.
Proof. pose proof (evalsTo_det _ _ _ _ h (evals_K (TStem TLeaf) v)) as E. discriminate E. Qed.

(* ================================================================ *)
(* Environments (layers 1..9)                                       *)
(* ================================================================ *)

Inductive Sub : Tree -> Tree -> Prop :=
  | SRefl (a : Tree) : Sub a a
  | SStem {a c : Tree} : Sub a c -> Sub a (TStem c)
  | SForkL {a l r : Tree} : Sub a l -> Sub a (TFork l r)
  | SForkR {a l r : Tree} : Sub a r -> Sub a (TFork l r).

Definition StrictSub (a b : Tree) : Prop :=
  (exists c, b = TStem c /\ Sub a c) \/ (exists l r, b = TFork l r /\ (Sub a l \/ Sub a r)).

Lemma strictSub_ind {P : Tree -> Prop} (h : forall a, (forall a', StrictSub a' a -> P a') -> P a) :
  forall a, P a.
Proof.
  assert (key : forall b a, Sub a b -> P a).
  { induction b as [| c IH | l IHl r IHr]; intros a hs.
    - inversion hs; subst. apply h. intros a' [[c [E _]] | [l [r [E _]]]]; discriminate E.
    - inversion hs; subst; [| apply IH; assumption].
      apply h. intros a' [[c' [E Hc]] | [l [r [E _]]]]; [injection E as <-; exact (IH a' Hc) | discriminate E].
    - inversion hs; subst; [| apply IHl; assumption | apply IHr; assumption].
      apply h. intros a' [[c' [E _]] | [l' [r' [E [Hc | Hc]]]]];
        [discriminate E | injection E as <- <-; exact (IHl a' Hc) | injection E as <- <-; exact (IHr a' Hc)]. }
  intro a. exact (key a a (SRefl a)).
Qed.

Inductive LayerSat (rho : list Tree) (n : nat) : Tree -> Prop :=
  | LSSubst {u v t : Tree} : symAt rho u = Some t -> Den rho v t ->
      LayerSat rho n (TFork N1 (TFork u v))
  | LSEq {a b t : Tree} : Den rho a t -> Den rho b t ->
      LayerSat rho n (TFork N2 (TFork a b))
  | LSPred {k P t tP : Tree} : Den rho k t -> Den rho P tP -> EvalsTo tP t tTrue ->
      LayerSat rho n (TFork N3 (TFork k P))
  | LSSigma {k A F t TA TF : Tree} : Den rho k t -> Den rho A TA -> Den rho F TF ->
      (exists v1 v2, t = TFork v1 v2 /\ BUp n TA v1 /\ forall B, EvalsTo TF v1 B -> BUp n B v2) ->
      LayerSat rho n (TFork N4 (TFork k (TFork A F)))
  | LSPi {f A F tf TA TF : Tree} : Den rho f tf -> Den rho A TA -> Den rho F TF ->
      (forall a, BLo n TA a -> forall B, EvalsTo TF a B -> exists y, EvalsTo tf a y /\ BUp n B y) ->
      LayerSat rho n (TFork N5 (TFork f (TFork A F)))
  | LSRec {f A F orig tf TA TF to : Tree} : Den rho f tf -> Den rho A TA -> Den rho F TF -> Den rho orig to ->
      (forall a, StrictSub a to -> BLo n TA a -> forall B, EvalsTo TF a B -> exists y, EvalsTo tf a y /\ BUp n B y) ->
      LayerSat rho n (TFork N6 (TFork f (TFork (TFork A F) orig)))
  | LSUniv {k_v T : Tree} {k : nat} : Den rho k_v T -> (exists P, TySem k T P) ->
      LayerSat rho n (TFork N7 (TFork k_v (natToTree k)))
  | LSAbs {u X a T : Tree} : symAt rho u = Some a -> symAt rho X = Some T -> BUp n T a ->
      LayerSat rho n (TFork N8 (TFork u X))
  | LSMemo {f x u tf tx tu : Tree} : Den rho f tf -> Den rho x tx -> symAt rho u = Some tu ->
      EvalsTo tf tx tu ->
      LayerSat rho n (TFork N9 (TFork (TFork f x) u))
  | LSNeq {a b ta tb : Tree} : Den rho a ta -> Den rho b tb -> ta <> tb ->
      LayerSat rho n (TFork N10 (TFork a b))
  | LSW {k A B t TA TB : Tree} : Den rho k t -> Den rho A TA -> Den rho B TB ->
      WUp (BLo n) (BUp n) TA TB t ->
      LayerSat rho n (TFork N11 (TFork k (TFork A B)))
  | LSWRec {f A F orig B0 tf TA TF to TB0 : Tree} {N_rec : nat} :
      n <= N_rec ->
      Den rho f tf -> Den rho A TA -> Den rho F TF -> symAt rho orig = Some to -> Den rho B0 TB0 ->
      (forall a, WDesc (BLo N_rec) TB0 a to -> BLo n TA a -> forall R, EvalsTo TF a R ->
        exists y, EvalsTo tf a y /\ BUp n R y) ->
      LayerSat rho n (TFork N13 (TFork f (TFork (TFork A F) (TFork orig B0))))
  | LSWF {u2 u sv A B t2 tu tv1 TA TB : Tree} :
      symAt rho u2 = Some t2 -> symAt rho u = Some tu -> Den rho sv tv1 -> Den rho A TA -> Den rho B TB ->
      tu = TFork tv1 t2 ->
      (forall TB1, EvalsTo TB tv1 TB1 -> forall b, BLo n TB1 b -> exists y, EvalsTo t2 b y) ->
      (forall TB1, EvalsTo TB tv1 TB1 -> forall b y, BLo n TB1 b -> EvalsTo t2 b y -> WUp (BLo n) (BUp n) TA TB y) ->
      LayerSat rho n (TFork N14 (TFork u2 (TFork u (TFork sv (TFork A B)))))
  | LSSigSnd {k2 fam arg t2 TF ta : Tree} :
      Den rho k2 t2 -> Den rho fam TF -> Den rho arg ta ->
      (forall B, EvalsTo TF ta B -> BUp n B t2) ->
      LayerSat rho n (TFork N15 (TFork k2 (TFork fam arg)))
  (* Opaque to every core operation. *)
  | LSForeign (tag data : Tree) : LayerSat rho n (TFork (TStem tag) data).

Inductive ListSat (rho : list Tree) : nat -> Tree -> Prop :=
  | LSNil {n : nat} : ListSat rho n TLeaf
  | LSCons {n : nat} {l e : Tree} : LayerSat rho n l -> ListSat rho n e -> ListSat rho n (TFork l e)
  | LSConsWSub {n k : nat} {c p B tc tp TB e : Tree} :
      n <= k ->
      symAt rho c = Some tc -> symAt rho p = Some tp -> Den rho B TB ->
      WStep (BLo k) TB tc tp ->
      ListSat rho k e ->
      ListSat rho n (TFork (TFork N12 (TFork c (TFork p B))) e).

Record StoreSat (s : SoundStore) (rho : list Tree) (n : nat) (env : Tree) : Prop := {
  ss_clear : pair_fst_m env = tFalse;
  ss_lists : forall i, ListSat rho n (read s i env)
}.

Lemma store_empty s rho n : StoreSat s rho n (initial s).
Proof. constructor; [apply clear | intro i; rewrite start; constructor]. Qed.

Lemma store_push {s rho n m env l} (h : StoreSat s rho n env) (i : Bucket)
  (keep : forall xs, ListSat rho n xs -> ListSat rho m xs)
  (add : forall xs, ListSat rho n xs -> ListSat rho m (TFork l xs)) :
  StoreSat s rho m (push s i env l).
Proof.
  destruct h as [ok lists]. constructor; [rewrite flag; exact ok |].
  intro j. rewrite update. destruct (shares s i j); [apply add | apply keep]; apply lists.
Qed.

Lemma store_insert {s rho n env l} (h : StoreSat s rho n env) i (hl : LayerSat rho n l) :
  StoreSat s rho n (push s i env l).
Proof. exact (store_push h i (fun _ x => x) (fun _ x => LSCons rho hl x)). Qed.

Definition EnvSat := StoreSat activeStore.

Lemma ESEmpty {rho : list Tree} {n : nat} : EnvSat rho n t_empty_env.
Proof. exact (store_empty activeStore rho n). Qed.

Definition pushSubst := push activeStore Subst.
Definition es_subst rho n env (h : EnvSat rho n env) := ss_lists _ _ _ _ h Subst.
Lemma envSat_push_subst {rho n env l} (h : EnvSat rho n env) (hl : LayerSat rho n l) :
  EnvSat rho n (pushSubst env l).
Proof. exact (store_insert h Subst hl). Qed.

Definition pushMemo := push activeStore Memo.
Definition es_memo rho n env (h : EnvSat rho n env) := ss_lists _ _ _ _ h Memo.
Lemma envSat_push_memo {rho n env l} (h : EnvSat rho n env) (hl : LayerSat rho n l) :
  EnvSat rho n (pushMemo env l).
Proof. exact (store_insert h Memo hl). Qed.

Definition pushPred := push activeStore Pred.
Definition es_pred rho n env (h : EnvSat rho n env) := ss_lists _ _ _ _ h Pred.
Lemma envSat_push_pred {rho n env l} (h : EnvSat rho n env) (hl : LayerSat rho n l) :
  EnvSat rho n (pushPred env l).
Proof. exact (store_insert h Pred hl). Qed.

Definition pushEqs := push activeStore Eqs.
Definition es_eqs rho n env (h : EnvSat rho n env) := ss_lists _ _ _ _ h Eqs.
Lemma envSat_push_eqs {rho n env l} (h : EnvSat rho n env) (hl : LayerSat rho n l) :
  EnvSat rho n (pushEqs env l).
Proof. exact (store_insert h Eqs hl). Qed.

Definition pushFact := push activeStore Facts.
Definition es_facts rho n env (h : EnvSat rho n env) := ss_lists _ _ _ _ h Facts.
Lemma envSat_push_facts {rho n env l} (h : EnvSat rho n env) (hl : LayerSat rho n l) :
  EnvSat rho n (pushFact env l).
Proof. exact (store_insert h Facts hl). Qed.

Lemma layerSat_ext {rho rho' : list Tree} (he : Ext rho rho') {n : nat} {l : Tree}
  (h : LayerSat rho n l) : LayerSat rho' n l.
Proof.
  destruct h.
  - exact (LSSubst _ _ (symAt_ext he H) (den_ext he H0)).
  - exact (LSEq _ _ (den_ext he H) (den_ext he H0)).
  - exact (LSPred _ _ (den_ext he H) (den_ext he H0) H1).
  - exact (LSSigma _ _ (den_ext he H) (den_ext he H0) (den_ext he H1) H2).
  - exact (LSPi _ _ (den_ext he H) (den_ext he H0) (den_ext he H1) H2).
  - exact (LSRec _ _ (den_ext he H) (den_ext he H0) (den_ext he H1) (den_ext he H2) H3).
  - exact (LSUniv _ _ (den_ext he H) H0).
  - exact (LSAbs _ _ (symAt_ext he H) (symAt_ext he H0) H1).
  - exact (LSMemo _ _ (den_ext he H) (den_ext he H0) (symAt_ext he H1) H2).
  - exact (LSNeq _ _ (den_ext he H) (den_ext he H0) H1).
  - exact (LSW _ _ (den_ext he H) (den_ext he H0) (den_ext he H1) H2).
  - exact (LSWRec _ _ H (den_ext he H0) (den_ext he H1) (den_ext he H2) (symAt_ext he H3) (den_ext he H4) H5).
  - exact (LSWF _ _ (symAt_ext he H) (symAt_ext he H0) (den_ext he H1) (den_ext he H2) (den_ext he H3) H4 H5 H6).
  - exact (LSSigSnd _ _ (den_ext he H) (den_ext he H0) (den_ext he H1) H2).
  - exact (LSForeign _ _ _ _).
Qed.

Lemma listSat_ext {rho rho' : list Tree} (he : Ext rho rho') {n : nat} {xs : Tree}
  (h : ListSat rho n xs) : ListSat rho' n xs.
Proof.
  induction h.
  - exact (LSNil rho').
  - exact (LSCons rho' (layerSat_ext he H) IHh).
  - exact (LSConsWSub rho' H (symAt_ext he H0) (symAt_ext he H1) (den_ext he H2) H3 IHh).
Qed.

Lemma envSat_ext {s : SoundStore} {rho rho' : list Tree} (he : Ext rho rho') {n : nat} {env : Tree}
  (h : StoreSat s rho n env) : StoreSat s rho' n env.
Proof.
  destruct h as [ok lists]. constructor; [exact ok | intro i; exact (listSat_ext he (lists i))].
Qed.

Lemma layerSat_le {rho : list Tree} {m n : nat} (hmn : m <= n) {l : Tree}
  (h : LayerSat rho n l) : LayerSat rho m l.
Proof.
  destruct h.
  - exact (LSSubst _ _ H H0).
  - exact (LSEq _ _ H H0).
  - exact (LSPred _ _ H H0 H1).
  - destruct H2 as [v1 [v2 [e [h1 h2]]]].
    exact (LSSigma _ _ H H0 H1 (ex_intro _ v1 (ex_intro _ v2
      (conj e (conj (BUp_le m n hmn _ _ h1) (fun B hB => BUp_le m n hmn _ _ (h2 B hB))))))).
  - refine (LSPi _ _ H H0 H1 (fun a ha B hB => _)).
    destruct (H2 a (BLo_le m n hmn _ _ ha) B hB) as [y [hy hup]].
    exact (ex_intro _ y (conj hy (BUp_le m n hmn _ _ hup))).
  - refine (LSRec _ _ H H0 H1 H2 (fun a hs ha B hB => _)).
    destruct (H3 a hs (BLo_le m n hmn _ _ ha) B hB) as [y [hy hup]].
    exact (ex_intro _ y (conj hy (BUp_le m n hmn _ _ hup))).
  - exact (LSUniv _ _ H H0).
  - exact (LSAbs _ _ H H0 (BUp_le m n hmn _ _ H1)).
  - exact (LSMemo _ _ H H0 H1 H2).
  - exact (LSNeq _ _ H H0 H1).
  - exact (LSW _ _ H H0 H1 (WUp_mono _ _ _ _ (BLo_le m n hmn) (BUp_le m n hmn) _ _ _ H2)).
  - refine (LSWRec _ _ (nat_le_trans m n N_rec hmn H) H0 H1 H2 H3 H4 (fun a hd ha R hR => _)).
    destruct (H5 a hd (BLo_le m n hmn _ _ ha) R hR) as [y [hy hup]].
    exact (ex_intro _ y (conj hy (BUp_le m n hmn _ _ hup))).
  - exact (LSWF _ _ H H0 H1 H2 H3 H4
      (fun TB1 hTB1 b hb => H5 TB1 hTB1 b (BLo_le m n hmn _ _ hb))
      (fun TB1 hTB1 b y hb hy => WUp_mono _ _ _ _ (BLo_le m n hmn) (BUp_le m n hmn) _ _ _ (H6 TB1 hTB1 b y (BLo_le m n hmn _ _ hb) hy))).
  - exact (LSSigSnd _ _ H H0 H1 (fun B hB => BUp_le m n hmn _ _ (H2 B hB))).
  - exact (LSForeign _ _ _ _).
Qed.

Lemma listSat_le {rho : list Tree} {m n : nat} (hmn : m <= n) {xs : Tree}
  (h : ListSat rho n xs) : ListSat rho m xs.
Proof.
  revert m hmn.
  induction h; intros m hmn.
  - exact (LSNil rho).
  - exact (LSCons rho (layerSat_le hmn H) (IHh m hmn)).
  - exact (LSConsWSub rho (nat_le_trans m n k hmn H) H0 H1 H2 H3 h).
Qed.

(* Each projection retains W descent events to track changes in the semantic index. *)
Lemma list_project {rho n xs} (h : ListSat rho n xs) (p : Tree -> bool) :
  ListSat rho n (tagLog p xs).
Proof.
  induction h; [constructor | |].
  - cbn [tagLog]. destruct (p (pair_fst_m l)); [exact (LSCons rho H IHh) | exact IHh].
  - cbn [tagLog]. destruct (p (pair_fst_m (TFork N12 (TFork c (TFork p0 B)))));
      [exact (LSConsWSub rho H H0 H1 H2 H3 IHh) | exact (listSat_le H IHh)].
Qed.

Local Lemma peel_log {rho n l xs} (h : ListSat rho n (TFork l xs)) :
  exists k, (pair_fst_m l <> N12 -> k = n) /\ ListSat rho k xs /\
    forall ys, ListSat rho k ys -> ListSat rho n (TFork l ys).
Proof.
  inversion h; subst.
  - exists n. repeat split; auto. intros. constructor; assumption.
  - exists k. split; [intro ne; exfalso; apply ne; reflexivity |].
    split; [assumption | intros; eapply LSConsWSub; eassumption].
Qed.

Lemma list_join {rho n xs} {a b : Tree -> bool}
    (wa : a N12 = true) (wb : b N12 = true) (cover : forall tag, orb (a tag) (b tag) = true)
    (ha : ListSat rho n (tagLog a xs)) (hb : ListSat rho n (tagLog b xs)) :
    ListSat rho n xs.
Proof.
  revert n ha hb. induction xs as [| |l _ xs ih]; intros n ha hb; [constructor | inversion ha |].
  cbn [tagLog] in ha, hb.
  destruct (a (pair_fst_m l)) eqn:ea, (b (pair_fst_m l)) eqn:eb.
  - destruct (peel_log ha) as [k [_ [ta add]]], (peel_log hb) as [j [_ [tb add']]].
    destruct (nat_le_total k j) as [le|le].
    + exact (add _ (ih k ta (listSat_le le tb))).
    + exact (add' _ (ih j (listSat_le le ta) tb)).
  - destruct (peel_log ha) as [k [ek [ta add]]].
    specialize (ek ltac:(intro e; rewrite e, wb in eb; discriminate)). subst k.
    exact (add _ (ih n ta hb)).
  - destruct (peel_log hb) as [j [ej [tb add]]].
    specialize (ej ltac:(intro e; rewrite e, wa in ea; discriminate)). subst j.
    exact (add _ (ih n ha tb)).
  - specialize (cover (pair_fst_m l)). rewrite ea, eb in cover. discriminate.
Qed.

Definition SliceSat (s : SoundStore) (rho : list Tree) n e (tags : Tree -> bool) :=
  forall i, ListSat rho n (tagLog tags (read s i e)).

Theorem store_partition {s rho n env} {a b : Tree -> bool}
    (wa : a N12 = true) (wb : b N12 = true) (cover : forall tag, orb (a tag) (b tag) = true) :
    StoreSat s rho n env <-> pair_fst_m env = tFalse /\ SliceSat s rho n env a /\ SliceSat s rho n env b.
Proof.
  split.
  - intros [clear lists]. split; [exact clear | split; intro i; apply list_project, lists].
  - intros [clear [ha hb]]. constructor; [exact clear |].
    intro i. exact (list_join wa wb cover (ha i) (hb i)).
Qed.
Lemma envSat_le {s : SoundStore} {rho : list Tree} {m n : nat} (hmn : m <= n) {env : Tree}
  (h : StoreSat s rho n env) : StoreSat s rho m env.
Proof.
  destruct h as [ok lists]. constructor; [exact ok | intro i; exact (listSat_le hmn (lists i))].
Qed.

Lemma envSat_push_wsub {rho : list Tree} {n k : nat} {env c p B tc tp TB : Tree}
  (hnk : n <= k) (hc : symAt rho c = Some tc) (hp : symAt rho p = Some tp) (hB : Den rho B TB)
  (hstep : WStep (BLo k) TB tc tp) (h : EnvSat rho k env) :
  EnvSat rho n (pushFact env (TFork N12 (TFork c (TFork p B)))).
Proof.
  exact (store_push h Facts (fun _ hs => listSat_le hnk hs)
    (fun _ hs => LSConsWSub rho hnk hc hp hB hstep hs)).
Qed.

Lemma layer_tag {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) : pair_fst_m l <> TLeaf.
Proof. destruct h; discriminate. Qed.

Lemma layer_inv1 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N1) :
  exists u v t, l = TFork N1 (TFork u v) /\ symAt rho u = Some t /\ Den rho v t.
Proof. destruct h; simpl in e; try discriminate e. exists u, v, t. repeat split; assumption. Qed.

Lemma layer_inv2 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N2) :
  exists a b t, l = TFork N2 (TFork a b) /\ Den rho a t /\ Den rho b t.
Proof. destruct h; simpl in e; try discriminate e. exists a, b, t. repeat split; assumption. Qed.

Lemma layer_inv3 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N3) :
  exists k P t tP, l = TFork N3 (TFork k P) /\ Den rho k t /\ Den rho P tP /\ EvalsTo tP t tTrue.
Proof. destruct h; simpl in e; try discriminate e. exists k, P, t, tP. repeat split; assumption. Qed.

Lemma layer_inv4 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N4) :
  exists k A F t TA TF, l = TFork N4 (TFork k (TFork A F)) /\ Den rho k t /\
    Den rho A TA /\ Den rho F TF /\
    (exists v1 v2, t = TFork v1 v2 /\ BUp n TA v1 /\ forall B, EvalsTo TF v1 B -> BUp n B v2).
Proof. destruct h; simpl in e; try discriminate e. exists k, A, F, t, TA, TF. repeat split; assumption. Qed.

Lemma layer_inv5 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N5) :
  exists f A F tf TA TF, l = TFork N5 (TFork f (TFork A F)) /\
    Den rho f tf /\ Den rho A TA /\ Den rho F TF /\
    (forall a, BLo n TA a -> forall B, EvalsTo TF a B -> exists y, EvalsTo tf a y /\ BUp n B y).
Proof. destruct h; simpl in e; try discriminate e. exists f, A, F, tf, TA, TF. repeat split; assumption. Qed.

Lemma layer_inv6 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N6) :
  exists f A F orig tf TA TF to, l = TFork N6 (TFork f (TFork (TFork A F) orig)) /\
    Den rho f tf /\ Den rho A TA /\ Den rho F TF /\ Den rho orig to /\
    (forall a, StrictSub a to -> BLo n TA a -> forall B, EvalsTo TF a B -> exists y, EvalsTo tf a y /\ BUp n B y).
Proof. destruct h; simpl in e; try discriminate e. exists f, A, F, orig, tf, TA, TF, to. repeat split; assumption. Qed.

Lemma layer_inv7 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N7) :
  exists k_v T k, l = TFork N7 (TFork k_v (natToTree k)) /\ Den rho k_v T /\ (exists P, TySem k T P).
Proof. destruct h; simpl in e; try discriminate e. exists k_v, T, k. repeat split; assumption. Qed.

Lemma layer_inv8 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N8) :
  exists u X a T, l = TFork N8 (TFork u X) /\ symAt rho u = Some a /\ symAt rho X = Some T /\ BUp n T a.
Proof. destruct h; simpl in e; try discriminate e. exists u, X, a, T. repeat split; assumption. Qed.

Lemma layer_inv9 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N9) :
  exists f x u tf tx tu, l = TFork N9 (TFork (TFork f x) u) /\
    Den rho f tf /\ Den rho x tx /\ symAt rho u = Some tu /\ EvalsTo tf tx tu.
Proof. destruct h; simpl in e; try discriminate e. exists f, x, u, tf, tx, tu. repeat split; assumption. Qed.

Lemma layer_inv10 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N10) :
  exists a b ta tb, l = TFork N10 (TFork a b) /\ Den rho a ta /\ Den rho b tb /\ ta <> tb.
Proof. destruct h; simpl in e; try discriminate e. exists a, b, ta, tb. repeat split; assumption. Qed.

Lemma layer_inv11 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N11) :
  exists k A B t TA TB, l = TFork N11 (TFork k (TFork A B)) /\ Den rho k t /\
    Den rho A TA /\ Den rho B TB /\ WUp (BLo n) (BUp n) TA TB t.
Proof. destruct h; simpl in e; try discriminate e. exists k, A, B, t, TA, TB. repeat split; assumption. Qed.

Lemma layer_inv13 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N13) :
  exists f A F orig B0 tf TA TF to TB0 N_rec,
    l = TFork N13 (TFork f (TFork (TFork A F) (TFork orig B0))) /\
    n <= N_rec /\ Den rho f tf /\ Den rho A TA /\ Den rho F TF /\ symAt rho orig = Some to /\ Den rho B0 TB0 /\
    (forall a, WDesc (BLo N_rec) TB0 a to -> BLo n TA a -> forall R, EvalsTo TF a R ->
      exists y, EvalsTo tf a y /\ BUp n R y).
Proof. destruct h; simpl in e; try discriminate e. exists f, A, F, orig, B0, tf, TA, TF, to, TB0, N_rec. repeat split; assumption. Qed.

Lemma layer_inv14 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N14) :
  exists u2 u sv A B t2 tu tv1 TA TB,
    l = TFork N14 (TFork u2 (TFork u (TFork sv (TFork A B)))) /\
    symAt rho u2 = Some t2 /\ symAt rho u = Some tu /\ Den rho sv tv1 /\ Den rho A TA /\ Den rho B TB /\
    tu = TFork tv1 t2 /\
    (forall TB1, EvalsTo TB tv1 TB1 -> forall b, BLo n TB1 b -> exists y, EvalsTo t2 b y) /\
    (forall TB1, EvalsTo TB tv1 TB1 -> forall b y, BLo n TB1 b -> EvalsTo t2 b y -> WUp (BLo n) (BUp n) TA TB y).
Proof. destruct h; simpl in e; try discriminate e. exists u2, u, sv, A, B, t2, tu, tv1, TA, TB. repeat split; assumption. Qed.

Lemma layer_inv15 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N15) :
  exists k2 fam arg t2 TF ta,
    l = TFork N15 (TFork k2 (TFork fam arg)) /\
    Den rho k2 t2 /\ Den rho fam TF /\ Den rho arg ta /\
    (forall B, EvalsTo TF ta B -> BUp n B t2).
Proof. destruct h; simpl in e; try discriminate e. exists k2, fam, arg, t2, TF, ta. repeat split; assumption. Qed.

Lemma env_not_pruned {rho : list Tree} {n : nat} {env : Tree} (h : EnvSat rho n env) :
  pair_fst_m env <> TLeaf.
Proof.
  rewrite (ss_clear _ _ _ _ h). discriminate.
Qed.

Lemma lookup_tagged_sat {rho : list Tree} {n : nat} {xs : Tree} (h : ListSat rho n xs) :
  forall {tag key p : Tree}, env_lookup_tagged_m xs tag key = TStem p -> tag <> N12 ->
    exists l, LayerSat rho n l /\ pair_fst_m l = tag /\ pair_fst_m (pair_snd_m l) = key /\
      pair_snd_m (pair_snd_m l) = p.
Proof.
  induction h as [| m l e0 hl _ IH | m k c p0 B tc tp TB e0 hnk hc hp hB hstep _ IH];
    intros tag key p E htag; [discriminate E | |].
  - change (selT (selT (tree_eq_m (pair_fst_m l) tag) (tree_eq_m (pair_fst_m (pair_snd_m l)) key) (TStem TLeaf))
      (TStem (pair_snd_m (pair_snd_m l))) (env_lookup_tagged_m e0 tag key) = TStem p) in E.
    sel_hyp E hc hr; [| exact (IH _ _ _ hr htag)].
    destruct (and_inv hc) as [h1 h2]. injection hr as hp.
    exists l. repeat split; [exact hl | exact (tree_eq_inv _ _ h1) | exact (tree_eq_inv _ _ h2) | exact hp].
  - change (selT (selT (tree_eq_m N12 tag) (tree_eq_m c key) (TStem TLeaf))
      (TStem (TFork p0 B)) (env_lookup_tagged_m e0 tag key) = TStem p) in E.
    sel_hyp E hcond hr.
    + destruct (and_inv hcond) as [h1 _]. exfalso. exact (htag (eq_sym (tree_eq_inv _ _ h1))).
    + destruct (IH _ _ _ hr htag) as [l [hl [e1 [e2 e3]]]].
      exists l. repeat split; [exact (layerSat_le hnk hl) | exact e1 | exact e2 | exact e3].
Qed.

Lemma has_pair_sat {rho : list Tree} {n : nat} {xs : Tree} (h : ListSat rho n xs) :
  forall {tag k1 k2 : Tree}, env_has_pair_m xs tag k1 k2 = TLeaf -> tag <> N12 ->
    exists l, LayerSat rho n l /\ pair_fst_m l = tag /\ pair_fst_m (pair_snd_m l) = k1 /\
      pair_snd_m (pair_snd_m l) = k2.
Proof.
  induction h as [| m l e0 hl _ IH | m k c p0 B tc tp TB e0 hnk hc hp hB hstep _ IH];
    intros tag k1 k2 E htag; [discriminate E | |].
  - change (selT (selT (tree_eq_m (pair_fst_m l) tag)
      (selT (tree_eq_m (pair_fst_m (pair_snd_m l)) k1) (tree_eq_m (pair_snd_m (pair_snd_m l)) k2) (TStem TLeaf))
      (TStem TLeaf)) TLeaf (env_has_pair_m e0 tag k1 k2) = TLeaf) in E.
    destruct (or_inv E) as [hc | hr]; [| exact (IH _ _ _ hr htag)].
    destruct (and_inv hc) as [h1 h23]. destruct (and_inv h23) as [h2 h3].
    exists l. repeat split; [exact hl | exact (tree_eq_inv _ _ h1) | exact (tree_eq_inv _ _ h2) | exact (tree_eq_inv _ _ h3)].
  - change (selT (selT (tree_eq_m N12 tag)
      (selT (tree_eq_m c k1) (tree_eq_m (TFork p0 B) k2) (TStem TLeaf))
      (TStem TLeaf)) TLeaf (env_has_pair_m e0 tag k1 k2) = TLeaf) in E.
    destruct (or_inv E) as [hcond | hr].
    + destruct (and_inv hcond) as [h1 _]. exfalso. exact (htag (eq_sym (tree_eq_inv _ _ h1))).
    + destruct (IH _ _ _ hr htag) as [l [hl [e1 [e2 e3]]]].
      exists l. repeat split; [exact (layerSat_le hnk hl) | exact e1 | exact e2 | exact e3].
Qed.

Lemma has_eq_sat {rho : list Tree} {n : nat} {xs : Tree} (h : ListSat rho n xs) :
  forall {a b : Tree}, env_has_eq_m xs a b = TLeaf -> exists t, Den rho a t /\ Den rho b t.
Proof.
  intros a b E. destruct (or_inv E) as [e | e];
    destruct (has_pair_sat h e ltac:(discriminate)) as [l [hl [ht [hk1 hk2]]]];
    destruct (layer_inv2 hl ht) as [a0 [b0 [t [-> [ha hb]]]]];
    simpl in hk1, hk2; subst a0 b0.
  all: exists t; split; assumption.
Qed.

Lemma has_neq_sat {rho : list Tree} {n : nat} {xs : Tree} (h : ListSat rho n xs) :
  forall {a b : Tree}, env_has_neq_m xs a b = TLeaf -> exists ta tb, Den rho a ta /\ Den rho b tb /\ ta <> tb.
Proof.
  intros a b E. destruct (or_inv E) as [e | e];
    destruct (has_pair_sat h e ltac:(discriminate)) as [l [hl [ht [hk1 hk2]]]];
    destruct (layer_inv10 hl ht) as [a0 [b0 [ta [tb [-> [ha [hb hne]]]]]]];
    simpl in hk1, hk2; subst a0 b0.
  - exists ta, tb. repeat split; assumption.
  - exists tb, ta. repeat split; [assumption | assumption | intro eq; exact (hne (eq_sym eq))].
Qed.

Lemma w_rec_desc_sound {rho : list Tree} {n : nat} {xs : Tree} (hE : ListSat rho n xs) :
  forall {f A F orig B0 : Tree},
    env_lookup_tagged_m xs N13 f = TStem (TFork (TFork A F) (TFork orig B0)) ->
    exists tf TA TF to TB0 N_rec,
      n <= N_rec /\ Den rho f tf /\ Den rho A TA /\ Den rho F TF /\ symAt rho orig = Some to /\ Den rho B0 TB0 /\
      (forall a, WDesc (BLo N_rec) TB0 a to -> BLo n TA a -> forall R, EvalsTo TF a R ->
        exists y, EvalsTo tf a y /\ BUp n R y) /\
      (forall child tc, symAt rho child = Some tc ->
        env_w_desc_m xs f B0 child orig = TLeaf -> WDesc (BLo N_rec) TB0 tc to).
Proof.
  induction hE as [m | m l e0 hl _ IH | m k c p B tc0 tp0 TB e0 hnk hc0 hp0 hB0 hstep _ IH];
    intros f A F orig B0 hlu; [discriminate hlu | |].
  - change (selT (selT (tree_eq_m (pair_fst_m l) N13) (tree_eq_m (pair_fst_m (pair_snd_m l)) f) (TStem TLeaf))
      (TStem (pair_snd_m (pair_snd_m l))) (env_lookup_tagged_m e0 N13 f) =
      TStem (TFork (TFork A F) (TFork orig B0))) in hlu.
    sel_hyp hlu hc hr.
    + destruct (and_inv hc) as [h1 h2].
      destruct (layer_inv13 hl (tree_eq_inv _ _ h1)) as
        [f' [A' [F' [orig' [B0' [tf [TA [TF [to [TB0 [N_rec [-> [hle [hf [hA [hF [ho [hB0 hp]]]]]]]]]]]]]]]]]].
      simpl in h2, hr. apply tree_eq_inv in h2. subst f'.
      injection hr as eA eF eO eB. subst A' F' orig' B0'.
      exists tf, TA, TF, to, TB0, N_rec. repeat split; try assumption.
      intros child tc _ hd.
      cbn [env_w_desc_m is_fork_m pair_fst_m pair_snd_m triT] in hd.
      rewrite tree_eq_refl, tree_eq_refl in hd. discriminate hd.
    + destruct (IH _ _ _ _ _ hr) as [tf [TA [TF [to [TB0 [N_rec [hle [hf [hA [hF [ho [hB0 [hp hdesc]]]]]]]]]]]]].
      exists tf, TA, TF, to, TB0, N_rec. repeat split; try assumption.
      intros child tc hch hd.
      assert (hnot12 : pair_fst_m l <> N12) by (destruct hl; discriminate).
      cbn [env_w_desc_m] in hd.
      sel_hyp hd hfk hd1; [| exact (hdesc child tc hch hd1)].
      sel_hyp hd1 h13 hd2.
      * sel_hyp hd2 hf' hbot; [discriminate hbot | exact (hdesc child tc hch hbot)].
      * sel_hyp hd2 h12 hd3; [exfalso; exact (hnot12 (tree_eq_inv _ _ h12)) | exact (hdesc child tc hch hd3)].
  - destruct (IH _ _ _ _ _ hlu) as [tf [TA [TF [to [TB0 [N_rec [hle [hf [hA [hF [ho [hB [hp hdesc]]]]]]]]]]]]].
    exists tf, TA, TF, to, TB0, N_rec. repeat split; try assumption.
    + exact (nat_le_trans m k N_rec hnk hle).
    + intros a hd ha R hR.
      destruct (hp a hd (BLo_le m k hnk _ _ ha) R hR) as [y [hy hup]].
      exists y. split; [exact hy | exact (BUp_le m k hnk _ _ hup)].
    + intros child tc hch hd.
      cbn [env_w_desc_m is_fork_m pair_fst_m pair_snd_m triT] in hd.
      assert (hne1213 : tree_eq_m N12 (natToTree 13) = TStem TLeaf) by reflexivity.
      assert (heq12 : tree_eq_m N12 (natToTree 12) = TLeaf) by reflexivity.
      rewrite hne1213, heq12 in hd.
      cbn [selT] in hd.
      sel_hyp hd hcb hbr; [| exact (hdesc child tc hch hbr)].
      destruct (and_inv hcb) as [hec heb].
      apply tree_eq_inv in hec. apply tree_eq_inv in heb. subst c B.
      rewrite hc0 in hch. injection hch as <-.
      pose proof (den_det hB0 hB) as ->.
      pose proof (WStep_mono _ _ (BLo_le k N_rec hle) _ _ _ hstep) as hstepN.
      sel_hyp hbr heo hrec.
      * apply tree_eq_inv in heo. subst p.
        rewrite hp0 in ho. injection ho as <-.
        exact (WDescSingle _ _ _ _ hstepN).
      * exact (WDesc_trans _ _ _ _ _ (WDescSingle _ _ _ _ hstepN) (hdesc p tp0 hp0 hrec)).
Qed.

(* ================================================================ *)
(* Resolution, equality, subterm tests, and `b_assume`              *)
(* ================================================================ *)

Lemma resolve_sound {rho : list Tree} {n : nat} {env : Tree} (hS : ListSat rho n env) :
  forall {v t : Tree}, Den rho v t -> Den rho (resolve_head_m env v) t.
Proof.
  induction hS; intros v t h; [exact h | | ]; cbn [resolve_head_m]; sel_goal hs; try exact h; try exact (IHhS _ _ h).
  sel_goal he; [| exact (IHhS _ _ h)].
  destruct (and_inv he) as [ht hk].
  destruct (layer_inv1 H (tree_eq_inv _ _ ht)) as [u [w [a [-> [hu hw]]]]].
  pose proof (IHhS _ _ h) as hv. rewrite (tree_eq_inv _ _ hk) in hv.
  pose proof (den_sym_inv hv) as hu'. cbn [pair_fst_m pair_snd_m triT] in hu'.
  rewrite hu in hu'. injection hu' as <-. exact (IHhS _ _ hw).
Qed.

Lemma resolve_env_sound {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env) :
  forall {v t : Tree}, Den rho v t -> Den rho (resolve_head_m (read activeStore Subst env) v) t.
Proof. intros v t h. exact (resolve_sound (es_subst _ _ _ hE) h). Qed.

Lemma deep_body {rho : list Tree} (D R : Tree -> Tree)
  (hR : forall {v t : Tree}, Den rho v t -> Den rho (R v) t)
  (hD : forall {v t : Tree}, Den rho v t -> Den rho (D v) t)
  {v t : Tree} (h : Den rho v t) :
  Den rho (selT (is_fork_m v)
    (selT (tree_eq_m (pair_fst_m v) TLeaf) (v_stem_m (D (pair_snd_m v)))
      (selT (tree_eq_m (pair_fst_m v) N1)
        (v_fork_m (D (pair_fst_m (pair_snd_m v))) (R (pair_snd_m (pair_snd_m v))))
        (selT (tree_eq_m (pair_fst_m v) N3)
          (TFork N3 (TFork (D (pair_fst_m (pair_snd_m v))) (R (pair_snd_m (pair_snd_m v)))))
          v)))
    v) t.
Proof.
  rename h into hr.
  sel_goal hfk; [| exact hr].
  destruct (is_fork_inv hfk) as [tg [pl ->]]. simpl.
  sel_goal h0.
  - apply tree_eq_inv in h0. subst tg. destruct (den_stemv_inv hr) as [t' [-> hc]].
    exact (den_v_stem (hD _ _ hc)).
  - sel_goal h1.
    + apply tree_eq_inv in h1. subst tg. destruct (den_forkv_inv hr) as [l [r' [a [b [-> [-> [hl hr']]]]]]].
      exact (den_v_fork (hD _ _ hl) (hR _ _ hr')).
    + sel_goal h3; [| exact hr].
      apply tree_eq_inv in h3. subst tg. destruct (den_call_inv hr) as [a [b [ta [tb [-> [ha [hb hev]]]]]]].
      exact (DCall _ (hD _ _ ha) (hR _ _ hb) hev).
Qed.

Lemma subst_val_sound {rho : list Tree} {u a rhs : Tree} (hu : symAt rho u = Some a) (hr : Den rho rhs a) :
  forall shape (v t : Tree), Den rho v t -> Den rho (subst_val_m shape u rhs v) t.
Proof.
  assert (hit : forall v t, Den rho v t -> tree_eq_m v (TFork N2 u) = TLeaf -> Den rho rhs t).
  { intros v t hv he. apply tree_eq_inv in he. subst v. pose proof (den_sym_inv hv) as e.
    rewrite hu in e. injection e as <-. exact hr. }
  induction shape as [| c IH | l IL r IR]; intros v t h; cbn [subst_val_m]; sel_goal he; try exact (hit _ _ h he); try exact h.
  - exact (deep_body (subst_val_m c u rhs) (subst_val_m c u rhs) IH IH h).
  - exact (deep_body (subst_val_m l u rhs) (subst_val_m r u rhs) IR IL h).
Qed.

Lemma deep_sound {rho : list Tree} {n : nat} {env : Tree} (hS : ListSat rho n env) :
  forall {v t : Tree}, Den rho v t -> Den rho (deep_resolve_m env v) t.
Proof.
  induction hS; intros v t h; cbn [deep_resolve_m]; sel_goal hs; try exact h; try exact (IHhS _ _ h).
  sel_goal he; [| exact (IHhS _ _ h)].
  destruct (layer_inv1 H (tree_eq_inv _ _ he)) as [u [w [a [-> [hu hw]]]]].
  exact (subst_val_sound hu hw _ _ _ (IHhS _ _ h)).
Qed.

Lemma subterm_body {rho : list Tree} (S R : Tree -> Tree -> Tree)
  (hR : forall {a b ta tb : Tree}, Den rho a ta -> Den rho b tb -> R a b = TLeaf -> Sub ta tb)
  (hS : forall {a b ta tb : Tree}, Den rho a ta -> Den rho b tb -> S a b = TLeaf -> Sub ta tb)
  {a b ta tb : Tree} (ha : Den rho a ta) (hb : Den rho b tb)
  (h : selT (tree_eq_m a b) TLeaf
    (selT (v_is_stem_m b) (S a (v_child_m b))
      (selT (v_is_fork_m b) (selT (S a (v_left_m b)) TLeaf (R a (v_right_m b))) (TStem TLeaf))) = TLeaf) :
  Sub ta tb.
Proof.
  sel_hyp h hc hr.
  - apply tree_eq_inv in hc. subst b. rewrite (den_det ha hb). exact (SRefl _).
  - sel_hyp hr hc2 hr2.
    + destruct (v_is_stem_sound hc2 hb) as [c [-> hc']]. exact (SStem (hS _ _ _ _ ha hc' hr2)).
    + sel_hyp hr2 hc3 hr3; [| discriminate hr3].
      destruct (v_is_fork_sound hc3 hb) as [x [y [-> [hx hy]]]].
      destruct (or_inv hr3) as [h1 | h2]; [exact (SForkL (hS _ _ _ _ ha hx h1)) | exact (SForkR (hR _ _ _ _ ha hy h2))].
Qed.

Lemma subterm_sound {rho : list Tree} :
  forall fuel {a b ta tb : Tree}, Den rho a ta -> Den rho b tb ->
    subterm_go_m fuel a b = TLeaf -> Sub ta tb.
Proof.
  induction fuel as [| xs IH | xl IL xr IH]; intros a b ta tb ha hb h.
  - sel_hyp h hc hr; [| discriminate hr]. apply tree_eq_inv in hc. subst b. rewrite (den_det ha hb). exact (SRefl _).
  - exact (subterm_body _ _ IH IH ha hb h).
  - exact (subterm_body _ _ IH IL ha hb h).
Qed.

Lemma strict_subterm_sound {rho : list Tree} {a b ta tb : Tree}
  (ha : Den rho a ta) (hb : Den rho b tb)
  (h : v_strict_subterm_m a b = TLeaf) : StrictSub ta tb.
Proof.
  unfold v_strict_subterm_m in h. rename h into hr.
  sel_hyp hr hc2 hr2.
  - destruct (v_is_stem_sound hc2 hb) as [c [-> hc']]. left. exists c. split; [reflexivity | exact (subterm_sound _ ha hc' hr2)].
  - sel_hyp hr2 hc3 hr3; [| discriminate hr3].
    destruct (v_is_fork_sound hc3 hb) as [x [y [-> [hx hy]]]].
    right. exists x, y. split; [reflexivity |].
    destruct (or_inv hr3) as [h1 | h2]; [left; exact (subterm_sound _ ha hx h1) | right; exact (subterm_sound _ ha hy h2)].
Qed.

Definition checkBody (eqs : Tree) (C R : Tree -> Tree -> Tree) (a b : Tree) : Tree :=
  selT (tree_eq_m a b) TLeaf
  (selT (selT (is_stem_m a) (is_stem_m b) (TStem TLeaf)) N1
  (selT (env_has_eq_m eqs a b) TLeaf
  (selT (env_has_neq_m eqs a b) N1
  (selT (selT (v_is_leaf_m a) (selT (v_is_stem_m b) TLeaf (v_is_fork_m b)) (TStem TLeaf)) N1
  (selT (selT (v_is_leaf_m b) (selT (v_is_stem_m a) TLeaf (v_is_fork_m a)) (TStem TLeaf)) N1
  (selT (selT (v_is_stem_m a) (v_is_fork_m b) (TStem TLeaf)) N1
  (selT (selT (v_is_fork_m a) (v_is_stem_m b) (TStem TLeaf)) N1
  (selT (selT (v_is_stem_m a) (v_is_stem_m b) (TStem TLeaf)) (C (v_child_m a) (v_child_m b))
  (selT (selT (v_is_fork_m a) (v_is_fork_m b) (TStem TLeaf))
    (selT (tree_eq_m (C (v_left_m a) (v_left_m b)) N1) N1
    (selT (tree_eq_m (R (v_right_m a) (v_right_m b)) N1) N1
    (selT (selT (tree_eq_m (C (v_left_m a) (v_left_m b)) TLeaf)
        (tree_eq_m (R (v_right_m a) (v_right_m b)) TLeaf) (TStem TLeaf)) TLeaf N2)))
    N2))))))))).

Lemma check_body {rho : list Tree} {n : nat} {eqs : Tree} (hEqs : ListSat rho n eqs)
  (C R : Tree -> Tree -> Tree)
  (hR : forall {a b ta tb : Tree}, Den rho a ta -> Den rho b tb ->
    (R a b = TLeaf -> ta = tb) /\ (R a b = N1 -> ta <> tb))
  (hC : forall {a b ta tb : Tree}, Den rho a ta -> Den rho b tb ->
    (C a b = TLeaf -> ta = tb) /\ (C a b = N1 -> ta <> tb))
  {a b ta tb : Tree} (ha : Den rho a ta) (hb : Den rho b tb) :
  (checkBody eqs C R a b = TLeaf -> ta = tb) /\ (checkBody eqs C R a b = N1 -> ta <> tb).
Proof.
  assert (yes : ta = tb -> (TLeaf = TLeaf -> ta = tb) /\ (TLeaf = N1 -> ta <> tb))
    by (intro e; split; [intros _; exact e | discriminate]).
  assert (no : ta <> tb -> (N1 = TLeaf -> ta = tb) /\ (N1 = N1 -> ta <> tb))
    by (intro e; split; [discriminate | intros _; exact e]).
  assert (unk : (N2 = TLeaf -> ta = tb) /\ (N2 = N1 -> ta <> tb))
    by (split; discriminate).
  unfold checkBody.
  sel_goal h1. { apply tree_eq_inv in h1. subst b. exact (yes (den_det ha hb)). }
  sel_goal h3. { destruct (and_inv h3) as [hs1 hs2]. destruct (is_stem_inv hs1) as [x ->]. destruct (is_stem_inv hs2) as [y ->].
    pose proof (den_conc_inv ha) as ->. pose proof (den_conc_inv hb) as ->.
    apply no. intro E. subst y. exact (h1 (tree_eq_refl _)). }
  sel_goal h2. { destruct (has_eq_sat hEqs h2) as [t [ht1 ht2]]. exact (yes (eq_trans (den_det ha ht1) (den_det ht2 hb))). }
  sel_goal h2n. { destruct (has_neq_sat hEqs h2n) as [ta' [tb' [ht1 [ht2 hne]]]]. apply no. intro eq. exact (hne (eq_trans (den_det ht1 ha) (eq_trans eq (den_det hb ht2)))). }
  sel_goal h4. { destruct (and_inv h4) as [hl1 hsf]. pose proof (v_is_leaf_sound hl1 ha) as ->.
    destruct (or_inv hsf) as [hs | hf]; [destruct (v_is_stem_sound hs hb) as [c [-> _]] | destruct (v_is_fork_sound hf hb) as [x [y [-> _]]]];
      apply no; discriminate. }
  sel_goal h5. { destruct (and_inv h5) as [hl1 hsf]. pose proof (v_is_leaf_sound hl1 hb) as ->.
    destruct (or_inv hsf) as [hs | hf]; [destruct (v_is_stem_sound hs ha) as [c [-> _]] | destruct (v_is_fork_sound hf ha) as [x [y [-> _]]]];
      apply no; discriminate. }
  sel_goal h6. { destruct (and_inv h6) as [hs hf]. destruct (v_is_stem_sound hs ha) as [c [-> _]].
    destruct (v_is_fork_sound hf hb) as [x [y [-> _]]]. apply no; discriminate. }
  sel_goal h7. { destruct (and_inv h7) as [hf hs]. destruct (v_is_fork_sound hf ha) as [x [y [-> _]]].
    destruct (v_is_stem_sound hs hb) as [c [-> _]]. apply no; discriminate. }
  sel_goal h8. { destruct (and_inv h8) as [hs1 hs2].
    destruct (v_is_stem_sound hs1 ha) as [ca [-> hca]]. destruct (v_is_stem_sound hs2 hb) as [cb [-> hcb]].
    destruct (hC _ _ _ _ hca hcb) as [hc1 hc2].
    split; [intro H; f_equal; exact (hc1 H) | intros H E; injection E as E'; exact (hc2 H E')]. }
  sel_goal h9; [| exact unk].
  destruct (and_inv h9) as [hf1 hf2].
  destruct (v_is_fork_sound hf1 ha) as [la [ra [-> [hla hra]]]].
  destruct (v_is_fork_sound hf2 hb) as [lb [rb [-> [hlb hrb]]]].
  destruct (hC _ _ _ _ hla hlb) as [hl1 hl2]. destruct (hR _ _ _ _ hra hrb) as [hr1 hr2].
  sel_goal h10. { apply no. intro E. injection E as E1 _. exact (hl2 (tree_eq_inv _ _ h10) E1). }
  sel_goal h11. { apply no. intro E. injection E as _ E2. exact (hr2 (tree_eq_inv _ _ h11) E2). }
  sel_goal h12; [| exact unk].
  destruct (and_inv h12) as [he1 he2].
  apply yes. f_equal; [exact (hl1 (tree_eq_inv _ _ he1)) | exact (hr1 (tree_eq_inv _ _ he2))].
Qed.

Lemma compare_sound {rho : list Tree} {n : nat} {env : Tree} (hE : ListSat rho n env) :
  forall shape {a b ta tb : Tree}, Den rho a ta -> Den rho b tb ->
    (compare_val_m shape env a b = TLeaf -> ta = tb) /\ (compare_val_m shape env a b = N1 -> ta <> tb).
Proof.
  induction shape as [| c IH | l IL r IR]; intros a b ta tb ha hb.
  - pose proof (check_body hE (fun _ _ => N2) (fun _ _ => N2)
      ltac:(intros; split; discriminate) ltac:(intros; split; discriminate) ha hb) as hc.
    unfold checkBody in hc.
    assert (same : forall c, selT c N2 N2 = N2) by (intros []; reflexivity).
    cbn [compare_val_m selT tree_eq_m] in *.
    repeat rewrite same in hc. repeat rewrite same. exact hc.
  - exact (check_body hE (compare_val_m c env) (compare_val_m c env) IH IH ha hb).
  - exact (check_body hE (compare_val_m l env) (compare_val_m r env) IR IL ha hb).
Qed.

Lemma check_eq_sound {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env)
  {a b ta tb : Tree} (ha : Den rho a ta) (hb : Den rho b tb) :
    (check_eq_go_m env a b = TLeaf -> ta = tb) /\ (check_eq_go_m env a b = N1 -> ta <> tb).
Proof.
  unfold check_eq_go_m. sel_goal he.
  - apply tree_eq_inv in he. subst b. split; [intros; exact (den_det ha hb) | discriminate].
  - sel_goal hc; [| exact (compare_sound (es_eqs _ _ _ hE) _ (deep_sound (es_subst _ _ _ hE) ha) (deep_sound (es_subst _ _ _ hE) hb))].
    destruct (and_inv hc) as [ha' hb']. destruct (is_stem_inv ha') as [x ->]. destruct (is_stem_inv hb') as [y ->].
    pose proof (den_conc_inv ha) as ->. pose proof (den_conc_inv hb) as ->.
    split; [discriminate | intros _ e; subst y; exact (he (tree_eq_refl _))].
Qed.

Lemma assume_eq_pair_sound {rho : list Tree} {M : nat} {env a0 b0 t : Tree}
  (hE : EnvSat rho M env) (hda : Den rho a0 t) (hdb : Den rho b0 t) :
  EnvSat rho M (assume_eq_pair_m env a0 b0).
Proof.
  unfold assume_eq_pair_m.
  pose proof (deep_sound (es_subst _ _ _ hE) hda) as hda'.
  pose proof (deep_sound (es_subst _ _ _ hE) hdb) as hdb'.
  fold_subst env.
  generalize dependent (deep_resolve_m (read activeStore Subst env) a0). intros ra hda'.
  generalize dependent (deep_resolve_m (read activeStore Subst env) b0). intros rb hdb'.
  sel_goal hne.
  - exfalso. exact (proj2 (check_eq_sound hE hda' hdb') (tree_eq_inv _ _ hne) eq_refl).
  - sel_goal heq; [exact hE |].
    sel_goal ha.
    + sel_goal hsub; [| exact (envSat_push_eqs hE (LSEq _ _ hda' hdb'))].
      destruct (v_is_sym_inv ha) as [ua ->].
      exact (envSat_push_subst (envSat_push_eqs hE (LSEq _ _ hda' hdb')) (LSSubst _ _ (den_sym_inv hda') hdb')).
    + sel_goal hb; [| exact (envSat_push_eqs hE (LSEq _ _ hda' hdb'))].
      sel_goal hsub; [| exact (envSat_push_eqs hE (LSEq _ _ hda' hdb'))].
      destruct (v_is_sym_inv hb) as [ub ->].
      exact (envSat_push_subst (envSat_push_eqs hE (LSEq _ _ hda' hdb')) (LSSubst _ _ (den_sym_inv hdb') hda')).
Qed.

Lemma env_lookup_memo_sound {rho : list Tree} {n0 n : nat} {full_env : Tree}
  (hFull : EnvSat rho n0 full_env) :
  forall {cur : Tree} (hC : ListSat rho n cur) {f x tf tx u : Tree},
    Den rho f tf -> Den rho x tx ->
    env_lookup_memo_m cur full_env f x = TStem u ->
    exists tu, symAt rho u = Some tu /\ EvalsTo tf tx tu.
Proof.
  intros cur hC.
  induction hC as [| n1 l e0 hl _ IH | n1 k c p B tc tp TB e0 hnk hc hp hB hstep _ IH];
    intros f x tf tx u hf hx hlu; [discriminate hlu | |].
  - cbn [env_lookup_memo_m] in hlu.
    sel_hyp hlu h9 h1; [| exact (IH f x tf tx u hf hx h1)].
    destruct (and_inv h9) as [_ htag].
    sel_hyp h1 hfx hres; [| exact (IH f x tf tx u hf hx hres)].
    destruct (layer_inv9 hl (tree_eq_inv _ _ htag)) as [f0 [x0 [u0 [tf0 [tx0 [tu0 [-> [hf0 [hx0 [hu0 hev]]]]]]]]]].
    simpl in hfx, hres. injection hres as <-.
    assert (efx : tf0 = tf /\ tx0 = tx).
    { destruct (and_inv hfx) as [hf_ok hx_ok]. split.
      - destruct (or_inv hf_ok) as [hfe | hfc].
        + apply tree_eq_inv in hfe; subst f0; exact (den_det hf0 hf).
        + destruct (and_inv hfc) as [_ hfc'].
          exact (proj1 (check_eq_sound hFull hf0 hf) (tree_eq_inv _ _ hfc')).
      - destruct (or_inv hx_ok) as [hxe | hxc].
        + apply tree_eq_inv in hxe; subst x0; exact (den_det hx0 hx).
        + destruct (and_inv hxc) as [_ hxc'].
          exact (proj1 (check_eq_sound hFull hx0 hx) (tree_eq_inv _ _ hxc')). }
    destruct efx as [-> ->]. exists tu0. split; assumption.
  - exact (IH f x tf tx u hf hx hlu).
Qed.

Lemma is_wait_of_sound {rho : list Tree} {h tv T : Tree}
  (hw : is_wait_of_m h tv = TLeaf) (hT : Den rho tv T) :
  exists p, T = TFork (TStem h) (TFork TLeaf p) /\ Den rho (v_right_m (v_right_m tv)) p.
Proof.
  unfold is_wait_of_m in hw.
  destruct (and_inv hw) as [hfk h1].
  destruct (and_inv h1) as [hst h2].
  destruct (and_inv h2) as [heq hk].
  destruct (v_is_fork_sound hfk hT) as [tl [tr [-> [htl htr]]]].
  destruct (v_is_stem_sound hst htl) as [c [-> hc]].
  apply tree_eq_inv in heq. rewrite heq in hc.
  pose proof (den_conc_inv hc) as ->.
  destruct (v_k_shaped_sound hk htr) as [p [-> hp]].
  exists p. split; [reflexivity | exact hp].
Qed.

Lemma Ty_wait_dat_sound {rho : list Tree} {n : nat} {env h tv T : Tree}
  (hE : EnvSat rho n env) (hw : is_wait_of_m h tv = TLeaf) (hT : Den rho tv T) :
  exists p, T = TFork (TStem h) (TFork TLeaf p) /\ Den rho (Ty_wait_dat_m env tv) p.
Proof.
  destruct (is_wait_of_sound hw hT) as [p [-> hp]].
  exists p. split; [reflexivity | exact (resolve_env_sound hE hp)].
Qed.

Lemma Ty_wait_pair_sound {rho : list Tree} {n : nat} {env h tv T p : Tree}
  (hE : EnvSat rho n env) (hw : Ty_wait_pair_m env h tv = TStem p) (hT : Den rho tv T) :
  exists va vf TA TF, p = TFork va vf /\
    T = TFork (TStem h) (TFork TLeaf (TFork TA TF)) /\
    Den rho va TA /\ Den rho vf TF.
Proof.
  unfold Ty_wait_pair_m in hw.
  sel_hyp hw hw1 hw2; [| discriminate hw2].
  destruct (Ty_wait_dat_sound hE hw1 hT) as [pd [-> hpd]].
  sel_hyp hw2 hfk hw3; [| discriminate hw3].
  destruct (v_is_fork_sound hfk hpd) as [TA [TF [-> [hA hF]]]].
  injection hw3 as <-.
  exists (v_left_m (Ty_wait_dat_m env tv)), (v_right_m (Ty_wait_dat_m env tv)), TA, TF.
  repeat split; assumption.
Qed.

Lemma Ty_univ_level_sound {rho : list Tree} {n : nat} {env tv T kv : Tree}
  (hE : EnvSat rho n env) (hu : Ty_univ_level_m env tv = TStem kv) (hT : Den rho tv T) :
  exists k, kv = natToTree k /\ T = tUniv k.
Proof.
  unfold Ty_univ_level_m in hu.
  sel_hyp hu hw hu1; [| discriminate hu1].
  destruct (Ty_wait_dat_sound hE hw hT) as [pd [-> hpd]].
  sel_hyp hu1 hc hu2; [| discriminate hu2].
  destruct (and_inv hc) as [hstem hnat].
  destruct (is_stem_inv hstem) as [dk hdk].
  rewrite hdk in hpd, hnat, hu2. simpl in hnat, hu2.
  pose proof (den_conc_inv hpd) as ->.
  destruct (Nat_inv dk hnat) as [k ->].
  injection hu2 as <-.
  exists k. split; reflexivity.
Qed.

Lemma Ty_is_pred_sound {rho : list Tree} {tv T : Tree}
  (hp : Ty_is_pred_m tv = TLeaf) (hT : Den rho tv T) : IsPredShape T.
Proof.
  unfold Ty_is_pred_m in hp.
  destruct (or_inv hp) as [hl | hrest].
  - rewrite (v_is_leaf_sound hl hT). repeat split; intros ? e; discriminate e.
  - destruct (or_inv hrest) as [hst | hfk_rest].
    + destruct (v_is_stem_sound hst hT) as [? [-> _]]. repeat split; intros ? e; discriminate e.
    + destruct (and_inv hfk_rest) as [hfk hdisj].
      destruct (v_is_fork_sound hfk hT) as [tl [tr [-> [htl htr]]]].
      assert (hne_head : forall hd,
        (forall c, Den rho (v_child_m (v_left_m tv)) c -> tree_eq_m (check_eq_go_m t_empty_env (v_child_m (v_left_m tv)) (TStem hd)) N1 = TLeaf -> c <> hd) ->
        (forall p, TFork tl tr = TFork (TStem hd) (TFork TLeaf p) ->
          (v_is_stem_m (v_left_m tv) = TLeaf -> tree_eq_m (check_eq_go_m t_empty_env (v_child_m (v_left_m tv)) (TStem hd)) N1 = TLeaf) -> False)).
      { intros hd hchk p e hne_h. injection e as el er.
        destruct (or_inv hdisj) as [hll | h1].
        - rewrite (v_is_leaf_sound hll htl) in el. discriminate el.
        - destruct (or_inv h1) as [hlf | h2].
          + destruct (v_is_fork_sound hlf htl) as [? [? [el2 _]]]. rewrite el2 in el. discriminate el.
          + destruct (or_inv h2) as [hnk | h4].
            * exact (v_not_k_sound hnk htr p er).
            * destruct (and_inv h4) as [hst _].
              destruct (v_is_stem_sound hst htl) as [c [ec hc]].
              rewrite ec in el. injection el as ec'.
              exact (hchk c hc (hne_h hst) ec'). }
      repeat split; intros p e;
        refine (hne_head _ (fun c hc hne => proj2 (check_eq_sound (@ESEmpty rho 0) hc (DConc rho _)) (tree_eq_inv _ _ hne)) p e _);
        intro hst;
        destruct (or_inv hdisj) as [hll | h1];
        try (rewrite (v_is_leaf_sound hll htl) in e; discriminate e);
        destruct (or_inv h1) as [hlf | h2];
        try (destruct (v_is_fork_sound hlf htl) as [? [? [el2 _]]]; injection e as el _; rewrite el2 in el; discriminate el);
        destruct (or_inv h2) as [hnk | h4];
        try (injection e as _ er; exfalso; exact (v_not_k_sound hnk htr p er));
        destruct (and_inv h4) as [_ h4a];
        destruct (and_inv h4a) as [hne1 h4b];
        destruct (and_inv h4b) as [hne2 h4c];
        destruct (and_inv h4c) as [hne3 h4d];
        destruct (and_inv h4d) as [hne4 hne5];
        assumption.
Qed.

Definition Assume := Tree -> Tree -> Tree -> Tree.

(* These rules compose in the proof. The exported dispatcher runs the fused case split. *)
Definition assumePair (head tag : Tree) (protect : bool) (go : Assume) : Assume := fun env tv vv =>
  let p := Ty_wait_pair_m env head tv in
  let ab := pair_fst_m p in
  selT (is_stem_m p)
    (let e := (pushFact env (TFork tag (TFork vv (TFork (pair_fst_m ab) (pair_snd_m ab))))) in
     if protect then protect_sym_m e vv else e) (go env tv vv).

Definition assumeEq (go : Assume) : Assume := fun env tv vv =>
  let p := Ty_wait_pair_m env t_Eq_h tv in
  let ab := pair_fst_m p in
  let e := assume_eq_pair_m env (pair_fst_m ab) (pair_snd_m ab) in
  selT (is_stem_m p)
    (selT (v_is_sym_m vv) (pushSubst e (TFork N1 (TFork (pair_snd_m vv) tFalse))) e) (go env tv vv).

Definition assumeAbs (go : Assume) : Assume := fun env tv vv =>
  let facts := read activeStore Facts env in
  selT (v_is_sym_m tv)
    (selT (v_is_sym_m vv)
      (selT (is_stem_m (env_lookup_tagged_m facts N7 tv))
        (protect_sym_m (pushFact env (TFork N8 (TFork (pair_snd_m vv) (pair_snd_m tv)))) vv) env) env)
    (go env tv vv).

Definition assumeUniv (go : Assume) : Assume := fun env tv vv =>
  let k := Ty_univ_level_m env tv in
  selT (is_stem_m k) (protect_sym_m (pushFact env (TFork N7 (TFork vv (pair_fst_m k)))) vv) (go env tv vv).

Definition assumePred : Assume := fun env tv vv =>
  let isConst := fun v => selT (v_k_shaped_m tv) (tree_eq_m (v_right_m tv) v) tFalse in
  selT (Ty_is_pred_m tv)
    (selT (isConst (TStem tFalse)) (TFork TLeaf (pair_snd_m env))
      (selT (isConst tFalse) env (pushPred env (TFork N3 (TFork vv tv))))) env.

Definition assumeLayers : Assume :=
  assumeAbs (assumeEq (assumePair t_Sigma_h N4 false (assumePair t_Pi_h N5 true
    (assumeUniv (assumePair t_W_h N11 false assumePred))))).

Lemma assume_layers_eq : Ty_assume_resolved_m = assumeLayers.
Proof. reflexivity. Qed.

(* Any verified continuation can discharge an unrecognized assumption. *)
Definition SoundAssume (learn : Assume) : Prop :=
  forall rho M env tv vv a T, EnvSat rho M env -> Den rho vv a -> Den rho tv T ->
    BUp (S M) T a -> EnvSat rho M (learn env tv vv).

Lemma protect_sym_sound {rho n e} v (h : EnvSat rho n e) :
  EnvSat rho n (protect_sym_m e v).
Proof.
  unfold protect_sym_m. sel_goal hv; [|exact h].
  exact (envSat_push_eqs h (LSForeign _ _ _ _)).
Qed.

Lemma assume_pred_sound : SoundAssume assumePred.
Proof.
  intros rho M env tv vv a T hE hvv hT hB.
  unfold assumePred.
  sel_goal hps; [| exact hE].
  pose proof (Ty_is_pred_sound hps hT) as hpred.
  pose proof (BUp_upK _ _ _ hB) as hUp. rewrite (tyKind_pred T hpred) in hUp. simpl in hUp.
  sel_goal hk1.
  - destruct (and_inv hk1) as [hk hfls]. destruct (v_k_shaped_sound hk hT) as [w [-> hw]].
    apply tree_eq_inv in hfls. rewrite hfls in hw. pose proof (den_conc_inv hw) as ->.
    exfalso. exact (K_eval_false_absurd hUp).
  - sel_goal hk2; [exact hE |].
    exact (envSat_push_pred hE (LSPred _ _ hvv hT hUp)).
Qed.

Lemma assume_eq_sound {go : Assume} (h : SoundAssume go) :
  SoundAssume (assumeEq go).
Proof.
  intros rho M env tv vv a T hE hvv hT hB.
  unfold assumeEq.
  sel_goal hwe; [| exact (@h _ _ _ _ _ _ _ hE hvv hT hB)].
  destruct (is_stem_inv hwe) as [p hp'].
  destruct (Ty_wait_pair_sound hE hp' hT) as [va [vb [ta [tb [ep [-> [hda hdb]]]]]]].
  rewrite hp', ep. simpl.
  pose proof (BUp_upK _ _ _ hB) as hUp.
  change (UpK (BLo M) (BUp M) (tyKind (tEq ta tb)) a) in hUp.
  rewrite tyKind_eq in hUp. simpl in hUp. destruct hUp as [-> ->].
  pose proof (assume_eq_pair_sound hE hda hdb) as hE1.
  sel_goal hsym2; [| exact hE1].
  destruct (v_is_sym_inv hsym2) as [u ->].
  exact (envSat_push_subst hE1 (LSSubst _ _ (den_sym_inv hvv) (DConc _ _))).
Qed.

Lemma assume_sigma_sound {go : Assume} (h : SoundAssume go) :
  SoundAssume (assumePair t_Sigma_h N4 false go).
Proof.
  intros rho M env tv vv a T hE hvv hT hB.
  unfold assumePair.
  sel_goal hws; [| exact (@h _ _ _ _ _ _ _ hE hvv hT hB)].
  destruct (is_stem_inv hws) as [p hp'].
  destruct (Ty_wait_pair_sound hE hp' hT) as [va [vf [TA [TF [ep [-> [hA hF]]]]]]].
  rewrite hp', ep. simpl.
  pose proof (BUp_upK _ _ _ hB) as hUp.
  change (UpK (BLo M) (BUp M) (tyKind (tSigma TA TF)) a) in hUp.
  rewrite tyKind_sigma in hUp. simpl in hUp.
  exact (envSat_push_facts hE (LSSigma _ _ hvv hA hF hUp)).
Qed.

Lemma assume_pi_sound {go : Assume} (h : SoundAssume go) :
  SoundAssume (assumePair t_Pi_h N5 true go).
Proof.
  intros rho M env tv vv a T hE hvv hT hB.
  unfold assumePair.
  sel_goal hwp; [| exact (@h _ _ _ _ _ _ _ hE hvv hT hB)].
  destruct (is_stem_inv hwp) as [p hp'].
  destruct (Ty_wait_pair_sound hE hp' hT) as [va [vf [TA [TF [ep [-> [hA hF]]]]]]].
  rewrite hp', ep. simpl.
  pose proof (BUp_upK _ _ _ hB) as hUp.
  change (UpK (BLo M) (BUp M) (tyKind (tPi TA TF)) a) in hUp.
  rewrite tyKind_pi in hUp. simpl in hUp.
  apply protect_sym_sound. exact (envSat_push_facts hE (LSPi _ _ hvv hA hF hUp)).
Qed.

Lemma assume_abs_sound {go : Assume} (h : SoundAssume go) :
  SoundAssume (assumeAbs go).
Proof.
  intros rho M env tv vv a T hE hvv hT hB.
  unfold assumeAbs.
  sel_goal hsym.
  - destruct (v_is_sym_inv hsym) as [X ->].
    sel_goal hsym2; [| exact hE].
    destruct (v_is_sym_inv hsym2) as [u ->].
    sel_goal hlu; [| exact hE].
    apply protect_sym_sound. exact (envSat_push_facts hE (LSAbs _ _ (den_sym_inv hvv) (den_sym_inv hT) (BUp_le M (S M) (le_S _ _ (le_n M)) _ _ hB))).
  - exact (@h _ _ _ _ _ _ _ hE hvv hT hB).
Qed.

Lemma assume_univ_sound {go : Assume} (h : SoundAssume go) :
  SoundAssume (assumeUniv go).
Proof.
  intros rho M env tv vv a T hE hvv hT hB.
  unfold assumeUniv.
  sel_goal hwu; [| exact (@h _ _ _ _ _ _ _ hE hvv hT hB)].
    destruct (is_stem_inv hwu) as [kv hkv].
    destruct (Ty_univ_level_sound hE hkv hT) as [k [-> ->]].
    rewrite hkv. simpl.
    pose proof (BUp_upK _ _ _ hB) as hUp.
    change (UpK (BLo M) (BUp M) (tyKind (tUniv k)) a) in hUp.
    rewrite tyKind_univ in hUp.
    apply protect_sym_sound. exact (envSat_push_facts hE (LSUniv _ _ hvv hUp)).
Qed.

Lemma assume_w_sound {go : Assume} (h : SoundAssume go) :
  SoundAssume (assumePair t_W_h N11 false go).
Proof.
  intros rho M env tv vv a T hE hvv hT hB.
  unfold assumePair.
  sel_goal hww; [| exact (@h _ _ _ _ _ _ _ hE hvv hT hB)].
  destruct (is_stem_inv hww) as [p hp'].
  destruct (Ty_wait_pair_sound hE hp' hT) as [va [vb [TA [TB [ep [-> [hA hB']]]]]]].
  rewrite hp', ep. simpl.
  pose proof (BUp_upK _ _ _ hB) as hUp.
  change (UpK (BLo M) (BUp M) (tyKind (tW TA TB)) a) in hUp.
  rewrite tyKind_w in hUp. simpl in hUp.
  exact (envSat_push_facts hE (LSW _ _ hvv hA hB' hUp)).
Qed.

Lemma assume_resolved_sound : SoundAssume Ty_assume_resolved_m.
Proof.
  rewrite assume_layers_eq.
  exact (assume_abs_sound (assume_eq_sound (assume_sigma_sound (assume_pi_sound
    (assume_univ_sound (assume_w_sound assume_pred_sound)))))).
Qed.

Lemma Ty_assume_val_sound {rho : list Tree} {M : nat} {env tv vv a T : Tree}
  (hE : EnvSat rho M env) (hvv : Den rho vv a) (hT : Den rho tv T)
  (hB : BUp (S M) T a) : EnvSat rho M (Ty_assume_val_m env tv vv).
Proof.
  unfold Ty_assume_val_m.
  sel_goal hp; [exact hE |].
  exact (@assume_resolved_sound _ _ _ _ _ _ _ hE hvv (resolve_env_sound hE hT) hB).
Qed.

Lemma Ty_assume_sound {rho : list Tree} {M : nat} {env tv u a T : Tree}
  (hE : EnvSat rho M env) (hu : symAt rho u = Some a) (hT : Den rho tv T)
  (hB : BUp (S M) T a) : EnvSat rho M (Ty_assume_m env tv u).
Proof. exact (Ty_assume_val_sound hE (DSym _ hu) hT hB). Qed.

(* ================================================================ *)
(* Machine Stepping, Cut, Fixpoint, Stuck Learning, `v_wf`          *)
(* ================================================================ *)

Lemma reaches_evals_inv {f x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun f x fs) r) : exists y, EvalsTo f x y /\ Reaches (mDeliver y fs) r.
Proof. exact (proj1 (reaches_append_iff (mStart f x) fs r) h). Qed.

Lemma Ty_assume_verified_sound {rho : list Tree} {M : nat} {env T_v val_v : Tree}
  (hE : EnvSat rho M env) (hB : BUp (S M) T_v val_v) :
  EnvSat rho M (Ty_assume_verified_m env T_v val_v).
Proof.
  exact (Ty_assume_val_sound hE (DConc rho val_v) (DConc rho T_v) hB).
Qed.

Lemma fix_sig_stem : exists c0, t_fix_sig = TStem c0.
Proof. eexists. reflexivity. Qed.

Lemma tEq_eval_true_inv {a b v : Tree} (h : EvalsTo (tEq a b) v tTrue) :
  v = TLeaf /\ a = b.
Proof.
  pose proof (evals_S (Eq_h_l1 v) (evals_K _ _) (Eq_h_l2 v (TFork a b))) as hEq.
  pose proof (evalsTo_det _ _ _ _ hEq h) as heq.
  unfold Eq_h_m in heq. simpl in heq.
  destruct (and_inv heq) as [hl he].
  split; [exact hl | exact (tree_eq_inv _ _ (proj1 (and_inv he)))].
Qed.

Lemma m_step_core_sim {rho : list Tree} {f x st tf tx : Tree} {fs : list Frame}
  (hf : Den rho f tf) (hx : Den rho x tx) (hst : DenStack rho st fs) :
  Sim rho (m_step_core_m f x st) (MRun tf tx fs).
Proof.
  unfold m_step_core_m, m_step_core_go_m.
  sel_goal hlf.
  - rewrite (v_is_leaf_sound hlf hf).
    refine (sim_trans (sim_deliver hst (den_v_stem hx)) _).
    intros r h. exact (reaches_run_leaf h).
  - sel_goal hstf.
    + destruct (v_is_stem_sound hstf hf) as [c [-> hc]].
      refine (sim_trans (sim_deliver hst (den_v_fork hc hx)) _).
      intros r h. exact (reaches_run_stem h).
    + sel_goal hfkf; [| exact (sim_den (DMStuck _ hf hx hst))].
      destruct (v_is_fork_sound hfkf hf) as [a [b [-> [ha hb]]]].
      sel_goal hla.
      * rewrite (v_is_leaf_sound hla ha).
        refine (sim_trans (sim_deliver hst hb) _).
        intros r h. apply reaches_run_fork. exact h.
      * sel_goal hsta.
        -- destruct (v_is_stem_sound hsta ha) as [c [-> hc]].
           exact (sim_s_mach hc hb hx hst).
        -- sel_goal hfka; [| exact (sim_den (DMStuck _ hf hx hst))].
           destruct (v_is_fork_sound hfka ha) as [al [ar [-> [hal har]]]].
           sel_goal hlx.
           ++ rewrite (v_is_leaf_sound hlx hx).
              refine (sim_trans (sim_deliver hst hal) _).
              intros r h. apply reaches_run_fork. exact h.
           ++ sel_goal hstx.
              ** destruct (v_is_stem_sound hstx hx) as [xc [-> hxc]].
                 exists (MRun ar xc fs). split; [exact (DMRun _ har hxc hst) | intros r h; apply reaches_run_fork; exact h].
              ** sel_goal hfkx; [| exact (sim_den (DMStuck _ hf hx hst))].
                 destruct (v_is_fork_sound hfkx hx) as [xl [xr [-> [hxl hxr]]]].
                 exists (MRun b xl (FTo xr :: fs)).
                 split; [exact (DMRun _ hb hxl (DSTo _ hxr hst)) | intros r h; apply reaches_run_fork; exact h].
Qed.

Lemma m_step_core_inv {rho : list Tree} {f x st tf tx : Tree} {fs : list Frame}
  (hf : Den rho f tf) (hx : Den rho x tx) (hst : DenStack rho st fs)
  (hr : Reaches (MRun tf tx fs) tTrue) :
  InvSim rho (m_step_core_go_m TLeaf f x st).
Proof.
  unfold m_step_core_go_m.
  sel_goal hlf.
  - rewrite (v_is_leaf_sound hlf hf) in hr.
    exact (inv_deliver hst (den_v_stem hx) (reaches_run_leaf_inv hr)).
  - sel_goal hstf.
    + destruct (v_is_stem_sound hstf hf) as [c [-> hc]].
      exact (inv_deliver hst (den_v_fork hc hx) (reaches_run_stem_inv hr)).
    + sel_goal hfkf; [| right; exists (MRun tf tx fs); split; [exact (DMStuck _ hf hx hst) | exact hr]].
      destruct (v_is_fork_sound hfkf hf) as [a [b [-> [ha hb]]]].
      sel_goal hla.
      * rewrite (v_is_leaf_sound hla ha) in hr.
        exact (inv_deliver hst hb (reaches_run_fork_inv hr)).
      * sel_goal hsta.
        -- destruct (v_is_stem_sound hsta ha) as [c [-> hc]].
           exact (inv_s_mach hc hb hx hst hr).
        -- sel_goal hfka; [| right; exists (MRun (TFork a b) tx fs); split; [exact (DMStuck _ hf hx hst) | exact hr]].
           destruct (v_is_fork_sound hfka ha) as [al [ar [-> [hal har]]]].
           sel_goal hlx.
           ++ rewrite (v_is_leaf_sound hlx hx) in hr.
              exact (inv_deliver hst hal (reaches_run_fork_inv hr)).
           ++ sel_goal hstx.
              ** destruct (v_is_stem_sound hstx hx) as [xc [-> hxc]].
                 right. exists (MRun ar xc fs). split; [exact (DMRun _ har hxc hst) | exact (reaches_run_fork_inv hr)].
              ** sel_goal hfkx; [| right; exists (MRun (TFork (TFork al ar) b) tx fs); split; [exact (DMStuck _ hf hx hst) | exact hr]].
                 destruct (v_is_fork_sound hfkx hx) as [xl [xr [-> [hxl hxr]]]].
                 right. exists (MRun b xl (FTo xr :: fs)).
                 split; [exact (DMRun _ hb hxl (DSTo _ hxr hst)) | exact (reaches_run_fork_inv hr)].
Qed.

Lemma m_step_env_sim {rho : list Tree} {n : nat} {env m : Tree} {M : Machine}
  (hE : EnvSat rho n env) (hS : Sim rho m M) :
  Sim rho (m_step_env_m env (TStem TLeaf) m) M.
Proof.
  destruct hS as [M' [hdm hreach]].
  unfold m_step_env_m.
  destruct hdm as [v t hv | f x st tf tx fs hf hx hst | f x st tf tx fs hf hx hst];
    [exact (ex_intro _ (MDone t) (conj (DMDone _ hv) hreach)) | |
     exact (ex_intro _ (MRun tf tx fs) (conj (DMStuck _ hf hx hst) hreach))].
  assert (hrun : v_is_fork_v_m (TFork N1 (TFork f (TFork x st))) = TLeaf) by reflexivity.
  assert (hp1 : pair_fst_m (pair_snd_m (TFork N1 (TFork f (TFork x st)))) = f) by reflexivity.
  assert (hp2 : pair_fst_m (pair_snd_m (pair_snd_m (TFork N1 (TFork f (TFork x st))))) = x) by reflexivity.
  assert (hp3 : pair_snd_m (pair_snd_m (pair_snd_m (TFork N1 (TFork f (TFork x st))))) = st) by reflexivity.
  rewrite hrun, hp1, hp2, hp3. cbn [selT].
  pose proof (resolve_env_sound hE hf) as hf'.
  pose proof (resolve_env_sound hE hx) as hx'.
  fold_subst env.
  generalize dependent (resolve_head_m (read activeStore Subst env) f). intros f' hf'.
  generalize dependent (resolve_head_m (read activeStore Subst env) x). intros x' hx'.
  sel_goal hm.
  - destruct (is_stem_inv hm) as [u hu].
    destruct (env_lookup_memo_sound hE (es_memo _ _ _ hE) hf' hx' hu) as [tu [hsu hev]].
    rewrite hu. simpl.
    refine (sim_trans (sim_deliver hst (DSym _ hsu)) _).
    intros r h. exact (hreach r (reaches_of_evalsTo _ _ _ _ _ hev h)).
  - sel_goal hpr.
    + destruct (has_pair_sat (es_pred _ _ _ hE) hpr ltac:(discriminate)) as [l [hl [ht [hk1 hk2]]]].
      destruct (layer_inv3 hl ht) as [k0 [P0 [t0 [tP0 [-> [hk0 [hP0 hev]]]]]]].
      simpl in hk1, hk2. subst k0 P0.
      rewrite (den_det hx' hk0), (den_det hf' hP0) in hreach.
      refine (sim_trans (sim_deliver hst (DConc _ _)) _).
      intros r h. exact (hreach r (reaches_of_evalsTo _ _ _ _ _ hev h)).
    + sel_goal hlf.
      * rewrite (v_is_leaf_sound hlf hf') in hreach.
        refine (sim_trans (sim_deliver hst (den_v_stem hx')) _).
        intros r hr. exact (hreach r (reaches_run_leaf hr)).
      * sel_goal hst0.
        -- destruct (v_is_stem_sound hst0 hf') as [c [-> hc]].
           refine (sim_trans (sim_deliver hst (den_v_fork hc hx')) _).
           intros r hr. exact (hreach r (reaches_run_stem hr)).
        -- sel_goal hk0.
           ++ destruct (v_k_shaped_sound hk0 hf') as [w [-> hw]].
              refine (sim_trans (sim_deliver hst hw) _).
              intros r hr. apply hreach. apply reaches_run_fork. exact hr.
           ++ sel_goal hid.
              ** apply tree_eq_inv in hid. rewrite hid in hf'. pose proof (den_conc_inv hf') as ->.
                 refine (sim_trans (sim_deliver hst hx') _).
                 intros r h. exact (hreach r (reaches_of_evalsTo _ _ _ _ _ (evals_I tx) h)).
              ** sel_goal hteq.
                     +++ apply tree_eq_inv in hteq. rewrite hteq in hf'. pose proof (den_conc_inv hf') as ->.
                         refine (sim_trans (sim_deliver hst (DCall _ (DConc _ _) hx' (tree_eq_l1 tx))) _).
                         intros r hr. exact (hreach r (reaches_of_evalsTo _ _ _ _ _ (tree_eq_l1 tx) hr)).
                     +++ sel_goal hteq2.
                         *** destruct (is_stem_inv hteq2) as [lhs hlhs].
                             destruct (v_teq_lhs_sound hlhs hf') as [tb [hfb ->]].
                             rewrite hlhs. simpl.
                             sel_goal heq1.
                             ---- pose proof (proj1 (check_eq_sound hE hfb hx') (tree_eq_inv _ _ heq1)) as ->.
                                  refine (sim_trans (sim_deliver hst (DConc _ _)) _).
                                  intros r hr. refine (hreach r (reaches_of_evalsTo _ _ _ _ _ _ hr)).
                                  rewrite <- (tree_eq_refl tx). exact (tree_eq_l2 tx tx).
                             ---- sel_goal heq2.
                                  ++++ pose proof (proj2 (check_eq_sound hE hfb hx') (tree_eq_inv _ _ heq2)) as hne.
                                       refine (sim_trans (sim_deliver hst (DConc _ _)) _).
                                       intros r hr. refine (hreach r (reaches_of_evalsTo _ _ _ _ _ _ hr)).
                                       rewrite <- (tree_eq_ne hne). exact (tree_eq_l2 tb tx).
                                  ++++ exact (ex_intro _ (MRun (tree_eq_c1 tb) tx fs) (conj (DMStuck _ hf' hx' hst) hreach)).
                         *** exact (sim_trans (m_step_core_sim hf' hx' hst) hreach).
Qed.

Lemma m_step_env_inv {rho : list Tree} {n : nat} {env m : Tree}
  (hE : EnvSat rho n env) (hI : InvSim rho m) :
  InvSim rho (m_step_env_m env TLeaf m).
Proof.
  destruct hI as [-> | [M' [hdm hreach]]]; [left; reflexivity |].
  unfold m_step_env_m.
  destruct hdm as [v t hv | f x st tf tx fs hf hx hst | f x st tf tx fs hf hx hst];
    [right; exact (ex_intro _ (MDone t) (conj (DMDone _ hv) hreach)) | |
     right; exact (ex_intro _ (MRun tf tx fs) (conj (DMStuck _ hf hx hst) hreach))].
  assert (hrun : v_is_fork_v_m (TFork N1 (TFork f (TFork x st))) = TLeaf) by reflexivity.
  assert (hp1 : pair_fst_m (pair_snd_m (TFork N1 (TFork f (TFork x st)))) = f) by reflexivity.
  assert (hp2 : pair_fst_m (pair_snd_m (pair_snd_m (TFork N1 (TFork f (TFork x st))))) = x) by reflexivity.
  assert (hp3 : pair_snd_m (pair_snd_m (pair_snd_m (TFork N1 (TFork f (TFork x st))))) = st) by reflexivity.
  rewrite hrun, hp1, hp2, hp3. cbn [selT].
  pose proof (resolve_env_sound hE hf) as hf'.
  pose proof (resolve_env_sound hE hx) as hx'.
  fold_subst env.
  generalize dependent (resolve_head_m (read activeStore Subst env) f). intros f' hf'.
  generalize dependent (resolve_head_m (read activeStore Subst env) x). intros x' hx'.
  sel_goal hm.
  - destruct (is_stem_inv hm) as [u hu].
    destruct (env_lookup_memo_sound hE (es_memo _ _ _ hE) hf' hx' hu) as [tu [hsu hev]].
    rewrite hu. simpl.
    destruct (reaches_evals_inv hreach) as [y [hy hd]].
    pose proof (evalsTo_det _ _ _ _ hy hev) as ->.
    exact (inv_deliver hst (DSym _ hsu) hd).
  - sel_goal hpr.
    + destruct (has_pair_sat (es_pred _ _ _ hE) hpr ltac:(discriminate)) as [l [hl [ht [hk1 hk2]]]].
      destruct (layer_inv3 hl ht) as [k0 [P0 [t0 [tP0 [-> [hk0 [hP0 hev]]]]]]].
      simpl in hk1, hk2. subst k0 P0.
      rewrite (den_det hx' hk0), (den_det hf' hP0) in hreach.
      destruct (reaches_evals_inv hreach) as [y [hy hd]].
      pose proof (evalsTo_det _ _ _ _ hy hev) as ->.
      exact (inv_deliver hst (DConc _ _) hd).
    + sel_goal hlf.
      * rewrite (v_is_leaf_sound hlf hf') in hreach.
        exact (inv_deliver hst (den_v_stem hx') (reaches_run_leaf_inv hreach)).
      * sel_goal hst0.
        -- destruct (v_is_stem_sound hst0 hf') as [c [-> hc]].
           exact (inv_deliver hst (den_v_fork hc hx') (reaches_run_stem_inv hreach)).
        -- sel_goal hk0.
           ++ destruct (v_k_shaped_sound hk0 hf') as [w [-> hw]].
              exact (inv_deliver hst hw (reaches_run_fork_inv hreach)).
           ++ sel_goal hid.
              ** apply tree_eq_inv in hid. rewrite hid in hf'. pose proof (den_conc_inv hf') as ->.
                 destruct (reaches_evals_inv hreach) as [y [hy hd]].
                 pose proof (evalsTo_det _ _ _ _ hy (evals_I tx)) as ->.
                 exact (inv_deliver hst hx' hd).
              ** sel_goal hteq.
                     +++ apply tree_eq_inv in hteq. rewrite hteq in hf'. pose proof (den_conc_inv hf') as ->.
                         destruct (reaches_evals_inv hreach) as [y [hy hd]].
                         pose proof (evalsTo_det _ _ _ _ hy (tree_eq_l1 tx)) as ->.
                         exact (inv_deliver hst (DCall _ (DConc _ _) hx' (tree_eq_l1 tx)) hd).
                     +++ sel_goal hteq2.
                         *** destruct (is_stem_inv hteq2) as [lhs hlhs].
                             destruct (v_teq_lhs_sound hlhs hf') as [tb [hfb ->]].
                             rewrite hlhs. simpl.
                             sel_goal heq1.
                             ---- pose proof (proj1 (check_eq_sound hE hfb hx') (tree_eq_inv _ _ heq1)) as ->.
                                  destruct (reaches_evals_inv hreach) as [y [hy hd]].
                                  pose proof (evalsTo_det _ _ _ _ hy (tree_eq_l2 tx tx)) as ->.
                                  rewrite tree_eq_refl in hd. exact (inv_deliver hst (DConc _ _) hd).
                             ---- sel_goal heq2.
                                  ++++ pose proof (proj2 (check_eq_sound hE hfb hx') (tree_eq_inv _ _ heq2)) as hne.
                                       destruct (reaches_evals_inv hreach) as [y [hy hd]].
                                       pose proof (evalsTo_det _ _ _ _ hy (tree_eq_l2 tb tx)) as ->.
                                       rewrite (tree_eq_ne hne) in hd. exact (inv_deliver hst (DConc _ _) hd).
                                  ++++ right. exact (ex_intro _ (MRun (tree_eq_c1 tb) tx fs) (conj (DMStuck _ hf' hx' hst) hreach)).
                         *** sel_goal hfix; [right; exact (ex_intro _ (MRun tf tx fs) (conj (DMStuck _ hf' hx' hst) hreach)) |].
                             exact (m_step_core_inv hf' hx' hst hreach).
Qed.

Lemma m_steps_env_sim {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env) :
  forall (steps : Tree) {m : Tree} {M : Machine},
    Sim rho m M -> Sim rho (m_steps_env_m env (TStem TLeaf) steps m) M.
Proof.
  unfold m_steps_env_m.
  intro steps.
  induction steps as [| s IHs | a _ s IHs]; intros m M hS; [exact hS | |].
  - change (Sim rho (selT (tree_eq_m (pair_fst_m m) N1)
      (m_steps_env_go_m s env (TStem TLeaf) (m_step_env_m env (TStem TLeaf) m)) m) M).
    sel_goal hc; [exact (IHs _ _ (m_step_env_sim hE hS)) | exact hS].
  - change (Sim rho (selT (tree_eq_m (pair_fst_m m) N1)
      (m_steps_env_go_m s env (TStem TLeaf) (m_step_env_m env (TStem TLeaf) m)) m) M).
    sel_goal hc; [exact (IHs _ _ (m_step_env_sim hE hS)) | exact hS].
Qed.

Lemma m_steps_env_inv {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env) :
  forall (steps : Tree) {m : Tree},
    InvSim rho m -> InvSim rho (m_steps_env_m env TLeaf steps m).
Proof.
  unfold m_steps_env_m.
  intro steps.
  induction steps as [| s IHs | a _ s IHs]; intros m hI; [exact hI | |].
  - change (InvSim rho (selT (tree_eq_m (pair_fst_m m) N1)
      (m_steps_env_go_m s env TLeaf (m_step_env_m env TLeaf m)) m)).
    sel_goal hc; [exact (IHs _ (m_step_env_inv hE hI)) | exact hI].
  - change (InvSim rho (selT (tree_eq_m (pair_fst_m m) N1)
      (m_steps_env_go_m s env TLeaf (m_step_env_m env TLeaf m)) m)).
    sel_goal hc; [exact (IHs _ (m_step_env_inv hE hI)) | exact hI].
Qed.

Lemma m_resume_sim {rho : list Tree} {m : Tree} {M : Machine} (hS : Sim rho m M) :
  Sim rho (m_resume_m m) M.
Proof.
  destruct hS as [M' [hdm hreach]]. unfold m_resume_m.
  destruct hdm as [v t hv | f x st tf tx fs hf hx hst | f x st tf tx fs hf hx hst];
    [exact (ex_intro _ (MDone t) (conj (DMDone _ hv) hreach)) |
     exact (ex_intro _ (MRun tf tx fs) (conj (DMRun _ hf hx hst) hreach)) |
     exact (ex_intro _ (MRun tf tx fs) (conj (DMRun _ hf hx hst) hreach))].
Qed.

Lemma eval_mach_sim {rho : list Tree} {n : nat} {env steps m0 v : Tree} {M : Machine}
  (hE : EnvSat rho n env) (hS : Sim rho m0 M)
  (hev : eval_mach_m env steps m0 = TStem v) :
  exists t, Reaches M t /\ Den rho v t.
Proof.
  unfold eval_mach_m in hev.
  pose proof (m_steps_env_sim hE steps (m_resume_sim hS)) as hS1.
  generalize dependent (m_steps_env_m env (TStem TLeaf) steps (m_resume_m m0)).
  intros m hev hS1.
  destruct hS1 as [M' [hdm hreach]].
  destruct hdm as [vv t hv | |]; try discriminate hev.
  simpl in hev. injection hev as <-.
  exists t. split; [exact (hreach t (reaches_done t)) | exact (resolve_env_sound hE hv)].
Qed.

Lemma eval_goal_sim {rho : list Tree} {n : nat} {env goal steps p : Tree} {M_T M_v : Machine}
  (hE : EnvSat rho n env) (hST : Sim rho (pair_fst_m goal) M_T) (hSv : Sim rho (pair_snd_m goal) M_v)
  (he : eval_goal_m env goal steps = TStem p) :
  exists tv vv T t, p = TFork tv vv /\
    Reaches M_T T /\ Den rho tv T /\ Reaches M_v t /\ Den rho vv t.
Proof.
  unfold eval_goal_m in he.
  sel_hyp he h1 h2; [| discriminate h2].
  destruct (is_stem_inv h1) as [tv htv].
  sel_hyp h2 h3 h4; [| discriminate h4].
  destruct (is_stem_inv h3) as [vv hvv].
  rewrite htv, hvv in h4. simpl in h4.
  destruct (eval_mach_sim hE hST htv) as [T [hRT hDT]].
  destruct (eval_mach_sim hE hSv hvv) as [t [hRt hDt]].
  injection h4 as <-.
  exists tv, vv, T, t. repeat split; assumption.
Qed.

Lemma unfold_fix_app_sim {rho : list Tree} {f x tf tx : Tree}
  (hf : Den rho f tf) (hx : Den rho x tx) :
  Sim rho (unfold_fix_app_m f x) (MRun tf tx nil).
Proof.
  unfold unfold_fix_app_m.
  sel_goal hfix; [| exact (sim_den (DMRun _ hf hx (DSNil _)))].
  unfold is_fix_val_m in hfix.
  destruct (and_inv hfix) as [hfk hl].
  destruct (v_is_fork_sound hfk hf) as [a [b [-> [ha hb]]]].
  apply tree_eq_inv in hl. rewrite hl in ha. pose proof (den_conc_inv ha) as ->.
  destruct fix_sig_stem as [c0 hc0].
  rewrite hc0 in *.
  assert (hc : Den rho (v_child_m (v_left_m f)) c0).
  { rewrite hl. exact (DConc _ c0). }
  exact (sim_s_mach hc hb hx (DSNil _)).
Qed.

Lemma learn_stuck_sound {rho : list Tree} {M : nat} {env q w tq tw : Tree}
  (hE : EnvSat rho M env) (hq : Den rho q tq) (hw : Den rho w tw) (hev : EvalsTo tq tw tTrue) :
  EnvSat rho M (learn_stuck_m env q w).
Proof.
  unfold learn_stuck_m. sel_goal hteq.
  - destruct (is_stem_inv hteq) as [lhs hlhs].
    destruct (v_teq_lhs_sound hlhs hq) as [tb [hfb ->]].
    rewrite hlhs. simpl.
    pose proof (evalsTo_det _ _ _ _ hev (tree_eq_l2 tb tw)) as htr.
    pose proof (tree_eq_inv _ _ (eq_sym htr)) as ->.
    exact (assume_eq_pair_sound hE hfb hw).
  - sel_goal hsym; [| exact hE].
    destruct (v_is_sym_inv hsym) as [u ->].
    exact (envSat_push_pred hE (LSPred _ _ hw hq hev)).
Qed.

Lemma Nat_natToTree : forall n : nat, Nat_m (natToTree n) = TLeaf.
Proof. induction n as [| n IH]; [reflexivity | exact IH]. Qed.

Lemma symAt_nat_lt : forall (rho : list Tree) (u : Tree),
  Nat_m u = TLeaf -> nat_lt_m u (lenT rho) = TLeaf -> exists t, symAt rho u = Some t.
Proof.
  induction rho as [| a r IH]; intros u hnat hlt.
  - destruct (Nat_inv u hnat) as [k ->].
    destruct k; discriminate hlt.
  - destruct (Nat_inv u hnat) as [k ->].
    destruct k as [| k].
    + exists a. reflexivity.
    + exact (IH (natToTree k) (Nat_natToTree k) hlt).
Qed.

Lemma v_wf_body {rho : list Tree} (W R : Tree -> Tree)
  (hR : forall v : Tree, R v = TLeaf -> exists t, Den rho v t)
  (hW : forall v : Tree, W v = TLeaf -> exists t, Den rho v t) (v : Tree)
  (h : selT (is_stem_m v) TLeaf
      (selT (v_is_stem_v_m v) (W (pair_snd_m v))
      (selT (v_is_fork_v_m v)
        (selT (is_fork_m (pair_snd_m v))
          (selT (W (pair_fst_m (pair_snd_m v))) (R (pair_snd_m (pair_snd_m v))) (TStem TLeaf))
          (TStem TLeaf))
      (selT (v_is_sym_m v) (selT (Nat_m (pair_snd_m v)) (nat_lt_m (pair_snd_m v) (lenT rho)) (TStem TLeaf))
      (selT (v_is_call_m v)
        (selT (is_fork_m (pair_snd_m v))
          (selT (tree_eq_m (pair_fst_m (pair_snd_m v)) (TStem t_tree_eq)) (R (pair_snd_m (pair_snd_m v))) (TStem TLeaf))
          (TStem TLeaf))
        (TStem TLeaf))))) = TLeaf) : exists t, Den rho v t.
Proof.
  destruct (or_inv h) as [hc | h1].
  - destruct (is_stem_inv hc) as [x ->]. exists x. exact (DConc _ x).
  - sel_hyp h1 hstv h2.
    + destruct (v_is_stem_v_inv hstv) as [c ->]. simpl in h2.
      destruct (hW c h2) as [t ht]. exists (TStem t). exact (DStem _ ht).
    + sel_hyp h2 hfk h3.
      * destruct (v_is_fork_v_inv hfk) as [p ->]. simpl in h3.
        sel_hyp h3 hpfk h4; [| discriminate h4].
        destruct (is_fork_inv hpfk) as [x1 [x2 ->]]. simpl in h4.
        destruct (and_inv h4) as [ha hb].
        destruct (hW x1 ha) as [ta hta]. destruct (hR x2 hb) as [tb htb].
        exists (TFork ta tb). exact (DFork _ hta htb).
      * sel_hyp h3 hsym h4.
        -- destruct (v_is_sym_inv hsym) as [u ->]. simpl in h4.
           destruct (and_inv h4) as [hnat hlt].
           destruct (symAt_nat_lt rho u hnat hlt) as [t ht]. exists t. exact (DSym _ ht).
        -- sel_hyp h4 hcall h5; [| discriminate h5].
           destruct (v_is_call_inv hcall) as [p ->]. simpl in h5.
           sel_hyp h5 hpfk h6; [| discriminate h6].
           destruct (is_fork_inv hpfk) as [f [a ->]]. simpl in h6.
           destruct (and_inv h6) as [hteq ha].
           pose proof (tree_eq_inv _ _ hteq) as ->.
           destruct (hR a ha) as [ta hta].
           exists (tree_eq_c1 ta). exact (DCall _ (DConc _ t_tree_eq) hta (tree_eq_l1 ta)).
Qed.

Lemma wf_shape_den {rho : list Tree} : forall (shape v : Tree),
  wf_shape_m shape (lenT rho) v = TLeaf -> exists t, Den rho v t.
Proof.
  induction shape as [| c IH | l IL r IR]; intros v h.
  - sel_hyp h hc ht; [| discriminate]. destruct (is_stem_inv hc) as [x ->]. exists x. exact (DConc _ x).
  - exact (v_wf_body (wf_shape_m c (lenT rho)) (wf_shape_m c (lenT rho)) IH IH v h).
  - exact (v_wf_body (wf_shape_m l (lenT rho)) (wf_shape_m r (lenT rho)) IR IL v h).
Qed.

Lemma v_wf_den {rho : list Tree} {v : Tree} (h : v_wf_m (lenT rho) v = TLeaf) : exists t, Den rho v t.
Proof. exact (wf_shape_den _ _ h). Qed.

Lemma sigma_then_leaf_inv {tfam tv1 tv2 y : Tree}
  (hy : EvalsTo (TFork (TStem t_sigma_then_h) (TFork TLeaf (TFork tfam (TFork tv1 tv2)))) TLeaf y) :
  exists f1, EvalsTo tfam tv1 f1 /\ EvalsTo f1 tv2 y.
Proof.
  unfold EvalsTo, mStart in hy.
  rewrite reaches_iff_step in hy. cbn [mStep] in hy.
  destruct (reaches_evals_inv hy) as [h0 [hh0 hd1]].
  rewrite (evalsTo_det _ _ _ _ hh0 (sigma_then_h_l1 TLeaf)) in hd1.
  unfold sigma_then_h_m in hd1. cbn [triT mDeliver] in hd1.
  rewrite reaches_iff_step in hd1. cbn [mStep] in hd1.
  destruct (reaches_evals_inv hd1) as [g0 [hg0 hd3]].
  rewrite (evalsTo_det _ _ _ _ hg0 (evals_stem _ _)) in hd3.
  cbn [mDeliver] in hd3.
  rewrite reaches_iff_step in hd3. cbn [mStep] in hd3.
  destruct (reaches_evals_inv hd3) as [f1 [hf1 hd4]].
  cbn [mDeliver] in hd4.
  exists f1. split; assumption.
Qed.

Lemma sigma_then_nonleaf {p r y : Tree} (hr : r <> TLeaf)
  (hy : EvalsTo (TFork (TStem t_sigma_then_h) (TFork TLeaf p)) r y) :
  y <> TLeaf.
Proof.
  pose proof (sigma_then_h_l1 r) as h1.
  destruct r as [| rc | xu xw].
  - exfalso. exact (hr eq_refl).
  - pose proof (evalsTo_det _ _ _ _ hy (evals_S h1 (evals_K p _) (evals_K _ _))) as ->.
    discriminate.
  - unfold sigma_then_h_m in h1. cbn [triT] in h1.
    destruct (selT (is_fork_m xu) (is_leaf_m (pair_fst_m xu)) (TStem TLeaf)) eqn:hc; cbn [selT] in h1.
    + assert (hev : exists a b, EvalsTo (TFork (TStem t_sigma_then_h) (TFork TLeaf p)) (TFork xu xw) (TFork a b)).
      { eexists _, _.
        exact (evals_S h1 (evals_K p _)
          (evals_S (evals_K _ _)
            (evals_S (evals_K _ _) (evals_stem _ _)
              (evals_S (evals_K _ _) (evals_stem _ _) (evals_stem _ _)))
            (evals_stem _ _))). }
      destruct hev as [a [b hev]].
      pose proof (evalsTo_det _ _ _ _ hy hev) as ->. discriminate.
    + pose proof (evalsTo_det _ _ _ _ hy (evals_S h1 (evals_K p _) (evals_K _ _))) as ->.
      discriminate.
    + pose proof (evalsTo_det _ _ _ _ hy (evals_S h1 (evals_K p _) (evals_K _ _))) as ->.
      discriminate.
Qed.
