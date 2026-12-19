(*
  Disp Blessed Core (`B`): what the checker's helper functions mean (Rocq 9)
  ==========================================================================
  100% constructive mirror of `lib_new/Lean/Model.lean` (zero axioms).
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Store.
Import KernelTree KernelLift Effects.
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
  | DEq1 {x tx : Tree} : Den rho x tx -> Den rho (TFork N3 x) (tree_eq_c1 tx).

Lemma den_ext {rho rho' : list Tree} (he : Ext rho rho') {v t : Tree} (h : Den rho v t) : Den rho' v t.
Proof.
  induction h as [t | c t _ IH | l r a b _ IHl _ IHr | u t hu | x tx _ IHx].
  - exact (DConc rho' t).
  - exact (DStem rho' IH).
  - exact (DFork rho' IHl IHr).
  - exact (DSym rho' (symAt_ext he hu)).
  - exact (DEq1 rho' IHx).
Qed.

Lemma den_det {rho : list Tree} {v t1 : Tree} (h1 : Den rho v t1) :
  forall {t2 : Tree}, Den rho v t2 -> t1 = t2.
Proof.
  induction h1 as [t | c t _ IH | l r a b _ IHl _ IHr | u t hu | x tx _ IHx];
    intros t2 h2; inversion h2; subst; try reflexivity.
  - f_equal. apply IH; assumption.
  - f_equal; [apply IHl | apply IHr]; assumption.
  - rewrite hu in *. congruence.
  - f_equal. apply IHx; assumption.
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

Lemma den_eq1_inv {rho : list Tree} {x t : Tree} (h : Den rho (TFork N3 x) t) :
  exists tx, Den rho x tx /\ t = tree_eq_c1 tx.
Proof. inversion h; subst. exists tx. split; [assumption | reflexivity]. Qed.

Lemma den_symAt_none {rho : list Tree} {f tf : Tree} (hf : Den rho f tf) :
  forall rho', symAt rho' f = None.
Proof.
  induction hf as [t | c t _ IH | l r a b _ _ _ _ | u t _ | x tx _ _];
    intros [| h r']; simpl; try reflexivity.
  exact (IH r').
Qed.

(* ================================================================ *)
(* Shape tests on symbolic values                                   *)
(* ================================================================ *)

Lemma tagged_inv {v tag : Tree}
    (h : selT (is_fork_m v) (tree_eq_m (pair_fst_m v) tag) tFalse = TLeaf) :
    exists p, v = TFork tag p.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_fork_inv h1) as [a [b ->]].
  exists b. apply tree_eq_inv in h2. exact (f_equal (fun x => TFork x b) h2).
Qed.

Lemma v_is_sym_inv {v : Tree} (h : v_is_sym_m v = TLeaf) : exists u, v = TFork N2 u.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_fork_inv h1) as [a [b ->]].
  simpl in h2. apply tree_eq_inv in h2. subst a. exists b. reflexivity.
Qed.

Lemma v_is_eq1_inv {v : Tree} (h : v_is_eq1_m v = TLeaf) : exists p, v = TFork N3 p.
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
  - destruct (tagged_inv h1) as [c ->].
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
  - destruct (tagged_inv h1) as [p ->].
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
      DenStack rho (TFork (TFork N2 (TFork b x)) st) (FS tb tx :: fs)
  | DSFam {f x tf tx st : Tree} {fs : list Frame} : Den rho f tf -> Den rho x tx -> DenStack rho st fs ->
      DenStack rho (TFork (TFork N3 (TFork f x)) st) (FFam tf tx :: fs).

Inductive DenMach (rho : list Tree) : Tree -> Machine -> Prop :=
  | DMDone {v t : Tree} : Den rho v t -> DenMach rho (TFork TLeaf v) (MDone t)
  | DMRun {f x st tf tx : Tree} {fs : list Frame} : Den rho f tf -> Den rho x tx -> DenStack rho st fs ->
      DenMach rho (TFork N1 (TFork f (TFork x st))) (MRun tf tx fs)
  | DMStuck {f x st tf tx : Tree} {fs : list Frame} : Den rho f tf -> Den rho x tx -> DenStack rho st fs ->
      DenMach rho (TFork N2 (TFork f (TFork x st))) (MRun tf tx fs).

Definition Sim (rho : list Tree) (mach : Tree) (M : Machine) : Prop :=
  exists M', DenMach rho mach M' /\ forall r, Reaches M' r -> Reaches M r.

Definition invHalt := TFork N2 (TFork tFalse (TFork tFalse (TFork (TFork TLeaf tFalse) TLeaf))).

Definition InvSim (result : Tree) (rho : list Tree) (mach : Tree) : Prop :=
  mach = invHalt \/ exists M', DenMach rho mach M' /\ Reaches M' result.

Lemma denStack_ext {rho rho' : list Tree} (he : Ext rho rho') {st : Tree} {fs : list Frame}
  (h : DenStack rho st fs) : DenStack rho' st fs.
Proof.
  induction h; [constructor | exact (DSTo _ (den_ext he H) IHh) | exact (DSRes _ (den_ext he H) IHh) |
    exact (DSS _ (den_ext he H) (den_ext he H0) IHh) | exact (DSFam _ (den_ext he H) (den_ext he H0) IHh)].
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

Lemma invSim_ext {result : Tree} {rho rho' : list Tree} (he : Ext rho rho') {m : Tree}
  (h : InvSim result rho m) : InvSim result rho' m.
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

Lemma deliver_S_eval {t b x u r : Tree} {fs : list Frame}
    (e : EvalsTo b x u) (h : Reaches (MRun t u fs) r) :
    Reaches (mDeliver t (FS b x :: fs)) r.
Proof. exact (deliver_S_lazy (reaches_of_evalsTo b x u (FRes t :: fs) r e h)). Qed.

Lemma deliver_S_I_inv {t x r : Tree} {fs : list Frame}
    (h : Reaches (mDeliver t (FS t_id_comb x :: fs)) r) :
    Reaches (MRun t x fs) r.
Proof.
  assert (finish : Reaches (MRun t_id_comb x (FRes t :: fs)) r -> Reaches (MRun t x fs) r).
  { intro call.
    destruct (proj1 (reaches_append_iff (mStart t_id_comb x) (FRes t :: fs) r) call)
      as [v [e rest]].
    rewrite (evalsTo_det _ _ _ _ e (evals_I x)) in rest. exact rest. }
  destruct t as [| | [| |]]; try exact (finish h).
  apply reaches_run_fork. exact h.
Qed.

Lemma sim_deliver {rho : list Tree} {st : Tree} {fs : list Frame} (hst : DenStack rho st fs) :
  forall {v t : Tree}, Den rho v t -> Sim rho (m_deliver_go_m st (TStem TLeaf) v) (mDeliver t fs).
Proof.
  induction hst as [| a ta st fs ha hst _ | fn tfn st fs hfn hst _ | b x tb tx st fs hb hx hst IH | f x tf tx st fs hf hx hst _];
    intros v t hv.
  - exact (sim_den (DMDone _ hv)).
  - exact (sim_den (DMRun _ hv ha hst)).
  - exact (sim_den (DMRun _ hfn hv hst)).
  - change (Sim rho
      (selT (v_k_shaped_m v) (m_deliver_go_m st (TStem TLeaf) (v_right_m v))
        (selT (selT (v_k_shaped_m b) (selT (v_not_k_m v) (TStem TLeaf) TLeaf) (TStem TLeaf))
          (TFork N1 (TFork v (TFork (v_right_m b) st)))
          (selT (selT (tree_eq_m b (TStem t_id_comb)) (selT (v_not_k_m v) (TStem TLeaf) TLeaf) (TStem TLeaf))
            (TFork N1 (TFork v (TFork x st)))
            (selT (selT (TStem TLeaf) (selT (v_not_k_m v) (TStem TLeaf) TLeaf) (TStem TLeaf))
              invHalt
              (TFork N1 (TFork b (TFork x (TFork (TFork N1 v) st))))))))
      (mDeliver t (FS tb tx :: fs))).
    sel_goal hk.
    + destruct (v_k_shaped_sound hk hv) as [w [-> hw]]. exact (IH _ _ hw).
    + sel_goal hkb.
      * destruct (v_k_shaped_sound (proj1 (and_inv hkb)) hb) as [u [-> hu]].
        exists (MRun t u fs). split; [exact (DMRun _ hv hu hst) |].
        intros r h. exact (deliver_S_eval (evals_K u tx) h).
      * sel_goal hid.
        -- rewrite (tree_eq_inv _ _ (proj1 (and_inv hid))) in hb.
           rewrite (den_conc_inv hb).
           exists (MRun t tx fs). split; [exact (DMRun _ hv hx hst) |].
           intros r h. exact (deliver_S_eval (evals_I tx) h).
        -- exists (MRun tb tx (FRes t :: fs)). split; [exact (DMRun _ hb hx (DSRes _ hv hst)) |].
           intros r h. exact (deliver_S_lazy h).
  - exact (sim_den (DMRun _ hf hx (DSTo _ hv hst))).
Qed.

Lemma inv_deliver {result : Tree} {rho : list Tree} {st : Tree} {fs : list Frame} (hst : DenStack rho st fs) :
  forall {v t : Tree}, Den rho v t -> Reaches (mDeliver t fs) result -> InvSim result rho (m_deliver_go_m st TLeaf v).
Proof.
  induction hst as [| a ta st fs ha hst _ | fn tfn st fs hfn hst _ | b x tb tx st fs hb hx hst IH | f x tf tx st fs hf hx hst _];
    intros v t hv hr.
  - right. exists (MDone t). split; [exact (DMDone _ hv) | exact hr].
  - right. exists (MRun t ta fs). split; [exact (DMRun _ hv ha hst) | exact hr].
  - right. exists (MRun tfn t fs). split; [exact (DMRun _ hfn hv hst) | exact hr].
  - change (InvSim result rho
      (selT (v_k_shaped_m v) (m_deliver_go_m st TLeaf (v_right_m v))
        (selT (selT (v_k_shaped_m b) (selT (v_not_k_m v) (TStem TLeaf) TLeaf) (TStem TLeaf))
          (TFork N1 (TFork v (TFork (v_right_m b) st)))
          (selT (selT (tree_eq_m b (TStem t_id_comb)) (selT (v_not_k_m v) (TStem TLeaf) TLeaf) (TStem TLeaf))
            (TFork N1 (TFork v (TFork x st)))
            (selT (selT (selT (v_is_eq1_m v) (TStem TLeaf) TLeaf)
              (selT (v_not_k_m v) (TStem TLeaf) TLeaf) (TStem TLeaf))
              invHalt
              (TFork N1 (TFork b (TFork x (TFork (TFork N1 v) st))))))))).
    sel_goal hk.
    + destruct (v_k_shaped_sound hk hv) as [w [-> hw]]. exact (IH _ _ hw hr).
    + sel_goal hkb.
      * destruct (v_k_shaped_sound (proj1 (and_inv hkb)) hb) as [u [-> hu]].
        right. exists (MRun t u fs). split; [exact (DMRun _ hv hu hst) | exact (deliver_S_K_inv hr)].
      * sel_goal hid.
        -- rewrite (tree_eq_inv _ _ (proj1 (and_inv hid))) in hb.
           rewrite (den_conc_inv hb) in hr.
           right. exists (MRun t tx fs). split; [exact (DMRun _ hv hx hst) | exact (deliver_S_I_inv hr)].
        -- sel_goal hnk; [left; reflexivity |].
           right. exists (MRun tb tx (FRes t :: fs)). split; [exact (DMRun _ hb hx (DSRes _ hv hst)) |].
           refine (deliver_S_notK_inv _ hr).
           destruct (v_is_eq1_m v) eqn:eq1; try exact (v_not_k_sound (not_false_inv hnk) hv).
           destruct (v_is_eq1_inv eq1) as [a ->].
           destruct (den_eq1_inv hv) as [a' [_ ->]]. destruct a'; discriminate.
  - right. exists (MRun tf tx (FTo t :: fs)). split; [exact (DMRun _ hf hx (DSTo _ hv hst)) | exact hr].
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
  destruct (and_inv hk23) as [hk2 heq].
  destruct (v_is_fork_sound hf hsf) as [fl [fr [-> [hdl hdr]]]].
  destruct (v_is_fork_sound hfl hdl) as [fll [flr [-> [hdll hdlr]]]].
  destruct (v_k_shaped_sound hk1 hdlr) as [el1 [-> hel1]].
  destruct (v_k_shaped_sound hk2 hdr) as [frr [-> hfrr]].
  rewrite (tree_eq_inv _ _ heq) in hfrr.
  rewrite (den_det hfrr hdlr).
  exists fll, el1. repeat split; try assumption.
  - exact (evals_triage_leaf _ _ _).
  - intros r hr. destruct r as [| c | a b].
    + exfalso. exact (hr eq_refl).
    + exact (evals_triage_stem (evals_K el1 c)).
    + exact (evals_triage_fork (evals_K _ a) (evals_K el1 b)).
Qed.

Lemma v_eq1_sound {rho : list Tree} {v tv : Tree}
  (h : v_is_eq1_m v = TLeaf) (hv : Den rho v tv) :
  exists tx, Den rho (pair_snd_m v) tx /\ tv = tree_eq_c1 tx.
Proof.
  destruct (v_is_eq1_inv h) as [x ->].
  exact (den_eq1_inv hv).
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
  | LSValid {f v tf x : Tree} {j : nat} : Den rho f tf -> Den rho v x ->
      (forall y, StrictSub y x -> forall r, EvalsTo tf y r -> ValidEff j r) ->
      LayerSat rho n (TFork N4 (TFork (TFork f (natToTree j)) v))
  | LSPi {f A F tf TA TF : Tree} : Den rho f tf -> Den rho A TA -> Den rho F TF ->
      (forall a, BLo n TA a -> forall B, EvalsTo TF a B -> exists y, EvalsTo tf a y /\ BUp n B y) ->
      LayerSat rho n (TFork N5 (TFork f (TFork A F)))
  | LSRec {f A F orig tf TA TF to : Tree} : Den rho f tf -> Den rho A TA -> Den rho F TF -> Den rho orig to ->
      (forall a, StrictSub a to -> BLo n TA a -> forall B, EvalsTo TF a B -> exists y, EvalsTo tf a y /\ BUp n B y) ->
      LayerSat rho n (TFork N6 (TFork f (TFork (TFork A F) orig)))
  | LSUniv {k_v T : Tree} {k : nat} : Den rho k_v T -> (exists P, TySem k T P) ->
      LayerSat rho n (TFork N7 (TFork k_v (natToTree k)))
  | LSTyped {u X a T : Tree} : Den rho u a -> Den rho X T -> BUp n T a ->
      LayerSat rho n (TFork N8 (TFork u X))
  | LSMemo {f x u tf tx tu : Tree} : Den rho f tf -> Den rho x tx -> symAt rho u = Some tu ->
      EvalsTo tf tx tu ->
      LayerSat rho n (TFork N9 (TFork (TFork f x) u))
  | LSNeq {a b ta tb : Tree} : Den rho a ta -> Den rho b tb -> ta <> tb ->
      LayerSat rho n (TFork N10 (TFork a b))
  | LSW {k A B t TA TB : Tree} : Den rho k t -> Den rho A TA -> Den rho B TB ->
      WUp (BLo n) (BUp n) TA TB t ->
      LayerSat rho n (TFork N11 (TFork k (TFork A B)))
  (* Opaque to every core operation. *)
  | LSForeign (tag data : Tree) : LayerSat rho n (TFork (TStem tag) data).

Inductive ListSat (rho : list Tree) : nat -> Tree -> Prop :=
  | LSNil {n : nat} : ListSat rho n TLeaf
  | LSCons {n : nat} {l e : Tree} : LayerSat rho n l -> ListSat rho n e -> ListSat rho n (TFork l e).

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
  - exact (LSValid _ _ (den_ext he H) (den_ext he H0) H1).
  - exact (LSPi _ _ (den_ext he H) (den_ext he H0) (den_ext he H1) H2).
  - exact (LSRec _ _ (den_ext he H) (den_ext he H0) (den_ext he H1) (den_ext he H2) H3).
  - exact (LSUniv _ _ (den_ext he H) H0).
  - exact (LSTyped _ _ (den_ext he H) (den_ext he H0) H1).
  - exact (LSMemo _ _ (den_ext he H) (den_ext he H0) (symAt_ext he H1) H2).
  - exact (LSNeq _ _ (den_ext he H) (den_ext he H0) H1).
  - exact (LSW _ _ (den_ext he H) (den_ext he H0) (den_ext he H1) H2).
  - exact (LSForeign _ _ _ _).
Qed.

Lemma listSat_ext {rho rho' : list Tree} (he : Ext rho rho') {n : nat} {xs : Tree}
  (h : ListSat rho n xs) : ListSat rho' n xs.
Proof.
  induction h.
  - exact (LSNil rho').
  - exact (LSCons rho' (layerSat_ext he H) IHh).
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
  - exact (LSValid _ _ H H0 H1).
  - refine (LSPi _ _ H H0 H1 (fun a ha B hB => _)).
    destruct (H2 a (BLo_le hmn _ _ ha) B hB) as [y [hy hup]].
    exact (ex_intro _ y (conj hy (BUp_le hmn _ _ hup))).
  - refine (LSRec _ _ H H0 H1 H2 (fun a hs ha B hB => _)).
    destruct (H3 a hs (BLo_le hmn _ _ ha) B hB) as [y [hy hup]].
    exact (ex_intro _ y (conj hy (BUp_le hmn _ _ hup))).
  - exact (LSUniv _ _ H H0).
  - exact (LSTyped _ _ H H0 (BUp_le hmn _ _ H1)).
  - exact (LSMemo _ _ H H0 H1 H2).
  - exact (LSNeq _ _ H H0 H1).
  - exact (LSW _ _ H H0 H1 (WUp_mono _ _ _ _ (BLo_le hmn) (BUp_le hmn) _ _ _ H2)).
  - exact (LSForeign _ _ _ _).
Qed.

Lemma listSat_le {rho : list Tree} {m n : nat} (hmn : m <= n) {xs : Tree}
  (h : ListSat rho n xs) : ListSat rho m xs.
Proof.
  revert m hmn.
  induction h; intros m hmn.
  - exact (LSNil rho).
  - exact (LSCons rho (layerSat_le hmn H) (IHh m hmn)).
Qed.

Lemma list_project {rho n xs} (h : ListSat rho n xs) (p : Tree -> bool) :
  ListSat rho n (tagLog p xs).
Proof.
  induction h; [constructor |].
  - cbn [tagLog]. destruct (p (pair_fst_m l)); [exact (LSCons rho H IHh) | exact IHh].
Qed.

Lemma list_join {rho n xs} {a b : Tree -> bool}
    (cover : forall tag, orb (a tag) (b tag) = true)
    (ha : ListSat rho n (tagLog a xs)) (hb : ListSat rho n (tagLog b xs)) :
    ListSat rho n xs.
Proof.
  revert n ha hb. induction xs as [| |l _ xs ih]; intros n ha hb; [constructor | inversion ha |].
  cbn [tagLog] in ha, hb.
  specialize (cover (pair_fst_m l)).
  destruct (a (pair_fst_m l)), (b (pair_fst_m l)); try discriminate.
  - inversion ha; inversion hb; subst. constructor; auto.
  - inversion ha; subst. constructor; auto.
  - inversion hb; subst. constructor; auto.
Qed.

Definition SliceSat (s : SoundStore) (rho : list Tree) n e (tags : Tree -> bool) :=
  forall i, ListSat rho n (tagLog tags (read s i e)).

Theorem store_partition {s rho n env} {a b : Tree -> bool}
    (cover : forall tag, orb (a tag) (b tag) = true) :
    StoreSat s rho n env <-> pair_fst_m env = tFalse /\ SliceSat s rho n env a /\ SliceSat s rho n env b.
Proof.
  split.
  - intros [clear lists]. split; [exact clear | split; intro i; apply list_project, lists].
  - intros [clear [ha hb]]. constructor; [exact clear |].
    intro i. exact (list_join cover (ha i) (hb i)).
Qed.
Lemma envSat_le {s : SoundStore} {rho : list Tree} {m n : nat} (hmn : m <= n) {env : Tree}
  (h : StoreSat s rho n env) : StoreSat s rho m env.
Proof.
  destruct h as [ok lists]. constructor; [exact ok | intro i; exact (listSat_le hmn (lists i))].
Qed.


Lemma layer_inv1 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N1) :
  exists u v t, l = TFork N1 (TFork u v) /\ symAt rho u = Some t /\ Den rho v t.
Proof. destruct h; simpl in e; try discriminate e. exists u, v, t. repeat split; assumption. Qed.

Lemma layer_inv2 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N2) :
  exists a b t, l = TFork N2 (TFork a b) /\ Den rho a t /\ Den rho b t.
Proof. destruct h; simpl in e; try discriminate e. exists a, b, t. repeat split; assumption. Qed.

Lemma layer_inv3 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) (e : pair_fst_m l = N3) :
  exists k P t tP, l = TFork N3 (TFork k P) /\ Den rho k t /\ Den rho P tP /\ EvalsTo tP t tTrue.
Proof. destruct h; simpl in e; try discriminate e. exists k, P, t, tP. repeat split; assumption. Qed.

Lemma layer_inv4 {rho n l} (h : LayerSat rho n l) (e : pair_fst_m l = N4) :
  exists f v tf x j, l = TFork N4 (TFork (TFork f (natToTree j)) v) /\ Den rho f tf /\ Den rho v x /\
    (forall y, StrictSub y x -> forall r, EvalsTo tf y r -> ValidEff j r).
Proof. destruct h; try discriminate e. do 5 eexists. repeat split; eassumption. Qed.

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
  exists u X a T, l = TFork N8 (TFork u X) /\ Den rho u a /\ Den rho X T /\ BUp n T a.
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

Lemma env_not_pruned {rho : list Tree} {n : nat} {env : Tree} (h : EnvSat rho n env) :
  pair_fst_m env <> TLeaf.
Proof.
  rewrite (ss_clear _ _ _ _ h). discriminate.
Qed.

Lemma lookup_tagged_sat {rho : list Tree} {n : nat} {xs : Tree} (h : ListSat rho n xs) :
  forall {tag key p : Tree}, env_lookup_tagged_m xs tag key = TStem p ->
    exists l, LayerSat rho n l /\ pair_fst_m l = tag /\ pair_fst_m (pair_snd_m l) = key /\
      pair_snd_m (pair_snd_m l) = p.
Proof.
  induction h as [| m l e0 hl _ IH];
    intros tag key p E; [discriminate E |].
  - change (selT (selT (tree_eq_m (pair_fst_m l) tag) (tree_eq_m (pair_fst_m (pair_snd_m l)) key) (TStem TLeaf))
      (TStem (pair_snd_m (pair_snd_m l))) (env_lookup_tagged_m e0 tag key) = TStem p) in E.
    sel_hyp E hc hr; [| exact (IH _ _ _ hr)].
    destruct (and_inv hc) as [h1 h2]. injection hr as hp.
    exists l. repeat split; [exact hl | exact (tree_eq_inv _ _ h1) | exact (tree_eq_inv _ _ h2) | exact hp].
Qed.

Lemma has_pair_sat {rho : list Tree} {n : nat} {xs : Tree} (h : ListSat rho n xs) :
  forall {tag k1 k2 : Tree}, env_has_pair_m xs tag k1 k2 = TLeaf ->
    exists l, LayerSat rho n l /\ pair_fst_m l = tag /\ pair_fst_m (pair_snd_m l) = k1 /\
      pair_snd_m (pair_snd_m l) = k2.
Proof.
  induction h as [| m l e0 hl _ IH];
    intros tag k1 k2 E; [discriminate E |].
  - change (selT (selT (tree_eq_m (pair_fst_m l) tag)
      (selT (tree_eq_m (pair_fst_m (pair_snd_m l)) k1) (tree_eq_m (pair_snd_m (pair_snd_m l)) k2) (TStem TLeaf))
      (TStem TLeaf)) TLeaf (env_has_pair_m e0 tag k1 k2) = TLeaf) in E.
    destruct (or_inv E) as [hc | hr]; [| exact (IH _ _ _ hr)].
    destruct (and_inv hc) as [h1 h23]. destruct (and_inv h23) as [h2 h3].
    exists l. repeat split; [exact hl | exact (tree_eq_inv _ _ h1) | exact (tree_eq_inv _ _ h2) | exact (tree_eq_inv _ _ h3)].
Qed.

Lemma has_eq_sat {rho : list Tree} {n : nat} {xs : Tree} (h : ListSat rho n xs) :
  forall {a b : Tree}, env_has_sym_m xs N2 a b = TLeaf -> exists t, Den rho a t /\ Den rho b t.
Proof.
  intros a b E. destruct (or_inv E) as [e | e];
    destruct (has_pair_sat h e) as [l [hl [ht [hk1 hk2]]]];
    destruct (layer_inv2 hl ht) as [a0 [b0 [t [-> [ha hb]]]]];
    simpl in hk1, hk2; subst a0 b0.
  all: exists t; split; assumption.
Qed.

Lemma has_neq_sat {rho : list Tree} {n : nat} {xs : Tree} (h : ListSat rho n xs) :
  forall {a b : Tree}, env_has_sym_m xs N10 a b = TLeaf -> exists ta tb, Den rho a ta /\ Den rho b tb /\ ta <> tb.
Proof.
  intros a b E. destruct (or_inv E) as [e | e];
    destruct (has_pair_sat h e) as [l [hl [ht [hk1 hk2]]]];
    destruct (layer_inv10 hl ht) as [a0 [b0 [ta [tb [-> [ha [hb hne]]]]]]];
    simpl in hk1, hk2; subst a0 b0.
  - exists ta, tb. repeat split; assumption.
  - exists tb, ta. repeat split; [assumption | assumption | intro eq; exact (hne (eq_sym eq))].
Qed.


(* ================================================================ *)
(* Resolution, equality, subterm tests, and `b_assume`              *)
(* ================================================================ *)

Lemma resolve_sound {rho : list Tree} {n : nat} {env : Tree} (hS : ListSat rho n env) :
  forall {v t : Tree}, Den rho v t -> Den rho (resolve_head_m env v) t.
Proof.
  induction hS; intros v t h; [exact h |]; cbn [resolve_head_m]; sel_goal hs; try exact h; try exact (IHhS _ _ h).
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

Lemma subst_val_sound {rho : list Tree} {u a rhs v t : Tree}
  (hu : symAt rho u = Some a) (hr : Den rho rhs a) (h : Den rho v t) :
  Den rho (subst_val_m v u rhs) t.
Proof.
  induction h.
  - constructor.
  - exact (den_v_stem IHh).
  - exact (den_v_fork IHh1 IHh2).
  - change (Den rho (selT (tree_eq_m u0 u) rhs (TFork N2 u0)) t).
    sel_goal he; [| exact (DSym _ H)].
    apply tree_eq_inv in he. subst u0. rewrite hu in H. injection H as <-. exact hr.
  - exact (DEq1 _ IHh).
Qed.

Lemma deep_sound {rho : list Tree} {n : nat} {env : Tree} (hS : ListSat rho n env) :
  forall {v t : Tree}, Den rho v t -> Den rho (deep_resolve_m env v) t.
Proof.
  induction hS; intros v t h; cbn [deep_resolve_m]; sel_goal hs; try exact h; try exact (IHhS _ _ h).
  sel_goal he; [| exact (IHhS _ _ h)].
  destruct (layer_inv1 H (tree_eq_inv _ _ he)) as [u [w [a [-> [hu hw]]]]].
  exact (subst_val_sound hu hw (IHhS _ _ h)).
Qed.

Lemma tree_subterm_sound {rho a ta} (ha : Den rho a ta) (b : Tree) :
    subterm_m b TLeaf a = TLeaf -> Sub ta b.
Proof.
  assert (hit : forall t, tree_eq_m a (TStem t) = TLeaf -> Sub ta t).
  { intros t e. rewrite (tree_eq_inv _ _ e) in ha. rewrite (den_conc_inv ha). constructor. }
  induction b; intro h; destruct (or_inv h) as [e|e]; try exact (hit _ e).
  - discriminate.
  - exact (SStem (IHb e)).
  - destruct (or_inv e) as [d|d]; [exact (SForkL (IHb1 d)) | exact (SForkR (IHb2 d))].
Qed.

Lemma subterm_sound {rho a b ta tb} (ha : Den rho a ta) (hb : Den rho b tb) :
    v_subterm_eq_m a b = TLeaf -> Sub ta tb.
Proof.
  assert (hit : forall v t, Den rho v t -> tree_eq_m a v = TLeaf -> Sub ta t).
  { intros v t hv e. rewrite (tree_eq_inv _ _ e) in ha. rewrite (den_det ha hv). constructor. }
  induction hb; intro h; [exact (tree_subterm_sound ha _ h) | | | |].
  all: destruct (or_inv h) as [e|e]; [eapply hit; [ | exact e]; constructor; eassumption |].
  - exact (SStem (IHhb e)).
  - destruct (or_inv e) as [d|d]; [exact (SForkL (IHhb1 d)) | exact (SForkR (IHhb2 d))].
  - discriminate.
  - discriminate.
Qed.

Lemma strict_subterm_sound {rho : list Tree} {a b ta tb : Tree}
  (ha : Den rho a ta) (hb : Den rho b tb)
  (h : v_strict_subterm_m a b = TLeaf) : StrictSub ta tb.
Proof.
  unfold v_strict_subterm_m in h. rename h into hr.
  sel_hyp hr hc2 hr2.
  - destruct (v_is_stem_sound hc2 hb) as [c [-> hc']]. left. exists c. split; [reflexivity | exact (subterm_sound ha hc' hr2)].
  - sel_hyp hr2 hc3 hr3; [| discriminate hr3].
    destruct (v_is_fork_sound hc3 hb) as [x [y [-> [hx hy]]]].
    right. exists x, y. split; [reflexivity |].
    destruct (or_inv hr3) as [h1 | h2]; [left; exact (subterm_sound ha hx h1) | right; exact (subterm_sound ha hy h2)].
Qed.

Definition Verdict (a b r : Tree) := (r = TLeaf -> a = b) /\ (r = N1 -> a <> b).

Local Definition shape (t : Tree) : Tree :=
  match t with TLeaf => TStem TLeaf | TStem _ => TStem N1 | TFork _ _ => TStem N2 end.

Local Lemma shape_sound {rho v t} (h : Den rho v t) (known : is_stem_m (v_shape_m v) = TLeaf) :
    v_shape_m v = shape t.
Proof. destruct h; [destruct t | | | | ]; first [reflexivity | discriminate]. Qed.

Lemma compare_head_sound {rho n eqs} (hEqs : ListSat rho n eqs)
  {a b ta tb : Tree} (ha : Den rho a ta) (hb : Den rho b tb) :
  Verdict ta tb (compare_head_m eqs a b).
Proof.
  assert (yes : ta = tb -> (TLeaf = TLeaf -> ta = tb) /\ (TLeaf = N1 -> ta <> tb))
    by (intro e; split; [intros _; exact e | discriminate]).
  assert (no : ta <> tb -> (N1 = TLeaf -> ta = tb) /\ (N1 = N1 -> ta <> tb))
    by (intro e; split; [discriminate | intros _; exact e]).
  assert (unk : (N2 = TLeaf -> ta = tb) /\ (N2 = N1 -> ta <> tb))
    by (split; discriminate).
  unfold compare_head_m.
  sel_goal h1. { apply tree_eq_inv in h1. subst b. exact (yes (den_det ha hb)). }
  sel_goal h3. { destruct (and_inv h3) as [hs1 hs2]. destruct (is_stem_inv hs1) as [x ->]. destruct (is_stem_inv hs2) as [y ->].
    pose proof (den_conc_inv ha) as ->. pose proof (den_conc_inv hb) as ->.
    apply no. intro E. subst y. exact (h1 (tree_eq_refl _)). }
  sel_goal h2. { destruct (has_eq_sat hEqs h2) as [t [ht1 ht2]]. exact (yes (eq_trans (den_det ha ht1) (den_det ht2 hb))). }
  sel_goal h2n. { destruct (has_neq_sat hEqs h2n) as [ta' [tb' [ht1 [ht2 hne]]]]. apply no. intro eq. exact (hne (eq_trans (den_det ht1 ha) (eq_trans eq (den_det hb ht2)))). }
  sel_goal mismatch; [| exact unk].
  destruct (and_inv mismatch) as [ka rest]. destruct (and_inv rest) as [kb diff].
  apply no. intro eq. subst tb. apply (not_inv diff).
  rewrite (shape_sound ha ka), (shape_sound hb kb). apply tree_eq_refl.
Qed.

Lemma refine_verdict {a b r s} (h : Verdict a b r) (hs : Verdict a b s) :
    Verdict a b (selT (selT (tree_eq_m r N2) tFalse tTrue) r s).
Proof. sel_goal e; assumption. Qed.

Lemma compare_stem {rho a b tb} (hb : Den rho b tb) {f : Tree -> Tree}
    (ih : forall v t, Den rho v t -> Verdict a t (f v)) :
    Verdict (TStem a) tb (selT (v_is_stem_m b) (f (v_child_m b)) N2).
Proof.
  sel_goal h; [|split; discriminate].
  destruct (v_is_stem_sound h hb) as [c [-> hc]].
  destruct (ih _ _ hc) as [yes no].
  split; [intro e; f_equal; auto | intros e eq; injection eq as eq; exact (no e eq)].
Qed.

Lemma compare_fork {rho l r b tb} (hb : Den rho b tb) {f g : Tree -> Tree}
    (il : forall v t, Den rho v t -> Verdict l t (f v)) (ir : forall v t, Den rho v t -> Verdict r t (g v)) :
    Verdict (TFork l r) tb (selT (v_is_fork_m b)
      (selT (tree_eq_m (f (v_left_m b)) N1) N1 (compare_both_m (f (v_left_m b)) (g (v_right_m b)))) N2).
Proof.
  sel_goal h; [|split; discriminate].
  destruct (v_is_fork_sound h hb) as [x [y [-> [hx hy]]]].
  destruct (il _ _ hx) as [yl nl], (ir _ _ hy) as [yr nr].
  sel_goal left_no.
  { split; [discriminate | intros _ eq]. injection eq as el er. exact (nl (tree_eq_inv _ _ left_no) el). }
  unfold compare_both_m. sel_goal he.
  - split; [discriminate | intros _ eq]. injection eq as el er.
    destruct (or_inv he) as [e|e]; [exact (nl (tree_eq_inv _ _ e) el) | exact (nr (tree_eq_inv _ _ e) er)].
  - sel_goal ey; [|split; discriminate].
    destruct (and_inv ey) as [hl hr].
    split; [intros _; f_equal; [exact (yl (tree_eq_inv _ _ hl)) | exact (yr (tree_eq_inv _ _ hr))] | discriminate].
Qed.

Lemma compare_conc_sound {rho n env} (he : ListSat rho n env) (a : Tree) :
    forall b tb, Den rho b tb -> Verdict a tb (compare_val_m a TLeaf env b).
Proof.
  induction a; intros b tb hb.
  - exact (refine_verdict (compare_head_sound he (DConc _ _) hb) (s:=N2) ltac:(split; discriminate)).
  - exact (refine_verdict (compare_head_sound he (DConc _ _) hb) (compare_stem hb IHa)).
  - exact (refine_verdict (compare_head_sound he (DConc _ _) hb) (compare_fork hb IHa1 IHa2)).
Qed.

Lemma compare_sound {rho n env a ta} (he : ListSat rho n env) (ha : Den rho a ta) :
    forall {b tb}, Den rho b tb -> Verdict ta tb (compare_val_m a tFalse env b).
Proof.
  induction ha; intros b0 tb hb.
  - exact (refine_verdict (compare_head_sound he (DConc _ _) hb) (compare_conc_sound he _ _ _ hb)).
  - exact (refine_verdict (compare_head_sound he (DStem _ ha) hb) (compare_stem hb IHha)).
  - exact (refine_verdict (compare_head_sound he (DFork _ ha1 ha2) hb) (compare_fork hb IHha1 IHha2)).
  - exact (refine_verdict (compare_head_sound he (DSym _ H) hb) (s:=N2) ltac:(split; discriminate)).
  - exact (refine_verdict (compare_head_sound he (DEq1 _ ha) hb) (s:=N2) ltac:(split; discriminate)).
Qed.

Lemma check_eq_sound {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env)
  {a b ta tb : Tree} (ha : Den rho a ta) (hb : Den rho b tb) :
    (check_eq_go_m env a b = TLeaf -> ta = tb) /\ (check_eq_go_m env a b = N1 -> ta <> tb).
Proof.
  unfold check_eq_go_m. sel_goal he.
  - apply tree_eq_inv in he. subst b. split; [intros; exact (den_det ha hb) | discriminate].
  - exact (compare_sound (es_eqs _ _ _ hE) (deep_sound (es_subst _ _ _ hE) ha) (deep_sound (es_subst _ _ _ hE) hb)).
Qed.

Local Lemma try_subst_sound {rho n env a b t} (he : EnvSat rho n env)
    (ha : Den rho a t) (hb : Den rho b t) : EnvSat rho n (try_subst_m env a b).
Proof.
  unfold try_subst_m. sel_goal sym; [|exact he]. sel_goal hsub; [exact he|].
  destruct (v_is_sym_inv sym) as [u ->].
  exact (envSat_push_subst he (LSSubst _ _ (den_sym_inv ha) hb)).
Qed.

Lemma assume_eq_sound {rho : list Tree} {M : nat} {env a0 b0 t : Tree}
  (hE : EnvSat rho M env) (hda : Den rho a0 t) (hdb : Den rho b0 t) :
  EnvSat rho M (assume_eq_m env a0 b0).
Proof.
  unfold assume_eq_m.
  pose proof (deep_sound (es_subst _ _ _ hE) hda) as hda'.
  pose proof (deep_sound (es_subst _ _ _ hE) hdb) as hdb'.
  fold_subst env.
  generalize dependent (deep_resolve_m (read activeStore Subst env) a0). intros ra hda'.
  generalize dependent (deep_resolve_m (read activeStore Subst env) b0). intros rb hdb'.
  sel_goal hne.
  - exfalso. exact (proj2 (check_eq_sound hE hda' hdb') (tree_eq_inv _ _ hne) eq_refl).
  - sel_goal heq; [exact hE |].
    pose proof (envSat_push_eqs hE (LSEq _ _ hda' hdb')) as eqs.
    sel_goal direction.
    + exact (try_subst_sound eqs hda' hdb').
    + exact (try_subst_sound eqs hdb' hda').
Qed.

Lemma assume_eq_pair_sound {rho n env a b t} (he : EnvSat rho n env)
    (ha : Den rho a t) (hb : Den rho b t) : EnvSat rho n (assume_eq_pair_m env a b).
Proof.
  unfold assume_eq_pair_m. sel_goal test; [|exact (assume_eq_sound he ha hb)].
  destruct (and_inv test) as [left right].
  destruct (v_is_fork_sound left ha) as [l [r [-> [hl hr]]]].
  destruct (v_is_fork_sound right hb) as [l' [r' [same [hl' hr']]]].
  injection same as -> ->. exact (assume_eq_sound (assume_eq_sound he hl hl') hr hr').
Qed.

Lemma env_lookup_memo_sound {rho : list Tree} {n0 n : nat} {full_env : Tree}
  (hFull : EnvSat rho n0 full_env) :
  forall {cur : Tree} (hC : ListSat rho n cur) {f x tf tx u : Tree},
    Den rho f tf -> Den rho x tx ->
    env_lookup_memo_m cur full_env f x = TStem u ->
    exists tu, symAt rho u = Some tu /\ EvalsTo tf tx tu.
Proof.
  intros cur hC.
  induction hC as [| n1 l e0 hl _ IH];
    intros f x tf tx u hf hx hlu; [discriminate hlu |].
  - cbn [env_lookup_memo_m] in hlu.
    sel_hyp hlu hit hres; [| exact (IH f x tf tx u hf hx hres)].
    destruct (and_inv hit) as [htag hfx].
    destruct (layer_inv9 hl (tree_eq_inv _ _ htag)) as [f0 [x0 [u0 [tf0 [tx0 [tu0 [-> [hf0 [hx0 [hu0 hev]]]]]]]]]].
    simpl in hfx, hres. injection hres as <-.
    destruct (and_inv hfx) as [hf_ok hx_ok].
    rewrite (proj1 (check_eq_sound hFull hf0 hf) (tree_eq_inv _ _ hf_ok)) in hev.
    rewrite (proj1 (check_eq_sound hFull hx0 hx) (tree_eq_inv _ _ hx_ok)) in hev.
    exists tu0. split; assumption.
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

Lemma reaches_evals_inv {f x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun f x fs) r) : exists y, EvalsTo f x y /\ Reaches (mDeliver y fs) r.
Proof. exact (proj1 (reaches_append_iff (mStart f x) fs r) h). Qed.

Lemma tEq_eval_true_inv {a b v : Tree} (h : EvalsTo (tEq a b) v tTrue) :
  v = TLeaf /\ a = b.
Proof.
  pose proof (evalsTo_det _ _ _ _ (Eq_l3 a b v) h) as heq.
  apply (tree_eq_inv (TFork v a) (TFork TLeaf b)) in heq.
  injection heq as -> ->. split; reflexivity.
Qed.

Lemma m_step_core_sim {rho : list Tree} {f x st tf tx : Tree} {fs : list Frame}
  (hf : Den rho f tf) (hx : Den rho x tx) (hst : DenStack rho st fs) :
  Sim rho (m_step_core_go_m (TStem TLeaf) f x st) (MRun tf tx fs).
Proof.
  unfold m_step_core_go_m.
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
           sel_goal hk.
             ++ destruct (v_k_shaped_sound hk hc) as [w [-> hw]].
               refine (sim_trans (sim_deliver (DSS _ hb hx hst) hw) _).
               intros r h. apply reaches_run_fork. rewrite mRule_SK. exact h.
             ++ exists (MRun c tx (FS b tx :: fs)). split; [exact (DMRun _ hc hx (DSS _ hb hx hst)) |
                 intros r h; exact (reaches_S h)].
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

Lemma m_step_core_inv {result : Tree} {rho : list Tree} {f x st tf tx : Tree} {fs : list Frame}
  (hf : Den rho f tf) (hx : Den rho x tx) (hst : DenStack rho st fs)
  (hr : Reaches (MRun tf tx fs) result) :
  InvSim result rho (m_step_core_go_m TLeaf f x st).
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
           sel_goal hk.
             ++ destruct (v_k_shaped_sound hk hc) as [w [-> hw]].
               pose proof (reaches_run_fork_inv hr) as h1. rewrite mRule_SK in h1.
               exact (inv_deliver (DSS _ hb hx hst) hw h1).
             ++ right. exists (MRun c tx (FS b tx :: fs)). split;
                 [exact (DMRun _ hc hx (DSS _ hb hx hst)) | exact (reaches_S_inv hr)].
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

Lemma comparison_sound {rho f F} (hd : Den rho f F) (test : returns_bool_m TLeaf f = TLeaf) :
    exists a, Den rho (selT (v_is_eq1_m f) (pair_snd_m f) (TStem TLeaf)) a /\ F = tree_eq_c1 a.
Proof.
  destruct (or_inv test) as [he | he].
  - rewrite (selT_pos he). exact (v_eq1_sound he hd).
  - rewrite (tree_eq_inv _ _ he) in hd |- *.
    exists tTrue. split; [exact (DConc _ _) | exact (den_conc_inv hd)].
Qed.

(* Evaluate one unfolding of the exported recursive predicate, stopping at its children. *)
Local Ltac eval_tree :=
  first [ eassumption | apply evals_I | apply evals_leaf | apply evals_stem
        | apply evals_K | apply evals_triage_leaf
        | eapply evals_triage_stem; eval_tree
        | eapply evals_triage_fork; eval_tree
        | eapply evals_S; eval_tree ].

Lemma tree_total : forall x, EvalsTo t_Tree x tTrue.
Proof. induction x; eval_tree. Qed.

Lemma m_step_env_sim {rho : list Tree} {n : nat} {env m : Tree} {M : Machine}
  (hE : EnvSat rho n env) (hS : Sim rho m M) :
  Sim rho (m_step_env_m env (TStem TLeaf) m) M.
Proof.
  destruct hS as [M' [hdm hreach]].
  unfold m_step_env_m.
  destruct hdm as [v t hv | f x st tf tx fs hf hx hst | f x st tf tx fs hf hx hst];
    [exact (ex_intro _ (MDone t) (conj (DMDone _ hv) hreach)) | |
     exact (ex_intro _ (MRun tf tx fs) (conj (DMStuck _ hf hx hst) hreach))].
  assert (hrun : selT (is_fork_m (TFork N1 (TFork f (TFork x st))))
    (tree_eq_m (pair_fst_m (TFork N1 (TFork f (TFork x st)))) N1) (TStem TLeaf) = TLeaf) by reflexivity.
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
    + destruct (has_pair_sat (es_pred _ _ _ hE) hpr) as [l [hl [ht [hk1 hk2]]]].
      destruct (layer_inv3 hl ht) as [k0 [P0 [t0 [tP0 [-> [hk0 [hP0 hev]]]]]]].
      simpl in hk1, hk2. subst k0 P0.
      rewrite (den_det hx' hk0), (den_det hf' hP0) in hreach.
      refine (sim_trans (sim_deliver hst (DConc _ _)) _).
      intros r h. exact (hreach r (reaches_of_evalsTo _ _ _ _ _ hev h)).
    + sel_goal hid.
      * apply tree_eq_inv in hid. rewrite hid in hf'. pose proof (den_conc_inv hf') as ->.
        refine (sim_trans (sim_deliver hst hx') _).
        intros r h. exact (hreach r (reaches_of_evalsTo _ _ _ _ _ (evals_I tx) h)).
      * sel_goal ht.
        { rewrite (tree_eq_inv _ _ (proj1 (and_inv ht))) in hf'.
          pose proof (den_conc_inv hf') as ->.
          refine (sim_trans (sim_deliver hst (DConc _ _)) _).
          intros r hr. exact (hreach r (reaches_of_evalsTo _ _ _ _ _ (tree_total tx) hr)). }
        sel_goal hteq.
        -- apply tree_eq_inv in hteq. rewrite hteq in hf'. pose proof (den_conc_inv hf') as ->.
           refine (sim_trans (sim_deliver hst (DEq1 _ hx')) _).
           intros r hr. exact (hreach r (reaches_of_evalsTo _ _ _ _ _ (tree_eq_l1 tx) hr)).
        -- sel_goal hteq2.
           ++ destruct (comparison_sound hf' hteq2) as [tb [hfb ->]].
              sel_goal heq1.
              ** pose proof (proj1 (check_eq_sound hE hfb hx') (tree_eq_inv _ _ heq1)) as ->.
                 refine (sim_trans (sim_deliver hst (DConc _ _)) _).
                 intros r hr. refine (hreach r (reaches_of_evalsTo _ _ _ _ _ _ hr)).
                 rewrite <- (tree_eq_refl tx). exact (tree_eq_l2 tx tx).
              ** sel_goal heq2.
                 --- pose proof (proj2 (check_eq_sound hE hfb hx') (tree_eq_inv _ _ heq2)) as hne.
                     refine (sim_trans (sim_deliver hst (DConc _ _)) _).
                     intros r hr. refine (hreach r (reaches_of_evalsTo _ _ _ _ _ _ hr)).
                     rewrite <- (tree_eq_ne hne). exact (tree_eq_l2 tb tx).
                 --- exact (ex_intro _ (MRun (tree_eq_c1 tb) tx fs) (conj (DMStuck _ (DEq1 _ hfb) hx' hst) hreach)).
           ++ exact (sim_trans (m_step_core_sim hf' hx' hst) hreach).
Qed.

Lemma m_step_env_inv {result : Tree} {rho : list Tree} {n : nat} {env m : Tree}
  (hE : EnvSat rho n env) (hI : InvSim result rho m) :
  InvSim result rho (m_step_env_m env TLeaf m).
Proof.
  destruct hI as [-> | [M' [hdm hreach]]]; [left; reflexivity |].
  unfold m_step_env_m.
  destruct hdm as [v t hv | f x st tf tx fs hf hx hst | f x st tf tx fs hf hx hst];
    [right; exact (ex_intro _ (MDone t) (conj (DMDone _ hv) hreach)) | |
     right; exact (ex_intro _ (MRun tf tx fs) (conj (DMStuck _ hf hx hst) hreach))].
  assert (hrun : selT (is_fork_m (TFork N1 (TFork f (TFork x st))))
    (tree_eq_m (pair_fst_m (TFork N1 (TFork f (TFork x st)))) N1) (TStem TLeaf) = TLeaf) by reflexivity.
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
    + destruct (has_pair_sat (es_pred _ _ _ hE) hpr) as [l [hl [ht [hk1 hk2]]]].
      destruct (layer_inv3 hl ht) as [k0 [P0 [t0 [tP0 [-> [hk0 [hP0 hev]]]]]]].
      simpl in hk1, hk2. subst k0 P0.
      rewrite (den_det hx' hk0), (den_det hf' hP0) in hreach.
      destruct (reaches_evals_inv hreach) as [y [hy hd]].
      pose proof (evalsTo_det _ _ _ _ hy hev) as ->.
      exact (inv_deliver hst (DConc _ _) hd).
    + sel_goal hid.
       ** apply tree_eq_inv in hid. rewrite hid in hf'. pose proof (den_conc_inv hf') as ->.
          destruct (reaches_evals_inv hreach) as [y [hy hd]].
          pose proof (evalsTo_det _ _ _ _ hy (evals_I tx)) as ->.
          exact (inv_deliver hst hx' hd).
       ** sel_goal ht.
          { rewrite (tree_eq_inv _ _ (proj1 (and_inv ht))) in hf'.
            pose proof (den_conc_inv hf') as ->.
            destruct (reaches_evals_inv hreach) as [y [hy hd]].
            rewrite (evalsTo_det _ _ _ _ hy (tree_total tx)) in hd.
            exact (inv_deliver hst (DConc _ _) hd). }
          sel_goal hteq.
              +++ apply tree_eq_inv in hteq. rewrite hteq in hf'. pose proof (den_conc_inv hf') as ->.
                  destruct (reaches_evals_inv hreach) as [y [hy hd]].
                  pose proof (evalsTo_det _ _ _ _ hy (tree_eq_l1 tx)) as ->.
                  exact (inv_deliver hst (DEq1 _ hx') hd).
              +++ sel_goal hteq2.
                  *** destruct (comparison_sound hf' hteq2) as [tb [hfb ->]].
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
                           ++++ right. exact (ex_intro _ (MRun (tree_eq_c1 tb) tx fs) (conj (DMStuck _ (DEq1 _ hfb) hx' hst) hreach)).
                  *** sel_goal hfix; [right; exact (ex_intro _ (MRun tf tx fs) (conj (DMStuck _ hf' hx' hst) hreach)) |].
                      exact (m_step_core_inv hf' hx' hst hreach).
Qed.

Lemma m_steps_env_sim {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env) :
  forall (steps : Tree) {m : Tree} {M : Machine},
    Sim rho m M -> Sim rho (m_steps_env_go_m steps env (TStem TLeaf) m) M.
Proof.
  intro steps.
  induction steps as [| s IHs | a _ s IHs]; intros m M hS; [exact hS | |].
  - change (Sim rho (selT (tree_eq_m (pair_fst_m m) N1)
      (m_steps_env_go_m s env (TStem TLeaf) (m_step_env_m env (TStem TLeaf) m)) m) M).
    sel_goal hc; [exact (IHs _ _ (m_step_env_sim hE hS)) | exact hS].
  - change (Sim rho (selT (tree_eq_m (pair_fst_m m) N1)
      (m_steps_env_go_m s env (TStem TLeaf) (m_step_env_m env (TStem TLeaf) m)) m) M).
    sel_goal hc; [exact (IHs _ _ (m_step_env_sim hE hS)) | exact hS].
Qed.

Lemma m_steps_env_inv {result : Tree} {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env) :
  forall (steps : Tree) {m : Tree},
    InvSim result rho m -> InvSim result rho (m_steps_env_go_m steps env TLeaf m).
Proof.
  intro steps.
  induction steps as [| s IHs | a _ s IHs]; intros m hI; [exact hI | |].
  - change (InvSim result rho (selT (tree_eq_m (pair_fst_m m) N1)
      (m_steps_env_go_m s env TLeaf (m_step_env_m env TLeaf m)) m)).
    sel_goal hc; [exact (IHs _ (m_step_env_inv hE hI)) | exact hI].
  - change (InvSim result rho (selT (tree_eq_m (pair_fst_m m) N1)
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
  generalize dependent (m_steps_env_go_m steps env (TStem TLeaf) (m_resume_m m0)).
  intros m hev hS1.
  destruct hS1 as [M' [hdm hreach]].
  destruct hdm as [vv t hv | |]; try discriminate hev.
  simpl in hev. injection hev as <-.
  exists t. split; [exact (hreach t (reaches_done t)) | exact (resolve_env_sound hE hv)].
Qed.

Lemma to_call_sim {rho n env m M} (he : EnvSat rho n env) (steps : Tree) (sm : Sim rho m M) :
    Sim rho (to_call_m steps env m) M.
Proof.
  revert m sm. induction steps as [|x ih|l _ r ih]; intros m sm; cbn [to_call_m].
  - exact (m_resume_sim sm).
  - sel_goal h; [apply ih; exact (m_step_env_sim he sm) | exact (m_resume_sim sm)].
  - sel_goal h; [apply ih; exact (m_step_env_sim he sm) | exact (m_resume_sim sm)].
Qed.

Lemma learn_stuck_sound {rho : list Tree} {M : nat} {env q w tq tw : Tree}
  (hE : EnvSat rho M env) (hq : Den rho q tq) (hw : Den rho w tw) (hev : EvalsTo tq tw tTrue) :
  EnvSat rho M (learn_stuck_m env q w).
Proof.
  unfold learn_stuck_m. sel_goal hteq.
  - destruct (v_eq1_sound hteq hq) as [tb [hfb ->]].
    pose proof (evalsTo_det _ _ _ _ hev (tree_eq_l2 tb tw)) as htr.
    pose proof (tree_eq_inv _ _ (eq_sym htr)) as ->.
    exact (assume_eq_pair_sound hE hfb hw).
  - sel_goal hsym; [| exact hE].
    destruct (v_is_sym_inv hsym) as [u ->].
    exact (envSat_push_pred hE (LSPred _ _ hw hq hev)).
Qed.

Lemma learn_negative_sound {rho : list Tree} {M : nat} {env q w tq tw r : Tree}
  (hE : EnvSat rho M env) (hq : Den rho q tq) (hw : Den rho w tw)
  (hev : EvalsTo tq tw r) (hne : r <> TLeaf) :
  EnvSat rho M (learn_negative_m env q w).
Proof.
  unfold learn_negative_m. sel_goal h; [| exact hE].
  destruct (v_eq1_sound h hq) as [tx [hx ->]].
  refine (envSat_push_eqs hE (LSNeq _ _ hx hw _)).
  intro E. subst tw. apply hne.
  exact (eq_trans (evalsTo_det _ _ _ _ hev (tree_eq_l2 tx tx)) (tree_eq_refl tx)).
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

Lemma v_wf_den {rho : list Tree} {v : Tree} (h : v_wf_m (lenT rho) v = TLeaf) : exists t, Den rho v t.
Proof.
  induction v as [| c ih | tag p _ ih il ir] using payloadInd; [discriminate | exists c; constructor |].
  cbn [v_wf_m] in h.
  sel_hyp h hs hh; rename hh into h.
  - apply tree_eq_inv in hs. subst tag.
    destruct (ih h) as [t ht]. exists (TStem t). constructor; assumption.
  - sel_hyp h hf hh; rename hh into h.
    + destruct (tagged_inv hf) as [v e]. injection e as -> ->.
      destruct (and_inv h) as [hp hc]. destruct (is_fork_inv hp) as [l [r ->]].
      destruct (and_inv hc) as [hl hr].
      destruct (il hl) as [x hx], (ir hr) as [y hy]. exists (TFork x y). constructor; assumption.
    + sel_hyp h hsym hh; rename hh into h.
      * destruct (v_is_sym_inv hsym) as [u e]. injection e as -> ->.
        destruct (and_inv h) as [hn ht], (symAt_nat_lt rho u hn ht) as [x hx].
        exists x. constructor; assumption.
      * destruct (and_inv h) as [he hc]. destruct (v_is_eq1_inv he) as [c e]. injection e as -> ->.
        destruct (ih hc) as [t ht]. exists (tree_eq_c1 t). constructor; assumption.
Qed.

Definition sealedFn head data := TFork (TStem head) (TFork TLeaf data).

Lemma deliver_sealed_inv {hd data B a T}
    (hr : Reaches (mDeliver (sealedFn hd data) (FS B a :: nil)) T) :
    exists pos, EvalsTo B a pos /\ EvalsTo (sealedFn hd data) pos T.
Proof.
  destruct B as [|b|l r]; [| |destruct l];
    try exact (proj1 (reaches_append_iff (MRun _ a nil) (FRes (sealedFn hd data) :: nil) T) hr).
  exists r. split; [apply evals_K|exact hr].
Qed.


Module Sequencing.
Import Effects.

Lemma eff_pure_eval (x : Tree) : EvalsTo t_eff_pure x (tEffPure x).
Proof. exact (eff_pure_l1 x). Qed.

Definition Seq (m thunk r : Tree) := EvalsTo2 t_and_then m thunk r.
Definition resumeWith (k thunk : Tree) := compose_m (sealedFn t_and_then thunk) k.

Lemma sealed_eval {f x a r y} (e : EvalsTo f x y) :
    EvalsTo (sealedFn f a) x r <-> EvalsTo y a r.
Proof.
  split; intro h.
  - destruct (reaches_evals_inv (reaches_S_inv h)) as [y' [e' rest]].
    rewrite (evalsTo_det _ _ _ _ e' e) in rest. exact (deliver_S_K_inv rest).
  - exact (evals_S e (evals_K a x) h).
Qed.

(* Keep the outer suffix exact. An observer outside and_then can
   distinguish a pending operation from a successful continuation. *)
Lemma and_then_to (m : Machine) (t r : Tree) :
    Reaches (appendStack (FRes t_and_then :: FTo t :: nil) m) r <->
    exists a, Reaches m a /\ Seq a t r.
Proof.
  rewrite reaches_append_iff. split.
  - intros [a [ha e]]. exists a. split; [exact ha | ].
    exact (proj1 (reaches_append_iff (mStart t_and_then a) (FTo t :: nil) r) e).
  - intros [a [ha e]]. exists a. split; [exact ha | ].
    exact (proj2 (reaches_append_iff (mStart t_and_then a) (FTo t :: nil) r) e).
Qed.

Lemma and_then_s (m : Machine) (b x r : Tree) :
    Reaches (appendStack (FRes t_and_then :: FS b x :: nil) m) r <->
    exists a t, Reaches m a /\ EvalsTo b x t /\ Seq a t r.
Proof.
  rewrite reaches_append_iff. split.
  - intros [a [ha e]].
    destruct (reaches_evals_inv (f:=t_and_then) (x:=a) (fs:=FS b x :: nil) e) as [f [hf rest]].
    rewrite (evalsTo_det _ _ _ _ hf (and_then_l1 a)) in rest.
    destruct (deliver_sealed_inv rest) as [t [et es]].
    exists a, t. split; [exact ha | split; [exact et | ]].
    eexists. split; [apply and_then_l1 | exact es].
  - intros [a [t [ha [et [f [hf es]]]]]]. exists a. split; [exact ha | ].
    apply (reaches_of_evalsTo _ _ _ (FS b x :: nil) r hf). apply deliver_S_lazy.
    exact (reaches_of_evalsTo b x t (FRes f :: nil) r et es).
Qed.

Lemma seq_eval {m t r} : Seq m t r <-> EvalsTo (and_next_m t_and_then m t) tTrue r.
Proof.
  pose proof (and_then_l1 m) as e.
  pose proof (sealed_eval (a := tTrue) (r := r) (and_next_l3 t_and_then m t)) as step.
  split.
  - intros [f [hf h]]. rewrite (evalsTo_det _ _ _ _ hf e) in h. exact (proj1 step h).
  - intro h. exists (and_then_m m). split; [exact e | exact (proj2 step h)].
Qed.

Lemma resume_eval {k t r} :
    EvalsTo (resumeWith k t) tTrue r <-> exists u, EvalsTo k tTrue u /\ Seq u t r.
Proof.
  split.
  - intro h. destruct (reaches_evals_inv (reaches_S_inv h)) as [f [hf rest]].
    rewrite (evalsTo_det _ _ _ _ hf (evals_K _ _)) in rest.
    destruct (deliver_sealed_inv rest) as [u [hu h']].
    exists u. split; [exact hu|]. exists (and_then_m u). split; [apply and_then_l1|].
    exact (proj1 (sealed_eval (and_then_l1 u)) h').
  - intros [u [hu [f [hf h]]]]. exact (evals_S (evals_K _ _) hu (proj2 (sealed_eval hf) h)).
Qed.

Lemma seq_op {op k t} : Seq (tEffOp op k) t (tEffOp op (resumeWith k t)).
Proof. apply seq_eval. exact (evals_K _ _). Qed.

Lemma seq_det {m t r s} (a : Seq m t r) (b : Seq m t s) : r = s.
Proof. exact (evalsTo_det _ _ _ _ (proj1 seq_eval a) (proj1 seq_eval b)). Qed.

Lemma classify (m : Tree) :
    m = tTrue \/ m = tEffPure tTrue \/ IsEffOp m \/
    (m <> tTrue /\ m <> tEffPure tTrue /\ ~ IsEffOp m).
Proof.
  destruct (treeEq m tTrue) eqn:ht; [left; apply treeEq_iff; exact ht|right].
  destruct (treeEq m (tEffPure tTrue)) eqn:he; [left; apply treeEq_iff; exact he|right].
  assert (nt : m <> tTrue) by (intro e; subst; discriminate).
  assert (ne : m <> tEffPure tTrue) by (intro e; subst; discriminate).
  destruct m as [|x|[|x|[|x|a b] op] k];
    first [left; do 2 eexists; reflexivity | right; split; [exact nt|split; [exact ne|intros [? [? e]]; discriminate]]].
Qed.

Lemma seq_false {m t} (ht : m <> tTrue) (he : m <> tEffPure tTrue) (ho : ~ IsEffOp m) :
    Seq m t tFalse.
Proof.
  assert (hop : is_eff_op_m m <> TLeaf).
  { destruct m as [|x|[|x|[|x|a b] op] k]; try discriminate.
    intro. apply ho. do 2 eexists. reflexivity. }
  apply seq_eval. unfold and_next_m. rewrite (selT_neg hop).
  assert (hl : is_leaf_m m <> TLeaf) by (intro e; exact (ht (is_leaf_inv e))).
  unfold tEffPure, tTrue, tFalse in he.
  rewrite (selT_neg hl), (tree_eq_ne he). exact (evals_K _ _).
Qed.

Lemma EffK_and_then {pi w m t} :
    (exists r, Seq m t r /\ EffK pi w r) <->
    EffK pi w m /\ exists y, EvalsTo t tTrue y /\ EffK pi w y.
Proof.
  split.
  - intros [r [e ok]]. revert m e.
    induction ok as [| |A F f c r p ev tail ih| j X c r p ev tail ih | A B w' c r p ev tail ih];
      intros m e; destruct (classify m) as [-> | [-> | [[op [k ->]] | [a [b c']]]]].
    all: try solve [split; [constructor | eexists; split; [exact (proj1 seq_eval e) | econstructor; eassumption]]].
    all: try solve [discriminate (seq_det e (seq_false a b c'))].
    all: pose proof (seq_det e seq_op) as eq; try discriminate.
    all: unfold tEffOp in eq; injection eq as e1 e2; subst op c;
      destruct (proj1 resume_eval ev) as [u [eu es]];
      destruct (ih u es) as [left right]; split; [econstructor; eassumption | exact right].
  - intros [ok [y [ey hy]]].
    induction ok as [| |A F f c r p ev tail ih | j X c r p ev tail ih | A B w' c r p ev tail ih].
    all: try solve [exists y; split; [apply seq_eval; exact ey | exact hy]].
    all: destruct ih as [z [ez hz]]; eexists; split; [apply seq_op|];
      assert (hr : EvalsTo (resumeWith c t) tTrue z) by (apply resume_eval; exists r; split; assumption);
      econstructor; eassumption.
Qed.

Lemma EffUpK_and_then_iff {lo up m t} :
    (exists r, Seq m t r /\ EffUpK lo up r) <->
    EffUpK lo up m /\ exists y, EvalsTo t tTrue y /\ EffUpK lo up y.
Proof. exact EffK_and_then. Qed.

Lemma EffSem_iff {lower lvl r P} (h : EffSem lower lvl r P) :
    forall Q, (P <-> Q) -> EffSem lower lvl r Q.
Proof.
  refine (EffSem_ind' _ _ (fun _ _ _ => True)
    (fun r P _ => forall Q, (P <-> Q) -> EffSem lower lvl r Q)
    (fun _ _ _ => True) _ _ _ _ _ _ _ _ _ _ h).
  - intros. exact I.
  - intros p hp Q e. exact (pure_t _ _ Q (proj1 e hp)).
  - intros p hp Q e. exact (eff_t _ _ Q (proj1 e hp)).
  - intros u p ht he ho hp Q e. exact (other _ _ u Q ht he ho (fun q => hp (proj2 e q))).
  - intros op k H p head _ hh ht _ ih Q e.
    exact (step_op _ _ _ _ _ _ head (fun q => hh (proj2 e q)) (fun q => ht (proj2 e q))
      (fun h r ev => ih h r ev Q e)).
  - intros. exact I.
  - intros. exact I.
  - intros. exact I.
Qed.

(* Only force the second computation under the meaning of the first. *)
Lemma EffSem_and_then {lower lvl m P t} {Q : Prop} (h : EffSem lower lvl m P) :
    (P -> Q -> exists y, EvalsTo t tTrue y) ->
    (P -> forall y, EvalsTo t tTrue y -> EffSem lower lvl y Q) ->
    (P /\ Q -> exists r, Seq m t r) /\ (forall r, Seq m t r -> EffSem lower lvl r (P /\ Q)).
Proof.
  refine (EffSem_ind' _ _ (fun _ _ _ => True)
    (fun m P _ => (P -> Q -> exists y, EvalsTo t tTrue y) ->
      (P -> forall y, EvalsTo t tTrue y -> EffSem lower lvl y Q) ->
      (P /\ Q -> exists r, Seq m t r) /\ (forall r, Seq m t r -> EffSem lower lvl r (P /\ Q)))
    (fun _ _ _ => True) _ _ _ _ _ _ _ _ _ _ h).
  - intros. exact I.
  - intros R p term valid. split.
    + intros [_ q]. destruct (term p q) as [r e]. exists r. apply seq_eval. exact e.
    + intros r e. apply (EffSem_iff (valid p r (proj1 seq_eval e))). split; auto. intros [_ q]. exact q.
  - intros R p term valid. split.
    + intros [_ q]. destruct (term p q) as [r e]. exists r. apply seq_eval. exact e.
    + intros r e. apply (EffSem_iff (valid p r (proj1 seq_eval e))). split; auto. intros [_ q]. exact q.
  - intros u R ht he ho hp _ _. split.
    + intros [p _]. exfalso. exact (hp p).
    + intros r e. rewrite (seq_det e (seq_false ht he ho)).
      apply other; [discriminate | discriminate | intros [? [? eq]]; discriminate | intros [p _]; exact (hp p)].
  - intros op k H R head _ hh ht _ ih term valid. split.
    + intro. eexists. apply seq_op.
    + intros r e. rewrite (seq_det e seq_op).
      refine (step_op _ _ _ _ _ _ head (fun p => hh (proj1 p)) _ _).
      * intro p. destruct (ht (proj1 p)) as [u eu].
        destruct (proj1 (ih (hh (proj1 p)) u eu term valid) p) as [y ey].
        exists y. apply resume_eval. exists u. split; assumption.
      * intros g y ey. destruct (proj1 resume_eval ey) as [u [eu es]].
        exact (proj2 (ih g u eu term valid) y es).
  - intros. exact I.
  - intros. exact I.
  - intros. exact I.
Qed.

Lemma tySemEff_data (P : Tree) :
    EffTy 0 (Data_m P) (fun v => EvalsTo (Data_m P) v tTrue).
Proof.
  apply tySemEff_bool. intros v r h.
  change (EvalsTo (compose_m (tree_eq_c1 tTrue) P) v r) in h.
  destruct (reaches_evals_inv (reaches_S_inv h)) as [g [hg rest]].
  rewrite (evalsTo_det _ _ _ _ hg (evals_K _ _)) in rest.
  assert (hk : forall y, tree_eq_c1 tTrue <> TFork TLeaf y) by discriminate.
  destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [u [_ hu]].
  rewrite (evalsTo_det _ u r _ hu (tree_eq_l2 tTrue u)).
  apply tree_eq_bool.
Qed.

Lemma final_eq {rho f F x y} (hd : Den rho f F) (e : EvalsTo F x y)
    (test : returns_bool_m TLeaf f = TLeaf) : y = tTrue \/ y = tFalse.
Proof.
  destruct (comparison_sound hd test) as [a [_ ->]].
  rewrite (evalsTo_det _ _ _ _ e (tree_eq_l2 a x)). apply tree_eq_bool.
Qed.

Lemma final_stack {rho st fs} (hs : DenStack rho st fs) :
    forall f y r, returns_bool_m st f = TLeaf ->
      (returns_bool_m TLeaf f = TLeaf -> y = tTrue \/ y = tFalse) ->
      Reaches (mDeliver y fs) r -> r = tTrue \/ r = tFalse.
Proof.
  induction hs as [|a ta st fs ha hs ih|fn tfn st fs hf hs ih|b x tb tx st fs hb hx hs ih|g x tg tx st fs hg hx hs ih];
    intros f y r test curr e.
  - rewrite <- (reaches_done_inv e). exact (curr test).
  - destruct (reaches_evals_inv (f:=y) (x:=ta) (fs:=fs) e) as [z [_ ez]].
    exact (ih (TStem TLeaf) z r test ltac:(discriminate) ez).
  - destruct (reaches_evals_inv (f:=tfn) (x:=y) (fs:=fs) e) as [z [hz ez]].
    exact (ih fn z r test (final_eq hf hz) ez).
  - change (Reaches (mDeliver y ((FS tb tx :: nil) ++ fs)) r) in e.
    rewrite mDeliver_append in e.
    destruct (proj1 (reaches_append_iff _ _ _) e) as [z [_ ez]].
    exact (ih (TStem TLeaf) z r test ltac:(discriminate) ez).
  - destruct (reaches_evals_inv (f:=tg) (x:=tx) (fs:=FTo y :: fs) e) as [z [_ ez]].
    destruct (reaches_evals_inv (f:=z) (x:=y) (fs:=fs) ez) as [u [_ last]].
    exact (ih (TStem TLeaf) u r test ltac:(discriminate) last).
Qed.

Local Strategy opaque [m_resume_m m_step_env_m].

Lemma nat_bool (v : Tree) : Nat_m v = tTrue \/ Nat_m v = tFalse.
Proof. induction v as [|c|l _ r ih]; [left|right|destruct l; [exact ih|right|right]]; reflexivity. Qed.

Lemma decides_sound {rho n env v T steps} (he : EnvSat rho n env) (hd : Den rho v T)
    (test : decides_m (TFork env (lenT rho)) v steps = TLeaf) :
    EffTy 0 T (fun x => EvalsTo T x tTrue).
Proof.
  apply tySemEff_bool. intros x r e.
  pose proof (ext_app rho (x :: nil)) as ex.
  assert (inv : InvSim r (rho ++ x :: nil) (TFork N1 (TFork v (TFork (TFork N2 (lenT rho)) TLeaf)))).
  { right. eexists. split.
    - exact (DMRun _ (den_ext ex hd) (DSym _ (symAt_len rho x nil)) (DSNil _)).
    - exact e. }
  pose proof (m_steps_env_inv (envSat_ext ex he) steps inv) as hi.
  unfold decides_m in test. cbn [pair_fst_m pair_snd_m triT] in test.
  apply or_inv in test. destruct test as [h|test].
  { rewrite (tree_eq_inv _ _ h) in hd. rewrite (den_conc_inv hd) in e.
    rewrite (evalsTo_det _ _ _ _ e (Nat_l1 x)). apply nat_bool. }
  apply or_inv in test. destruct test as [h|test].
  { rewrite (tree_eq_inv _ _ h) in hd. rewrite (den_conc_inv hd) in e.
    rewrite (evalsTo_det _ _ _ _ e (Bool_l1 x)). destruct x as [|c|]; [|destruct c|]; first [left; reflexivity|right; reflexivity]. }
  apply or_inv in test. destruct test as [h|test].
  { rewrite (tree_eq_inv _ _ h) in hd. rewrite (den_conc_inv hd) in e.
    rewrite (evalsTo_det _ _ _ _ e (is_leaf_l1 x)). destruct x; first [left; reflexivity|right; reflexivity]. }
  apply or_inv in test. destruct test as [h|test].
  { rewrite (tree_eq_inv _ _ h) in hd. rewrite (den_conc_inv hd) in e.
    left. exact (evalsTo_det _ _ _ _ e (evals_K tTrue x)). }
  apply or_inv in test. destruct test as [h|test].
  { rewrite (tree_eq_inv _ _ h) in hd. rewrite (den_conc_inv hd) in e.
    left. exact (evalsTo_det _ _ _ _ e (tree_total x)). }
  remember (m_steps_env_go_m steps env TLeaf (TFork N1 (TFork v (TFork (TFork N2 (lenT rho)) TLeaf)))) as m in hi, test.
  clear Heqm.
  destruct hi as [-> | [M [hm hr]]]; [discriminate test |].
  destruct hm as [w t hv | f a st F A fs hf ha hs | f a st F A fs hf ha hs].
  - rewrite <- (reaches_done_inv hr).
    change (selT (tree_eq_m w (TStem TLeaf)) TLeaf (tree_eq_m w (TStem (TStem TLeaf))) = TLeaf) in test.
    destruct (or_inv test) as [h | h]; rewrite (tree_eq_inv _ _ h) in hv;
      [left | right]; exact (den_conc_inv hv).
  - destruct (reaches_evals_inv hr) as [y [hy ey]].
    exact (final_stack hs f y r test (final_eq hf hy) ey).
  - destruct (reaches_evals_inv hr) as [y [hy ey]].
    exact (final_stack hs f y r test (final_eq hf hy) ey).
Qed.

Lemma sem_constant {lower lvl r P} (h : EffSem lower lvl r P) :
    TySemEff lower lvl (TFork TLeaf r) (fun _ => P).
Proof.
  apply TyEff.
  - intros v _. exists r. apply evals_K.
  - intros v s e. rewrite (evalsTo_det _ _ _ _ e (evals_K r v)). exact h.
Qed.

Lemma tySemEff_valid {lower lvl T} :
    (exists P, TySemEff lower lvl T P) <->
    (forall v r, EvalsTo T v r -> exists Q, EffSem lower lvl r Q).
Proof.
  split.
  - intros [P hp] v r e. inversion hp as [T' P' ht hs]; subst.
    exists (P v). exact (hs v r e).
  - intros valid. exists (fun v => exists r Q, EvalsTo T v r /\ EffSem lower lvl r Q /\ Q).
    apply TyEff.
    + intros v [r [_ [e _]]]. exists r. exact e.
    + intros v r e. destruct (valid v r e) as [Q hQ].
      apply (EffSem_iff hQ). split.
      * intro q. exists r, Q. repeat split; assumption.
      * intros [s [R [es [hR p]]]]. rewrite (evalsTo_det _ _ _ _ es e) in hR.
        exact (proj1 (tySemEff_det _ _ (sem_constant hR) _ (sem_constant hQ) v) p).
Qed.

Lemma tySemEff_perform {lower lvl T} {op : Tree -> Tree} {P : Tree -> Prop}
    (he : forall v, EvalsTo T v (tEffOp (op v) t_eff_pure))
    (hs : forall v, OpSem lower lvl (op v) (P v)) : TySemEff lower lvl T P.
Proof.
  apply TyEff.
  - intros v _. eexists. exact (he v).
  - intros v r e. rewrite (evalsTo_det _ _ _ _ e (he v)).
    refine (step_op _ _ _ _ _ _ (hs v) (fun h => h) _ _).
    + intro. eexists. apply eff_pure_eval.
    + intros p y ey. rewrite (evalsTo_det _ _ _ _ ey (eff_pure_eval _)). apply eff_t. exact p.
Qed.

Lemma pi_eval (A F f : Tree) : EvalsTo (tPi A F) f (tEffOp (tTyForall A F f) t_eff_pure).
Proof. exact (Pi_l3 A F f). Qed.

Lemma w_eval (A B w : Tree) : EvalsTo (tW A B) w (tEffOp (tTyInW A B w) t_eff_pure).
Proof. exact (W_l3 A B w). Qed.

Lemma tySemEff_pi {lower lvl A F PA Q} (ha : TySemEff lower lvl A PA)
    (tot : forall a, PA a -> exists B, EvalsTo F a B)
    (hb : forall a B, PA a -> EvalsTo F a B -> TySemEff lower lvl B (Q a)) :
    TySemEff lower lvl (tPi A F) (ForallSem PA Q).
Proof.
  apply (tySemEff_perform (op := tTyForall A F)).
  - apply pi_eval.
  - intro f. exact (op_forall _ _ A F f PA Q ha tot hb).
Qed.

Lemma tySemEff_w {lower lvl A F PA Q} (ha : TySemEff lower lvl A PA)
    (tot : forall a, PA a -> exists B, EvalsTo F a B)
    (hb : forall a B, PA a -> EvalsTo F a B -> TySemEff lower lvl B (Q a)) :
    TySemEff lower lvl (tW A F) (WSem PA Q).
Proof.
  apply (tySemEff_perform (op := tTyInW A F)).
  - apply w_eval.
  - intro w. exact (op_w _ _ A F w PA Q ha tot hb).
Qed.

Lemma tySemEff_univ {lower : nat -> Tree -> Prop} {lvl j} (lt : j < lvl) :
    TySemEff lower lvl (tUniv j) (lower j).
Proof.
  apply (tySemEff_perform (op := tTyInUniv j)).
  - intro X. exact (Universe_l2 (natToTree j) X).
  - intro X. exact (op_univ _ _ j X lt).
Qed.

Lemma tySemEff_request_lt {lower lvl T P v j X k} (h : TySemEff lower lvl T P)
    (e : EvalsTo T v (tEffOp (tTyInUniv j X) k)) : j < lvl.
Proof.
  inversion h as [T' P' ht sem]; subst.
  pose proof (sem v _ e) as hr. inversion hr as [| | ? ? _ _ no |op c H R head]; subst.
  - exfalso. apply no. do 2 eexists. reflexivity.
  - inversion head; subst.
    match goal with e : natToTree _ = natToTree _ |- _ => apply natToTree_inj in e; subst end.
    assumption.
Qed.

Lemma tySemEff_no_curry {lower lvl} : forall T P, TySemEff lower lvl T P ->
    forall F f k, ~ EvalsTo T f (tEffOp (tTyForall T F f) k).
Proof.
  refine (TyEff_ind' lower lvl
    (fun T _ _ => forall F f k, ~ EvalsTo T f (tEffOp (tTyForall T F f) k))
    (fun r _ _ => forall T F f k, r = tEffOp (tTyForall T F f) k -> ~ EvalsTo T f r)
    (fun op _ _ => forall T F f k, op = tTyForall T F f -> ~ EvalsTo T f (tEffOp op k))
    _ _ _ _ _ _ _ _).
  - intros T P _ _ ih F f k e. exact (ih f _ e T F f k eq_refl e).
  - intros P p T F f k eq. discriminate.
  - intros P p T F f k eq. discriminate.
  - intros r P _ _ no _ T F f k eq. exfalso. exact (no (ex_intro _ _ (ex_intro _ _ eq))).
  - intros op cont H P _ ih _ _ _ _ T F f k eq.
    unfold tEffOp in eq. injection eq as -> ->. exact (ih T F f k eq_refl).
  - intros A F f PA Q _ ih _ _ _ T G g k eq.
    unfold tTyForall in eq. injection eq as -> -> ->. exact (ih G g k).
  - intros j X lt T F f k eq. discriminate.
  - intros A B w PA Q _ _ _ _ _ T F f k eq. discriminate.
Qed.
Lemma valid_eff_ty {lvl T} (valid : forall v r, EvalsTo T v r -> ValidEff lvl r) :
    exists P, EffTy lvl T P.
Proof. exact (proj2 tySemEff_valid valid). Qed.

(* The canonical meaning for a thunk needs no decision about termination
   or about its guard. Only the observation of a result needs the guard. *)
Local Lemma guarded {lvl t} {H : Prop}
    (valid : H -> forall y, EvalsTo t tTrue y -> ValidEff lvl y) :
    exists Q : Prop, (Q -> exists y, EvalsTo t tTrue y) /\
      (H -> forall y, EvalsTo t tTrue y -> EffSem (EffTyUpto lvl) lvl y Q).
Proof.
  exists (exists y R, EvalsTo t tTrue y /\ EffSem (EffTyUpto lvl) lvl y R /\ R).
  split.
  - intros [y [_ [e _]]]. exists y. exact e.
  - intros h y e. destruct (valid h y e) as [R hr].
    apply (EffSem_iff hr). split.
    + intro p. exists y, R. repeat split; assumption.
    + intros [z [S [ez [hs p]]]]. rewrite (evalsTo_det _ _ _ _ ez e) in hs.
      exact (proj1 (tySemEff_det _ _ (sem_constant hs) _ (sem_constant hr) tTrue) p).
Qed.

Lemma ValidEff_op {lvl op k H} (head : OpSem (EffTyUpto lvl) lvl op H)
    (tail : H -> forall y, EvalsTo k tTrue y -> ValidEff lvl y) :
    ValidEff lvl (tEffOp op k).
Proof.
  destruct (guarded tail) as [Q [term sem]]. exists (H /\ Q).
  refine (step_op _ _ _ _ _ _ head (fun p => proj1 p) (fun p => term (proj2 p)) _).
  intros h y e. apply (EffSem_iff (sem h y e)). split.
  - intro q. split; assumption.
  - intros [_ q]. exact q.
Qed.

Lemma ValidEff_and_then {lvl m P t r} (sem : EffSem (EffTyUpto lvl) lvl m P)
    (tail : P -> forall y, EvalsTo t tTrue y -> ValidEff lvl y) (e : Seq m t r) :
    ValidEff lvl r.
Proof.
  destruct (guarded tail) as [Q [term valid]].
  exists (P /\ Q). exact (proj2 (EffSem_and_then sem (fun _ => term) valid) r e).
Qed.

Lemma EffLoK_and_then {lo up m t y} (first : EffLoK lo up m)
    (e : EvalsTo t tTrue y) (second : EffLoK lo up y) :
    exists r, Seq m t r /\ EffLoK lo up r.
Proof. apply EffK_and_then. split; [exact first | exists y; split; assumption]. Qed.

Lemma EffUpK_and_then_inv {lo up m t r} (e : Seq m t r) (ok : EffUpK lo up r) :
    EffUpK lo up m /\ exists y, EvalsTo t tTrue y /\ EffUpK lo up y.
Proof. apply EffUpK_and_then_iff. exists r. split; assumption. Qed.

(* Both facts learned by StepHyp are typings. Neither grants a rewrite
   of the application to literal true. *)
Lemma BUp_and_then_inv {n T v A a t} (h : Effects.BUp (S n) T v)
    (split : forall r, EvalsTo T v r -> exists m, EvalsTo A a m /\ Seq m t r) :
    Effects.BUp (S n) A a /\ Effects.BUp (S n) t tTrue.
Proof.
  destruct h as [[r [e ok]] _]. destruct (split r e) as [m [first seq]].
  destruct (EffUpK_and_then_inv seq ok) as [left [y [second right]]].
  exact (conj (BUp_of_effUpK first left) (BUp_of_effUpK second right)).
Qed.

Lemma BLo_and_then {n T v A a t} (first : Effects.BLo (S n) A a)
    (second : Effects.BUp (S n) A a -> Effects.BLo (S n) t tTrue)
    (join : forall m r, EvalsTo A a m -> Seq m t r -> EvalsTo T v r) : Effects.BLo (S n) T v.
Proof.
  destruct (BLo_effLoK first) as [m [e left]].
  destruct (BLo_effLoK (second (Effects.BLo_BUp _ _ _ first))) as [y [ey right]].
  destruct (EffLoK_and_then left ey right) as [r [seq ok]].
  left. exists r. split; [exact (join m r e seq) | exact ok].
Qed.

Lemma ValidEff_and_then_typed {n lvl A a m t r} (first : EvalsTo A a m)
    (valid : ValidEff lvl m) (second : Effects.BUp n A a -> forall y, EvalsTo t tTrue y -> ValidEff lvl y)
    (seq : Seq m t r) : ValidEff lvl r.
Proof.
  destruct valid as [P sem].
  exact (ValidEff_and_then sem (fun p => second (BUp_of_success first sem p n)) seq).
Qed.

Lemma BLo_univ_inv {T n lvl} (h : Effects.BLo n (tUniv lvl) T) : exists P, EffTy lvl T P.
Proof.
  destruct (BLo_effLoK (Effects.BLo_le (le_S _ _ (le_n n)) _ _ h)) as [r [er ok]].
  assert (uni : EvalsTo (tUniv lvl) T (tEffOp (tTyInUniv lvl T) t_eff_pure)).
  { exact (Universe_l2 (natToTree lvl) T). }
  rewrite (evalsTo_det _ _ _ _ er uni) in ok.
  inversion ok; subst.
  match goal with eq : natToTree _ = natToTree _ |- _ =>
    apply natToTree_inj in eq; subst; assumption
  end.
Qed.

Lemma no_rogue_univ {T v X k n lvl j} (bound : lvl <= j)
    (e : EvalsTo T v (tEffOp (tTyInUniv j X) k)) :
    ~ Effects.BLo n (tUniv lvl) T.
Proof.
  intro h. destruct (BLo_univ_inv h) as [P ht].
  exact (nat_lt_irrefl j (nat_le_trans (S j) lvl j (tySemEff_request_lt ht e) bound)).
Qed.

Lemma no_curry_type {T f F k n lvl} (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) :
    ~ Effects.BLo n (tUniv lvl) T.
Proof.
  intro h. destruct (BLo_univ_inv h) as [P ht].
  exact (tySemEff_no_curry T P ht F f k e).
Qed.

(* Applying the candidate to itself would have to produce a member of Empty. *)
Lemma no_curry_inhabitant {T f F k n}
    (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) (empty : EvalsTo F f tEmpty) :
    ~ Effects.BLo n T f.
Proof.
  intro h.
  destruct (BLo_effLoK (Effects.BLo_le (le_S _ _ (le_n n)) _ _ h)) as [r [er ok]].
  rewrite (evalsTo_det _ _ _ _ er e) in ok. inversion ok; subst.
  match goal with
  | app : PiLo _ _ _ _ _ |- _ =>
      destruct (app f (Effects.BLo_BUp n T f h)) as [U [y [ht [_ hy]]]]
  end.
  rewrite (evalsTo_det _ _ _ _ ht empty) in hy.
  destruct (BLo_effLoK (Effects.BLo_le (le_S _ _ (le_n n)) _ _ hy)) as [s [ey good]].
  rewrite (evalsTo_det _ _ _ _ ey (evals_K tFalse y)) in good. inversion good.
Qed.

End Sequencing.
