(*
  Disp Verified Seed (`T_0`): what the checker's helper functions mean (Rocq 9)
  ============================================================================
  Works on the host functions of `SeedLift.v` (the `*_m` models), never on trees.

  A symbolic value (`Val`) stands for a concrete tree once every symbol is given one:
  `Den rho v t` says value `v` denotes tree `t` under the grounding `rho` (symbol `i` is
  the `i`-th entry of `rho`). `EnvSat rho n env` says `rho` makes every assumption recorded
  in `env` true, with the function assumptions read at level `n` (see `Sem.v`).
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispSeed Require Import Tree SeedTree Lift SeedLift Spec Sem.
Import SeedTree SeedLift.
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

(* ================================================================ *)
(* Booleans and selection                                           *)
(* ================================================================ *)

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

(* Case split on the outermost `selT` of the goal. *)
Ltac sel_goal hc :=
  match goal with
  | |- context [selT ?c ?a ?b] => pattern (selT c a b); apply selT_ind; intro hc; cbv beta
  end.

(* Case split on a hypothesis `h : selT c a b = r`. *)
Ltac sel_hyp h hc := destruct (selT_cases h) as [[hc ?h] | [hc ?h]]; clear h.

Lemma and_inv {c x : Tree} (h : selT c x (TStem TLeaf) = TLeaf) : c = TLeaf /\ x = TLeaf.
Proof. destruct c; [split; [reflexivity | exact h] | discriminate h | discriminate h]. Qed.

Lemma or_inv {c x : Tree} (h : selT c TLeaf x = TLeaf) : c = TLeaf \/ x = TLeaf.
Proof. destruct c; [left; reflexivity | right; exact h | right; exact h]. Qed.

Lemma not_inv {c : Tree} (h : selT c (TStem TLeaf) TLeaf = TLeaf) : c <> TLeaf.
Proof. destruct c; [discriminate h | discriminate | discriminate]. Qed.

(* `not(c)` is false, so `c` holds. *)
Lemma not_false_inv {c : Tree} (h : selT c (TStem TLeaf) TLeaf <> TLeaf) : c = TLeaf.
Proof.
  destruct c; [reflexivity | exfalso; apply h; reflexivity | exfalso; apply h; reflexivity].
Qed.

Lemma is_leaf_inv {v : Tree} (h : is_leaf_m v = TLeaf) : v = TLeaf.
Proof. destruct v; [reflexivity | discriminate h | discriminate h]. Qed.

Lemma is_stem_inv {v : Tree} (h : is_stem_m v = TLeaf) : exists c, v = TStem c.
Proof. destruct v as [| c | a b]; [discriminate h | exists c; reflexivity | discriminate h]. Qed.

Lemma is_fork_inv {v : Tree} (h : is_fork_m v = TLeaf) : exists a b, v = TFork a b.
Proof.
  destruct v as [| c | a b]; [discriminate h | discriminate h | exists a, b; reflexivity].
Qed.

Lemma tree_eq_refl : forall a, tree_eq_m a a = TLeaf.
Proof.
  induction a as [| xs IH | xl IHl xr IHr].
  - reflexivity.
  - exact IH.
  - change (selT (tree_eq_m xl xl) (tree_eq_m xr xr) (TStem TLeaf) = TLeaf).
    rewrite IHl, IHr. reflexivity.
Qed.

Lemma tree_eq_inv : forall a b, tree_eq_m a b = TLeaf -> a = b.
Proof.
  induction a as [| xs IH | xl IHl xr IHr]; intros b h.
  - symmetry. exact (is_leaf_inv h).
  - destruct b as [| c | u w]; [discriminate h | | discriminate h].
    rewrite (IH c h). reflexivity.
  - destruct b as [| c | u w]; [discriminate h | discriminate h |].
    destruct (and_inv (c := tree_eq_m xl u) (x := tree_eq_m xr w) h) as [h1 h2].
    rewrite (IHl u h1), (IHr w h2). reflexivity.
Qed.

Lemma tree_eq_bool : forall a b, tree_eq_m a b = TLeaf \/ tree_eq_m a b = TStem TLeaf.
Proof.
  induction a as [| xs IH | xl IHl xr IHr]; intros b.
  - destruct b; [left | right | right]; reflexivity.
  - destruct b as [| c | u w]; [right; reflexivity | exact (IH c) | right; reflexivity].
  - destruct b as [| c | u w]; [right; reflexivity | right; reflexivity |].
    change (selT (tree_eq_m xl u) (tree_eq_m xr w) (TStem TLeaf) = TLeaf \/
      selT (tree_eq_m xl u) (tree_eq_m xr w) (TStem TLeaf) = TStem TLeaf).
    destruct (IHl u) as [h | h]; rewrite h; [exact (IHr w) | right; reflexivity].
Qed.

Lemma tree_eq_ne {a b : Tree} (h : a <> b) : tree_eq_m a b = TStem TLeaf.
Proof.
  destruct (tree_eq_bool a b) as [h1 | h1]; [exfalso; exact (h (tree_eq_inv a b h1)) | exact h1].
Qed.

(* ================================================================ *)
(* Groundings and denotation of symbolic values                     *)
(* ================================================================ *)

(* Symbol `u` (a numeral) is the `u`-th entry of the grounding. *)
Fixpoint symAt (rho : list Tree) (u : Tree) {struct rho} : option Tree :=
  match rho with
  | nil => None
  | a :: r =>
    match u with
    | TLeaf => Some a
    | TFork TLeaf u' => symAt r u'
    | _ => None
    end
  end.

(* The next unused symbol. *)
Fixpoint lenT (rho : list Tree) : Tree :=
  match rho with
  | nil => TLeaf
  | _ :: r => TFork TLeaf (lenT r)
  end.

Lemma app_nil_r_t : forall (l : list Tree), l ++ nil = l.
Proof. induction l as [| a l IH]; simpl; [reflexivity | rewrite IH; reflexivity]. Qed.

Lemma app_assoc_t : forall (l m n : list Tree), (l ++ m) ++ n = l ++ (m ++ n).
Proof. induction l as [| a l IH]; intros m n; simpl; [reflexivity | rewrite IH; reflexivity]. Qed.

Lemma symAt_append : forall (rho : list Tree) (u : Tree) (e : list Tree) (t : Tree),
  symAt rho u = Some t -> symAt (rho ++ e) u = Some t.
Proof.
  induction rho as [| a r IH]; intros u e t h.
  - discriminate h.
  - destruct u as [| c | x u']; [exact h | discriminate h |].
    destruct x; [exact (IH u' e t h) | discriminate h | discriminate h].
Qed.

Lemma symAt_len : forall (rho : list Tree) (a : Tree) (e : list Tree),
  symAt (rho ++ a :: e) (lenT rho) = Some a.
Proof. induction rho as [| x r IH]; intros a e; [reflexivity | exact (IH a e)]. Qed.

Lemma symAt_len1 : forall (rho : list Tree) (a b : Tree) (e : list Tree),
  symAt (rho ++ a :: b :: e) (TFork TLeaf (lenT rho)) = Some b.
Proof. induction rho as [| x r IH]; intros a b e; [reflexivity | exact (IH a b e)]. Qed.

Lemma lenT_snoc : forall (rho : list Tree) (a : Tree),
  lenT (rho ++ a :: nil) = TFork TLeaf (lenT rho).
Proof.
  induction rho as [| x r IH]; intros a; [reflexivity |].
  change (TFork TLeaf (lenT (r ++ a :: nil)) = TFork TLeaf (TFork TLeaf (lenT r))).
  rewrite IH. reflexivity.
Qed.

Lemma lenT_snoc2 : forall (rho : list Tree) (a b : Tree),
  lenT (rho ++ a :: b :: nil) = TFork TLeaf (TFork TLeaf (lenT rho)).
Proof.
  induction rho as [| x r IH]; intros a b; [reflexivity |].
  change (TFork TLeaf (lenT (r ++ a :: b :: nil)) =
    TFork TLeaf (TFork TLeaf (TFork TLeaf (lenT r)))).
  rewrite IH. reflexivity.
Qed.

Definition Ext (rho rho' : list Tree) : Prop := exists e, rho' = rho ++ e.

Lemma ext_refl (rho : list Tree) : Ext rho rho.
Proof. exists nil. symmetry. apply app_nil_r_t. Qed.

Lemma ext_app (rho e : list Tree) : Ext rho (rho ++ e).
Proof. exists e. reflexivity. Qed.

Lemma ext_trans {r1 r2 r3 : list Tree} (h1 : Ext r1 r2) (h2 : Ext r2 r3) : Ext r1 r3.
Proof.
  destruct h1 as [e1 h1]. destruct h2 as [e2 h2]. subst r2. subst r3.
  exists (e1 ++ e2). apply app_assoc_t.
Qed.

Lemma symAt_ext {rho rho' : list Tree} (he : Ext rho rho') {u t : Tree}
  (h : symAt rho u = Some t) : symAt rho' u = Some t.
Proof. destruct he as [e he]. subst rho'. apply symAt_append. exact h. Qed.

(* `Den rho v t`: the symbolic value `v` denotes the tree `t` under grounding `rho`. *)
Inductive Den (rho : list Tree) : Tree -> Tree -> Prop :=
  | DConc : forall t, Den rho (TStem t) t
  | DStemv : forall c t, Den rho c t -> Den rho (TFork TLeaf c) (TStem t)
  | DForkv : forall l r a b, Den rho l a -> Den rho r b ->
      Den rho (TFork N1 (TFork l r)) (TFork a b)
  | DSym : forall u t, symAt rho u = Some t -> Den rho (TFork N2 u) t
  | DCall : forall f x tf tx t, Den rho f tf -> Den rho x tx -> EvalsTo tf tx t ->
      Den rho (TFork N3 (TFork f x)) t.
Arguments DConc {rho} t.
Arguments DStemv {rho c t} _.
Arguments DForkv {rho l r a b} _ _.
Arguments DSym {rho u t} _.
Arguments DCall {rho f x tf tx t} _ _ _.

Lemma den_ext {rho rho' : list Tree} (he : Ext rho rho') {v t : Tree} (h : Den rho v t) :
  Den rho' v t.
Proof.
  induction h as [t | c t h IH | l r a b h1 IH1 h2 IH2 | u t h | f x tf tx t h1 IH1 h2 IH2 hev].
  - apply DConc.
  - apply DStemv. exact IH.
  - apply DForkv; assumption.
  - apply DSym. exact (symAt_ext he h).
  - exact (DCall IH1 IH2 hev).
Qed.

Lemma den_det {rho : list Tree} {v t1 : Tree} (h1 : Den rho v t1) :
  forall t2, Den rho v t2 -> t1 = t2.
Proof.
  induction h1 as [t | c t h IH | l r a b ha IHa hb IHb | u t h | f x tf tx t hf IHf hx IHx hev];
    intros t2 h2; inversion h2; subst.
  - reflexivity.
  - f_equal. apply IH. assumption.
  - f_equal; [apply IHa | apply IHb]; assumption.
  - congruence.
  - match goal with
    | [ h3 : Den rho f ?tf', h4 : Den rho x ?tx', h5 : EvalsTo ?tf' ?tx' t2 |- _ ] =>
      rewrite <- (IHf _ h3) in h5; rewrite <- (IHx _ h4) in h5;
      exact (evalsTo_det _ _ _ _ hev h5)
    end.
Qed.

Lemma den_conc_inv {rho : list Tree} {c t : Tree} (h : Den rho (TStem c) t) : t = c.
Proof. inversion h. reflexivity. Qed.

Lemma den_stemv_inv {rho : list Tree} {c t : Tree} (h : Den rho (TFork TLeaf c) t) :
  exists t', t = TStem t' /\ Den rho c t'.
Proof. inversion h; subst. eexists. split; [reflexivity | assumption]. Qed.

Lemma den_forkv_inv {rho : list Tree} {p t : Tree} (h : Den rho (TFork N1 p) t) :
  exists l r a b, p = TFork l r /\ t = TFork a b /\ Den rho l a /\ Den rho r b.
Proof.
  inversion h; subst. do 4 eexists.
  split; [reflexivity |]. split; [reflexivity |]. split; assumption.
Qed.

Lemma den_sym_inv {rho : list Tree} {u t : Tree} (h : Den rho (TFork N2 u) t) :
  symAt rho u = Some t.
Proof. inversion h; subst. assumption. Qed.

Lemma den_call_inv {rho : list Tree} {p t : Tree} (h : Den rho (TFork N3 p) t) :
  exists f x tf tx, p = TFork f x /\ Den rho f tf /\ Den rho x tx /\ EvalsTo tf tx t.
Proof.
  inversion h; subst. do 4 eexists.
  split; [reflexivity |]. split; [eassumption |]. split; eassumption.
Qed.

(* ================================================================ *)
(* Shape tests on symbolic values                                   *)
(* ================================================================ *)

Lemma v_is_stem_v_inv {v : Tree} (h : v_is_stem_v_m v = TLeaf) : exists c, v = TFork TLeaf c.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_fork_inv h1) as [a [b e]]. subst v.
  assert (e : a = TLeaf) by exact (tree_eq_inv _ _ h2). subst a.
  exists b. reflexivity.
Qed.

Lemma v_is_fork_v_inv {v : Tree} (h : v_is_fork_v_m v = TLeaf) : exists p, v = TFork N1 p.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_fork_inv h1) as [a [b e]]. subst v.
  assert (e : a = N1) by exact (tree_eq_inv _ _ h2). subst a.
  exists b. reflexivity.
Qed.

Lemma v_is_sym_inv {v : Tree} (h : v_is_sym_m v = TLeaf) : exists u, v = TFork N2 u.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_fork_inv h1) as [a [b e]]. subst v.
  assert (e : a = N2) by exact (tree_eq_inv _ _ h2). subst a.
  exists b. reflexivity.
Qed.

Lemma v_is_call_inv {v : Tree} (h : v_is_call_m v = TLeaf) : exists p, v = TFork N3 p.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_fork_inv h1) as [a [b e]]. subst v.
  assert (e : a = N3) by exact (tree_eq_inv _ _ h2). subst a.
  exists b. reflexivity.
Qed.

Lemma v_is_leaf_sound {rho : list Tree} {v t : Tree}
  (h : v_is_leaf_m v = TLeaf) (hd : Den rho v t) : t = TLeaf.
Proof.
  destruct (and_inv h) as [h1 h2]. destruct (is_stem_inv h1) as [c e]. subst v.
  assert (e : c = TLeaf) by exact (is_leaf_inv h2). subst c.
  exact (den_conc_inv hd).
Qed.

Lemma v_is_stem_sound {rho : list Tree} {v t : Tree}
  (h : v_is_stem_m v = TLeaf) (hd : Den rho v t) :
  exists c, t = TStem c /\ Den rho (v_child_m v) c.
Proof.
  destruct (or_inv h) as [h1 | h2].
  - destruct (v_is_stem_v_inv h1) as [c e]. subst v.
    destruct (den_stemv_inv hd) as [t' [e hc]]. subst t.
    exists t'. split; [reflexivity | exact hc].
  - destruct (and_inv h2) as [h3 h4]. destruct (is_stem_inv h3) as [c e]. subst v.
    destruct (is_stem_inv h4) as [c' hc'].
    assert (e : c = TStem c') by exact hc'. subst c.
    rewrite (den_conc_inv hd).
    exists c'. split; [reflexivity | exact (DConc c')].
Qed.

Lemma v_is_fork_sound {rho : list Tree} {v t : Tree}
  (h : v_is_fork_m v = TLeaf) (hd : Den rho v t) :
  exists a b, t = TFork a b /\ Den rho (v_left_m v) a /\ Den rho (v_right_m v) b.
Proof.
  destruct (or_inv h) as [h1 | h2].
  - destruct (v_is_fork_v_inv h1) as [p e]. subst v.
    destruct (den_forkv_inv hd) as [l [r [a [b [e1 [e2 [hl hr]]]]]]]. subst p. subst t.
    exists a, b. split; [reflexivity |]. split; [exact hl | exact hr].
  - destruct (and_inv h2) as [h3 h4]. destruct (is_stem_inv h3) as [c e]. subst v.
    destruct (is_fork_inv h4) as [a [b hc']].
    assert (e : c = TFork a b) by exact hc'. subst c.
    rewrite (den_conc_inv hd).
    exists a, b. split; [reflexivity |]. split; [exact (DConc a) | exact (DConc b)].
Qed.

Lemma v_k_shaped_sound {rho : list Tree} {v t : Tree}
  (h : v_k_shaped_m v = TLeaf) (hd : Den rho v t) :
  exists w, t = TFork TLeaf w /\ Den rho (v_right_m v) w.
Proof.
  destruct (and_inv h) as [h1 h2].
  destruct (v_is_fork_sound h1 hd) as [a [b [e [hl hr]]]]. subst t.
  rewrite (v_is_leaf_sound h2 hl).
  exists b. split; [reflexivity | exact hr].
Qed.

Lemma den_v_stem {rho : list Tree} {c t : Tree} (h : Den rho c t) :
  Den rho (v_stem_m c) (TStem t).
Proof.
  destruct c as [| c0 | a b].
  - inversion h.
  - rewrite (den_conc_inv h). exact (DConc (TStem c0)).
  - exact (DStemv h).
Qed.

Lemma den_v_fork {rho : list Tree} {l r a b : Tree} (hl : Den rho l a) (hr : Den rho r b) :
  Den rho (v_fork_m l r) (TFork a b).
Proof.
  destruct l as [| l0 | l1 l2].
  - inversion hl.
  - destruct r as [| r0 | r1 r2].
    + inversion hr.
    + rewrite (den_conc_inv hl), (den_conc_inv hr). exact (DConc (TFork l0 r0)).
    + exact (DForkv hl hr).
  - exact (DForkv hl hr).
Qed.

(* ================================================================ *)
(* Symbolic machine states and the concrete machine                 *)
(* ================================================================ *)

Inductive DenStack (rho : list Tree) : Tree -> list Frame -> Prop :=
  | DSNil : DenStack rho TLeaf nil
  | DSTo : forall a ta st fs, Den rho a ta -> DenStack rho st fs ->
      DenStack rho (TFork (TFork TLeaf a) st) (FTo ta :: fs)
  | DSRes : forall fn tfn st fs, Den rho fn tfn -> DenStack rho st fs ->
      DenStack rho (TFork (TFork N1 fn) st) (FRes tfn :: fs)
  | DSS : forall b x tb tx st fs, Den rho b tb -> Den rho x tx -> DenStack rho st fs ->
      DenStack rho (TFork (TFork N2 (TFork b x)) st) (FS tb tx :: fs).
Arguments DSNil {rho}.
Arguments DSTo {rho a ta st fs} _ _.
Arguments DSRes {rho fn tfn st fs} _ _.
Arguments DSS {rho b x tb tx st fs} _ _ _.

Inductive DenMach (rho : list Tree) : Tree -> Machine -> Prop :=
  | DMDone : forall v t, Den rho v t -> DenMach rho (TFork TLeaf v) (MDone t)
  | DMRun : forall f x st tf tx fs, Den rho f tf -> Den rho x tx -> DenStack rho st fs ->
      DenMach rho (TFork N1 (TFork f (TFork x st))) (MRun tf tx fs).
Arguments DMDone {rho v t} _.
Arguments DMRun {rho f x st tf tx fs} _ _ _.

(* The symbolic machine `mach` stands for a concrete machine that ends where `M` ends. *)
Definition Sim (rho : list Tree) (mach : Tree) (M : Machine) : Prop :=
  exists M', DenMach rho mach M' /\ forall r, Reaches M' r -> Reaches M r.

Lemma denStack_ext {rho rho' : list Tree} (he : Ext rho rho') {st : Tree} {fs : list Frame}
  (h : DenStack rho st fs) : DenStack rho' st fs.
Proof.
  induction h as [| a ta st fs ha h IH | fn tfn st fs ha h IH | b x tb tx st fs hb hx h IH].
  - exact DSNil.
  - exact (DSTo (den_ext he ha) IH).
  - exact (DSRes (den_ext he ha) IH).
  - exact (DSS (den_ext he hb) (den_ext he hx) IH).
Qed.

Lemma denMach_ext {rho rho' : list Tree} (he : Ext rho rho') {m : Tree} {M : Machine}
  (h : DenMach rho m M) : DenMach rho' m M.
Proof.
  destruct h as [v t hv | f x st tf tx fs hf hx hst].
  - exact (DMDone (den_ext he hv)).
  - exact (DMRun (den_ext he hf) (den_ext he hx) (denStack_ext he hst)).
Qed.

Lemma sim_ext {rho rho' : list Tree} (he : Ext rho rho') {m : Tree} {M : Machine}
  (h : Sim rho m M) : Sim rho' m M.
Proof. destruct h as [M' [hd hr]]. exists M'. split; [exact (denMach_ext he hd) | exact hr]. Qed.

Lemma sim_den {rho : list Tree} {m : Tree} {M : Machine} (h : DenMach rho m M) : Sim rho m M.
Proof. exists M. split; [exact h | intros r hr; exact hr]. Qed.

Lemma reaches_run_leaf {x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (mDeliver (TStem x) fs) r) : Reaches (MRun TLeaf x fs) r.
Proof.
  apply (proj1 (reaches_of_settle _ _)). rewrite mSettle_leaf.
  apply (proj2 (reaches_of_settle _ _)). exact h.
Qed.

Lemma reaches_run_stem {c x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (mDeliver (TFork c x) fs) r) : Reaches (MRun (TStem c) x fs) r.
Proof.
  apply (proj1 (reaches_of_settle _ _)). rewrite mSettle_stem.
  apply (proj2 (reaches_of_settle _ _)). exact h.
Qed.

Lemma reaches_run_fork {a b x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (mRule (TFork a b) x fs) r) : Reaches (MRun (TFork a b) x fs) r.
Proof. apply reaches_of_step. unfold mStep. rewrite mSettle_fork. exact h. Qed.

Lemma reaches_run_fork_inv {a b x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun (TFork a b) x fs) r) : Reaches (mRule (TFork a b) x fs) r.
Proof.
  pose proof (proj1 (reaches_iff_step _ _) h) as h2.
  unfold mStep in h2. rewrite mSettle_fork in h2. exact h2.
Qed.

Lemma mRule_SK (v b x : Tree) (fs : list Frame) :
  mRule (TFork (TStem (TFork TLeaf v)) b) x fs = mDeliver v (FS b x :: fs).
Proof.
  destruct v as [| vc | [| va | va1 va2] vw]; destruct b as [| bc | [| ba | ba1 ba2] bu];
    reflexivity.
Qed.

Lemma reaches_S {c b x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun c x (FS b x :: fs)) r) : Reaches (MRun (TFork (TStem c) b) x fs) r.
Proof.
  apply reaches_run_fork.
  destruct c as [| cc | [| ca | ca1 ca2] cv]; try exact h.
  rewrite mRule_SK. exact (reaches_run_fork_inv h).
Qed.

Lemma deliver_S_K {t u x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun t u fs) r) : Reaches (mDeliver t (FS (TFork TLeaf u) x :: fs)) r.
Proof.
  destruct t as [| tc | [| ta | ta1 ta2] tw]; try exact h.
  exact (reaches_run_fork_inv h).
Qed.

Lemma deliver_S_lazy {t b x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun b x (FRes t :: fs)) r) : Reaches (mDeliver t (FS b x :: fs)) r.
Proof.
  destruct (proj1 (reaches_append_iff (mStart b x) (FRes t :: fs) r) h) as [v2 [_ hd]].
  change (Reaches (MRun t v2 fs) r) in hd.
  destruct t as [| tc | [| ta | ta1 ta2] tw]; destruct b as [| bc | [| ba | ba1 ba2] bu];
    first [exact h | exact (reaches_run_fork_inv hd) | exact (reaches_run_fork_inv h)].
Qed.

Lemma sim_deliver {rho : list Tree} {st : Tree} {fs : list Frame} (hst : DenStack rho st fs) :
  forall v t, Den rho v t -> Sim rho (v_deliver_m st v) (mDeliver t fs).
Proof.
  induction hst as [| a ta st fs ha hst IH | fn tfn st fs hfn hst IH
    | b x tb tx st fs hb hx hst IH]; intros v t hv.
  - exact (sim_den (DMDone hv)).
  - exact (sim_den (DMRun hv ha hst)).
  - exact (sim_den (DMRun hfn hv hst)).
  - change (Sim rho
      (selT (v_k_shaped_m v) (v_deliver_m st (v_right_m v))
        (selT (v_k_shaped_m b) (TFork N1 (TFork v (TFork (v_right_m b) st)))
          (TFork N1 (TFork b (TFork x (TFork (TFork N1 v) st))))))
      (mDeliver t (FS tb tx :: fs))).
    apply (@selT_ind (fun m => Sim rho m (mDeliver t (FS tb tx :: fs)))); intro hk.
    + destruct (v_k_shaped_sound hk hv) as [w [e hw]]. subst t. exact (IH _ _ hw).
    + apply (@selT_ind (fun m => Sim rho m (mDeliver t (FS tb tx :: fs)))); intro hk2.
      * destruct (v_k_shaped_sound hk2 hb) as [u [e hu]]. subst tb.
        exists (MRun t u fs).
        split; [exact (DMRun hv hu hst) | intros r h; exact (deliver_S_K h)].
      * exists (MRun tb tx (FRes t :: fs)).
        split; [exact (DMRun hb hx (DSRes hv hst)) | intros r h; exact (deliver_S_lazy h)].
Qed.

Lemma sim_s_mach {rho : list Tree} {c b x st tc tb tx : Tree} {fs : list Frame}
  (hc : Den rho c tc) (hb : Den rho b tb) (hx : Den rho x tx) (hst : DenStack rho st fs) :
  Sim rho (s_mach_m c b x st) (MRun (TFork (TStem tc) tb) tx fs).
Proof.
  unfold s_mach_m.
  apply (@selT_ind (fun m => Sim rho m (MRun (TFork (TStem tc) tb) tx fs))); intro hk.
  - destruct (v_k_shaped_sound hk hc) as [w [e hw]]. subst tc.
    destruct (sim_deliver (DSS hb hx hst) _ _ hw) as [M' [hd hr]].
    exists M'. split; [exact hd |].
    intros r h. apply reaches_run_fork. rewrite mRule_SK. exact (hr r h).
  - exists (MRun tc tx (FS tb tx :: fs)).
    split; [exact (DMRun hc hx (DSS hb hx hst)) | intros r h; exact (reaches_S h)].
Qed.

(* ================================================================ *)
(* Environments                                                     *)
(* ================================================================ *)

(* `Sub a b`: `a` occurs in `b` (possibly `a = b`). *)
Inductive Sub : Tree -> Tree -> Prop :=
  | SubRefl : forall a, Sub a a
  | SubStem : forall a c, Sub a c -> Sub a (TStem c)
  | SubForkL : forall a l r, Sub a l -> Sub a (TFork l r)
  | SubForkR : forall a l r, Sub a r -> Sub a (TFork l r).

Definition StrictSub (a b : Tree) : Prop :=
  (exists c, b = TStem c /\ Sub a c) \/ (exists l r, b = TFork l r /\ (Sub a l \/ Sub a r)).

Lemma strictSub_ind {P : Tree -> Prop}
  (h : forall a, (forall a', StrictSub a' a -> P a') -> P a) : forall a, P a.
Proof.
  assert (key : forall b a, Sub a b -> P a).
  { induction b as [| c IH | l IHl r IHr]; intros a hs.
    - inversion hs; subst. apply h.
      intros a' [[c [e _]] | [l [r [e _]]]]; discriminate e.
    - inversion hs; subst.
      + apply h. intros a' [[c' [e hc]] | [l [r [e _]]]]; [| discriminate e].
        injection e as e. subst c'. exact (IH a' hc).
      + apply IH. assumption.
    - inversion hs; subst.
      + apply h. intros a' [[c' [e _]] | [l' [r' [e hc]]]]; [discriminate e |].
        injection e as e1 e2. subst l' r'.
        destruct hc as [hc | hc]; [exact (IHl a' hc) | exact (IHr a' hc)].
      + apply IHl. assumption.
      + apply IHr. assumption. }
  intro a. exact (key a a (SubRefl a)).
Qed.

(* One recorded assumption holds under the grounding, function types read at level `n`. *)
Inductive LayerSat (rho : list Tree) (n : nat) : Tree -> Prop :=
  | LSubst : forall u v t, symAt rho u = Some t -> Den rho v t ->
      LayerSat rho n (TFork N1 (TFork u v))
  | LEq : forall a b t, Den rho a t -> Den rho b t ->
      LayerSat rho n (TFork N2 (TFork a b))
  | LBool : forall u t, symAt rho u = Some t -> (t = TLeaf \/ t = TStem TLeaf) ->
      LayerSat rho n (TFork N3 u)
  | LNat : forall u m, symAt rho u = Some (natToTree m) ->
      LayerSat rho n (TFork N4 u)
  | LTree : forall u t, symAt rho u = Some t ->
      LayerSat rho n (TFork N5 u)
  | LSigma : forall u A F t TA TF, symAt rho u = Some t -> Den rho A TA -> Den rho F TF ->
      (exists v1 v2, t = TFork v1 v2 /\ BUp n TA v1 /\ forall B, EvalsTo TF v1 B -> BUp n B v2) ->
      LayerSat rho n (TFork N6 (TFork u (TFork A F)))
  | LPi : forall u A F t TA TF, symAt rho u = Some t -> Den rho A TA -> Den rho F TF ->
      (forall a, BLo n TA a -> forall B, EvalsTo TF a B -> exists y, EvalsTo t a y /\ BUp n B y) ->
      LayerSat rho n (TFork N7 (TFork u (TFork A F)))
  | LRec : forall f A F orig tf TA TF torig,
      Den rho f tf -> Den rho A TA -> Den rho F TF -> Den rho orig torig ->
      (forall a, StrictSub a torig -> BLo n TA a ->
        forall B, EvalsTo TF a B -> exists y, EvalsTo tf a y /\ BUp n B y) ->
      LayerSat rho n (TFork N8 (TFork f (TFork (TFork A F) orig))).
Arguments LSubst {rho n u v t} _ _.
Arguments LEq {rho n a b t} _ _.
Arguments LBool {rho n u t} _ _.
Arguments LNat {rho n u m} _.
Arguments LTree {rho n u t} _.
Arguments LSigma {rho n u A F t TA TF} _ _ _ _.
Arguments LPi {rho n u A F t TA TF} _ _ _ _.
Arguments LRec {rho n f A F orig tf TA TF torig} _ _ _ _ _.

Inductive EnvSat (rho : list Tree) (n : nat) : Tree -> Prop :=
  | ENil : EnvSat rho n TLeaf
  | ECons : forall l e, LayerSat rho n l -> EnvSat rho n e -> EnvSat rho n (TFork l e).
Arguments ENil {rho n}.
Arguments ECons {rho n l e} _ _.

Lemma layerSat_ext {rho rho' : list Tree} (he : Ext rho rho') {n : nat} {l : Tree}
  (h : LayerSat rho n l) : LayerSat rho' n l.
Proof.
  destruct h as [u v t hu hv | a b t ha hb | u t hu hb | u m hu | u t hu
    | u A F t TA TF hu hA hF hp | u A F t TA TF hu hA hF hp
    | f A F orig tf TA TF torig hf hA hF ho hp].
  - exact (LSubst (symAt_ext he hu) (den_ext he hv)).
  - exact (LEq (den_ext he ha) (den_ext he hb)).
  - exact (LBool (symAt_ext he hu) hb).
  - exact (LNat (symAt_ext he hu)).
  - exact (LTree (symAt_ext he hu)).
  - exact (LSigma (symAt_ext he hu) (den_ext he hA) (den_ext he hF) hp).
  - exact (LPi (symAt_ext he hu) (den_ext he hA) (den_ext he hF) hp).
  - exact (LRec (den_ext he hf) (den_ext he hA) (den_ext he hF) (den_ext he ho) hp).
Qed.

Lemma envSat_ext {rho rho' : list Tree} (he : Ext rho rho') {n : nat} {env : Tree}
  (h : EnvSat rho n env) : EnvSat rho' n env.
Proof.
  induction h as [| l e hl h IH]; [exact ENil | exact (ECons (layerSat_ext he hl) IH)].
Qed.

Lemma layerSat_le {rho : list Tree} {m n : nat} (hmn : m <= n) {l : Tree}
  (h : LayerSat rho n l) : LayerSat rho m l.
Proof.
  destruct h as [u v t hu hv | a b t ha hb | u t hu hb | u k hu | u t hu
    | u A F t TA TF hu hA hF hp | u A F t TA TF hu hA hF hp
    | f A F orig tf TA TF torig hf hA hF ho hp].
  - exact (LSubst hu hv).
  - exact (LEq ha hb).
  - exact (LBool hu hb).
  - exact (LNat hu).
  - exact (LTree hu).
  - destruct hp as [v1 [v2 [e [h1 h2]]]].
    refine (LSigma hu hA hF _). exists v1, v2.
    split; [exact e |]. split; [exact (BUp_le _ _ hmn _ _ h1) |].
    intros B hB. exact (BUp_le _ _ hmn _ _ (h2 B hB)).
  - refine (LPi hu hA hF _). intros a ha B hB.
    destruct (hp a (BLo_le _ _ hmn _ _ ha) B hB) as [y [h1 h2]].
    exists y. split; [exact h1 | exact (BUp_le _ _ hmn _ _ h2)].
  - refine (LRec hf hA hF ho _). intros a hs ha B hB.
    destruct (hp a hs (BLo_le _ _ hmn _ _ ha) B hB) as [y [h1 h2]].
    exists y. split; [exact h1 | exact (BUp_le _ _ hmn _ _ h2)].
Qed.

Lemma envSat_le {rho : list Tree} {m n : nat} (hmn : m <= n) {env : Tree}
  (h : EnvSat rho n env) : EnvSat rho m env.
Proof.
  induction h as [| l e hl h IH]; [exact ENil | exact (ECons (layerSat_le hmn hl) IH)].
Qed.

Lemma layer_tag {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l) :
  pair_fst_m l <> TLeaf.
Proof. destruct h; intro e; discriminate e. Qed.

Lemma layer_inv1 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l)
  (e : pair_fst_m l = N1) :
  exists u v t, l = TFork N1 (TFork u v) /\ symAt rho u = Some t /\ Den rho v t.
Proof.
  destruct h; try discriminate e.
  do 3 eexists. split; [reflexivity |]. split; eassumption.
Qed.

Lemma layer_inv2 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l)
  (e : pair_fst_m l = N2) :
  exists a b t, l = TFork N2 (TFork a b) /\ Den rho a t /\ Den rho b t.
Proof.
  destruct h; try discriminate e.
  do 3 eexists. split; [reflexivity |]. split; eassumption.
Qed.

Lemma layer_inv3 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l)
  (e : pair_fst_m l = N3) :
  exists u t, l = TFork N3 u /\ symAt rho u = Some t /\ (t = TLeaf \/ t = TStem TLeaf).
Proof.
  destruct h; try discriminate e.
  do 2 eexists. split; [reflexivity |]. split; eassumption.
Qed.

Lemma layer_inv4 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l)
  (e : pair_fst_m l = N4) :
  exists u m, l = TFork N4 u /\ symAt rho u = Some (natToTree m).
Proof.
  destruct h; try discriminate e.
  do 2 eexists. split; [reflexivity | eassumption].
Qed.

Lemma layer_inv6 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l)
  (e : pair_fst_m l = N6) :
  exists u A F t TA TF, l = TFork N6 (TFork u (TFork A F)) /\ symAt rho u = Some t /\
    Den rho A TA /\ Den rho F TF /\
    (exists v1 v2, t = TFork v1 v2 /\ BUp n TA v1 /\ forall B, EvalsTo TF v1 B -> BUp n B v2).
Proof.
  destruct h; try discriminate e.
  do 6 eexists. split; [reflexivity |]. split; [eassumption |]. split; [eassumption |].
  split; eassumption.
Qed.

Lemma layer_inv7 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l)
  (e : pair_fst_m l = N7) :
  exists u A F t TA TF, l = TFork N7 (TFork u (TFork A F)) /\ symAt rho u = Some t /\
    Den rho A TA /\ Den rho F TF /\
    (forall a, BLo n TA a -> forall B, EvalsTo TF a B -> exists y, EvalsTo t a y /\ BUp n B y).
Proof.
  destruct h; try discriminate e.
  do 6 eexists. split; [reflexivity |]. split; [eassumption |]. split; [eassumption |].
  split; eassumption.
Qed.

Lemma layer_inv8 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l)
  (e : pair_fst_m l = N8) :
  exists f A F orig tf TA TF torig,
    l = TFork N8 (TFork f (TFork (TFork A F) orig)) /\
    Den rho f tf /\ Den rho A TA /\ Den rho F TF /\ Den rho orig torig /\
    (forall a, StrictSub a torig -> BLo n TA a ->
      forall B, EvalsTo TF a B -> exists y, EvalsTo tf a y /\ BUp n B y).
Proof.
  destruct h; try discriminate e.
  do 8 eexists. split; [reflexivity |]. split; [eassumption |]. split; [eassumption |].
  split; [eassumption |]. split; eassumption.
Qed.

Lemma env_not_pruned {rho : list Tree} {n : nat} {env : Tree} (h : EnvSat rho n env) :
  env_pruned_m env <> TLeaf.
Proof.
  induction h as [| l e hl h IH]; [intro e; discriminate e |].
  change (selT (tree_eq_m (pair_fst_m l) TLeaf) TLeaf (env_pruned_m e) <> TLeaf).
  rewrite (selT_neg (fun h1 => layer_tag hl (tree_eq_inv _ _ h1))). exact IH.
Qed.

Lemma lookup_subst_sat {rho : list Tree} {n : nat} {env : Tree} (h : EnvSat rho n env) :
  forall u v', env_lookup_subst_m env u = TStem v' ->
    exists t, symAt rho u = Some t /\ Den rho v' t.
Proof.
  induction h as [| l e0 hl h IH]; intros u v' e; [discriminate e |].
  change (selT (selT (tree_eq_m (pair_fst_m l) N1) (tree_eq_m (pair_fst_m (pair_snd_m l)) u)
      (TStem TLeaf)) (TStem (pair_snd_m (pair_snd_m l))) (env_lookup_subst_m e0 u)
    = TStem v') in e.
  destruct (selT_cases e) as [[hc hr] | [_ hr]].
  - destruct (and_inv hc) as [h1 h2].
    destruct (layer_inv1 hl (tree_eq_inv _ _ h1)) as [u0 [v0 [t [el [hu hv]]]]]. subst l.
    assert (e2 : u0 = u) by exact (tree_eq_inv _ _ h2).
    assert (e3 : v0 = v') by (injection hr as e3; exact e3).
    subst u0 v0. exists t. split; assumption.
  - exact (IH _ _ hr).
Qed.

Lemma lookup_tagged_sat {rho : list Tree} {n : nat} {env : Tree} (h : EnvSat rho n env) :
  forall tag key p, env_lookup_tagged_m env tag key = TStem p ->
    exists l, LayerSat rho n l /\ pair_fst_m l = tag /\ pair_fst_m (pair_snd_m l) = key /\
      pair_snd_m (pair_snd_m l) = p.
Proof.
  induction h as [| l e0 hl h IH]; intros tag key p e; [discriminate e |].
  change (selT (selT (tree_eq_m (pair_fst_m l) tag) (tree_eq_m (pair_fst_m (pair_snd_m l)) key)
      (TStem TLeaf)) (TStem (pair_snd_m (pair_snd_m l))) (env_lookup_tagged_m e0 tag key)
    = TStem p) in e.
  destruct (selT_cases e) as [[hc hr] | [_ hr]].
  - destruct (and_inv hc) as [h1 h2].
    exists l. split; [exact hl |]. split; [exact (tree_eq_inv _ _ h1) |].
    split; [exact (tree_eq_inv _ _ h2) | injection hr as e3; exact e3].
  - exact (IH _ _ _ hr).
Qed.

Lemma has_tag_sat {rho : list Tree} {n : nat} {env : Tree} (h : EnvSat rho n env) :
  forall tag u, env_has_tag_m env tag u = TLeaf ->
    exists l, LayerSat rho n l /\ pair_fst_m l = tag /\ pair_snd_m l = u.
Proof.
  induction h as [| l e0 hl h IH]; intros tag u e; [discriminate e |].
  change (selT (selT (tree_eq_m (pair_fst_m l) tag) (tree_eq_m (pair_snd_m l) u)
      (TStem TLeaf)) TLeaf (env_has_tag_m e0 tag u) = TLeaf) in e.
  destruct (or_inv e) as [hc | hr].
  - destruct (and_inv hc) as [h1 h2].
    exists l. split; [exact hl |].
    split; [exact (tree_eq_inv _ _ h1) | exact (tree_eq_inv _ _ h2)].
  - exact (IH _ _ hr).
Qed.

Lemma has_eq_sat {rho : list Tree} {n : nat} {env : Tree} (h : EnvSat rho n env) :
  forall a b, env_has_eq_m env a b = TLeaf -> exists t, Den rho a t /\ Den rho b t.
Proof.
  induction h as [| l e0 hl h IH]; intros a b e; [discriminate e |].
  change (selT (tree_eq_m (pair_fst_m l) N2)
      (selT (selT (selT (tree_eq_m (pair_fst_m (pair_snd_m l)) a)
            (tree_eq_m (pair_snd_m (pair_snd_m l)) b) (TStem TLeaf)) TLeaf
          (selT (tree_eq_m (pair_fst_m (pair_snd_m l)) b)
            (tree_eq_m (pair_snd_m (pair_snd_m l)) a) (TStem TLeaf))) TLeaf
        (env_has_eq_m e0 a b))
      (env_has_eq_m e0 a b) = TLeaf) in e.
  destruct (selT_cases e) as [[hc hr] | [_ hr]]; [| exact (IH _ _ hr)].
  destruct (or_inv hr) as [h1 | h2]; [| exact (IH _ _ h2)].
  destruct (layer_inv2 hl (tree_eq_inv _ _ hc)) as [a0 [b0 [t [el [ha hb]]]]]. subst l.
  destruct (or_inv h1) as [h3 | h3]; destruct (and_inv h3) as [h4 h5].
  - assert (e4 : a0 = a) by exact (tree_eq_inv _ _ h4).
    assert (e5 : b0 = b) by exact (tree_eq_inv _ _ h5).
    subst a0 b0. exists t. split; assumption.
  - assert (e4 : a0 = b) by exact (tree_eq_inv _ _ h4).
    assert (e5 : b0 = a) by exact (tree_eq_inv _ _ h5).
    subst a0 b0. exists t. split; assumption.
Qed.

(* ================================================================ *)
(* Resolution, equality and sub-term tests                          *)
(* ================================================================ *)

Lemma resolve_body {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env)
  (R : Tree -> Tree) (hR : forall v t, Den rho v t -> Den rho (R v) t)
  {v t : Tree} (h : Den rho v t) :
  Den rho (selT (v_is_sym_m v)
    (selT (is_stem_m (env_lookup_subst_m env (pair_snd_m v)))
      (R (pair_fst_m (env_lookup_subst_m env (pair_snd_m v)))) v) v) t.
Proof.
  apply (@selT_ind (fun r => Den rho r t)); intro hs; [| exact h].
  apply (@selT_ind (fun r => Den rho r t)); intro hl; [| exact h].
  destruct (v_is_sym_inv hs) as [u e]. subst v.
  destruct (is_stem_inv hl) as [v' hv'].
  destruct (lookup_subst_sat hE _ _ hv') as [t' [hu hd]].
  change (symAt rho u = Some t') in hu.
  pose proof (den_sym_inv h) as h2.
  assert (e : t' = t) by congruence. subst t'.
  rewrite hv'. exact (hR _ _ hd).
Qed.

Lemma resolve_sound {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env) :
  forall fuel v t, Den rho v t -> Den rho (resolve_head_m fuel env v) t.
Proof.
  induction fuel as [| xs IH | xl IHl xr IHr]; intros v t h.
  - exact h.
  - exact (resolve_body hE (resolve_head_m xs env) IH h).
  - exact (resolve_body hE (resolve_head_m xr env) IHr h).
Qed.

Lemma deep_body {rho : list Tree} (D : Tree -> Tree)
  (hD : forall v t, Den rho v t -> Den rho (D v) t) {r t : Tree} (hr : Den rho r t) :
  Den rho (selT (is_stem_m r) r
    (selT (v_is_stem_v_m r) (v_stem_m (D (pair_snd_m r)))
      (selT (v_is_fork_v_m r)
        (v_fork_m (D (pair_fst_m (pair_snd_m r))) (D (pair_snd_m (pair_snd_m r))))
        (selT (v_is_call_m r)
          (TFork N3 (TFork (D (pair_fst_m (pair_snd_m r))) (D (pair_snd_m (pair_snd_m r)))))
          r)))) t.
Proof.
  apply (@selT_ind (fun x => Den rho x t)); intro h0; [exact hr |].
  apply (@selT_ind (fun x => Den rho x t)); intro h1.
  { destruct (v_is_stem_v_inv h1) as [c e]. subst r.
    destruct (den_stemv_inv hr) as [t' [e hc]]. subst t.
    exact (den_v_stem (hD _ _ hc)). }
  apply (@selT_ind (fun x => Den rho x t)); intro h2.
  { destruct (v_is_fork_v_inv h2) as [p e]. subst r.
    destruct (den_forkv_inv hr) as [l [r' [a [b [e1 [e2 [hl hr']]]]]]]. subst p t.
    exact (den_v_fork (hD _ _ hl) (hD _ _ hr')). }
  apply (@selT_ind (fun x => Den rho x t)); intro h3; [| exact hr].
  destruct (v_is_call_inv h3) as [p e]. subst r.
  destruct (den_call_inv hr) as [f [x [tf [tx [e1 [hf [hx he]]]]]]]. subst p.
  exact (DCall (hD _ _ hf) (hD _ _ hx) he).
Qed.

Lemma deep_sound {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env) :
  forall fuel v t, Den rho v t -> Den rho (deep_resolve_m fuel env v) t.
Proof.
  induction fuel as [| xs IH | xl IHl xr IHr]; intros v t h.
  - exact h.
  - exact (deep_body (deep_resolve_m xs env) IH (resolve_sound hE (TStem xs) _ _ h)).
  - exact (deep_body (deep_resolve_m xr env) IHr (resolve_sound hE (TFork xl xr) _ _ h)).
Qed.

Lemma subterm_body {rho : list Tree} (S : Tree -> Tree -> Tree)
  (hS : forall a b ta tb, Den rho a ta -> Den rho b tb -> S a b = TLeaf -> Sub ta tb)
  {a b ta tb : Tree} (ha : Den rho a ta) (hb : Den rho b tb)
  (h : selT (tree_eq_m a b) TLeaf
    (selT (v_is_stem_m b) (S a (v_child_m b))
      (selT (v_is_fork_m b) (selT (S a (v_left_m b)) TLeaf (S a (v_right_m b)))
        (TStem TLeaf))) = TLeaf) : Sub ta tb.
Proof.
  destruct (selT_cases h) as [[hc _] | [_ h1]].
  { pose proof (tree_eq_inv _ _ hc) as e. subst b.
    rewrite (den_det ha _ hb). apply SubRefl. }
  destruct (selT_cases h1) as [[hc h2] | [_ h2]].
  { destruct (v_is_stem_sound hc hb) as [c [e hc']]. subst tb.
    apply SubStem. exact (hS _ _ _ _ ha hc' h2). }
  destruct (selT_cases h2) as [[hc h3] | [_ h3]]; [| discriminate h3].
  destruct (v_is_fork_sound hc hb) as [x [y [e [hx hy]]]]. subst tb.
  destruct (or_inv h3) as [h4 | h4].
  - apply SubForkL. exact (hS _ _ _ _ ha hx h4).
  - apply SubForkR. exact (hS _ _ _ _ ha hy h4).
Qed.

Lemma subterm_sound {rho : list Tree} :
  forall fuel a b ta tb, Den rho a ta -> Den rho b tb ->
    v_subterm_eq_m fuel a b = TLeaf -> Sub ta tb.
Proof.
  induction fuel as [| xs IH | xl IHl xr IHr]; intros a b ta tb ha hb h.
  - discriminate h.
  - exact (subterm_body (v_subterm_eq_m xs) IH ha hb h).
  - exact (subterm_body (v_subterm_eq_m xr) IHr ha hb h).
Qed.

Lemma strict_subterm_sound {rho : list Tree} {fuel a b ta tb : Tree}
  (ha : Den rho a ta) (hb : Den rho b tb)
  (h : v_strict_subterm_m fuel a b = TLeaf) : StrictSub ta tb.
Proof.
  unfold v_strict_subterm_m in h.
  destruct (selT_cases h) as [[hc h1] | [_ h1]].
  { destruct (v_is_stem_sound hc hb) as [c [e hc']]. subst tb.
    left. exists c. split; [reflexivity | exact (subterm_sound fuel _ _ _ _ ha hc' h1)]. }
  destruct (selT_cases h1) as [[hc h2] | [_ h2]]; [| discriminate h2].
  destruct (v_is_fork_sound hc hb) as [x [y [e [hx hy]]]]. subst tb.
  right. exists x, y. split; [reflexivity |].
  destruct (or_inv h2) as [h3 | h3].
  - left. exact (subterm_sound fuel _ _ _ _ ha hx h3).
  - right. exact (subterm_sound fuel _ _ _ _ ha hy h3).
Qed.

Lemma layer_inv5 {rho : list Tree} {n : nat} {l : Tree} (h : LayerSat rho n l)
  (e : pair_fst_m l = N5) :
  exists u t, l = TFork N5 u /\ symAt rho u = Some t.
Proof.
  destruct h; try discriminate e.
  do 2 eexists. split; [reflexivity | eassumption].
Qed.

(* One round of the three-valued equality test (0 equal, 1 different, 2 unknown). *)
Definition checkBody (env : Tree) (C : Tree -> Tree -> Tree) (a b : Tree) : Tree :=
  selT (tree_eq_m a b) TLeaf
  (selT (env_has_eq_m env a b) TLeaf
  (selT (selT (is_stem_m a) (is_stem_m b) (TStem TLeaf)) N1
  (selT (selT (v_is_leaf_m a) (selT (v_is_stem_m b) TLeaf (v_is_fork_m b)) (TStem TLeaf)) N1
  (selT (selT (v_is_leaf_m b) (selT (v_is_stem_m a) TLeaf (v_is_fork_m a)) (TStem TLeaf)) N1
  (selT (selT (v_is_stem_m a) (v_is_fork_m b) (TStem TLeaf)) N1
  (selT (selT (v_is_fork_m a) (v_is_stem_m b) (TStem TLeaf)) N1
  (selT (selT (v_is_stem_m a) (v_is_stem_m b) (TStem TLeaf)) (C (v_child_m a) (v_child_m b))
  (selT (selT (v_is_fork_m a) (v_is_fork_m b) (TStem TLeaf))
    (selT (tree_eq_m (C (v_left_m a) (v_left_m b)) N1) N1
    (selT (tree_eq_m (C (v_right_m a) (v_right_m b)) N1) N1
    (selT (selT (tree_eq_m (C (v_left_m a) (v_left_m b)) TLeaf)
        (tree_eq_m (C (v_right_m a) (v_right_m b)) TLeaf) (TStem TLeaf)) TLeaf N2)))
    N2)))))))).

Lemma check_unfold_stem (xs env a b : Tree) :
  check_eq_go_m (TStem xs) env a b =
    checkBody env (check_eq_go_m xs env) (resolve_head_m (TStem xs) env a)
      (resolve_head_m (TStem xs) env b).
Proof. reflexivity. Qed.

Lemma check_unfold_fork (xl xr env a b : Tree) :
  check_eq_go_m (TFork xl xr) env a b =
    checkBody env (check_eq_go_m xr env) (resolve_head_m (TFork xl xr) env a)
      (resolve_head_m (TFork xl xr) env b).
Proof. reflexivity. Qed.

Local Notation CB ta tb := (fun r : Tree => (r = TLeaf -> ta = tb) /\ (r = N1 -> ta <> tb)).

Lemma check_body {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env)
  (C : Tree -> Tree -> Tree)
  (hC : forall a b ta tb, Den rho a ta -> Den rho b tb ->
    (C a b = TLeaf -> ta = tb) /\ (C a b = N1 -> ta <> tb))
  {a b ta tb : Tree} (ha : Den rho a ta) (hb : Den rho b tb) :
  (checkBody env C a b = TLeaf -> ta = tb) /\ (checkBody env C a b = N1 -> ta <> tb).
Proof.
  assert (yes : forall x y : Tree, x = y -> (TLeaf = TLeaf -> x = y) /\ (TLeaf = N1 -> x <> y)).
  { intros x y e. split; [intros _; exact e | intro h; discriminate h]. }
  assert (no : forall x y : Tree, x <> y -> (N1 = TLeaf -> x = y) /\ (N1 = N1 -> x <> y)).
  { intros x y e. split; [intro h; discriminate h | intros _; exact e]. }
  assert (unk : forall x y : Tree, (N2 = TLeaf -> x = y) /\ (N2 = N1 -> x <> y)).
  { intros x y. split; intro h; discriminate h. }
  unfold checkBody.
  apply (@selT_ind (CB ta tb)); [intro h1 | intro n1]; cbv beta.
  { pose proof (tree_eq_inv _ _ h1) as e. subst b.
    exact (yes _ _ (den_det ha _ hb)). }
  apply (@selT_ind (CB ta tb)); [intro h1 | intros _]; cbv beta.
  { destruct (has_eq_sat hE _ _ h1) as [t [h2 h3]].
    apply yes. rewrite (den_det ha _ h2). exact (den_det h3 _ hb). }
  apply (@selT_ind (CB ta tb)); [intro h1 | intros _]; cbv beta.
  { destruct (and_inv h1) as [h2 h3].
    destruct (is_stem_inv h2) as [x ex]. destruct (is_stem_inv h3) as [y ey]. subst a b.
    pose proof (den_conc_inv ha) as e1. pose proof (den_conc_inv hb) as e2. subst ta tb.
    apply no. intro e. apply n1. subst y. apply tree_eq_refl. }
  apply (@selT_ind (CB ta tb)); [intro h1 | intros _]; cbv beta.
  { destruct (and_inv h1) as [h2 h3].
    pose proof (v_is_leaf_sound h2 ha) as e1. subst ta.
    destruct (or_inv h3) as [h4 | h4].
    - destruct (v_is_stem_sound h4 hb) as [c [e _]]. subst tb.
      apply no. intro e. discriminate e.
    - destruct (v_is_fork_sound h4 hb) as [x [y [e _]]]. subst tb.
      apply no. intro e. discriminate e. }
  apply (@selT_ind (CB ta tb)); [intro h1 | intros _]; cbv beta.
  { destruct (and_inv h1) as [h2 h3].
    pose proof (v_is_leaf_sound h2 hb) as e1. subst tb.
    destruct (or_inv h3) as [h4 | h4].
    - destruct (v_is_stem_sound h4 ha) as [c [e _]]. subst ta.
      apply no. intro e. discriminate e.
    - destruct (v_is_fork_sound h4 ha) as [x [y [e _]]]. subst ta.
      apply no. intro e. discriminate e. }
  apply (@selT_ind (CB ta tb)); [intro h1 | intros _]; cbv beta.
  { destruct (and_inv h1) as [h2 h3].
    destruct (v_is_stem_sound h2 ha) as [c [e1 _]].
    destruct (v_is_fork_sound h3 hb) as [x [y [e2 _]]]. subst ta tb.
    apply no. intro e. discriminate e. }
  apply (@selT_ind (CB ta tb)); [intro h1 | intros _]; cbv beta.
  { destruct (and_inv h1) as [h2 h3].
    destruct (v_is_fork_sound h2 ha) as [x [y [e1 _]]].
    destruct (v_is_stem_sound h3 hb) as [c [e2 _]]. subst ta tb.
    apply no. intro e. discriminate e. }
  apply (@selT_ind (CB ta tb)); [intro h1 | intros _]; cbv beta.
  { destruct (and_inv h1) as [h2 h3].
    destruct (v_is_stem_sound h2 ha) as [ca [e1 hca]].
    destruct (v_is_stem_sound h3 hb) as [cb [e2 hcb]]. subst ta tb.
    destruct (hC _ _ _ _ hca hcb) as [hc1 hc2].
    split; [intro h; f_equal; exact (hc1 h) | intros h e; injection e as e; exact (hc2 h e)]. }
  apply (@selT_ind (CB ta tb)); [intro h1 | intros _]; cbv beta; [| apply unk].
  destruct (and_inv h1) as [h2 h3].
  destruct (v_is_fork_sound h2 ha) as [la [ra [e1 [hla hra]]]].
  destruct (v_is_fork_sound h3 hb) as [lb [rb [e2 [hlb hrb]]]]. subst ta tb.
  destruct (hC _ _ _ _ hla hlb) as [hl1 hl2].
  destruct (hC _ _ _ _ hra hrb) as [hr1 hr2].
  apply (@selT_ind (CB (TFork la ra) (TFork lb rb))); [intro h4 | intros _]; cbv beta.
  { apply no. intro e. injection e as e1 e2. exact (hl2 (tree_eq_inv _ _ h4) e1). }
  apply (@selT_ind (CB (TFork la ra) (TFork lb rb))); [intro h4 | intros _]; cbv beta.
  { apply no. intro e. injection e as e1 e2. exact (hr2 (tree_eq_inv _ _ h4) e2). }
  apply (@selT_ind (CB (TFork la ra) (TFork lb rb))); [intro h4 | intros _]; cbv beta;
    [| apply unk].
  destruct (and_inv h4) as [h5 h6].
  apply yes. rewrite (hl1 (tree_eq_inv _ _ h5)), (hr1 (tree_eq_inv _ _ h6)). reflexivity.
Qed.

Lemma check_eq_sound {rho : list Tree} {n : nat} {env : Tree} (hE : EnvSat rho n env) :
  forall fuel a b ta tb, Den rho a ta -> Den rho b tb ->
    (check_eq_go_m fuel env a b = TLeaf -> ta = tb) /\
    (check_eq_go_m fuel env a b = N1 -> ta <> tb).
Proof.
  induction fuel as [| xs IH | xl IHl xr IHr]; intros a b ta tb ha hb.
  - split; intro h; discriminate h.
  - rewrite check_unfold_stem.
    exact (check_body hE _ IH (resolve_sound hE _ _ _ ha) (resolve_sound hE _ _ _ hb)).
  - rewrite check_unfold_fork.
    exact (check_body hE _ IHr (resolve_sound hE _ _ _ ha) (resolve_sound hE _ _ _ hb)).
Qed.

(* ================================================================ *)
(* Assumptions                                                      *)
(* ================================================================ *)

(* Recording `u : T` keeps the environment true, given the value of `u` is assumed at `T`. *)
Lemma assume_sound {rho : list Tree} {M : nat} {env tv u a T : Tree}
  (hE : EnvSat rho M env) (hu : symAt rho u = Some a) (hT : Den rho tv T)
  (hB : BUp (S M) T a) : EnvSat rho M (seed_assume_m env tv u).
Proof.
  unfold seed_assume_m, assume_ty_m.
  pose proof (resolve_sound hE (natToTree 16) _ _ hT) as hT'.
  revert hT'. generalize (resolve_head_m (natToTree 16) env tv). intros tv' hT'.
  apply (@selT_ind (EnvSat rho M)); [intros _; exact hE | intros _].
  apply (@selT_ind (EnvSat rho M)); [intros _; exact hE | intro hnf].
  destruct (v_is_fork_sound (not_false_inv hnf) hT') as [tg [td [e [htg htd]]]]. subst T.
  pose proof (resolve_sound hE (natToTree 16) _ _ htd) as hd'.
  revert hd'. generalize (resolve_head_m (natToTree 16) env (v_right_m tv')). intros dat hd'.
  revert htg. generalize (v_left_m tv'). intros tag htg.
  unfold assume_tag_m.
  apply (@selT_ind (EnvSat rho M)); [intro h1 | intros _].
  { pose proof (tree_eq_inv _ _ h1) as e. subst tag.
    pose proof (den_conc_inv htg) as e2. subst tg.
    exact (False_ind _ hB). }
  apply (@selT_ind (EnvSat rho M)); [intro h1 | intros _].
  { pose proof (tree_eq_inv _ _ h1) as e. subst tag.
    pose proof (den_conc_inv htg) as e2. subst tg.
    assert (e3 : a = TLeaf) by exact hB. subst a.
    exact (ECons (LSubst hu (DConc _)) hE). }
  apply (@selT_ind (EnvSat rho M)); [intro h1 | intros _].
  { pose proof (tree_eq_inv _ _ h1) as e. subst tag.
    pose proof (den_conc_inv htg) as e2. subst tg.
    assert (h4 : a = TLeaf \/ a = TStem TLeaf) by exact hB.
    exact (ECons (LBool hu h4) hE). }
  apply (@selT_ind (EnvSat rho M)); [intro h1 | intros _].
  { pose proof (tree_eq_inv _ _ h1) as e. subst tag.
    pose proof (den_conc_inv htg) as e2. subst tg.
    assert (h4 : exists m, a = natToTree m) by exact hB.
    destruct h4 as [m e3]. subst a.
    exact (ECons (LNat hu) hE). }
  apply (@selT_ind (EnvSat rho M)); [intro h1 | intros _].
  { exact (ECons (LTree hu) hE). }
  apply (@selT_ind (EnvSat rho M)); [intros _; exact hE | intro hnf2].
  destruct (v_is_fork_sound (not_false_inv hnf2) hd') as [ta [tb [e [hda hdb]]]]. subst td.
  apply (@selT_ind (EnvSat rho M)); [intro h1 | intros _].
  { pose proof (tree_eq_inv _ _ h1) as e. subst tag.
    pose proof (den_conc_inv htg) as e2. subst tg.
    assert (h4 : a = TLeaf /\ ta = tb) by exact hB. destruct h4 as [e3 e4].
    unfold assume_eq_m.
    apply (@selT_ind (EnvSat rho M)); [intro h2 | intros _].
    - exfalso. exact (proj2 (check_eq_sound hE _ _ _ _ _ hda hdb) (tree_eq_inv _ _ h2) e4).
    - subst a tb. exact (ECons (LEq hda hdb) (ECons (LSubst hu (DConc _)) hE)). }
  apply (@selT_ind (EnvSat rho M)); [intro h1 | intros _].
  { pose proof (tree_eq_inv _ _ h1) as e. subst tag.
    pose proof (den_conc_inv htg) as e2. subst tg.
    assert (h4 : exists v1 v2, a = TFork v1 v2 /\ BUp M ta v1 /\
      forall B, EvalsTo tb v1 B -> BUp M B v2) by exact hB.
    exact (ECons (LSigma hu hda hdb h4) hE). }
  apply (@selT_ind (EnvSat rho M)); [intro h1 | intros _; exact hE].
  pose proof (tree_eq_inv _ _ h1) as e. subst tag.
  pose proof (den_conc_inv htg) as e2. subst tg.
  assert (h4 : forall x, BLo M ta x -> forall B, EvalsTo tb x B ->
    exists y, EvalsTo a x y /\ BUp M B y) by exact hB.
  exact (ECons (LPi hu hda hdb h4) hE).
Qed.

(* ================================================================ *)
(* Machine facts used by the engine                                 *)
(* ================================================================ *)

Lemma reaches_evals_inv {f x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun f x fs) r) : exists y, EvalsTo f x y /\ Reaches (mDeliver y fs) r.
Proof. exact (proj1 (reaches_append_iff (mStart f x) fs r) h). Qed.

(* `seed_as(T, f)` applied to `x` runs `f(x)`. *)
Lemma cut_apply {p x y : Tree} (h : EvalsTo (pair_snd_m p) x y) :
  EvalsTo (TFork (TStem t_seed_as_apply) (TFork TLeaf p)) x y.
Proof.
  exact (evals_S (evals_S (evals_K _ _) (evals_stem _ _) (evals_stem _ _)) (evals_K _ _)
    (evals_S (pair_snd_l1 p) (evals_K _ _) h)).
Qed.

Lemma cut_reaches {p x : Tree} {fs : list Frame} {r : Tree}
  (h : Reaches (MRun (pair_snd_m p) x fs) r) :
  Reaches (MRun (TFork (TStem t_seed_as_apply) (TFork TLeaf p)) x fs) r.
Proof.
  destruct (reaches_evals_inv h) as [y [hy hd]].
  exact (reaches_of_evalsTo _ _ _ _ _ (cut_apply hy) hd).
Qed.

Lemma fix_sig_stem : exists c0, t_fix_sig = TStem c0.
Proof. eexists. reflexivity. Qed.
