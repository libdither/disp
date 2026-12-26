(*
  Disp Minimal Layer 1 Reference Kernel (`core/min_kernel.disp`): Proofs of `MIN_B_SPEC` (Rocq 9)
  ===============================================================================================
  1:1 constructive mirror of `core/lean/MinProofs.lean`.
  Zero `Admitted`, zero axioms (`Closed under the global context` for every audited theorem).
  Zero `Store`, `StoreReplay`, `Replay`, `Paired`, or `Equivalence` dependency.
*)
From Corelib Require Import Init.Prelude Setoids.Setoid.
From DispCore Require Import Tree Lift Semantics Sem MinTree MinLift MinSpec MinModel MinRecursors MinSound.
Import MinTree MinLift MinCore Effects Sequencing.

(* ================================================================ *)
(* 1. `check_eff` Evaluation Bridge & Soundness                     *)
(* ================================================================ *)

Lemma check_eff_eval {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hh1 : forall go goM, (forall r, EvalsTo go r (goM r)) -> EvalsTo h go (hC1 go goM))
  (hh2 : forall go goM, (forall r, EvalsTo go r (goM r)) -> forall fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
  {T v pf r : Tree}
  (hev : EvalsTo4 MinTree.t_check_eff h T v pf r) :
  r = check_eff_m h hC1 hM T v pf.
Proof.
  destruct hev as [r3 [[r2 [[r1 [h1 h2]] h3]] h4]].
  rewrite (evalsTo_det _ _ _ _ h1 (check_eff_l1 h hC1 hM hh1 hh2)) in h2.
  rewrite (evalsTo_det _ _ _ _ h2 (check_eff_l2 h hC1 hM hh1 hh2 T)) in h3.
  rewrite (evalsTo_det _ _ _ _ h3 (check_eff_l3 h hC1 hM hh1 hh2 T v)) in h4.
  exact (evalsTo_det _ _ _ _ h4 (check_eff_l4 h hC1 hM hh1 hh2 T v pf)).
Qed.

Lemma check_eff_run {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hh1 : forall go goM, (forall r, EvalsTo go r (goM r)) -> EvalsTo h go (hC1 go goM))
  (hh2 : forall go goM, (forall r, EvalsTo go r (goM r)) -> forall fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
  (T v pf : Tree) :
  EvalsTo4 MinTree.t_check_eff h T v pf (check_eff_m h hC1 hM T v pf).
Proof.
  eexists. split; [eexists; split; [eexists; split; [
    exact (check_eff_l1 h hC1 hM hh1 hh2) |
    exact (check_eff_l2 h hC1 hM hh1 hh2 T)] |
    exact (check_eff_l3 h hC1 hM hh1 hh2 T v)] |
    exact (check_eff_l4 h hC1 hM hh1 hh2 T v pf)].
Qed.

Theorem check_eff_bound {h T v pf} (row : RowHandler h)
    (ok : EvalsTo4 MinTree.t_check_eff h T v pf tTrue) :
    BLo (S (proofSize pf)) T v.
Proof.
  destruct (row_handler_sound row) as [hC1 [hM [hh1 [hh2 sound]]]].
  exact (check_eff_m_bound sound (eq_sym (check_eff_eval hh1 hh2 ok))).
Qed.

Theorem reject_rogue_univ {h T v X k lvl j pf} (row : RowHandler h) (bound : lvl <= j)
    (e : EvalsTo T v (tEffOp (tTyInUniv j X) k)) :
    ~ EvalsTo4 MinTree.t_check_eff h (tUniv lvl) T pf tTrue.
Proof. intro ok. exact (no_rogue_univ bound e (check_eff_bound row ok)). Qed.

Theorem reject_curry_type {h T f F k lvl pf} (row : RowHandler h)
    (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) :
    ~ EvalsTo4 MinTree.t_check_eff h (tUniv lvl) T pf tTrue.
Proof. intro ok. exact (no_curry_type e (check_eff_bound row ok)). Qed.

Theorem reject_curry_inhabitant {h T f F k pf} (row : RowHandler h)
    (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) (empty : EvalsTo F f tEmpty) :
    ~ EvalsTo4 MinTree.t_check_eff h T f pf tTrue.
Proof. intro ok. exact (no_curry_inhabitant e empty (check_eff_bound row ok)). Qed.

Theorem check_eff_sound_proved :
  forall h T v pf,
    RowHandler h ->
    EvalsTo4 MinTree.t_check_eff h T v pf tTrue ->
    SemInhabits T v.
Proof.
  intros h T v pf hv hev.
  destruct (row_handler_sound hv) as [hC1 [hM [hh1 [hh2 hsound]]]].
  exact (check_eff_m_sound hsound (eq_sym (check_eff_eval hh1 hh2 hev))).
Qed.

(* ================================================================ *)
(* 2. Consistency, Stratification, Well-Foundedness & Anti-Cheat    *)
(* ================================================================ *)

Lemma tEmpty_tySem : TySem 0 tEmpty (fun v => EvalsTo tEmpty v tTrue).
Proof.
  apply tySemEff_bool. intros v r e. right.
  exact (evalsTo_det _ _ _ _ e (evals_K tFalse v)).
Qed.

Lemma tUnit_tySem : TySem 0 tUnit (fun v => EvalsTo tUnit v tTrue).
Proof.
  apply tySemEff_bool. intros v r e. rewrite (evalsTo_det _ _ _ _ e (is_leaf_l1 v)).
  destruct v; [left | right | right]; reflexivity.
Qed.

Lemma tEq_tySem a b : TySem 0 (tEq a b) (fun v => EvalsTo (tEq a b) v tTrue).
Proof.
  apply tySemEff_bool. intros v r e. rewrite (evalsTo_det _ _ _ _ e (Eq_l3 a b v)).
  exact (tree_eq_bool (TFork v a) (TFork TLeaf b)).
Qed.

Theorem no_empty_proved :
  forall h v pf,
    RowHandler h ->
    ~ EvalsTo4 MinTree.t_check_eff h tEmpty v pf tTrue.
Proof.
  intros h v pf hv hev.
  pose proof (check_eff_sound_proved h tEmpty v pf hv hev 0 _ tEmpty_tySem) as h1.
  exact (K_eval_false_absurd h1).
Qed.

Theorem no_unit_to_empty_proved :
  forall h f pf,
    RowHandler h ->
    ~ EvalsTo4 MinTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue.
Proof.
  intros h f pf hv hev.
  assert (hTy : TySem 0 (tFn tUnit tEmpty)
      (fun g => forall a, EvalsTo tUnit a tTrue -> exists y, EvalsTo g a y /\ EvalsTo tEmpty y tTrue)).
  { refine (tySemEff_pi (F := TFork TLeaf tEmpty) (Q := fun _ y => EvalsTo tEmpty y tTrue)
      tUnit_tySem (fun a _ => ex_intro _ tEmpty (evals_K tEmpty a)) _).
    intros a B _ he. rewrite (evalsTo_det _ _ _ _ he (evals_K tEmpty a)). exact tEmpty_tySem. }
  pose proof (check_eff_sound_proved h (tFn tUnit tEmpty) f pf hv hev 0 _ hTy) as hf.
  destruct (hf TLeaf (is_leaf_l1 TLeaf)) as [y [_ hy]].
  exact (K_eval_false_absurd hy).
Qed.

Theorem no_false_eq_proved :
  forall h v pf,
    RowHandler h ->
    ~ EvalsTo4 MinTree.t_check_eff h
        (tEq (natToTree 0) (natToTree 1)) v pf tTrue.
Proof.
  intros h v pf hv hev.
  pose proof (check_eff_sound_proved h (tEq (natToTree 0) (natToTree 1)) v pf hv hev 0 _
    (tEq_tySem (natToTree 0) (natToTree 1))) as hv0.
  destruct (tEq_eval_true_inv hv0) as [_ heq].
  discriminate heq.
Qed.

Theorem no_type_in_type_proved :
  forall h k pf,
    RowHandler h ->
    ~ EvalsTo4 MinTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue.
Proof.
  intros h k pf hv hev.
  exact (reject_rogue_univ hv (le_n k) (Universe_l2 (natToTree k) TLeaf) hev).
Qed.

Theorem no_inf_w_proved :
  forall h v pf,
    RowHandler h ->
    ~ EvalsTo4 MinTree.t_check_eff h
        (tW tUnit (TFork TLeaf tUnit)) v pf tTrue.
Proof.
  intros h v pf hv hev.
  assert (hTy : TySem 0 (tW tUnit (TFork TLeaf tUnit))
      (WSem (fun x => EvalsTo tUnit x tTrue) (fun _ y => EvalsTo tUnit y tTrue))).
  { refine (tySemEff_w (F := TFork TLeaf tUnit) (Q := fun _ y => EvalsTo tUnit y tTrue)
      tUnit_tySem (fun a _ => ex_intro _ tUnit (evals_K tUnit a)) _).
    intros a B _ he. rewrite (evalsTo_det _ _ _ _ he (evals_K tUnit a)). exact tUnit_tySem. }
  pose proof (check_eff_sound_proved h (tW tUnit (TFork TLeaf tUnit)) v pf hv hev 0 _ hTy) as hw.
  clear hev hv.
  induction hw as [a f _ htot _ ih].
  destruct (htot TLeaf (is_leaf_l1 TLeaf)) as [y hy].
  exact (ih TLeaf y (is_leaf_l1 TLeaf) hy).
Qed.

Theorem no_eff_pure_proved :
  forall h T v x,
    RowHandler h ->
    ~ EvalsTo4 MinTree.t_check_eff h T v (tEffPure x) tTrue.
Proof.
  intros h T v x hv hev.
  destruct (row_handler_sound hv) as [hC1 [hM [hh1 [hh2 _]]]].
  pose proof (eq_sym (check_eff_eval hh1 hh2 hev)) as hm.
  unfold check_eff_m, tEffPure in hm.
  cbn [eff_engine_m pair_fst_m pair_snd_m triT] in hm. rewrite tree_eq_refl in hm. discriminate hm.
Qed.

(* ================================================================ *)
(* 3. Stack Monotonicity & Closed Certificate Soundness             *)
(* ================================================================ *)

Lemma stack_le {h k : Tree} {c d : Tree -> (Tree -> Tree) -> Tree}
  {m n : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (h1 : forall g f, (forall r, EvalsTo g r (f r)) -> EvalsTo h g (c g f))
  (h2 : forall g f, (forall r, EvalsTo g r (f r)) -> forall fr, EvalsTo (c g f) fr (m g f fr))
  (k1 : forall g f, (forall r, EvalsTo g r (f r)) -> EvalsTo k g (d g f))
  (k2 : forall g f, (forall r, EvalsTo g r (f r)) -> forall fr, EvalsTo (d g f) fr (n g f fr))
  (step : forall a b f g, GoLe f g -> forall fr, m a f fr = TLeaf -> n b g fr = TLeaf) : StackLe h k.
Proof.
  intros T v pf ok.
  pose proof (eq_sym (check_eff_eval h1 h2 ok)) as hm.
  pose proof (eff_engine_mono h k c d m n step pf _ hm) as hn.
  unfold tTrue. rewrite <- hn.
  exact (check_eff_run k1 k2 T v pf).
Qed.

Theorem stack_monotone_proved :
  forall row larger h k, EvalsTo2 t_row_subset row larger tTrue ->
    EvalsTo t_dispatch_row row h -> EvalsTo t_dispatch_row larger k -> StackLe h k.
Proof.
  intros row larger h k [f [hf hval]] hh hk.
  rewrite (evalsTo_det _ _ _ _ hf (row_subset_l1 row)) in hval.
  pose proof (eq_sym (evalsTo_det _ _ _ _ hval (row_subset_l2 row larger))) as sub.
  rewrite (evalsTo_det _ _ _ _ hh (dispatch_row_l1 row)), (evalsTo_det _ _ _ _ hk (dispatch_row_l1 larger)).
  exact (stack_le (dispatch_row_l2 row) (dispatch_row_l3 row)
    (dispatch_row_l2 larger) (dispatch_row_l3 larger) (dispatch_row_mono sub)).
Qed.

Lemma import_product_sound {N env T v} (he : EnvSat nil N env) (ok : BLo (S N) T v) :
    EnvSat nil N (ty_import_product_m v env T).
Proof.
  pose proof (BLo_BUp _ _ _ ok) as up. clear ok.
  revert env T he up.
  induction v as [|x _|x _ y ih]; intros env T he up;
    try exact (ty_assume_base_sound he (DConc _ _) (DConc _ _) up).
  cbn [ty_import_product_m]. sel_goal heq; [| exact (ty_assume_base_sound he (DConc _ _) (DConc _ _) up)].
  assert (tp : T = tPair (pair_fst_m (pair_fst_m (product_parts_m T)))
      (pair_snd_m (pair_fst_m (product_parts_m T)))).
  { unfold product_parts_m in heq |- *. destruct (tree_eq_m _ _) eqn:same; try discriminate.
    exact (tree_eq_inv _ _ same). }
  rewrite tp in up. destruct (pair_up up) as [hx hy].
  exact (ih _ _ (ty_assume_base_sound he (DConc _ _) (DConc _ _) hx) hy).
Qed.

Definition ImportsOk (N : nat) (node : Tree) : Prop :=
  forall row env, EnvSat nil N env ->
    is_stem_m (cert_walk_m (TStem (TFork row env)) node) = TLeaf ->
    EnvSat nil N (pair_fst_m (cert_walk_m (TStem (TFork row env)) node)).

Lemma cert_walk_ok (node : Tree) (N : nat) (bound : proofSize node <= N) :
    (cert_walk_m TLeaf node = TLeaf ->
      BLo (S N) (pair_fst_m (pair_snd_m (pair_snd_m node)))
        (pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m node))))) /\ ImportsOk N node.
Proof.
  induction node as [| x _ | l r il ir ideps _] using payloadInd.
  - split; unfold ImportsOk; intros; [discriminate | assumption].
  - split; unfold ImportsOk; intros; discriminate.
  - split.
    + intro h. destruct r as [| | deps rest]; try discriminate h.
      destruct rest as [| | T rest]; try discriminate h.
      destruct rest as [| | v pf]; try discriminate h.
      cbn [cert_walk_m is_leaf_m is_fork_m triT selT pair_fst_m pair_snd_m] in h.
      destruct (and_inv (proj2 (and_inv h))) as [hi hc].
      pose proof (proj2 (ideps (size_l (size_r bound))) l t_empty_env ESEmpty hi) as he.
      pose proof (size_r (size_r (size_r (size_r bound)))) as bn.
      pose proof (eff_engine_sound (dispatch_row_c1 l) (dispatch_row_c2 l) _ (dispatch_row_sound l)
        pf N bn nil _ (goal_call_m (TStem T) (TStem v)) pf hc he) as checked.
      exact (goal_call_sound checked (DConc _ T) (DConc _ v)).
    + intros row env he h.
      cbn [cert_walk_m is_leaf_m is_stem_m pair_fst_m pair_snd_m triT selT] in h |- *.
      destruct (row_subset_m (pair_fst_m l) row); try discriminate h.
      destruct (cert_walk_m TLeaf l) eqn:hc; try discriminate h.
      pose proof (proj1 (il (size_l bound)) eq_refl) as dep.
      exact (proj2 (ir (size_r bound)) row _ (import_product_sound he dep) h).
Qed.

Lemma packed_claims_inhabit {entries T v n} (packed : PackedClaims entries T v)
    (up : BUp (S n) T v) : AllInhabit entries.
Proof.
  induction packed as [|T v|T v rest U w P packed ih [f [hf hp]]].
  - exact I.
  - exact (conj (BUp_exact up) I).
  - rewrite (evalsTo_det _ _ _ _ hf (Pair_l1 T)) in hp.
    rewrite (evalsTo_det _ _ _ _ hp (Pair_l2 T U)) in up.
    destruct (pair_up up) as [left right].
    exact (conj (BUp_exact left) (ih right)).
Qed.

Theorem check_cert_entries_sound {c entries} (h : EvalsTo MinTree.t_check_cert c TLeaf)
    (packed : PackedClaims entries (Cert.ty c) (Cert.val c)) : AllInhabit entries.
Proof.
  pose proof (proj1 (cert_walk_ok c (proofSize c) (le_n _))
    (evalsTo_det _ _ _ _ (check_cert_l1 c) h)) as ok.
  exact (packed_claims_inhabit packed (BLo_BUp _ _ _ ok)).
Qed.

Theorem check_cert_sound_proved row deps T v proof
    (h : EvalsTo t_B (TFork row (TFork deps (TFork T (TFork v proof)))) tTrue) :
    SemInhabits T v.
Proof.
  exact (proj1 (check_cert_entries_sound h (packed_single T v))).
Qed.

(* ================================================================ *)
(* 4. Capability-Row Policy & Transitive Import Enforcement         *)
(* ================================================================ *)

Definition RowPolicy (P : Tree -> Prop) (row : Tree) :=
  forall cap, row_has_m row cap = TLeaf -> P cap.

Inductive ImportPath : Tree -> Tree -> Prop :=
  | PathHere (m : Tree) : ImportPath m m
  | PathStep {row deps T v pf dep dst}
      (edge : row_has_m deps dep = TLeaf) (path : ImportPath dep dst) :
      ImportPath (TFork row (TFork deps (TFork T (TFork v pf)))) dst.

Lemma import_checked {row deps T v pf dep}
    (ok : cert_walk_m TLeaf (TFork row (TFork deps (TFork T (TFork v pf)))) = TLeaf)
    (edge : row_has_m deps dep = TLeaf) :
    row_subset_m (pair_fst_m dep) row = TLeaf /\ cert_walk_m TLeaf dep = TLeaf.
Proof.
  cbn [cert_walk_m is_leaf_m is_fork_m is_stem_m selT triT pair_fst_m pair_snd_m] in ok.
  destruct (and_inv (proj2 (and_inv ok))) as [hlist _]. clear ok.
  change (is_stem_m (cert_walk_m (TStem (TFork row t_empty_env)) deps) = TLeaf) in hlist.
  revert hlist. generalize t_empty_env. revert edge.
  induction deps as [| x _ | hd _ tl ih]; intros edge env hlist; try discriminate.
  cbn [cert_walk_m is_leaf_m is_stem_m selT triT pair_fst_m pair_snd_m] in hlist.
  destruct (row_subset_m (pair_fst_m hd) row) eqn:sub; try discriminate hlist.
  destruct (cert_walk_m TLeaf hd) eqn:checked; try discriminate hlist.
  cbn [row_has_m] in edge. sel_hyp edge heq rest; [|exact (ih rest _ hlist)].
  apply tree_eq_inv in heq. subst hd. split; assumption.
Qed.

Theorem import_policy {P : Tree -> Prop} {m dst : Tree} (path : ImportPath m dst)
    (ok : cert_walk_m TLeaf m = TLeaf) (safe : RowPolicy P (pair_fst_m m)) :
    RowPolicy P (pair_fst_m dst).
Proof.
  induction path; [exact safe |].
  destruct (import_checked ok edge) as [sub checked].
  apply IHpath; [exact checked |]. intros cap has. exact (safe cap (row_has_allowed sub has)).
Qed.

Module MinBProofs : MIN_B_SPEC.
  Definition valid_rows       : forall row h, EvalsTo MinTree.t_dispatch_row row h -> RowHandler h :=
    fun row h hev => ex_intro _ row hev.
  Definition check_eff_sound  := check_eff_sound_proved.
  Definition no_empty         := no_empty_proved.
  Definition no_unit_to_empty := no_unit_to_empty_proved.
  Definition no_false_eq      := no_false_eq_proved.
  Definition no_type_in_type  := no_type_in_type_proved.
  Definition no_inf_w         := no_inf_w_proved.
  Definition no_eff_pure      := no_eff_pure_proved.
  Definition stack_monotone   := stack_monotone_proved.
  Definition check_cert_sound := check_cert_sound_proved.
End MinBProofs.

Print Assumptions MinBProofs.valid_rows.
Print Assumptions MinBProofs.check_eff_sound.
Print Assumptions MinBProofs.no_empty.
Print Assumptions MinBProofs.no_unit_to_empty.
Print Assumptions MinBProofs.no_false_eq.
Print Assumptions MinBProofs.no_type_in_type.
Print Assumptions MinBProofs.no_inf_w.
Print Assumptions MinBProofs.no_eff_pure.
Print Assumptions MinBProofs.stack_monotone.
Print Assumptions MinBProofs.check_cert_sound.
Print Assumptions check_cert_entries_sound.
Print Assumptions import_policy.
Print Assumptions reject_rogue_univ.
Print Assumptions reject_curry_type.
Print Assumptions reject_curry_inhabitant.
