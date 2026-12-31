(*
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Proofs of `B_SPEC` (Rocq 9)
  ====================================================================================
  Every statement of `Spec.v`, proved with zero `Admitted` and zero axioms
  (`Closed under the global context` for every audited result).
*)

From Corelib Require Import Init.Prelude Setoids.Setoid.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Store Model Recursors Sound.
Import KernelTree KernelLift Effects Sequencing.

(* ================================================================ *)
(* 2. Valid Handler Stacks  *)
(* ================================================================ *)

Lemma valid_row row : RowHandler (dispatch_row_c1 row).
Proof. exists row. apply dispatch_row_l1. Qed.

Theorem valid_stacks_proved :
  RowHandler KernelTree.t_H_PURE /\
  RowHandler KernelTree.t_H_BASE /\
  RowHandler KernelTree.t_H_IND /\
  RowHandler KernelTree.t_H_DATA /\
  RowHandler KernelTree.t_H_ELIM /\
  RowHandler KernelTree.t_H_FULL /\
  RowHandler KernelTree.t_H_HYBRID /\
  RowHandler KernelTree.t_H_INTENSIONAL /\
  (forall row h, EvalsTo KernelTree.t_dispatch_row row h -> RowHandler h).
Proof.
  repeat split.
  - exact (valid_row t_ROW_PURE).
  - exact (valid_row t_ROW_BASE).
  - exact (valid_row t_ROW_IND).
  - exact (valid_row t_ROW_DATA).
  - exact (valid_row t_ROW_ELIM).
  - exact (valid_row t_ROW_FULL).
  - exact (valid_row t_ROW_HYBRID).
  - exact (valid_row t_ROW_INTENSIONAL).
  - intros row h hev. exists row. exact hev.
Qed.

(* ================================================================ *)
(* 3. `check_eff` Evaluation Bridge & Compositional Soundness       *)
(* ================================================================ *)

Lemma check_eff_eval {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree}
  (hh1 : forall go goM, (forall r, EvalsTo go r (goM r)) -> EvalsTo h go (hC1 go goM))
  (hh2 : forall go goM, (forall r, EvalsTo go r (goM r)) -> forall fr, EvalsTo (hC1 go goM) fr (hM go goM fr))
  {T v pf r : Tree}
  (hev : EvalsTo4 KernelTree.t_check_eff h T v pf r) :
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
  EvalsTo4 KernelTree.t_check_eff h T v pf (check_eff_m h hC1 hM T v pf).
Proof.
  eexists. split; [eexists; split; [eexists; split; [
    exact (check_eff_l1 h hC1 hM hh1 hh2) |
    exact (check_eff_l2 h hC1 hM hh1 hh2 T)] |
    exact (check_eff_l3 h hC1 hM hh1 hh2 T v)] |
    exact (check_eff_l4 h hC1 hM hh1 hh2 T v pf)].
Qed.

Theorem check_eff_bound {h T v pf} (row : RowHandler h)
    (ok : EvalsTo4 KernelTree.t_check_eff h T v pf tTrue) :
    BLo (S (proofSize pf)) T v.
Proof.
  destruct (row_handler_sound row) as [hC1 [hM [hh1 [hh2 sound]]]].
  exact (check_eff_m_bound sound (eq_sym (check_eff_eval hh1 hh2 ok))).
Qed.

Theorem reject_rogue_univ {h T v X k lvl j pf} (row : RowHandler h) (bound : lvl <= j)
    (e : EvalsTo T v (tEffOp (tTyInUniv j X) k)) :
    ~ EvalsTo4 KernelTree.t_check_eff h (tUniv lvl) T pf tTrue.
Proof. intro ok. exact (no_rogue_univ bound e (check_eff_bound row ok)). Qed.

Theorem reject_curry_type {h T f F k lvl pf} (row : RowHandler h)
    (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) :
    ~ EvalsTo4 KernelTree.t_check_eff h (tUniv lvl) T pf tTrue.
Proof. intro ok. exact (no_curry_type e (check_eff_bound row ok)). Qed.

Theorem reject_curry_inhabitant {h T f F k pf} (row : RowHandler h)
    (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) (empty : EvalsTo F f tEmpty) :
    ~ EvalsTo4 KernelTree.t_check_eff h T f pf tTrue.
Proof. intro ok. exact (no_curry_inhabitant e empty (check_eff_bound row ok)). Qed.

Theorem check_eff_sound_proved :
  forall h T v pf,
    RowHandler h ->
    EvalsTo4 KernelTree.t_check_eff h T v pf tTrue ->
    SemInhabits T v.
Proof.
  intros h T v pf hv hev.
  destruct (row_handler_sound hv) as [hC1 [hM [hh1 [hh2 hsound]]]].
  exact (check_eff_m_sound hsound (eq_sym (check_eff_eval hh1 hh2 hev))).
Qed.

(* ================================================================ *)
(* 4. Consistency, Stratification, Well-Foundedness & Anti-Cheat    *)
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
    ~ EvalsTo4 KernelTree.t_check_eff h tEmpty v pf tTrue.
Proof.
  intros h v pf hv hev.
  pose proof (check_eff_sound_proved h tEmpty v pf hv hev 0 _ tEmpty_tySem) as h1.
  exact (K_eval_false_absurd h1).
Qed.

Theorem no_unit_to_empty_proved :
  forall h f pf,
    RowHandler h ->
    ~ EvalsTo4 KernelTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue.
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
    ~ EvalsTo4 KernelTree.t_check_eff h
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
    ~ EvalsTo4 KernelTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue.
Proof.
  intros h k pf hv hev.
  exact (reject_rogue_univ hv (le_n k) (Universe_l2 (natToTree k) TLeaf) hev).
Qed.

Theorem no_inf_w_proved :
  forall h v pf,
    RowHandler h ->
    ~ EvalsTo4 KernelTree.t_check_eff h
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
    ~ EvalsTo4 KernelTree.t_check_eff h T v (tEffPure x) tTrue.
Proof.
  intros h T v x hv hev.
  destruct (row_handler_sound hv) as [hC1 [hM [hh1 [hh2 _]]]].
  pose proof (eq_sym (check_eff_eval hh1 hh2 hev)) as hm.
  unfold check_eff_m, tEffPure in hm.
  cbn [eff_engine_m pair_fst_m pair_snd_m triT] in hm. rewrite tree_eq_refl in hm. discriminate hm.
Qed.

(* ================================================================ *)
(* 5. Stack monotonicity for induction and eliminators              *)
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

Lemma import_product_sound {N env T v} (he : EnvSat nil N env) (up : BUp (S N) T v) :
    EnvSat nil N (Ty_assume_verified_m env T v).
Proof.
  unfold Ty_assume_verified_m. revert env T he up.
  induction v as [|x _|x _ y ih]; intros env T he up;
    try exact (Ty_assume_closed_sound he up).
  cbn [Ty_import_product_m]. sel_goal heq; [| exact (Ty_assume_closed_sound he up)].
  assert (tp : T = tPair (pair_fst_m (pair_fst_m (product_parts_m T)))
      (pair_snd_m (pair_fst_m (product_parts_m T)))).
  { unfold product_parts_m in heq |- *. destruct (tree_eq_m _ _) eqn:same; try discriminate.
    exact (tree_eq_inv _ _ same). }
  rewrite tp in up. destruct (pair_up up) as [hx hy].
  exact (ih _ _ (Ty_assume_closed_sound he hx) hy).
Qed.

(* ---------------------------------------------------------------- *)
(* One walker for every theory. `cert_walk_th` asks a theory four   *)
(* questions. A model of the theory interprets its answers, and the *)
(* walk is sound for that interpretation. The core and the power    *)
(* kernels are two instances.                                       *)
(* ---------------------------------------------------------------- *)

Notation askAllowed := TLeaf (only parsing).
Notation askLe := (TFork TLeaf TLeaf) (only parsing).
Notation askCheck := (TFork TLeaf (TFork TLeaf TLeaf)) (only parsing).
Notation askAssume := (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))) (only parsing).

(* What environments and accepted claims mean, as preserved by a theory's answers. *)
Record TheoryModel (ask : Tree -> Tree -> Tree) := {
  Inv : Tree -> Prop;
  ClaimOk : Tree -> Tree -> Tree -> Prop;
  model_empty : Inv t_empty_env;
  model_check : forall mode env T v pf, ask askAllowed mode = TLeaf -> Inv env ->
    ask askCheck (TFork mode (TFork env (TFork T (TFork v pf)))) = TLeaf -> ClaimOk mode T v;
  model_assume : forall mode env dep, ask askLe (TFork (pair_fst_m dep) mode) = TLeaf -> Inv env ->
    ClaimOk (pair_fst_m dep) (Cert.ty dep) (Cert.val dep) -> Inv (ask askAssume (TFork env dep))
}.
Arguments Inv {ask}. Arguments ClaimOk {ask}. Arguments model_empty {ask}.
Arguments model_check {ask} _ {mode env T v pf}. Arguments model_assume {ask} _ {mode env dep}.

Inductive ImportPath : Tree -> Tree -> Prop :=
  | PathHere (m : Tree) : ImportPath m m
  | PathStep {row deps T v pf dep dst}
      (edge : row_has_m deps dep = TLeaf) (path : ImportPath dep dst) :
      ImportPath (TFork row (TFork deps (TFork T (TFork v pf)))) dst.

Section Walk.
Context {th : Tree} {c1 : Tree -> Tree} {ask : Tree -> Tree -> Tree}.
Let walk := cert_walk_th_m th c1 ask.

Lemma walk_fields mode deps T v pf :
  let list := walk (TStem (TFork mode t_empty_env)) deps in
  walk TLeaf (TFork mode (TFork deps (TFork T (TFork v pf)))) =
    selT (ask askAllowed mode) (selT (is_stem_m list)
      (ask askCheck (TFork mode (TFork (pair_fst_m list) (TFork T (TFork v pf)))))
      (TStem TLeaf)) (TStem TLeaf).
Proof. reflexivity. Qed.

Lemma walk_cons mode env dep rest :
  walk (TStem (TFork mode env)) (TFork dep rest) =
    selT (selT (ask askLe (TFork (pair_fst_m dep) mode)) (walk TLeaf dep) (TStem TLeaf))
      (walk (TStem (TFork mode (ask askAssume (TFork env dep)))) rest) TLeaf.
Proof. reflexivity. Qed.

(* An accepted certificate has five fields, an allowed mode, checked imports, and a checked claim. *)
Lemma walk_cert {c} (ok : walk TLeaf c = TLeaf) :
  exists mode deps T v pf, c = TFork mode (TFork deps (TFork T (TFork v pf))) /\
    ask askAllowed mode = TLeaf /\
    is_stem_m (walk (TStem (TFork mode t_empty_env)) deps) = TLeaf /\
    ask askCheck (TFork mode (TFork (pair_fst_m (walk (TStem (TFork mode t_empty_env)) deps))
      (TFork T (TFork v pf)))) = TLeaf.
Proof.
  destruct c as [| | mode [| | deps [| | T [| | v pf]]]]; try discriminate ok.
  rewrite walk_fields in ok.
  destruct (and_inv ok) as [allowed rest]. destruct (and_inv rest) as [imports checked].
  exists mode, deps, T, v, pf. exact (conj eq_refl (conj allowed (conj imports checked))).
Qed.

(* An accepted import list admits its head, checks it, and extends the environment by it. *)
Lemma walk_import {mode env dep rest}
    (ok : is_stem_m (walk (TStem (TFork mode env)) (TFork dep rest)) = TLeaf) :
  let next := walk (TStem (TFork mode (ask askAssume (TFork env dep)))) rest in
  ask askLe (TFork (pair_fst_m dep) mode) = TLeaf /\ walk TLeaf dep = TLeaf /\
    is_stem_m next = TLeaf /\ walk (TStem (TFork mode env)) (TFork dep rest) = next.
Proof.
  rewrite walk_cons in ok |- *.
  destruct (ask askLe (TFork (pair_fst_m dep) mode)); try discriminate ok.
  destruct (walk TLeaf dep); try discriminate ok.
  exact (conj eq_refl (conj eq_refl (conj ok eq_refl))).
Qed.

Theorem cert_walk_th_sound (M : TheoryModel ask) (node : Tree) :
  (walk TLeaf node = TLeaf -> ClaimOk M (pair_fst_m node) (Cert.ty node) (Cert.val node)) /\
  forall mode env, Inv M env -> is_stem_m (walk (TStem (TFork mode env)) node) = TLeaf ->
    Inv M (pair_fst_m (walk (TStem (TFork mode env)) node)).
Proof.
  induction node as [| x _ | l r il ir ideps _] using payloadInd.
  - split; [discriminate | intros mode env he _; exact he].
  - split; [discriminate | intros mode env _ h; discriminate h].
  - split.
    + intro h. destruct (walk_cert h) as [mode [deps [T [v [pf [e [allowed [imports checked]]]]]]]].
      injection e as -> ->.
      exact (model_check M allowed (proj2 ideps _ _ (model_empty M) imports) checked).
    + intros mode env he h. destruct (walk_import h) as [le [checked [rest e]]]. rewrite e.
      exact (proj2 ir _ _ (model_assume M le he (proj1 il checked)) rest).
Qed.

(* Every listed import is admitted by the importer's mode and is itself accepted. *)
Lemma walk_dep {mode deps dep} (edge : row_has_m deps dep = TLeaf) : forall env,
  is_stem_m (walk (TStem (TFork mode env)) deps) = TLeaf ->
  ask askLe (TFork (pair_fst_m dep) mode) = TLeaf /\ walk TLeaf dep = TLeaf.
Proof.
  revert edge. induction deps as [| x _ | hd _ tl ih]; intros edge env ok; try discriminate edge.
  destruct (walk_import ok) as [le [checked [rest _]]].
  cbn [row_has_m] in edge. sel_hyp edge heq later; [|exact (ih later _ rest)].
  apply tree_eq_inv in heq. subst hd. exact (conj le checked).
Qed.

(* A property of modes that imports inherit holds along every import path. *)
Theorem cert_walk_th_policy {Safe : Tree -> Prop}
    (inherit : forall dep mode, ask askLe (TFork dep mode) = TLeaf -> Safe mode -> Safe dep) {m dst}
    (path : ImportPath m dst) (ok : walk TLeaf m = TLeaf) (safe : Safe (pair_fst_m m)) :
  Safe (pair_fst_m dst).
Proof.
  induction path as [| row deps T v pf dep dst edge path ih]; [exact safe |].
  destruct (walk_cert ok) as [mode' [deps' [T' [v' [pf' [e [_ [imports _]]]]]]]].
  injection e as <- <- _ _ _. destruct (walk_dep edge _ imports) as [le checked].
  exact (ih checked (inherit _ _ le safe)).
Qed.
End Walk.

(* A lower bound at one size gives the upper bound at every size. *)
Lemma BLo_BUp_all {m T v} (h : BLo m T v) (n : nat) : BUp n T v.
Proof. exact (BUp_le (size_max_r m n) _ _ (BLo_BUp _ _ _ (BLo_le (size_max_l m n) _ _ h))). Qed.

Lemma check_claim_sound {row env T v pf} (he : forall N, EnvSat nil N env)
    (ok : check_claim_m (dispatch_row_c1 row) (dispatch_row_c2 row) (dispatch_row_m row) env
      (TFork T (TFork v pf)) = TLeaf) : BLo (S (proofSize pf)) T v.
Proof.
  pose proof (eff_engine_sound (dispatch_row_c1 row) (dispatch_row_c2 row) _ (dispatch_row_sound row)
    pf _ (le_n _) nil _ (goal_call_m (TStem T) (TStem v)) pf ok (he _)) as checked.
  exact (goal_call_sound checked (DConc _ T) (DConc _ v)).
Qed.

(* The core theory: facts hold at every size, and an accepted claim has its type at some size. *)
Definition coreModel : TheoryModel core_theory_m.
Proof.
  refine {| Inv := fun env => forall N, EnvSat nil N env; ClaimOk := fun _ T v => exists n, BLo n T v |}.
  - intro N. exact ESEmpty.
  - intros mode env T v pf _ he ok. exists (S (proofSize pf)). exact (check_claim_sound he ok).
  - intros mode env dep _ he [n ok] N. exact (import_product_sound (he N) (BLo_BUp_all ok _)).
Defined.

Lemma cert_walk_ok (node : Tree) :
  (cert_walk_m TLeaf node = TLeaf -> exists n, BLo n (Cert.ty node) (Cert.val node)) /\
  forall row env, (forall N, EnvSat nil N env) ->
    is_stem_m (cert_walk_m (TStem (TFork row env)) node) = TLeaf ->
    forall N, EnvSat nil N (pair_fst_m (cert_walk_m (TStem (TFork row env)) node)).
Proof. exact (cert_walk_th_sound coreModel node). Qed.

(* Retain the evaluation witness until each product has been split. *)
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

Theorem check_cert_entries_sound {c entries} (h : EvalsTo KernelTree.t_check_cert c TLeaf)
    (packed : PackedClaims entries (Cert.ty c) (Cert.val c)) : AllInhabit entries.
Proof.
  destruct (proj1 (cert_walk_ok c) (evalsTo_det _ _ _ _ (check_cert_l1 c) h)) as [n ok].
  exact (packed_claims_inhabit packed (BLo_BUp_all ok 1)).
Qed.

Theorem check_cert_sound_proved row deps T v proof
    (h : EvalsTo t_B (TFork row (TFork deps (TFork T (TFork v proof)))) tTrue) :
    SemInhabits T v.
Proof.
  exact (proj1 (check_cert_entries_sound h (packed_single T v))).
Qed.

Definition RowPolicy (P : Tree -> Prop) (row : Tree) :=
  forall cap, row_has_m row cap = TLeaf -> P cap.

Definition ElimRow := RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = TLeaf).

Lemma absent {row cap} (fits : ElimRow row)
  (miss : row_has_m t_ROW_ELIM cap = tFalse) : row_has_m row cap = tFalse.
Proof.
  assert (h : row_has_m row cap <> TLeaf).
  { intro hit. rewrite (fits cap hit) in miss. discriminate. }
  clear fits. induction row as [| x _ | hd _ tl ih]; try reflexivity.
  cbn [row_has_m] in h |- *. destruct (tree_eq_m hd cap); [contradiction | apply ih | apply ih]; exact h.
Qed.

Definition ElimRejects (g : Tree) (go : Tree -> Tree) (ctx goal k : Tree) (tag : nat) (args : Tree) :=
  let frame := TFork ctx (TFork goal (TFork (TFork (natToTree tag) args) k)) in
  (forall x, EvalsTo g x (go x)) ->
    EvalsTo2 t_H_ELIM g frame tFalse /\
    forall row, ElimRow row -> EvalsTo3 t_dispatch_row row g frame tFalse.

Lemma refuse {g go ctx goal k tag args}
  (no : let op := TFork (natToTree tag) args in
        let f := TFork ctx (TFork goal (TFork op k)) in
        H_ELIM_m g go f = tFalse /\ proj_pure_m op = TLeaf /\
        proj_pi_m op = TLeaf /\ proj_univ_m op = TLeaf /\
        proj_tree_rec_m op = TLeaf /\ proj_w_rec_m op = TLeaf /\
        tree_eq_m (natToTree tag) (natToTree 17) = tFalse /\
        tree_eq_m (natToTree tag) (natToTree 18) = tFalse) :
  ElimRejects g go ctx goal k tag args.
Proof.
  intro hg. destruct no as [fixed [pure [pi [univ [tr [wr [splitOff eqOff]]]]]]]. split.
  - eexists. split; [exact (H_ELIM_l1 g go hg) | rewrite <- fixed; apply H_ELIM_l2; exact hg].
  - intros row fits. eexists. split.
    + eexists. split; [exact (dispatch_row_l1 _) | exact (dispatch_row_l2 _ g go hg)].
    + pose proof (absent (cap := TFork (natToTree 2) TLeaf) fits eq_refl) as recOff.
      enough (reject : dispatch_row_m row g go (TFork ctx (TFork goal
        (TFork (TFork (natToTree tag) args) k))) = tFalse)
        by (rewrite <- reject; apply dispatch_row_l3; exact hg).
      unfold dispatch_row_m. unfold H_ELIM_m in fixed.
      cbn [natToTree] in recOff. rewrite recOff.
      cbn [pair_fst_m pair_snd_m triT] in fixed |- *. rewrite pure, pi, univ, tr, wr, splitOff, eqOff in fixed |- *.
      destruct (is_stem_m (proj_ind_m (TFork (natToTree tag) args))); [reflexivity | |].
      all: destruct (is_stem_m (proj_w_m (TFork (natToTree tag) args))); try reflexivity.
      all: refine (selT_ind (P := fun x => x = tFalse) (fun _ => fixed) (fun _ => eq_refl)).
Qed.

Theorem elim_rejects_recursion g go ctx goal k args :
  let rejects := fun tag => ElimRejects g go ctx goal k tag args in
  rejects 10 /\ rejects 11 /\ rejects 12.
Proof. repeat apply conj; apply refuse; repeat split; reflexivity. Qed.

Theorem elim_rejects_w_fix g go env next goal k steps A rest resume
  (read : Ops_read_m env goal steps = TStem (TFork (TStem TLeaf) (TFork A (TFork rest resume)))) :
  ElimRejects g go (TFork env next) goal k 13 steps.
Proof.
  assert (reject : Ops_w_step_m g go (TFork (TFork env next)
    (TFork goal (TFork (TFork TLeaf steps) k))) = tFalse).
  { unfold Ops_w_step_m. cbn [pair_fst_m pair_snd_m triT]. rewrite read. reflexivity. }
  apply refuse. repeat split; exact reject.
Qed.

Theorem import_policy {P : Tree -> Prop} {m dst : Tree} (path : ImportPath m dst)
    (ok : cert_walk_m TLeaf m = TLeaf) (safe : RowPolicy P (pair_fst_m m)) :
    RowPolicy P (pair_fst_m dst).
Proof.
  refine (cert_walk_th_policy (Safe := RowPolicy P) _ path ok safe).
  intros dep mode sub own cap has. change (row_subset_m dep mode = TLeaf) in sub.
  exact (own cap (row_has_allowed sub has)).
Qed.

Theorem elim_import body dst
  (ok : EvalsTo t_check_cert (TFork t_ROW_ELIM body) tTrue)
  (path : ImportPath (TFork t_ROW_ELIM body) dst) : ElimRow (pair_fst_m dst).
Proof.
  exact (import_policy (P := fun c => row_has_m t_ROW_ELIM c = TLeaf)
    path (evalsTo_det _ _ _ _ (check_cert_l1 _) ok) (fun _ h => h)).
Qed.

Lemma resolve_log xs v :
  resolve_head_m (tagLog (matchesTag (natToTree 1)) xs) v = resolve_head_m xs v /\
  deep_resolve_m (tagLog (matchesTag (natToTree 1)) xs) v = deep_resolve_m xs v.
Proof.
  revert v. induction xs as [| |l _ rest ih]; intro v; try (split; reflexivity).
  assert (head := fun u => proj1 (ih u)). assert (deep := fun u => proj2 (ih u)).
  change (natToTree 1) with (TFork TLeaf TLeaf). cbn [tagLog]. unfold matchesTag.
  destruct (tree_eq_m (pair_fst_m l) (TFork TLeaf TLeaf)) eqn:h;
    cbn [resolve_head_m deep_resolve_m]; rewrite ?h, ?head, ?deep; split; try reflexivity.
  all: first [destruct (v_is_sym_m v) eqn:e; try reflexivity; destruct rest; cbn [resolve_head_m]; rewrite ?e; reflexivity
             |destruct (is_stem_m v) eqn:e; try reflexivity; destruct rest; cbn [deep_resolve_m]; rewrite ?e; reflexivity].
Qed.

(* Keep the equality context fixed while filtering the memo log. *)
Lemma memo_log xs full f x :
  env_lookup_memo_m (tagLog (matchesTag (natToTree 9)) xs) full f x = env_lookup_memo_m xs full f x.
Proof.
  induction xs as [| |l _ rest ih]; try reflexivity.
  cbn [tagLog]. unfold matchesTag in *.
  destruct (tree_eq_m (pair_fst_m l) (natToTree 9)) eqn:h;
    cbn [env_lookup_memo_m]; rewrite ?h, !ih; destruct (is_fork_m l); reflexivity.
Qed.

Local Lemma match_eq {t k} (h : matchesTag t k = true) : k = t.
Proof.
  unfold matchesTag in h. destruct (tree_eq_m k t) eqn:e; try discriminate.
  exact (tree_eq_inv _ _ e).
Qed.
Theorem store_observations {s t home x y} (h : SameHistory s t home x y)
    (tag k v f full : Tree) :
    pair_fst_m x = pair_fst_m y /\
    env_lookup_memo_m (read s (home (natToTree 9)) x) full f k =
      env_lookup_memo_m (read t (home (natToTree 9)) y) full f k /\
    env_lookup_tagged_m (read s (home tag) x) tag k = env_lookup_tagged_m (read t (home tag) y) tag k /\
    env_has_pair_m (read s (home tag) x) tag k v = env_has_pair_m (read t (home tag) y) tag k v /\
    resolve_head_m (read s (home (natToTree 1)) x) v = resolve_head_m (read t (home (natToTree 1)) y) v /\
    deep_resolve_m (read s (home (natToTree 1)) x) v = deep_resolve_m (read t (home (natToTree 1)) y) v.
Proof.
  split.
  { induction h; [rewrite !clear | reflexivity | rewrite !flag]; auto. }
  pose proof (history_project h (matchesTag (natToTree 9)) (home (natToTree 9))
    (fun _ e => f_equal home (match_eq e))) as hm.
  split. { rewrite <- (memo_log (read s _ x)), hm, memo_log. reflexivity. }
  pose proof (history_project h (matchesTag tag) (home tag) (fun _ e => f_equal home (match_eq e))) as ht.
  destruct (log_readers (read s (home tag) x) tag k v) as [get has].
  destruct (log_readers (read t (home tag) y) tag k v) as [get' has'].
  rewrite ht, get' in get. rewrite ht, has' in has.
  pose proof (history_project h (matchesTag (natToTree 1)) (home (natToTree 1))
    (fun _ e => f_equal home (match_eq e))) as hs.
  destruct (resolve_log (read s (home (natToTree 1)) x) v) as [sh sd].
  destruct (resolve_log (read t (home (natToTree 1)) y) v) as [sh' sd'].
  rewrite hs, sh' in sh. rewrite hs, sd' in sd.
  repeat split; congruence.
Qed.

Module BProofs : B_SPEC.
  Definition valid_stacks := valid_stacks_proved.
  Definition check_eff_sound         := check_eff_sound_proved.
  Definition no_empty                := no_empty_proved.
  Definition no_unit_to_empty        := no_unit_to_empty_proved.
  Definition no_false_eq             := no_false_eq_proved.
  Definition no_type_in_type         := no_type_in_type_proved.
  Definition no_inf_w                := no_inf_w_proved.
  Definition no_eff_pure             := no_eff_pure_proved.
  Definition stack_monotone          := stack_monotone_proved.
  Definition check_cert_sound := check_cert_sound_proved.
End BProofs.

Print Assumptions tySemEff_det.
Print Assumptions tySemEff_cumul.
Print Assumptions tySemEff_bool.
Print Assumptions Effects.bridge.
Print Assumptions Effects.BLo_BUp.
Print Assumptions Effects.BLo_le.
Print Assumptions Effects.BUp_le.
Print Assumptions Effects.exact_transfer.
Print Assumptions Effects.sem_effLoK.
Print Assumptions Effects.BUp_of_effUpK.
Print Assumptions Effects.exactIn_effLoK.
Print Assumptions Effects.BLo_effLoK.
Print Assumptions Effects.BUp_of_success.
Print Assumptions Sequencing.EffSem_iff.
Print Assumptions Sequencing.valid_eff_ty.
Print Assumptions Sequencing.ValidEff_op.
Print Assumptions Sequencing.ValidEff_and_then.
Print Assumptions Sequencing.EffLoK_and_then.
Print Assumptions Sequencing.EffUpK_and_then_inv.
Print Assumptions Sequencing.BUp_and_then_inv.
Print Assumptions Sequencing.BLo_and_then.
Print Assumptions Sequencing.ValidEff_and_then_typed.
Print Assumptions Sequencing.decides_sound.
Print Assumptions reject_rogue_univ.
Print Assumptions reject_curry_type.
Print Assumptions reject_curry_inhabitant.
Print Assumptions Sequencing.no_rogue_univ.
Print Assumptions Sequencing.no_curry_type.
Print Assumptions Sequencing.no_curry_inhabitant.
Print Assumptions Sequencing.tySemEff_data.
Print Assumptions Sequencing.eff_pure_eval.
Print Assumptions Sequencing.and_then_to.
Print Assumptions Sequencing.and_then_s.
Print Assumptions Sequencing.EffSem_and_then.
Print Assumptions Sequencing.EffUpK_and_then_iff.
Print Assumptions Sequencing.tySemEff_valid.
Print Assumptions Sequencing.tySemEff_pi.
Print Assumptions Sequencing.tySemEff_w.
Print Assumptions EffectRecursors.w_rec_sound.
Print Assumptions Sequencing.tySemEff_univ.
Print Assumptions Sequencing.tySemEff_request_lt.
Print Assumptions Sequencing.tySemEff_no_curry.
Print Assumptions import_product_sound.
Print Assumptions BProofs.valid_stacks.
Print Assumptions BProofs.check_eff_sound.
Print Assumptions BProofs.no_empty.
Print Assumptions BProofs.no_unit_to_empty.
Print Assumptions BProofs.no_false_eq.
Print Assumptions BProofs.no_type_in_type.
Print Assumptions BProofs.no_inf_w.
Print Assumptions BProofs.no_eff_pure.
Print Assumptions BProofs.stack_monotone.
Print Assumptions cert_walk_ok.
Print Assumptions cert_walk_th_sound.
Print Assumptions cert_walk_th_policy.
Print Assumptions check_cert_entries_sound.
Print Assumptions BProofs.check_cert_sound.
Print Assumptions elim_rejects_recursion.
Print Assumptions elim_rejects_w_fix.
Print Assumptions elim_import.
Print Assumptions store_partition.
Print Assumptions history_project.
Print Assumptions store_observations.
