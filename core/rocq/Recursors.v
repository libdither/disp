(* The two recursion rules use the same step-indexed model as ordinary Pi application. *)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Model.
Import KernelTree KernelLift.

Definition sealedFn head data := TFork (TStem head) (TFork TLeaf data).

Lemma den_sealed {rho} head {v x} (h : Den rho v x) :
  Den rho (v_fork_m (TStem (TStem head)) (v_fork_m tFalse v)) (sealedFn head x).
Proof. exact (den_v_fork (DConc rho _) (den_v_fork (DConc rho _) h)). Qed.

(* Only a caller with evidence that x : A may force the recursive result. *)
Lemma in_domain {n A x arg}
  (h : BLo n (tSigma A (sealedFn t_eq_with x)) arg) : BUp (S n) A x.
Proof.
  pose proof (BUp_upK _ _ _ (BLo_BUp (S (S n)) _ _
    (BLo_le n _ (le_S _ _ (le_S _ _ (le_n n))) _ _ h))) as h'.
  rewrite tyKind_sigma in h'.
  destruct h' as [y [e [_ [hy he]]]].
  pose proof (BUp_upK _ _ _ (he (tEq y x) (evals_S (eq_with_l1 y) (evals_K x y) (eq_with_l2 y x)))) as eq.
  rewrite tyKind_eq in eq. destruct eq as [_ ->]. exact hy.
Qed.

Lemma tree_ih_sound {rho n env A F f x TA TF fn c}
  (ok : EnvSat rho n env) (ha : Den rho A TA) (hf : Den rho F TF) (hd : Den rho f fn) (hx : Den rho x c)
  (ih : BUp (S n) TA c -> exists T y, EvalsTo TF c T /\ EvalsTo fn c y /\ BUp n T y) :
  EnvSat rho n (Ops_tree_ih_m env A F f x).
Proof.
  assert (delay : forall v g, Den rho v g ->
    Den rho (v_fork_m (v_stem_m (v_fork_m tFalse v)) (v_fork_m tFalse x)) (delayed_m g c)).
  { intros v g h. exact (den_v_fork (den_v_stem (den_v_fork (DConc rho _) h)) (den_v_fork (DConc rho _) hx)). }
  refine (envSat_push_facts ok (LSPi _ _ (delay _ _ hd)
    (den_sealed t_Sigma_h (den_v_fork ha (den_sealed t_eq_with hx))) (delay _ _ hf) _)).
  intros arg harg T ht.
  destruct (ih (in_domain harg)) as [U [y [hu [hy hb]]]].
  pose proof (evalsTo_det _ _ _ _ ht (evals_S (evals_K TF arg) (evals_K c arg) hu)) as ->.
  exists y. split; [exact (evals_S (evals_K fn arg) (evals_K c arg) hy) |exact hb].
Qed.

Lemma pi_sem {lvl A F P} (h : TySem lvl (tPi A F) P) :
  exists PA (PB : Tree -> Tree -> Prop), TySem lvl A PA /\
    (forall a, PA a -> exists T, EvalsTo F a T) /\
    (forall a T, PA a -> EvalsTo F a T -> TySem lvl T (PB a)) /\
    (forall f, P f <-> forall a, PA a -> exists y, EvalsTo f a y /\ PB a y).
Proof.
  remember (tPi A F) as T eqn:HE.
  induction h as [P0 hp0 | a b | A' fam' PA PB _ _ _ _ _
    | A' fam' PA PB hA _ htot hB _ | j' hj' | A' fam' PA PB _ _ _ _ _ | T0 P0 Q0 _ IHT hiff].
  - exfalso. exact ((proj1 (proj2 (proj2 hp0))) (TFork A F) HE).
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Eq_h_ne_t_Pi_h HE).
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Sigma_h_ne_t_Pi_h HE).
  - unfold tPi in HE. injection HE as HA HF. subst A' fam'.
    exists PA, PB. split; [exact hA | split; [exact htot | split; [exact hB | intro w; split; intro v; exact v]]].
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Pi_h_ne_t_Univ_h (eq_sym HE)).
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Pi_h_ne_t_W_h (eq_sym HE)).
  - destruct (IHT HE) as [PA [PB [hA [htot [hB hp]]]]].
    exists PA, PB. split; [exact hA | split; [exact htot | split; [exact hB |]]].
    intro w. split; intro hw; [exact (proj1 (hp w) (proj2 (hiff w) hw)) | exact (proj1 (hiff w) (proj2 (hp w) hw))].
Qed.

Lemma apply_pi {n A F f a} (hf : BLo (S n) (tPi A F) f) (ha : BUp n A a) :
  exists T y, EvalsTo F a T /\ EvalsTo f a y /\ BLo n T y.
Proof.
  rewrite BLo_succ, tyKind_pi in hf. destruct hf as [h | [k [P [ht h]]]].
  - exact (h a ha).
  - destruct (pi_sem ht) as [PA [PB [hA [tot [hB hp]]]]].
    pose proof (BUp_exact _ _ _ ha k PA hA) as hpa.
    destruct (tot _ hpa) as [T he].
    destruct (proj1 (hp _) h _ hpa) as [y [hy hb]].
    exists T, y. split; [exact he | split; [exact hy |]].
    apply BLo_of_exact. exists k, (PB a). split; [exact (hB _ _ hpa he) |exact hb].
Qed.

Lemma assume_pi {n A F f}
  (h : forall a, BLo n A a -> exists T y, EvalsTo F a T /\ EvalsTo f a y /\ BUp n T y) :
  BUp n (tPi A F) f.
Proof.
  apply (BUp_le n (S n) (le_S _ _ (le_n n))). rewrite BUp_succ, tyKind_pi. split.
  - intros a ha T ht. destruct (h a ha) as [U [y [hu [hy hb]]]].
    pose proof (evalsTo_det _ _ _ _ hu ht) as ->. exists y. exact (conj hy hb).
  - intros k P ht. destruct (pi_sem ht) as [PA [PB [hA [_ [hB hp]]]]].
    apply (proj2 (hp _)). intros a ha.
    assert (ha' : BLo n A a) by (apply BLo_of_exact; exists k, PA; exact (conj hA ha)).
    destruct (h a ha') as [U [y [hu [hy hb]]]].
    exists y. split; [exact hy |exact (BUp_exact _ _ _ hb k (PB a) (hB _ _ ha hu))].
Qed.

Definition wFamily B W F := TFork (TStem (sealedFn t_w_at_shape (TFork W F))) B.

Lemma shape_inv {B W F a T} (h : EvalsTo (wFamily B W F) a T) :
  exists pos, EvalsTo B a pos /\ EvalsTo (sealedFn t_w_at_pos (TFork a (TFork W F))) pos T.
Proof.
  pose (data := TFork W F). pose (cont := sealedFn t_w_at_pos (TFork a data)).
  assert (hc : EvalsTo (sealedFn t_w_at_shape data) a cont).
  { exact (evals_S (w_at_shape_l1 a) (evals_K data a) (w_at_shape_l2 a data)). }
  apply (proj1 (reaches_iff_step _ _)) in h.
  destruct (proj1 (reaches_append_iff (MRun (sealedFn t_w_at_shape data) a nil) (FS B a :: nil) T) h)
    as [v [hv hr]].
  pose proof (evalsTo_det _ _ _ _ hc hv) as e. subst v.
  destruct B as [|b|l r]; [| |destruct l];
    try exact (proj1 (reaches_append_iff (MRun _ a nil) (FRes cont :: nil) T) hr).
  exists r. split; [apply evals_K|exact hr].
Qed.

Lemma delay_inv {F x u T} (h : EvalsTo (delayed_m F x) u T) : EvalsTo F x T.
Proof.
  destruct F as [|f|l r]; [| |destruct l]; try exact (proj1 (reaches_iff_step _ _) h).
  pose proof (evalsTo_det _ _ _ _ h (evals_S_K (evals_K _ u))) as ->. apply evals_K.
Qed.

Lemma w_rec_sound {n A B F step}
  (checked : BLo (S n) (tPi A (wFamily B (tW A B) F)) step) :
  BLo (S (S n)) (tPi (tW A B) F) (w_rec_m step).
Proof.
  apply BLo_of_LoK. rewrite tyKind_pi. intros w hw.
  pose proof (BUp_upK _ _ _ hw) as h. rewrite tyKind_w in h.
  change (WUp (BLo n) (BUp n) A B w) in h. clear hw.
  pose proof (le_S _ _ (le_n n)) as lt.
  induction h as [a f ha total kids ih].
  destruct (apply_pi checked ha) as [T [u [ht [hu h1]]]].
  destruct (shape_inv ht) as [pos [hp ht']].
  pose proof (evalsTo_det _ _ _ _ ht' (evals_S (w_at_pos_l1 pos) (evals_K _ pos) (w_at_pos_l2 pos _))) as e.
  subst T.
  assert (hf : BUp n (tPi pos (TFork TLeaf (tW A B))) f).
  { apply assume_pi. intros p hpos.
    destruct (total _ hp p hpos) as [child hc].
    exists (tW A B), child. split; [apply evals_K | split; [exact hc |]].
    exact (WUp_to_BUp_w _ _ _ _ (kids _ hp _ _ hpos hc)). }
  destruct (apply_pi (BLo_le _ _ lt _ _ h1) hf) as [U [v [hU [hv h2]]]].
  pose proof (evalsTo_det _ _ _ _ hU (evals_S (w_at_children_l1 f) (evals_K _ f) (w_at_children_l2 f _))) as e.
  subst U.
  assert (hi : BUp n (tPi pos (compose_m F f)) (compose_m (w_rec_m step) f)).
  { apply assume_pi. intros p hpos. destruct (total _ hp _ hpos) as [c hc].
    destruct (ih _ hp _ _ hpos hc) as [C [y [he [hy hb]]]].
    exists C, y. split; [exact (evals_S (evals_K F p) hc he) |split].
    - exact (evals_S (evals_K _ p) hc hy).
    - exact (BUp_le _ _ lt _ _ (BLo_BUp _ _ _ hb)). }
  destruct (apply_pi (BLo_le _ _ lt _ _ h2) hi) as [V [y [hV [hy h3]]]].
  exists V, y. split; [exact (delay_inv hV) |split].
  - exact (w_rec_beta a f step u v y hu hv hy).
  - exact (BLo_le _ _ lt _ _ h3).
Qed.
