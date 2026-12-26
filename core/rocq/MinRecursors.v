(* The two recursion rules use the same step-indexed model as ordinary Pi application. *)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree Lift Semantics Sem MinTree MinLift MinSpec MinModel.
Import MinTree MinLift MinCore Effects Sequencing.

Lemma den_sealed {rho} head {v x} (h : Den rho v x) :
  Den rho (v_fork_m (TStem (TStem head)) (v_fork_m tFalse v)) (sealedFn head x).
Proof. exact (den_v_fork (DConc rho _) (den_v_fork (DConc rho _) h)). Qed.

Definition secondField (F x y : Tree) := sealedFn (delayed_m F x) y.

Lemma advance_inv {m r} (k : nat) (h : Reaches m r) : Reaches (mAdvance k m) r.
Proof.
  revert m h. induction k as [|k ih]; intros m h.
  - exact h.
  - exact (ih _ (proj1 (reaches_iff_step m r) h)).
Qed.

Lemma sigma_start A F x y : mAdvance 66 (mStart (tSigma A F) (TFork x y)) =
    MRun (TFork (TStem (TFork (TStem (TFork TLeaf t_and_then)) A))
    (TFork TLeaf (secondField F x y))) x nil.
Proof. destruct F, y; reflexivity. Qed.

Lemma sigma_split {A F x y r} (e : EvalsTo (tSigma A F) (TFork x y) r) :
  exists m, EvalsTo A x m /\ Seq m (secondField F x y) r.
Proof.
  pose proof (advance_inv 66 e) as h.
  rewrite sigma_start in h.
  apply reaches_run_fork_inv in h.
  change (Reaches (MRun (TFork (TStem (TFork TLeaf t_and_then)) A) x
    (FS (TFork TLeaf (secondField F x y)) x :: nil)) r) in h.
  apply reaches_run_fork_inv in h. rewrite mRule_SK in h.
  assert (nk : forall w, t_and_then <> TFork TLeaf w) by (intros; discriminate).
  destruct (proj1 (and_then_s (mStart A x) (TFork TLeaf (secondField F x y)) x r)
    (deliver_S_notK_inv nk h)) as [m [t [hm [ht seq]]]].
  rewrite (evalsTo_det _ _ _ _ ht (evals_K _ _)) in seq. exact (ex_intro _ m (conj hm seq)).
Qed.

Lemma field_inv {B F x y r} (family : EvalsTo F x B)
  (h : EvalsTo (secondField F x y) tTrue r) : EvalsTo B y r.
Proof.
  assert (call : EvalsTo (delayed_m F x) tTrue B) by
    exact (evals_S (evals_K F tTrue) (evals_K x tTrue) family).
  exact (proj1 (sealed_eval (a:=y) (r:=r) call) h).
Qed.

Lemma pair_second_inv {B x y r} (h : EvalsTo (secondField (TFork TLeaf B) x y) tTrue r) :
    EvalsTo B y r.
Proof. exact (field_inv (evals_K B x) h). Qed.

Lemma pair_up {n A B x y} (h : BUp (S n) (tPair A B) (TFork x y)) :
    BUp (S n) A x /\ BUp (S n) B y.
Proof.
  destruct (BUp_and_then_inv h (fun r => sigma_split (A:=A) (F:=TFork TLeaf B) (x:=x) (y:=y) (r:=r)))
    as [left [[r [e ok]] _]].
  exact (conj left (BUp_of_effUpK (pair_second_inv e) ok)).
Qed.

Lemma in_domain {n A x arg}
  (h : BLo n (tSigma A (sealedFn t_eq_with x)) arg) : BUp (S n) A x.
Proof.
  pose proof (BLo_BUp _ _ _ (BLo_le (le_S _ _ (le_n n)) _ _ h)) as up.
  destruct arg as [|z|a b].
  - destruct up as [[r [e ok]] _].
    assert (bad : EvalsTo (tSigma A (sealedFn t_eq_with x)) TLeaf tFalse) by (exists 12; reflexivity).
    rewrite (evalsTo_det _ _ _ _ e bad) in ok. inversion ok.
  - destruct up as [[r [e ok]] _].
    assert (bad : EvalsTo (tSigma A (sealedFn t_eq_with x)) (TStem z) tFalse) by (exists 13; reflexivity).
    rewrite (evalsTo_det _ _ _ _ e bad) in ok. inversion ok.
  - destruct (BUp_and_then_inv up (fun r => sigma_split (A:=A) (F:=sealedFn t_eq_with x) (x:=a) (y:=b) (r:=r)))
      as [left [[r [e ok]] _]].
    assert (call : EvalsTo (sealedFn t_eq_with x) a (tEq a x)) by
      exact (evals_S (Eq_l1 a) (evals_K x a) (Eq_l2 a x)).
    pose proof (field_inv call e) as hb.
    assert (ty : EffTy 0 (tEq a x) (fun v => EvalsTo (tEq a x) v tTrue)).
    { apply tySemEff_bool. intros v s hv. rewrite (evalsTo_det _ _ _ _ hv (Eq_l3 a x v)).
      exact (tree_eq_bool (TFork v a) (TFork TLeaf x)). }
    pose proof (BUp_exact (BUp_of_effUpK hb ok) _ _ ty) as success.
    rewrite <- (proj2 (tEq_eval_true_inv success)). exact left.
Qed.

Local Strategy opaque [mResume m_step_env_m].

Lemma tree_ih_sound {rho n env A F f x TA TF fn c}
  (ok : EnvSat rho n env) (ha : Den rho A TA) (hf : Den rho F TF) (hd : Den rho f fn) (hx : Den rho x c)
  (ih : BUp (S n) TA c -> exists T y, EvalsTo TF c T /\ EvalsTo fn c y /\ BUp n T y) :
  EnvSat rho n (tree_ih_m env A F f x).
Proof.
  assert (delay : forall v g, Den rho v g ->
    Den rho (v_fork_m (v_stem_m (v_fork_m tFalse v)) (v_fork_m tFalse x)) (delayed_m g c)).
  { intros v g h. exact (den_v_fork (den_v_stem (den_v_fork (DConc rho _) h)) (den_v_fork (DConc rho _) hx)). }
  unfold tree_ih_m. sel_goal h; [|exact ok].
  destruct (is_stem_inv h) as [v hv]. rewrite hv.
  pose proof (den_sealed t_eq_with hx) as de.
  destruct (eval_mach_sim (v:=v) (steps:=natToTree 512) (n:=0) ESEmpty
    (sim_den (DMRun _ (DConc _ t_Sigma) ha (DSTo _ de (DSNil _)))) hv) as [R [er hr]].
  pose proof (reaches_of_evalsTo t_Sigma TA _ (FTo (sealedFn t_eq_with c) :: nil)
    (tSigma TA (sealedFn t_eq_with c)) (Sigma_l1 TA) (Sigma_l2 TA _)) as actual.
  rewrite (mAdvance_det _ _ _ er actual) in hr.
  refine (envSat_push ok (LSPi _ _ (delay _ _ hd) hr (delay _ _ hf) _)).
  intros arg harg T ht.
  destruct (ih (in_domain harg)) as [U [y [hu [hy hb]]]].
  pose proof (evalsTo_det _ _ _ _ ht (evals_S (evals_K TF arg) (evals_K c arg) hu)) as ->.
  exists y. split; [exact (evals_S (evals_K fn arg) (evals_K c arg) hy) |exact hb].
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
  exact (deliver_sealed_inv hr).
Qed.

Lemma delay_inv {F x u T} (h : EvalsTo (delayed_m F x) u T) : EvalsTo F x T.
Proof.
  destruct F as [|f|l r]; [| |destruct l]; try exact (proj1 (reaches_iff_step _ _) h).
  pose proof (evalsTo_det _ _ _ _ h (evals_S_K (evals_K _ u))) as ->. apply evals_K.
Qed.

(* The child induction uses application and two introductions,
   independently of the representation of a typing judgment. *)
Lemma w_induction {lo up : Effects.Rel} {A B F step w}
    (widen : forall T v, lo T v -> up T v)
    (app : forall D G g, lo (tPi D G) g -> Effects.PiLo lo up D G g)
    (arr : forall D G g, Effects.PiLo up lo D G g -> up (tPi D G) g)
    (tree : forall child, WUp lo up A B child -> up (tW A B) child)
    (checked : Effects.PiLo lo up A (wFamily B (tW A B) F) step)
    (h : WUp lo up A B w) :
    exists T y, EvalsTo F w T /\ EvalsTo (sealedFn t_w_rec_h step) w y /\ lo T y.
Proof.
  induction h as [a f ha total kids ih].
  destruct (checked _ ha) as [T [u [ht [hu h1]]]].
  destruct (shape_inv ht) as [pos [hp ht']].
  pose proof (evalsTo_det _ _ _ _ ht' (evals_S (w_at_pos_l1 pos) (evals_K _ pos) (w_at_pos_l2 pos _))) as e.
  subst T.
  assert (hf : up (tPi pos (TFork TLeaf (tW A B))) f).
  { apply arr. intros p hpos.
    destruct (total _ hp p hpos) as [child hc].
    exists (tW A B), child. split; [apply evals_K | split; [exact hc |]].
    exact (tree _ (kids _ hp _ _ hpos hc)). }
  destruct (app _ _ _ h1 _ hf) as [U [v [hU [hv h2]]]].
  pose proof (evalsTo_det _ _ _ _ hU (evals_S (w_at_children_l1 f) (evals_K _ f) (w_at_children_l2 f _))) as e.
  subst U.
  assert (hi : up (tPi pos (compose_m F f)) (compose_m (sealedFn t_w_rec_h step) f)).
  { apply arr. intros p hpos. destruct (total _ hp _ hpos) as [c hc].
    destruct (ih _ hp _ _ hpos hc) as [C [y [he [hy hb]]]].
    exists C, y. split; [exact (evals_S (evals_K F p) hc he) |split].
    - exact (evals_S (evals_K _ p) hc hy).
    - exact (widen _ _ hb). }
  destruct (app _ _ _ h2 _ hi) as [V [y [hV [hy h3]]]].
  exists V, y. split; [exact (delay_inv hV) |split].
  - exact (w_rec_beta a f step u v y hu hv hy).
  - exact h3.
Qed.

Module EffectRecursors.
Import Effects Sequencing.

Lemma apply_pi {n A F f} (h : BLo (S n) (tPi A F) f) : PiLo (BLo n) (BUp n) A F f.
Proof.
  destruct (BLo_effLoK h) as [r [e ok]].
  rewrite (evalsTo_det _ _ _ _ e (pi_eval A F f)) in ok.
  inversion ok; subst. assumption.
Qed.

Lemma assume_pi {n A F f} (h : PiLo (BUp n) (BLo n) A F f) : BUp n (tPi A F) f.
Proof.
  apply (BUp_le (le_S _ _ (le_n n))).
  refine (BUp_of_effUpK (pi_eval A F f) (KForall _ _ _ _ _ _ _ _ (eff_pure_eval _) (KEffTrue _ _))).
  intros a ha T ht. destruct (h a ha) as [U [y [hu [hy hb]]]].
  rewrite (evalsTo_det _ _ _ _ ht hu). exists y. split; assumption.
Qed.

Lemma assume_w {n A B w} (h : WUp (BLo n) (BUp n) A B w) : BUp n (tW A B) w.
Proof.
  apply (BUp_le (le_S _ _ (le_n n))).
  exact (BUp_of_effUpK (w_eval A B w) (KInW _ _ _ _ _ _ _ h (eff_pure_eval _) (KEffTrue _ _))).
Qed.

Lemma w_rec_sound {n A B F step}
    (checked : BLo (S n) (tPi A (wFamily B (tW A B) F)) step) :
    PiLo (BLo (S n)) (BUp (S n)) (tW A B) F (sealedFn t_w_rec_h step).
Proof.
  intros w [[r [e ok]] _].
  rewrite (evalsTo_det _ _ _ _ e (w_eval A B w)) in ok.
  inversion ok as [ | | | | ? ? ? ? ? h _ _]; subst.
  pose proof (le_S _ _ (le_n n)) as lt.
  destruct (w_induction (BLo_BUp n)
    (fun _ _ _ q => apply_pi (BLo_le lt _ _ q))
    (@assume_pi n) (@assume_w n A B) (apply_pi checked) h)
    as [T [y [ht [hy hb]]]].
  exists T, y. split; [exact ht | split; [exact hy | exact (BLo_le lt _ _ hb)]].
Qed.

End EffectRecursors.
