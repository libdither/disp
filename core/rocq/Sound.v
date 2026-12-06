(*
  Disp Blessed Core (`B`): the engine is sound (Rocq 9)
  =====================================================
  100% constructive mirror of `lib_new/Lean/Sound.lean` (zero axioms).
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Model.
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

(* ================================================================ *)
(* Requests, fuel, and the 3-way induction statement                *)
(* ================================================================ *)

Definition RRun (env depth nx mach k : Tree) : Tree :=
  TFork TLeaf (TFork env (TFork depth (TFork nx (TFork mach k)))).

Definition RChk (env depth nx tv v k : Tree) : Tree :=
  TFork N1 (TFork env (TFork depth (TFork nx (TFork tv (TFork v k))))).

Definition RRet (env nx v k : Tree) : Tree :=
  TFork N2 (TFork env (TFork nx (TFork v k))).

Definition RInv (env depth nx mach k : Tree) : Tree :=
  TFork N3 (TFork env (TFork depth (TFork nx (TFork mach k)))).

Fixpoint flen (f : Tree) : nat :=
  match f with
  | TLeaf => 0
  | TStem x => S (flen x)
  | TFork _ x => S (flen x)
  end.

Definition OkAt (N : nat) (req : Tree) : Prop :=
  exists f, flen f <= N /\ b_engine_m f req = TLeaf.

Definition StepOk (N : nat) (goM : Tree -> Tree) : Prop :=
  forall req, goM req = TLeaf -> OkAt N req.

Lemma okAt_inv {N : nat} {req : Tree} (h : OkAt N req) :
  exists N0 go goM fl, N0 < N /\ StepOk N0 goM /\
    b_step_m go goM fl (pair_fst_m req) (pair_snd_m req) = TLeaf.
Proof.
  destruct h as [f [hf he]]. destruct f as [| xs | xl xr].
  - discriminate he.
  - exists (flen xs), (b_engine_c1 xs), (b_engine_m xs), xs.
    repeat split; [exact hf | intros req' hr; exists xs; split; [exact (le_n _) | exact hr] | exact he].
  - exists (flen xr), (b_engine_c1 xr), (b_engine_m xr), xr.
    repeat split; [exact hf | intros req' hr; exists xr; split; [exact (le_n _) | exact hr] | exact he].
Qed.

Definition Cont (N : nat) (rho : list Tree) (t k : Tree) : Prop :=
  exists rho' env' v' n, Ext rho rho' /\ Den rho' v' t /\ n < N /\ EnvSat rho' n env' /\
    OkAt n (RRet env' (lenT rho') v' k).

Definition RunS (N : nat) : Prop :=
  forall rho env depth nx mach k M, nx = lenT rho ->
    OkAt N (RRun env depth nx mach k) -> EnvSat rho N env -> Sim rho mach M ->
    exists t, Reaches M t /\ Cont N rho t k.

Definition ChkS (N : nat) : Prop :=
  forall rho env depth nx tv v k T t, nx = lenT rho ->
    OkAt N (RChk env depth nx tv v k) -> EnvSat rho N env -> Den rho tv T -> Den rho v t ->
    BLo (S N) T t /\ Cont N rho t k.

Definition InvS (N : nat) : Prop :=
  forall rho env depth nx mach k, nx = lenT rho ->
    OkAt N (RInv env depth nx mach k) -> EnvSat rho N env -> InvSim rho mach ->
    Cont N rho TLeaf k.

Definition Below (N : nat) : Prop := forall n, n < N -> RunS n /\ ChkS n /\ InvS n.

Lemma below_le {N M : nat} (h : Below N) (hle : M <= N) : Below M.
Proof. intros n hn. exact (h n (nat_le_trans _ _ _ hn hle)). Qed.

Lemma cont_le {N M : nat} {rho : list Tree} {t k : Tree} (hle : M <= N)
  (h : Cont M rho t k) : Cont N rho t k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  exists rho', env', v', n. repeat split; try assumption. exact (nat_le_trans _ _ _ hlt hle).
Qed.

Lemma cont_ext {N : nat} {rho rho0 : list Tree} {t k : Tree} (hx0 : Ext rho0 rho)
  (h : Cont N rho t k) : Cont N rho0 t k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  exists rho', env', v', n. repeat split; try assumption. exact (ext_trans hx0 hx).
Qed.

Lemma le_lt_trans_n : forall m n N, m < n -> n < N -> m < N.
Proof. intros m n N h1 h2. exact (nat_le_trans _ _ _ (le_S _ _ h1) h2). Qed.

Lemma le_of_lt_n : forall m n, m < n -> m <= n.
Proof. intros m n h. exact (nat_le_trans _ _ _ (le_S _ _ (le_n m)) h). Qed.

(* ================================================================ *)
(* Continuation frame lemmas (tags 0..7)                            *)
(* ================================================================ *)

Lemma ret_inv {n : nat} {env nx v fr k : Tree}
  (h : OkAt n (RRet env nx v (TFork fr k))) :
  exists m go goM, m < n /\ StepOk m goM /\
    ret_frame_m go goM env nx v (pair_fst_m fr) (pair_snd_m fr) k = TLeaf.
Proof.
  destruct (okAt_inv h) as [m [go [goM [fl [hlt [hgo hs]]]]]].
  exists m, go, goM. repeat split; assumption.
Qed.

Lemma cont_KRet {N : nat} {rho : list Tree} {t k w tw : Tree}
  (h : Cont N rho t (TFork (TFork TLeaf w) k)) (hw : Den rho w tw) : Cont N rho tw k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (h1 : goM (RRet env' (lenT rho') w k) = TLeaf) by exact hs.
  exists rho', env', w, m. repeat split;
    [exact hx | exact (den_ext hx hw) | exact (le_lt_trans_n m n N hlt1 hlt)
    | exact (envSat_le (le_of_lt_n _ _ hlt1) hE) | exact (hgo _ h1)].
Qed.

Lemma cont_KRun {N : nat} {rho : list Tree} {t k depth mach : Tree} {M : Machine}
  (IH : Below N)
  (h : Cont N rho t (TFork (TFork N1 (TFork depth mach)) k))
  (hm : Sim rho mach M) : exists t', Reaches M t' /\ Cont N rho t' k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (h1 : goM (RRun env' depth (lenT rho') mach k) = TLeaf) by exact hs.
  assert (hm_lt : m < N) by exact (le_lt_trans_n m n N hlt1 hlt).
  destruct (proj1 (IH m hm_lt) rho' env' depth (lenT rho') mach k M eq_refl
    (hgo _ h1) (envSat_le (le_of_lt_n _ _ hlt1) hE) (sim_ext hx hm)) as [t' [hr hc]].
  exists t'. split; [exact hr | exact (cont_ext hx (cont_le (le_of_lt_n _ _ hm_lt) hc))].
Qed.

Lemma cont_KChk {N : nat} {rho : list Tree} {T k depth w tw : Tree}
  (IH : Below N)
  (h : Cont N rho T (TFork (TFork N2 (TFork depth w)) k))
  (hw : Den rho w tw) : BLo N T tw /\ Cont N rho tw k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (h1 : goM (RChk env' depth (lenT rho') v' w k) = TLeaf) by exact hs.
  assert (hm_lt : m < N) by exact (le_lt_trans_n m n N hlt1 hlt).
  destruct (proj1 (proj2 (IH m hm_lt)) rho' env' depth (lenT rho') v' w k T tw eq_refl
    (hgo _ h1) (envSat_le (le_of_lt_n _ _ hlt1) hE) hd (den_ext hx hw)) as [hlo hc].
  split; [exact (BLo_le (S m) N hm_lt _ _ hlo) | exact (cont_ext hx (cont_le (le_of_lt_n _ _ hm_lt) hc))].
Qed.

Lemma cont_KPi {N : nat} {rho : list Tree} {y k depth fam x TF a : Tree}
  (IH : Below N)
  (h : Cont N rho y (TFork (TFork N3 (TFork depth (TFork fam x))) k))
  (hf : Den rho fam TF) (hxa : Den rho x a) :
  exists B, EvalsTo TF a B /\ BLo N B y /\ Cont N rho y k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (h1 : goM (RRun env' depth (lenT rho')
      (TFork N1 (TFork fam (TFork x TLeaf)))
      (TFork (TFork N2 (TFork depth v')) k)) = TLeaf) by exact hs.
  assert (hm_lt : m < N) by exact (le_lt_trans_n m n N hlt1 hlt).
  destruct (proj1 (IH m hm_lt) rho' env' depth (lenT rho') _ _ (MRun TF a nil) eq_refl
    (hgo _ h1) (envSat_le (le_of_lt_n _ _ hlt1) hE)
    (sim_den (DMRun _ (den_ext hx hf) (den_ext hx hxa) (DSNil _)))) as [B [hB hc]].
  destruct (cont_KChk (below_le IH (le_of_lt_n _ _ hm_lt)) hc hd) as [hlo hc2].
  exists B. repeat split;
    [exact hB | exact (BLo_le m N (le_of_lt_n _ _ hm_lt) _ _ hlo) |
     exact (cont_ext hx (cont_le (le_of_lt_n _ _ hm_lt) hc2))].
Qed.

Lemma cont_KRes {N : nat} {rho : list Tree} {B k depth f x st tf tx y : Tree} {fs : list Frame}
  (IH : Below N)
  (h : Cont N rho B (TFork (TFork N4 (TFork depth (TFork (TFork f x) st))) k))
  (hf : Den rho f tf) (hx0 : Den rho x tx) (hst : DenStack rho st fs)
  (hev : EvalsTo tf tx y) (hy : BUp N B y) :
  exists t, Reaches (mDeliver y fs) t /\ Cont N rho t k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (h1 : goM (RRun
      (TFork (TFork N9 (TFork (TFork f x) (lenT rho'))) (b_assume_m env' v' (lenT rho')))
      depth (TFork TLeaf (lenT rho'))
      (v_deliver_m st (TFork N2 (lenT rho'))) k) = TLeaf) by exact hs.
  assert (hm_lt : m < N) by exact (le_lt_trans_n m n N hlt1 hlt).
  assert (hx' : Ext rho' (rho' ++ y :: nil)) by exact (ext_app _ _).
  assert (hsy : symAt (rho' ++ y :: nil) (lenT rho') = Some y) by exact (symAt_len rho' y nil).
  assert (hxAll : Ext rho (rho' ++ y :: nil)) by exact (ext_trans hx hx').
  assert (hE0 : EnvSat (rho' ++ y :: nil) m (b_assume_m env' v' (lenT rho')))
    by exact (assume_sound (envSat_ext hx' (envSat_le (le_of_lt_n _ _ hlt1) hE)) hsy (den_ext hx' hd)
      (BUp_le (S m) N hm_lt _ _ hy)).
  assert (hE' : EnvSat (rho' ++ y :: nil) m
      (TFork (TFork N9 (TFork (TFork f x) (lenT rho'))) (b_assume_m env' v' (lenT rho'))))
    by exact (ESCons _ _ (LSMemo _ _ (den_ext hxAll hf) (den_ext hxAll hx0) hsy hev) hE0).
  destruct (proj1 (IH m hm_lt) (rho' ++ y :: nil) _ depth _ _ k (mDeliver y fs)
    (eq_sym (lenT_snoc rho' y)) (hgo _ h1) hE'
    (sim_deliver (denStack_ext hxAll hst) (DSym _ hsy))) as [t [hr hc]].
  exists t. split; [exact hr | exact (cont_ext hxAll (cont_le (le_of_lt_n _ _ hm_lt) hc))].
Qed.

Lemma cont_KSplit {N : nat} {rho : list Tree} {B k u u1 u2 out a1 a2 to : Tree}
  (h : Cont N rho B
    (TFork (TFork N5 (TFork u (TFork u1 (TFork u2 out)))) k))
  (hu : symAt rho u = Some (TFork a1 a2)) (h1 : symAt rho u1 = Some a1)
  (h2 : symAt rho u2 = Some a2) (hB : BUp N B a2) (ho : Den rho out to) :
  Cont N rho to k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (hg : goM (RRet
      (TFork (TFork N1 (TFork u (v_fork_m (TFork N2 u1) (TFork N2 u2))))
        (b_assume_m env' v' u2)) (lenT rho') out k) = TLeaf) by exact hs.
  assert (hm_lt : m < N) by exact (le_lt_trans_n m n N hlt1 hlt).
  pose proof (assume_sound (envSat_le (le_of_lt_n _ _ hlt1) hE) (symAt_ext hx h2) hd
    (BUp_le (S m) N hm_lt _ _ hB)) as hE'.
  exists rho', (TFork (TFork N1 (TFork u (v_fork_m (TFork N2 u1) (TFork N2 u2)))) (b_assume_m env' v' u2)), out, m. repeat split;
    [exact hx | exact (den_ext hx ho) | exact hm_lt |
     exact (ESCons _ _ (LSSubst _ _ (symAt_ext hx hu)
       (den_v_fork (DSym _ (symAt_ext hx h1)) (DSym _ (symAt_ext hx h2)))) hE') |
     exact (hgo _ hg)].
Qed.

Lemma cont_KTrue {N : nat} {rho : list Tree} {r k w tw : Tree}
  (h : Cont N rho r (TFork (TFork N6 w) k)) (hw : Den rho w tw) :
  r = TLeaf /\ Cont N rho tw k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (h1 : selT (v_is_leaf_m (resolve_head_m (natToTree 16) env' v'))
      (goM (RRet env' (lenT rho') w k)) (TStem TLeaf) = TLeaf) by exact hs.
  destruct (and_inv h1) as [hlf hret].
  split; [exact (v_is_leaf_sound hlf (resolve_sound hE _ hd)) |].
  exists rho', env', w, m. repeat split;
    [exact hx | exact (den_ext hx hw) | exact (le_lt_trans_n m n N hlt1 hlt)
    | exact (envSat_le (le_of_lt_n _ _ hlt1) hE) | exact (hgo _ hret)].
Qed.

Lemma cont_KChkTy {N : nat} {rho : list Tree} {t k depth tv T : Tree}
  (IH : Below N)
  (h : Cont N rho t (TFork (TFork N7 (TFork depth tv)) k))
  (hT : Den rho tv T) : exists m, m < N /\ BLo (S m) T t /\ Cont N rho t k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (h1 : goM (RChk env' depth (lenT rho') tv v' k) = TLeaf) by exact hs.
  assert (hm_lt : m < N) by exact (le_lt_trans_n m n N hlt1 hlt).
  destruct (proj1 (proj2 (IH m hm_lt)) rho' env' depth (lenT rho') tv v' k T t eq_refl
    (hgo _ h1) (envSat_le (le_of_lt_n _ _ hlt1) hE) (den_ext hx hT) hd) as [hlo hc].
  exists m. repeat split; [exact hm_lt | exact hlo | exact (cont_ext hx (cont_le (le_of_lt_n _ _ hm_lt) hc))].
Qed.

(* ================================================================ *)
(* Sub-request helpers                                              *)
(* ================================================================ *)

Lemma go_ret {N0 : nat} {goM : Tree -> Tree} {rho : list Tree} {env nx v k t : Tree}
  (hgo : StepOk N0 goM) (hn : nx = lenT rho)
  (h : goM (RRet env nx v k) = TLeaf) (hE : EnvSat rho N0 env) (hv : Den rho v t) :
  Cont (S N0) rho t k.
Proof.
  subst nx. exists rho, env, v, N0. repeat split;
    [exact (ext_refl rho) | exact hv | exact (le_n (S N0)) | exact hE | exact (hgo _ h)].
Qed.

Lemma go_chk {N0 : nat} {goM : Tree -> Tree} {rho : list Tree} {env depth nx tv v k T t : Tree}
  (IH : Below (S N0)) (hgo : StepOk N0 goM) (hn : nx = lenT rho)
  (h : goM (RChk env depth nx tv v k) = TLeaf) (hE : EnvSat rho N0 env)
  (hT : Den rho tv T) (hv : Den rho v t) : BLo (S N0) T t /\ Cont N0 rho t k.
Proof. exact (proj1 (proj2 (IH N0 (le_n (S N0)))) rho env depth nx tv v k T t hn (hgo _ h) hE hT hv). Qed.

Lemma go_run {N0 : nat} {goM : Tree -> Tree} {rho : list Tree} {env depth nx mach k : Tree}
  {M : Machine}
  (IH : Below (S N0)) (hgo : StepOk N0 goM) (hn : nx = lenT rho)
  (h : goM (RRun env depth nx mach k) = TLeaf) (hE : EnvSat rho N0 env)
  (hm : Sim rho mach M) : exists t, Reaches M t /\ Cont N0 rho t k.
Proof. exact (proj1 (IH N0 (le_n (S N0))) rho env depth nx mach k M hn (hgo _ h) hE hm). Qed.

Lemma go_inv {N0 : nat} {goM : Tree -> Tree} {rho : list Tree} {env depth nx mach k : Tree}
  (IH : Below (S N0)) (hgo : StepOk N0 goM) (hn : nx = lenT rho)
  (h : goM (RInv env depth nx mach k) = TLeaf) (hE : EnvSat rho N0 env)
  (hm : InvSim rho mach) : Cont N0 rho TLeaf k.
Proof. exact (proj2 (proj2 (IH N0 (le_n (S N0)))) rho env depth nx mach k hn (hgo _ h) hE hm). Qed.

Lemma run_via {N0 : nat} {goM : Tree -> Tree} {rho rho' : list Tree} {env depth nx mach k : Tree}
  {M M' : Machine}
  (IH : Below (S N0)) (hgo : StepOk N0 goM) (hx : Ext rho rho') (hn : nx = lenT rho')
  (h : goM (RRun env depth nx mach k) = TLeaf) (hE : EnvSat rho' N0 env)
  (hm : Sim rho' mach M') (hred : forall r, Reaches M' r -> Reaches M r) :
  exists t, Reaches M t /\ Cont (S N0) rho t k.
Proof.
  destruct (go_run IH hgo hn h hE hm) as [t [hr hc]].
  exists t. split; [exact (hred t hr) | exact (cont_ext hx (cont_le (le_S _ _ (le_n N0)) hc))].
Qed.

Lemma inv_via {N0 : nat} {goM : Tree -> Tree} {rho rho' : list Tree} {env depth nx mach k : Tree}
  (IH : Below (S N0)) (hgo : StepOk N0 goM) (hx : Ext rho rho') (hn : nx = lenT rho')
  (h : goM (RInv env depth nx mach k) = TLeaf) (hE : EnvSat rho' N0 env)
  (hm : InvSim rho' mach) : Cont (S N0) rho TLeaf k.
Proof. exact (cont_ext hx (cont_le (le_S _ _ (le_n N0)) (go_inv IH hgo hn h hE hm))). Qed.

Lemma split_core {N0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth u out k tx to : Tree}
  (IH : Below (S N0)) (hgo : StepOk N0 goM)
  (hE : EnvSat rho (S N0) env) (hu : symAt rho u = Some tx) (ho : Den rho out to)
  (h : split_sigma_m go goM env depth (lenT rho) u (env_lookup_tagged_m env N4 u) out k = TLeaf) :
  exists v1 v2, tx = TFork v1 v2 /\ Cont N0 (rho ++ v1 :: v2 :: nil) to k.
Proof.
  unfold split_sigma_m in h. destruct (and_inv h) as [hs hrun].
  destruct (is_stem_inv hs) as [p hp]. rewrite hp in hrun.
  destruct (lookup_tagged_sat hE hp) as [l [hl [e1 [e2 e3]]]].
  destruct (layer_inv4 hl e1) as [u0 [A [F [t0 [TA [TF [-> [hu0 [hA [hF [v1 [v2 [-> [hv1 hv2]]]]]]]]]]]]]].
  simpl in e2, e3. subst u0 p.
  rewrite hu0 in hu. injection hu as <-.
  assert (hx' : Ext rho (rho ++ v1 :: v2 :: nil)) by exact (ext_app _ _).
  assert (hs1 : symAt (rho ++ v1 :: v2 :: nil) (lenT rho) = Some v1) by exact (symAt_len rho v1 (v2 :: nil)).
  assert (hs2 : symAt (rho ++ v1 :: v2 :: nil) (TFork TLeaf (lenT rho)) = Some v2) by exact (symAt_len1 rho v1 v2 nil).
  pose proof (assume_sound (envSat_ext hx' (envSat_le (le_S _ _ (le_n N0)) hE)) hs1 (den_ext hx' hA) hv1) as hE'.
  destruct (go_run IH hgo (eq_sym (lenT_snoc2 rho v1 v2)) hrun hE'
    (sim_den (DMRun _ (den_ext hx' hF) (DSym _ hs1) (DSNil _)))) as [B [hB hc]].
  exists v1, v2. split; [reflexivity |].
  exact (cont_KSplit hc (symAt_ext hx' hu0) hs1 hs2 (BUp_le N0 (S N0) (le_S _ _ (le_n N0)) _ _ (hv2 B hB)) (den_ext hx' ho)).
Qed.

(* ================================================================ *)
(* Check steps (`chk_step`)                                         *)
(* ================================================================ *)

Lemma chk_sigma_core {N0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth tv A F v k T TA TF t : Tree}
  (IH : Below (S N0)) (hgo : StepOk N0 goM)
  (hE : EnvSat rho (S N0) env) (hT : Den rho tv T) (hk : tyKind T = KSigma TA TF)
  (hA : Den rho A TA) (hF : Den rho F TF) (hv : Den rho v t)
  (h : chk_sigma_m go goM env depth (lenT rho) tv A F v k = TLeaf) :
  BLo (S (S N0)) T t /\ Cont (S N0) rho t k.
Proof.
  pose proof (envSat_le (le_S _ _ (le_n N0)) hE) as hE0.
  pose proof (below_le IH (le_S _ _ (le_n N0))) as IH0.
  unfold chk_sigma_m in h. sel_hyp h c hr.
  - destruct (v_is_fork_sound c hv) as [t1 [t2 [-> [hl hvr]]]].
    destruct (go_chk IH hgo eq_refl hr hE0 hA hl) as [hlo1 hc].
    destruct (cont_KRun IH0 hc (sim_den (DMRun _ hF hl (DSNil _)))) as [B [hB hc2]].
    destruct (cont_KChk IH0 hc2 hvr) as [hlo2 hc3].
    split; [apply BLo_of_LoK; rewrite hk; exists t1, t2; repeat split; [exact hlo1 | exists B; split; [exact hB | exact (BLo_le N0 (S N0) (le_S _ _ (le_n N0)) _ _ hlo2)]] |
      exact (cont_le (le_S _ _ (le_n N0)) (cont_KRet hc3 hv))].
  - destruct (and_inv hr) as [c1 hs]. destruct (and_inv c1) as [csym _].
    destruct (v_is_sym_inv csym) as [u ->].
    pose proof (den_sym_inv hv) as hu.
    destruct (split_core IH hgo hE hu hT hs) as [v1 [v2 [-> hc]]].
    assert (hx' : Ext rho (rho ++ v1 :: v2 :: nil)) by exact (ext_app _ _).
    assert (hs1 : symAt (rho ++ v1 :: v2 :: nil) (lenT rho) = Some v1) by exact (symAt_len rho v1 (v2 :: nil)).
    assert (hs2 : symAt (rho ++ v1 :: v2 :: nil) (TFork TLeaf (lenT rho)) = Some v2) by exact (symAt_len1 rho v1 v2 nil).
    destruct (cont_KChk IH0 hc (den_v_fork (DSym _ hs1) (DSym _ hs2))) as [hlo hc2].
    split; [exact (BLo_le N0 (S (S N0)) (le_S _ _ (le_S _ _ (le_n N0))) _ _ hlo) |
      exact (cont_ext hx' (cont_le (le_S _ _ (le_n N0)) hc2))].
Qed.

Lemma pi_mach_sim {rho : list Tree} {v x t a : Tree} (hv : Den rho v t) (hx : Den rho x a) :
  Sim rho (pi_mach_m v x) (MRun t a nil).
Proof.
  unfold pi_mach_m. sel_goal hfix; [| exact (sim_den (DMRun _ hv hx (DSNil _)))].
  unfold is_fix_val_m in hfix. destruct (and_inv hfix) as [c1 h2]. destruct (and_inv h2) as [c2 _].
  destruct (v_is_fork_sound c1 hv) as [tl [tr [-> [hl hr]]]].
  apply tree_eq_inv in c2. rewrite c2 in hl |- *. pose proof (den_conc_inv hl) as ->.
  destruct fix_sig_stem as [c0 e0]. rewrite e0.
  exact (sim_s_mach (DConc rho c0) hr hx (DSNil _)).
Qed.

Lemma chk_pi_core {N0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth A F v k TA TF t : Tree}
  (IH : Below (S N0)) (hgo : StepOk N0 goM)
  (hE : EnvSat rho (S N0) env) (hA : Den rho A TA) (hF : Den rho F TF) (hv : Den rho v t)
  (h : chk_pi_m go goM env depth (lenT rho) A F v k = TLeaf) :
  (forall a, BUp (S N0) TA a -> exists B y, EvalsTo TF a B /\ EvalsTo t a y /\ BLo (S N0) B y) /\
    Cont (S N0) rho t k.
Proof.
  pose proof (envSat_le (le_S _ _ (le_n N0)) hE) as hE0.
  pose proof (below_le IH (le_S _ _ (le_n N0))) as IH0.
  unfold chk_pi_m in h. destruct (and_inv h) as [hbody hret].
  split; [| exact (go_ret hgo eq_refl hret hE0 hv)].
  refine (strictSub_ind (P := fun a => BUp (S N0) TA a ->
    exists B y, EvalsTo TF a B /\ EvalsTo t a y /\ BLo (S N0) B y) _).
  intros a iha hup.
  assert (hx' : Ext rho (rho ++ a :: nil)) by exact (ext_app _ _).
  assert (hs : symAt (rho ++ a :: nil) (lenT rho) = Some a) by exact (symAt_len rho a nil).
  pose proof (assume_sound (envSat_ext hx' hE0) hs (den_ext hx' hA) hup) as hassume.
  assert (hE' : EnvSat (rho ++ a :: nil) N0 (pi_env_m env A F v (lenT rho))).
  { unfold pi_env_m. sel_goal hfix; [| exact hassume].
    refine (ESCons _ _ (LSRec _ _ (den_ext hx' hv) (den_ext hx' hA) (den_ext hx' hF) (DSym _ hs) _) hassume).
    intros a' hsub hlo B hB.
    destruct (iha a' hsub (BLo_BUp _ _ _ (BLo_le N0 (S N0) (le_S _ _ (le_n N0)) _ _ hlo))) as [B' [y [hB' [hy hlo']]]].
    rewrite <- (evalsTo_det _ _ _ _ hB' hB).
    exists y. split; [exact hy | exact (BUp_le N0 (S N0) (le_S _ _ (le_n N0)) _ _ (BLo_BUp _ _ _ hlo'))]. }
  destruct (go_run IH hgo (eq_sym (lenT_snoc rho a)) hbody hE' (pi_mach_sim (den_ext hx' hv) (DSym _ hs))) as [y [hy hc]].
  destruct (cont_KPi IH0 hc (den_ext hx' hF) (DSym _ hs)) as [B [hB [hlo _]]].
  exists B, y. repeat split; [exact hB | exact hy | exact (BLo_le N0 (S N0) (le_S _ _ (le_n N0)) _ _ hlo)].
Qed.

Lemma chk_univ_fam_core {N0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth A F v k TA TF t : Tree} {lvl : nat}
  (IH : Below (S N0)) (hgo : StepOk N0 goM)
  (hE : EnvSat rho (S N0) env) (hA : Den rho A TA) (hF : Den rho F TF) (hv : Den rho v t)
  (h : chk_univ_fam_m go goM env depth (lenT rho) (natToTree lvl) A F v k = TLeaf) :
  (exists PA, TySem lvl TA PA /\
    (forall a, PA a -> exists B, EvalsTo TF a B) /\
    (forall a B, PA a -> EvalsTo TF a B -> exists Q, TySem lvl B Q)) /\
    Cont (S N0) rho t k.
Proof.
  pose proof (envSat_le (le_S _ _ (le_n N0)) hE) as hE0.
  pose proof (below_le IH (le_S _ _ (le_n N0))) as IH0.
  unfold chk_univ_fam_m in h. destruct (and_inv h) as [hchkA hrest].
  destruct (go_chk IH hgo eq_refl hchkA hE0 (DConc rho (tUniv lvl)) hA) as [hloA _].
  destruct (BLo_univ_inv _ _ _ hloA) as [PA hTyA].
  sel_hyp hrest hkf hrest2.
  - destruct (v_k_shaped_sound hkf hF) as [TB [-> hTB]].
    destruct (go_chk IH hgo eq_refl hrest2 hE0 (DConc rho (tUniv lvl)) hTB) as [hloB hcB].
    destruct (BLo_univ_inv _ _ _ hloB) as [PB hTyB].
    split; [| exact (cont_le (le_S _ _ (le_n N0)) (cont_KRet hcB hv))].
    exists PA. repeat split; [exact hTyA | intros a _; exists TB; exact (evals_K TB a) |].
    intros a B _ he. rewrite (evalsTo_det _ _ _ _ he (evals_K TB a)). exists PB. exact hTyB.
  - destruct (and_inv hrest2) as [hrunF hret].
    split; [| exact (go_ret hgo eq_refl hret hE0 hv)].
    exists PA. repeat split; [exact hTyA | |].
    + intros a ha.
      pose proof (proj2 (bridge (S N0) lvl TA PA hTyA a) ha) as hup.
      assert (hx' : Ext rho (rho ++ a :: nil)) by exact (ext_app _ _).
      assert (hs : symAt (rho ++ a :: nil) (lenT rho) = Some a) by exact (symAt_len rho a nil).
      pose proof (assume_sound (envSat_ext hx' hE0) hs (den_ext hx' hA) hup) as hE'.
      destruct (go_run IH hgo (eq_sym (lenT_snoc rho a)) hrunF hE'
        (sim_den (DMRun _ (den_ext hx' hF) (DSym _ hs) (DSNil _)))) as [B [hB _]].
      exists B. exact hB.
    + intros a B ha hfam.
      pose proof (proj2 (bridge (S N0) lvl TA PA hTyA a) ha) as hup.
      assert (hx' : Ext rho (rho ++ a :: nil)) by exact (ext_app _ _).
      assert (hs : symAt (rho ++ a :: nil) (lenT rho) = Some a) by exact (symAt_len rho a nil).
      pose proof (assume_sound (envSat_ext hx' hE0) hs (den_ext hx' hA) hup) as hE'.
      destruct (go_run IH hgo (eq_sym (lenT_snoc rho a)) hrunF hE'
        (sim_den (DMRun _ (den_ext hx' hF) (DSym _ hs) (DSNil _)))) as [B' [hB' hc]].
      rewrite <- (evalsTo_det _ _ _ _ hB' hfam).
      destruct (cont_KChkTy IH0 hc (DConc _ (tUniv lvl))) as [m [_ [hloB _]]].
      exact (BLo_univ_inv _ _ _ hloB).
Qed.

Lemma chk_univ_core {N0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth v k t : Tree} {lvl : nat}
  (IH : Below (S N0)) (hgo : StepOk N0 goM)
  (hE : EnvSat rho (S N0) env) (hv : Den rho v t)
  (h : chk_univ_m go goM env depth (lenT rho) (natToTree lvl) v k = TLeaf) :
  (exists P, TySem lvl t P) /\ Cont (S N0) rho t k.
Proof.
  pose proof (envSat_le (le_S _ _ (le_n N0)) hE) as hE0.
  unfold chk_univ_m in h. sel_hyp h hsym h1.
  - destruct (v_is_sym_inv hsym) as [u ->].
    destruct (and_inv h1) as [hc hret]. destruct (and_inv hc) as [hst hnlt].
    destruct (is_stem_inv hst) as [kj hkj].
    destruct (lookup_tagged_sat hE hkj) as [l [hl [e1 [e2 e3]]]].
    destruct (layer_inv7 hl e1) as [u0 [T0 [j [-> [hu0 [P hTy]]]]]].
    simpl in e2, e3. subst u0 kj.
    pose proof (den_sym_inv hv) as hu'. rewrite hu0 in hu'. injection hu' as <-.
    rewrite hkj in hnlt. simpl in hnlt.
    pose proof (nat_not_lt_le _ _ (not_inv hnlt)) as hle.
    split; [exists P; exact (tySem_cumul _ _ hle _ _ hTy) | exact (go_ret hgo eq_refl hret hE0 hv)].
  - sel_hyp h1 hwe h2.
    + destruct (is_wait_of_sound hwe hv) as [p [-> hp]].
      pose proof (resolve_sound hE (natToTree 16) hp) as hd'.
      generalize dependent (resolve_head_m (natToTree 16) env (v_right_m (v_right_m v))). intros dat h2 hd'.
      destruct (and_inv h2) as [hfk hret].
      destruct (v_is_fork_sound hfk hd') as [ta [tb [-> _]]].
      split; [eexists; exact (TyEq _ _ ta tb) | exact (go_ret hgo eq_refl hret hE0 hv)].
    + sel_hyp h2 hws h3.
      * destruct (is_wait_of_sound hws hv) as [p [-> hp]].
        pose proof (resolve_sound hE (natToTree 16) hp) as hd'.
        generalize dependent (resolve_head_m (natToTree 16) env (v_right_m (v_right_m v))). intros dat h3 hd'.
        destruct (and_inv h3) as [hfk hfam].
        destruct (v_is_fork_sound hfk hd') as [ta [tb [-> [hda hdb]]]].
        destruct (chk_univ_fam_core IH hgo hE hda hdb hv hfam) as [[PA [hTyA [htot hB]]] hc].
        split; [exact (tySem_sigma_of_pointwise lvl ta tb PA hTyA htot hB) | exact hc].
      * sel_hyp h3 hst h4.
        -- destruct (v_is_stem_sound hst hv) as [inner [-> hinner]].
           pose proof (resolve_sound hE (natToTree 16) hinner) as hi'.
           generalize dependent (resolve_head_m (natToTree 16) env (v_child_m v)). intros iv h4 hi'.
           destruct (and_inv h4) as [hfk h5]. clear h4.
           destruct (v_is_fork_sound hfk hi') as [tg [td [-> [htg htd]]]]. clear hfk.
           pose proof (resolve_sound hE (natToTree 16) htd) as hd'.
           generalize dependent (resolve_head_m (natToTree 16) env (v_right_m iv)). intros dat h5 hd'.
           generalize dependent (v_left_m iv). intros tag htg h5.
           unfold chk_univ_stem_m in h5. sel_hyp h5 ht3 h6.
           ++ apply tree_eq_inv in ht3. subst tag. pose proof (den_conc_inv htg) as ->.
              destruct (and_inv h6) as [hc hret]. destruct (and_inv hc) as [hds hc2].
              destruct (and_inv hc2) as [hnat hlt]. destruct (is_stem_inv hds) as [dj ->].
              pose proof (den_conc_inv hd') as ->. destruct (TNat_inv dj hnat) as [j ->].
              split; [exists (IsTyUpto lvl j); exact (TyUniv _ _ j (nat_lt_sound _ _ hlt)) | exact (go_ret hgo eq_refl hret hE0 hv)].
           ++ sel_hyp h6 hnotf h7; [discriminate h7 |].
              destruct (v_is_fork_sound (not_false_inv hnotf) hd') as [ta [tb [-> [hda hdb]]]].
              destruct (and_inv h7) as [ht2 hfam].
              apply tree_eq_inv in ht2. subst tag. pose proof (den_conc_inv htg) as ->.
              destruct (chk_univ_fam_core IH hgo hE hda hdb hv hfam) as [[PA [hTyA [htot hB]]] hc].
              split; [exact (tySem_pi_of_pointwise lvl ta tb PA hTyA htot hB) | exact hc].
        -- destruct (and_inv h4) as [hps hret].
           destruct (v_is_pred_shape_sound hps hv) as [hns [hne hnsig]].
           split; [eexists; exact (TyPred _ _ t hns hne hnsig) | exact (go_ret hgo eq_refl hret hE0 hv)].
Qed.

Lemma chk_pred_core {N0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth P v k TP t : Tree}
  (IH : Below (S N0)) (hgo : StepOk N0 goM)
  (hE : EnvSat rho (S N0) env) (hP : Den rho P TP) (hv : Den rho v t)
  (hpred : IsPredShape TP)
  (h : chk_pred_m go goM env depth (lenT rho) P v k = TLeaf) :
  BLo (S (S N0)) TP t /\ Cont (S N0) rho t k.
Proof.
  pose proof (envSat_le (le_S _ _ (le_n N0)) hE) as hE0.
  unfold chk_pred_m in h. sel_hyp h c1 h1.
  - destruct (and_inv c1) as [hk hr]. destruct (v_k_shaped_sound hk hP) as [w [-> hw]].
    apply tree_eq_inv in hr. rewrite hr in hw. pose proof (den_conc_inv hw) as ->.
    pose proof (K_eval_true t) as hev.
    split; [apply BLo_of_LoK; rewrite (tyKind_pred _ hpred); exact hev | exact (go_ret hgo eq_refl h1 hE0 hv)].
  - sel_hyp h1 c2 h2; [discriminate h2 |].
    sel_hyp h2 c3 h3.
    + destruct (and_inv c3) as [hsym hpair]. destruct (v_is_sym_inv hsym) as [u ->].
      destruct (has_pair_sat hE hpair) as [l [hl [e1 [e2 e3]]]].
      destruct (layer_inv3 hl e1) as [u0 [P0 [t0 [tP0 [-> [hu0 [hP0 hev]]]]]]].
      simpl in e2, e3. subst u0 P0.
      pose proof (den_sym_inv hv) as hu'. rewrite hu0 in hu'. injection hu' as <-.
      pose proof (den_det hP0 hP) as <-.
      split; [apply BLo_of_LoK; rewrite (tyKind_pred _ hpred); exact hev | exact (go_ret hgo eq_refl h3 hE0 hv)].
    + destruct (go_run IH hgo eq_refl h3 hE0 (sim_den (DMRun _ hP hv (DSNil _)))) as [r [hr hc]].
      destruct (cont_KTrue hc hv) as [-> hc2].
      split; [apply BLo_of_LoK; rewrite (tyKind_pred _ hpred); exact hr | exact (cont_le (le_S _ _ (le_n N0)) hc2)].
Qed.

Lemma chk_step_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree} {fl : Tree}
  {rho : list Tree} {env depth tv v k T t : Tree}
  (IH : Below (S N0)) (hgo : StepOk N0 goM)
  (hE : EnvSat rho (S N0) env) (hT : Den rho tv T) (hv : Den rho v t)
  (h : chk_step_m go goM fl env depth (lenT rho) tv v k = TLeaf) :
  BLo (S (S N0)) T t /\ Cont (S N0) rho t k.
Proof.
  pose proof (envSat_le (le_S _ _ (le_n N0)) hE) as hE0.
  unfold chk_step_m in h. rewrite (selT_neg (env_not_pruned hE)) in h.
  pose proof (resolve_sound hE (natToTree 16) hT) as hT'.
  pose proof (resolve_sound hE (natToTree 16) hv) as hv'.
  generalize dependent (resolve_head_m (natToTree 16) env tv). intros tv1 h hT'.
  generalize dependent (resolve_head_m (natToTree 16) env v). intros v1 hv' h.
  unfold chk_ty_m in h. sel_hyp h c1 h1.
  - destruct (and_inv c1) as [hsym hlu]. destruct (v_is_sym_inv hsym) as [X ->].
    destruct (is_stem_inv hlu) as [kj hkj].
    destruct (lookup_tagged_sat hE hkj) as [l7 [hl7 [e71 [e72 _]]]].
    destruct (layer_inv7 hl7 e71) as [X0 [T0 [lvl [-> [hX0 [P hTy]]]]]].
    simpl in e72. subst X0.
    pose proof (den_sym_inv hT') as hX'. rewrite hX0 in hX'. injection hX' as <-.
    destruct (and_inv h1) as [c2 hret]. destruct (and_inv c2) as [hvsym hpair].
    destruct (v_is_sym_inv hvsym) as [u ->].
    destruct (has_pair_sat hE hpair) as [l8 [hl8 [e81 [e82 e83]]]].
    destruct (layer_inv8 hl8 e81) as [u0 [X1 [a0 [T1 [-> [hu0 [hX1 hup]]]]]]].
    simpl in e82, e83. subst u0 X1.
    pose proof (den_sym_inv hv') as hu'. rewrite hu0 in hu'. injection hu' as <-.
    rewrite hX0 in hX1. injection hX1 as <-.
    split; [exact (exact_transfer lvl (S N0) (S (S N0)) T0 a0 P hTy hup) | exact (go_ret hgo eq_refl hret hE0 hv')].
  - sel_hyp h1 hwe h2.
    + destruct (is_wait_of_sound hwe hT') as [p [-> hp]].
      pose proof (resolve_sound hE (natToTree 16) hp) as hd'.
      generalize dependent (resolve_head_m (natToTree 16) env (v_right_m (v_right_m tv1))). intros dat h2 hd'.
      destruct (and_inv h2) as [hc hret]. destruct (and_inv hc) as [hfk hc1]. destruct (and_inv hc1) as [hlf heq].
      destruct (v_is_fork_sound hfk hd') as [ta [tb [-> [hda hdb]]]].
      split; [apply BLo_of_LoK; change (LoK (BLo (S N0)) (BUp (S N0)) (tyKind (tEq ta tb)) t); rewrite tyKind_eq;
              split; [exact (v_is_leaf_sound hlf hv') | exact (proj1 (check_eq_sound hE _ hda hdb) (tree_eq_inv _ _ heq))] |
              exact (go_ret hgo eq_refl hret hE0 hv')].
    + sel_hyp h2 hws h3.
      * destruct (is_wait_of_sound hws hT') as [p [-> hp]].
        pose proof (resolve_sound hE (natToTree 16) hp) as hd'.
        generalize dependent (resolve_head_m (natToTree 16) env (v_right_m (v_right_m tv1))). intros dat h3 hd'.
        destruct (and_inv h3) as [hfk hsig].
        destruct (v_is_fork_sound hfk hd') as [ta [tb [-> [hda hdb]]]].
        exact (chk_sigma_core IH hgo hE hT' (tyKind_sigma ta tb) hda hdb hv' hsig).
      * sel_hyp h3 hst h4.
        -- destruct (v_is_stem_sound hst hT') as [inner [-> hinner]].
           pose proof (resolve_sound hE (natToTree 16) hinner) as hi'.
           generalize dependent (resolve_head_m (natToTree 16) env (v_child_m tv1)). intros iv h4 hi'.
           destruct (and_inv h4) as [hfk h5]. clear h4.
           destruct (v_is_fork_sound hfk hi') as [tg [td [-> [htg htd]]]]. clear hfk.
           pose proof (resolve_sound hE (natToTree 16) htd) as hd'.
           generalize dependent (resolve_head_m (natToTree 16) env (v_right_m iv)). intros dat h5 hd'.
           generalize dependent (v_left_m iv). intros tag htg h5.
           unfold chk_stem_tag_m in h5. sel_hyp h5 ht3 h6.
           ++ apply tree_eq_inv in ht3. subst tag. pose proof (den_conc_inv htg) as ->.
              destruct (and_inv h6) as [hc hu]. destruct (and_inv hc) as [hds hnat].
              destruct (is_stem_inv hds) as [dk ->]. pose proof (den_conc_inv hd') as ->.
              destruct (TNat_inv dk hnat) as [lvl ->].
              destruct (chk_univ_core IH hgo hE hv' hu) as [hTy hc2].
              split; [apply BLo_of_LoK; change (LoK (BLo (S N0)) (BUp (S N0)) (tyKind (tUniv lvl)) t); rewrite tyKind_univ; exact hTy | exact hc2].
           ++ sel_hyp h6 hnotf h7; [discriminate h7 |].
              destruct (v_is_fork_sound (not_false_inv hnotf) hd') as [ta [tb [-> [hda hdb]]]].
              destruct (and_inv h7) as [ht2 hpi].
              apply tree_eq_inv in ht2. subst tag. pose proof (den_conc_inv htg) as ->.
              destruct (chk_pi_core IH hgo hE hda hdb hv' hpi) as [hf hc].
              split; [apply BLo_of_LoK; exact hf | exact hc].
        -- destruct (and_inv h4) as [hps hpred_chk].
           exact (chk_pred_core IH hgo hE hT' hv' (v_is_pred_shape_sound hps hT') hpred_chk).
Qed.

(* ================================================================ *)
(* Predicate inversion steps (`inv_step`)                           *)
(* ================================================================ *)

Lemma inv_step_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree} {fl : Tree}
  {rho : list Tree} {env depth mach k : Tree}
  (IH : Below (S N0)) (hgo : StepOk N0 goM)
  (hE : EnvSat rho (S N0) env) (hm : InvSim rho mach)
  (h : inv_step_m go goM fl env depth (lenT rho) mach k = TLeaf) :
  Cont (S N0) rho TLeaf k.
Proof.
  pose proof (envSat_le (le_S _ _ (le_n N0)) hE) as hE0.
  unfold inv_step_m in h. rewrite (selT_neg (env_not_pruned hE)) in h.
  destruct hm as [-> | [M' [hdm hreach]]].
  - exact (go_ret hgo eq_refl h hE0 (DConc rho TLeaf)).
  - destruct hdm as [v tv hdv | f0 x0 st tf tx fs hf0 hx0 hst].
    + pose proof (reaches_done_inv hreach) as ->.
      change (selT (tree_eq_m (resolve_head_m (natToTree 16) env v) (TStem (TStem TLeaf)))
        TLeaf (goM (RRet env (lenT rho) (TStem TLeaf) k)) = TLeaf) in h.
      sel_hyp h hf hret; [| exact (go_ret hgo eq_refl hret hE0 (DConc rho TLeaf))].
      pose proof (resolve_sound hE (natToTree 16) hdv) as hrv.
      rewrite (tree_eq_inv _ _ hf) in hrv. pose proof (den_conc_inv hrv) as E. discriminate E.
    + change (inv_app_m go goM fl env depth (lenT rho)
        (resolve_head_m (natToTree 16) env f0) (resolve_head_m (natToTree 16) env x0) st k = TLeaf) in h.
      pose proof (resolve_sound hE (natToTree 16) hf0) as hf.
      pose proof (resolve_sound hE (natToTree 16) hx0) as hx.
      generalize dependent (resolve_head_m (natToTree 16) env f0). intros f h hf.
      generalize dependent (resolve_head_m (natToTree 16) env x0). intros x hx h.
      unfold inv_app_m in h.
      (* 1. tree_eq first arg *)
      sel_hyp h hc1 h1.
      { apply tree_eq_inv in hc1. subst f. pose proof (den_conc_inv hf) as ->.
        destruct (reaches_evals_inv hreach) as [y [hy hd]].
        exact (inv_via IH hgo (ext_refl rho) eq_refl h1 hE0
          (inv_deliver hst (DCall rho (DConc rho t_tree_eq) hx hy) hd)). }
      (* 2. tree_eq second arg *)
      sel_hyp h1 hc2 h2.
      { destruct (and_inv hc2) as [hcall hteq]. destruct (v_is_call_inv hcall) as [p ->].
        destruct (den_call_inv hf) as [f1 [a [tf1 [ta [-> [hf1 [ha hev1]]]]]]].
        simpl in hteq, h2. apply tree_eq_inv in hteq. subst f1. pose proof (den_conc_inv hf1) as ->.
        pose proof (check_eq_sound hE fl ha hx) as hce.
        assert (hev_eq : EvalsTo tf tx (tree_eq_m ta tx)).
        { rewrite (evalsTo_det _ _ _ _ hev1 (tree_eq_l1 ta)). exact (tree_eq_l2 ta tx). }
        destruct (reaches_evals_inv hreach) as [y [hy hd]].
        rewrite (evalsTo_det _ _ _ _ hy hev_eq) in hd.
        unfold inv_teq_m in h2.
        sel_hyp h2 heq0 h3.
        { pose proof (proj1 hce (tree_eq_inv _ _ heq0)) as <-. rewrite tree_eq_refl in hd.
          exact (inv_via IH hgo (ext_refl rho) eq_refl h3 hE0 (inv_deliver hst (DConc rho TLeaf) hd)). }
        sel_hyp h3 heq1 h4.
        { rewrite (tree_eq_ne (proj2 hce (tree_eq_inv _ _ heq1))) in hd.
          exact (inv_via IH hgo (ext_refl rho) eq_refl h4 hE0 (inv_deliver hst (DConc rho (TStem TLeaf)) hd)). }
        sel_hyp h4 hnil h5.
        { apply is_leaf_inv in hnil. subst st. inversion hst; subst.
          pose proof (tree_eq_inv ta tx (reaches_done_inv hd)) as <-.
          exact (go_ret hgo eq_refl h5 (ESCons _ _ (LSEq _ _ ha hx) hE0) (DConc rho TLeaf)). }
        sel_hyp h5 hcond h6.
        { destruct (and_inv hcond) as [htag hfn].
          destruct hst as [| ? ? ? ? ? ? | fn tfn st' fs' hfnD hst' | ? ? ? ? ? ? ? ? ?];
            try (exfalso; pose proof (tree_eq_inv _ _ htag) as E; discriminate E).
          simpl in hfn, h6. apply tree_eq_inv in hfn. subst fn. pose proof (den_conc_inv hfnD) as ->.
          destruct (and_inv h6) as [h_eq h_ne].
          destruct (Tree_eq_dec ta tx) as [-> | hne].
          - rewrite tree_eq_refl in hd. destruct (reaches_evals_inv hd) as [r [hr hd']].
            rewrite (evalsTo_det _ _ _ _ hr cond_eval_true) in hd'.
            assert (hE_eq : EnvSat rho N0 (selT (v_is_sym_m a)
                (TFork (TFork N1 (TFork (pair_snd_m a) x)) env)
                (selT (v_is_sym_m x) (TFork (TFork N1 (TFork (pair_snd_m x) a)) env)
                  (TFork (TFork N2 (TFork a x)) env)))).
            { sel_goal hsa; [destruct (v_is_sym_inv hsa) as [ua ->]; exact (ESCons _ _ (LSSubst _ _ (den_sym_inv ha) hx) hE0) |].
              sel_goal hsx; [destruct (v_is_sym_inv hsx) as [ux ->]; exact (ESCons _ _ (LSSubst _ _ (den_sym_inv hx) ha) hE0) |].
              exact (ESCons _ _ (LSEq _ _ ha hx) hE0). }
            exact (inv_via IH hgo (ext_refl rho) eq_refl h_eq hE_eq (inv_deliver hst' (DConc rho t_cond_t) hd')).
          - rewrite (tree_eq_ne hne) in hd. destruct (reaches_evals_inv hd) as [r [hr hd']].
            rewrite (evalsTo_det _ _ _ _ hr (@cond_eval_false (TStem TLeaf) (fun e => ltac:(discriminate e)))) in hd'.
            exact (inv_via IH hgo (ext_refl rho) eq_refl h_ne hE0 (inv_deliver hst' (DConc rho t_cond_f) hd')). }
        sel_hyp h6 hsel h7; [| exact (go_ret hgo eq_refl h7 hE0 (DConc rho TLeaf))].
        destruct (and_inv hsel) as [htag hsf].
        destruct hst as [| ? ? ? ? ? ? | fn tfn st' fs' hfnD hst' | ? ? ? ? ? ? ? ? ? ?];
          try (exfalso; pose proof (tree_eq_inv _ _ htag) as E; discriminate E).
        simpl in hsf, h7.
        destruct (is_sel_fn_sound hsf hfnD) as [tth [tel [hth [hel [hevT hevF]]]]].
        destruct (and_inv h7) as [h_eq h_ne].
        destruct (Tree_eq_dec ta tx) as [-> | hne].
        - rewrite tree_eq_refl in hd. destruct (reaches_evals_inv hd) as [r [hr hd']].
          rewrite (evalsTo_det _ _ _ _ hr hevT) in hd'.
          assert (hE_eq : EnvSat rho N0 (selT (v_is_sym_m a)
              (TFork (TFork N1 (TFork (pair_snd_m a) x)) env)
              (selT (v_is_sym_m x) (TFork (TFork N1 (TFork (pair_snd_m x) a)) env)
                (TFork (TFork N2 (TFork a x)) env)))).
          { sel_goal hsa; [destruct (v_is_sym_inv hsa) as [ua ->]; exact (ESCons _ _ (LSSubst _ _ (den_sym_inv ha) hx) hE0) |].
            sel_goal hsx; [destruct (v_is_sym_inv hsx) as [ux ->]; exact (ESCons _ _ (LSSubst _ _ (den_sym_inv hx) ha) hE0) |].
            exact (ESCons _ _ (LSEq _ _ ha hx) hE0). }
          exact (inv_via IH hgo (ext_refl rho) eq_refl h_eq hE_eq (inv_deliver hst' hth hd')).
        - rewrite (tree_eq_ne hne) in hd. destruct (reaches_evals_inv hd) as [r [hr hd']].
          rewrite (evalsTo_det _ _ _ _ hr (hevF (TStem TLeaf) (fun e => ltac:(discriminate e)))) in hd'.
          exact (inv_via IH hgo (ext_refl rho) eq_refl h_ne hE0 (inv_deliver hst' hel hd')). }
      (* 3. Recursive predicate self-call *)
      sel_hyp h2 hc3 h3.
      { destruct (and_inv hc3) as [hsym _]. destruct (v_is_sym_inv hsym) as [w ->].
        pose proof (den_sym_inv hx) as hw.
        destruct (reaches_evals_inv hreach) as [y [hy hd]].
        unfold inv_rec_pred_m in h3.
        sel_hyp h3 hnil h4.
        { apply is_leaf_inv in hnil. subst st. inversion hst; subst.
          pose proof (reaches_done_inv hd) as ->.
          exact (go_ret hgo eq_refl h4 (ESCons _ _ (LSPred _ _ hw hf hy) hE0) (DConc rho TLeaf)). }
        sel_hyp h4 hcond h5.
        { destruct (and_inv hcond) as [htag hfn].
          destruct hst as [| ? ? ? ? ? ? | fn tfn st' fs' hfnD hst' | ? ? ? ? ? ? ? ? ?];
            try (exfalso; pose proof (tree_eq_inv _ _ htag) as E; discriminate E).
          simpl in hfn, h5. apply tree_eq_inv in hfn. subst fn. pose proof (den_conc_inv hfnD) as ->.
          destruct (and_inv h5) as [h_t h_f].
          destruct (Tree_eq_dec y TLeaf) as [-> | hne].
          - destruct (reaches_evals_inv hd) as [r [hr hd']].
            rewrite (evalsTo_det _ _ _ _ hr cond_eval_true) in hd'.
            exact (inv_via IH hgo (ext_refl rho) eq_refl h_t
              (ESCons _ _ (LSPred _ _ hw hf hy) hE0) (inv_deliver hst' (DConc rho t_cond_t) hd')).
          - destruct (reaches_evals_inv hd) as [r [hr hd']].
            rewrite (evalsTo_det _ _ _ _ hr (cond_eval_false hne)) in hd'.
            exact (inv_via IH hgo (ext_refl rho) eq_refl h_f hE0 (inv_deliver hst' (DConc rho t_cond_f) hd')). }
        sel_hyp h5 hsel h6; [| exact (go_ret hgo eq_refl h6 hE0 (DConc rho TLeaf))].
        destruct (and_inv hsel) as [htag hsf].
        destruct hst as [| ? ? ? ? ? ? | fn tfn st' fs' hfnD hst' | ? ? ? ? ? ? ? ? ? ?];
          try (exfalso; pose proof (tree_eq_inv _ _ htag) as E; discriminate E).
        simpl in hsf, h6.
        destruct (is_sel_fn_sound hsf hfnD) as [tth [tel [hth [hel [hevT hevF]]]]].
        destruct (and_inv h6) as [h_t h_f].
        destruct (Tree_eq_dec y TLeaf) as [-> | hne].
        - destruct (reaches_evals_inv hd) as [r [hr hd']].
          rewrite (evalsTo_det _ _ _ _ hr hevT) in hd'.
          exact (inv_via IH hgo (ext_refl rho) eq_refl h_t
            (ESCons _ _ (LSPred _ _ hw hf hy) hE0) (inv_deliver hst' hth hd')).
        - destruct (reaches_evals_inv hd) as [r [hr hd']].
          rewrite (evalsTo_det _ _ _ _ hr (hevF y hne)) in hd'.
          exact (inv_via IH hgo (ext_refl rho) eq_refl h_f hE0 (inv_deliver hst' hel hd')). }
      (* 4. Leaf / Stem / Fork rules *)
      sel_hyp h3 hlf h4.
      { pose proof (v_is_leaf_sound hlf hf) as ->.
        exact (inv_via IH hgo (ext_refl rho) eq_refl h4 hE0
          (inv_deliver hst (den_v_stem hx) (reaches_run_leaf_inv hreach))). }
      sel_hyp h4 hstf h5.
      { destruct (v_is_stem_sound hstf hf) as [c [-> hc]].
        exact (inv_via IH hgo (ext_refl rho) eq_refl h5 hE0
          (inv_deliver hst (den_v_fork hc hx) (reaches_run_stem_inv hreach))). }
      sel_hyp h5 hfk h6; [| exact (go_ret hgo eq_refl h6 hE0 (DConc rho TLeaf))].
      destruct (v_is_fork_sound hfk hf) as [ta [tb [-> [ha hb]]]].
      unfold inv_fork_m in h6.
      sel_hyp h6 haL h7.
      { pose proof (v_is_leaf_sound haL ha) as ->.
        exact (inv_via IH hgo (ext_refl rho) eq_refl h7 hE0 (inv_deliver hst hb (reaches_run_fork_inv hreach))). }
      sel_hyp h7 haS h8.
      { destruct (v_is_stem_sound haS ha) as [tc [-> hc]].
        exact (inv_via IH hgo (ext_refl rho) eq_refl h8 hE0 (inv_s_mach hc hb hx hst hreach)). }
      sel_hyp h8 haF h9; [| exact (go_ret hgo eq_refl h9 hE0 (DConc rho TLeaf))].
      destruct (v_is_fork_sound haF ha) as [tl [ts [-> [hl hs]]]].
      unfold inv_tri_m in h9.
      sel_hyp h9 hid h10.
      { apply tree_eq_inv in hid. subst f. pose proof (den_conc_inv hf) as e2.
        assert (hri : Reaches (mDeliver tx fs) tTrue).
        { rewrite e2 in hreach. destruct (reaches_evals_inv hreach) as [y [hy hd]].
          rewrite (evalsTo_det _ _ _ _ hy (evals_I tx)) in hd. exact hd. }
        exact (inv_via IH hgo (ext_refl rho) eq_refl h10 hE0 (inv_deliver hst hx hri)). }
      sel_hyp h10 hxL h11.
      { pose proof (v_is_leaf_sound hxL hx) as ->.
        exact (inv_via IH hgo (ext_refl rho) eq_refl h11 hE0 (inv_deliver hst hl (reaches_run_fork_inv hreach))). }
      sel_hyp h11 hxS h12.
      { destruct (v_is_stem_sound hxS hx) as [tc [-> hc]].
        exact (inv_via IH hgo (ext_refl rho) eq_refl h12 hE0
          (or_intror (ex_intro _ _ (conj (DMRun _ hs hc hst) (reaches_run_fork_inv hreach))))). }
      sel_hyp h12 hxF h13.
      { destruct (v_is_fork_sound hxF hx) as [tu [tw [-> [hu hw]]]].
        exact (inv_via IH hgo (ext_refl rho) eq_refl h13 hE0
          (or_intror (ex_intro _ _ (conj (DMRun _ hb hu (DSTo _ hw hst)) (reaches_run_fork_inv hreach))))). }
      sel_hyp h13 hc h14; [| exact (go_ret hgo eq_refl h14 hE0 (DConc rho TLeaf))].
      destruct (and_inv hc) as [hsym _]. destruct (v_is_sym_inv hsym) as [u ->].
      pose proof (den_sym_inv hx) as hu. unfold inv_split_m in h14.
      destruct (and_inv h14) as [h_l h_sf]. destruct (and_inv h_sf) as [h_s h_f].
      destruct tx as [| tx1 | tx1 tx2].
      * exact (inv_via IH hgo (ext_refl rho) eq_refl h_l
          (ESCons _ _ (LSSubst _ _ hu (DConc rho TLeaf)) hE0)
          (inv_deliver hst hl (reaches_run_fork_inv hreach))).
      * assert (hx' : Ext rho (rho ++ tx1 :: nil)) by exact (ext_app _ _).
        assert (hs1 : symAt (rho ++ tx1 :: nil) (lenT rho) = Some tx1) by exact (symAt_len rho tx1 nil).
        exact (inv_via IH hgo hx' (eq_sym (lenT_snoc rho tx1)) h_s
          (ESCons _ _ (LSSubst _ _ (symAt_ext hx' hu) (DStem _ (DSym _ hs1))) (envSat_ext hx' hE0))
          (or_intror (ex_intro _ _ (conj (DMRun _ (den_ext hx' hs) (DSym _ hs1) (denStack_ext hx' hst))
            (reaches_run_fork_inv hreach))))).
      * assert (hx' : Ext rho (rho ++ tx1 :: tx2 :: nil)) by exact (ext_app _ _).
        assert (hs1 : symAt (rho ++ tx1 :: tx2 :: nil) (lenT rho) = Some tx1) by exact (symAt_len rho tx1 (tx2 :: nil)).
        assert (hs2 : symAt (rho ++ tx1 :: tx2 :: nil) (TFork TLeaf (lenT rho)) = Some tx2) by exact (symAt_len1 rho tx1 tx2 nil).
        exact (inv_via IH hgo hx' (eq_sym (lenT_snoc2 rho tx1 tx2)) h_f
          (ESCons _ _ (LSSubst _ _ (symAt_ext hx' hu) (den_v_fork (DSym _ hs1) (DSym _ hs2))) (envSat_ext hx' hE0))
          (or_intror (ex_intro _ _ (conj (DMRun _ (den_ext hx' hb) (DSym _ hs1) (DSTo _ (DSym _ hs2) (denStack_ext hx' hst)))
            (reaches_run_fork_inv hreach))))).
Qed.

(* ================================================================ *)
(* Run steps (`run_step`)                                           *)
(* ================================================================ *)

Lemma run_call_core {N0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth f A F x st k tf TA TF tx : Tree} {fs : list Frame}
  (IH : Below (S N0)) (hgo : StepOk N0 goM) (hE0 : EnvSat rho N0 env)
  (hf : Den rho f tf) (hA : Den rho A TA) (hF : Den rho F TF) (hx : Den rho x tx) (hst : DenStack rho st fs)
  (hcall : BLo (S N0) TA tx -> forall B, EvalsTo TF tx B -> exists y, EvalsTo tf tx y /\ BUp N0 B y)
  (h : run_call_m go goM env depth (lenT rho) f A F x st k = TLeaf) :
  exists t, Reaches (MRun tf tx fs) t /\ Cont (S N0) rho t k.
Proof.
  pose proof (below_le IH (le_S _ _ (le_n N0))) as IH0.
  unfold run_call_m in h. sel_hyp h hmemo hrun.
  - destruct (is_stem_inv hmemo) as [u hu]. rewrite hu in hrun.
    destruct (lookup_tagged_sat hE0 hu) as [l [hl [e1 [e2 e3]]]].
    destruct (layer_inv9 hl e1) as [f0 [x0 [u0 [tf0 [tx0 [tu [-> [hf0 [hx0 [hu0 hev]]]]]]]]]].
    simpl in e2, e3. injection e2 as -> ->. subst u0.
    pose proof (den_det hf0 hf) as <-. pose proof (den_det hx0 hx) as <-.
    exact (run_via IH hgo (ext_refl rho) eq_refl hrun hE0 (sim_deliver hst (DSym _ hu0))
      (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev hr)).
  - destruct (go_chk IH hgo eq_refl hrun hE0 hA hx) as [hlo hc].
    destruct (cont_KRun IH0 hc (sim_den (DMRun _ hF hx (DSNil _)))) as [B [hB hc2]].
    destruct (hcall hlo B hB) as [y [hy hup]].
    destruct (cont_KRes IH0 hc2 hf hx hst hy hup) as [t [hr hc3]].
    exists t. split; [exact (reaches_of_evalsTo _ _ _ _ _ hy hr) | exact (cont_le (le_S _ _ (le_n N0)) hc3)].
Qed.

Lemma run_split_pred_core {N0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth P l s b u st k tP tl ts tb tx : Tree} {fs : list Frame}
  (IH : Below (S N0)) (hgo : StepOk N0 goM)
  (hE : EnvSat rho (S N0) env) (hP : Den rho P tP) (hu : symAt rho u = Some tx)
  (hev : EvalsTo tP tx tTrue)
  (hl : Den rho l tl) (hs : Den rho s ts) (hb : Den rho b tb) (hst : DenStack rho st fs)
  (h : run_split_pred_m go goM env depth (lenT rho) P l s b u st k = TLeaf) :
  exists t, Reaches (MRun (TFork (TFork tl ts) tb) tx fs) t /\ Cont (S N0) rho t k.
Proof.
  pose proof (envSat_le (le_S _ _ (le_n N0)) hE) as hE0.
  pose proof (below_le IH (le_S _ _ (le_n N0))) as IH0.
  unfold run_split_pred_m, inv_branch_m in h.
  destruct (and_inv h) as [h_l h_sf]. destruct (and_inv h_sf) as [h_s h_f].
  destruct tx as [| tx1 | tx1 tx2].
  - pose proof (ESCons _ _ (LSSubst _ _ hu (DConc rho TLeaf)) hE0) as hE'.
    pose proof (go_inv IH hgo eq_refl h_l hE'
      (or_intror (ex_intro _ _ (conj (DMRun _ hP (DConc rho TLeaf) (DSNil _)) hev)))) as hc.
    destruct (cont_KRun IH0 hc (sim_deliver hst hl)) as [t [hr hc2]].
    exists t. split; [apply reaches_run_fork; exact hr | exact (cont_le (le_S _ _ (le_n N0)) hc2)].
  - assert (hx' : Ext rho (rho ++ tx1 :: nil)) by exact (ext_app _ _).
    assert (hs1 : symAt (rho ++ tx1 :: nil) (lenT rho) = Some tx1) by exact (symAt_len rho tx1 nil).
    pose proof (ESCons _ _ (LSSubst _ _ (symAt_ext hx' hu) (DStem _ (DSym _ hs1))) (envSat_ext hx' hE0)) as hE'.
    pose proof (go_inv IH hgo (eq_sym (lenT_snoc rho tx1)) h_s hE'
      (or_intror (ex_intro _ _ (conj (DMRun _ (den_ext hx' hP) (DStem _ (DSym _ hs1)) (DSNil _)) hev)))) as hc.
    destruct (cont_KRun IH0 hc (sim_den (DMRun _ (den_ext hx' hs) (DSym _ hs1) (denStack_ext hx' hst)))) as [t [hr hc2]].
    exists t. split; [apply reaches_run_fork; exact hr | exact (cont_ext hx' (cont_le (le_S _ _ (le_n N0)) hc2))].
  - assert (hx' : Ext rho (rho ++ tx1 :: tx2 :: nil)) by exact (ext_app _ _).
    assert (hs1 : symAt (rho ++ tx1 :: tx2 :: nil) (lenT rho) = Some tx1) by exact (symAt_len rho tx1 (tx2 :: nil)).
    assert (hs2 : symAt (rho ++ tx1 :: tx2 :: nil) (TFork TLeaf (lenT rho)) = Some tx2) by exact (symAt_len1 rho tx1 tx2 nil).
    pose proof (ESCons _ _ (LSSubst _ _ (symAt_ext hx' hu) (den_v_fork (DSym _ hs1) (DSym _ hs2))) (envSat_ext hx' hE0)) as hE'.
    pose proof (go_inv IH hgo (eq_sym (lenT_snoc2 rho tx1 tx2)) h_f hE'
      (or_intror (ex_intro _ _ (conj (DMRun _ (den_ext hx' hP) (den_v_fork (DSym _ hs1) (DSym _ hs2)) (DSNil _)) hev)))) as hc.
    destruct (cont_KRun IH0 hc
      (sim_den (DMRun _ (den_ext hx' hb) (DSym _ hs1) (DSTo _ (DSym _ hs2) (denStack_ext hx' hst))))) as [t [hr hc2]].
    exists t. split; [apply reaches_run_fork; exact hr | exact (cont_ext hx' (cont_le (le_S _ _ (le_n N0)) hc2))].
Qed.

Lemma run_step_sound {N0 : nat} {go : Tree} {goM : Tree -> Tree} {fl : Tree}
  {rho : list Tree} {env depth mach k : Tree} {M : Machine}
  (IH : Below (S N0)) (hgo : StepOk N0 goM)
  (hE : EnvSat rho (S N0) env) (hm : Sim rho mach M)
  (h : run_step_m go goM fl env depth (lenT rho) mach k = TLeaf) :
  exists t, Reaches M t /\ Cont (S N0) rho t k.
Proof.
  pose proof (envSat_le (le_S _ _ (le_n N0)) hE) as hE0.
  pose proof (below_le IH (le_S _ _ (le_n N0))) as IH0.
  destruct hm as [M' [hdm hred]].
  cut (exists t, Reaches M' t /\ Cont (S N0) rho t k).
  { intros [t [hr hc]]. exists t. split; [exact (hred t hr) | exact hc]. }
  unfold run_step_m in h. rewrite (selT_neg (env_not_pruned hE)) in h.
  destruct hdm as [v t hv | f0 x0 st tf tx fs hf0 hx0 hst].
  - exists t. split; [exists 0; reflexivity | exact (go_ret hgo eq_refl h hE0 hv)].
  - change (run_app_m go goM fl env depth (lenT rho)
      (resolve_head_m (natToTree 16) env f0) (resolve_head_m (natToTree 16) env x0) st k = TLeaf) in h.
    pose proof (resolve_sound hE (natToTree 16) hf0) as hf.
    pose proof (resolve_sound hE (natToTree 16) hx0) as hx.
    generalize dependent (resolve_head_m (natToTree 16) env f0). intros f h hf.
    generalize dependent (resolve_head_m (natToTree 16) env x0). intros x hx h.
    unfold run_app_m in h.
    (* 1. tree_eq first arg *)
    sel_hyp h hc1 h1.
    { apply tree_eq_inv in hc1. subst f. pose proof (den_conc_inv hf) as ->.
      exact (run_via IH hgo (ext_refl rho) eq_refl h1 hE0
        (sim_deliver hst (DCall rho (DConc rho t_tree_eq) hx (tree_eq_l1 tx)))
        (fun r hr => reaches_of_evalsTo _ _ _ _ _ (tree_eq_l1 tx) hr)). }
    (* 2. tree_eq second arg *)
    sel_hyp h1 hc2 h2.
    { destruct (and_inv hc2) as [hcall hteq]. destruct (v_is_call_inv hcall) as [p ->].
      destruct (den_call_inv hf) as [f1 [a [tf1 [ta [-> [hf1 [ha hev1]]]]]]].
      simpl in hteq, h2. apply tree_eq_inv in hteq. subst f1. pose proof (den_conc_inv hf1) as ->.
      pose proof (check_eq_sound hE fl ha hx) as hce.
      assert (hev_eq : EvalsTo tf tx (tree_eq_m ta tx)).
      { rewrite (evalsTo_det _ _ _ _ hev1 (tree_eq_l1 ta)). exact (tree_eq_l2 ta tx). }
      unfold run_teq_m in h2. sel_hyp h2 h0 h3.
      - pose proof (proj1 hce (tree_eq_inv _ _ h0)) as <-. rewrite tree_eq_refl in hev_eq.
        exact (run_via IH hgo (ext_refl rho) eq_refl h3 hE0 (sim_deliver hst (DConc rho TLeaf))
          (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev_eq hr)).
      - sel_hyp h3 h1' h4.
        + rewrite (tree_eq_ne (proj2 hce (tree_eq_inv _ _ h1'))) in hev_eq.
          exact (run_via IH hgo (ext_refl rho) eq_refl h4 hE0 (sim_deliver hst (DConc rho (TStem TLeaf)))
            (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev_eq hr)).
        + destruct (and_inv h4) as [_ hboth]. destruct (and_inv hboth) as [hbr1 hbr2].
          destruct (Tree_eq_dec ta tx) as [-> | hne].
          * rewrite tree_eq_refl in hev_eq.
            exact (run_via IH hgo (ext_refl rho) eq_refl hbr1 (assume_eq_pair_sound hE0 ha hx)
              (sim_deliver hst (DConc rho TLeaf))
              (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev_eq hr)).
          * rewrite (tree_eq_ne hne) in hev_eq.
            exact (run_via IH hgo (ext_refl rho) eq_refl hbr2
              (ESCons _ _ (LSNeq _ _ (resolve_sound hE0 (natToTree 16) ha) (resolve_sound hE0 (natToTree 16) hx) hne) hE0)
              (sim_deliver hst (DConc rho (TStem TLeaf)))
              (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev_eq hr)). }
    (* 3. LPred fast path *)
    sel_hyp h2 hc3 h3.
    { destruct (and_inv hc3) as [hsym hpair]. destruct (v_is_sym_inv hsym) as [u ->].
      destruct (has_pair_sat hE hpair) as [l [hl [e1 [e2 e3]]]].
      destruct (layer_inv3 hl e1) as [u0 [P0 [t0 [tP0 [-> [hu0 [hP0 hev]]]]]]].
      simpl in e2, e3. subst u0 P0.
      pose proof (den_sym_inv hx) as hu'. rewrite hu0 in hu'. injection hu' as <-.
      pose proof (den_det hP0 hf) as <-.
      exact (run_via IH hgo (ext_refl rho) eq_refl h3 hE0 (sim_deliver hst (DConc rho TLeaf))
        (fun r hr => reaches_of_evalsTo _ _ _ _ _ hev hr)). }
    (* 4. LRec *)
    sel_hyp h3 hrec h4.
    { destruct (is_stem_inv hrec) as [info hinfo]. rewrite hinfo in h4.
      destruct (lookup_tagged_sat hE hinfo) as [l [hl [e1 [e2 e3]]]].
      destruct (layer_inv6 hl e1) as [frec [A [F [orig [tf0 [TA [TF [to [-> [hfrec [hA [hF [ho hrecP]]]]]]]]]]]]].
      simpl in e2, e3. subst frec info.
      pose proof (den_det hfrec hf) as <-. unfold run_rec_m in h4.
      destruct (and_inv h4) as [hsub hcall].
      pose proof (strict_subterm_sound (deep_sound hE (natToTree 16) hx) (deep_sound hE (natToTree 16) ho) hsub) as hss.
      refine (run_call_core IH hgo hE0 hf hA hF hx hst _ hcall).
      intros ha B hB. destruct (hrecP tx hss ha B hB) as [y [hy hup]].
      exists y. split; [exact hy | exact (BUp_le N0 (S N0) (le_S _ _ (le_n N0)) _ _ hup)]. }
    (* 5. b_as cut *)
    sel_hyp h4 hcut h5.
    { unfold is_cut_m in hcut.
      destruct (and_inv hcut) as [c1 hcut2]. destruct (and_inv hcut2) as [c2 hcut3].
      destruct (and_inv hcut3) as [c3 c4].
      destruct (v_is_fork_sound c1 hf) as [tl [tr [-> [hl hr]]]].
      destruct (v_is_stem_sound c2 hl) as [c0 [-> hc0]].
      apply tree_eq_inv in c3. rewrite c3 in hc0. pose proof (den_conc_inv hc0) as ->.
      destruct (v_k_shaped_sound c4 hr) as [tp [-> hp]].
      unfold run_cut_m in h5. sel_hyp h5 hconc h6.
      - destruct (is_stem_inv hconc) as [cp hcp]. rewrite hcp in hp, h6.
        pose proof (den_conc_inv hp) as <-. unfold run_cut_conc_m in h6.
        sel_hyp h6 hpi h7.
        + destruct (and_inv hpi) as [hstT hpi1]. destruct (and_inv hpi1) as [hfk1 hpi2].
          destruct (and_inv hpi2) as [htag2 hfk2].
          destruct (is_stem_inv hstT) as [cT_in hcT].
          assert (hcT' : pair_fst_m tp = TStem cT_in) by exact hcT.
          destruct (is_fork_inv hfk1) as [tg [dt hdt]].
          assert (hdt' : cT_in = TFork tg dt) by (change (pair_fst_m (pair_fst_m tp) = TFork tg dt) in hdt; rewrite hcT' in hdt; exact hdt).
          destruct (is_fork_inv hfk2) as [cA [cF hcAF]].
          assert (e_tg : tg = N2).
          { change (tree_eq_m (pair_fst_m (pair_fst_m (pair_fst_m tp))) N2 = TLeaf) in htag2.
            rewrite hcT' in htag2. change (tree_eq_m (pair_fst_m cT_in) N2 = TLeaf) in htag2.
            rewrite hdt' in htag2. exact (tree_eq_inv _ _ htag2). }
          assert (hcAF' : dt = TFork cA cF).
          { change (pair_snd_m (pair_fst_m (pair_fst_m tp)) = TFork cA cF) in hcAF.
            rewrite hcT' in hcAF. change (pair_snd_m cT_in = TFork cA cF) in hcAF.
            rewrite hdt' in hcAF. exact hcAF. }
          assert (hcT_eq : pair_fst_m tp = tPi cA cF) by (rewrite hcT', hdt', e_tg, hcAF'; reflexivity).
          assert (hA_eq : pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp))) = cA) by (rewrite hcT_eq; reflexivity).
          assert (hF_eq : pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp))) = cF) by (rewrite hcT_eq; reflexivity).
          sel_hyp h7 hpair h7a.
          * change (env_has_pair_m env N5 (TStem (pair_snd_m tp))
              (TFork (TStem (pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))
                (TStem (pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))) = TLeaf) in hpair.
            change (selT (v_is_sym_m x)
              (run_call_m go goM env depth (lenT rho) (TStem (pair_snd_m tp))
                (TStem (pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))
                (TStem (pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp))))) x st k)
              (goM (RRun env depth (lenT rho) (TFork N1 (TFork (TStem (pair_snd_m tp)) (TFork x st))) k)) = TLeaf) in h7a.
            rewrite hA_eq, hF_eq in hpair, h7a.
            sel_hyp h7a hsymc h7c.
            -- destruct (has_pair_sat hE hpair) as [lc [hlc [ec1 [ec2 ec3]]]].
               destruct (layer_inv5_val hlc ec1 ec2 (DConc rho _)) as [A [F [TA [TF [epc [hA [hF hpiP]]]]]]].
               rewrite epc in ec3. inversion ec3; subst A F.
               assert (hcall' : exists t, Reaches (MRun (pair_snd_m tp) tx fs) t /\ Cont (S N0) rho t k).
               { refine (run_call_core IH hgo hE0 (DConc rho _) hA hF hx hst _ h7c).
                 intros ha B hB. destruct (hpiP tx ha B hB) as [y [hy hup]].
                 exists y. split; [exact hy | exact (BUp_le N0 (S N0) (le_S _ _ (le_n N0)) _ _ hup)]. }
               destruct hcall' as [t [hr' hc]]. exists t. split; [exact (cut_reaches hr') | exact hc].
            -- exact (run_via IH hgo (ext_refl rho) eq_refl h7c hE0
                 (sim_den (DMRun _ (DConc rho _) hx hst)) (fun r hr' => cut_reaches hr')).
          * destruct (and_inv h7a) as [hchk h8].
            assert (hchk' : goM (RChk TLeaf depth (lenT nil) (TStem (pair_fst_m tp)) (TStem (pair_snd_m tp)) TLeaf) = TLeaf)
              by exact hchk.
            destruct (go_chk IH hgo eq_refl hchk' (ESNil _ _) (DConc _ _) (DConc _ _)) as [hlo _].
            pose proof (BLo_BUp _ _ _ hlo) as hup.
            pose proof (BUp_upK _ _ _ hup) as hupPi. rewrite hcT_eq, tyKind_pi in hupPi.
            change (selT (v_is_sym_m x)
              (run_call_m go goM
                (TFork (TFork N5 (TFork (TStem (pair_snd_m tp))
                  (TFork (TStem (pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))
                    (TStem (pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))))) env)
                depth (lenT rho) (TStem (pair_snd_m tp))
                (TStem (pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))
                (TStem (pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp))))) x st k)
              (goM (RRun
                (TFork (TFork N5 (TFork (TStem (pair_snd_m tp))
                  (TFork (TStem (pair_fst_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))
                    (TStem (pair_snd_m (pair_snd_m (pair_fst_m (pair_fst_m tp)))))))) env)
                depth (lenT rho) (TFork N1 (TFork (TStem (pair_snd_m tp)) (TFork x st))) k)) = TLeaf) in h8.
            rewrite hA_eq, hF_eq in h8.
            assert (hE2 : EnvSat rho N0
              (TFork (TFork N5 (TFork (TStem (pair_snd_m tp)) (TFork (TStem cA) (TStem cF)))) env))
              by exact (ESCons _ _ (LSPiConc _ _ (DConc rho cA) (DConc rho cF) hupPi) hE0).
            sel_hyp h8 hsymx h9.
            -- assert (hcallPi : BLo (S N0) cA tx -> forall B, EvalsTo cF tx B ->
                exists y, EvalsTo (pair_snd_m tp) tx y /\ BUp N0 B y).
               { intros ha B hB. rewrite hcT_eq, BLo_succ, tyKind_pi in hlo.
                 destruct hlo as [hloK | [lvl [P [hTy hcf]]]].
                 - destruct (hloK tx (BUp_le N0 (S N0) (le_S _ _ (le_n N0)) _ _ (BLo_BUp _ _ _ ha))) as [B' [y [hB' [hy hlo']]]].
                   rewrite <- (evalsTo_det _ _ _ _ hB' hB). exists y. split; [exact hy | exact (BLo_BUp _ _ _ hlo')].
                 - pose proof (BUp_upK _ _ _ (proj2 (bridge (S (S N0)) lvl _ P hTy _) hcf)) as hup2.
                   rewrite tyKind_pi in hup2.
                   destruct (hup2 tx ha B hB) as [y [hy hup']].
                   exists y. split; [exact hy | exact (BUp_le N0 (S N0) (le_S _ _ (le_n N0)) _ _ hup')]. }
               destruct (run_call_core IH hgo hE2 (DConc rho _) (DConc rho cA) (DConc rho cF) hx hst hcallPi h9) as [t [hr' hc]].
               exists t. split; [exact (cut_reaches hr') | exact hc].
            -- exact (run_via IH hgo (ext_refl rho) eq_refl h9 hE2
                 (sim_den (DMRun _ (DConc rho _) hx hst)) (fun r hr' => cut_reaches hr')).
        + destruct (and_inv h7) as [hchk h8].
          assert (hchk' : goM (RChk TLeaf depth (lenT nil) (TStem (pair_fst_m tp)) (TStem (pair_snd_m tp)) TLeaf) = TLeaf)
            by exact hchk.
          destruct (go_chk IH hgo eq_refl hchk' (ESNil _ _) (DConc _ _) (DConc _ _)) as [hlo _].
          pose proof (BLo_BUp _ _ _ hlo) as hup.
          assert (hx' : Ext rho (rho ++ pair_snd_m tp :: nil)) by exact (ext_app _ _).
          assert (hs : symAt (rho ++ pair_snd_m tp :: nil) (lenT rho) = Some (pair_snd_m tp)) by exact (symAt_len rho _ nil).
          pose proof (assume_sound (envSat_ext hx' hE0) hs (DConc _ _) hup) as hE'.
          exact (run_via IH hgo hx' (eq_sym (lenT_snoc rho _)) h8 hE'
            (sim_den (DMRun _ (DSym _ hs) (den_ext hx' hx) (denStack_ext hx' hst)))
            (fun r hr' => cut_reaches hr')).
      - destruct (and_inv h6) as [hfk h7]. destruct (v_is_fork_sound hfk hp) as [t1 [t2 [-> [_ hr2]]]].
        exact (run_via IH hgo (ext_refl rho) eq_refl h7 hE0
          (sim_den (DMRun _ hr2 hx hst)) (fun r hr' => @cut_reaches (TFork t1 t2) tx fs r hr')). }
    (* 6. Symbol head LPi *)
    sel_hyp h5 hsym h6.
    { destruct (v_is_sym_inv hsym) as [u ->]. pose proof (den_sym_inv hf) as hu.
      unfold run_sym_m in h6. destruct (and_inv h6) as [hstL hcall].
      destruct (is_stem_inv hstL) as [p hp]. rewrite hp in hcall.
      destruct (lookup_tagged_sat hE hp) as [l [hl [e1 [e2 e3]]]].
      destruct (layer_inv5_sym hl e1 e2 hu) as [A [F [TA [TF [ep [hA [hF hpiP]]]]]]].
      rewrite ep in e3. subst p.
      refine (run_call_core IH hgo hE0 hf hA hF hx hst _ hcall).
      intros ha B hB. destruct (hpiP tx ha B hB) as [y [hy hup]].
      exists y. split; [exact hy | exact (BUp_le N0 (S N0) (le_S _ _ (le_n N0)) _ _ hup)]. }
    (* 7. Verified concrete LPi on symbol arg *)
    sel_hyp h6 hc7 h7.
    { destruct (and_inv hc7) as [_ hstL]. unfold run_sym_m in h7.
      destruct (and_inv h7) as [_ hcall]. destruct (is_stem_inv hstL) as [p hp]. rewrite hp in hcall.
      destruct (lookup_tagged_sat hE hp) as [l [hl [e1 [e2 e3]]]].
      destruct (layer_inv5_val hl e1 e2 hf) as [A [F [TA [TF [ep [hA [hF hpiP]]]]]]].
      rewrite ep in e3. subst p.
      refine (run_call_core IH hgo hE0 hf hA hF hx hst _ hcall).
      intros ha B hB. destruct (hpiP tx ha B hB) as [y [hy hup]].
      exists y. split; [exact hy | exact (BUp_le N0 (S N0) (le_S _ _ (le_n N0)) _ _ hup)]. }
    (* 8. Leaf / Stem / Fork rules *)
    sel_hyp h7 hlf h8.
    { pose proof (v_is_leaf_sound hlf hf) as ->.
      exact (run_via IH hgo (ext_refl rho) eq_refl h8 hE0 (sim_deliver hst (den_v_stem hx))
        (fun r hr => reaches_run_leaf hr)). }
    sel_hyp h8 hstf h9.
    { destruct (v_is_stem_sound hstf hf) as [c [-> hc]].
      exact (run_via IH hgo (ext_refl rho) eq_refl h9 hE0 (sim_deliver hst (den_v_fork hc hx))
        (fun r hr => reaches_run_stem hr)). }
    destruct (and_inv h9) as [hfk h10].
    destruct (v_is_fork_sound hfk hf) as [ta [tb [-> [ha hb]]]].
    unfold run_fork_m in h10.
    sel_hyp h10 haL h11.
    { pose proof (v_is_leaf_sound haL ha) as ->.
      refine (run_via IH hgo (ext_refl rho) eq_refl h11 hE0 (sim_deliver hst hb) _).
      intros r hr; apply reaches_run_fork; exact hr. }
    sel_hyp h11 haS h12.
    { destruct (v_is_stem_sound haS ha) as [tc [-> hc]].
      exact (run_via IH hgo (ext_refl rho) eq_refl h12 hE0 (sim_s_mach hc hb hx hst) (fun _ hr => hr)). }
    destruct (and_inv h12) as [haF h13].
    destruct (v_is_fork_sound haF ha) as [tl [ts [-> [hl hs]]]].
    unfold run_tri_m in h13.
    sel_hyp h13 hid h14.
    { apply tree_eq_inv in hid. subst f. pose proof (den_conc_inv hf) as e2.
      refine (run_via IH hgo (ext_refl rho) eq_refl h14 hE0 (sim_deliver hst hx) _).
      intros r hr; rewrite e2; exact (reaches_of_evalsTo _ _ _ _ _ (evals_I tx) hr). }
    sel_hyp h14 hxL h15.
    { pose proof (v_is_leaf_sound hxL hx) as ->.
      refine (run_via IH hgo (ext_refl rho) eq_refl h15 hE0 (sim_deliver hst hl) _).
      intros r hr; apply reaches_run_fork; exact hr. }
    sel_hyp h15 hxS h16.
    { destruct (v_is_stem_sound hxS hx) as [tc [-> hc]].
      refine (run_via IH hgo (ext_refl rho) eq_refl h16 hE0 (sim_den (DMRun _ hs hc hst)) _).
      intros r hr; apply reaches_run_fork; exact hr. }
    sel_hyp h16 hxF h17.
    { destruct (v_is_fork_sound hxF hx) as [tu [tw [-> [hu hw]]]].
      refine (run_via IH hgo (ext_refl rho) eq_refl h17 hE0 (sim_den (DMRun _ hb hu (DSTo _ hw hst))) _).
      intros r hr; apply reaches_run_fork; exact hr. }
    destruct (and_inv h17) as [hc h18]. destruct (and_inv hc) as [hsymx _].
    destruct (v_is_sym_inv hsymx) as [u ->]. pose proof (den_sym_inv hx) as hu.
    unfold run_split_m in h18.
    sel_hyp h18 hop h19; [discriminate h19 |].
    sel_hyp h19 hsig h20.
    { destruct (split_core IH hgo hE hu (DConc rho TLeaf) h20) as [v1 [v2 [-> hcs]]].
      assert (hx' : Ext rho (rho ++ v1 :: v2 :: nil)) by exact (ext_app _ _).
      assert (hs1 : symAt (rho ++ v1 :: v2 :: nil) (lenT rho) = Some v1) by exact (symAt_len rho v1 (v2 :: nil)).
      assert (hs2 : symAt (rho ++ v1 :: v2 :: nil) (TFork TLeaf (lenT rho)) = Some v2) by exact (symAt_len1 rho v1 v2 nil).
      destruct (cont_KRun IH0 hcs
        (sim_den (DMRun _ (den_ext hx' hb) (DSym _ hs1) (DSTo _ (DSym _ hs2) (denStack_ext hx' hst))))) as [t [hr hcs2]].
      exists t. split; [apply reaches_run_fork; exact hr | exact (cont_ext hx' (cont_le (le_S _ _ (le_n N0)) hcs2))]. }
    sel_hyp h20 hpred h21.
    { destruct (is_stem_inv hpred) as [P hP]. rewrite hP in h21.
      destruct (lookup_tagged_sat hE hP) as [l0 [hl0 [e1 [e2 e3]]]].
      destruct (layer_inv3 hl0 e1) as [u0 [P0 [t0 [tP0 [-> [hu0 [hP0 hev]]]]]]].
      simpl in e2, e3. subst u0 P0.
      rewrite hu0 in hu. injection hu as <-.
      exact (run_split_pred_core IH hgo hE hP0 hu0 hev hl hs hb hst h21). }
    unfold run_split_tree_m in h21.
    destruct (and_inv h21) as [h_l h_sf]. destruct (and_inv h_sf) as [h_s h_f].
    destruct tx as [| tx1 | tx1 tx2].
    + refine (run_via IH hgo (ext_refl rho) eq_refl h_l
        (ESCons _ _ (LSSubst _ _ hu (DConc rho TLeaf)) hE0) (sim_deliver hst hl) _).
      intros r hr; apply reaches_run_fork; exact hr.
    + assert (hx' : Ext rho (rho ++ tx1 :: nil)) by exact (ext_app _ _).
      assert (hs1 : symAt (rho ++ tx1 :: nil) (lenT rho) = Some tx1) by exact (symAt_len rho tx1 nil).
      refine (run_via IH hgo hx' (eq_sym (lenT_snoc rho tx1)) h_s
        (ESCons _ _ (LSSubst _ _ (symAt_ext hx' hu) (DStem _ (DSym _ hs1))) (envSat_ext hx' hE0))
        (sim_den (DMRun _ (den_ext hx' hs) (DSym _ hs1) (denStack_ext hx' hst))) _).
      intros r hr; apply reaches_run_fork; exact hr.
    + assert (hx' : Ext rho (rho ++ tx1 :: tx2 :: nil)) by exact (ext_app _ _).
      assert (hs1 : symAt (rho ++ tx1 :: tx2 :: nil) (lenT rho) = Some tx1) by exact (symAt_len rho tx1 (tx2 :: nil)).
      assert (hs2 : symAt (rho ++ tx1 :: tx2 :: nil) (TFork TLeaf (lenT rho)) = Some tx2) by exact (symAt_len1 rho tx1 tx2 nil).
      refine (run_via IH hgo hx' (eq_sym (lenT_snoc2 rho tx1 tx2)) h_f
        (ESCons _ _ (LSSubst _ _ (symAt_ext hx' hu) (den_v_fork (DSym _ hs1) (DSym _ hs2))) (envSat_ext hx' hE0))
        (sim_den (DMRun _ (den_ext hx' hb) (DSym _ hs1) (DSTo _ (DSym _ hs2) (denStack_ext hx' hst)))) _).
      intros r hr; apply reaches_run_fork; exact hr.
Qed.

(* ================================================================ *)
(* Main fuel induction & top-level engine soundness                 *)
(* ================================================================ *)

Lemma step_all (N : nat) (IH : Below N) : RunS N /\ ChkS N /\ InvS N.
Proof.
  split; [| split].
  - intros rho env depth nx mach k M hn hok hE hm.
    destruct (okAt_inv hok) as [N0 [go [goM [fl [hlt [hgo hs]]]]]]. subst nx.
    destruct (run_step_sound (below_le IH hlt) hgo (envSat_le hlt hE) hm hs) as [t [hr hc]].
    exists t. split; [exact hr | exact (cont_le hlt hc)].
  - intros rho env depth nx tv v k T t hn hok hE hT hv.
    destruct (okAt_inv hok) as [N0 [go [goM [fl [hlt [hgo hs]]]]]]. subst nx.
    destruct (chk_step_sound (below_le IH hlt) hgo (envSat_le hlt hE) hT hv hs) as [hlo hc].
    split; [exact (BLo_le (S (S N0)) (S N) (le_n_S _ _ hlt) _ _ hlo) | exact (cont_le hlt hc)].
  - intros rho env depth nx mach k hn hok hE hm.
    destruct (okAt_inv hok) as [N0 [go [goM [fl [hlt [hgo hs]]]]]]. subst nx.
    exact (cont_le hlt (inv_step_sound (below_le IH hlt) hgo (envSat_le hlt hE) hm hs)).
Qed.

Lemma below_all : forall N, Below N.
Proof.
  induction N as [| N IH]; intros n hn.
  - inversion hn.
  - inversion hn as [| m Hle]; subst; [exact (step_all N IH) | exact (IH n Hle)].
Qed.

Lemma engine_check_sound {depth fuel T v : Tree}
  (h : b_check_m depth fuel T v = TLeaf) : BLo (S (flen fuel)) T v.
Proof.
  exact (proj1 (proj1 (proj2 (below_all (S (flen fuel)) (flen fuel) (le_n _)))
    nil TLeaf depth TLeaf (TStem T) (TStem v) TLeaf T v eq_refl
    (ex_intro _ fuel (conj (le_n _) h)) (ESNil _ _) (DConc _ T) (DConc _ v))).
Qed.
