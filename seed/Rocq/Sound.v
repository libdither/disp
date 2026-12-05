(*
  Disp Verified Seed (`T_0`): the engine is sound (Rocq 9)
  ========================================================
  Works on the host model of the engine (`seed_engine_m` in `SeedLift.v`).

  `OkAt N req`: the engine answers `true` on `req` with at most `N` units of fuel.
  The main statement, by induction on `N` (`below_all`):

    run:    a successful `RRun` of a machine that stands for the concrete machine `M`
            means `M` halts with some `t`, and the engine went on to deliver `t`
            to the frame list (`Cont`).
    check:  a successful `RChk` of `v : T` means the tree `v` stands for is in `T`
            read at level `N + 1` (`BLo`, see `Sem.v`), and the engine went on to
            deliver it.

  Every engine step spends fuel, so an environment true at level `N` is still true at
  the lower level of every sub-request: that is what lets function assumptions be used.
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispSeed Require Import Tree SeedTree Lift SeedLift Spec Sem Model.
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
Local Notation N9 := (natToTree 9).
Local Notation N10 := (natToTree 10).
Local Notation N11 := (natToTree 11).
Local Notation N12 := (natToTree 12).
Local Notation N13 := (natToTree 13).
Local Notation N14 := (natToTree 14).

Lemma lt_le {a b : nat} (h : a < b) : a <= b.
Proof. exact (le_trans_n _ _ _ (le_S _ _ (le_n _)) h). Qed.

Lemma lt_trans_n {a b c : nat} (h1 : a < b) (h2 : b < c) : a < c.
Proof. exact (lt_le_trans_n _ _ _ h1 (lt_le h2)). Qed.

Lemma le_succ (n : nat) : n <= S n.
Proof. exact (le_S _ _ (le_n _)). Qed.

(* Case split on `h : selT c a b = r`: `c` names the condition, `h` the branch taken. *)
Ltac sel_split h c :=
  let h' := fresh "h" in
  destruct (selT_cases h) as [[c h'] | [c h']]; clear h; rename h' into h.

(* The tag of a type code is the numeral `tag` stands for. *)
Ltac tag_case c htg tag tg :=
  let e := fresh "e" in
  pose proof (tree_eq_inv _ _ c) as e; subst tag;
  let e2 := fresh "e" in
  pose proof (den_conc_inv htg) as e2; subst tg.

(* ================================================================ *)
(* Requests, fuel and the statement                                 *)
(* ================================================================ *)

Local Notation RRun env depth nx mach k :=
  (TFork TLeaf (TFork env (TFork depth (TFork nx (TFork mach k))))).

Local Notation RChk env depth nx tv v k :=
  (TFork N1 (TFork env (TFork depth (TFork nx (TFork tv (TFork v k)))))).

Local Notation RRet env nx v k :=
  (TFork N2 (TFork env (TFork nx (TFork v k)))).

(* How many engine steps a fuel tree pays for. *)
Fixpoint flen (f : Tree) : nat :=
  match f with
  | TLeaf => 0
  | TStem x => S (flen x)
  | TFork _ x => S (flen x)
  end.

(* Module-level certificates `certs = pair(totals, cuts)` carried separately from local `env`. *)
Definition CertsSat (n : nat) (certs : Tree) : Prop :=
  EnvSat nil n (pair_fst_m certs) /\ EnvSat nil n (pair_snd_m certs).

Lemma certsSat_le {m n : nat} {certs : Tree} (hmn : m <= n) (hC : CertsSat n certs) :
  CertsSat m certs.
Proof. exact (conj (envSat_le hmn (proj1 hC)) (envSat_le hmn (proj2 hC))). Qed.

Lemma certsSat_nil (n : nat) : CertsSat n (TFork TLeaf TLeaf).
Proof. exact (conj ENil ENil). Qed.

Lemma ext_nil (rho : list Tree) : Ext nil rho.
Proof. exists rho. reflexivity. Qed.

Section WithCerts.
Variable certs : Tree.

Definition OkAt (N : nat) (req : Tree) : Prop :=
  exists f, flen f <= N /\ seed_engine_m f certs req = TLeaf.

(* `goM` is an engine with at most `N` units of fuel. *)
Definition StepOk (N : nat) (goM : Tree -> Tree) : Prop :=
  forall req, goM req = TLeaf -> OkAt N req.

Lemma okAt_inv {N : nat} {req : Tree} (h : OkAt N req) :
  exists n0 go goM fl, n0 < N /\ StepOk n0 goM /\
    seed_step_m go goM certs fl (pair_fst_m req) (pair_snd_m req) = TLeaf.
Proof.
  destruct h as [f [hf he]].
  destruct f as [| xs | xl xr]; simpl in he.
  - destruct (selT_cases he) as [[_ h1] | [_ h1]]; discriminate h1.
  - destruct (selT_cases he) as [[_ h1] | [_ h1]]; [| discriminate h1].
    exists (flen xs), (seed_engine_c2 xs certs), (seed_engine_m xs certs), xs.
    split; [exact hf |]. split; [| exact h1].
    intros r hr. exists xs. split; [apply le_n | exact hr].
  - destruct (selT_cases he) as [[_ h1] | [_ h1]]; [| discriminate h1].
    exists (flen xr), (seed_engine_c2 xr certs), (seed_engine_m xr certs), xr.
    split; [exact hf |]. split; [| exact h1].
    intros r hr. exists xr. split; [apply le_n | exact hr].
Qed.

(* The engine went on to deliver (a value standing for) `t` to the frame list `k`. *)
Definition Cont (N : nat) (rho : list Tree) (t k : Tree) : Prop :=
  exists rho' env' v' n, Ext rho rho' /\ Den rho' v' t /\ n < N /\ EnvSat rho' n env' /\
    OkAt n (RRet env' (lenT rho') v' k).

Lemma cont_intro {N : nat} {rho : list Tree} {t k : Tree} (rho' : list Tree) (env' v' : Tree)
  (n : nat) (hx : Ext rho rho') (hd : Den rho' v' t) (hlt : n < N) (hE : EnvSat rho' n env')
  (hok : OkAt n (RRet env' (lenT rho') v' k)) : Cont N rho t k.
Proof.
  exists rho', env', v', n.
  split; [exact hx |]. split; [exact hd |]. split; [exact hlt |]. split; [exact hE | exact hok].
Qed.

Definition RunS (N : nat) : Prop :=
  forall (rho : list Tree) (env depth nx mach k : Tree) (M : Machine), nx = lenT rho ->
    OkAt N (RRun env depth nx mach k) -> EnvSat rho N env -> Sim rho mach M ->
    exists t, Reaches M t /\ Cont N rho t k.

Definition ChkS (N : nat) : Prop :=
  forall (rho : list Tree) (env depth nx tv v k T t : Tree), nx = lenT rho ->
    OkAt N (RChk env depth nx tv v k) -> EnvSat rho N env -> Den rho tv T -> Den rho v t ->
    BLo (S N) T t /\ Cont N rho t k.

Definition Below (N : nat) : Prop := forall n, n < N -> RunS n /\ ChkS n.

Lemma below_le {N M : nat} (h : Below N) (hle : M <= N) : Below M.
Proof. intros n hn. exact (h n (lt_le_trans_n _ _ _ hn hle)). Qed.

Lemma cont_le {N M : nat} {rho : list Tree} {t k : Tree} (hle : M <= N)
  (h : Cont M rho t k) : Cont N rho t k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  exact (cont_intro rho' env' v' n hx hd (lt_le_trans_n _ _ _ hlt hle) hE hok).
Qed.

Lemma cont_ext {N : nat} {rho rho0 : list Tree} {t k : Tree} (hx0 : Ext rho0 rho)
  (h : Cont N rho t k) : Cont N rho0 t k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  exact (cont_intro rho' env' v' n (ext_trans hx0 hx) hd hlt hE hok).
Qed.

(* ================================================================ *)
(* One lemma per frame: what a successful delivery to it means      *)
(* ================================================================ *)

Lemma ret_inv {n : nat} {env nx v fr k : Tree}
  (h : OkAt n (RRet env nx v (TFork fr k))) :
  exists m go goM, m < n /\ StepOk m goM /\
    ret_frame_m go goM env nx v (pair_fst_m fr) (pair_snd_m fr) k = TLeaf.
Proof.
  destruct (okAt_inv h) as [m [go [goM [fl [hlt [hgo hs]]]]]].
  exists m, go, goM. split; [exact hlt |]. split; [exact hgo | exact hs].
Qed.

(* `KRet(w)`: the delivered value is dropped and `w` is delivered. *)
Lemma cont_KRet {N : nat} {rho : list Tree} {t k w tw : Tree}
  (h : Cont N rho t (TFork (TFork TLeaf w) k)) (hw : Den rho w tw) : Cont N rho tw k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (h1 : goM (RRet env' (lenT rho') w k) = TLeaf) by exact hs.
  exact (cont_intro rho' env' w m hx (den_ext hx hw) (lt_trans_n hlt1 hlt)
    (envSat_le (lt_le hlt1) hE) (hgo _ h1)).
Qed.

(* `KRun(depth, mach)`: the delivered value is dropped and `mach` is run. *)
Lemma cont_KRun {N : nat} {rho : list Tree} {t k depth mach : Tree} {M : Machine}
  (IH : Below N)
  (h : Cont N rho t (TFork (TFork N1 (TFork depth mach)) k))
  (hm : Sim rho mach M) : exists t', Reaches M t' /\ Cont N rho t' k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (h1 : goM (RRun env' depth (lenT rho') mach k) = TLeaf) by exact hs.
  assert (hm_lt : m < N) by exact (lt_trans_n hlt1 hlt).
  destruct (proj1 (IH m hm_lt) rho' env' depth _ mach k M eq_refl (hgo _ h1)
    (envSat_le (lt_le hlt1) hE) (sim_ext hx hm)) as [t' [hr hc]].
  exists t'. split; [exact hr | exact (cont_ext hx (cont_le (lt_le hm_lt) hc))].
Qed.

(* `KChk(depth, w)`: the delivered value is a type, and `w` is checked against it. *)
Lemma cont_KChk {N : nat} {rho : list Tree} {T k depth w tw : Tree}
  (IH : Below N)
  (h : Cont N rho T (TFork (TFork N2 (TFork depth w)) k))
  (hw : Den rho w tw) : BLo N T tw /\ Cont N rho tw k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (h1 : goM (RChk env' depth (lenT rho') v' w k) = TLeaf) by exact hs.
  assert (hm_lt : m < N) by exact (lt_trans_n hlt1 hlt).
  destruct (proj2 (IH m hm_lt) rho' env' depth _ v' w k T tw eq_refl (hgo _ h1)
    (envSat_le (lt_le hlt1) hE) hd (den_ext hx hw)) as [hlo hc].
  split; [exact (BLo_le _ _ hm_lt _ _ hlo) | exact (cont_ext hx (cont_le (lt_le hm_lt) hc))].
Qed.

(* `KPi(depth, fam, x)`: the delivered value is `f(x)`, checked against `fam(x)`. *)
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
  assert (hm_lt : m < N) by exact (lt_trans_n hlt1 hlt).
  destruct (proj1 (IH m hm_lt) rho' env' depth _ _ _ (MRun TF a nil) eq_refl (hgo _ h1)
    (envSat_le (lt_le hlt1) hE)
    (sim_den (DMRun (den_ext hx hf) (den_ext hx hxa) DSNil))) as [B [hB hc]].
  destruct (cont_KChk (below_le IH (lt_le hm_lt)) hc hd) as [hlo hc2].
  exists B. split; [exact hB |].
  split; [exact (BLo_le _ _ (lt_le hm_lt) _ _ hlo)
         | exact (cont_ext hx (cont_le (lt_le hm_lt) hc2))].
Qed.

(* `KRes(depth, f, x, st)`: the delivered value is a result type `B`; records `LCall(f, x, next)`
   and resumes `st` with a fresh symbol standing for any `y` evaluated from `f(x)` and assumed at `B`. *)
Lemma cont_KRes {N : nat} {rho : list Tree} {B k depth f x st tf tx y : Tree} {fs : list Frame}
  (IH : Below N)
  (h : Cont N rho B (TFork (TFork N4 (TFork depth (TFork f (TFork x st)))) k))
  (df : Den rho f tf) (dx : Den rho x tx) (hst : DenStack rho st fs)
  (hev : EvalsTo tf tx y) (hy : BUp N B y) :
  exists t, Reaches (mDeliver y fs) t /\ Cont N rho t k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (h1 : goM (RRun
      (TFork (TFork N9 (TFork (TFork f x) (lenT rho')))
        (seed_assume_m env' v' (lenT rho')))
      depth (TFork TLeaf (lenT rho'))
      (v_deliver_m st (TFork N2 (lenT rho'))) k) = TLeaf) by exact hs.
  assert (hm_lt : m < N) by exact (lt_trans_n hlt1 hlt).
  assert (hx' : Ext rho' (rho' ++ y :: nil)) by apply ext_app.
  assert (hxx : Ext rho (rho' ++ y :: nil)) by exact (ext_trans hx hx').
  assert (hsy : symAt (rho' ++ y :: nil) (lenT rho') = Some y) by apply symAt_len.
  assert (hE0 : EnvSat (rho' ++ y :: nil) m (seed_assume_m env' v' (lenT rho'))).
  { exact (assume_sound (envSat_ext hx' (envSat_le (lt_le hlt1) hE)) hsy (den_ext hx' hd)
      (BUp_le _ _ hm_lt _ _ hy)). }
  assert (hE' : EnvSat (rho' ++ y :: nil) m
      (TFork (TFork N9 (TFork (TFork f x) (lenT rho')))
        (seed_assume_m env' v' (lenT rho')))).
  { exact (ECons (LCall (den_ext hxx df) (den_ext hxx dx) hsy hev) hE0). }
  destruct (proj1 (IH m hm_lt) (rho' ++ y :: nil) _ depth _ _ k (mDeliver y fs)
    (eq_sym (lenT_snoc rho' y)) (hgo _ h1) hE'
    (sim_deliver (denStack_ext hxx hst) _ _ (DSym hsy))) as [t [hr hc]].
  exists t. split; [exact hr |].
  exact (cont_ext hxx (cont_le (lt_le hm_lt) hc)).
Qed.

(* `KSplit(u, u1, u2, out)`: the delivered value types `u2`; `u = fork(u1, u2)` is recorded
   and `out` is delivered. *)
Lemma cont_KSplit {N : nat} {rho : list Tree} {B k u u1 u2 out a1 a2 torig : Tree}
  (h : Cont N rho B (TFork (TFork N5 (TFork u (TFork u1 (TFork u2 out)))) k))
  (hu : symAt rho u = Some (TFork a1 a2)) (h1 : symAt rho u1 = Some a1)
  (h2 : symAt rho u2 = Some a2) (hB : BUp N B a2) (ho : Den rho out torig) :
  Cont N rho torig k.
Proof.
  destruct h as [rho' [env' [v' [n [hx [hd [hlt [hE hok]]]]]]]].
  destruct (ret_inv hok) as [m [go [goM [hlt1 [hgo hs]]]]].
  assert (hg : goM (RRet
      (TFork (TFork N1 (TFork u (v_fork_m (TFork N2 u1) (TFork N2 u2))))
        (seed_assume_m env' v' u2)) (lenT rho') out k) = TLeaf) by exact hs.
  assert (hm_lt : m < N) by exact (lt_trans_n hlt1 hlt).
  pose proof (assume_sound (envSat_le (lt_le hlt1) hE) (symAt_ext hx h2) hd
    (BUp_le _ _ hm_lt _ _ hB)) as hE'.
  exact (cont_intro rho' _ out m hx (den_ext hx ho) hm_lt
    (ECons (LSubst (symAt_ext hx hu)
      (den_v_fork (DSym (symAt_ext hx h1)) (DSym (symAt_ext hx h2)))) hE')
    (hgo _ hg)).
Qed.

(* ================================================================ *)
(* Sub-requests of one engine step                                  *)
(* ================================================================ *)

Lemma go_ret {n0 : nat} {goM : Tree -> Tree} {rho : list Tree} {env nx v k t : Tree}
  (hgo : StepOk n0 goM) (hn : nx = lenT rho)
  (h : goM (RRet env nx v k) = TLeaf) (hE : EnvSat rho n0 env) (hv : Den rho v t) :
  Cont (S n0) rho t k.
Proof.
  subst nx. exact (cont_intro rho env v n0 (ext_refl rho) hv (le_n _) hE (hgo _ h)).
Qed.

Lemma go_chk {n0 : nat} {goM : Tree -> Tree} {rho : list Tree}
  {env depth nx tv v k T t : Tree}
  (IH : Below (S n0)) (hgo : StepOk n0 goM) (hn : nx = lenT rho)
  (h : goM (RChk env depth nx tv v k) = TLeaf) (hE : EnvSat rho n0 env)
  (hT : Den rho tv T) (hv : Den rho v t) : BLo (S n0) T t /\ Cont n0 rho t k.
Proof. exact (proj2 (IH n0 (le_n _)) rho env depth nx tv v k T t hn (hgo _ h) hE hT hv). Qed.

Lemma go_run {n0 : nat} {goM : Tree -> Tree} {rho : list Tree} {env depth nx mach k : Tree}
  {M : Machine}
  (IH : Below (S n0)) (hgo : StepOk n0 goM) (hn : nx = lenT rho)
  (h : goM (RRun env depth nx mach k) = TLeaf) (hE : EnvSat rho n0 env)
  (hm : Sim rho mach M) : exists t, Reaches M t /\ Cont n0 rho t k.
Proof. exact (proj1 (IH n0 (le_n _)) rho env depth nx mach k M hn (hgo _ h) hE hm). Qed.

(* A run step that hands over to a sub-request, possibly with new symbols. *)
Lemma run_via {n0 : nat} {goM : Tree -> Tree} {rho rho' : list Tree}
  {env depth nx mach k : Tree} {M M' : Machine}
  (IH : Below (S n0)) (hgo : StepOk n0 goM) (hx : Ext rho rho') (hn : nx = lenT rho')
  (h : goM (RRun env depth nx mach k) = TLeaf) (hE : EnvSat rho' n0 env)
  (hm : Sim rho' mach M') (hred : forall r, Reaches M' r -> Reaches M r) :
  exists t, Reaches M t /\ Cont (S n0) rho t k.
Proof.
  destruct (go_run IH hgo hn h hE hm) as [t [hr hc]].
  exists t. split; [exact (hred t hr) | exact (cont_ext hx (cont_le (le_succ n0) hc))].
Qed.

(* Splitting a `Sigma`-typed symbol into two fresh ones. *)
Lemma split_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth u out k tx torig : Tree}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (hu : symAt rho u = Some tx) (ho : Den rho out torig)
  (h : split_sigma_m go goM env depth (lenT rho) u (env_lookup_tagged_m env N6 u) out k
    = TLeaf) :
  exists v1 v2, tx = TFork v1 v2 /\ Cont n0 (rho ++ v1 :: v2 :: nil) torig k.
Proof.
  unfold split_sigma_m in h.
  destruct (and_inv h) as [hs hrun].
  destruct (is_stem_inv hs) as [p hp].
  rewrite hp in hrun.
  destruct (lookup_tagged_sat hE _ _ _ hp) as [l [hl [e1 [e2 e3]]]].
  destruct (layer_inv6 hl e1)
    as [u0 [A [F [t0 [TA [TF [el [hu0 [hA [hF [v1 [v2 [et [hv1 hv2]]]]]]]]]]]]]].
  subst l t0.
  assert (e2' : u0 = u) by exact e2. subst u0.
  assert (e3' : TFork A F = p) by exact e3. subst p.
  assert (e4 : TFork v1 v2 = tx) by congruence. subst tx.
  assert (hx' : Ext rho (rho ++ v1 :: v2 :: nil)) by apply ext_app.
  assert (hs1 : symAt (rho ++ v1 :: v2 :: nil) (lenT rho) = Some v1) by apply symAt_len.
  assert (hs2 : symAt (rho ++ v1 :: v2 :: nil) (TFork TLeaf (lenT rho)) = Some v2)
    by apply symAt_len1.
  assert (hE0 : EnvSat (rho ++ v1 :: v2 :: nil) n0 env)
    by exact (envSat_ext hx' (envSat_le (le_succ n0) hE)).
  pose proof (assume_sound hE0 hs1 (den_ext hx' hA) hv1) as hE'.
  assert (hrun' : goM (RRun (seed_assume_m env A (lenT rho)) depth
      (TFork TLeaf (TFork TLeaf (lenT rho)))
      (TFork N1 (TFork F (TFork (TFork N2 (lenT rho)) TLeaf)))
      (TFork (TFork N5 (TFork u (TFork (lenT rho) (TFork (TFork TLeaf (lenT rho)) out)))) k))
    = TLeaf) by exact hrun.
  destruct (go_run IH hgo (eq_sym (lenT_snoc2 rho v1 v2)) hrun' hE'
    (sim_den (DMRun (den_ext hx' hF) (DSym hs1) DSNil))) as [B [hB hc]].
  exists v1, v2. split; [reflexivity |].
  exact (cont_KSplit hc (symAt_ext hx' hu) hs1 hs2
    (BUp_le _ _ (le_succ n0) _ _ (hv2 B hB)) (den_ext hx' ho)).
Qed.

(* ================================================================ *)
(* Check steps                                                      *)
(* ================================================================ *)

Lemma chk_bool_sound {rho : list Tree} {n : nat} {env v t : Tree}
  (hE : EnvSat rho n env) (hv : Den rho v t) (h : chk_bool_m env v = TLeaf) :
  t = TLeaf \/ t = TStem TLeaf.
Proof.
  unfold chk_bool_m in h.
  destruct (or_inv h) as [c1 | h2].
  - left. exact (v_is_leaf_sound c1 hv).
  - destruct (or_inv h2) as [c2 | c3].
    + destruct (and_inv c2) as [c21 c22].
      destruct (v_is_stem_sound c21 hv) as [c [e hc]]. subst t.
      pose proof (v_is_leaf_sound c22 hc) as e. subst c. right. reflexivity.
    + destruct (and_inv c3) as [c31 c32].
      destruct (v_is_sym_inv c31) as [u e]. subst v.
      destruct (has_tag_sat hE _ _ c32) as [l [hl [e1 e2]]].
      destruct (layer_inv3 hl e1) as [u0 [t0 [el [hu0 hb]]]]. subst l.
      assert (e2' : u0 = u) by exact e2. subst u0.
      pose proof (den_sym_inv hv) as hu.
      assert (e3 : t0 = t) by congruence. subst t0. exact hb.
Qed.

Lemma chk_nat_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth tv v k td t : Tree}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (hT : Den rho tv (TFork N4 td))
  (hv : Den rho v t)
  (h : chk_nat_m go goM env depth (lenT rho) tv v k = TLeaf) :
  (exists m, t = natToTree m) /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  unfold chk_nat_m in h.
  sel_split h c; [| clear c].
  { split; [exists 0; exact (v_is_leaf_sound c hv) | exact (go_ret hgo eq_refl h hE0 hv)]. }
  sel_split h c; [| clear c].
  { destruct (and_inv c) as [c1 c2].
    destruct (v_is_sym_inv c1) as [u e]. subst v.
    destruct (has_tag_sat hE _ _ c2) as [l [hl [e1 e2]]].
    destruct (layer_inv4 hl e1) as [u0 [m [el hu0]]]. subst l.
    assert (e2' : u0 = u) by exact e2. subst u0.
    pose proof (den_sym_inv hv) as hu.
    split; [exists m; congruence | exact (go_ret hgo eq_refl h hE0 hv)]. }
  destruct (and_inv h) as [c h3].
  destruct (and_inv c) as [c1 c2].
  destruct (v_is_fork_sound c1 hv) as [t1 [t2 [e [hl hr]]]]. subst t.
  pose proof (v_is_leaf_sound c2 hl) as e. subst t1.
  destruct (go_chk IH hgo eq_refl h3 hE0 hT hr) as [hlo hc].
  destruct (BLo_nat_inv hlo) as [m e]. subst t2.
  split; [exists (S m); reflexivity | exact (cont_le (le_succ n0) (cont_KRet hc hv))].
Qed.

Lemma chk_sigma_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth tv A F v k T TA TF t : Tree}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (hT : Den rho tv T) (hk : tyKind T = KSigma TA TF)
  (hA : Den rho A TA) (hF : Den rho F TF) (hv : Den rho v t)
  (h : chk_sigma_m go goM env depth (lenT rho) tv A F v k = TLeaf) :
  BLo (S (S n0)) T t /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  assert (IH0 : Below n0) by exact (below_le IH (le_succ n0)).
  unfold chk_sigma_m in h.
  sel_split h c; [| clear c].
  { destruct (v_is_fork_sound c hv) as [t1 [t2 [e [hl hr]]]]. subst t.
    destruct (go_chk IH hgo eq_refl h hE0 hA hl) as [hlo1 hc].
    destruct (cont_KRun IH0 hc (sim_den (DMRun hF hl DSNil))) as [B [hB hc2]].
    destruct (cont_KChk IH0 hc2 hr) as [hlo2 hc3].
    split; [| exact (cont_le (le_succ n0) (cont_KRet hc3 hv))].
    apply BLo_of_LoK. rewrite hk.
    exists t1, t2. split; [reflexivity |]. split; [exact hlo1 |].
    exists B. split; [exact hB | exact (BLo_le _ _ (le_succ n0) _ _ hlo2)]. }
  destruct (and_inv h) as [c h2].
  destruct (and_inv c) as [c1 _].
  destruct (v_is_sym_inv c1) as [u e]. subst v.
  pose proof (den_sym_inv hv) as hu.
  assert (h' : split_sigma_m go goM env (pair_snd_m depth) (lenT rho) u
      (env_lookup_tagged_m env N6 u) tv
      (TFork (TFork N2 (TFork (pair_snd_m depth)
        (v_fork_m (TFork N2 (lenT rho)) (TFork N2 (TFork TLeaf (lenT rho)))))) k) = TLeaf)
    by exact h2.
  destruct (split_core IH hgo hE hu hT h') as [v1 [v2 [e hc]]]. subst t.
  assert (hx' : Ext rho (rho ++ v1 :: v2 :: nil)) by apply ext_app.
  assert (hs1 : symAt (rho ++ v1 :: v2 :: nil) (lenT rho) = Some v1) by apply symAt_len.
  assert (hs2 : symAt (rho ++ v1 :: v2 :: nil) (TFork TLeaf (lenT rho)) = Some v2)
    by apply symAt_len1.
  destruct (cont_KChk IH0 hc (den_v_fork (DSym hs1) (DSym hs2))) as [hlo hc2].
  split; [exact (BLo_le _ _ (le_S _ _ (le_succ n0)) _ _ hlo)
         | exact (cont_ext hx' (cont_le (le_succ n0) hc2))].
Qed.

(* The machine `pi_mach` builds stands for the plain call `v(x)`. *)
Lemma pi_mach_sim {rho : list Tree} {v x t a : Tree} (hv : Den rho v t) (hx : Den rho x a) :
  Sim rho (pi_mach_m v x) (MRun t a nil).
Proof.
  unfold pi_mach_m.
  apply (@selT_ind (fun m => Sim rho m (MRun t a nil)));
    [intro hfix | intros _; exact (sim_den (DMRun hv hx DSNil))].
  unfold is_fix_val_m in hfix.
  destruct (and_inv hfix) as [c1 hfix2].
  destruct (and_inv hfix2) as [c2 _].
  destruct (v_is_fork_sound c1 hv) as [tl [tr [e [hl hr]]]]. subst t.
  pose proof (tree_eq_inv _ _ c2) as e.
  rewrite e in hl. rewrite e.
  pose proof (den_conc_inv hl) as e2. subst tl.
  destruct fix_sig_stem as [c0 e0].
  rewrite e0.
  exact (sim_s_mach (DConc c0) hr hx DSNil).
Qed.

Lemma chk_pi_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth A F v k TA TF t : Tree}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (hA : Den rho A TA) (hF : Den rho F TF) (hv : Den rho v t)
  (h : chk_pi_m go goM env depth (lenT rho) A F v k = TLeaf) :
  (forall a, BUp (S n0) TA a ->
    exists B y, EvalsTo TF a B /\ EvalsTo t a y /\ BLo (S n0) B y) /\
  Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  assert (IH0 : Below n0) by exact (below_le IH (le_succ n0)).
  unfold chk_pi_m in h.
  destruct (and_inv h) as [hbody hret].
  split; [| exact (go_ret hgo eq_refl hret hE0 hv)].
  apply (@strictSub_ind (fun a => BUp (S n0) TA a ->
    exists B y, EvalsTo TF a B /\ EvalsTo t a y /\ BLo (S n0) B y)).
  intros a iha hup.
  assert (hx' : Ext rho (rho ++ a :: nil)) by apply ext_app.
  assert (hs : symAt (rho ++ a :: nil) (lenT rho) = Some a) by apply symAt_len.
  pose proof (assume_sound (envSat_ext hx' hE0) hs (den_ext hx' hA) hup) as hassume.
  assert (hE' : EnvSat (rho ++ a :: nil) n0 (pi_env_m env A F v (lenT rho))).
  { unfold pi_env_m.
    apply (@selT_ind (EnvSat (rho ++ a :: nil) n0)); [intros _ | intros _; exact hassume].
    refine (ECons (LRec (den_ext hx' hv) (den_ext hx' hA) (den_ext hx' hF) (DSym hs) _)
      hassume).
    intros a' hsub hlo B hB.
    destruct (iha a' hsub (BLo_BUp _ _ _ (BLo_le _ _ (le_succ n0) _ _ hlo)))
      as [B' [y [hB' [hy hlo']]]].
    assert (e : B' = B) by exact (evalsTo_det _ _ _ _ hB' hB). subst B'.
    exists y. split; [exact hy | exact (BUp_le _ _ (le_succ n0) _ _ (BLo_BUp _ _ _ hlo'))]. }
  destruct (go_run IH hgo (eq_sym (lenT_snoc rho a)) hbody hE'
    (pi_mach_sim (den_ext hx' hv) (DSym hs))) as [y [hy hc]].
  destruct (cont_KPi IH0 hc (den_ext hx' hF) (DSym hs)) as [B [hB [hlo _]]].
  exists B, y. split; [exact hB |].
  split; [exact hy | exact (BLo_le _ _ (le_succ n0) _ _ hlo)].
Qed.

Lemma chk_type_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth v k t : Tree}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (hv : Den rho v t)
  (h : chk_type_m go goM env depth (lenT rho) v k = TLeaf) :
  (exists P, TySemE t P) /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  assert (IH0 : Below n0) by exact (below_le IH (le_succ n0)).
  unfold chk_type_m in h.
  sel_split h c; [| clear c].
  { destruct (and_inv c) as [c1 c2].
    destruct (v_is_sym_inv c1) as [u eu]. subst v.
    destruct (has_tag_sat hE _ _ c2) as [l [hl [e1 e2]]].
    destruct (layer_inv12 hl e1) as [u0 [t0 [el [hu0 hty]]]]. subst l.
    assert (eu' : u0 = u) by exact e2. subst u0.
    pose proof (den_sym_inv hv) as hu.
    assert (et : t0 = t) by congruence. subst t0.
    split; [exact hty | exact (go_ret hgo eq_refl h hE0 hv)]. }
  sel_split h hnfk; [discriminate h |].
  destruct (v_is_fork_sound (not_false_inv hnfk) hv) as [tg [td [e [htg htd]]]]. subst t.
  pose proof (resolve_sound hE (natToTree 16) _ _ htd) as hd.
  revert hd h. generalize (resolve_head_m (natToTree 16) env (v_right_m v)).
  intros dat hd h.
  revert htg h. generalize (v_left_m v). intros tag htg h.
  unfold chk_type_tag_m in h.
  (* Tags 0..5 with leaf payload *)
  sel_split h c; [| clear c].
  { sel_split h cl; [| discriminate h].
    pose proof (v_is_leaf_sound cl hd) as ed. subst td.
    pose proof (go_ret hgo eq_refl h hE0 hv) as hret.
    destruct (or_inv c) as [c0 | c_a].
    { tag_case c0 htg tag tg. split; [eexists; exact TyEAny | exact hret]. }
    destruct (or_inv c_a) as [c1 | c_b].
    { tag_case c1 htg tag tg. split; [eexists; exact TyEEmpty | exact hret]. }
    destruct (or_inv c_b) as [c2 | c_c].
    { tag_case c2 htg tag tg. split; [eexists; exact TyEUnit | exact hret]. }
    destruct (or_inv c_c) as [c3 | c_d].
    { tag_case c3 htg tag tg. split; [eexists; exact TyEBool | exact hret]. }
    destruct (or_inv c_d) as [c4 | c5].
    { tag_case c4 htg tag tg. split; [eexists; exact TyENat | exact hret]. }
    { tag_case c5 htg tag tg. split; [eexists; exact TyETree | exact hret]. } }
  (* Remaining tags require fork payload *)
  sel_split h hnf2; [discriminate h |].
  destruct (v_is_fork_sound (not_false_inv hnf2) hd) as [ta [tb [e [hda hdb]]]]. subst td.
  (* Tag 6: Eq *)
  sel_split h c; [| clear c].
  { tag_case c htg tag tg.
    split; [eexists; exact (TyEEq ta tb) | exact (go_ret hgo eq_refl h hE0 hv)]. }
  (* Tags 7, 8: Sigma / Pi *)
  sel_split h c; [| discriminate h].
  assert (hkty : Den rho (TStem t_TType) tType) by exact (DConc tType).
  destruct (go_chk IH hgo eq_refl h hE0 hkty hda) as [hloA hc1].
  destruct (BLo_type0_inv hloA) as [PA hPA].
  assert (hkt : Den rho (TStem (TFork TLeaf t_TType)) (TFork TLeaf tType))
    by exact (DConc (TFork TLeaf tType)).
  pose proof (den_v_fork (DConc N8) (den_v_fork hda hkt)) as hpi.
  pose proof (cont_KRet hc1 hpi) as hc2.
  destruct (cont_KChk IH0 hc2 hdb) as [hloF hc3].
  destruct (BLo_fam_type0 hPA hloF) as [htot hfam].
  destruct (tySemE_of_fam hPA htot hfam) as [hSig hPi].
  pose proof (cont_le (le_succ n0) (cont_KRet hc3 hv)) as hc4.
  destruct (or_inv c) as [c7 | c8].
  - tag_case c7 htg tag tg. split; [exact hSig | exact hc4].
  - tag_case c8 htg tag tg. split; [exact hPi | exact hc4].
Qed.

Lemma chk_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {fl env depth tv0 v0 k T t : Tree}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (hT0 : Den rho tv0 T) (hv0 : Den rho v0 t)
  (h : chk_step_m go goM fl env depth (lenT rho) tv0 v0 k = TLeaf) :
  BLo (S (S n0)) T t /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  unfold chk_step_m in h.
  sel_split h hp; [exfalso; exact (env_not_pruned hE hp) | clear hp].
  pose proof (resolve_sound hE (natToTree 16) _ _ hT0) as hT.
  pose proof (resolve_sound hE (natToTree 16) _ _ hv0) as hv.
  revert hT h. generalize (resolve_head_m (natToTree 16) env tv0). intros tv hT h.
  revert hv h. generalize (resolve_head_m (natToTree 16) env v0). intros v hv h.
  unfold chk_ty_m in h.
  (* Abstract inhabitant hit (`LHas`) *)
  sel_split h ch; [| clear ch].
  { destruct (and_inv ch) as [ch1 ch2].
    destruct (v_is_sym_m v) eqn:hs; [| discriminate ch1 | discriminate ch1].
    destruct (v_is_sym_inv hs) as [u eu]. subst v.
    destruct (is_stem_inv ch1) as [tv' htv'].
    rewrite htv' in ch2.
    destruct (lookup_tagged_sat hE _ _ _ htv') as [l [hl [e1 [e2 e3]]]].
    destruct (layer_inv13 hl e1) as [u0 [tv0' [t0 [T0 [P [el [hu0 [htv0 [hTP hPt]]]]]]]]].
    subst l.
    assert (eu' : u0 = u) by exact e2. subst u0.
    assert (etv : tv0' = tv') by exact e3. subst tv0'.
    pose proof (den_sym_inv hv) as hu.
    assert (et : t0 = t) by congruence. subst t0.
    pose proof (proj1 (check_eq_sound hE fl _ _ _ _ hT htv0) (tree_eq_inv _ _ ch2)) as eT.
    subst T0.
    split; [exact (BLo_exact hTP hPt) | exact (go_ret hgo eq_refl h hE0 hv)]. }
  sel_split h hnz; [discriminate h |].
  destruct (v_is_fork_sound (not_false_inv hnz) hT) as [tg [td [e [htg htd]]]]. subst T.
  pose proof (resolve_sound hE (natToTree 16) _ _ htd) as hd.
  revert hd h. generalize (resolve_head_m (natToTree 16) env (v_right_m tv)).
  intros dat hd h.
  revert htg h. generalize (v_left_m tv). intros tag htg h.
  unfold chk_tag_m in h.
  (* Any *)
  sel_split h c; [| clear c].
  { tag_case c htg tag tg.
    split; [apply BLo_of_LoK; exact I | exact (go_ret hgo eq_refl h hE0 hv)]. }
  (* Empty *)
  sel_split h c; [discriminate h | clear c].
  (* Unit *)
  sel_split h c; [| clear c].
  { tag_case c htg tag tg.
    destruct (and_inv h) as [c1 hr].
    split; [apply BLo_of_LoK; exact (v_is_leaf_sound c1 hv) | exact (go_ret hgo eq_refl hr hE0 hv)]. }
  (* Bool *)
  sel_split h c; [| clear c].
  { tag_case c htg tag tg.
    destruct (and_inv h) as [c1 hr].
    split; [apply BLo_of_LoK; exact (chk_bool_sound hE hv c1) | exact (go_ret hgo eq_refl hr hE0 hv)]. }
  (* Nat *)
  sel_split h c; [| clear c].
  { tag_case c htg tag tg.
    destruct (chk_nat_core IH hgo hE hT hv h) as [hn hc].
    split; [apply BLo_of_LoK; exact hn | exact hc]. }
  (* Tree *)
  sel_split h c; [| clear c].
  { tag_case c htg tag tg.
    destruct (and_inv h) as [_ hr].
    split; [apply BLo_of_LoK; exact I | exact (go_ret hgo eq_refl hr hE0 hv)]. }
  (* Type (tag 9) *)
  sel_split h c; [| clear c].
  { tag_case c htg tag tg.
    destruct (chk_type_core IH hgo hE hv h) as [hty hc].
    split; [apply BLo_of_LoK; exact hty | exact hc]. }
  sel_split h hnz2; [discriminate h |].
  destruct (v_is_fork_sound (not_false_inv hnz2) hd) as [ta [tb [e [hda hdb]]]]. subst td.
  (* Eq *)
  sel_split h c; [| clear c].
  { tag_case c htg tag tg.
    destruct (and_inv h) as [c1 hr].
    destruct (and_inv c1) as [c2 c3].
    split; [| exact (go_ret hgo eq_refl hr hE0 hv)].
    apply BLo_of_LoK. change (t = TLeaf /\ ta = tb).
    split; [exact (v_is_leaf_sound c2 hv) |].
    exact (proj1 (check_eq_sound hE fl _ _ _ _ hda hdb) (tree_eq_inv _ _ c3)). }
  (* Sigma *)
  sel_split h c; [| clear c].
  { tag_case c htg tag tg.
    exact (chk_sigma_core IH hgo hE hT eq_refl hda hdb hv h). }
  (* Pi *)
  sel_split h c; [| discriminate h].
  tag_case c htg tag tg.
  destruct (chk_pi_core IH hgo hE hda hdb hv h) as [hall hc].
  split; [apply BLo_of_LoK; exact hall | exact hc].
Qed.

(* ================================================================ *)
(* Run steps                                                        *)
(* ================================================================ *)

(* Closes `forall r, Reaches M' r -> Reaches (MRun (TFork a b) x fs) r` by one machine rule. *)
Ltac by_fork := let r := fresh "r" in let hr := fresh "hr" in
  intros r hr; apply reaches_run_fork; exact hr.

(* Call of a function known only by its type: reuse `LCall` if seen, else `hp` is what that type promises. *)
Lemma run_call_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth f A F x st k TA TF tx tf : Tree} {fs : list Frame}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (df : Den rho f tf) (hA : Den rho A TA) (hF : Den rho F TF) (dx : Den rho x tx)
  (hst : DenStack rho st fs)
  (hp : BLo (S n0) TA tx -> forall B, EvalsTo TF tx B ->
    exists y, EvalsTo tf tx y /\ BUp (S n0) B y)
  (h : run_call_m go goM env depth (lenT rho) f A F x st k = TLeaf) :
  exists t, Reaches (MRun tf tx fs) t /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  assert (IH0 : Below n0) by exact (below_le IH (le_succ n0)).
  pose proof (deep_sound hE (natToTree 16) _ _ df) as drf.
  pose proof (deep_sound hE (natToTree 16) _ _ dx) as drx.
  unfold run_call_m in h.
  revert drf h. generalize (deep_resolve_m (natToTree 16) env f). intros rf drf h.
  revert drx h. generalize (deep_resolve_m (natToTree 16) env x). intros rx drx h.
  sel_split h chit; [| clear chit].
  { destruct (is_stem_inv chit) as [u hu].
    rewrite hu in h.
    destruct (lookup_call_sat hE hE _ _ _ _ _ drf drx hu) as [y [hsy hev]].
    apply (run_via IH hgo (ext_refl rho) eq_refl h hE0 (sim_deliver hst _ _ (DSym hsy))).
    intros r hr. exact (reaches_of_evalsTo _ _ _ _ _ hev hr). }
  destruct (go_chk IH hgo eq_refl h hE0 hA drx) as [hlo hc].
  destruct (cont_KRun IH0 hc (sim_den (DMRun hF drx DSNil))) as [B [hB hc2]].
  destruct (hp hlo B hB) as [y [hy hup]].
  destruct (cont_KRes IH0 hc2 drf drx hst hy (BUp_le _ _ (le_succ n0) _ _ hup)) as [t [hr hc3]].
  exists t.
  split; [exact (reaches_of_evalsTo _ _ _ _ _ hy hr) | exact (cont_le (le_succ n0) hc3)].
Qed.

(* Triage on a typed symbol: every branch the engine tried covers one shape of its value. *)
Lemma run_split_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth l s b u st k tl ts tb tx : Tree} {fs : list Frame}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (hu : symAt rho u = Some tx)
  (dl : Den rho l tl) (ds : Den rho s ts) (db : Den rho b tb) (hst : DenStack rho st fs)
  (h : run_split_m go goM env depth (lenT rho) l s b u st k = TLeaf) :
  exists t, Reaches (MRun (TFork (TFork tl ts) tb) tx fs) t /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  unfold run_split_m in h.
  (* Bool *)
  sel_split h c; [| clear c].
  { destruct (has_tag_sat hE _ _ c) as [l0 [hl0 [e1 e2]]].
    destruct (layer_inv3 hl0 e1) as [u0 [t0 [el [hu0 hb0]]]]. subst l0.
    assert (e2' : u0 = u) by exact e2. subst u0.
    assert (e3 : t0 = tx) by congruence. subst t0.
    destruct (and_inv h) as [h1 h2].
    destruct hb0 as [e | e]; subst tx.
    - apply (run_via IH hgo (ext_refl rho) eq_refl h1
        (ECons (LSubst hu (DConc _)) hE0) (sim_deliver hst _ _ dl)).
      by_fork.
    - apply (run_via IH hgo (ext_refl rho) eq_refl h2
        (ECons (LSubst hu (DConc _)) hE0) (sim_den (DMRun ds (DConc TLeaf) hst))).
      by_fork. }
  (* Nat *)
  sel_split h c; [| clear c].
  { destruct (has_tag_sat hE _ _ c) as [l0 [hl0 [e1 e2]]].
    destruct (layer_inv4 hl0 e1) as [u0 [m [el hu0]]]. subst l0.
    assert (e2' : u0 = u) by exact e2. subst u0.
    assert (e3 : natToTree m = tx) by congruence. subst tx.
    destruct (and_inv h) as [h1 h2].
    destruct m as [| m].
    - apply (run_via IH hgo (ext_refl rho) eq_refl h1
        (ECons (LSubst hu (DConc _)) hE0) (sim_deliver hst _ _ dl)).
      by_fork.
    - assert (hx' : Ext rho (rho ++ natToTree m :: nil)) by apply ext_app.
      assert (hs1 : symAt (rho ++ natToTree m :: nil) (lenT rho) = Some (natToTree m))
        by apply symAt_len.
      apply (run_via IH hgo hx' (eq_sym (lenT_snoc rho _)) h2
        (ECons (LNat hs1)
          (ECons (LSubst (symAt_ext hx' hu) (DForkv (DConc TLeaf) (DSym hs1)))
            (envSat_ext hx' hE0)))
        (sim_den (DMRun (den_ext hx' db) (DConc TLeaf)
          (DSTo (DSym hs1) (denStack_ext hx' hst))))).
      by_fork. }
  (* Tree *)
  sel_split h c; [| clear c].
  { unfold run_split_tree_m in h.
    destruct (and_inv h) as [h1 h23].
    destruct (and_inv h23) as [h2 h3].
    destruct tx as [| c0 | a0 b0].
    - apply (run_via IH hgo (ext_refl rho) eq_refl h1
        (ECons (LSubst hu (DConc _)) hE0) (sim_deliver hst _ _ dl)).
      by_fork.
    - assert (hx' : Ext rho (rho ++ c0 :: nil)) by apply ext_app.
      assert (hs1 : symAt (rho ++ c0 :: nil) (lenT rho) = Some c0) by apply symAt_len.
      apply (run_via IH hgo hx' (eq_sym (lenT_snoc rho _)) h2
        (ECons (LTree hs1)
          (ECons (LSubst (symAt_ext hx' hu) (den_v_stem (DSym hs1))) (envSat_ext hx' hE0)))
        (sim_den (DMRun (den_ext hx' ds) (DSym hs1) (denStack_ext hx' hst)))).
      by_fork.
    - assert (hx' : Ext rho (rho ++ a0 :: b0 :: nil)) by apply ext_app.
      assert (hs1 : symAt (rho ++ a0 :: b0 :: nil) (lenT rho) = Some a0) by apply symAt_len.
      assert (hs2 : symAt (rho ++ a0 :: b0 :: nil) (TFork TLeaf (lenT rho)) = Some b0)
        by apply symAt_len1.
      apply (run_via IH hgo hx' (eq_sym (lenT_snoc2 rho _ _)) h3
        (ECons (LTree hs2) (ECons (LTree hs1)
          (ECons (LSubst (symAt_ext hx' hu) (den_v_fork (DSym hs1) (DSym hs2)))
            (envSat_ext hx' hE0))))
        (sim_den (DMRun (den_ext hx' db) (DSym hs1)
          (DSTo (DSym hs2) (denStack_ext hx' hst))))).
      by_fork. }
  (* Sigma *)
  destruct (split_core IH hgo hE hu (DConc TLeaf) h) as [v1 [v2 [e hc]]]. subst tx.
  assert (hx' : Ext rho (rho ++ v1 :: v2 :: nil)) by apply ext_app.
  assert (hs1 : symAt (rho ++ v1 :: v2 :: nil) (lenT rho) = Some v1) by apply symAt_len.
  assert (hs2 : symAt (rho ++ v1 :: v2 :: nil) (TFork TLeaf (lenT rho)) = Some v2)
    by apply symAt_len1.
  destruct (cont_KRun (below_le IH (le_succ n0)) hc
    (sim_den (DMRun (den_ext hx' db) (DSym hs1)
      (DSTo (DSym hs2) (denStack_ext hx' hst))))) as [t [hr hc2]].
  exists t.
  split; [apply reaches_run_fork; exact hr | exact (cont_ext hx' (cont_le (le_succ n0) hc2))].
Qed.

Lemma run_tri_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth f l s b x st k tl ts tb tx : Tree} {fs : list Frame}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (df : Den rho f (TFork (TFork tl ts) tb))
  (dl : Den rho l tl) (ds : Den rho s ts) (db : Den rho b tb) (dx : Den rho x tx)
  (hst : DenStack rho st fs)
  (h : run_tri_m go goM env depth (lenT rho) f l s b x st k = TLeaf) :
  exists t, Reaches (MRun (TFork (TFork tl ts) tb) tx fs) t /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  unfold run_tri_m in h.
  sel_split h c; [| clear c].
  { pose proof (tree_eq_inv _ _ c) as e. subst f.
    pose proof (den_conc_inv df) as e2.
    injection e2 as e3 e4 e5. subst tl ts tb.
    apply (run_via IH hgo (ext_refl rho) eq_refl h hE0 (sim_deliver hst _ _ dx)).
    intros r hr. exact (reaches_of_evalsTo _ _ _ _ _ (evals_I tx) hr). }
  sel_split h c; [| clear c].
  { pose proof (v_is_leaf_sound c dx) as e. subst tx.
    apply (run_via IH hgo (ext_refl rho) eq_refl h hE0 (sim_deliver hst _ _ dl)).
    by_fork. }
  sel_split h c; [| clear c].
  { destruct (v_is_stem_sound c dx) as [c0 [e dc]]. subst tx.
    apply (run_via IH hgo (ext_refl rho) eq_refl h hE0 (sim_den (DMRun ds dc hst))).
    by_fork. }
  sel_split h c; [| clear c].
  { destruct (v_is_fork_sound c dx) as [a0 [b0 [e [da dbb]]]]. subst tx.
    apply (run_via IH hgo (ext_refl rho) eq_refl h hE0
      (sim_den (DMRun db da (DSTo dbb hst)))).
    by_fork. }
  destruct (and_inv h) as [c h2].
  destruct (and_inv c) as [c1 _].
  destruct (v_is_sym_inv c1) as [u e]. subst x.
  assert (h' : run_split_m go goM env (pair_snd_m depth) (lenT rho) l s b u st k = TLeaf)
    by exact h2.
  exact (run_split_core IH hgo hE (den_sym_inv dx) dl ds db hst h').
Qed.

Lemma run_fork_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth f a b x st k ta tb tx : Tree} {fs : list Frame}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (df : Den rho f (TFork ta tb))
  (da : Den rho a ta) (db : Den rho b tb) (dx : Den rho x tx) (hst : DenStack rho st fs)
  (h : run_fork_m go goM env depth (lenT rho) f a b x st k = TLeaf) :
  exists t, Reaches (MRun (TFork ta tb) tx fs) t /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  unfold run_fork_m in h.
  sel_split h c; [| clear c].
  { pose proof (v_is_leaf_sound c da) as e. subst ta.
    apply (run_via IH hgo (ext_refl rho) eq_refl h hE0 (sim_deliver hst _ _ db)).
    by_fork. }
  sel_split h c; [| clear c].
  { destruct (v_is_stem_sound c da) as [c0 [e dc]]. subst ta.
    apply (run_via IH hgo (ext_refl rho) eq_refl h hE0 (sim_s_mach dc db dx hst)).
    intros r hr. exact hr. }
  sel_split h c; [| discriminate h].
  destruct (v_is_fork_sound c da) as [tl [ts [e [dl ds]]]]. subst ta.
  exact (run_tri_core IH hgo hE df dl ds db dx hst h).
Qed.

(* What a successful armed recursive call checked. The unfolding is done in the goal, so
   the kernel compares the two sides syntactically instead of running the resolver. *)
Lemma run_rec_inv {go : Tree} {goM : Tree -> Tree} {fl env depth nx f info x st k : Tree}
  (h : run_rec_m go goM fl env depth nx f info x st k = TLeaf) :
  v_strict_subterm_m fl (deep_resolve_m (natToTree 16) env x)
    (deep_resolve_m (natToTree 16) env (pair_snd_m info)) = TLeaf /\
  run_call_m go goM env depth nx f (pair_fst_m (pair_fst_m info))
    (pair_snd_m (pair_fst_m info)) x st k = TLeaf.
Proof. revert h. unfold run_rec_m. intro h. exact (and_inv h). Qed.

Lemma cut_use_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth cT cf x st k tx : Tree} {fs : list Frame}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (dx : Den rho x tx) (hst : DenStack rho st fs)
  (hup : BUp (S n0) cT cf)
  (h : cut_use_m go goM env depth (lenT rho) cT cf x st k = TLeaf) :
  exists t, Reaches (MRun cf tx fs) t /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  unfold cut_use_m in h.
  sel_split h c; [| clear c].
  { destruct (and_inv c) as [c1 c'].
    destruct (and_inv c') as [c2 c3].
    destruct (is_fork_inv c1) as [tg [td ec]]. subst cT.
    assert (etg : tg = N8) by exact (tree_eq_inv _ _ c2). subst tg.
    destruct (is_fork_inv c3) as [TA [TF ed]].
    assert (ed' : td = TFork TA TF) by exact ed. subst td.
    pose proof (BUp_to_UpK hup) as hpi.
    apply (run_via IH hgo (ext_refl rho) eq_refl h
      (ECons (LTotal (DConc cf) (DConc TA) (DConc TF) hpi) hE0)
      (sim_den (DMRun (DConc cf) dx hst))).
    intros r hr. exact hr. }
  assert (hx' : Ext rho (rho ++ cf :: nil)) by apply ext_app.
  assert (hs1 : symAt (rho ++ cf :: nil) (lenT rho) = Some cf) by apply symAt_len.
  pose proof (assume_sound (envSat_ext hx' hE0) hs1 (DConc cT) hup) as hE'.
  apply (run_via IH hgo hx' (eq_sym (lenT_snoc rho cf)) h hE'
    (sim_den (DMRun (DSym hs1) (den_ext hx' dx) (denStack_ext hx' hst)))).
  intros r hr. exact hr.
Qed.

Lemma run_app_val_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {env depth f x st k tf tx : Tree} {fs : list Frame}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hE : EnvSat rho (S n0) env) (df : Den rho f tf) (dx : Den rho x tx)
  (hst : DenStack rho st fs)
  (h : run_app_val_m go goM env depth (lenT rho) f x st k = TLeaf) :
  exists t, Reaches (MRun tf tx fs) t /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  unfold run_app_val_m in h.
  (* symbol with a `Pi` type *)
  sel_split h c; [| clear c].
  { destruct (v_is_sym_inv c) as [u e]. subst f.
    assert (h' : run_sym_m go goM env depth (lenT rho) (TFork N2 u) (env_lookup_tagged_m env N7 u) x st k
      = TLeaf) by exact h.
    unfold run_sym_m in h'.
    destruct (and_inv h') as [hs hcall].
    destruct (is_stem_inv hs) as [p hp].
    rewrite hp in hcall.
    destruct (lookup_tagged_sat hE _ _ _ hp) as [l [hl [e1 [e2 e3]]]].
    destruct (layer_inv7 hl e1) as [u0 [A [F [t0 [TA [TF [el [hu0 [hA [hF hpi]]]]]]]]]].
    subst l.
    assert (e2' : u0 = u) by exact e2. subst u0.
    assert (e3' : TFork A F = p) by exact e3. subst p.
    pose proof (den_sym_inv df) as hu.
    assert (e4 : t0 = tf) by congruence. subst t0.
    exact (run_call_core IH hgo hE df hA hF dx hst (hpi tx) hcall). }
  (* leaf, stem, fork *)
  sel_split h c; [| clear c].
  { pose proof (v_is_leaf_sound c df) as e. subst tf.
    apply (run_via IH hgo (ext_refl rho) eq_refl h hE0 (sim_deliver hst _ _ (den_v_stem dx))).
    intros r hr. apply reaches_run_leaf. exact hr. }
  sel_split h c; [| clear c].
  { destruct (v_is_stem_sound c df) as [c0 [e dc]]. subst tf.
    apply (run_via IH hgo (ext_refl rho) eq_refl h hE0
      (sim_deliver hst _ _ (den_v_fork dc dx))).
    intros r hr. apply reaches_run_stem. exact hr. }
  sel_split h c; [| discriminate h].
  destruct (v_is_fork_sound c df) as [ta [tb [e [da db]]]]. subst tf.
  exact (run_fork_core IH hgo hE df da db dx hst h).
Qed.

Lemma run_app_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {fl env depth f x st k tf tx : Tree} {fs : list Frame}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hC : CertsSat (S n0) certs)
  (hE : EnvSat rho (S n0) env) (df : Den rho f tf) (dx : Den rho x tx)
  (hst : DenStack rho st fs)
  (h : run_app_m go goM certs fl env depth (lenT rho) f x st k = TLeaf) :
  exists t, Reaches (MRun tf tx fs) t /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  unfold run_app_m in h.
  (* `tree_eq` applied to its first argument: kept as an opaque call *)
  sel_split h c; [| clear c].
  { pose proof (tree_eq_inv _ _ c) as e. subst f.
    pose proof (den_conc_inv df) as e2. subst tf.
    apply (run_via IH hgo (ext_refl rho) eq_refl h hE0
      (sim_deliver hst _ _ (DCall (DConc _) dx (tree_eq_l1 tx)))).
    intros r hr. exact (reaches_of_evalsTo _ _ _ _ _ (tree_eq_l1 tx) hr). }
  (* `tree_eq(a)` applied to its second argument: answered by `check_eq_go` or case split *)
  sel_split h c; [| clear c].
  { destruct (and_inv c) as [c1 c2].
    destruct (v_is_call_inv c1) as [p e]. subst f.
    destruct (den_call_inv df) as [f0 [a [tf0 [ta [e [df0 [da hev]]]]]]]. subst p.
    assert (e : f0 = TStem t_tree_eq) by exact (tree_eq_inv _ _ c2). subst f0.
    pose proof (den_conc_inv df0) as e2. subst tf0.
    assert (e3 : tf = tree_eq_c1 ta) by exact (evalsTo_det _ _ _ _ hev (tree_eq_l1 ta)).
    subst tf.
    pose proof (check_eq_sound hE fl _ _ _ _ da dx) as hq.
    assert (h' : run_teq_m go goM env depth (lenT rho) a x (check_eq_go_m fl env a x) st k
      = TLeaf) by exact h.
    unfold run_teq_m in h'.
    sel_split h' c3; [| clear c3].
    { pose proof (proj1 hq (tree_eq_inv _ _ c3)) as e4. subst tx.
      assert (hev2 : EvalsTo (tree_eq_c1 ta) ta TLeaf).
      { pose proof (tree_eq_l2 ta ta) as h2. rewrite tree_eq_refl in h2. exact h2. }
      apply (run_via IH hgo (ext_refl rho) eq_refl h' hE0
        (sim_deliver hst _ _ (DConc TLeaf))).
      intros r hr. exact (reaches_of_evalsTo _ _ _ _ _ hev2 hr). }
    sel_split h' c3; [| clear c3].
    { pose proof (proj2 hq (tree_eq_inv _ _ c3)) as hne.
      assert (hev2 : EvalsTo (tree_eq_c1 ta) tx (TStem TLeaf)).
      { pose proof (tree_eq_l2 ta tx) as h2. rewrite (tree_eq_ne hne) in h2. exact h2. }
      apply (run_via IH hgo (ext_refl rho) eq_refl h' hE0
        (sim_deliver hst _ _ (DConc (TStem TLeaf)))).
      intros r hr. exact (reaches_of_evalsTo _ _ _ _ _ hev2 hr). }
    sel_split h' c3; [| discriminate h'].
    destruct (and_inv h') as [ht hf].
    pose proof (resolve_sound hE (natToTree 16) _ _ da) as drl.
    pose proof (resolve_sound hE (natToTree 16) _ _ dx) as drx.
    destruct (tree_eq_bool ta tx) as [heq | hne_b].
    - pose proof (tree_eq_inv _ _ heq) as e4. subst tx.
      assert (hev2 : EvalsTo (tree_eq_c1 ta) ta TLeaf).
      { pose proof (tree_eq_l2 ta ta) as h2. rewrite tree_eq_refl in h2. exact h2. }
      apply (run_via IH hgo (ext_refl rho) eq_refl ht
        (assume_eq_go_sound (natToTree 16) _ _ _ _ hE0 drl drx)
        (sim_deliver hst _ _ (DConc TLeaf))).
      intros r hr. exact (reaches_of_evalsTo _ _ _ _ _ hev2 hr).
    - assert (hne : ta <> tx).
      { intro e. subst tx. rewrite tree_eq_refl in hne_b. discriminate hne_b. }
      assert (hev2 : EvalsTo (tree_eq_c1 ta) tx (TStem TLeaf)).
      { pose proof (tree_eq_l2 ta tx) as h2. rewrite (tree_eq_ne hne) in h2. exact h2. }
      apply (run_via IH hgo (ext_refl rho) eq_refl hf
        (ECons (LNeq drl drx hne) hE0)
        (sim_deliver hst _ _ (DConc (TStem TLeaf)))).
      intros r hr. exact (reaches_of_evalsTo _ _ _ _ _ hev2 hr). }
  unfold run_app_rec_m in h.
  (* armed recursive call (`LRec`) *)
  sel_split h c; [| clear c].
  { destruct (is_stem_inv c) as [info hinfo].
    rewrite hinfo in h.
    destruct (lookup_tagged_sat hE _ _ _ hinfo) as [l [hl [e1 [e2 e3]]]].
    destruct (layer_inv8 hl e1)
      as [f0 [A [F [orig [tf0 [TA [TF [torig [el [df0 [hA [hF [ho hp]]]]]]]]]]]]].
    subst l.
    assert (e2' : f0 = f) by exact e2. subst f0.
    assert (e3' : TFork (TFork A F) orig = info) by exact e3. subst info.
    pose proof (den_det df0 _ df) as e4. subst tf0.
    assert (h' : run_rec_m go goM fl env depth (lenT rho) f (TFork (TFork A F) orig) x st k
      = TLeaf) by exact h.
    destruct (run_rec_inv h') as [hs hcall].
    assert (hsub : StrictSub tx torig)
      by exact (strict_subterm_sound (deep_sound hE _ _ _ dx) (deep_sound hE _ _ _ ho) hs).
    exact (run_call_core IH hgo hE df hA hF dx hst (hp tx hsub) hcall). }
  (* `seed_as(T, fn)` cut *)
  sel_split h c; [| clear c].
  { unfold is_cut_m in c.
    destruct (and_inv c) as [c1 c'].
    destruct (and_inv c') as [c2 c''].
    destruct (and_inv c'') as [c3 c4].
    destruct (v_is_fork_sound c1 df) as [tl [tr [e [dl dr]]]]. subst tf.
    destruct (v_is_stem_sound c2 dl) as [tc [e dch]]. subst tl.
    rewrite (tree_eq_inv _ _ c3) in dch.
    pose proof (den_conc_inv dch) as e2. subst tc.
    destruct (v_k_shaped_sound c4 dr) as [tp [e dp]]. subst tr.
    revert dp h. generalize (v_right_m (v_right_m f)). intros p dp h.
    unfold run_cut_m in h.
    sel_split h c5; [| clear c5].
    { destruct (is_stem_inv c5) as [cp e]. subst p.
      pose proof (den_conc_inv dp) as e3. subst cp.
      assert (h' : run_cut_conc_m go goM certs env depth (lenT rho) (pair_fst_m tp)
        (pair_snd_m tp) x st k = TLeaf) by exact h.
      unfold run_cut_conc_m in h'.
      sel_split h' ccert; [| clear ccert].
      { destruct (is_stem_inv ccert) as [u0 hu0].
        destruct (lookup_tagged_sat (envSat_ext (ext_nil rho) (proj2 hC)) _ _ _ hu0) as [l [hl [e1 [e2 _]]]].
        destruct (layer_inv11 hl e1) as [tv [vv [T0 [v0 [el [dtv [dvv hup]]]]]]]. subst l.
        assert (ep : TFork tv vv = TFork (TStem (pair_fst_m tp)) (TStem (pair_snd_m tp))) by exact e2.
        injection ep as eT ev. subst tv vv.
        pose proof (den_conc_inv dtv) as eT0. pose proof (den_conc_inv dvv) as ev0. subst T0 v0.
        destruct (cut_use_core IH hgo hE dx hst (BUp_le _ _ (le_succ _) _ _ hup) h') as [t [hr hc]].
        exists t. split; [exact (cut_reaches hr) | exact hc]. }
      destruct (and_inv h') as [h1 hcut].
      pose proof (@go_chk n0 goM nil _ _ _ _ _ _ _ _ IH hgo eq_refl h1 ENil
        (DConc _) (DConc _)) as hchk.
      pose proof (BLo_BUp _ _ _ (proj1 hchk)) as hup.
      destruct (cut_use_core IH hgo hE dx hst hup hcut) as [t [hr hc]].
      exists t. split; [exact (cut_reaches hr) | exact hc]. }
    sel_split h c5; [| discriminate h].
    destruct (v_is_fork_sound c5 dp) as [pa [pb [e [_ dpb]]]]. subst tp.
    apply (run_via IH hgo (ext_refl rho) eq_refl h hE0 (sim_den (DMRun dpb dx hst))).
    intros r hr. exact (@cut_reaches (TFork pa pb) _ _ _ hr). }
  (* certified total function (`LTotal`) on symbolic argument *)
  unfold run_app_tot_m in h.
  sel_split h cht; [| clear cht; exact (run_app_val_core IH hgo hE df dx hst h)].
  unfold run_sym_m in h.
  destruct (and_inv h) as [hs hcall].
  destruct (is_stem_inv hs) as [p hp].
  rewrite hp in hcall.
  assert (hlu : exists l, LayerSat rho (S n0) l /\ pair_fst_m l = N10 /\
    pair_fst_m (pair_snd_m l) = f /\ pair_snd_m (pair_snd_m l) = p).
  { sel_split hp cguard; [| discriminate hp].
    unfold lookup_total_m in hp.
    sel_split hp cloc.
    - exact (lookup_tagged_sat hE _ _ _ hp).
    - sel_split hp cfix; [| discriminate hp].
      exact (lookup_tagged_sat (envSat_ext (ext_nil rho) (proj1 hC)) _ _ _ hp). }
  destruct hlu as [l [hl [e1 [e2 e3]]]].
  destruct (layer_inv10 hl e1) as [f0 [A [F [tf0 [TA [TF [el [df0 [hA [hF hpi]]]]]]]]]].
  subst l.
  assert (e2' : f0 = f) by exact e2. subst f0.
  assert (e3' : TFork A F = p) by exact e3. subst p.
  pose proof (den_det df0 _ df) as e4. subst tf0.
  exact (run_call_core IH hgo hE df hA hF dx hst (hpi tx) hcall).
Qed.

Lemma run_core {n0 : nat} {go : Tree} {goM : Tree -> Tree} {rho : list Tree}
  {fl env depth mach k : Tree} {M : Machine}
  (IH : Below (S n0)) (hgo : StepOk n0 goM)
  (hC : CertsSat (S n0) certs)
  (hE : EnvSat rho (S n0) env) (hm : DenMach rho mach M)
  (h : run_step_m go goM certs fl env depth (lenT rho) mach k = TLeaf) :
  exists t, Reaches M t /\ Cont (S n0) rho t k.
Proof.
  pose proof (envSat_le (le_succ n0) hE) as hE0.
  unfold run_step_m in h.
  sel_split h hp; [exfalso; exact (env_not_pruned hE hp) | clear hp].
  destruct hm as [v t hv | f x st tf tx fs df dx hst].
  - assert (h1 : goM (RRet env (lenT rho) v k) = TLeaf) by exact h.
    exists t. split; [apply reaches_done | exact (go_ret hgo eq_refl h1 hE0 hv)].
  - assert (h1 : run_app_m go goM certs fl env depth (lenT rho)
        (resolve_head_m (natToTree 16) env f) (resolve_head_m (natToTree 16) env x) st k
      = TLeaf) by exact h.
    exact (run_app_core IH hgo hC hE (resolve_sound hE _ _ _ df) (resolve_sound hE _ _ _ dx)
      hst h1).
Qed.

(* ================================================================ *)
(* The induction on fuel                                            *)
(* ================================================================ *)

Lemma sound_step {N : nat} (hC : CertsSat N certs) (IH : Below N) : RunS N /\ ChkS N.
Proof.
  split.
  - intros rho env depth nx mach k M hn hok hE hm. subst nx.
    destruct (okAt_inv hok) as [n0 [go [goM [fl [hlt [hgo hs]]]]]].
    assert (hs' : run_step_m go goM certs fl env depth (lenT rho) mach k = TLeaf) by exact hs.
    destruct hm as [M' [hd hred]].
    destruct (run_core (below_le IH hlt) hgo (certsSat_le hlt hC) (envSat_le hlt hE) hd hs') as [t [hr hc]].
    exists t. split; [exact (hred t hr) | exact (cont_le hlt hc)].
  - intros rho env depth nx tv v k T t hn hok hE hT hv. subst nx.
    destruct (okAt_inv hok) as [n0 [go [goM [fl [hlt [hgo hs]]]]]].
    assert (hs' : chk_step_m go goM fl env depth (lenT rho) tv v k = TLeaf) by exact hs.
    destruct (chk_core (below_le IH hlt) hgo (envSat_le hlt hE) hT hv hs') as [hlo hc].
    split; [exact (BLo_le _ _ (le_n_S _ _ hlt) _ _ hlo) | exact (cont_le hlt hc)].
Qed.

Lemma below_all : forall N, CertsSat N certs -> Below N.
Proof.
  induction N as [| N IH]; intros hC n hn.
  - exfalso. exact (not_lt_0 n hn).
  - assert (hle : n <= N) by exact (le_S_n_inv _ _ hn).
    clear hn.
    pose proof (certsSat_le (le_succ N) hC) as hCN.
    destruct hle as [| m hm].
    + exact (sound_step hCN (IH hCN)).
    + exact (IH hCN n (le_n_S _ _ hm)).
Qed.

(* A successful engine check of `v : T` under satisfied module certs puts `v` in `T` at `S (flen fuel)`. *)
Lemma engine_check_in_sound {fuel depth T v : Tree}
  (hC : CertsSat (flen fuel) certs)
  (h : seed_engine_m fuel certs (RChk TLeaf depth TLeaf (TStem T) (TStem v) TLeaf) = TLeaf) :
  BLo (S (flen fuel)) T v.
Proof.
  assert (hok : OkAt (flen fuel) (RChk TLeaf depth TLeaf (TStem T) (TStem v) TLeaf)).
  { exists fuel. split; [apply le_n | exact h]. }
  exact (proj1 (proj2 (sound_step hC (below_all (flen fuel) hC)) nil TLeaf depth TLeaf (TStem T)
    (TStem v) TLeaf T v eq_refl hok ENil (DConc T) (DConc v))).
Qed.

End WithCerts.

(* A successful engine check of `v : T` in the empty context puts `v` in `T` at some level. *)
Lemma engine_check_sound {fuel depth T v : Tree}
  (h : seed_engine_m fuel (TFork TLeaf TLeaf) (RChk TLeaf depth TLeaf (TStem T) (TStem v) TLeaf) = TLeaf) :
  BLo (S (flen fuel)) T v.
Proof. exact (engine_check_in_sound (TFork TLeaf TLeaf) (certsSat_nil _) h). Qed.
