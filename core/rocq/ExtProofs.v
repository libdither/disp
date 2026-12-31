(*
  Disp Power-Hierarchy Extension Kernels (`core/power_kernels.disp`): Proofs of `EXT_SPEC` and `EXT_CERT_SPEC` (Rocq 9)
  ==================================================================================================
  100% constructive mirror of `core/lean/ExtProofs.lean`, directly on the compiled binary trees in
  `ExtTree.v` running inside `core/kernel.disp`'s `check_eff` (`eff_engine`).
  Zero `Admitted`, zero custom axioms (`Closed under the global context` for all 22 `EXT_SPEC` and 18 `EXT_CERT_SPEC` fields).
*)

From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Store Model Sound Proofs
                             ExtTree ExtLift ExtSpec.
Import KernelTree KernelLift ExtTree ExtLift Effects Sequencing.
Open Scope list_scope.

Strategy opaque [
  v_wf_m deep_resolve_m v_subterm_eq_m
  is_fix_val_m v_k_shaped_m
].

Local Notation N1  := (TFork TLeaf TLeaf).
Local Notation N2  := (TFork TLeaf (TFork TLeaf TLeaf)).

Ltac cbn_p := cbn [pair_fst_m pair_snd_m triT].
Ltac cbn_p_in H := cbn [pair_fst_m pair_snd_m triT] in H.
Ltac sel_hyp_ h hr := let hc := fresh "_hc" in destruct (selT_cases h) as [[hc hr] | [hc hr]]; clear h.

Lemma selT_ne' {c a b : Tree} (h : c <> TLeaf) : selT c a b = b.
Proof. destruct c; [exfalso; exact (h eq_refl) | reflexivity | reflexivity]. Qed.

Lemma nat_not_le_of_gt {a b : nat} (h : b < a) : ~ (a <= b).
Proof. intro hle. exact (nat_lt_irrefl b (nat_le_trans _ _ _ h hle)). Qed.

Lemma nat_le_of_lt {a b : nat} (h : a < b) : a <= b.
Proof. exact (nat_le_trans _ _ _ (le_S _ _ (le_n a)) h). Qed.

(* ================================================================ *)
(* 1. Disjointness of `tExtTy` from Core Types & Predicates         *)
(* ================================================================ *)


Lemma tPi_inj {A F B G} (e : tPi A F = tPi B G) : A = B /\ F = G.
Proof.
  pose proof (pi_eval A F TLeaf) as ev. rewrite e in ev.
  pose proof (evalsTo_det _ _ _ _ ev (pi_eval B G TLeaf)) as same. inversion same. split; reflexivity.
Qed.

Lemma eq_ne_pi {a b A F} : tEq a b <> tPi A F.
Proof.
  intro h. pose proof (Eq_l3 a b (TStem TLeaf)) as e.
  change (EvalsTo (tEq a b) (TStem TLeaf) (Eq_m a b (TStem TLeaf))) in e.
  rewrite h in e. pose proof (evalsTo_det _ _ _ _ e (pi_eval A F _)) as bad. discriminate bad.
Qed.

Definition decodeExt (i : nat) : nat :=
  match i with
  | 0 => 0 | 1 => 1 | 2 => 3 | 3 => 4 | 4 => 5 | 5 => 6
  | 6 => 7 | 7 => 8 | 8 => 9 | 9 => 10 | 10 => 11
  | 11 => 0 | 12 => 2 | S n => n
  end.

Lemma extCode_inj {a b : nat} (h : extCode a = extCode b) : a = b.
Proof.
  assert (inv : forall i, decodeExt (extCode i) = i).
  { intro i. do 12 (destruct i as [|i]; [reflexivity|]). reflexivity. }
  rewrite <- (inv a), <- (inv b), h. reflexivity.
Qed.

Lemma extTy_eval (tag : nat) (dat v : Tree) :
  EvalsTo (tExtTy tag dat) v
    (tEffOp (TFork (TStem (natToTree (extCode tag))) (TFork dat v)) t_eff_pure).
Proof. exact (ext_ty_l3 _ _ _). Qed.

Lemma extTy_inj {t1 t2 : nat} {d1 d2 : Tree}
  (h : tExtTy t1 d1 = tExtTy t2 d2) : t1 = t2 /\ d1 = d2.
Proof.
  pose proof (extTy_eval t1 d1 TLeaf) as e. rewrite h in e.
  pose proof (evalsTo_det _ _ _ _ e (extTy_eval t2 d2 TLeaf)) as same.
  injection same as ht hd. split; [exact (extCode_inj (natToTree_inj _ _ ht)) | exact hd].
Qed.

Lemma extTy_ne_univ (tag : nat) (dat : Tree) (k : nat) : tExtTy tag dat <> tUniv k.
Proof. discriminate. Qed.

Lemma extTy_ne_eq (tag : nat) (dat a b : Tree) : tExtTy tag dat <> tEq a b.
Proof. discriminate. Qed.

Lemma extTy_ne_sigma (tag : nat) (dat A F : Tree) : tExtTy tag dat <> tSigma A F.
Proof. discriminate. Qed.

Lemma extTy_ne_pi (tag : nat) (dat A F : Tree) : tExtTy tag dat <> tPi A F.
Proof. discriminate. Qed.

Lemma extTy_ne_w (tag : nat) (dat A F : Tree) : tExtTy tag dat <> tW A F.
Proof. discriminate. Qed.

Lemma extTy_ne_tEmpty (tag : nat) (dat : Tree) : tExtTy tag dat <> tEmpty.
Proof. discriminate. Qed.

Lemma extTy_not_tySem (tag : nat) (dat : Tree) {lvl : nat} {P : Tree -> Prop}
  (h : TySem lvl (tExtTy tag dat) P) : False.
Proof.
  destruct (proj1 tySemEff_valid (ex_intro _ P h) _ _ (extTy_eval tag dat TLeaf)) as [Q sem].
  inversion sem; subst.
  - match goal with no : ~ IsEffOp _ |- _ => apply no; do 2 eexists; reflexivity end.
  - match goal with op : OpSem _ _ _ _ |- _ => inversion op end.
Qed.

Lemma extTy_not_BLo {n : nat} (tag : nat) (dat v : Tree)
  (h : BLo n (tExtTy tag dat) v) : False.
Proof.
  destruct (BLo_effLoK (BLo_le (le_S _ _ (le_n n)) _ _ h)) as [r [e ok]].
  rewrite (evalsTo_det _ _ _ _ e (extTy_eval tag dat v)) in ok. inversion ok.
Qed.

Lemma extTy_not_pred (tag : nat) (dat : Tree) : ~ SmallType (tExtTy tag dat).
Proof. intros [P h]. exact (extTy_not_tySem tag dat h). Qed.

Lemma tUnit_isPred : SmallType tUnit.
Proof. eexists. exact tUnit_tySem. Qed.

Lemma tFn_unit_empty_ne_lem (P : Tree) :
  tFn tUnit tEmpty <> tFn (tFn (tFn P tEmpty) tEmpty) P.
Proof.
  intro h. pose proof (proj1 (tPi_inj h)) as h1. discriminate h1.
Qed.

(* ================================================================ *)
(* 2. Core environment and value operations *)
(* ================================================================ *)

Strategy 0 [
  env_lookup_tagged_m env_has_pair_m env_has_sym_m
  resolve_head_m check_eq_go_m env_lookup_memo_m m_steps_env_go_m
  eval_mach_m to_call_m
  assume_eq_pair_m v_k_shaped_m
].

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

Strategy opaque [
  resolve_head_m check_eq_go_m m_steps_env_go_m eval_mach_m to_call_m
  v_k_shaped_m
  env_lookup_tagged_m env_has_pair_m env_has_sym_m
  env_lookup_memo_m
].

(* ================================================================ *)
(* 3. `H_FULL_m` Soundness & `run_full_m` Equivalence               *)
(* ================================================================ *)

Lemma H_FULL_m_sound : SoundHandler H_FULL_m.
Proof.
  exact (dispatch_row_sound t_ROW_FULL).
Qed.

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

Lemma pi_sem_inv {lvl A F P} (ty : TySem lvl (tPi A F) P) (v : Tree) :
  exists PA Q, EffTy lvl A PA /\
    (forall a B, PA a -> EvalsTo F a B -> EffTy lvl B (Q a)) /\
    (ForallSem PA Q v -> P v).
Proof.
  inversion ty as [T R total valid]; subst.
  pose proof (valid v _ (pi_eval A F v)) as good.
  inversion good as [| |r R ht he no _|op k H R head _ _ tail]; subst.
  - exfalso. apply no. do 2 eexists. reflexivity.
  - inversion head as [A' F' f PA Q ha _ hQ| |]; subst.
    exists PA, Q. split; [exact ha|]. split; [exact hQ|]. intro ok.
    pose proof (tail ok _ (eff_pure_eval _)) as h. inversion h; subst; [assumption|contradiction].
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
    destruct (pi_sem_inv hP v) as [PA [Q [ha _]]].
    exfalso. exact (extTy_not_tySem tag dat ha).
  - intros lvl P hP.
    destruct (pi_sem_inv hP v) as [PA [Q [hPA [hQ back]]]].
    apply back. intros a ha.
    assert (hba : BaseElem U False N A a).
    { left. right. exists lvl, PA. exact (conj hPA ha). }
    destruct (hFtot a hba) as [B hFB]. destruct (hvtot a hba) as [y hvy].
    exists y. split; [exact hvy |]. exact (IH a B y hba hFB hvy lvl (Q a) (hQ a B ha hFB)).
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
      { refine (tySemEff_pi (F := TFork TLeaf tEmpty) (Q := fun _ y => EvalsTo tEmpty y tTrue)
          tUnit_tySem (fun a _ => ex_intro _ tEmpty (evals_K tEmpty a)) _).
        intros a B _ he. rewrite (evalsTo_det _ _ _ _ he (evals_K tEmpty a)). exact tEmpty_tySem. }
      pose proof (proj1 (bridge (S N) 0 _ _ hTy v) hlo) as hf.
      destruct (hf TLeaf (is_leaf_l1 TLeaf)) as [y [_ hy]].
      exact (K_eval_false_absurd hy).
    + destruct (hU_ext _ v hu) as [tag [dat he]]. exact (extTy_ne_pi tag dat _ _ (eq_sym he)).
    + exact (tFn_unit_empty_ne_lem P he).
  - destruct (tPi_inj heq) as [h1 _]. subst A.
    destruct hA as [tag [dat he]]. exact (extTy_not_pred tag dat (eq_ind _ SmallType tUnit_isPred _ he)).
  - destruct (tPi_inj heq) as [h1 h2]. subst A F.
    assert (hu : BaseElem U allowLem N tUnit TLeaf).
    { left. right. exists 0, (fun a => EvalsTo tUnit a tTrue).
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
    + pose proof (proj1 (bridge (S N) 0 _ _ (tEq_tySem _ _) v) hlo) as e.
      destruct (tEq_eval_true_inv e) as [_ bad]. discriminate bad.
    + destruct (hU_ext _ v hu) as [tag [dat he]]. exact (extTy_ne_eq tag dat _ _ (eq_sym he)).
    + exact (eq_ne_pi he).
  - exact (eq_ne_pi (eq_sym heq)).
  - exact (eq_ne_pi (eq_sym heq)).
Qed.

Definition extFacts (env : Tree) := (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m (pair_snd_m env))))).
Lemma extFacts_push env l : extFacts (pushFact env l) = TFork l (extFacts env).
Proof. reflexivity. Qed.

Record ExtEnvSat (U : Tree -> Tree -> Prop) (allowLem : Prop) (rho : list Tree) (N : nat) (env : Tree) : Prop := mkExtEnvSat {
  ees_all : forall n, EnvSat rho n env;
  ees_univ : forall u U_v, env_has_pair_m (extFacts env) (TStem TLeaf) u U_v = TLeaf ->
      exists tU TU, symAt rho u = Some tU /\ Den rho U_v TU /\ U TU tU;
  ees_abs  : forall u x, env_has_pair_m (extFacts env) (TStem N1) u x = TLeaf ->
      exists tu tx, symAt rho u = Some tu /\ symAt rho x = Some tx /\ BaseElem U allowLem N tx tu;
  ees_u_in : forall u U_v, env_lookup_tagged_m (extFacts env) (TStem TLeaf) u = TStem U_v ->
      exists tU TU, symAt rho u = Some tU /\ Den rho U_v TU /\ U TU tU
}.

Definition ees_core U L rho N env (he : ExtEnvSat U L rho N env) := ees_all _ _ _ _ _ he N.

Lemma extEnvSat_nil {U allowLem rho N} : ExtEnvSat U allowLem rho N t_empty_env.
Proof.
  refine (mkExtEnvSat _ _ _ _ _ (fun _ => ESEmpty) _ _ _); intros u v h; cbn [extFacts t_empty_env pair_snd_m triT] in h;
    first [rewrite env_has_pair_nil in h | rewrite env_lookup_tagged_nil in h]; discriminate h.
Qed.

Lemma extEnvSat_ext {U allowLem rho rho' N env} (he : Ext rho rho') (hE : ExtEnvSat U allowLem rho N env) :
  ExtEnvSat U allowLem rho' N env.
Proof.
  refine (mkExtEnvSat _ _ _ _ _ (fun n => envSat_ext he (ees_all _ _ _ _ _ hE n)) _ _ _).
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
  ExtEnvSat U allowLem rho N (pushFact env (TFork (TStem TLeaf) (TFork u U_v))).
Proof.
  refine (mkExtEnvSat _ _ _ _ _ (fun n => envSat_push_facts (ees_all _ _ _ _ _ hE n) (LSForeign _ _ _ _)) _ _ _).
  - intros u' U_v' hp.
    rewrite extFacts_push in hp.
    rewrite env_has_pair_cons_fork, tree_eq_refl in hp. cbn [selT] in hp.
    sel_hyp hp heq htl.
    + destruct (and_inv heq) as [e1 e2].
      rewrite (tree_eq_inv _ _ e1) in hu. rewrite (tree_eq_inv _ _ e2) in hUv.
      exists tU, TU. exact (conj hu (conj hUv hU)).
    + exact (ees_univ _ _ _ _ _ hE u' U_v' htl).
  - intros u' x' hp.
    rewrite extFacts_push in hp.
    rewrite env_has_pair_cons_fork in hp.
    cbn [tree_eq_m selT] in hp.
    exact (ees_abs _ _ _ _ _ hE u' x' hp).
  - intros u' U_v' hp.
    rewrite extFacts_push in hp.
    rewrite env_lookup_tagged_cons_fork, tree_eq_refl in hp. cbn [selT] in hp.
    sel_hyp hp heq hst.
    + rewrite (tree_eq_inv _ _ heq) in hu. injection hst as ->.
      exists tU, TU. exact (conj hu (conj hUv hU)).
    + exact (ees_u_in _ _ _ _ _ hE u' U_v' hst).
Qed.

Lemma extEnvSat_cons_abs {U allowLem rho N env u x tu tx}
  (hE : ExtEnvSat U allowLem rho N env)
  (hu : symAt rho u = Some tu) (hx : symAt rho x = Some tx) (hb : BaseElem U allowLem N tx tu) :
  ExtEnvSat U allowLem rho N (pushFact env (TFork (TStem N1) (TFork u x))).
Proof.
  refine (mkExtEnvSat _ _ _ _ _ (fun n => envSat_push_facts (ees_all _ _ _ _ _ hE n) (LSForeign _ _ _ _)) _ _ _).
  - intros u' U_v' hp.
    rewrite extFacts_push in hp.
    rewrite env_has_pair_cons_fork in hp.
    cbn [tree_eq_m selT] in hp.
    exact (ees_univ _ _ _ _ _ hE u' U_v' hp).
  - intros u' x' hp.
    rewrite extFacts_push in hp.
    rewrite env_has_pair_cons_fork, tree_eq_refl in hp. cbn [selT] in hp.
    sel_hyp hp heq htl.
    + destruct (and_inv heq) as [e1 e2].
      rewrite (tree_eq_inv _ _ e1) in hu. rewrite (tree_eq_inv _ _ e2) in hx.
      exists tu, tx. exact (conj hu (conj hx hb)).
    + exact (ees_abs _ _ _ _ _ hE u' x' htl).
  - intros u' U_v' hp.
    rewrite extFacts_push in hp.
    rewrite env_lookup_tagged_cons_fork in hp.
    cbn [tree_eq_m selT] in hp.
    exact (ees_u_in _ _ _ _ _ hE u' U_v' hp).
Qed.

Strategy 0 [eval_mach_m m_steps_env_go_m resolve_head_m].
Lemma ctor_sound {rho tv T a b A B ctor mid out}
    (ht : Den rho tv T) (ha : Den rho a A) (hb : Den rho b B)
    (l : EvalsTo ctor A mid) (r : EvalsTo mid B out)
    (run : run_ctor_m ctor a b = TStem tv) : T = out.
Proof.
  destruct (eval_mach_sim (v := tv) (steps := natToTree 512) (n := 0) ESEmpty
    (sim_den (DMRun _ (DConc _ ctor) ha (DSTo _ hb (DSNil _)))) run) as [R [hr hR]].
  assert (tail : Reaches (mDeliver mid (FTo B :: nil)) out) by (destruct mid; exact r).
  pose proof (reaches_of_evalsTo ctor A _ (FTo B :: nil) out l tail) as actual.
  exact (eq_trans (den_det ht hR) (mAdvance_det _ _ _ hr actual)).
Qed.

Strategy opaque [eval_mach_m m_steps_env_go_m resolve_head_m inspect_ty_m].
Lemma core_family_sound {rho env tv p T tag} {mid : Tree -> Tree} {ty : Tree -> Tree -> Tree}
    (l : forall A, EvalsTo (selT (is_leaf_m tag) t_Pi t_W) A (mid A))
    (r : forall A B, EvalsTo (mid A) B (ty A B))
    (h : core_family_m (TFork env (lenT rho)) tag tv = TStem p) (ht : Den rho tv T) :
    exists a b A B, p = TFork a b /\ T = ty A B /\ Den rho a A /\ Den rho b B.
Proof.
  unfold core_family_m in h. sel_hyp_ h h1; [|discriminate].
  sel_hyp h1 test out; [|discriminate].
  destruct (and_inv test) as [wa test1]. destruct (and_inv test1) as [wb eq].
  destruct (v_wf_den (rho := rho) wa) as [A ha]. destruct (v_wf_den (rho := rho) wb) as [B hb].
  apply tree_eq_inv in eq. injection out as <-.
  do 4 eexists. split; [reflexivity|]. exact (conj (ctor_sound ht ha hb (l A) (r A B) eq) (conj ha hb)).
Qed.

Lemma decode_sound {rho env tv T p}
    (h : ext_decode_m (TFork env (lenT rho)) tv = TStem p) (ht : Den rho tv T) :
    exists r d, p = TFork r d /\ ((r = TLeaf /\ exists k, T = tUniv k) \/
      exists i x, r = natToTree (S i) /\ Den rho d x /\ T = ext_ty_c2 r x).
Proof.
  unfold ext_decode_m in h. sel_hyp_ h h1; [|discriminate].
  sel_hyp h1 core h2.
  - destruct (and_inv (proj2 (and_inv (proj2 (and_inv core))))) as [nat eq].
    destruct (Nat_inv _ nat) as [k hk]. apply tree_eq_inv in eq. rewrite hk in eq. rewrite eq in ht.
    injection h2 as <-. do 2 eexists. split; [reflexivity|]. left. split; [reflexivity|].
    exists k. exact (den_conc_inv ht).
  - sel_hyp h2 test out; [|discriminate].
    destruct (and_inv (proj2 (and_inv (proj2 (and_inv test))))) as [nat rest].
    destruct (and_inv rest) as [nz check]. destruct (and_inv check) as [wf eq].
    destruct (Nat_inv _ nat) as [[|i] hi]; [exfalso; apply (not_inv nz); rewrite hi; reflexivity|].
    destruct (v_wf_den (rho := rho) wf) as [x hx]. apply tree_eq_inv in eq.
    injection out as <-. do 2 eexists. split; [reflexivity|]. right. exists i,x.
    split; [exact hi|]. split; [exact hx|].
    exact (ctor_sound ht (DConc _ _) hx (ext_ty_l1 _) (ext_ty_l2 _ x) eq).
Qed.

Lemma extCode_pos tag : natToTree (extCode tag) <> TLeaf.
Proof. do 12 (destruct tag as [|tag]; [discriminate|]). discriminate. Qed.

Lemma decode_tag {rho env tv T tag p} (h : ext_decode_m (TFork env (lenT rho)) tv = TStem p)
    (code : pair_fst_m p = natToTree (extCode tag)) (ht : Den rho tv T) :
    exists x, Den rho (pair_snd_m p) x /\ T = tExtTy tag x.
Proof.
  destruct (decode_sound h ht) as [r [d [-> [[-> _]|[i [x [_ [hx eq]]]]]]]].
  - exfalso. apply (extCode_pos tag). symmetry. exact code.
  - cbn_p_in code. rewrite code in eq. exists x. exact (conj hx eq).
Qed.

Lemma ext_ty_dat_sound {rho env tag tv T datv}
    (h : ext_ty_dat_m (TFork env (lenT rho)) (natToTree (extCode tag)) tv = TStem datv)
    (ht : Den rho tv T) : exists d, Den rho datv d /\ T = tExtTy tag d.
Proof.
  unfold ext_ty_dat_m in h. sel_hyp h hit h1; [|discriminate].
  destruct (is_stem_inv hit) as [p e]. rewrite e in h1.
  sel_hyp h1 code out; [|discriminate]. injection out as <-.
  exact (decode_tag e (tree_eq_inv _ _ code) ht).
Qed.

Inductive Ranked : Tree -> Tree -> Prop :=
  | rank_core (k : nat) : Ranked (natToTree 0) (tUniv k)
  | rank_sup : Ranked (natToTree 1) tSuperUniv
  | rank_mahlo : Ranked (natToTree 2) tMahlo
  | rank_pi3 : Ranked (natToTree 3) tPi3Univ
  | rank_iprop : Ranked (natToTree 4) tIProp
  | rank_set (k : nat) : Ranked (natToTree 5) (tSetUniv k)
  | rank_groth (X : Tree) : Ranked (natToTree 6) (tGrothUniv X)
  | rank_big : Ranked (natToTree 7) tBigMahlo
  | rank_meas : Ranked (natToTree 8) tMeasUniv
  | rank_woodin : Ranked (natToTree 9) tWoodinUniv
  | rank_vopenka : Ranked (natToTree 10) tVopenkaUniv.

Lemma rank_sound {rho env tv T r}
    (h : ext_rank_m (ext_decode_m (TFork env (lenT rho)) tv) = TStem r)
    (ht : Den rho tv T) : Ranked r T.
Proof.
  unfold ext_rank_m in h. sel_hyp h hit h1; [|discriminate].
  destruct (is_stem_inv hit) as [p e].
  destruct (decode_sound e ht) as [i [d [-> view]]]. rewrite e in h1. cbn_p_in h1.
  destruct view as [[-> [k ->]]|[j [x [-> [hx ->]]]]].
  - change (TStem TLeaf = TStem r) in h1. injection h1 as <-. apply rank_core.
  - sel_hyp h1 set h2.
    + sel_hyp h2 valid out; [|discriminate]. apply (f_equal pair_fst_m) in out. cbn_p_in out. subst r.
      apply tree_eq_inv in set. rewrite set.
      destruct (and_inv valid) as [box nat]. destruct (is_stem_inv box) as [v ->].
      cbn_p_in nat. destruct (Nat_inv _ nat) as [k ->]. rewrite (den_conc_inv hx). apply rank_set.
    + sel_hyp h2 valid out; [|discriminate]. apply (f_equal pair_fst_m) in out. cbn_p_in out. subst r.
      destruct (or_inv valid) as [zero|rest]; [discriminate|].
      destruct (or_inv rest) as [groth|both].
      * rewrite (tree_eq_inv _ _ groth). apply rank_groth.
      * destruct (and_inv both) as [lt unit]. apply tree_eq_inv in unit. subst d.
        rewrite (den_conc_inv hx).
        destruct j as [|j]; [apply rank_sup|]. destruct j as [|j]; [apply rank_mahlo|].
        destruct j as [|j]; [apply rank_pi3|]. destruct j as [|j]; [apply rank_iprop|].
        destruct j as [|j]; [exact (rank_set 0)|]. destruct j as [|j]; [exact (rank_groth TLeaf)|].
        destruct j as [|j]; [apply rank_big|]. destruct j as [|j]; [apply rank_meas|].
        destruct j as [|j]; [apply rank_woodin|]. destruct j as [|j]; [apply rank_vopenka|].
        discriminate lt.
Qed.

Lemma rank_ext {r T} (h : Ranked r T) (ne : r <> TLeaf) :
  exists tag dat, T = tExtTy tag dat.
Proof. destruct h; [exfalso; exact (ne eq_refl) | ..]; eexists; eexists; reflexivity. Qed.

Definition Below (limit : nat) (T : Tree) :=
  exists r, Ranked r T /\ r <> natToTree 6 /\ nat_le_m r (natToTree limit) = TLeaf.

Lemma lower_sound {rho n env tv T limit} (hE : EnvSat rho n env)
  (h : is_lower_univ_m (TFork env (lenT rho)) (natToTree limit) tv = TLeaf) (hT : Den rho tv T) :
  Below limit T.
Proof.
  unfold is_lower_univ_m in h. destruct (and_inv h) as [hs h1].
  destruct (is_stem_inv hs) as [r hr]. rewrite hr in h1. cbn_p_in h1.
  destruct (and_inv h1) as [hne le].
  exists r. split; [exact (rank_sound hr hT) | split; [|exact le]].
  intro eq. subst r. exact (not_inv hne (tree_eq_refl _)).
Qed.

Ltac lower_cases :=
  intros [r [hr [ne le]]]; destruct hr;
  first [exfalso; exact (ne eq_refl) | discriminate le |
    repeat first [right; reflexivity | right; eexists; reflexivity | eexists; reflexivity | left]].

Lemma below_1 {T} : Below 1 T -> IsLowerPredic T.
Proof. lower_cases. Qed.
Lemma below_2 {T} : Below 2 T -> IsUptoMahlo T.
Proof. lower_cases. Qed.
Lemma below_4 {T} : Below 4 T -> IsUptoIProp T.
Proof. lower_cases. Qed.
Lemma below_5 {T} : Below 5 T -> IsUptoSet T.
Proof. lower_cases. Qed.
Lemma below_6 {T} : Below 6 T -> IsUptoSet T.
Proof. lower_cases. Qed.
Lemma below_7 {T} : Below 7 T -> IsUptoBigMahlo T.
Proof. lower_cases. Qed.
Lemma below_8 {T} : Below 8 T -> IsUptoMeas T.
Proof. lower_cases. Qed.
Lemma below_9 {T} : Below 9 T -> IsUptoWoodin T.
Proof. lower_cases. Qed.

Strategy opaque [ext_ty_dat_m ext_decode_m ext_rank_m is_lower_univ_m].

Strategy 0 [env_has_pair_m env_lookup_tagged_m].
Definition Preserves (env out : Tree) :=
  forall P : Tree -> Prop, P (extFacts env) ->
    (forall xs tag body, P xs -> P (TFork (TFork (TFork TLeaf tag) body) xs)) -> P (extFacts out).

Lemma preserves_subst env key value : Preserves env (try_subst_m env key value).
Proof.
  intros P base _. unfold try_subst_m.
  repeat first [exact base | refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _))].
Qed.

Lemma preserves_equation env a b : Preserves env (assume_eq_m env a b).
Proof.
  intros P base push. unfold assume_eq_m.
  refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _)); [exact base|].
  refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _)); [exact base|].
  refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _)).
  all: refine (preserves_subst _ _ _ P _ push); exact base.
Qed.

Lemma preserves_eq env a b : Preserves env (assume_eq_pair_m env a b).
Proof.
  intros P base push. unfold assume_eq_pair_m.
  refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _)).
  - exact (preserves_equation _ _ _ P (preserves_equation _ _ _ P base push) push).
  - exact (preserves_equation _ _ _ P base push).
Qed.

Lemma preserves_fact env tag a b : Preserves env (Ty_fact_m env tag a b).
Proof.
  intros P base push. unfold Ty_fact_m.
  repeat first [exact base | exact (push _ _ _ base) | refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _))].
Qed.

Lemma preserves_result env r : Preserves env (Ty_result_m env r).
Proof.
  intros P base push. unfold Ty_result_m.
  refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _)).
  - refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _)).
    + exact (preserves_fact _ _ _ _ P base push).
    + exact (push _ _ _ (preserves_fact _ _ _ _ P base push)).
  - refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _)); exact base.
Qed.

Lemma preserves_base env tv v u : Preserves env (Ty_assume_base_m (TFork env u) tv v).
Proof.
  intros P base push.
  pose (e := pushFact env (TFork (natToTree 8) (TFork v (resolved env tv)))).
  assert (typed : P (extFacts e)) by exact (push _ _ _ base).
  unfold Ty_assume_base_m.
  refine (selT_ind (P := fun x => P (extFacts x)) (fun _ => _) (fun _ => _)).
  - exact typed.
  - refine (selT_ind (P := fun x => P (extFacts x)) (fun _ => _) (fun _ => _)); [exact (preserves_result e _ P typed push)|].
    refine (selT_ind (P := fun x => P (extFacts x)) (fun _ => _) (fun _ => _)); [exact (preserves_eq e _ _ P typed push)|].
    refine (selT_ind (P := fun x => P (extFacts x)) (fun _ => _) (fun _ => _)); exact typed.
Qed.

Lemma keep_invert env i steps m tail : Preserves env (Ops_invert_base_m steps (TFork env i) m tail).
Proof.
  revert env m tail. induction steps as [|s ih|l _ s ih]; intros env m tail P base push;
    cbn [Ops_invert_base_m]; refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _)).
  all: try refine (ih _ _ _ P _ push).
  all: refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _));
    first [exact base | exact (preserves_base _ _ _ _ P base push) | exact (preserves_result _ _ P base push) | idtac].
  all: repeat first [exact base | exact (preserves_eq _ _ _ P base push)
       | exact (preserves_base _ _ _ _ P base push)
       | refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _))].
Qed.

Lemma keep_decompose {env i steps f v go goM}
    (learn : forall p, Preserves env (goM p)) :
    Preserves env (Ops_decompose_m go goM (TFork env i) steps f v).
Proof.
  intros P base push. unfold Ops_decompose_m.
  exact (selT_ind (P := fun e => P (extFacts e)) (fun _ => learn _ P base push)
    (fun _ => selT_ind (P := fun e => P (extFacts e)) (fun _ => base)
      (fun _ => keep_invert _ _ _ _ _ P base push))).
Qed.

Lemma keep_sequence fuel env i steps parts :
    Preserves env (Ops_learn_sequence_base_m fuel (TFork env i) steps parts).
Proof.
  revert env parts. induction fuel as [|s ih|l _ s ih]; intros env parts P base push;
    pose (f := pair_fst_m parts); pose (v := pair_fst_m (pair_snd_m parts));
    pose (e := Ty_assume_base_m (TFork env i) f v);
    pose proof (preserves_base env f v i P base push) as head;
    cbn [Ops_learn_sequence_base_m].
  1: exact (keep_invert _ _ _ _ _ P head push).
  all: pose proof (keep_decompose (go := Ops_learn_sequence_base_c3 s (TFork e i) steps)
      (goM := Ops_learn_sequence_base_m s (TFork e i) steps)
      (i := i) (steps := steps) (f := f) (v := v) (ih e)) as nested;
    pose proof (selT_ind (c := Ops_composite_m v) (P := fun x => P (extFacts x))
      (fun _ => nested P head push) (fun _ => head)) as next;
    refine (selT_ind (P := fun e => P (extFacts e)) _ _);
    [intro; exact (ih _ _ P next push)|intro].
  all: exact (keep_invert _ _ _ _ _ P next push).
Qed.

Lemma keep_invert_step env i steps m :
    Preserves env (Ops_invert_step_m (TFork env i) steps m).
Proof.
  intros P base push. unfold Ops_invert_step_m.
  exact (selT_ind (P := fun e => P (extFacts e))
    (fun _ => keep_sequence _ _ _ _ _ P base push)
    (fun _ => keep_invert _ _ _ _ _ P base push)).
Qed.

Lemma keep_split facts env i u :
    Preserves env (Ops_split_facts_m facts (TFork env i) u).
Proof.
  revert env. induction facts as [|c ih|l _ rest ih]; intros env P base push; try exact base.
  cbn [Ops_split_facts_m pair_fst_m pair_snd_m triT].
  refine (ih _ P _ push).
  refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => base)).
  exact (keep_decompose (keep_sequence (natToTree 8) _ _ (natToTree 512)) P base push).
Qed.

Lemma keep_after_subst {env next i} (keep : Preserves env next) :
    Preserves env (Ops_after_subst_m (TFork env i) next).
Proof.
  intros P base push. pose proof (keep P base push) as he.
  unfold Ops_after_subst_m.
  exact (selT_ind (P := fun e => P (extFacts e)) (fun _ => he)
    (fun _ => keep_split _ _ _ _ P he push)).
Qed.

Lemma preserves_assume env tv v u : Preserves env (Ty_assume_val_m (TFork env u) tv v).
Proof. exact (keep_after_subst (preserves_base _ _ _ _)). Qed.

Lemma ees_replace {U L rho N env e} (h : ExtEnvSat U L rho N env)
    (sat : forall n, EnvSat rho n e) (keep : Preserves env e) : ExtEnvSat U L rho N e.
Proof.
  assert (hp : forall s a b, env_has_pair_m (extFacts e) (TStem s) a b =
    env_has_pair_m (extFacts env) (TStem s) a b).
  { intros s a b. exact (keep (fun xs => env_has_pair_m xs (TStem s) a b =
      env_has_pair_m (extFacts env) (TStem s) a b) eq_refl (fun _ _ _ p => p)). }
  assert (ht : forall s a, env_lookup_tagged_m (extFacts e) (TStem s) a =
    env_lookup_tagged_m (extFacts env) (TStem s) a).
  { intros s a. exact (keep (fun xs => env_lookup_tagged_m xs (TStem s) a =
      env_lookup_tagged_m (extFacts env) (TStem s) a) eq_refl (fun _ _ _ p => p)). }
  refine (mkExtEnvSat _ _ _ _ _ sat _ _ _); intros a b.
  - rewrite hp. exact (ees_univ _ _ _ _ _ h a b).
  - rewrite hp. exact (ees_abs _ _ _ _ _ h a b).
  - rewrite ht. exact (ees_u_in _ _ _ _ _ h a b).
Qed.

Lemma ext_assume_sound {U L rho N env tv a T}
    (only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat)
    (he : ExtEnvSat U L rho N env) (htv : Den rho tv T) (dom : CoreElem T a \/ U T a) :
    ExtEnvSat U L (rho ++ a :: nil) N (ext_assume_m env tv (lenT rho)).
Proof.
  pose proof (ext_app rho (a :: nil)) as extend.
  pose proof (extEnvSat_ext extend he) as ex. pose proof (ees_core _ _ _ _ _ he) as core.
  pose proof (symAt_len rho a nil) as hu.
  unfold ext_assume_m. sel_goal_ ; [exact ex|].
  pose proof (resolve_env_sound core htv) as ht.
  change (Den rho (resolve_head_m (pair_fst_m (pair_snd_m env)) tv) T) in ht.
  remember (resolve_head_m (pair_fst_m (pair_snd_m env)) tv) as v in ht |- *.
  sel_goal sym.
  { destruct (v_is_sym_inv (proj1 (and_inv sym))) as [x ->].
    refine (extEnvSat_cons_abs ex hu (den_sym_inv (den_ext extend ht)) _).
    destruct dom as [c|mem]; [left;right|right;left]; assumption. }
  sel_goal hit.
  { destruct dom as [[j [P [ty _]]]|mem].
    - destruct (and_inv hit) as [hs hn]. destruct (is_stem_inv hs) as [r hr].
      rewrite hr in hn.
      assert (nz : r <> TLeaf) by (intros ->; discriminate hn).
      destruct (rank_ext (rank_sound hr ht) nz) as [tag [dat ->]].
      exfalso. exact (extTy_not_tySem tag dat ty).
    - exact (extEnvSat_cons_univ ex hu (den_ext extend ht) mem). }
  refine (selT_ind (P := ExtEnvSat U L (rho ++ a :: nil) N) (fun good => _) (fun _ => _)).
  - destruct dom as [[j [P [ty p]]] | mem].
    + exact (ees_replace ex (fun n => Ty_assume_sound (ees_all _ _ _ _ _ he (S n)) ht (proj2 (bridge (S n) j T P ty a) p))
        (preserves_assume _ _ _ _)).
    + destruct (only T a mem) as [tag [d ->]]. exfalso.
      destruct (or_inv good) as [dec | tests].
      * exact (extTy_not_tySem tag d (decides_sound core ht dec)).
      * destruct (or_inv tests) as [known | forms].
        -- destruct (is_stem_inv known) as [dv eq].
           destruct (lookup_tagged_sat (es_facts _ _ _ core) eq) as [l [hl [code [key _]]]].
           destruct (layer_inv7 hl code) as [k [X [i [-> [dt [P ty]]]]]].
           cbn_p_in key. rewrite key in dt. rewrite (den_det dt ht) in ty. exact (extTy_not_tySem tag d ty).
        -- destruct (or_inv forms) as [pi | w].
           ++ destruct (is_stem_inv pi) as [dv eq].
              destruct (core_family_sound (tag := TLeaf) Pi_l1 Pi_l2 eq ht) as [va [vb [A [B [_ [e _]]]]]].
              exact (extTy_ne_pi tag d _ _ e).
           ++ destruct (is_stem_inv w) as [dv eq].
              destruct (core_family_sound (tag := N2) W_l1 W_l2 eq ht) as [va [vb [A [B [_ [e _]]]]]].
              exact (extTy_ne_w tag d _ _ e).
  - exact ex.
Qed.

(* An extra final frame is invisible until its operand returns. *)
Fixpoint snocFrame (fr s : Tree) : Tree :=
  match s with
  | TLeaf => TFork fr TLeaf
  | TStem t => TFork t (snocFrame fr t)
  | TFork f t => TFork f (snocFrame fr t)
  end.

Definition attachFrame (fr m : Tree) : Tree :=
  match m with
  | TFork TLeaf v => m_deliver_go_m (TFork fr TLeaf) tFalse v
  | TFork tag (TFork f (TFork x s)) => TFork tag (TFork f (TFork x (snocFrame fr s)))
  | _ => m
  end.

Lemma attach_sel fr c a b :
    attachFrame fr (selT c a b) = selT c (attachFrame fr a) (attachFrame fr b).
Proof. destruct c; reflexivity. Qed.

Lemma deliver_snoc fr s v :
    attachFrame fr (m_deliver_go_m s tFalse v) = m_deliver_go_m (snocFrame fr s) tFalse v.
Proof.
  revert v. induction s as [|s ih|f _ s ih]; intro v; [reflexivity| |];
    cbn [snocFrame m_deliver_go_m]; rewrite !attach_sel, ih; reflexivity.
Qed.

Lemma core_snoc fr f x s :
    attachFrame fr (m_step_core_go_m tFalse f x s) = m_step_core_go_m tFalse f x (snocFrame fr s).
Proof. unfold m_step_core_go_m. rewrite !attach_sel, !deliver_snoc. reflexivity. Qed.

Strategy 0 [m_step_env_m].
Lemma step_snoc env fr f x s :
    attachFrame fr (m_step_env_m env tFalse (TFork N1 (TFork f (TFork x s)))) =
      m_step_env_m env tFalse (TFork N1 (TFork f (TFork x (snocFrame fr s)))).
Proof. unfold m_step_env_m. cbn_p. rewrite !attach_sel, !deliver_snoc, core_snoc. reflexivity. Qed.
Strategy opaque [m_step_env_m].

(* An extension may see only the original type application. A suspended
   operand carries a continuation valid in every larger interpretation. *)
Inductive Before : list Tree -> Tree -> Machine -> Machine -> Prop :=
  | BCall {rho tv vv T x mt mv} : Den rho tv T -> Den rho vv x -> Reaches mt T -> Reaches mv x ->
      Before rho (TFork N1 (TFork tv (TFork vv TLeaf))) mt mv
  | BWait {rho fr m M mt mv} : Sim rho m M ->
      (forall sigma v x, Ext rho sigma -> Den sigma v x -> Reaches M x ->
        Before sigma (m_deliver_go_m (TFork fr TLeaf) tFalse v) mt mv) ->
      Before rho (attachFrame fr m) mt mv.

Lemma before_ext {rho sigma m mt mv} (ex : Ext rho sigma) (h : Before rho m mt mv) :
    Before sigma m mt mv.
Proof.
  destruct h as [rho tv vv T x mt mv ht hv rt rv|rho fr m M mt mv sm cont].
  - exact (BCall (den_ext ex ht) (den_ext ex hv) rt rv).
  - exact (BWait (fr := fr) (sim_ext ex sm) (fun tau v x e => cont tau v x (ext_trans ex e))).
Qed.

Lemma before_resume {rho m mt mv} (h : Before rho m mt mv) :
    Before rho (m_resume_m m) mt mv.
Proof.
  induction h as [rho tv vv T x mt mv ht hv rt rv|rho fr m M mt mv sm cont ih].
  - exact (BCall ht hv rt rv).
  - destruct sm as [cur [hd hr]]. destruct hd as [v t hv|f x s F X fs hf hx hs|f x s F X fs hf hx hs].
    + exact (ih _ _ _ (ext_refl _) hv (hr _ (reaches_done _))).
    + exact (BWait (fr := fr) (ex_intro _ _ (conj (DMRun _ hf hx hs) hr)) cont).
    + exact (BWait (fr := fr) (ex_intro _ _ (conj (DMRun _ hf hx hs) hr)) cont).
Qed.

Lemma before_step {rho n env m mt mv} (he : EnvSat rho n env) (h : Before rho m mt mv)
    (run : tree_eq_m (pair_fst_m m) N1 = TLeaf)
    (ne : is_leaf_m (pair_snd_m (pair_snd_m (pair_snd_m m))) <> TLeaf) :
    Before rho (m_step_env_m env tFalse m) mt mv.
Proof.
  revert he run ne. induction h as [rho tv vv T x mt mv ht hv rt rv|rho fr m M mt mv sm cont ih];
    intros he run ne.
  - exfalso. apply ne. reflexivity.
  - destruct sm as [cur [hd hr]]. destruct hd as [v t hv|f x s F X fs hf hx hs|].
    + exact (ih _ _ _ (ext_refl _) hv (hr _ (reaches_done _)) he run ne).
    + cbn [attachFrame]. rewrite <- step_snoc.
      refine (BWait (m_step_env_sim he _) cont).
      exists (MRun F X fs). exact (conj (DMRun _ hf hx hs) hr).
    + discriminate run.
Qed.

Strategy 0 [to_call_m].
Lemma before_advance {rho n env m mt mv} (he : EnvSat rho n env) (steps : Tree)
    (h : Before rho m mt mv) : Before rho (to_call_m steps env m) mt mv.
Proof.
  revert m h. induction steps as [|s ih|l _ s ih]; intros m h; cbn [to_call_m].
  - exact (before_resume h).
  - sel_goal test; [|exact (before_resume h)]. destruct (and_inv test) as [run ne].
    exact (ih _ (before_step he h run (not_inv ne))).
  - sel_goal test; [|exact (before_resume h)]. destruct (and_inv test) as [run ne].
    exact (ih _ (before_step he h run (not_inv ne))).
Qed.
Strategy opaque [to_call_m].

Lemma before_at_call {rho m mt mv} (h : Before rho m mt mv)
    (run : valid_goal_m m = TLeaf) (empty : is_leaf_m (pair_snd_m (pair_snd_m (pair_snd_m m))) = TLeaf) :
    exists T x, Reaches mt T /\ Den rho (pair_fst_m (pair_snd_m m)) T /\
      Reaches mv x /\ Den rho (pair_fst_m (pair_snd_m (pair_snd_m m))) x.
Proof.
  revert run empty. induction h as [rho tv vv T x mt mv ht hv rt rv|rho fr m M mt mv sm cont ih];
    intros run empty.
  - exists T,x. exact (conj rt (conj ht (conj rv hv))).
  - destruct sm as [cur [hd hr]]. destruct hd as [v t hv|f x s F X fs hf hx hs|].
    + exact (ih _ _ _ (ext_refl _) hv (hr _ (reaches_done _)) run empty).
    + destruct s; discriminate empty.
    + discriminate run.
Qed.

Lemma call_at_sound {rho n env m mt mv steps p} (he : EnvSat rho n env)
    (h : Before rho m mt mv) (test : call_at_m steps env m = TStem p) :
    exists tv vv T x, p = TFork tv vv /\ Reaches mt T /\ Den rho tv T /\ Reaches mv x /\ Den rho vv x.
Proof.
  unfold call_at_m in test. sel_hyp test run h1; [|discriminate].
  sel_hyp h1 empty e; [|discriminate].
  destruct (before_at_call (before_advance he steps h) run empty) as [T [x [rt [ht [rv hv]]]]].
  injection e as <-. do 4 eexists. split; [reflexivity|].
  exact (conj rt (conj (resolve_env_sound he ht) (conj rv (resolve_env_sound he hv)))).
Qed.

Definition CoreCall (rho : list Tree) (m : Tree) (mt mv : Machine) :=
  forall n, GoalResult n rho (TFork TLeaf m) ->
    exists T v, Reaches mt T /\ Reaches mv v /\ BLo (S n) T v.

Lemma core_call_ext {rho sigma m mt mv} (ex : Ext rho sigma) (h : CoreCall rho m mt mv) :
    CoreCall sigma m mt mv.
Proof. exact (fun n ok => h n (GoalResult_weaken ex (le_n n) ok)). Qed.

Lemma core_call_advance {rho n env m mt mv} (he : EnvSat rho n env) (steps : Tree)
    (h : CoreCall rho m mt mv) : CoreCall rho (to_call_m steps env m) mt mv.
Proof. exact (fun j ok => h j (fun M sm => ok M (to_call_sim he steps sm))). Qed.


Definition ExtGoalOk (U : Tree -> Tree -> Prop) (allowLem : Prop) (N : nat) (rho : list Tree) (env goal : Tree) : Prop :=
  forall M_T M_v,
    ExtEnvSat U allowLem rho N env ->
    CoreCall rho goal M_T M_v -> Before rho goal M_T M_v ->
    exists T t, Reaches M_T T /\ Reaches M_v t /\ ExtElem U allowLem N T t.

Lemma ext_call {U L N rho env tv vv T x}
    (h : ExtGoalOk U L N rho env (pair_snd_m (goal_call_m tv vv)))
    (he : ExtEnvSat U L rho N env) (ht : Den rho tv T) (hv : Den rho vv x) :
    ExtElem U L N T x.
Proof.
  assert (core : CoreCall rho (pair_snd_m (goal_call_m tv vv)) (MDone T) (MDone x)).
  { intros n good. exists T,x. exact (conj (reaches_done _) (conj (reaches_done _) (goal_call_sound good ht hv))). }
  destruct (h _ _ he core (BCall ht hv (reaches_done _) (reaches_done _))) as [T' [x' [rt [rx ok]]]].
  rewrite (mAdvance_det _ _ _ rt (reaches_done T)), (mAdvance_det _ _ _ rx (reaches_done x)) in ok.
  exact ok.
Qed.

Lemma ext_result {U L N rho env tv fn arg T f x}
    (h : ExtGoalOk U L N rho env (pair_snd_m (goal_result_m tv fn arg)))
    (he : ExtEnvSat U L rho N env) (ht : Den rho tv T) (hf : Den rho fn f) (hx : Den rho arg x) :
    exists y, EvalsTo f x y /\ ExtElem U L N T y.
Proof.
  assert (core : CoreCall rho (pair_snd_m (goal_result_m tv fn arg)) (MDone T) (MRun f x nil)).
  { intros n good. destruct (goal_result_sound good ht hf hx) as [y [ey ok]].
    exists T,y. exact (conj (reaches_done _) (conj ey ok)). }
  destruct (h _ _ he core (BWait (fr := TFork N1 tv) (sim_den (DMRun _ hf hx (DSNil _)))
    (fun _ _ _ ex hy ey => BCall (den_ext ex ht) hy (reaches_done _) ey))) as [D [y [rt [ry ok]]]].
  rewrite (mAdvance_det _ _ _ rt (reaches_done T)) in ok. exists y. exact (conj ry ok).
Qed.

Lemma ext_body {U L N rho env fam fn arg F f x}
    (h : ExtGoalOk U L N rho env (pair_snd_m (goal_body_m fam fn arg)))
    (he : ExtEnvSat U L rho N env) (hF : Den rho fam F) (hf : Den rho fn f) (hx : Den rho arg x) :
    exists D y, EvalsTo F x D /\ EvalsTo f x y /\ ExtElem U L N D y.
Proof.
  refine (h (MRun F x nil) (MRun f x nil) he (fun _ good => goal_body_sound good hF hf hx) _).
  refine (BWait (fr := TFork (TFork TLeaf N2) (TFork fam arg)) (sim_den (DMRun _ hf hx (DSNil _))) _).
  intros sigma v y ex hy ey.
  refine (BWait (fr := TFork TLeaf v) (sim_den (DMRun _ (den_ext ex hF) (den_ext ex hx) (DSNil _))) _).
  exact (fun _ _ _ e hd ed => BCall hd (den_ext e hy) ed ey).
Qed.

Definition ExtGoOk (U : Tree -> Tree -> Prop) (allowLem : Prop) (N : nat) (goM : Tree -> Tree) : Prop :=
  forall rho env goal pf,
    goM (TFork (TFork env (lenT rho)) (TFork (TFork TLeaf goal) pf)) = TLeaf ->
    ExtGoalOk U allowLem N rho env goal.

Definition ExtSoundHandler (U : Tree -> Tree -> Prop) (allowLem : Prop)
    (hM : Tree -> (Tree -> Tree) -> Tree -> Tree) : Prop :=
  forall N go goM rho env goal op k,
    proofSize (TFork (TFork TLeaf op) k) <= N ->
    ExtGoOk U allowLem N goM ->
    hM go goM (TFork (TFork env (lenT rho)) (TFork (TFork TLeaf goal) (TFork op k))) = TLeaf ->
    ExtGoalOk U allowLem N rho env goal.

Lemma eff_engine_ext_sound {U allowLem} (h : Tree) (hC1 : Tree -> (Tree -> Tree) -> Tree)
  (hM : Tree -> (Tree -> Tree) -> Tree -> Tree) (hs : ExtSoundHandler U allowLem hM) :
  forall branch N, proofSize branch <= N -> ExtGoOk U allowLem N (eff_engine_m h hC1 hM branch).
Proof.
  induction branch as [| x _ | l il r ir]; intros N bound rho env goal pf hr;
    cbn [eff_engine_m pair_fst_m pair_snd_m triT] in hr; sel_hyp hr hp hr1;
    try (intros mt mv he; exfalso; exact (env_not_pruned (ees_core _ _ _ _ _ he) hp)); try discriminate hr1.
  sel_hyp hr1 heq hr2.
  - apply tree_eq_inv in heq. subst pf.
    sel_hyp hr2 hop hh; [| discriminate hh].
    assert (shape : TFork TLeaf (pair_snd_m l) = l).
    { destruct l as [|x|[|a|a b] c]; try discriminate hop; reflexivity. }
    exact (hs N _ _ rho env goal (pair_snd_m l) r ltac:(rewrite shape; exact bound)
      (ir _ (size_r bound)) hh).
  - sel_hyp_ hr2 hh; [exact (il N (size_l bound) rho env goal pf hh) | exact (ir N (size_r bound) rho env goal pf hh)].
Qed.

Lemma check_eff_ext_m_sound {U allowLem} {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree} {T v pf : Tree}
  (hh : ExtSoundHandler U allowLem hM)
  (heq : check_eff_m h hC1 hM T v pf = TLeaf) :
  ExtElem U allowLem (proofSize pf) T v.
Proof.
  unfold check_eff_m in heq.
  exact (ext_call (eff_engine_ext_sound h hC1 hM hh pf (proofSize pf) (nat_le_refl _) nil t_empty_env
    (pair_snd_m (goal_call_m (TStem T) (TStem v))) pf heq) extEnvSat_nil (DConc nil T) (DConc nil v)).
Qed.

Lemma keep_yes env a b : Preserves env (learn_stuck_m env a b).
Proof.
  intros P base push. unfold learn_stuck_m.
  repeat first [exact base | exact (preserves_eq _ _ _ P base push) |
    refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _))].
Qed.

Lemma keep_no env a b : Preserves env (learn_negative_m env a b).
Proof.
  intros P base push. unfold learn_negative_m.
  refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _)); exact base.
Qed.

Lemma ext_hyp {U L N go goM rho env goal u P steps k}
    (ok : ExtGoOk U L N goM)
    (h : Ops_step_hyp_m go goM (TFork env (lenT rho)) (TFork TLeaf goal) u P steps k = TLeaf) :
    ExtGoalOk U L N rho env goal.
Proof.
  intros mt mv sat st sv. pose proof (ees_core _ _ _ _ _ sat) as he.
  assert (cont : forall e pf, goM (TFork (TFork (Ops_after_subst_m (TFork env (lenT rho)) e) (lenT rho)) (TFork (TFork TLeaf goal) pf)) = TLeaf ->
      (forall n, EnvSat rho n e) -> Preserves env e ->
      exists T v, Reaches mt T /\ Reaches mv v /\ ExtElem U L N T v).
  { intros e pf yes core keep. exact (ok _ _ _ _ yes _ _
      (ees_replace sat (fun n => after_subst_sound (ees_all _ _ _ _ _ sat (S n)) (core n))
        (keep_after_subst keep)) st sv). }
  unfold Ops_step_hyp_m in h. cbn_p_in h.
  destruct (and_inv h) as [has check].
  assert (source : forall n, exists x T, Den rho (TFork N2 u) x /\ Den rho P T /\ BUp (S n) T x).
  { intro n. destruct (or_inv has) as [typed|h1].
    - exact (env_has_type_sound (ees_all _ _ _ _ _ sat (S n)) typed).
    - destruct (or_inv h1) as [typed|pred].
      + destruct (env_has_type_sound (ees_all _ _ _ _ _ sat (S n)) typed) as [x [T [hx [ht up]]]].
        exists x,T. exact (conj (resolve_inv (es_subst _ _ _ he) hx) (conj ht up)).
      + destruct (has_pair_sat (es_pred _ _ _ he) pred) as [l [hl [tag [key val]]]].
        destruct (layer_inv3 hl tag) as [v [t [x [T [-> [hx [ht e]]]]]]].
        cbn_p_in key. cbn_p_in val. subst v t.
        exists x,T. exact (conj hx (conj ht (BUp_of_effUpK e (KTrue _ _)))). }
  destruct (source 0) as [x [T [hx [ht [[r [e _]] _]]]]].
  assert (good : forall n, EffUpK (BLo n) (BUp n) r).
  { intro n. destruct (source n) as [y [S0 [hy [hs [[r' [ev g]] _]]]]].
    rewrite <- (den_det hx hy), <- (den_det ht hs) in ev.
    rewrite (evalsTo_det _ _ _ _ e ev). exact g. }
  assert (inv : InvSim r rho (start_hyp_m env P u)).
  { exact (m_step_core_inv (resolve_env_sound he ht) (resolve_env_sound he hx) (DSNil _) e). }
  sel_hyp check some test.
  - destruct (is_stem_inv some) as [p parts].
    rewrite parts in test.
    exact (cont _ _ test (fun n => learn_sequence_sound (natToTree 8) (ees_all _ _ _ _ _ sat n) inv (good n) parts)
      (keep_sequence (natToTree 8) _ _ _ _)).
  - pose proof (sequence_at_miss steps he inv some) as hi.
    unfold tTrue in hi.
    remember (pair_snd_m (sequence_at_m steps (TFork env (lenT rho)) TLeaf (start_hyp_m env P u))) as cur in hi,test.
    sel_hyp test tri alternatives.
    { destruct (and_inv tri) as [stuck triage].
      destruct hi as [->|[machine [hd hr]]]; [discriminate triage|].
      destruct hd as [| |q w stack Q W fs hq hw hs]; try discriminate stuck.
      cbn_p_in triage. destruct (v_is_sym_inv (proj1 (and_inv (proj2 (and_inv triage))))) as [i ->].
      destruct (and_inv (proj2 (and_inv alternatives))) as [_ checks].
      destruct (shape_choice (rho := rho) (x := W) (hyp_arm env i q stack steps goM (TFork TLeaf goal)) k checks)
        as [sigma [v [pf [ex [hv call]]]]].
      unfold hyp_arm, Ops_refine_ctx_m in call.
      refine (ok _ _ _ _ call _ _ (ees_replace (extEnvSat_ext ex sat) _ _)
        (core_call_ext ex st) (before_ext ex sv)).
      - intro n. exact (hyp_arm_sound (ees_all _ _ _ _ _ sat (S n)) ex (den_sym_inv hw) hq hs hv hr (good n)).
      - intros pred base push. refine (keep_split _ _ _ _ pred _ push).
        refine (keep_invert_step _ _ _ _ pred _ push). exact base. }
    sel_hyp alternatives branch test2; [exact (cont _ _ test2 (fun n => Ops_invert_sound TLeaf tFalse
      (ees_all _ _ _ _ _ sat n) hi (good n)) (keep_invert env (lenT rho) TLeaf cur tFalse))|].
    sel_hyp test2 frame check1; [|discriminate].
    destruct (and_inv check1) as [_ decode].
    sel_hyp decode issome branches; [|discriminate].
    destruct (and_inv branches) as [_ both]. destruct (and_inv both) as [yes no].
    destruct hi as [->|[machine [hd hr]]]; [discriminate frame|].
    destruct hd as [| |q w stack Q W fs hq hw hs]; try solve [exfalso; apply branch; reflexivity].
    destruct hs as [| |sf sf' st' fs' hfn hs'| |]; try discriminate frame.
    cbn_p_in issome. cbn_p_in yes. cbn_p_in no.
    destruct (decoded_pair issome) as [a [b hp]]. rewrite hp in yes,no.
    destruct (decode_branch_fn_sound hp hfn) as [t [f [hdt [hdf [et ef]]]]].
    destruct (reaches_evals_inv hr) as [z [ez hz]]. cbn [mDeliver] in hz.
    destruct (reaches_evals_inv hz) as [y [ey hy]].
    destruct (Tree_eq_dec z tTrue) as [->|ne].
    + rewrite (evalsTo_det _ _ _ _ ey et) in hy.
      exact (cont _ _ yes (fun n => Ops_invert_step_sound steps (learn_stuck_sound (ees_all _ _ _ _ _ sat n) hq hw ez)
        (inv_deliver hs' hdt hy) (good n))
        (fun P base push => keep_invert_step _ _ _ _ P (keep_yes _ _ _ P base push) push)).
    + rewrite (evalsTo_det _ _ _ _ ey (ef z ne)) in hy.
      exact (cont _ _ no (fun n => Ops_invert_step_sound steps (learn_negative_sound (ees_all _ _ _ _ _ sat n) hq hw ez ne)
        (inv_deliver hs' hdf hy) (good n))
        (fun P base push => keep_invert_step _ _ _ _ P (keep_no _ _ _ P base push) push)).
Qed.

Lemma ext_struct {U L N go goM rho env goal op k}
    (ok : ExtGoOk U L N goM)
    (h : Ops_struct_step_m go goM (TFork (TFork env (lenT rho)) (TFork (TFork TLeaf goal) (TFork op k))) = TLeaf) :
    ExtGoalOk U L N rho env goal.
Proof.
  intros mt mv sat st sv. pose proof (ees_core _ _ _ _ _ sat) as he.
  unfold Ops_struct_step_m in h. cbn_p_in h.
  sel_hyp_ h h1; [|discriminate].
  sel_hyp_ h1 h2; [exact (ext_hyp ok h2 mt mv sat st sv)|].
  sel_hyp_ h2 h3; [discriminate|].
  sel_hyp_ h3 h4; [|discriminate].
  destruct (and_inv h4) as [_ call].
  exact (ok rho env _ k call mt mv sat (core_call_advance he _ st) (before_advance he _ sv)).
Qed.

Lemma ext_memo {U L N go goM rho env goal op k}
    (ok : ExtGoOk U L N goM)
    (h : Ops_memo_step_m go goM (TFork (TFork env (lenT rho)) (TFork (TFork TLeaf goal) (TFork op k))) = TLeaf) :
    ExtGoalOk U L N rho env goal.
Proof.
  intros mt mv sat st sv. pose proof (ees_core _ _ _ _ _ sat) as hE.
  unfold Ops_memo_step_m in h. cbn_p_in h.
  sel_hyp_ h hm; [|discriminate hm].
  destruct (and_inv hm) as [hfw hrest].
  destruct (and_inv hrest) as [hxw hbody].
  destruct (v_wf_den hfw) as [tf hf].
  destruct (v_wf_den hxw) as [tx hx].
  sel_hyp hbody hev hck; [| discriminate hck].
  destruct (is_stem_inv hev) as [y hy].
  destruct (eval_mach_sim hE (sim_den (DMRun _ hf hx (DSNil _))) hy) as [ty [hfy hDy]].
  pose proof (ext_app rho (ty :: nil)) as hex.
  pose proof (symAt_len rho ty nil) as hr.
  rewrite hy, <- (lenT_snoc rho ty) in hck.
  refine (ok _ _ _ _ hck _ _ (ees_replace (extEnvSat_ext hex sat) _ _) (core_call_ext hex st) (before_ext hex sv)).
  - intro n. pose proof (envSat_ext hex (ees_all _ _ _ _ _ sat n)) as hE0.
    pose proof (envSat_push_memo hE0 (LSMemo _ _ (den_ext hex hf) (den_ext hex hx) hr hfy)) as hE1.
    pose proof (envSat_push_eqs hE1 (LSEq _ _ (DSym _ hr) (den_ext hex hDy))) as hE2.
    pose proof (envSat_push_subst hE2 (LSSubst _ _ hr (den_ext hex hDy))) as hE3.
    exact hE3.
  - exact (fun _ keep _ => keep).
Qed.

Lemma family_body_sound {U L N tag go goM env tv A fam k dat TA TF rho}
    (only : forall T v, U T v -> exists tg d, T = tExtTy tg d)
    (ok : ExtGoOk U L N goM) (he : ExtEnvSat U L rho N env)
    (ht : Den rho tv (tExtTy tag dat)) (ha : Den rho A TA) (hf : Den rho fam TF)
    (h : family_body_m go goM (TFork env (lenT rho)) tv A fam k = TLeaf) :
    forall a B, (CoreElem TA a \/ U TA a) -> EvalsTo TF a B -> U (tExtTy tag dat) B.
Proof.
  intros a B dom ev. unfold family_body_m in h. cbn_p_in h.
  sel_hyp h hk call.
  - destruct (v_k_shaped_sound hk hf) as [b [-> hb]].
    rewrite (evalsTo_det _ _ _ _ ev (evals_K b a)).
    exact (extElem_extTy_inv (ext_call (ok rho env _ k call) he ht hb)).
  - pose proof (ext_assume_sound only he ha dom) as next.
    rewrite <- (lenT_snoc rho a) in call. pose proof (ext_app rho (a :: nil)) as ex.
    destruct (ext_result (ok (rho ++ a :: nil) _ _ k call) next (den_ext ex ht) (den_ext ex hf)
      (DSym _ (symAt_len rho a nil))) as [d [ed mem]].
    rewrite (evalsTo_det _ _ _ _ ev ed). exact (extElem_extTy_inv mem).
Qed.

Lemma ext_abs_var_sound {U allowLem N} {env tv vv T t : Tree} {rho : list Tree}
  (hE : ExtEnvSat U allowLem rho N env) (hDT : Den rho tv T) (hDt : Den rho vv t)
  (h : ext_abs_var_m (TFork env (lenT rho)) tv vv = TLeaf) :
  ExtElem U allowLem N T t.
Proof.
  unfold ext_abs_var_m in h. cbn_p_in h.
  destruct (and_inv h) as [hx h1]. destruct (and_inv h1) as [hy h2]. destruct (and_inv h2) as [_ hhas].
  destruct (v_is_sym_inv hx) as [x ->]. destruct (v_is_sym_inv hy) as [y ->].
  destruct (ees_abs _ _ _ _ _ hE y x hhas) as [tu [tx [htu [htx hb]]]].
  pose proof (den_sym_inv hDT) as htx'. rewrite htx in htx'. injection htx' as <-.
  pose proof (den_sym_inv hDt) as htu'. rewrite htu in htu'. injection htu' as <-.
  exact (EE_Base _ _ _ _ _ hb).
Qed.

Record UnivClosed (U : Tree -> Tree -> Prop) (TU : Tree) : Prop := mkUnivClosed {
  uc_pred  : forall P, SmallType P -> U TU P;
  uc_eq    : forall a b, U TU (tEq a b);
  uc_sigma : forall A F, U TU A -> (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U TU B) -> U TU (tSigma A F);
  uc_pi    : forall A F, U TU A -> (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U TU B) -> U TU (tPi A F);
  uc_w     : forall A F, U TU A -> (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U TU B) -> U TU (tW A F)
}.

Lemma ext_pred_sound {rho env vv t pf} (he : forall n, EnvSat rho n env) (hd : Den rho vv t)
    (h : eff_engine_m t_H_FULL H_FULL_c1 H_FULL_m pf
      (TFork (TFork env (lenT rho)) (TFork (goal_call_m (TStem t_Type_0) vv) pf)) = TLeaf) : SmallType t.
Proof.
  pose proof (eff_engine_sound t_H_FULL H_FULL_c1 H_FULL_m H_FULL_m_sound pf (proofSize pf) (nat_le_refl _)
    rho env (goal_call_m (TStem t_Type_0) vv) pf h (he _)) as test.
  exact (BLo_univ_inv (lvl := 0) (goal_call_sound test (DConc _ _) hd)).
Qed.

Lemma closure_sound {U L N tag go goM env tv vv sub k dat t impred rho}
    (only : forall T v, U T v -> exists tg d, T = tExtTy tg d)
    (pred : forall P, SmallType P -> U (tExtTy tag dat) P)
    (sigma : forall A F, U (tExtTy tag dat) A ->
      (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U (tExtTy tag dat) B) -> U (tExtTy tag dat) (tSigma A F))
    (forallIP : impred = tTrue -> forall A F,
      (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U (tExtTy tag dat) B) -> U (tExtTy tag dat) (tPi A F))
    (usual : impred <> tTrue -> UnivClosed U (tExtTy tag dat))
    (ok : ExtGoOk U L N goM) (he : ExtEnvSat U L rho N env) (ht : Den rho tv (tExtTy tag dat)) (hv : Den rho vv t)
    (h : ext_closure_m go goM (TFork env (lenT rho)) tv vv sub k impred = TLeaf) : U (tExtTy tag dat) t.
Proof.
  unfold ext_closure_m in h. sel_hyp_ h h1.
  { rename h1 into hp.
    lazymatch type of hp with
    | context [is_fork_m ?proof] => remember proof as pf in hp
    end.
    refine (pred t (ext_pred_sound (pf := pf) (ees_all _ _ _ _ _ he) hv _)).
    destruct pf; exact hp. }
  sel_hyp_ h1 h2.
  { destruct (and_inv h2) as [sym has]. destruct (v_is_sym_inv sym) as [y ->].
    destruct (ees_univ _ _ _ _ _ he y tv has) as [u [T [hu [hT mem]]]].
    rewrite (den_det hv (DSym _ hu)), <- (den_det hT ht). exact mem. }
  assert (family : forall va vf A F, Den rho va A -> Den rho vf F ->
    selT (is_fork_m k) (selT (goM (TFork (TFork env (lenT rho)) (TFork (goal_call_m tv va) (pair_fst_m k))))
      (family_body_m go goM (TFork env (lenT rho)) tv va vf (pair_snd_m k)) tFalse) tFalse = TLeaf ->
    U (tExtTy tag dat) A /\ (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U (tExtTy tag dat) B)).
  { intros va vf A F ha hf both. destruct (and_inv (proj2 (and_inv both))) as [left right].
    split; [exact (extElem_extTy_inv (ext_call (ok rho env _ _ left) he ht ha))|].
    exact (family_body_sound only ok he ht ha hf right). }
  sel_hyp_ h2 h3.
  { destruct (and_inv (proj2 (and_inv h3))) as [wa tests].
    destruct (and_inv tests) as [wf rest]. destruct (and_inv rest) as [run both].
    destruct (v_wf_den (rho := rho) wa) as [A ha]. destruct (v_wf_den (rho := rho) wf) as [F hf].
    rewrite (ctor_sound hv ha hf (Sigma_l1 A) (Sigma_l2 A F) (tree_eq_inv _ _ run)).
    destruct (family _ _ _ _ ha hf both) as [a b]. exact (sigma A F a b). }
  sel_hyp h3 imp h4.
  { destruct (and_inv h4) as [hit body]. destruct (is_stem_inv hit) as [p e].
    destruct (core_family_sound (tag := TLeaf) Pi_l1 Pi_l2 e hv) as [va [vf [A [F [-> [-> [ha hf]]]]]]].
    rewrite e in body. refine (forallIP (proj1 (and_inv imp)) A F _).
    exact (family_body_sound only ok he ht (resolve_env_sound (ees_core _ _ _ _ _ he) ha) hf (proj2 (and_inv body))). }
  destruct (and_inv h4) as [test rest]. pose proof (usual (not_inv (proj1 (and_inv test)))) as cl.
  destruct (and_inv rest) as [hit both]. destruct (is_stem_inv hit) as [p e]. rewrite e in both.
  destruct (Tree_eq_dec (tree_eq_m sub (TFork TLeaf (TFork TLeaf N2))) TLeaf) as [fn|fn].
  - rewrite fn in e.
    destruct (core_family_sound (tag := TLeaf) Pi_l1 Pi_l2 e hv) as [va [vf [A [F [-> [-> [ha hf]]]]]]].
    destruct (family _ _ _ _ ha hf both) as [a b]. exact (uc_pi _ _ cl A F a b).
  - rewrite (selT_ne' fn) in e.
    destruct (core_family_sound (tag := N2) W_l1 W_l2 e hv) as [va [vf [A [F [-> [-> [ha hf]]]]]]].
    destruct (family _ _ _ _ ha hf both) as [a b]. exact (uc_w _ _ cl A F a b).
Qed.

Lemma ext_univ_closure_sound {U L N tag go goM env tv vv sub k dat t rho}
    (only : forall T v, U T v -> exists tg d, T = tExtTy tg d) (cl : UnivClosed U (tExtTy tag dat))
    (ok : ExtGoOk U L N goM) (he : ExtEnvSat U L rho N env) (ht : Den rho tv (tExtTy tag dat)) (hv : Den rho vv t)
    (h : ext_closure_m go goM (TFork env (lenT rho)) tv vv sub k tFalse = TLeaf) : U (tExtTy tag dat) t.
Proof.
  refine (closure_sound only (uc_pred _ _ cl) (uc_sigma _ _ cl) _ (fun _ => cl) ok he ht hv h). discriminate.
Qed.

Record SuperClosed (U : Tree -> Tree -> Prop) : Prop := mkSuperClosed {
  sc_ext_only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat;
  sc_sup_cl   : UnivClosed U tSuperUniv;
  sc_sup_univ : forall k, U tSuperUniv (tUniv k);
  sc_sup_sub  : forall A B, U tSuperUniv A -> U tSuperUniv B -> U tSuperUniv (tSubUniv A B);
  sc_sub_cl   : forall A B, UnivClosed U (tSubUniv A B);
  sc_sub_l    : forall A B, U (tSubUniv A B) A;
  sc_sub_r    : forall A B, U (tSubUniv A B) B
}.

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

Record Pi3Closed (U : Tree -> Tree -> Prop) : Prop := mkPi3Closed {
  p3_ext_only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat;
  p3_cl       : UnivClosed U tPi3Univ;
  p3_lower    : forall X, IsUptoMahlo X -> U tPi3Univ X;
  p3_sub      : forall A B, U tPi3Univ A -> U tPi3Univ B -> U tPi3Univ (tSubUniv A B);
  p3_sm       : forall F, U tPi3Univ (tSubMahlo F)
}.

Record ImpredClosed (U : Tree -> Tree -> Prop) : Prop := mkImpredClosed {
  ic_ext_only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat;
  ic_pred     : forall P, SmallType P -> U tIProp P;
  ic_eq       : forall a b, U tIProp (tEq a b);
  ic_sigma    : forall A F, U tIProp A -> (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U tIProp B) -> U tIProp (tSigma A F);
  ic_pi       : forall A F, (forall a B, (CoreElem A a \/ U A a) -> EvalsTo F a B -> U tIProp B) -> U tIProp (tPi A F)
}.

Record ClassicalClosed (U : Tree -> Tree -> Prop) (allowLem : Prop) : Prop := mkClassicalClosed {
  cc_ext_only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat;
  cc_s_cl     : forall j, UnivClosed U (tSetUniv j);
  cc_s_lower  : forall j X, IsUptoIProp X -> U (tSetUniv j) X;
  cc_s_cumul  : forall i j, i < j -> U (tSetUniv j) (tSetUniv i);
  cc_lem_ok   : allowLem;
  cc_ip_sound : forall P, U tIProp P -> IPropSem P
}.

Record TGClosed (U : Tree -> Tree -> Prop) : Prop := mkTGClosed {
  tg_ext_only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat;
  tg_cl       : forall X, UnivClosed U (tGrothUniv X);
  tg_seed_cl  : forall X, (IsUptoSet X \/ exists Y, X = tGrothUniv Y) -> U (tGrothUniv X) X;
  tg_lower_cl : forall X v, IsUptoSet v -> U (tGrothUniv X) v;
  tg_cumul_cl : forall Y v, U (tGrothUniv Y) v -> U (tGrothUniv (tGrothUniv Y)) v
}.

Record LCUnivClosed (U : Tree -> Tree -> Prop) (tag : nat) (Lower : Tree -> Prop) : Prop := mkLCUnivClosed {
  lc_ext_only : forall T v, U T v -> exists tg d, T = tExtTy tg d;
  lc_cl       : UnivClosed U (tExtTy tag TLeaf);
  lc_lower    : forall X, Lower X -> U (tExtTy tag TLeaf) X;
  lc_groth    : forall X, U (tExtTy tag TLeaf) X -> U (tExtTy tag TLeaf) (tGrothUniv X)
}.

Lemma den_Fn {rho : list Tree} {a b ta tb : Tree} (ha : Den rho a ta) (hb : Den rho b tb) :
  Den rho (construct_ty_m t_Fn a b) (tFn ta tb).
Proof.
  rewrite buildFn, <- buildPi.
  exact (den_Pi ha (den_v_fork (DConc rho TLeaf) hb)).
Qed.

Definition RuleSound (U : Tree -> Tree -> Prop) (L : Prop) (i : nat) :=
  forall N go goM rho env tv vv T t sub arg k steps, ExtGoOk U L N goM -> ExtEnvSat U L rho N env ->
    Den rho tv T -> Den rho vv t ->
    tier_rule_m (natToTree i) go goM (TFork env (lenT rho)) tv vv sub arg k steps = TLeaf ->
    ExtElem U L N T t.

Definition ValidTiers (U : Tree -> Tree -> Prop) (L : Prop) (n : nat) :=
  forall i, i < n -> RuleSound U L i.

Lemma valid_none {U L} : ValidTiers U L 0.
Proof. intros i hi. inversion hi. Qed.

Lemma add_tier {U L n} (rule : RuleSound U L n) (prev : ValidTiers U L n) :
  ValidTiers U L (S n).
Proof.
  intros i hi. destruct (Nat.eqb i n) eqn:E.
  - apply nat_eqb_eq in E. subst i. exact rule.
  - exact (prev i (nat_lt_of_le_of_ne _ _ (nat_le_of_lt_succ _ _ hi) (nat_eqb_neq _ _ E))).
Qed.

Lemma le_tree (i j : nat) : nat_le_m (natToTree i) (natToTree j) = TLeaf <-> i <= j.
Proof.
  revert j. induction i as [|i ih]; intros j.
  - split; [intros; apply nat_le_0_l | reflexivity].
  - destruct j as [|j].
    + split; [discriminate | intro h; inversion h].
    + split; intro h.
      * exact (le_n_S _ _ (proj1 (ih j) h)).
      * exact (proj2 (ih j) (le_S_n _ _ h)).
Qed.

Lemma dispatch_tier_sound {U L n} (tiers : ValidTiers U L (S n)) :
  ExtSoundHandler U L (dispatch_tier_m (natToTree n)).
Proof.
  intros N go goM rho env goal op k bound hgo h.
  unfold dispatch_tier_m in h. cbn_p_in h.
  sel_hyp_ h h1.
  - destruct (and_inv h1) as [hn h2].
    destruct (Nat_inv _ hn) as [i hi]. rewrite hi in h2.
    destruct (and_inv h2) as [hle hstep].
    destruct (and_inv (proj2 (and_inv (proj2 (and_inv hstep))))) as [some check].
    destruct (is_stem_inv some) as [p eq]. intros mt mv he _ pre.
    destruct (call_at_sound (ees_core _ _ _ _ _ he) pre eq) as [tv [vv [T [x [-> [rt [ht [rv hv]]]]]]]].
    rewrite eq in check. exists T,x. split; [exact rt|]. split; [exact rv|].
    exact (tiers i (le_n_S _ _ (proj1 (le_tree i n) hle)) N go goM rho env tv vv T x _ _ k _ hgo he ht hv check).
  - destruct (or_inv h1) as [hs | hx].
    + sel_hyp_ hs call; [exact (ext_struct hgo call)|].
      sel_hyp_ call memoPf; [exact (ext_memo hgo memoPf)|discriminate].
    + intros mt mv he core _.
      pose proof (eff_engine_sound t_H_FULL H_FULL_c1 H_FULL_m H_FULL_m_sound _ N bound
        rho env (TFork TLeaf goal) (TFork (TFork TLeaf op) k) hx (ees_core _ _ _ _ _ he)) as sound.
      destruct (core N sound) as [T [t [rt [rv lo]]]].
      exists T,t. exact (conj rt (conj rv (EE_Base _ _ _ T t (or_introl lo)))).
Qed.

(* Reduce only the fixed rank tests, keeping symbolic choices opaque. *)
Lemma rank_yes {c a b} (h : selT c a b = TLeaf) (test : c = TLeaf) : a = TLeaf.
Proof. rewrite test in h. exact h. Qed.
Lemma rank_no {c a b} (h : selT c a b = TLeaf) (test : c = TStem TLeaf) : b = TLeaf.
Proof. rewrite test in h. exact h. Qed.

Strategy 0 [ext_decode_m ext_rank_m].
Lemma view_tag {rho env tv T tag} (hd : Den rho tv T)
    (code : pair_fst_m (pair_fst_m (ext_decode_m (TFork env (lenT rho)) tv)) = natToTree (extCode tag)) :
    exists d, Den rho (pair_snd_m (pair_fst_m (ext_decode_m (TFork env (lenT rho)) tv))) d /\ T = tExtTy tag d.
Proof.
  assert (shape : ext_decode_m (TFork env (lenT rho)) tv = TLeaf \/
      exists p, ext_decode_m (TFork env (lenT rho)) tv = TStem p).
  { unfold ext_decode_m. pose (P := fun v => v = TLeaf \/ exists p, v = TStem p).
    refine (selT_ind (P := P) (fun _ => _) (fun _ => or_introl eq_refl)).
    refine (selT_ind (P := P) (fun _ => or_intror (ex_intro _ _ eq_refl)) (fun _ => _)).
    exact (selT_ind (P := P) (fun _ => or_intror (ex_intro _ _ eq_refl)) (fun _ => or_introl eq_refl)). }
  destruct shape as [e|[p e]].
  - rewrite e in code. exfalso. apply (extCode_pos tag). symmetry. exact code.
  - rewrite e in code |- *. exact (decode_tag e code hd).
Qed.

Lemma rank_code {view r} (h : ext_rank_m view = TStem r) : pair_fst_m (pair_fst_m view) = r.
Proof.
  unfold ext_rank_m in h. sel_hyp_ h h1; [|discriminate].
  sel_hyp_ h1 h2; sel_hyp_ h2 e; try discriminate; exact (f_equal pair_fst_m e).
Qed.
Strategy opaque [ext_decode_m ext_rank_m].

Definition MemberSound (U : Tree -> Tree -> Prop) (L : Prop) (i : nat) :=
  forall N go goM rho env tv vv T t sub k, ExtGoOk U L N goM -> ExtEnvSat U L rho N env ->
    Den rho tv T -> Den rho vv t ->
    ext_rank_m (ext_decode_m (TFork env (lenT rho)) tv) = TStem (natToTree (S i)) ->
    univ_member_m (natToTree i) go goM (TFork env (lenT rho)) tv vv sub k
      (pair_snd_m (pair_fst_m (ext_decode_m (TFork env (lenT rho)) tv))) = TLeaf -> U T t.

Lemma subuniv_sound {U L N tag goM env tv vv k dat t rho}
    (ok : ExtGoOk U L N goM) (he : ExtEnvSat U L rho N env)
    (ht : Den rho tv (tExtTy tag dat)) (hv : Den rho vv t)
    (h : let hit := ext_ty_dat_m (TFork env (lenT rho)) (natToTree 11) vv in
         let ab := pair_fst_m hit in
         let call := fun a p => goM (TFork (TFork env (lenT rho)) (TFork (goal_call_m tv a) p)) in
         selT (is_stem_m hit) (selT (v_is_fork_m ab) (selT (is_fork_m k)
           (selT (call (v_left_m ab) (pair_fst_m k)) (call (v_right_m ab) (pair_snd_m k)) tFalse) tFalse) tFalse) tFalse = TLeaf) :
    exists A B, t = tSubUniv A B /\ U (tExtTy tag dat) A /\ U (tExtTy tag dat) B.
Proof.
  destruct (and_inv h) as [hit rest]. destruct (is_stem_inv hit) as [ab e].
  destruct (ext_ty_dat_sound (tag := 0) e hv) as [d [hd ->]]. rewrite e in rest.
  destruct (and_inv rest) as [fork both]. destruct (v_is_fork_sound fork hd) as [A [B [-> [ha hb]]]].
  destruct (and_inv (proj2 (and_inv both))) as [l r]. exists A,B. split; [reflexivity|].
  exact (conj (extElem_extTy_inv (ext_call (ok rho env _ _ l) he ht ha))
    (extElem_extTy_inv (ext_call (ok rho env _ _ r) he ht hb))).
Qed.

Lemma rule_sound {U L i} (sup : i = 0 -> SuperClosed U) (mahlo : i = 1 -> MahloClosed U)
    (classical : i = 4 -> ClassicalClosed U L) (member : MemberSound U L i) : RuleSound U L i.
Proof.
  intros N go goM rho env tv vv T t sub arg k steps hgo hE hDT hDt h.
  pose proof (ees_core _ _ _ _ _ hE) as core. unfold tier_rule_m in h.
  sel_hyp_ h h1; [exact (ext_abs_var_sound hE hDT hDt h1)|].
  sel_hyp h1 introRule h2.
  { destruct (and_inv h2) as [hit body]. destruct (is_stem_inv hit) as [p e].
    destruct (core_family_sound (tag := TLeaf) Pi_l1 Pi_l2 e hDT) as [va [vf [TA [TF [-> [-> [hda hdf]]]]]]].
    rewrite e in body. cbn_p_in body. sel_hyp body lem introPf.
    { assert (hC : ClassicalClosed U L).
      { destruct (or_inv introRule) as [a|b].
        - apply tree_eq_inv in a. subst sub. discriminate lem.
        - exact (classical (natToTree_inj i 4 (tree_eq_inv _ _ (proj1 (and_inv b))))). }
      destruct (and_inv introPf) as [hk h7]. destruct (v_k_shaped_sound hk hdf) as [TP [-> hDP]].
      destruct (and_inv h7) as [heq1 h8]. destruct (and_inv h8) as [heq2 hgoP].
      pose proof (tree_eq_inv _ _ heq1) as e1.
      pose proof (den_Fn (den_Fn hDP (DConc rho tEmpty)) (DConc rho tEmpty)) as hDexp.
      rewrite (proj1 (check_eq_sound core hda hDexp) e1).
      rewrite (proj1 (check_eq_sound core hDt (DConc rho tLemWitness)) (tree_eq_inv _ _ heq2)).
      pose proof (ext_call (hgo rho env _ k hgoP) hE (DConc rho tIProp) hDP) as helP.
      apply EE_Base. right. right. split; [exact (cc_lem_ok _ _ hC)|].
      exists TP. exact (conj (cc_ip_sound _ _ hC TP (extElem_extTy_inv helP)) (conj eq_refl eq_refl)). }
    pose proof (resolve_env_sound core hda) as hdar.
    clear h2. sel_hyp introPf huok h2.
    - assert (hstep : forall a, U TA a -> exists B y, EvalsTo TF a B /\ EvalsTo t a y /\ ExtElem U L N B y).
      { intros a ha.
        pose proof (extEnvSat_cons_univ (extEnvSat_ext (ext_app rho (a :: nil)) hE)
          (symAt_len rho a nil) (den_ext (ext_app rho (a :: nil)) hdar) ha) as hE1.
        rewrite <- (lenT_snoc rho a) in h2.
        pose proof (ext_app rho (a :: nil)) as ex.
        exact (ext_body (hgo (rho ++ a :: nil) _ _ k h2) hE1 (den_ext ex hdf)
          (den_ext ex hDt) (DSym _ (symAt_len rho a nil))). }
      refine (EE_PiUniv _ _ _ TA TF t (rank_ext (rank_sound (tree_eq_inv _ _ huok) hdar) ltac:(discriminate)) _ _ _).
      + intros a ha. destruct (hstep a ha) as [B [_ [hB _]]]. exists B. exact hB.
      + intros a ha. destruct (hstep a ha) as [_ [y [_ [hy _]]]]. exists y. exact hy.
      + intros a B y ha hFB hvy. destruct (hstep a ha) as [B0 [y0 [hB0 [hy0 hel]]]].
        rewrite (evalsTo_det _ _ _ _ hB0 hFB) in hel.
        rewrite (evalsTo_det _ _ _ _ hy0 hvy) in hel. exact hel.
    - sel_hyp h2 hsym h3; [| discriminate h3].
      destruct (v_is_sym_inv hsym) as [x hx].
      fold_subst env.
      rewrite hx in h3, hdar. cbn_p_in h3.
      sel_hyp_ h3 hgo2; [| discriminate hgo2].
      assert (hstep : forall a, BaseElem U L N TA a ->
          exists B y, EvalsTo TF a B /\ EvalsTo t a y /\ ExtElem U L N B y).
      { intros a ha.
        pose proof (extEnvSat_cons_abs (extEnvSat_ext (ext_app rho (a :: nil)) hE)
          (symAt_len rho a nil) (symAt_ext (ext_app rho (a :: nil)) (den_sym_inv hdar)) ha) as hE1.
        rewrite <- (lenT_snoc rho a) in hgo2.
        pose proof (ext_app rho (a :: nil)) as ex.
        exact (ext_body (hgo (rho ++ a :: nil) _ _ k hgo2) hE1 (den_ext ex hdf)
          (den_ext ex hDt) (DSym _ (symAt_len rho a nil))). }
      refine (EE_PiAbs _ _ _ TA TF t _ _ _).
      + intros a ha. destruct (hstep a ha) as [B [_ [hB _]]]. exists B. exact hB.
      + intros a ha. destruct (hstep a ha) as [_ [y [_ [hy _]]]]. exists y. exact hy.
      + intros a B y ha hFB hvy. destruct (hstep a ha) as [B0 [y0 [hB0 [hy0 hel]]]].
        rewrite (evalsTo_det _ _ _ _ hB0 hFB) in hel.
        rewrite (evalsTo_det _ _ _ _ hy0 hvy) in hel. exact hel. }
  destruct (and_inv h2) as [_ decoded].
  sel_hyp decoded rank h3.
  { apply EE_Base. right. left. exact (member N go goM rho env tv vv T t sub k hgo hE hDT hDt
      (tree_eq_inv _ _ rank) h3). }
  sel_hyp h3 test h4.
  { destruct (and_inv test) as [tier rest]. pose proof (sup (natToTree_inj i 0 (tree_eq_inv _ _ tier))) as hS.
    destruct (and_inv rest) as [code fork].
    destruct (view_tag (tag := 0) hDT (tree_eq_inv _ _ code)) as [d [hd ->]].
    destruct (v_is_fork_sound fork hd) as [A [B [-> [ha hb]]]].
    apply EE_Base. right. left. sel_hyp_ h4 h5.
    - destruct (or_inv h5) as [l|r].
      + rewrite (proj1 (check_eq_sound core hDt ha) (tree_eq_inv _ _ l)). exact (sc_sub_l _ hS A B).
      + rewrite (proj1 (check_eq_sound core hDt hb) (tree_eq_inv _ _ r)). exact (sc_sub_r _ hS A B).
    - exact (ext_univ_closure_sound (sc_ext_only _ hS) (sc_sub_cl _ hS A B) hgo hE hDT hDt h5). }
  destruct (and_inv h4) as [tests body]. destruct (and_inv tests) as [tier code].
  pose proof (natToTree_inj i 1 (tree_eq_inv _ _ tier)) as eq. subst i. pose proof (mahlo eq_refl) as hM.
  destruct (view_tag (tag := 2) hDT (tree_eq_inv _ _ code)) as [F [hF ->]].
  apply EE_Base. right. left. sel_hyp_ body h5.
  - exact (mc_sm_lower _ hM F t (below_1 (lower_sound (limit := 1) core h5 hDt))).
  - sel_hyp_ h5 h6; [|exact (ext_univ_closure_sound (mc_ext_only _ hM) (mc_sm_cl _ hM F) hgo hE hDT hDt h6)].
    destruct (and_inv h6) as [hit rest]. destruct (is_stem_inv hit) as [fx ev].
    destruct (eval_mach_sim core (sim_den (DMRun _ hF (DConc _ (pair_snd_m arg)) (DSNil _))) ev)
      as [Y [ef hy]]. rewrite ev in rest.
    destruct (and_inv rest) as [same call]. rewrite (proj1 (check_eq_sound core hDt hy) (tree_eq_inv _ _ same)).
    exact (mc_sm_refl _ hM F _ Y (extElem_extTy_inv (ext_call (hgo rho env _ k call) hE hDT (DConc _ _))) ef).
Qed.

(* Only constant tier guards reduce here. User-supplied rules stay symbolic. *)
Ltac skip_rank h :=
  let next := fresh in pose proof (rank_no h eq_refl) as next; clear h; rename next into h.

Ltac member_case :=
  intros N go goM rho env tv vv T t sub k ok he ht hv rank h;
  pose proof (ees_core _ _ _ _ _ he) as core; unfold univ_member_m in h.

Lemma step_super_sound {U L} (cl : SuperClosed U) : RuleSound U L 0.
Proof.
  refine (rule_sound (fun _ => cl) _ _ _); try discriminate.
  member_case. pose proof (rank_sound rank ht) as typ. inversion typ; subst.
  skip_rank h. sel_hyp_ h h1.
  - pose proof (rank_sound (r := TLeaf) (tree_eq_inv _ _ h1) hv) as low.
    inversion low; subst. apply (sc_sup_univ _ cl).
  - do 2 skip_rank h1. sel_hyp_ h1 h2.
    + destruct (subuniv_sound ok he ht hv h2) as [A [B [-> [ha hb]]]]. exact (sc_sup_sub _ cl A B ha hb).
    + do 4 skip_rank h2. exact (ext_univ_closure_sound (sc_ext_only _ cl) (sc_sup_cl _ cl) ok he ht hv h2).
Qed.

Lemma step_mahlo_sound {U L} (cl : MahloClosed U) : RuleSound U L 1.
Proof.
  refine (rule_sound _ (fun _ => cl) _ _); try discriminate.
  member_case. pose proof (rank_sound rank ht) as typ. inversion typ; subst.
  do 3 skip_rank h. sel_hyp_ h h1; [exact (mc_m_lower _ cl t (below_1 (lower_sound (limit := 1) core h1 hv)))|].
  sel_hyp_ h1 h2.
  - destruct (subuniv_sound ok he ht hv h2) as [A [B [-> [ha hb]]]]. exact (mc_m_sub _ cl A B ha hb).
  - sel_hyp_ h2 h3.
    + destruct (is_stem_inv (proj1 (and_inv h3))) as [fv e].
      destruct (ext_ty_dat_sound (tag := 2) e hv) as [F [_ ->]]. exact (mc_m_sm _ cl F).
    + do 3 skip_rank h3. exact (ext_univ_closure_sound (mc_ext_only _ cl) (mc_m_cl _ cl) ok he ht hv h3).
Qed.

Lemma step_pi3_sound {U L} (cl : Pi3Closed U) : RuleSound U L 2.
Proof.
  refine (rule_sound _ _ _ _); try discriminate.
  member_case. pose proof (rank_sound rank ht) as typ. inversion typ; subst.
  do 3 skip_rank h. sel_hyp_ h h1; [exact (p3_lower _ cl t (below_2 (lower_sound (limit := 2) core h1 hv)))|].
  sel_hyp_ h1 h2.
  - destruct (subuniv_sound ok he ht hv h2) as [A [B [-> [ha hb]]]]. exact (p3_sub _ cl A B ha hb).
  - sel_hyp_ h2 h3.
    + destruct (is_stem_inv (proj1 (and_inv h3))) as [fv e].
      destruct (ext_ty_dat_sound (tag := 2) e hv) as [F [_ ->]]. exact (p3_sm _ cl F).
    + do 3 skip_rank h3. exact (ext_univ_closure_sound (p3_ext_only _ cl) (p3_cl _ cl) ok he ht hv h3).
Qed.

Lemma step_impred_sound {U L} (cl : ImpredClosed U) : RuleSound U L 3.
Proof.
  refine (rule_sound _ _ _ _); try discriminate.
  member_case. pose proof (rank_sound rank ht) as typ. inversion typ; subst.
  refine (closure_sound (ic_ext_only _ cl) (ic_pred _ cl) (ic_sigma _ cl) (fun _ => ic_pi _ cl)
    _ ok he ht hv (rank_yes h eq_refl)). intro ne. exfalso. exact (ne eq_refl).
Qed.

Strategy 0 [ext_rank_m].
Lemma step_classical_sound {U L} (cl : ClassicalClosed U L) : RuleSound U L 4.
Proof.
  refine (rule_sound _ _ (fun _ => cl) _); try discriminate.
  member_case. destruct (view_tag (tag := 6) ht (rank_code rank)) as [level [hd ->]].
  pose proof (rank_code rank) as code. unfold ext_rank_m in rank.
  sel_hyp_ rank valid; [|discriminate]. rewrite code in valid.
  sel_hyp valid set test; [|exfalso; apply set; reflexivity].
  sel_hyp test validData correct; [|discriminate]. destruct (and_inv validData) as [box nat].
  destruct (is_stem_inv box) as [d ed]. destruct (Nat_inv _ nat) as [j ej].
  rewrite ed in hd,h,ej. change (d = natToTree j) in ej. subst d.
  pose proof (den_conc_inv hd) as ->.
  do 3 skip_rank h. sel_hyp_ h h1; [exact (cc_s_lower _ _ cl j t (below_4 (lower_sound (limit := 4) core h1 hv)))|].
  do 2 skip_rank h1. sel_hyp_ h1 h2.
  - destruct (and_inv h2) as [hit cum]. destruct (is_stem_inv hit) as [v e].
    destruct (ext_ty_dat_sound (tag := 6) e hv) as [x [dx ->]]. rewrite e in cum.
    destruct (and_inv cum) as [boxed rest]. destruct (is_stem_inv boxed) as [v' ev]. cbn_p_in ev. subst v.
    destruct (and_inv rest) as [isnat lt]. destruct (Nat_inv _ isnat) as [i ei]. cbn_p_in ei. subst v'.
    pose proof (den_conc_inv dx) as ->. exact (cc_s_cumul _ _ cl i j (nat_lt_sound _ _ lt)).
  - do 2 skip_rank h2. exact (ext_univ_closure_sound (cc_ext_only _ _ cl) (cc_s_cl _ _ cl j) ok he ht hv h2).
Qed.
Strategy opaque [ext_rank_m].

Lemma groth_sound {rho env tv T} (ht : Den rho tv T)
    (h : is_stem_m (ext_ty_dat_m (TFork env (lenT rho)) (natToTree 6) tv) = TLeaf) :
    exists X, T = tGrothUniv X.
Proof.
  destruct (is_stem_inv h) as [v e]. destruct (ext_ty_dat_sound (tag := 7) e ht) as [X [_ eq]]. exists X. exact eq.
Qed.

Lemma step_tg_sound {U L} (cl : TGClosed U) : RuleSound U L 5.
Proof.
  refine (rule_sound _ _ _ _); try discriminate.
  member_case. destruct (view_tag (tag := 7) ht (rank_code rank)) as [X [hx ->]].
  do 2 skip_rank h. sel_hyp_ h h1.
  { destruct (and_inv h1) as [same choices]. rewrite (proj1 (check_eq_sound core hv hx) (tree_eq_inv _ _ same)).
    apply (tg_seed_cl _ cl). destruct (or_inv choices) as [low|g].
    - left. exact (below_5 (lower_sound (limit := 5) core low hx)).
    - right. exact (groth_sound hx g). }
  sel_hyp_ h1 h2; [exact (tg_lower_cl _ cl X t (below_5 (lower_sound (limit := 5) core h2 hv)))|].
  do 3 skip_rank h2. sel_hyp_ h2 h3.
  - destruct (and_inv h3) as [g call]. destruct (groth_sound hx g) as [Y ->].
    exact (tg_cumul_cl _ cl Y t (extElem_extTy_inv (ext_call (ok rho env _ k call) he hx hv))).
  - skip_rank h3. exact (ext_univ_closure_sound (tg_ext_only _ cl) (tg_cl _ cl X) ok he ht hv h3).
Qed.

Lemma step_upper_sound {U L j} {Lower : Tree -> Prop}
    (below : forall {T}, Below (6 + j) T -> Lower T) (cl : LCUnivClosed U (8 + j) Lower)
    (unit : forall T, Ranked (natToTree (7 + j)) T -> T = tExtTy (8 + j) TLeaf) :
    RuleSound U L (6 + j).
Proof.
  refine (rule_sound _ _ _ _); try discriminate.
  member_case. pose proof (unit T (rank_sound rank ht)) as ->.
  do 3 skip_rank h. sel_hyp_ h h1; [exact (lc_lower _ _ _ cl t (below t (lower_sound (limit := 6 + j) core h1 hv)))|].
  do 4 skip_rank h1. sel_hyp_ h1 h2.
  - destruct (and_inv h2) as [hit call]. destruct (is_stem_inv hit) as [v e].
    destruct (ext_ty_dat_sound (tag := 7) e hv) as [X [hx ->]]. rewrite e in call.
    exact (lc_groth _ _ _ cl X (extElem_extTy_inv (ext_call (ok rho env _ k call) he ht hx))).
  - exact (ext_univ_closure_sound (lc_ext_only _ _ _ cl) (lc_cl _ _ _ cl) ok he ht hv h2).
Qed.

Lemma step_lc_mahlo_sound {U L} (h : LCUnivClosed U 8 IsUptoSet) : RuleSound U L 6.
Proof. refine (step_upper_sound (j := 0) (@below_6) h _). intros T r. inversion r. reflexivity. Qed.

Lemma step_meas_sound {U L} (h : LCUnivClosed U 9 IsUptoBigMahlo) : RuleSound U L 7.
Proof. refine (step_upper_sound (j := 1) (@below_7) h _). intros T r. inversion r. reflexivity. Qed.

Lemma step_woodin_sound {U L} (h : LCUnivClosed U 10 IsUptoMeas) : RuleSound U L 8.
Proof. refine (step_upper_sound (j := 2) (@below_8) h _). intros T r. inversion r. reflexivity. Qed.

Lemma step_vopenka_sound {U L} (h : LCUnivClosed U 11 IsUptoWoodin) : RuleSound U L 9.
Proof. refine (step_upper_sound (j := 3) (@below_9) h _). intros T r. inversion r. reflexivity. Qed.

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

Lemma H_SUPER_uncond_sound  : ValidTiers UncondUniv False 1.
Proof. exact (add_tier (step_super_sound uncond_superClosed) valid_none). Qed.

Lemma H_MAHLO_uncond_sound  : ValidTiers UncondUniv False 2.
Proof. exact (add_tier (step_mahlo_sound uncond_mahloClosed) H_SUPER_uncond_sound). Qed.

Lemma H_PI3_uncond_sound    : ValidTiers UncondUniv False 3.
Proof. exact (add_tier (step_pi3_sound uncond_pi3Closed) H_MAHLO_uncond_sound). Qed.

Lemma H_IMPRED_uncond_sound : ValidTiers UncondUniv False 4.
Proof. exact (add_tier (step_impred_sound uncond_impredClosed) H_PI3_uncond_sound). Qed.

Lemma power_uncond_elem {tier T v pf} (hle : tierLe tier pImpred)
  (h : PowerChecks tier T v pf) :
  ExtElem UncondUniv False (proofSize pf) T v.
Proof.
  destruct tier; unfold tierLe, tierRank in hle;
    try now (exfalso; repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end; inversion hle).
  - exact (check_eff_ext_m_sound (dispatch_tier_sound H_SUPER_uncond_sound) (eq_sym (check_eff_eval H_SUPER_l1 H_SUPER_l2 h))).
  - exact (check_eff_ext_m_sound (dispatch_tier_sound H_MAHLO_uncond_sound) (eq_sym (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h))).
  - exact (check_eff_ext_m_sound (dispatch_tier_sound H_PI3_uncond_sound) (eq_sym (check_eff_eval H_PI3_l1 H_PI3_l2 h))).
  - exact (check_eff_ext_m_sound (dispatch_tier_sound H_IMPRED_uncond_sound) (eq_sym (check_eff_eval H_IMPRED_l1 H_IMPRED_l2 h))).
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

Lemma power_no_eff_pure (tier : PowerTier) (T v x : Tree) :
  ~ PowerChecks tier T v (tEffPure x).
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
      T v (tEffPure x) = TLeaf).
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
  unfold check_eff_m, tEffPure in hm.
  cbn [eff_engine_m pair_fst_m pair_snd_m triT] in hm. rewrite tree_eq_refl in hm. discriminate hm.
Qed.

Lemma uncond_inhabits {N T v} (hel : ExtElem UncondUniv False N T v) : ExtUncondInhabits T v.
Proof.
  repeat split.
  - exact (extElem_semInhabits uncondUniv_ext_only hel).
  - intros ->. exact (uncond_super_inv (extElem_extTy_inv hel)).
  - intros A B ->. exact (uncond_subuniv_inv (extElem_extTy_inv hel)).
  - intros ->. exact (uncond_mahlo_inv (extElem_extTy_inv hel)).
  - intros F ->. exact (uncond_submahlo_inv (extElem_extTy_inv hel)).
  - intros ->. exact (uncond_pi3_inv (extElem_extTy_inv hel)).
  - intros ->. exact (uncond_iprop_inv (extElem_extTy_inv hel)).
Qed.

Theorem sound_uncond_proved : forall tier T v pf,
    tierLe tier pImpred -> PowerChecks tier T v pf -> ExtUncondInhabits T v.
Proof. intros tier T v pf hle h. exact (uncond_inhabits (power_uncond_elem hle h)). Qed.

Theorem no_empty_uncond_proved : forall tier v pf,
    tierLe tier pImpred -> ~ PowerChecks tier tEmpty v pf.
Proof. intros tier v pf hle h. exact (extElem_no_empty uncondUniv_ext_only (power_uncond_elem hle h)). Qed.

Theorem no_unit_to_empty_proved : forall tier f pf,
    tierLe tier pImpred -> ~ PowerChecks tier (tFn tUnit tEmpty) f pf.
Proof. intros tier f pf hle h. exact (extElem_no_unit_to_empty uncondUniv_ext_only (power_uncond_elem hle h)). Qed.

Theorem no_false_eq_proved : forall tier v pf,
    tierLe tier pImpred -> ~ PowerChecks tier (tEq (natToTree 0) (natToTree 1)) v pf.
Proof. intros tier v pf hle h. exact (extElem_no_false_eq uncondUniv_ext_only (power_uncond_elem hle h)). Qed.

Theorem no_eff_pure_uncond_proved : forall tier T v x,
    tierLe tier pImpred -> ~ PowerChecks tier T v (tEffPure x).
Proof. intros tier T v x _. exact (power_no_eff_pure tier T v x). Qed.

Theorem no_self_super_proved : forall tier pf,
    tierLe tier pImpred -> ~ PowerChecks tier tSuperUniv tSuperUniv pf.
Proof.
  intros tier pf hle h.
  exact (no_self_superSem (proj1 (proj2 (sound_uncond_proved tier tSuperUniv tSuperUniv pf hle h)) eq_refl)).
Qed.

Theorem no_self_mahlo_proved : forall tier pf,
    tierLe tier pImpred -> ~ PowerChecks tier tMahlo tMahlo pf.
Proof.
  intros tier pf hle h.
  destruct (sound_uncond_proved tier tMahlo tMahlo pf hle h) as [_ [_ [_ [hm _]]]].
  exact (no_self_mahloSem (hm eq_refl)).
Qed.

Theorem no_self_pi3_proved : forall tier pf,
    tierLe tier pImpred -> ~ PowerChecks tier tPi3Univ tPi3Univ pf.
Proof.
  intros tier pf hle h.
  destruct (sound_uncond_proved tier tPi3Univ tPi3Univ pf hle h) as [_ [_ [_ [_ [_ [hp _]]]]]].
  exact (no_self_pi3Sem (hp eq_refl)).
Qed.

Theorem no_self_iprop_proved : forall tier pf,
    tierLe tier pImpred -> ~ PowerChecks tier tIProp tIProp pf.
Proof.
  intros tier pf hle h.
  destruct (sound_uncond_proved tier tIProp tIProp pf hle h) as [_ [_ [_ [_ [_ [_ hi]]]]]].
  exact (no_self_ipropSem (hi eq_refl)).
Qed.

Theorem no_super_in_type0_proved : forall tier pf,
    tierLe tier pImpred -> ~ PowerChecks tier (tUniv 0) tSuperUniv pf.
Proof.
  intros tier pf hle h.
  destruct (sound_uncond_proved tier (tUniv 0) tSuperUniv pf hle h) as [hsem _].
  pose proof (hsem 1 (EffTyUpto 1 0) (tySemEff_univ (nat_lt_succ_self 0))) as [P hP].
  exact (extTy_not_tySem 1 TLeaf hP).
Qed.

(* ================================================================ *)
(* 8. Monotonicity (`H_FULL ⊆ H_SUPER ⊆ ... ⊆ H_VOPENKA`)           *)
(* ================================================================ *)

Lemma H_FULL_never_extTy {tag dat v pf}
  (h : EvalsTo4 KernelTree.t_check_eff KernelTree.t_H_FULL (tExtTy tag dat) v pf tTrue) : False.
Proof.
  pose proof (eq_sym (check_eff_eval H_FULL_l1 H_FULL_l2 h)) as hchk.
  exact (extTy_not_BLo tag dat v (check_eff_m_bound H_FULL_m_sound hchk)).
Qed.

Lemma dispatch_mono {i j : nat} (le : i <= j) (g1 g2 : Tree) (m1 m2 : Tree -> Tree)
  (hle : GoLe m1 m2) (fr : Tree) :
  dispatch_tier_m (natToTree i) g1 m1 fr = TLeaf ->
  dispatch_tier_m (natToTree j) g2 m2 fr = TLeaf.
Proof.
  unfold dispatch_tier_m. apply branch_mono.
  - intro h. destruct (and_inv h) as [hn h1]. destruct (Nat_inv _ hn) as [k hk].
    rewrite (selT_pos hn), hk. rewrite hk in h1.
    destruct (and_inv h1) as [hl h2].
    rewrite (selT_pos (proj2 (le_tree k j) (nat_le_trans _ _ _ (proj1 (le_tree k i) hl) le))).
    revert h2. unfold tier_rule_m, univ_member_m, ext_closure_m, family_body_m.
    repeat lazymatch goal with
    | |- ?x = TLeaf -> ?x = TLeaf => exact (fun p => p)
    | |- selT ?c _ _ = TLeaf -> selT ?c _ _ = TLeaf => apply branch_mono
    | |- selT _ _ (TStem TLeaf) = TLeaf -> selT _ _ (TStem TLeaf) = TLeaf => apply and_mono
    | |- m1 _ = TLeaf -> m2 _ = TLeaf => exact (hle _)
    end.
  - intro h. destruct (or_inv h) as [hs | hf].
    + refine (selT_ind (P := fun x => x = TLeaf) (fun _ => eq_refl) (fun no => _)).
      exfalso. apply no. revert hs. unfold Ops_struct_step_m, Ops_step_hyp_m, Ops_split_valid_m, Ops_memo_step_m. mono_step hle.
    + exact (selT_ind (P := fun x => x = TLeaf) (fun _ => eq_refl) (fun _ => hf)).
Qed.

Lemma H_FULL_m_rejects_stem_op {g : Tree} {f : Tree -> Tree} {fr : Tree}
  (hs : is_fork_m (pair_fst_m (pair_snd_m (pair_snd_m fr))) = TLeaf)
  (hst : is_stem_m (pair_fst_m (pair_fst_m (pair_snd_m (pair_snd_m fr)))) = TLeaf)
  (h : H_FULL_m g f fr = TLeaf) : False.
Proof.
  destruct (is_fork_inv hs) as [op1 [op2 hop]].
  destruct (is_stem_inv hst) as [tg htg].
  unfold H_FULL_m in h.
  rewrite hop in htg, h. cbn_p_in htg. subst op1.
  unfold proj_pure_m, proj_pi_m, proj_univ_m, proj_ind_m, proj_w_m, proj_tree_rec_m, proj_w_rec_m in h.
  simpl in h. discriminate h.
Qed.

Theorem core_le_super_proved : forall T v pf,
    EvalsTo4 KernelTree.t_check_eff KernelTree.t_H_FULL T v pf tTrue ->
    PowerChecks pSuper T v pf.
Proof.
  intros T v pf h.
  pose proof (eq_sym (check_eff_eval H_FULL_l1 H_FULL_l2 h)) as hm.
  unfold PowerChecks, tierHandler.
  assert (hsup : check_eff_m t_H_SUPER H_SUPER_c1 H_SUPER_m T v pf = TLeaf).
  { destruct pf as [| x | l r]; try discriminate hm.
    unfold check_eff_m in hm |- *.
    cbn [eff_engine_m pair_fst_m pair_snd_m triT t_empty_env selT] in hm |- *.
    rewrite tree_eq_refl in hm |- *. cbn [selT] in hm |- *.
    sel_hyp hm hop hfull; [| discriminate hfull].
    rewrite hop. cbn [selT]. unfold H_SUPER_m. cbn_p.
    destruct (and_inv hop) as [_ h1]. destruct (and_inv h1) as [hf hz].
    cbn_p_in hf. destruct (is_fork_inv hf) as [z [op ->]].
    apply is_leaf_inv in hz. cbn_p_in hz. subst z. cbn_p.
    assert (bad : selT (is_fork_m op) (is_stem_m (pair_fst_m op)) (TStem TLeaf) <> TLeaf).
    { intro he. destruct (and_inv he) as [ha hb].
      exact (H_FULL_m_rejects_stem_op
        (fr := TFork (TFork t_empty_env TLeaf)
          (TFork (goal_call_m (TStem T) (TStem v)) (TFork op r))) ha hb hfull). }
    rewrite (selT_neg bad).
    refine (selT_ind (P := fun x => x = TLeaf) (fun _ => eq_refl) (fun _ => _)).
    cbn [pair_fst_m pair_snd_m t_empty_env is_fork_m triT selT].
    rewrite tree_eq_refl. exact hfull. }
  unfold tTrue. rewrite <- hsup. exact (check_eff_run H_SUPER_l1 H_SUPER_l2 T v pf).
Qed.

Lemma tier_handler_eq (t : PowerTier) :
  tierHandler t = dispatch_tier_c1 (natToTree (tierRank t)).
Proof. destruct t; reflexivity. Qed.

Theorem power_monotone : forall t1 t2 T v pf,
    tierLe t1 t2 -> PowerChecks t1 T v pf -> PowerChecks t2 T v pf.
Proof.
  intros t1 t2 T v pf hle h.
  unfold PowerChecks in h |- *. rewrite tier_handler_eq in h |- *.
  exact (stack_le (dispatch_tier_l2 _) (dispatch_tier_l3 _) (dispatch_tier_l2 _) (dispatch_tier_l3 _)
    (dispatch_mono hle) T v pf h).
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
  ValidTiers (WithUpper Upper) allowLem 4.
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
  exact (add_tier (step_impred_sound hI)
    (add_tier (step_pi3_sound hP)
      (add_tier (step_mahlo_sound hM)
        (add_tier (step_super_sound hS) valid_none)))).
Qed.

(* ---- 9a. Unconditional Fuel/Proof-Independent Strict Separation ---- *)


Lemma le_1_3  : 1 <= 3.  Proof. repeat constructor. Qed.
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
  ValidTiers (WithUpper (HighMask b)) True 5.
Proof.
  exact (add_tier (step_classical_sound (mkClassicalClosed _ _
    (withUpper_ext_only (highMask_ext b))
    (fun j => mask_cl b 6 (le_n 6) h6 (natToTree j))
    (fun j _ _ => or_intror (ex_intro _ 6 (ex_intro _ (natToTree j) (conj eq_refl (conj (le_n 6) h6)))))
    (fun _ j _ => or_intror (ex_intro _ 6 (ex_intro _ (natToTree j) (conj eq_refl (conj (le_n 6) h6)))))
    I
    (fun P hP => uncond_iprop_inv (withUpper_low_inv (tg := 5) (highMask_ext b) lt_5_6 hP))))
    (withUpper_H_IMPRED_sound (highMask_ext b))).
Qed.

Lemma mask_H_TG (b : nat) (h7 : 7 <= b) :
  ValidTiers (WithUpper (HighMask b)) True 6.
Proof.
  exact (add_tier (step_tg_sound (mkTGClosed _
    (withUpper_ext_only (highMask_ext b))
    (fun X => mask_cl b 7 (le_S _ _ (le_n 6)) h7 X)
    (fun X _ => or_intror (ex_intro _ 7 (ex_intro _ X (conj eq_refl (conj (le_S _ _ (le_n 6)) h7)))))
    (fun X _ _ => or_intror (ex_intro _ 7 (ex_intro _ X (conj eq_refl (conj (le_S _ _ (le_n 6)) h7)))))
    (fun Y _ _ => or_intror (ex_intro _ 7 (ex_intro _ (tGrothUniv Y) (conj eq_refl (conj (le_S _ _ (le_n 6)) h7)))))))
    (mask_H_CLASSICAL b (nat_le_trans _ _ _ (le_S _ _ (le_n 6)) h7))).
Qed.

Lemma mask_H_LC_MAHLO (b : nat) (h8 : 8 <= b) :
  ValidTiers (WithUpper (HighMask b)) True 7.
Proof.
  exact (add_tier (step_lc_mahlo_sound (mkLCUnivClosed _ _ _
    (withUpper_ext_only (highMask_ext b))
    (mask_cl b 8 le_6_8 h8 TLeaf)
    (fun _ _ => or_intror (ex_intro _ 8 (ex_intro _ TLeaf (conj eq_refl (conj le_6_8 h8)))))
    (fun _ _ => or_intror (ex_intro _ 8 (ex_intro _ TLeaf (conj eq_refl (conj le_6_8 h8)))))))
    (mask_H_TG b (nat_le_trans _ _ _ (le_S _ _ (le_n 7)) h8))).
Qed.

Lemma mask_H_MEAS (b : nat) (h9 : 9 <= b) :
  ValidTiers (WithUpper (HighMask b)) True 8.
Proof.
  exact (add_tier (step_meas_sound (mkLCUnivClosed _ _ _
    (withUpper_ext_only (highMask_ext b))
    (mask_cl b 9 le_6_9 h9 TLeaf)
    (fun _ _ => or_intror (ex_intro _ 9 (ex_intro _ TLeaf (conj eq_refl (conj le_6_9 h9)))))
    (fun _ _ => or_intror (ex_intro _ 9 (ex_intro _ TLeaf (conj eq_refl (conj le_6_9 h9)))))))
    (mask_H_LC_MAHLO b (nat_le_trans _ _ _ (le_S _ _ (le_n 8)) h9))).
Qed.

Lemma mask_H_WOODIN (b : nat) (h10 : 10 <= b) :
  ValidTiers (WithUpper (HighMask b)) True 9.
Proof.
  exact (add_tier (step_woodin_sound (mkLCUnivClosed _ _ _
    (withUpper_ext_only (highMask_ext b))
    (mask_cl b 10 le_6_10 h10 TLeaf)
    (fun _ _ => or_intror (ex_intro _ 10 (ex_intro _ TLeaf (conj eq_refl (conj le_6_10 h10)))))
    (fun _ _ => or_intror (ex_intro _ 10 (ex_intro _ TLeaf (conj eq_refl (conj le_6_10 h10)))))))
    (mask_H_MEAS b (nat_le_trans _ _ _ (le_S _ _ (le_n 9)) h10))).
Qed.

Lemma mask_H_VOPENKA (b : nat) (h11 : 11 <= b) :
  ValidTiers (WithUpper (HighMask b)) True 10.
Proof.
  exact (add_tier (step_vopenka_sound (mkLCUnivClosed _ _ _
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
  ValidTiers (LowMask b) False 1.
Proof.
  exact (add_tier (step_super_sound (mkSuperClosed _
    (fun _ _ '(ex_intro _ t (ex_intro _ d (conj e _))) => ex_intro _ t (ex_intro _ d e))
    (lowMask_cl b 1 h1 TLeaf)
    (fun _ => ex_intro _ 1 (ex_intro _ TLeaf (conj eq_refl h1)))
    (fun _ _ _ _ => ex_intro _ 1 (ex_intro _ TLeaf (conj eq_refl h1)))
    (fun A B => lowMask_cl b 0 (nat_le_0_l _) (TFork A B))
    (fun A B => ex_intro _ 0 (ex_intro _ (TFork A B) (conj eq_refl (nat_le_0_l _))))
    (fun A B => ex_intro _ 0 (ex_intro _ (TFork A B) (conj eq_refl (nat_le_0_l _))))))
    valid_none).
Qed.

Lemma lowMask_H_MAHLO (b : nat) (h3 : 3 <= b) :
  ValidTiers (LowMask b) False 2.
Proof.
  exact (add_tier (step_mahlo_sound (mkMahloClosed _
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
  ValidTiers (LowMask b) False 3.
Proof.
  exact (add_tier (step_pi3_sound (mkPi3Closed _
    (fun _ _ '(ex_intro _ t (ex_intro _ d (conj e _))) => ex_intro _ t (ex_intro _ d e))
    (lowMask_cl b 4 h4 TLeaf)
    (fun _ _ => ex_intro _ 4 (ex_intro _ TLeaf (conj eq_refl h4)))
    (fun _ _ _ _ => ex_intro _ 4 (ex_intro _ TLeaf (conj eq_refl h4)))
    (fun _ => ex_intro _ 4 (ex_intro _ TLeaf (conj eq_refl h4)))))
    (lowMask_H_MAHLO b (nat_le_trans _ _ _ (le_S _ _ (le_n 3)) h4))).
Qed.

Lemma tier_rejects_high_tag {tier : PowerTier} {tg : nat} {dat v pf : Tree}
  (h : PowerChecks tier (tExtTy tg dat) v pf)
  (hgt : match tier with
    | pSuper => 1 < tg | pMahlo => 3 < tg | pPi3 => 4 < tg | pImpred => 5 < tg
    | pClassical => 6 < tg | pTG => 7 < tg | pLCMahlo => 8 < tg
    | pMeas => 9 < tg | pWoodin => 10 < tg | pVopenka => 11 < tg end) : False.
Proof.
  destruct tier.
  - destruct (extElem_extTy_inv (check_eff_ext_m_sound (dispatch_tier_sound (lowMask_H_SUPER 1 (le_n 1)))
      (eq_sym (check_eff_eval H_SUPER_l1 H_SUPER_l2 h)))) as [t [d [he hle]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (extElem_extTy_inv (check_eff_ext_m_sound (dispatch_tier_sound (lowMask_H_MAHLO 3 (le_n 3)))
      (eq_sym (check_eff_eval H_MAHLO_l1 H_MAHLO_l2 h)))) as [t [d [he hle]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (extElem_extTy_inv (check_eff_ext_m_sound (dispatch_tier_sound (lowMask_H_PI3 4 (le_n 4)))
      (eq_sym (check_eff_eval H_PI3_l1 H_PI3_l2 h)))) as [t [d [he hle]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - pose proof (extElem_extTy_inv (power_uncond_elem (tier := pImpred) (le_n 3) h)) as hu.
    destruct hu as [[e _] | [[A [B [e _]]] | [[e _] | [[F [e _]] | [[e _] | [e _]]]]]];
      destruct (extTy_inj e) as [et _]; subst tg; unfold lt in hgt;
      repeat match goal with H : S _ <= S _ |- _ => apply le_S_n in H end; match goal with H : S _ <= 0 |- _ => inversion H end.
  - destruct (withUpper_high_inv (nat_le_of_lt hgt) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_CLASSICAL 6 (le_n 6)))
        (eq_sym (check_eff_eval H_CLASSICAL_l1 H_CLASSICAL_l2 h))))) as [t [d [he [_ hle]]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (withUpper_high_inv (nat_le_trans _ _ _ (le_S _ _ (le_n 6)) (nat_le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_TG 7 (le_n 7)))
        (eq_sym (check_eff_eval H_TG_l1 H_TG_l2 h))))) as [t [d [he [_ hle]]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (withUpper_high_inv (nat_le_trans _ _ _ le_6_8 (nat_le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_LC_MAHLO 8 (le_n 8)))
        (eq_sym (check_eff_eval H_LC_MAHLO_l1 H_LC_MAHLO_l2 h))))) as [t [d [he [_ hle]]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (withUpper_high_inv (nat_le_trans _ _ _ le_6_9 (nat_le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_MEAS 9 (le_n 9)))
        (eq_sym (check_eff_eval H_MEAS_l1 H_MEAS_l2 h))))) as [t [d [he [_ hle]]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (withUpper_high_inv (nat_le_trans _ _ _ le_6_10 (nat_le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_WOODIN 10 (le_n 10)))
        (eq_sym (check_eff_eval H_WOODIN_l1 H_WOODIN_l2 h))))) as [t [d [he [_ hle]]]].
    destruct (extTy_inj he) as [-> _]. exact (nat_not_le_of_gt hgt hle).
  - destruct (withUpper_high_inv (nat_le_trans _ _ _ le_6_11 (nat_le_of_lt hgt)) (extElem_extTy_inv
      (check_eff_ext_m_sound (dispatch_tier_sound (mask_H_VOPENKA 11 (le_n 11)))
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

Strategy 0 [
  resolve_head_m check_eq_go_m m_steps_env_go_m eval_mach_m to_call_m
  v_k_shaped_m
  env_lookup_tagged_m env_has_pair_m env_has_sym_m
  env_lookup_memo_m deep_resolve_m m_step_env_m inspect_ty_m
  ext_decode_m ext_rank_m ext_ty_dat_m is_lower_univ_m
].

Theorem strict_sep_core_proved : exists T v pf,
    PowerChecks pSuper T v pf /\
    forall pf', ~ EvalsTo4 KernelTree.t_check_eff KernelTree.t_H_FULL T v pf' tTrue.
Proof.
  exists tSuperUniv, (tUniv 0), (mkExtPf0 0 0).
  split; [| intros pf' h; exact (H_FULL_never_extTy h)].
  assert (hchk : check_eff_m t_H_SUPER H_SUPER_c1 H_SUPER_m tSuperUniv (tUniv 0) (mkExtPf0 0 0) = TLeaf).
  { reflexivity. }
  unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
  exact (check_eff_run H_SUPER_l1 H_SUPER_l2 tSuperUniv (tUniv 0) (mkExtPf0 0 0)).
Qed.

Theorem power_strict_sep : forall t1 t2,
    lt (tierRank t1) (tierRank t2) ->
    exists T v pf, PowerChecks t2 T v pf /\ forall pf', ~ PowerChecks t1 T v pf'.
Proof.
  intros t1 t2 hlt.
  destruct t2.
  - exfalso. inversion hlt.
  - exists tMahlo, tSuperUniv, (mkExtPf0 1 16).
    split; [| intros pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_MAHLO H_MAHLO_c1 H_MAHLO_m tMahlo tSuperUniv (mkExtPf0 1 16) = TLeaf).
    { reflexivity. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_MAHLO_l1 H_MAHLO_l2 tMahlo tSuperUniv (mkExtPf0 1 16)).
  - exists tPi3Univ, tMahlo, (mkExtPf0 2 16).
    split; [| intros pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_PI3 H_PI3_c1 H_PI3_m tPi3Univ tMahlo (mkExtPf0 2 16) = TLeaf).
    { reflexivity. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_PI3_l1 H_PI3_l2 tPi3Univ tMahlo (mkExtPf0 2 16)).
  - exists tIProp, tEmpty, (mkExtPf0 3 1).
    split; [| intros pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_IMPRED H_IMPRED_c1 H_IMPRED_m tIProp tEmpty (mkExtPf0 3 1) = TLeaf).
    { reflexivity. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_IMPRED_l1 H_IMPRED_l2 tIProp tEmpty (mkExtPf0 3 1)).
  - exists (tSetUniv 0), tIProp, (mkExtPf0 4 16).
    split; [| intros pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_CLASSICAL H_CLASSICAL_c1 H_CLASSICAL_m (tSetUniv 0) tIProp (mkExtPf0 4 16) = TLeaf).
    { reflexivity. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_CLASSICAL_l1 H_CLASSICAL_l2 (tSetUniv 0) tIProp (mkExtPf0 4 16)).
  - exists (tGrothUniv (tSetUniv 0)), (tSetUniv 0), (mkExtPf0 5 14).
    split; [| intros pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_TG H_TG_c1 H_TG_m (tGrothUniv (tSetUniv 0)) (tSetUniv 0) (mkExtPf0 5 14) = TLeaf).
    { reflexivity. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_TG_l1 H_TG_l2 (tGrothUniv (tSetUniv 0)) (tSetUniv 0) (mkExtPf0 5 14)).
  - exists tBigMahlo, (tSetUniv 0), (mkExtPf0 6 16).
    split; [| intros pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_LC_MAHLO H_LC_MAHLO_c1 H_LC_MAHLO_m tBigMahlo (tSetUniv 0) (mkExtPf0 6 16) = TLeaf).
    { reflexivity. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_LC_MAHLO_l1 H_LC_MAHLO_l2 tBigMahlo (tSetUniv 0) (mkExtPf0 6 16)).
  - exists tMeasUniv, tBigMahlo, (mkExtPf0 7 16).
    split; [| intros pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_MEAS H_MEAS_c1 H_MEAS_m tMeasUniv tBigMahlo (mkExtPf0 7 16) = TLeaf).
    { reflexivity. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_MEAS_l1 H_MEAS_l2 tMeasUniv tBigMahlo (mkExtPf0 7 16)).
  - exists tWoodinUniv, tMeasUniv, (mkExtPf0 8 16).
    split; [| intros pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_WOODIN H_WOODIN_c1 H_WOODIN_m tWoodinUniv tMeasUniv (mkExtPf0 8 16) = TLeaf).
    { reflexivity. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_WOODIN_l1 H_WOODIN_l2 tWoodinUniv tMeasUniv (mkExtPf0 8 16)).
  - exists tVopenkaUniv, tWoodinUniv, (mkExtPf0 9 16).
    split; [| intros pf' h; exact (tier_rejects_high_tag h ltac:(solve_tier_lt t1 hlt))].
    assert (hchk : check_eff_m t_H_VOPENKA H_VOPENKA_c1 H_VOPENKA_m tVopenkaUniv tWoodinUniv (mkExtPf0 9 16) = TLeaf).
    { reflexivity. }
    unfold PowerChecks, tierHandler, tTrue. rewrite <- hchk.
    exact (check_eff_run H_VOPENKA_l1 H_VOPENKA_l2 tVopenkaUniv tWoodinUniv (mkExtPf0 9 16)).
Qed.

(* ================================================================ *)
(* 10. Relative Soundness of Classical & Large-Cardinal Tiers       *)
(* ================================================================ *)

Lemma mkRelSound {tier : PowerTier} {U : Tree -> Tree -> Prop} {allowLem : Prop}
  (hU_ext : forall T v, U T v -> exists tag dat, T = tExtTy tag dat)
  (helem : forall T v pf, PowerChecks tier T v pf -> ExtElem U allowLem (proofSize pf) T v) :
  RelSound tier.
Proof.
  repeat split.
  - intros v pf h. exact (extElem_no_empty hU_ext (helem _ _ _ h)).
  - intros f pf h. exact (extElem_no_unit_to_empty hU_ext (helem _ _ _ h)).
  - intros v pf h. exact (extElem_no_false_eq hU_ext (helem _ _ _ h)).
  - intros T v x. exact (power_no_eff_pure tier T v x).
Qed.

(* A meaning for the extension universes that validates a tier and keeps `self` out of itself. *)
Definition TierModel (tier : PowerTier) (self : Tree) : Prop :=
  exists U L, (forall T v, U T v -> exists tag dat, T = tExtTy tag dat) /\
    ValidTiers U L (S (tierRank tier)) /\ ~ U self self.

Lemma tier_elem {tier U L T v pf} (hs : ValidTiers U L (S (tierRank tier))) (h : PowerChecks tier T v pf) :
  ExtElem U L (proofSize pf) T v.
Proof.
  unfold PowerChecks in h. rewrite tier_handler_eq in h.
  exact (check_eff_ext_m_sound (dispatch_tier_sound hs)
    (eq_sym (check_eff_eval (dispatch_tier_l2 _) (dispatch_tier_l3 _) h))).
Qed.

Lemma tier_model_sound {tier tag dat} (m : TierModel tier (tExtTy tag dat)) :
  RelSound tier /\ forall pf, ~ PowerChecks tier (tExtTy tag dat) (tExtTy tag dat) pf.
Proof.
  destruct m as [U [L [only [hs no]]]]. split.
  - exact (mkRelSound only (fun T v pf h => tier_elem hs h)).
  - intros pf h. exact (no (extElem_extTy_inv (tier_elem hs h))).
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
  ValidTiers (WithUpper (ClassicalUpper M)) True 5.
Proof.
  refine (add_tier (step_classical_sound (mkClassicalClosed _ _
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

Lemma classical_model (M : OmegaInaccModel) (k : nat) : TierModel pClassical (tSetUniv k).
Proof.
  refine (ex_intro _ _ (ex_intro _ True
    (conj (withUpper_ext_only (classicalUpper_ext M)) (conj (classical_H_sound M) _)))).
  intro h. exact (om_no_self M k (classical_set_inv h)).
Qed.

Theorem sound_classical_proved : forall M : OmegaInaccModel,
    RelSound pClassical /\
    (forall k pf, ~ PowerChecks pClassical (tSetUniv k) (tSetUniv k) pf) /\
    (forall P v pf, PowerChecks pClassical (tFn (tFn (tFn P tEmpty) tEmpty) P) v pf ->
      forall Q, TySem 0 P Q -> ~ (~ exists x, Q x) -> exists x, Q x).
Proof.
  intro M. split; [exact (proj1 (tier_model_sound (classical_model M 0))) | split].
  - intro k. exact (proj2 (tier_model_sound (classical_model M k))).
  - intros P v pf _ Q _ hn.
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

Lemma tg_H_sound (M : TGModel) : ValidTiers (WithUpper (TGUpper M)) True 6.
Proof.
  assert (hCl : ValidTiers (WithUpper (TGUpper M)) True 5).
  { exact (add_tier (step_classical_sound (mkClassicalClosed _ _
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
  exact (add_tier (step_tg_sound (mkTGClosed _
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

Lemma tg_model (M : TGModel) (X : Tree) : TierModel pTG (tGrothUniv X).
Proof.
  refine (ex_intro _ _ (ex_intro _ True
    (conj (withUpper_ext_only (tgUpper_ext M)) (conj (tg_H_sound M) _)))).
  intro h. exact (tg_no_self M X (tg_groth_inv h)).
Qed.

Theorem sound_tg_proved : forall M : TGModel,
    RelSound pTG /\ (forall X pf, ~ PowerChecks pTG (tGrothUniv X) (tGrothUniv X) pf).
Proof.
  intro M. split; [exact (proj1 (tier_model_sound (tg_model M TLeaf))) |].
  intro X. exact (proj2 (tier_model_sound (tg_model M X))).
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
  ValidTiers (WithUpper (PlusTop M Top)) True 6.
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
  assert (hCl : ValidTiers (WithUpper (PlusTop M Top)) True 5).
  { exact (add_tier (step_classical_sound (mkClassicalClosed _ _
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
  exact (add_tier (step_tg_sound (mkTGClosed _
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
  ValidTiers (WithUpper (PlusTop (cm_base M) (fun T w => LCMahloTop M T w \/ Top T w))) True 7.
Proof.
  assert (hExt : forall T v, (LCMahloTop M T v \/ Top T v) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | ht]; [exact (lcMahloTop_ext M T v hl) |].
    destruct (hTop T v ht) as [tg [d [he h9]]]. exists tg, d. exact (conj he (nat_le_trans _ _ _ (le_S _ _ (le_n 8)) h9)). }
  exact (add_tier (step_lc_mahlo_sound (mkLCUnivClosed _ _ _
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

Lemma lc_mahlo_model (M : ClassicalMahloModel) : TierModel pLCMahlo tBigMahlo.
Proof.
  assert (hTop : forall T (v : Tree), False -> exists tag dat, T = tExtTy tag dat /\ 9 <= tag) by (intros T v f; destruct f).
  assert (hExt : forall T v, (LCMahloTop M T v \/ False) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | f]; [exact (lcMahloTop_ext M T v hl) | destruct f]. }
  refine (ex_intro _ _ (ex_intro _ True (conj (withUpper_ext_only (plusTop_ext hExt)) (conj (lcMahlo_H_sound_gen M hTop) _)))).
  intro h. exact (cm_no_self M (lcMahlo_inv hTop h)).
Qed.

Theorem sound_lc_mahlo_proved : forall M : ClassicalMahloModel,
    RelSound pLCMahlo /\ (forall pf, ~ PowerChecks pLCMahlo tBigMahlo tBigMahlo pf).
Proof. intro M. exact (tier_model_sound (lc_mahlo_model M)). Qed.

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
  ValidTiers (WithUpper (PlusTop (cm_base (mm_base M)) (fun T w => LCMahloTop (mm_base M) T w \/ (MeasTop M T w \/ Top T w)))) True 8.
Proof.
  assert (h9 : forall T v, (MeasTop M T v \/ Top T v) -> exists tag dat, T = tExtTy tag dat /\ 9 <= tag).
  { intros T v [[-> _] | ht]; [exists 9, TLeaf; exact (conj eq_refl (le_n 9)) |].
    destruct (hTop T v ht) as [tg [d [he h10]]]. exists tg, d. exact (conj he (nat_le_trans _ _ _ (le_S _ _ (le_n 9)) h10)). }
  assert (h8 : forall T v, (LCMahloTop (mm_base M) T v \/ (MeasTop M T v \/ Top T v)) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | hr]; [exact (lcMahloTop_ext (mm_base M) T v hl) |].
    destruct (h9 T v hr) as [tg [d [he h9']]]. exists tg, d. exact (conj he (nat_le_trans _ _ _ (le_S _ _ (le_n 8)) h9')). }
  exact (add_tier (step_meas_sound (mkLCUnivClosed _ _ _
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

Lemma meas_model (M : MeasurableModel) : TierModel pMeas tMeasUniv.
Proof.
  assert (hTop : forall T (v : Tree), False -> exists tag dat, T = tExtTy tag dat /\ 10 <= tag) by (intros T v f; destruct f).
  assert (h8 : forall T v, (LCMahloTop (mm_base M) T v \/ (MeasTop M T v \/ False)) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | [[-> _] | f]]; [exact (lcMahloTop_ext (mm_base M) T v hl) | exists 9, TLeaf; exact (conj eq_refl (le_S _ _ (le_n 8))) | destruct f]. }
  refine (ex_intro _ _ (ex_intro _ True (conj (withUpper_ext_only (plusTop_ext h8)) (conj (meas_H_sound_gen M hTop) _)))).
  intro h. exact (mm_no_self M (meas_inv hTop h)).
Qed.

Theorem sound_meas_proved : forall M : MeasurableModel,
    RelSound pMeas /\ (forall pf, ~ PowerChecks pMeas tMeasUniv tMeasUniv pf).
Proof. intro M. exact (tier_model_sound (meas_model M)). Qed.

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
  ValidTiers (WithUpper (PlusTop (cm_base (mm_base (wm_base M)))
    (fun T w => LCMahloTop (mm_base (wm_base M)) T w \/ (MeasTop (wm_base M) T w \/ (WoodinTop M T w \/ Top T w))))) True 9.
Proof.
  assert (h10 : forall T v, (WoodinTop M T v \/ Top T v) -> exists tag dat, T = tExtTy tag dat /\ 10 <= tag).
  { intros T v [[-> _] | ht]; [exists 10, TLeaf; exact (conj eq_refl (le_n 10)) |].
    destruct (hTop T v ht) as [tg [d [he h11]]]. exists tg, d. exact (conj he (nat_le_trans _ _ _ (le_S _ _ (le_n 10)) h11)). }
  assert (h8 : forall T v, (LCMahloTop (mm_base (wm_base M)) T v \/ (MeasTop (wm_base M) T v \/ (WoodinTop M T v \/ Top T v))) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | [[-> _] | hr]];
      [exact (lcMahloTop_ext _ T v hl) | exists 9, TLeaf; exact (conj eq_refl (le_S _ _ (le_n 8))) |].
    destruct (h10 T v hr) as [tg [d [he h10']]]. exists tg, d. exact (conj he (nat_le_trans _ _ _ le_8_10 h10')). }
  exact (add_tier (step_woodin_sound (mkLCUnivClosed _ _ _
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

Lemma woodin_model (M : WoodinModel) : TierModel pWoodin tWoodinUniv.
Proof.
  assert (hTop : forall T (v : Tree), False -> exists tag dat, T = tExtTy tag dat /\ 11 <= tag) by (intros T v f; destruct f).
  assert (h8 : forall T v, (LCMahloTop (mm_base (wm_base M)) T v \/ (MeasTop (wm_base M) T v \/ (WoodinTop M T v \/ False))) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | [[-> _] | [[-> _] | f]]];
      [exact (lcMahloTop_ext _ T v hl) | exists 9, TLeaf; exact (conj eq_refl (le_S _ _ (le_n 8)))
      | exists 10, TLeaf; exact (conj eq_refl le_8_10) | destruct f]. }
  refine (ex_intro _ _ (ex_intro _ True (conj (withUpper_ext_only (plusTop_ext h8)) (conj (woodin_H_sound_gen M hTop) _)))).
  intro h. exact (wm_no_self M (woodin_inv hTop h)).
Qed.

Theorem sound_woodin_proved : forall M : WoodinModel,
    RelSound pWoodin /\ (forall pf, ~ PowerChecks pWoodin tWoodinUniv tWoodinUniv pf).
Proof. intro M. exact (tier_model_sound (woodin_model M)). Qed.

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

Lemma vopenka_model (M : VopenkaModel) : TierModel pVopenka tVopenkaUniv.
Proof.
  assert (h11 : forall T v, VopenkaTop M T v -> exists tag dat, T = tExtTy tag dat /\ 11 <= tag).
  { intros T v [-> _]. exists 11, TLeaf. exact (conj eq_refl (le_n 11)). }
  assert (h8 : forall T v, (LCMahloTop (mm_base (wm_base (vm_base M))) T v \/
      (MeasTop (wm_base (vm_base M)) T v \/ (WoodinTop (vm_base M) T v \/ VopenkaTop M T v))) -> exists tag dat, T = tExtTy tag dat /\ 8 <= tag).
  { intros T v [hl | [[-> _] | [[-> _] | [-> _]]]];
      [exact (lcMahloTop_ext _ T v hl) | exists 9, TLeaf; exact (conj eq_refl (le_S _ _ (le_n 8)))
      | exists 10, TLeaf; exact (conj eq_refl le_8_10)
      | exists 11, TLeaf; exact (conj eq_refl le_8_11)]. }
  assert (hS : ValidTiers (WithUpper (PlusTop (cm_base (mm_base (wm_base (vm_base M))))
      (fun T w => LCMahloTop (mm_base (wm_base (vm_base M))) T w \/
        (MeasTop (wm_base (vm_base M)) T w \/ (WoodinTop (vm_base M) T w \/ VopenkaTop M T w))))) True 10).
  { exact (add_tier (step_vopenka_sound (mkLCUnivClosed _ _ _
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
  refine (ex_intro _ _ (ex_intro _ True (conj (withUpper_ext_only (plusTop_ext h8)) (conj hS _)))).
  intro h. exact (vm_no_self M (vopenka_inv h)).
Qed.

Theorem sound_vopenka_proved : forall M : VopenkaModel,
    RelSound pVopenka /\ (forall pf, ~ PowerChecks pVopenka tVopenkaUniv tVopenkaUniv pf).
Proof. intro M. exact (tier_model_sound (vopenka_model M)). Qed.

(* ================================================================ *)
(* 11. Tier Certificates (`check_power_cert`)                       *)
(* ================================================================ *)

Lemma preserves_import v : forall env T, Preserves env (Ty_assume_verified_m env T v).
Proof.
  unfold Ty_assume_verified_m.
  induction v as [|x _|x _ y ih]; intros env T P base push; cbn [Ty_import_product_m];
    try exact (preserves_base _ _ _ _ P base push).
  refine (selT_ind (P := fun e => P (extFacts e)) (fun _ => _) (fun _ => _)).
  - exact (ih _ _ P (preserves_base _ _ _ _ P base push) push).
  - exact (preserves_base _ _ _ _ P base push).
Qed.

(* The row an importer's mode allows: any tier may import whatever fits in `ROW_FULL`. *)
Definition modeRow (mode : Tree) : Tree := match mode with TStem _ => t_ROW_FULL | row => row end.

Definition Plain (mode : Tree) := forall m, mode <> TStem m.

Lemma modeRow_plain {mode} (h : Plain mode) : modeRow mode = mode.
Proof. destruct mode as [| m |]; [reflexivity | exfalso; exact (h m eq_refl) | reflexivity]. Qed.

(* No mode imports a tier certificate, so tier claims never become assumptions. *)
Lemma power_le {dep mode} (h : power_theory_m askLe (TFork dep mode) = TLeaf) :
  Plain dep /\ row_subset_m dep (modeRow mode) = TLeaf.
Proof.
  assert (sub : row_subset_m dep (modeRow mode) = TLeaf) by (destruct mode; exact h).
  split; [| exact sub]. intros m e. rewrite e in sub. discriminate sub.
Qed.

(* At a row, the power theory asks the core theory. *)
Lemma plain_ask {mode} (h : Plain mode) :
  power_theory_m askAllowed mode = core_theory_m askAllowed mode /\
  (forall dep, power_theory_m askLe (TFork dep mode) = core_theory_m askLe (TFork dep mode)) /\
  forall claim, power_theory_m askCheck (TFork mode claim) = core_theory_m askCheck (TFork mode claim).
Proof.
  destruct mode as [| m |]; [| exfalso; exact (h m eq_refl) |]; repeat split; reflexivity.
Qed.

Lemma plain_assume {env dep} (h : Plain (pair_fst_m dep)) :
  power_theory_m askAssume (TFork env dep) = core_theory_m askAssume (TFork env dep).
Proof.
  refine (selT_ne' (a := env) _). intro e. change (is_stem_m (pair_fst_m dep) = TLeaf) in e.
  destruct (pair_fst_m dep) as [| m |]; try discriminate e. exact (h m eq_refl).
Qed.

(* One model for every mode: a row's claims mean what they mean in the core, and a tier's claims
   hold in each model of that tier. *)
Definition powerModel (U : Tree -> Tree -> Prop) (L : Prop) : TheoryModel power_theory_m.
Proof.
  refine {| Inv := fun env => forall N, ExtEnvSat U L nil N env;
    ClaimOk := fun mode T v => match mode with
      | TStem m => forall tier, m = natToTree (tierRank tier) -> ValidTiers U L (S (tierRank tier)) ->
          exists N, ExtElem U L N T v
      | _ => exists n, BLo n T v
      end |}.
  - intro N. exact extEnvSat_nil.
  - intros mode env T v pf _ he ok. destruct mode as [| m | a b].
    + exists (S (proofSize pf)). exact (check_claim_sound (row := TLeaf) (fun N => ees_core _ _ _ _ _ (he N)) ok).
    + intros tier -> hs. exists (proofSize pf).
      exact (ext_call (eff_engine_ext_sound _ _ _ (dispatch_tier_sound hs) pf (proofSize pf) (nat_le_refl _) nil env
        (pair_snd_m (goal_call_m (TStem T) (TStem v))) pf ok) (he _) (DConc nil T) (DConc nil v)).
    + exists (S (proofSize pf)). exact (check_claim_sound (row := TFork a b) (fun N => ees_core _ _ _ _ _ (he N)) ok).
  - intros mode env dep le he ok N. pose proof (proj1 (power_le le)) as plain.
    rewrite (plain_assume plain).
    assert (claim : exists n, BLo n (Cert.ty dep) (Cert.val dep)).
    { destruct (pair_fst_m dep) as [| m |]; [exact ok | exfalso; exact (plain m eq_refl) | exact ok]. }
    destruct claim as [n claim].
    exact (ees_replace (he N) (fun k => import_product_sound (ees_all _ _ _ _ _ (he N) k) (BLo_BUp_all claim _))
      (preserves_import _ _ _)).
Defined.

Lemma power_cert_eval {c} : EvalsTo ExtTree.t_check_power_cert c tTrue <-> check_power_cert_m c = TLeaf.
Proof.
  split; intro h.
  - exact (evalsTo_det _ _ _ _ (check_power_cert_l1 c) h).
  - unfold tTrue. rewrite <- h. exact (check_power_cert_l1 c).
Qed.

Lemma core_cert_eval {c} : EvalsTo KernelTree.t_check_cert c tTrue <-> cert_walk_m TLeaf c = TLeaf.
Proof.
  split; intro h.
  - exact (evalsTo_det _ _ _ _ (check_cert_l1 c) h).
  - unfold tTrue. rewrite <- h. exact (check_cert_l1 c).
Qed.

(* The imports of a tier certificate, and the tier check they feed. *)
Definition tierImports (m env deps : Tree) := power_cert_walk_m (TStem (TFork (TStem m) env)) deps.
Definition tierRun (m deps T v pf : Tree) := power_theory_m askCheck
  (TFork (TStem m) (TFork (pair_fst_m (tierImports m t_empty_env deps)) (TFork T (TFork v pf)))).

Lemma power_cert_parts {m body} (h : check_power_cert_m (TFork (TStem m) body) = TLeaf) :
  exists deps T v pf, body = TFork deps (TFork T (TFork v pf)) /\
    Nat_m m = TLeaf /\ nat_le_m m (natToTree 9) = TLeaf /\
    is_stem_m (tierImports m t_empty_env deps) = TLeaf /\ tierRun m deps T v pf = TLeaf.
Proof.
  destruct (walk_cert h) as [mode [deps [T [v [pf [e [allowed [imports checked]]]]]]]].
  injection e as <- ->.
  change (selT (Nat_m m) (nat_le_m m (natToTree 9)) (TStem TLeaf) = TLeaf) in allowed.
  destruct (and_inv allowed) as [hn hle].
  exists deps, T, v, pf. exact (conj eq_refl (conj hn (conj hle (conj imports checked)))).
Qed.

Lemma power_cert_iff {tier deps T v pf} : PowerCertChecks tier deps T v pf <->
  is_stem_m (tierImports (natToTree (tierRank tier)) t_empty_env deps) = TLeaf /\
  tierRun (natToTree (tierRank tier)) deps T v pf = TLeaf.
Proof.
  split; intro h.
  - destruct (power_cert_parts (proj1 power_cert_eval h)) as [d [T' [v' [pf' [e [_ [_ [hs hr]]]]]]]].
    injection e as -> -> -> ->. exact (conj hs hr).
  - destruct h as [hs hr]. apply (proj2 power_cert_eval). unfold tierRun, tierImports in *.
    refine (eq_trans (walk_fields _ _ _ _ _) _).
    assert (allowed : power_theory_m askAllowed (TStem (natToTree (tierRank tier))) = TLeaf)
      by (destruct tier; reflexivity).
    rewrite allowed. exact (eq_trans (f_equal (fun c => selT c _ _) hs) hr).
Qed.

(* An import list means the same at every tier. *)
Lemma tier_imports_eq m k deps : forall env, tierImports m env deps = tierImports k env deps.
Proof.
  induction deps as [| x _ | dep _ rest ih]; intro env; try reflexivity.
  exact (eq_trans (walk_cons _ env dep rest)
    (eq_trans (f_equal (fun next => selT _ next TLeaf) (ih _)) (eq_sym (walk_cons _ env dep rest)))).
Qed.

(* Where no tier is named, the power walk is the core walk. *)
Lemma plain_walk node :
  (Plain (pair_fst_m node) -> power_cert_walk_m TLeaf node = cert_walk_m TLeaf node) /\
  forall row env, Plain row ->
    power_cert_walk_m (TStem (TFork row env)) node = cert_walk_m (TStem (TFork row env)) node.
Proof.
  unfold power_cert_walk_m, cert_walk_m.
  induction node as [| x _ | l r il ir ideps _] using payloadInd; [split; reflexivity .. |]. split.
  - intro plain. destruct r as [| | deps [| | T [| | v pf]]]; try reflexivity.
    destruct (plain_ask plain) as [allowed [_ check]]. pose proof (proj2 ideps l t_empty_env plain) as list.
    cbn [pair_fst_m triT] in allowed, check, list.
    rewrite !walk_fields, allowed, list, check. reflexivity.
  - intros row env plain. rewrite !walk_cons, (proj1 (proj2 (plain_ask plain))).
    destruct (core_theory_m askLe (TFork (pair_fst_m l) row)) eqn:le; try reflexivity.
    pose proof (proj1 (power_le (eq_trans (proj1 (proj2 (plain_ask plain)) _) le))) as dep.
    rewrite (proj1 il dep), (plain_assume dep), (proj2 ir _ _ plain). reflexivity.
Qed.

Lemma tier_of_rank {n} (h : n <= 9) : exists tier, tierRank tier = n.
Proof.
  destruct n as [|[|[|[|[|[|[|[|[|[|n]]]]]]]]]].
  - exists pSuper; reflexivity.
  - exists pMahlo; reflexivity.
  - exists pPi3; reflexivity.
  - exists pImpred; reflexivity.
  - exists pClassical; reflexivity.
  - exists pTG; reflexivity.
  - exists pLCMahlo; reflexivity.
  - exists pMeas; reflexivity.
  - exists pWoodin; reflexivity.
  - exists pVopenka; reflexivity.
  - exfalso. do 9 apply le_S_n in h. inversion h.
Qed.

Lemma dep_edge {dep deps} (h : DepIn dep deps) : row_has_m deps dep = TLeaf.
Proof.
  induction h as [rest | hd rest h ih]; cbn [row_has_m].
  - rewrite tree_eq_refl. reflexivity.
  - destruct (tree_eq_m hd dep); [reflexivity | exact ih | exact ih].
Qed.

(* Along every import path, capabilities only shrink. Counting a tier as `ROW_FULL`, an import never
   gains a capability its importer lacks. *)
Theorem power_import_policy {P : Tree -> Prop} {m dst} (path : ImportPath m dst)
  (ok : power_cert_walk_m TLeaf m = TLeaf) (safe : RowPolicy P (modeRow (pair_fst_m m))) :
  RowPolicy P (modeRow (pair_fst_m dst)).
Proof.
  refine (cert_walk_th_policy (Safe := fun mode => RowPolicy P (modeRow mode)) _ path ok safe).
  intros dep mode le own cap has. destruct (power_le le) as [plain sub].
  rewrite (modeRow_plain plain) in has. exact (own cap (row_has_allowed sub has)).
Qed.

Theorem cert_core_mode : forall row body, (forall m, row <> TStem m) ->
  (EvalsTo ExtTree.t_check_power_cert (TFork row body) tTrue <->
   EvalsTo KernelTree.t_check_cert (TFork row body) tTrue).
Proof.
  intros row body hm.
  assert (e : check_power_cert_m (TFork row body) = cert_walk_m TLeaf (TFork row body)).
  { exact (proj1 (plain_walk (TFork row body)) hm). }
  split; intro h.
  - apply (proj2 core_cert_eval). rewrite <- e. exact (proj1 power_cert_eval h).
  - apply (proj2 power_cert_eval). rewrite e. exact (proj1 core_cert_eval h).
Qed.

Theorem cert_tier_mode : forall m body,
  EvalsTo ExtTree.t_check_power_cert (TFork (TStem m) body) tTrue ->
  exists tier deps T v pf, m = natToTree (tierRank tier) /\
    body = TFork deps (TFork T (TFork v pf)) /\ PowerCertChecks tier deps T v pf.
Proof.
  intros m body h.
  destruct (power_cert_parts (proj1 power_cert_eval h)) as [deps [T [v [pf [-> [hn [hle _]]]]]]].
  destruct (Nat_inv _ hn) as [n ->].
  destruct (tier_of_rank (proj1 (le_tree _ _) hle)) as [tier <-].
  exists tier, deps, T, v, pf. exact (conj eq_refl (conj eq_refl h)).
Qed.

Theorem cert_core_rejects : forall m body,
  ~ EvalsTo KernelTree.t_check_cert (TFork (TStem m) body) tTrue.
Proof.
  intros m body h. pose proof (proj1 core_cert_eval h) as hc.
  destruct body as [| | deps [| | T [| | v pf]]]; discriminate hc.
Qed.

Theorem cert_imports : forall tier deps T v pf dep,
  PowerCertChecks tier deps T v pf -> DepIn dep deps ->
  EvalsTo2 KernelTree.t_row_subset (pair_fst_m dep) KernelTree.t_ROW_FULL tTrue /\
  EvalsTo KernelTree.t_check_cert dep tTrue /\ forall m, pair_fst_m dep <> TStem m.
Proof.
  intros tier deps T v pf dep h hin.
  destruct (walk_dep (dep_edge hin) _ (proj1 (proj1 power_cert_iff h))) as [le checked].
  destruct (power_le le) as [plain sub]. split; [| split; [| exact plain]].
  - refine (ex_intro _ _ (conj (row_subset_l1 _) _)). unfold tTrue. rewrite <- sub. exact (row_subset_l2 _ _).
  - exact (proj2 core_cert_eval (eq_trans (eq_sym (proj1 (plain_walk dep) plain)) checked)).
Qed.

Theorem cert_no_imports : forall tier T v pf,
  PowerCertChecks tier TLeaf T v pf <-> PowerChecks tier T v pf.
Proof.
  intros tier T v pf. unfold PowerChecks. rewrite tier_handler_eq. split; intro h.
  - pose proof (proj2 (proj1 power_cert_iff h)) as hr.
    change (check_eff_m (dispatch_tier_c1 (natToTree (tierRank tier))) (dispatch_tier_c2 (natToTree (tierRank tier)))
      (dispatch_tier_m (natToTree (tierRank tier))) T v pf = TLeaf) in hr.
    unfold tTrue. rewrite <- hr. exact (check_eff_run (dispatch_tier_l2 _) (dispatch_tier_l3 _) T v pf).
  - apply (proj2 power_cert_iff). split; [reflexivity |].
    exact (eq_sym (check_eff_eval (dispatch_tier_l2 _) (dispatch_tier_l3 _) h)).
Qed.

Theorem cert_monotone : forall t1 t2 deps T v pf,
  tierLe t1 t2 -> PowerCertChecks t1 deps T v pf -> PowerCertChecks t2 deps T v pf.
Proof.
  intros t1 t2 deps T v pf hle h. destruct (proj1 power_cert_iff h) as [hs hr].
  unfold tierRun in hr. rewrite (tier_imports_eq _ (natToTree (tierRank t2))) in hs, hr.
  exact (proj2 power_cert_iff (conj hs (eff_engine_mono _ _ _ _ _ _ (dispatch_mono hle) pf _ hr))).
Qed.

(* A tier certificate's claim holds in every model of its tier, whatever it imports. *)
Theorem power_cert_sound_rel {tier U L deps T v pf} (hs : ValidTiers U L (S (tierRank tier)))
  (h : PowerCertChecks tier deps T v pf) : exists N, ExtElem U L N T v.
Proof. exact (proj1 (cert_walk_th_sound (powerModel U L) _) (proj1 power_cert_eval h) tier eq_refl hs). Qed.

Lemma cert_no_eff_pure tier deps T v x : ~ PowerCertChecks tier deps T v (tEffPure x).
Proof.
  intro h. destruct (proj1 power_cert_iff h) as [hi hr].
  pose proof (proj2 (cert_walk_th_sound (powerModel UncondUniv False) deps) _ _ (model_empty _) hi 0) as env.
  match type of hr with tierRun ?m _ ?T ?v ?pf = _ =>
    change (check_claim_m (dispatch_tier_c1 m) (dispatch_tier_c2 m) (dispatch_tier_m m)
      (pair_fst_m (tierImports m t_empty_env deps)) (TFork T (TFork v pf)) = TLeaf) in hr end.
  unfold check_claim_m, tEffPure in hr. cbn [eff_engine_m pair_fst_m pair_snd_m triT] in hr. sel_hyp hr hp he.
  - exact (env_not_pruned (ees_core _ _ _ _ _ env) hp).
  - rewrite tree_eq_refl in he. discriminate he.
Qed.

Lemma mkCertSound {tier U L} (only : forall T v, U T v -> exists tag dat, T = tExtTy tag dat)
  (hs : ValidTiers U L (S (tierRank tier))) : CertSound tier.
Proof.
  split; [| split; [| split]].
  - intros deps v pf h. destruct (power_cert_sound_rel hs h) as [N e]. exact (extElem_no_empty only e).
  - intros deps f pf h. destruct (power_cert_sound_rel hs h) as [N e]. exact (extElem_no_unit_to_empty only e).
  - intros deps v pf h. destruct (power_cert_sound_rel hs h) as [N e]. exact (extElem_no_false_eq only e).
  - intros deps T v x. exact (cert_no_eff_pure tier deps T v x).
Qed.

Lemma valid_uncond {tier} (hle : tierLe tier pImpred) : ValidTiers UncondUniv False (S (tierRank tier)).
Proof. intros i hi. exact (H_IMPRED_uncond_sound i (nat_le_trans _ _ _ hi (le_n_S _ _ hle))). Qed.

Theorem power_cert_sound_uncond : forall tier deps T v pf,
  tierLe tier pImpred -> PowerCertChecks tier deps T v pf -> ExtUncondInhabits T v.
Proof.
  intros tier deps T v pf hle h. destruct (power_cert_sound_rel (valid_uncond hle) h) as [N e].
  exact (uncond_inhabits e).
Qed.

Theorem cert_consistent_proved : forall tier, tierLe tier pImpred -> CertSound tier.
Proof. intros tier hle. exact (mkCertSound uncondUniv_ext_only (valid_uncond hle)). Qed.

Theorem cert_no_self_super : forall tier deps pf,
  tierLe tier pImpred -> ~ PowerCertChecks tier deps tSuperUniv tSuperUniv pf.
Proof.
  intros tier deps pf hle h. destruct (power_cert_sound_rel (valid_uncond hle) h) as [N e].
  exact (no_self_superSem (uncond_super_inv (extElem_extTy_inv e))).
Qed.

Theorem cert_no_self_mahlo : forall tier deps pf,
  tierLe tier pImpred -> ~ PowerCertChecks tier deps tMahlo tMahlo pf.
Proof.
  intros tier deps pf hle h. destruct (power_cert_sound_rel (valid_uncond hle) h) as [N e].
  exact (no_self_mahloSem (uncond_mahlo_inv (extElem_extTy_inv e))).
Qed.

Theorem cert_no_self_pi3 : forall tier deps pf,
  tierLe tier pImpred -> ~ PowerCertChecks tier deps tPi3Univ tPi3Univ pf.
Proof.
  intros tier deps pf hle h. destruct (power_cert_sound_rel (valid_uncond hle) h) as [N e].
  exact (no_self_pi3Sem (uncond_pi3_inv (extElem_extTy_inv e))).
Qed.

Theorem cert_no_self_iprop : forall tier deps pf,
  tierLe tier pImpred -> ~ PowerCertChecks tier deps tIProp tIProp pf.
Proof.
  intros tier deps pf hle h. destruct (power_cert_sound_rel (valid_uncond hle) h) as [N e].
  exact (no_self_ipropSem (uncond_iprop_inv (extElem_extTy_inv e))).
Qed.

Lemma cert_model_sound {tier tag dat} (m : TierModel tier (tExtTy tag dat)) :
  CertSound tier /\ forall deps pf, ~ PowerCertChecks tier deps (tExtTy tag dat) (tExtTy tag dat) pf.
Proof.
  destruct m as [U [L [only [hs no]]]]. split.
  - exact (mkCertSound only hs).
  - intros deps pf h. destruct (power_cert_sound_rel hs h) as [N e]. exact (no (extElem_extTy_inv e)).
Qed.

Theorem cert_sound_classical (M : OmegaInaccModel) :
  CertSound pClassical /\ (forall k deps pf, ~ PowerCertChecks pClassical deps (tSetUniv k) (tSetUniv k) pf).
Proof.
  split; [exact (proj1 (cert_model_sound (classical_model M 0))) |].
  intro k. exact (proj2 (cert_model_sound (classical_model M k))).
Qed.

Theorem cert_sound_tg (M : TGModel) :
  CertSound pTG /\ (forall X deps pf, ~ PowerCertChecks pTG deps (tGrothUniv X) (tGrothUniv X) pf).
Proof.
  split; [exact (proj1 (cert_model_sound (tg_model M TLeaf))) |].
  intro X. exact (proj2 (cert_model_sound (tg_model M X))).
Qed.

(* ================================================================ *)
(* 12. Implementations of `EXT_SPEC`, `EXT_CERT_SPEC`; Axiom Audit  *)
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

Module ExtCertProofs <: EXT_CERT_SPEC.
  Definition core_mode       := cert_core_mode.
  Definition tier_mode       := cert_tier_mode.
  Definition core_rejects    := cert_core_rejects.
  Definition imports         := cert_imports.
  Definition no_imports      := cert_no_imports.
  Definition monotone        := cert_monotone.
  Definition cert_sound      := power_cert_sound_uncond.
  Definition cert_consistent := cert_consistent_proved.
  Definition no_self_super   := cert_no_self_super.
  Definition no_self_mahlo   := cert_no_self_mahlo.
  Definition no_self_pi3     := cert_no_self_pi3.
  Definition no_self_iprop   := cert_no_self_iprop.
  Definition sound_classical := cert_sound_classical.
  Definition sound_tg        := cert_sound_tg.
  Definition sound_lc_mahlo  := fun M => cert_model_sound (lc_mahlo_model M).
  Definition sound_meas      := fun M => cert_model_sound (meas_model M).
  Definition sound_woodin    := fun M => cert_model_sound (woodin_model M).
  Definition sound_vopenka   := fun M => cert_model_sound (vopenka_model M).
End ExtCertProofs.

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

(* One audit for all of them: each separate `Print Assumptions` re-walks the whole development. *)
Definition ext_cert_audit := (
  ExtCertProofs.core_mode, ExtCertProofs.tier_mode, ExtCertProofs.core_rejects, ExtCertProofs.imports, ExtCertProofs.no_imports, ExtCertProofs.monotone,
  ExtCertProofs.cert_sound, ExtCertProofs.cert_consistent, ExtCertProofs.no_self_super, ExtCertProofs.no_self_mahlo, ExtCertProofs.no_self_pi3, ExtCertProofs.no_self_iprop,
  ExtCertProofs.sound_classical, ExtCertProofs.sound_tg, ExtCertProofs.sound_lc_mahlo, ExtCertProofs.sound_meas, ExtCertProofs.sound_woodin, ExtCertProofs.sound_vopenka,
  @power_cert_sound_rel, @power_import_policy).
Print Assumptions ext_cert_audit.
