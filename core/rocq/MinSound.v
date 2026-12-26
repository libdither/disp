(*
  Disp Minimal Reference Kernel (`core/min_kernel.disp`): Modular Handler Soundness (Rocq 9)
  ==========================================================================================
  1:1 constructive mirror of `core/lean/MinSound.lean` (zero axioms, flat-store only).
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree Lift Semantics Sem MinTree MinLift MinSpec MinModel MinRecursors.
Import MinTree MinLift MinCore Effects Sequencing.
Open Scope list_scope.
Strategy opaque [
  v_wf_m resolve_head_m deep_resolve_m subterm_m check_eq_go_m
  m_steps_env_go_m eval_mach_m to_call_m
  env_lookup_tagged_m env_has_pair_m
  assume_eq_pair_m is_fix_val_m v_k_shaped_m
].

Local Notation N1  := (TFork TLeaf TLeaf).
Local Notation N2  := (TFork TLeaf (TFork TLeaf TLeaf)).
Local Notation N3  := (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))).
Local Notation N4  := (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf)))).
Local Notation N5  := (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))))).
Local Notation N6  := (TFork TLeaf N5).
Local Notation N7  := (TFork TLeaf N6).
Local Notation N8  := (TFork TLeaf N7).
Local Notation N9  := (TFork TLeaf N8).
Local Notation N10 := (TFork TLeaf N9).
Local Notation N11 := (TFork TLeaf N10).
Local Notation N12 := (TFork TLeaf N11).
Local Notation N13 := (TFork TLeaf N12).
Local Notation N14 := (TFork TLeaf N13).

Ltac cbn_p := cbn [pair_fst_m pair_snd_m triT].
Ltac cbn_p_in H := cbn [pair_fst_m pair_snd_m triT] in H.
Ltac sel_hyp_ h hr := let hc := fresh "_hc" in destruct (selT_cases h) as [[hc hr] | [hc hr]]; clear h.
Ltac sel_goal_ := let hc := fresh "_hc" in sel_goal hc.

Lemma selT_ne {c a b : Tree} (h : c <> TLeaf) : selT c a b = b.
Proof. destruct c; [exfalso; exact (h eq_refl) | reflexivity | reflexivity]. Qed.

Lemma selT_or_right (c : Tree) {b : Tree} (hb : b = TLeaf) :
  selT c TLeaf b = TLeaf.
Proof. subst b. destruct c; reflexivity. Qed.

Lemma le_of_lt_n {m n : nat} (h : m < n) : m <= n.
Proof. exact (nat_le_trans _ _ _ (le_S _ _ (le_n m)) h). Qed.

Lemma le_S_both {m n : nat} (h : m <= n) : S m <= S n.
Proof. exact (le_n_S _ _ h). Qed.

Lemma nat_not_lt_zero {n : nat} (h : n < 0) : False.
Proof. inversion h. Qed.

(* ================================================================ *)
(* 1. Proof size, Goal Soundness, and Handler Soundness Interfaces        *)
(* ================================================================ *)

Fixpoint proofSize (f : Tree) : nat :=
  match f with
  | TLeaf => 0
  | TStem x => S (proofSize x)
  | TFork l r => S (Nat.max (proofSize l) (proofSize r))
  end.

(* Validity constrains all inverse results. Every positive goal has one machine. *)
Definition GoalResult (N : nat) (rho : list Tree) (goal : Tree) : Prop :=
  match valid_goal_m goal with
  | TLeaf => forall j, pair_fst_m (pair_snd_m goal) = natToTree j -> forall r,
      InvSim r rho (pair_snd_m (pair_snd_m (pair_snd_m goal))) -> ValidEff j r
  | _ => forall M, Sim rho (pair_snd_m goal) M ->
      exists r, Reaches M r /\ EffLoK (BLo N) (BUp N) r
  end.

Definition GoalOk (N : nat) (rho : list Tree) (env goal : Tree) : Prop :=
  EnvSat rho N env -> GoalResult N rho goal.

Lemma valid_neg {goal} (h : valid_goal_m goal <> TLeaf) : valid_goal_m goal = tFalse.
Proof.
  unfold valid_goal_m in *. destruct (Tree_eq_dec (is_fork_m goal) TLeaf) as [e|e].
  - rewrite (selT_pos e) in *. destruct (tree_eq_bool (pair_fst_m goal) N1) as [yes|no]; [contradiction|exact no].
  - exact (selT_neg e).
Qed.

Lemma eff_mode {goal} (tag : tree_eq_m (pair_fst_m goal) TLeaf = TLeaf) :
    valid_goal_m goal <> TLeaf.
Proof. intro h. destruct (tagged_inv h) as [args ->]. discriminate tag. Qed.

Lemma goal_call_sound {n rho tv vv T x} (h : GoalResult n rho (goal_call_m tv vv))
    (ht : Den rho tv T) (hv : Den rho vv x) : BLo (S n) T x.
Proof. left. exact (h _ (sim_den (DMRun _ ht hv (DSNil _)))). Qed.

Lemma goal_result_sound {n rho tv fn arg T f x} (h : GoalResult n rho (TFork TLeaf (TFork N1 (TFork fn (TFork arg (TFork (TFork N1 tv) TLeaf))))))
    (ht : Den rho tv T) (hf : Den rho fn f) (hx : Den rho arg x) :
    exists y, EvalsTo f x y /\ BLo (S n) T y.
Proof.
  destruct (h _ (sim_den (DMRun _ hf hx (DSRes _ ht (DSNil _))))) as [r [hr ok]].
  destruct (reaches_evals_inv hr) as [y [ey rest]].
  exists y. split; [exact ey|]. left. exists r. exact (conj rest ok).
Qed.

Lemma goal_body_sound {n rho fam fn arg F f x} (h : GoalResult n rho (goal_body_m fam fn arg))
    (hF : Den rho fam F) (hf : Den rho fn f) (hx : Den rho arg x) :
    exists D y, EvalsTo F x D /\ EvalsTo f x y /\ BLo (S n) D y.
Proof.
  destruct (h _ (sim_den (DMRun _ hf hx (DSFam _ hF hx (DSNil _))))) as [r [hr ok]].
  destruct (reaches_evals_inv hr) as [y [ey rest]]. cbn [mDeliver] in rest.
  destruct (reaches_evals_inv rest) as [D [ed done]].
  exists D,y. split; [exact ed|]. split; [exact ey|]. left. exists r. exact (conj done ok).
Qed.

Definition GoOk (N : nat) (goM : Tree -> Tree) : Prop :=
  forall rho env goal pf,
    goM (TFork (TFork env (lenT rho)) (TFork goal pf)) = TLeaf ->
    GoalOk N rho env goal.

Definition SoundHandler (hM : Tree -> (Tree -> Tree) -> Tree -> Tree) : Prop :=
  forall N0 N go goM rho env goal op k,
    N0 < N ->
    GoOk N0 goM ->
    hM go goM (TFork (TFork env (lenT rho)) (TFork goal (TFork op k))) = TLeaf ->
    GoalOk N rho env goal.

Lemma sim_done_inv {rho : list Tree} {v : Tree} {M : Machine}
  (h : Sim rho (TFork TLeaf v) M) :
  exists t, Reaches M t /\ Den rho v t.
Proof.
  destruct h as [M' [hd hr]].
  inversion hd as [v0 t hD | |]; subst.
  exists t. split; [exact (hr t (reaches_done t)) | exact hD].
Qed.

(* ================================================================ *)
(* 2. Shared Handler Helpers                                        *)
(* ================================================================ *)

Lemma ordinary_sound {rho v t} (hd : Den rho v t) (test : ordinary_m v = TLeaf) :
    ~ IsEffOp t.
Proof.
  intros [op [k ->]]. destruct (or_inv test) as [leaf|h].
  - discriminate (v_is_leaf_sound leaf hd).
  - destruct (or_inv h) as [stem|h1].
    + destruct (v_is_stem_sound stem hd) as [c [e _]]. discriminate e.
    + destruct (and_inv h1) as [fork nk].
      destruct (v_is_fork_sound fork hd) as [a [b [e [l _]]]].
      inversion e; subst. exact (v_not_k_sound nk l op eq_refl).
Qed.

Lemma request_sound {rho v r p} (hd : Den rho v r) (test : request_m v = TStem p) :
    exists tag a rest k t A b K, p = TFork tag (TFork a (TFork rest k)) /\
      Den rho tag t /\ Den rho a A /\ Den rho rest b /\ Den rho k K /\
      r = tEffOp (TFork t (TFork A b)) K.
Proof.
  unfold request_m in test.
  sel_hyp test h1 test1; [|discriminate].
  sel_hyp test1 h2 et; [|discriminate].
  destruct (and_inv h1) as [fork h].
  destruct (and_inv h) as [head leaf].
  destruct (and_inv h2) as [op data].
  destruct (v_is_fork_sound fork hd) as [l0 [K [-> [l k]]]].
  destruct (v_is_fork_sound head l) as [z0 [o0 [-> [z o]]]].
  destruct (v_is_fork_sound op o) as [t [d0 [-> [ht d]]]].
  destruct (v_is_fork_sound data d) as [A [b [-> [ha hb]]]].
  rewrite (v_is_leaf_sound leaf z). injection et as <-.
  do 8 eexists. split; [reflexivity|]. repeat split; assumption.
Qed.

Lemma ty_fact_sound {rho n env tag a rest t A b K}
    (he : EnvSat rho n env) (ht : Den rho tag t) (ha : Den rho a A) (hb : Den rho rest b)
    (ok : EffUpK (BLo n) (BUp n) (tEffOp (TFork t (TFork A b)) K)) :
    EnvSat rho n (ty_fact_m env tag a rest) /\ BUp (S n) K tTrue.
Proof.
  split.
  - unfold ty_fact_m. sel_goal h.
    + destruct (and_inv h) as [et h1]. rewrite (tree_eq_inv _ _ et) in ht.
      destruct (and_inv h1) as [stem is_nat].
      destruct (is_stem_inv stem) as [j ->].
      destruct (Nat_inv _ is_nat) as [i hi]. change (j = natToTree i) in hi. subst j.
      rewrite (den_conc_inv ht), (den_conc_inv ha) in ok.
      apply (envSat_push he).
      refine (LSUniv _ _ (k := i) hb _). inversion ok; subst.
      match goal with et : natToTree _ = natToTree _ |- _ => apply natToTree_inj in et; subst; assumption end.
    + sel_goal fork; [|exact he].
      destruct (v_is_fork_sound fork hb) as [F [x [-> [hf hx]]]].
      sel_goal et.
      * rewrite (tree_eq_inv _ _ et) in ht. rewrite (den_conc_inv ht) in ok.
        apply (envSat_push he).
        refine (LSPi _ _ hx ha hf _). inversion ok; subst; assumption.
      * sel_goal eq2; [|exact he]. rewrite (tree_eq_inv _ _ eq2) in ht. rewrite (den_conc_inv ht) in ok.
        apply (envSat_push he). refine (LSW _ _ hx ha hf _). inversion ok; subst; assumption.
  - inversion ok; subst; eapply BUp_of_effUpK; eassumption.
Qed.

Lemma ty_result_sound {rho n env v r} (he : EnvSat rho n env) (hd : Den rho v r)
    (ok : EffUpK (BLo n) (BUp n) r) : EnvSat rho n (ty_result_m env v).
Proof.
  unfold ty_result_m. sel_goal test.
  - destruct (is_stem_inv test) as [p et].
    destruct (request_sound hd et) as [tag [a [rest [k [t [A [b [K [-> [ht [ha [hb [hk ->]]]]]]]]]]]]].
    destruct (ty_fact_sound he ht ha hb ok) as [next typed].
    rewrite et. cbn_p. sel_goal_ ; [exact next|].
    exact (envSat_push next (LSTyped _ _ (DConc _ _) hk (BUp_le (le_S _ _ (le_n n)) _ _ typed))).
  - sel_goal bad; [|exact he].
    destruct (and_inv bad) as [stem h].
    destruct (and_inv h) as [ordinary h1].
    destruct (and_inv h1) as [nt ne]. pose proof (ordinary_sound hd ordinary) as no.
    destruct (is_stem_inv stem) as [z ->]. pose proof (den_conc_inv hd) as ->.
    exfalso. inversion ok; subst.
    + exact (not_inv nt (tree_eq_refl _)).
    + exact (not_inv ne (tree_eq_refl _)).
    + apply no. do 2 eexists. reflexivity.
    + apply no. do 2 eexists. reflexivity.
    + apply no. do 2 eexists. reflexivity.
Qed.

Lemma inv_done {rho v r} (inv : InvSim r rho (TFork TLeaf v)) : Den rho v r.
Proof.
  destruct inv as [bad|[m [hd hr]]]; [discriminate|].
  inversion hd; subst. rewrite (mAdvance_det _ _ _ hr (reaches_done _)). assumption.
Qed.

Lemma learn_eq_sound {rho n env f x F X r} (he : EnvSat rho n env)
    (hf : Den rho f F) (hx : Den rho x X) (e : EvalsTo F X r)
    (ok : EffUpK (BLo n) (BUp n) r) (eq : v_is_eq1_m f = TLeaf) :
    EnvSat rho n (assume_eq_pair_m env (pair_snd_m f) x).
Proof.
  destruct (v_eq1_sound eq hf) as [a [ha ->]].
  rewrite (evalsTo_det _ _ _ _ e (tree_eq_l2 a X)) in ok.
  destruct (tree_eq_bool a X) as [yes|no].
  - apply tree_eq_inv in yes. subst X. exact (assume_eq_pair_sound he ha hx).
  - rewrite no in ok. inversion ok.
Qed.

Lemma ty_assume_base_sound {rho n env tv vv T x}
    (he : EnvSat rho n env) (hv : Den rho vv x) (ht : Den rho tv T)
    (up : BUp (S n) T x) : EnvSat rho n (ty_assume_base_m (TFork env (lenT rho)) tv vv).
Proof.
  pose proof (resolve_env_sound he ht) as ht'.
  pose proof (envSat_push he (LSTyped _ _ hv ht' (BUp_le (le_S _ _ (le_n n)) _ _ up))) as typed.
  destruct (proj1 up) as [r [e ok]].
  assert (inv : InvSim r rho (TFork N1 (TFork (resolve_head_m (pair_snd_m env) tv) (TFork vv TLeaf)))).
  { right. eexists. split; [exact (DMRun _ ht' hv (DSNil _)) | exact e]. }
  pose proof (m_steps_env_inv he (natToTree 64) inv) as run.
  unfold ty_assume_base_m. change (pair_fst_m (TFork env (lenT rho))) with env. cbn_p. sel_goal_; [exact typed |].
  sel_goal done.
  { destruct (tagged_leaf_inv done) as [v et]. rewrite et in run |- *.
    exact (ty_result_sound typed (resolve_env_sound he (inv_done run)) ok). }
  sel_goal test.
  { remember (m_steps_env_go_m (natToTree 64) env TLeaf
      (TFork N1 (TFork (resolve_head_m (pair_snd_m env) tv) (TFork vv TLeaf)))) as m in run, test |- *.
    destruct run as [-> | [mid [hd hr]]]; [discriminate test|].
    destruct hd as [| |f a st F X fs hf hx hs]; try discriminate test.
    destruct hs; try discriminate test.
    exact (learn_eq_sound typed hf hx hr ok (proj2 (and_inv (proj2 (and_inv test))))). }
  sel_goal dec; [|exact typed].
  pose proof (decides_sound (steps := natToTree 64) he ht' dec) as sem.
  exact (envSat_push typed (LSPred _ _ hv ht' (BUp_exact up 0 _ sem))).
Qed.

Lemma GoalResult_weaken {rho rho' n N goal} (ex : Ext rho rho') (le : n <= N)
    (h : GoalResult n rho' goal) : GoalResult N rho goal.
Proof.
  unfold GoalResult in *. destruct (valid_goal_m goal).
  { exact (fun j e r inv => h j e r (invSim_ext ex inv)). }
  all: intros m sm; destruct (h m (sim_ext ex sm)) as [r [hr ok]];
    exists r; exact (conj hr (effLo_mono (BLo_le le) (BUp_le le) ok)).
Qed.

Lemma has_univ_le_sound {rho n xs v T k} (h : ListSat rho n xs) (hv : Den rho v T)
  (e : env_has_univ_le_m xs v (natToTree k) = TLeaf) : exists P, TySem k T P.
Proof.
  induction h as [| m l e0 hl _ IH].
  - discriminate e.
  - cbn [env_has_univ_le_m] in e.
    destruct (or_inv e) as [hc | ht]; [|exact (IH ht)].
    destruct (and_inv hc) as [h1 h23]. destruct (and_inv h23) as [h2 h3].
    destruct (layer_inv7 hl (tree_eq_inv _ _ h1)) as [v' [T' [j [-> [hd [P hP]]]]]].
    apply tree_eq_inv in h2. cbn_p_in h2. subst v'.
    rewrite (den_det hd hv) in hP.
    exists P. exact (tySemEff_cumul (nat_not_lt_le k j (not_inv h3)) T P hP).
Qed.

Lemma valid_ordinary {r j} (no : ~ IsEffOp r) : ValidEff j r.
Proof.
  destruct (Tree_eq_dec r tTrue) as [->|ht]; [exists True; constructor; exact I|].
  destruct (Tree_eq_dec r (tEffPure tTrue)) as [->|he]; [exists True; constructor; exact I|].
  exists False. exact (other _ _ _ _ ht he no (fun x => x)).
Qed.

Lemma valid_call_sound {rho n env f x F X st fs r j}
    (he : EnvSat rho n env) (hf : Den rho f F) (hx : Den rho x X) (hs : DenStack rho st fs)
    (e : Reaches (MRun F X fs) r)
    (test : selT (returns_bool_m st f) TLeaf
      (selT (is_leaf_m st)
        (selT (decides_m (TFork env (lenT rho)) f (natToTree 64)) TLeaf
          (selT (env_has_univ_le_m (pair_snd_m env) f (natToTree j)) TLeaf
            (selT (is_stem_m (env_lookup_tagged_m (pair_snd_m env) N4 (TFork f (natToTree j))))
              (v_strict_subterm_m (deep_resolve_m (pair_snd_m env) x)
                (deep_resolve_m (pair_snd_m env) (pair_fst_m (env_lookup_tagged_m (pair_snd_m env) N4 (TFork f (natToTree j))))))
              tFalse))) tFalse) = TLeaf) :
    ValidEff j r.
Proof.
  destruct (or_inv test) as [boolean|h].
  - destruct (reaches_evals_inv e) as [y [hy ey]]. apply valid_ordinary.
    destruct (final_stack hs f y r boolean (final_eq hf hy) ey) as [->| ->];
      intros [op [k bad]]; discriminate.
  - destruct (and_inv h) as [empty ht]. apply is_leaf_inv in empty. subst st.
    inversion hs; subst. destruct (or_inv ht) as [dec|rest].
    + pose proof (tySemEff_cumul (nat_le_0_l j) _ _ (decides_sound he hf dec)) as ty.
      exact (proj1 tySemEff_valid (ex_intro _ _ ty) X r e).
    + destruct (or_inv rest) as [known|test1].
      * exact (proj1 tySemEff_valid (has_univ_le_sound (es_entries _ _ _ he) hf known) X r e).
      * sel_hyp test1 some subtree; [|discriminate].
        destruct (is_stem_inv some) as [orig et].
        destruct (lookup_tagged_sat (es_entries _ _ _ he) et) as [l [hl [tag [key val]]]].
        destruct (layer_inv4 hl tag) as [f' [v [G [Y [i [-> [hg [hy ih]]]]]]]].
        cbn_p_in key. injection key as ef ej. apply natToTree_inj in ej. subst f' i.
        rewrite (den_det hg hf) in ih. rewrite et in subtree. cbn_p_in val. subst orig.
        exact (ih X (strict_subterm_sound (deep_sound (es_entries _ _ _ he) hx)
          (deep_sound (es_entries _ _ _ he) hy) subtree) r e).
Qed.

Local Lemma valid_sub_trans {a b c} (ab : Sub a b) (bc : Sub b c) : Sub a c.
Proof.
  revert ab. induction bc; intro ab.
  - exact ab.
  - apply SStem. exact (IHbc ab).
  - apply SForkL. exact (IHbc ab).
  - apply SForkR. exact (IHbc ab).
Qed.

Local Lemma valid_strict_sub {a b} (h : StrictSub a b) : Sub a b.
Proof.
  destruct h as [[x [-> h]]|[l [r [-> [h|h]]]]].
  - exact (SStem h).
  - exact (SForkL h).
  - exact (SForkR h).
Qed.

Local Lemma valid_sub_strict {a b c} (ab : Sub a b) (bc : StrictSub b c) : StrictSub a c.
Proof.
  destruct bc as [[x [-> h]]|[l [r [-> [h|h]]]]].
  - left. exists x. split; [reflexivity|exact (valid_sub_trans ab h)].
  - right. exists l, r. split; [reflexivity|left; exact (valid_sub_trans ab h)].
  - right. exists l, r. split; [reflexivity|right; exact (valid_sub_trans ab h)].
Qed.

Local Lemma valid_branch {rho n a b c} (yes : a = TLeaf -> EnvSat rho n b)
    (no : EnvSat rho n c) : EnvSat rho n (selT a b c).
Proof. destruct a; [exact (yes eq_refl)|exact no|exact no]. Qed.

(* Restrict outer induction hypotheses to descendants of the inner variable. *)
Lemma valid_ancestors_sound {rho n env x X facts Y}
    (he : EnvSat rho n env) (hx : Den rho x X) (bound : Sub Y X) (sat : ListSat rho n facts) :
    EnvSat (rho ++ (Y :: nil)) n (valid_ancestors_m facts env x (lenT rho)).
Proof.
  revert he. induction sat as [n|n l tail hl ht ih]; intro he.
  - exact (envSat_ext (ext_app rho (Y :: nil)) he).
  - cbn [valid_ancestors_m]. apply valid_branch; [intro test|exact (ih he)].
    destruct (and_inv test) as [tag sub].
    destruct (layer_inv4 hl (tree_eq_inv _ _ tag)) as [f [v [F [Z [j [-> [hf [hv old]]]]]]]].
    pose proof (strict_subterm_sound (deep_sound (es_entries _ _ _ he) hx)
      (deep_sound (es_entries _ _ _ he) hv) sub) as parent.
    assert (child : forall z, StrictSub z Y -> forall r, EvalsTo F z r -> ValidEff j r).
    { intros z h. exact (old z (valid_sub_strict (valid_sub_trans (valid_strict_sub h) bound) parent)). }
    exact (envSat_push (ih he) (LSValid _ _ (den_ext (ext_app rho (Y :: nil)) hf)
      (DSym _ (symAt_len rho Y nil)) child)).
Qed.

(* The symbolic result is fresh for the entire stack, so its denotation
   can be chosen independently of all earlier values. *)
Lemma strip_outer {rho n env st fs steps}
    (he : EnvSat rho n env) (hs : DenStack rho st fs)
    (test : selT (is_leaf_m st) TLeaf
      (tree_eq_m (eval_mach_m env steps (m_deliver_go_m st tFalse (TFork N2 (lenT rho))))
        (TStem (TFork N2 (lenT rho)))) = TLeaf)
    (pre : list Frame) (m : Machine) (r : Tree) :
    Reaches (appendStack (pre ++ fs) m) r <-> Reaches (appendStack pre m) r.
Proof.
  assert (pass : forall a, Reaches (mDeliver a fs) a).
  { intro a. destruct (or_inv test) as [empty|eq].
    - apply is_leaf_inv in empty. subst st. inversion hs; subst. apply reaches_done.
    - pose proof (ext_app rho (a :: nil)) as ex.
      pose proof (DSym _ (symAt_len rho a nil)) as fresh.
      destruct (eval_mach_sim (envSat_ext ex he) (sim_deliver (denStack_ext ex hs) fresh)
        (tree_eq_inv _ _ eq)) as [v [reached den]].
      rewrite <- (den_det fresh den) in reached. exact reached. }
  assert (append : appendStack (pre ++ fs) m = appendStack fs (appendStack pre m)).
  { destruct m as [v|f x stack].
    - exact (mDeliver_append pre v fs).
    - cbn [appendStack]. f_equal. induction stack; simpl; [reflexivity|now rewrite IHstack]. }
  rewrite append, reaches_append_iff. split.
  - intros [a [ha out]]. rewrite <- (mAdvance_det _ _ _ (pass a) out). exact ha.
  - intro hr. exists r. exact (conj hr (pass r)).
Qed.

Lemma seq_thunk_sound {rho n env st fs steps thunk}
    (he : EnvSat rho n env) (hs : DenStack rho st fs)
    (test : seq_thunk_m (TFork env (lenT rho)) st steps = TStem thunk) :
    exists t, Den rho thunk t /\ forall M r, Reaches (appendStack fs M) r <->
      exists a, Reaches M a /\ Seq a t r.
Proof.
  unfold seq_thunk_m in test. sel_hyp test shape htest; [|discriminate].
  destruct (and_inv shape) as [fork h].
  destruct (is_fork_inv fork) as [fr [tail ->]].
  destruct (and_inv h) as [head h1]. destruct (and_inv h1) as [fork2 empty].
  destruct (is_fork_inv fork2) as [second [outer et]].
  change (tail = TFork second outer) in et. subst tail.
  apply tree_eq_inv in head. change (fr = TFork N1 (TStem t_and_then)) in head.
  subst fr. cbn_p_in empty.
  inversion hs as [ | | fn tfn s frames df ds | | ]; subst.
  apply den_conc_inv in df. subst.
  inversion ds as [|a ta s0 fs0 da last| |b x tb tx s0 fs0 db dx last|]; subst; try discriminate htest.
  - injection htest as ->. exists ta. split; [exact da |].
    intros M r. rewrite (strip_outer (steps := steps) he last empty (FRes t_and_then :: FTo ta :: nil) M r).
    exact (and_then_to M ta r).
  - destruct (eval_mach_sim (steps := steps) he (sim_den (DMRun _ db dx (DSNil _))) htest)
      as [t [et ht]].
    exists t. split; [exact ht |]. intros M r.
    rewrite (strip_outer (steps := steps) he last empty (FRes t_and_then :: FS tb tx :: nil) M r).
    rewrite and_then_s. split.
    + intros [a0 [u [ha [eu seq]]]]. rewrite (evalsTo_det _ _ _ _ et eu).
      exists a0. exact (conj ha seq).
    + intros [a0 [ha seq]]. exists a0,t. exact (conj ha (conj et seq)).
Qed.

Definition resolved (env f : Tree) := resolve_head_m (pair_snd_m env) f.

Lemma sequence_at_find {env nx inv m p} (steps : Tree) {P : Tree -> Prop}
    (next : forall cur, P cur -> P (m_step_env_m env inv cur)) (hm : P m)
    (test : sequence_at_m steps (TFork env nx) inv m = TStem p) :
    exists cur fl t, P cur /\ pair_fst_m cur = N1 /\
      seq_thunk_m (TFork env nx) (pair_snd_m (pair_snd_m (pair_snd_m cur))) fl = TStem t /\
      p = TFork (resolved env (pair_fst_m (pair_snd_m cur)))
        (TFork (resolved env (pair_fst_m (pair_snd_m (pair_snd_m cur)))) t).
Proof.
  revert m hm test. induction steps as [| s ih | l _ s ih]; intros m hm test;
    cbn [sequence_at_m] in test; sel_hyp test tag first_test; try discriminate.
  all: sel_hyp first_test head sequence_result; try discriminate; try solve [exact (ih _ (next _ hm) sequence_result)].
  all: destruct (is_stem_inv head) as [thunk et]; rewrite et in sequence_result;
    exists m; eexists; exists thunk; split; [exact hm|]; split; [exact (tree_eq_inv _ _ (proj2 (and_inv tag)))|];
    split; [exact et | injection sequence_result as <-; reflexivity].
Qed.

Lemma sequence_at_miss {rho n env m r} steps
    (he : EnvSat rho n env) (hm : InvSim r rho m) :
    is_stem_m (sequence_at_m steps (TFork env (lenT rho)) tTrue m) <> TLeaf ->
    InvSim r rho (pair_snd_m (sequence_at_m steps (TFork env (lenT rho)) tTrue m)).
Proof.
  revert m hm. induction steps as [|s ih|l _ s ih]; intros m hm; cbn [sequence_at_m].
  all: refine (selT_ind (P := fun s => is_stem_m s <> TLeaf -> InvSim r rho (pair_snd_m s))
    (fun _ => _) (fun _ _ => _)); [|exact hm].
  all: refine (selT_ind (P := fun s => is_stem_m s <> TLeaf -> InvSim r rho (pair_snd_m s))
    (fun _ miss => _) (fun _ => _)); [exfalso; apply miss; reflexivity|].
  all: first [exact (fun _ => hm) | exact (ih _ (m_step_env_inv he hm))].
Qed.

Lemma sequence_at_sim {rho n env steps m M p}
    (he : EnvSat rho n env) (h : Sim rho m M)
    (test : sequence_at_m steps (TFork env (lenT rho)) tFalse m = TStem p) :
    exists f v thunk A x t, p = TFork f (TFork v thunk) /\ Den rho f A /\ Den rho v x /\ Den rho thunk t /\
      forall a r, EvalsTo A x a -> Seq a t r -> Reaches M r.
Proof.
  destruct (sequence_at_find (P := fun cur => Sim rho cur M) steps (fun _ => m_step_env_sim he) h test)
    as [cur [fl [thunk [[machine [hd hr]] [tag [et ->]]]]]].
  destruct hd as [|f x st F X fs hf hx hs|]; try discriminate tag.
  destruct (seq_thunk_sound he hs et) as [t [ht eqv]].
  do 6 eexists. split; [reflexivity|]. split; [exact (resolve_env_sound he hf)|].
  split; [exact (resolve_env_sound he hx)|]. split; [exact ht|].
  intros a r e seq. apply hr. apply (proj2 (eqv (MRun F X nil) r)).
  exact (ex_intro _ a (conj e seq)).
Qed.

Lemma sequence_at_inv {rho n env steps m r p}
    (he : EnvSat rho n env) (h : InvSim r rho m)
    (test : sequence_at_m steps (TFork env (lenT rho)) tTrue m = TStem p) :
    exists f v thunk A x t, p = TFork f (TFork v thunk) /\ Den rho f A /\ Den rho v x /\ Den rho thunk t /\
      exists a, EvalsTo A x a /\ Seq a t r.
Proof.
  destruct (sequence_at_find (P := InvSim r rho) steps (fun _ => m_step_env_inv he) h test)
    as [cur [fl [thunk [hi [tag [et ->]]]]]].
  destruct hi as [->|[machine [hd hr]]]; [discriminate tag|].
  destruct hd as [|f x st F X fs hf hx hs|]; try discriminate tag.
  destruct (seq_thunk_sound he hs et) as [t [ht eqv]].
  do 6 eexists. split; [reflexivity|]. split; [exact (resolve_env_sound he hf)|].
  split; [exact (resolve_env_sound he hx)|]. split; [exact ht|].
  exact (proj1 (eqv (MRun F X nil) r) hr).
Qed.

Lemma decoded_pair {sf} (hit : is_stem_m (decode_branch_fn_m sf) = TLeaf) :
    exists a b, decode_branch_fn_m sf = TStem (TFork a b).
Proof.
  destruct (is_stem_inv hit) as [p hp].
  rewrite hp. unfold decode_branch_fn_m in hp. sel_hyp_ hp hp1; [|discriminate].
  sel_hyp_ hp1 hp2; [|discriminate]. injection hp2 as <-. do 2 eexists. reflexivity.
Qed.

Lemma invert_stuck_sound {rho n env f x st F X fs r} tail
    (he : EnvSat rho n env) (hf : Den rho f F) (hx : Den rho x X) (hs : DenStack rho st fs)
    (hr : Reaches (MRun F X fs) r) (ok : EffUpK (BLo n) (BUp n) r) :
    EnvSat rho n (invert_base_m TLeaf (TFork env (lenT rho))
      (TFork N2 (TFork f (TFork x st))) tail).
Proof.
  destruct hs as [| a ta st' fs' ha hs' | sf SF st' fs' hsf hs' | b bx tb tx st' fs' hb hbx hs' | fg fx FG FX st' fs' hfg hfx hs'].
  { refine (selT_ind (P := EnvSat rho n) (c := v_is_eq1_m f) _ _).
    - exact (learn_eq_sound he hf hx hr ok).
    - intros _. exact (ty_assume_base_sound he hx hf (BUp_of_effUpK hr ok)). }
  2: {
    cbn [invert_base_m pair_fst_m pair_snd_m triT tree_eq_m is_leaf_m is_fork_m v_is_sym_m valid_goal_m selT].
    refine (selT_ind (P := EnvSat rho n) (c := selT (v_is_eq1_m f) (selT (is_leaf_m st') TLeaf tFalse) tFalse) _ (fun _ => he)).
    intro test. destruct (and_inv test) as [eq h1]. destruct (and_inv h1) as [empty _].
    apply is_leaf_inv in empty. subst st'. inversion hs'; subst.
    sel_goal hit; [|exact he].
    destruct (decoded_pair hit) as [a [b decode]]. rewrite decode. cbn_p.
    destruct (decode_branch_fn_sound decode hsf) as [A [B [ha [hb [yes no]]]]].
    destruct (v_eq1_sound eq hf) as [Y [hy ->]].
    destruct (reaches_evals_inv hr) as [z [ez rest]].
    rewrite (evalsTo_det _ _ _ _ ez (tree_eq_l2 Y X)) in rest.
    sel_goal neg.
    - assert (ne : Y <> X).
      { intro e. subst Y. rewrite tree_eq_refl in rest.
        rewrite (tree_eq_inv _ _ (proj1 (and_inv neg))) in ha.
        rewrite (evalsTo_det _ _ _ _ rest yes), (den_conc_inv ha) in ok. inversion ok. }
      sel_goal conflict.
      + exfalso. exact (ne (proj1 (check_eq_sound he hy hx) (is_leaf_inv conflict))).
      + exact (envSat_push he (LSNeq _ _ hy hx ne)).
    - sel_goal pos; [|exact he]. destruct (Tree_eq_dec Y X) as [->|ne].
      + exact (assume_eq_pair_sound he hy hx).
      + rewrite (tree_eq_ne ne) in rest.
        rewrite (tree_eq_inv _ _ (proj2 (and_inv pos))) in hb.
        rewrite (evalsTo_det _ _ _ _ rest (no tFalse ltac:(discriminate))), (den_conc_inv hb) in ok.
        inversion ok. }
  all: cbn [invert_base_m pair_fst_m pair_snd_m triT tree_eq_m is_leaf_m is_fork_m v_is_sym_m valid_goal_m selT];
    destruct (v_is_eq1_m f), st'; exact he.
Qed.

Lemma Ops_invert_sound {rho n env m r} (steps tail : Tree)
    (he : EnvSat rho n env) (hi : InvSim r rho m) (ok : EffUpK (BLo n) (BUp n) r) :
    EnvSat rho n (invert_base_m steps (TFork env (lenT rho)) m tail).
Proof.
  revert m env tail he hi. induction steps as [|s ih|l _ s ih]; intros m env tail he hi;
    pose proof hi as orig; destruct hi as [->|[mach [hd hr]]]; try exact he.
  all: destruct hd as [v t hv|f x st F X fs hf hx hs|f x st F X fs hf hx hs].
  all: try solve [rewrite (mAdvance_det _ _ _ hr (reaches_done _)) in ok;
    exact (ty_result_sound he (resolve_env_sound he hv) ok)].
  all: try solve [exact (invert_stuck_sound tail he hf hx hs hr ok)].
  all: assert (next : EnvSat rho n (selT (selT tail (selT (is_leaf_m st) (v_is_sym_m x) tFalse) tFalse)
      (ty_assume_base_m (TFork env (lenT rho)) f x) env)).
  all: try solve [sel_goal test; [|exact he];
    pose proof (is_leaf_inv (proj1 (and_inv (proj2 (and_inv test))))) as empty;
    subst st; inversion hs; subst;
    exact (ty_assume_base_sound he hx hf (BUp_of_effUpK hr ok))].
  all: first [exact next | cbn [invert_base_m pair_fst_m pair_snd_m triT tree_eq_m is_leaf_m selT];
    exact (ih _ _ _ next (m_step_env_inv next orig))].
Qed.

Lemma decompose_sound {rho n env steps f v A x} (go : Tree) (goM : Tree -> Tree)
    (he : EnvSat rho n env) (hf : Den rho f A) (hv : Den rho v x) (up : BUp (S n) A x)
    (learn : forall m r p, InvSim r rho m -> EffUpK (BLo n) (BUp n) r ->
      sequence_at_m steps (TFork env (lenT rho)) tTrue m = TStem p -> EnvSat rho n (goM p)) :
    EnvSat rho n (decompose_m go goM (TFork env (lenT rho)) steps f v).
Proof.
  destruct up as [[r [e good]] _].
  pose proof (m_step_core_inv (resolve_env_sound he hf) (resolve_env_sound he hv) (DSNil _) e) as inv.
  unfold decompose_m.
  sel_goal hit; [|sel_goal_; [exact he|exact (Ops_invert_sound steps tTrue he inv good)]].
  destruct (is_stem_inv hit) as [p parts]. rewrite parts.
  exact (learn _ _ _ inv good parts).
Qed.

Lemma learn_sequence_sound {rho n env steps m r p} (fuel : Tree)
    (he : EnvSat rho n env) (inv : InvSim r rho m) (good : EffUpK (BLo n) (BUp n) r)
    (parts : sequence_at_m steps (TFork env (lenT rho)) tTrue m = TStem p) :
    EnvSat rho n (learn_sequence_base_m fuel (TFork env (lenT rho)) steps p).
Proof.
  revert env m r p he inv good parts.
  induction fuel as [|s ih|l _ s ih]; intros env m r p he inv good parts;
    destruct (sequence_at_inv he inv parts) as [f [v [thunk [A [X [t [-> [hf [hx [hd [a [first seq]]]]]]]]]]]];
    destruct (EffUpK_and_then_inv seq good) as [left [y [ey right]]];
    pose proof (BUp_of_effUpK first left) as up;
    pose proof (ty_assume_base_sound he hx hf up) as base;
    assert (tail : InvSim y rho (TFork N1 (TFork thunk (TFork (TStem TLeaf) TLeaf)))).
  all: try solve [right; eexists; split; [exact (DMRun _ hd (DConc _ tTrue) (DSNil _))|exact ey]].
  1: { cbn [learn_sequence_base_m].
    pose proof (Ops_invert_sound steps tTrue base tail right) as final.
    exact final. }
  all: pose (head := TFork (ty_assume_base_m (TFork env (lenT rho)) f v) (lenT rho));
    pose proof (decompose_sound (steps := steps) (learn_sequence_base_c3 s head steps)
      (learn_sequence_base_m s head steps) base hf hx up
      (fun m r p => ih _ m r p base)) as nested;
    pose proof (selT_ind (P := EnvSat rho n) (c := (selT (selT (is_stem_m v) tFalse TLeaf) (selT (v_is_stem_m v) TLeaf (v_is_fork_m v)) tFalse))
      (fun _ => nested) (fun _ => base)) as next;
    cbn [learn_sequence_base_m].
  all: try (refine (selT_ind (P := EnvSat rho n) _ _);
    [intro hit; destruct (is_stem_inv hit) as [p result]; rewrite result;
     exact (ih _ _ _ _ next tail right result)|intro]).
  all: pose proof (Ops_invert_sound steps tTrue next tail right) as final;
    exact final.
Qed.

Lemma inv_step_sound {rho n env m r} steps
    (he : EnvSat rho n env) (hi : InvSim r rho m) (ok : EffUpK (BLo n) (BUp n) r) :
    EnvSat rho n (inv_step_m steps (TFork env (lenT rho)) m).
Proof.
  unfold inv_step_m. sel_goal hit.
  - destruct (is_stem_inv hit) as [p parts]. rewrite parts.
    exact (learn_sequence_sound (natToTree 8) he hi ok parts).
  - exact (Ops_invert_sound steps tFalse he (sequence_at_miss steps he hi hit) ok).
Qed.

Lemma split_facts_sound {rho n facts env u}
    (hs : ListSat rho (S n) facts) (he : EnvSat rho n env) :
    EnvSat rho n (split_facts_m facts (TFork env (lenT rho)) u).
Proof.
  revert env he. induction facts as [|c ih|l _ rest ih]; intros env he; [exact he|inversion hs|].
  inversion hs as [|m entry xs hl tail]; subst.
  cbn [split_facts_m pair_fst_m pair_snd_m triT].
  apply (ih tail). sel_goal test; [|exact he].
  destruct (and_inv test) as [tag key].
  destruct (layer_inv8 hl (tree_eq_inv _ _ tag)) as [v [P [x [T [-> [hv [ht up]]]]]]].
  refine (decompose_sound (steps := natToTree 512) _ _ he ht hv up _).
  intros m r p. exact (learn_sequence_sound (natToTree 8) he (m := m) (r := r) (p := p)).
Qed.

Lemma after_subst_sound {rho n env next}
    (before : EnvSat rho (S n) env) (he : EnvSat rho n next) :
    EnvSat rho n (after_subst_m (TFork env (lenT rho)) next).
Proof.
  unfold after_subst_m.
  exact (selT_ind (P := EnvSat rho n)
    (fun _ => split_facts_sound (es_entries _ _ _ before) he)
    (fun _ => he)).
Qed.

Lemma ty_assume_sound {rho n env tv T x}
    (he : EnvSat rho (S n) env) (ht : Den rho tv T) (up : BUp (S n) T x) :
    EnvSat (rho ++ x :: nil) n (ty_assume_m env tv (lenT rho)).
Proof.
  pose proof (ext_app rho (x :: nil)) as ex.
  pose proof (envSat_ext ex he) as he'.
  pose proof (after_subst_sound he' (ty_assume_base_sound (envSat_le (le_S _ _ (le_n n)) he')
    (DSym _ (symAt_len rho x nil)) (den_ext ex ht) up)) as h.
  rewrite lenT_snoc in h. exact h.
Qed.

(* Only a tail call with an empty stack can seed the strict-subterm hypothesis. *)
Lemma Ops_ind_valid_sound {n N go goM rho env j m steps k}
    (lt : n < N) (ok : GoOk n goM)
    (h : ind_valid_m go goM (TFork env (lenT rho)) j m steps k = TLeaf) :
    forall root, GoalOk N rho env (TFork N1 (TFork j (TFork root m))).
Proof.
  intros root he lvl hj r inv. change (j = natToTree lvl) in hj. subst j. cbn_p_in inv.
  pose proof (envSat_le lt he) as he0.
  pose proof (m_steps_env_inv he0 steps inv) as hi.
  unfold ind_valid_m in h. cbn_p_in h.
  destruct (and_inv h) as [cond body].
  destruct (and_inv cond) as [rfk cond1].
  destruct (and_inv cond1) as [runTag empty].
  remember (m_steps_env_go_m steps env TLeaf m) as cur in hi, rfk, runTag, empty, body.
  destruct hi as [->|[mach [hd hr]]]; [discriminate|].
  assert (hsame : DenMach rho (selT (v_is_sym_m cur) (TFork N1 (pair_snd_m cur)) cur) mach).
  { destruct hd; [apply DMDone|apply DMRun|apply DMRun]; assumption. }
  remember (selT (v_is_sym_m cur) (TFork N1 (pair_snd_m cur)) cur) as run in hsame, rfk, runTag, empty, body.
  destruct hsame as [|f x st F X fs hf hx hst|f x st F X fs hf hx hst]; [discriminate| |];
    change (is_leaf_m st = TLeaf) in empty; apply is_leaf_inv in empty; subst st; inversion hst; subst;
    assert (all : forall y, Sub y X -> forall r, EvalsTo F y r -> ValidEff lvl r);
    try solve [exact (all X (SRefl X) r hr)].
  all: apply (strictSub_ind (P := fun y => Sub y X -> forall out, EvalsTo F y out -> ValidEff lvl out)); intros y ih bound out ey;
    pose proof (ext_app rho (y :: nil)) as ex;
    pose proof (DSym _ (symAt_len rho y nil)) as sym;
    pose proof (den_ext ex hf) as funDen;
    pose proof (valid_ancestors_sound he0 hx bound (es_entries _ _ _ he0)) as prior;
    pose proof (envSat_push prior (LSValid _ _ funDen sym
      (fun z h => ih z h (valid_sub_trans (valid_strict_sub h) bound)))) as he1;
    cbn_p_in body; rewrite <- (lenT_snoc rho y) in body;
    pose proof (after_subst_sound he1 (ty_assume_base_sound (envSat_le (le_S _ _ (le_n n)) he1) sym (DConc _ t_Tree)
      (BUp_of_effUpK (tree_total y) (KTrue _ _)))) as fresh;
    rewrite lenT_snoc in fresh;
    exact (ok _ _ _ k body fresh lvl eq_refl out (m_step_core_inv funDen sym (DSNil _) ey)).
Qed.

Lemma Ops_fn_call_sound {N0 N : nat} {go : Tree} {goM : Tree -> Tree}
  {env goal f A fam x steps pf_x k tf TA TF : Tree} {rho : list Tree}
  (hlt : N0 < N) (hgo : GoOk N0 goM) (hE : EnvSat rho N env)
  (hf : Den rho f tf) (hA : Den rho A TA) (hF : Den rho fam TF)
  (hcall : forall tx, Den rho x tx -> BLo N TA tx -> forall B, EvalsTo TF tx B ->
    exists y, EvalsTo tf tx y /\ BUp N B y)
  (h : fn_call_m go goM (TFork env (lenT rho)) goal f A fam x steps pf_x k = TLeaf) :
  GoalOk N rho env goal.
Proof.
  unfold fn_call_m in h. cbn_p_in h.
  sel_hyp h hwf h1; [| discriminate h1].
  destruct (v_wf_den hwf) as [tx hx].
  sel_hyp h1 hgoX hrest; [| discriminate hrest].
  pose proof (envSat_le (le_of_lt_n hlt) hE) as hE0.
  pose proof (goal_call_sound (hgo rho env _ pf_x hgoX hE0) hA hx) as hloX.
  sel_hyp hrest hstem hck; [| discriminate hck].
  destruct (is_stem_inv hstem) as [rv hrv].
  destruct (eval_mach_sim hE0 (sim_den (DMRun _ hF hx (DSNil _))) hrv) as [B [hFB hB]].
  destruct (hcall tx hx (BLo_le hlt TA tx hloX) B hFB) as [y [hfy hBy]].
  pose proof (ext_app rho (y :: nil)) as ex.
  pose proof (envSat_ext ex (envSat_le hlt hE)) as hEext.
  pose proof (envSat_le (le_S _ _ (le_n N0)) hEext) as hEn.
  pose proof (den_ext ex hB) as hB'.
  pose proof (BUp_le hlt B y hBy) as hBy'.
  assert (hEnv0 : EnvSat (rho ++ y :: nil) N0
      (selT (v_k_shaped_m f) (ty_assume_base_m (TFork env (lenT (rho ++ y :: nil))) rv (v_right_m f)) env)).
  { refine (selT_ind (P := EnvSat (rho ++ y :: nil) N0) _ (fun _ => hEn)).
    intro hk. destruct (v_k_shaped_sound hk hf) as [w [-> hw]].
    pose proof (evalsTo_det _ _ _ _ hfy (evals_K w tx)) as hwy.
    rewrite hwy in hBy'.
    exact (ty_assume_base_sound hEn (den_ext ex hw) hB' hBy'). }
  pose proof (ty_assume_base_sound hEnv0 (DSym _ (symAt_len rho y nil)) hB' hBy') as hEnv1.
  pose proof (after_subst_sound hEext hEnv1) as hAfter.
  pose proof (envSat_push hAfter
      (LSMemo _ _ (den_ext ex hf) (den_ext ex hx) (symAt_len rho y nil) hfy)) as hE2.
  rewrite hrv in hck. cbn_p_in hck. rewrite <- (lenT_snoc rho y) in hck.
  intros _. pose proof (le_of_lt_n hlt) as le.
  exact (GoalResult_weaken ex le
    (hgo (rho ++ y :: nil) _ goal k hck hE2)).
Qed.

(* ================================================================ *)
(* 3. Handler 1: `Ops.pure_step`                                    *)
(* ================================================================ *)

Lemma env_has_type_sound {rho n env vv tv} (he : EnvSat rho n env)
    (has : env_has_pair_m (pair_snd_m env) N8 vv tv = TLeaf) :
    exists x T, Den rho vv x /\ Den rho tv T /\ BUp n T x.
Proof.
  destruct (has_pair_sat (es_entries _ _ _ he) has) as [l [hl [tag [key val]]]].
  destruct (layer_inv8 hl tag) as [v [t [x [T [-> [hv [ht up]]]]]]].
  cbn_p_in key. cbn_p_in val. subst vv tv. exists x,T. exact (conj hv (conj ht up)).
Qed.

Lemma tail_call {rho n env m M} (he : EnvSat rho n env) (sm : Sim rho m M)
    (run : valid_goal_m m = TLeaf) (empty : is_leaf_m (pair_snd_m (pair_snd_m (pair_snd_m m))) = TLeaf) :
    exists T x, Den rho (resolved env (pair_fst_m (pair_snd_m m))) T /\
      Den rho (resolved env (pair_fst_m (pair_snd_m (pair_snd_m m)))) x /\
      forall r, EvalsTo T x r -> Reaches M r.
Proof.
  destruct sm as [mach [hd hr]]. destruct hd as [|f x st F X fs hf hx hs|]; try discriminate run.
  apply is_leaf_inv in empty. cbn_p_in empty. subst st. inversion hs; subst.
  exists F,X. exact (conj (resolve_env_sound he hf) (conj (resolve_env_sound he hx) hr)).
Qed.

Lemma transfer_sim {rho n env m M p} (he : EnvSat rho n env) (sm : Sim rho m M)
    (steps : Tree) (e : transfer_scan_m steps env m = TStem p) :
    exists tv vv T x, p = TFork tv vv /\ Den rho tv T /\ Den rho vv x /\
      env_has_pair_m (pair_snd_m env) N8 vv tv = TLeaf /\
      forall r, EvalsTo T x r -> Reaches M r.
Proof.
  revert m sm e. induction steps as [|s ih|l _ s ih]; intros m sm e;
    cbn [transfer_scan_m] in e; sel_hyp e run h; try discriminate h.
  all: sel_hyp h both out; try discriminate out; try solve [exact (ih _ (m_step_env_sim he sm) out)].
  all: destruct (and_inv both) as [empty has]; destruct (tail_call he sm run empty) as [T [x [ht [hx back]]]];
    injection out as <-; do 4 eexists; split; [reflexivity|exact (conj ht (conj hx (conj has back)))].
Qed.

Definition effectMach (env goal steps : Tree) : Tree :=
  selT (valid_goal_m goal)
    (m_steps_env_go_m steps env TLeaf (pair_snd_m (pair_snd_m (pair_snd_m goal))))
    (m_steps_env_go_m steps env (TStem TLeaf) (to_call_m steps env (pair_snd_m goal))).

Lemma effect_done {rho n env goal steps v}
    (he : EnvSat rho n env) (mode : valid_goal_m goal <> TLeaf)
    (done : effectMach env goal steps = TFork TLeaf v)
    (prove : forall r, Den rho (resolved env v) r -> EffLoK (BLo n) (BUp n) r) :
    GoalResult n rho goal.
Proof.
  unfold effectMach in done. rewrite (selT_neg mode) in done.
  unfold GoalResult. rewrite (valid_neg mode). intros M sm.
  pose proof (m_steps_env_sim he steps (to_call_sim he steps sm)) as fin.
  rewrite done in fin. destruct (sim_done_inv fin) as [r [hr hd]].
  exists r. exact (conj hr (prove r (resolve_env_sound he hd))).
Qed.

Lemma close_goal_sound {rho n env goal steps} (he : EnvSat rho n env)
    (h : close_goal_m (TFork env (lenT rho)) goal steps = TLeaf) :
    GoalResult n rho goal.
Proof.
  unfold close_goal_m in h. change (pair_fst_m (TFork env (lenT rho))) with env in h. rename h into test.
  destruct (Tree_eq_dec (valid_goal_m goal) TLeaf) as [mode|mode].
  - rewrite !(selT_pos mode) in test. destruct (tagged_inv mode) as [args ->].
    intros j hj r inv. pose proof (m_steps_env_inv he steps inv) as hi.
    change (pair_fst_m args = natToTree j) in hj.
    change (pair_snd_m (TFork N1 args)) with args in test, hi.
    rewrite hj in test.
    remember (m_steps_env_go_m steps env TLeaf (pair_snd_m (pair_snd_m args))) as cur in hi, test.
    destruct hi as [->|[M [hd hr]]]; [discriminate|].
    destruct hd as [v t hv|f x st F X fs hf hx hs|f x st F X fs hf hx hs].
    + rewrite (mAdvance_det _ _ _ hr (reaches_done _)).
      exact (valid_ordinary (ordinary_sound (resolve_env_sound he hv) test)).
    + exact (valid_call_sound (j := j) he hf hx hs hr test).
    + exact (valid_call_sound (j := j) he hf hx hs hr test).
  - rewrite !(selT_neg mode) in test. destruct (and_inv test) as [done chk].
    destruct (tagged_leaf_inv done) as [v et]. rewrite et in chk.
    assert (ed : effectMach env goal steps = TFork TLeaf v) by (unfold effectMach; rewrite (selT_neg mode); exact et).
    apply (effect_done he mode ed). intros r hd. destruct (or_inv chk) as [t|t].
    + apply tree_eq_inv in t. change (resolved env v = TStem tTrue) in t.
      rewrite t in hd. rewrite (den_conc_inv hd). apply KTrue.
    + apply tree_eq_inv in t. change (resolved env v = TStem (tEffPure tTrue)) in t.
      rewrite t in hd. rewrite (den_conc_inv hd). apply KEffTrue.
Qed.

Strategy 0 [resolve_head_m].
Lemma resolve_inv {rho n xs} (sat : ListSat rho n xs) :
    forall {v t}, Den rho (resolve_head_m xs v) t -> Den rho v t.
Proof.
  induction sat as [|m l e hl _ ih]; intros v t h; [exact h|].
  cbn [resolve_head_m] in h.
  destruct (v_is_sym_m v); [|exact h|exact h].
  cbn [selT] in h.
  destruct (selT _ _ (TStem TLeaf)) eqn:cond; [|exact (ih _ _ h)|exact (ih _ _ h)].
  destruct (and_inv cond) as [tag et].
  destruct (layer_inv1 hl (tree_eq_inv _ _ tag)) as [u [w [x [-> [hu hw]]]]].
  pose proof (den_det (ih _ _ h) hw) as ->. apply ih.
  rewrite (tree_eq_inv _ _ et). exact (DSym _ hu).
Qed.
Strategy opaque [resolve_head_m].

Lemma shape_choice {rho x} (arm : Tree -> Tree -> Tree -> Tree) (k : Tree)
    (checks : selT (arm (TStem TLeaf) (lenT rho) (pair_fst_m k))
      (selT (arm (v_stem_m (TFork N2 (lenT rho))) (TFork TLeaf (lenT rho)) (pair_fst_m (pair_snd_m k)))
        (arm (v_fork_m (TFork N2 (lenT rho)) (TFork N2 (TFork TLeaf (lenT rho))))
          (TFork TLeaf (TFork TLeaf (lenT rho))) (pair_snd_m (pair_snd_m k))) tFalse) tFalse = TLeaf) :
    exists sigma v pf, Ext rho sigma /\ Den sigma v x /\ arm v (lenT sigma) pf = TLeaf.
Proof.
  destruct (and_inv checks) as [zero rest]. destruct (and_inv rest) as [one two].
  destruct x as [|c|a b].
  - do 3 eexists. exact (conj (ext_refl _) (conj (DConc _ TLeaf) zero)).
  - rewrite <- (lenT_snoc rho c) in one.
    do 3 eexists. exact (conj (ext_app rho (c :: nil))
      (conj (den_v_stem (DSym _ (symAt_len rho c nil))) one)).
  - rewrite <- (lenT_snoc2 rho a b) in two.
    do 3 eexists. exact (conj (ext_app rho (a :: b :: nil))
      (conj (den_v_fork (DSym _ (symAt_len rho a (b :: nil))) (DSym _ (symAt_len1 rho a b nil))) two)).
Qed.

Definition split3_arm env u goM goal v nx pf :=
  let e := TFork (pair_fst_m env) (TFork (TFork N1 (TFork u v)) (pair_snd_m env)) in
  goM (TFork (TFork (split_facts_m (pair_snd_m env) (TFork e nx) env) nx) (TFork goal pf)) : Tree.

Lemma split3_sound {n N go goM rho env goal u W k}
    (lt : n < N) (ok : GoOk n goM) (he : EnvSat rho N env) (hu : symAt rho u = Some W)
    (h : split3_m go goM env u (lenT rho) goal k = TLeaf) :
    GoalResult N rho goal.
Proof.
  unfold split3_m in h.
  destruct (and_inv h) as [_ h1]. destruct (and_inv h1) as [_ checks].
  destruct (shape_choice (rho := rho) (x := W) (split3_arm env u goM goal) k checks)
    as [sigma [v [pf [ex [hv call]]]]].
  unfold split3_arm in call. pose proof (le_of_lt_n lt) as le.
  exact (GoalResult_weaken ex le (ok _ _ _ _ call
    (split_facts_sound (listSat_ext ex (es_entries _ _ _ (envSat_le lt he)))
      (envSat_push (envSat_ext ex (envSat_le le he)) (LSSubst _ _ (symAt_ext ex hu) hv))))).
Qed.

Lemma split_eq_sound {n N goM rho env goal a b A B} k
    (lt : n < N) (ok : GoOk n goM) (he : EnvSat rho N env) (ha : Den rho a A) (hb : Den rho b B)
    (checks : selT (goM (TFork (TFork (split_facts_m (pair_snd_m env) (TFork (assume_eq_pair_m env a b) (lenT rho)) env) (lenT rho))
        (TFork goal (pair_fst_m k))))
      (goM (TFork (TFork (split_facts_m (pair_snd_m env) (TFork (TFork (pair_fst_m env) (TFork (TFork N10 (TFork a b)) (pair_snd_m env))) (lenT rho)) env) (lenT rho))
        (TFork goal (pair_snd_m k)))) tFalse = TLeaf) :
    GoalResult N rho goal.
Proof.
  pose proof (le_of_lt_n lt) as le. pose proof (envSat_le le he) as he0.
  destruct (and_inv checks) as [yes no].
  apply (GoalResult_weaken (ext_refl _) le).
  destruct (Tree_eq_dec A B) as [->|ne].
  - exact (ok _ _ _ _ yes (split_facts_sound (es_entries _ _ _ (envSat_le lt he))
      (assume_eq_pair_sound he0 ha hb))).
  - exact (ok _ _ _ _ no (split_facts_sound (es_entries _ _ _ (envSat_le lt he))
      (envSat_push he0 (LSNeq _ _ ha hb ne)))).
Qed.

Definition hyp_arm env u q st steps goM goal v nx pf :=
  let e := TFork (pair_fst_m env) (TFork (TFork N1 (TFork u v)) (pair_snd_m env)) in
  goM (TFork (TFork (split_facts_m (pair_snd_m env)
    (TFork (inv_step_m steps (TFork e nx) (m_step_core_go_m TLeaf q v st)) nx) env) nx) (TFork goal pf)) : Tree.

Lemma hyp_arm_sound {rho sigma n env u q st steps v Q W fs r}
    (he : EnvSat rho (S n) env) (ex : Ext rho sigma) (hu : symAt rho u = Some W)
    (hq : Den rho q Q) (hs : DenStack rho st fs) (hv : Den sigma v W)
    (hr : Reaches (MRun Q W fs) r) (good : EffUpK (BLo n) (BUp n) r) :
    EnvSat sigma n (split_facts_m (pair_snd_m env)
      (TFork (inv_step_m steps (TFork (TFork (pair_fst_m env) (TFork (TFork N1 (TFork u v)) (pair_snd_m env))) (lenT sigma))
        (m_step_core_go_m TLeaf q v st)) (lenT sigma)) env).
Proof.
  refine (split_facts_sound (listSat_ext ex (es_entries _ _ _ he)) _).
  exact (inv_step_sound steps
    (envSat_push (envSat_ext ex (envSat_le (le_S _ _ (le_n n)) he))
      (LSSubst _ _ (symAt_ext ex hu) hv))
    (m_step_core_inv (den_ext ex hq) hv (denStack_ext ex hs) hr) good).
Qed.

Lemma learn_pos_sound {rho n env q w tq tw}
    (hE : EnvSat rho n env) (hq : Den rho q tq) (hw : Den rho w tw) (hev : EvalsTo tq tw tTrue) :
    EnvSat rho n (selT (v_is_eq1_m q) (assume_eq_pair_m env (pair_snd_m q) w)
      (selT (v_is_sym_m w) (TFork (pair_fst_m env) (TFork (TFork N3 (TFork w q)) (pair_snd_m env))) env)).
Proof.
  sel_goal hteq.
  - destruct (v_eq1_sound hteq hq) as [tb [hfb ->]].
    pose proof (evalsTo_det _ _ _ _ hev (tree_eq_l2 tb tw)) as htr.
    pose proof (tree_eq_inv _ _ (eq_sym htr)) as ->.
    exact (assume_eq_pair_sound hE hfb hw).
  - sel_goal hsym; [| exact hE].
    destruct (v_is_sym_inv hsym) as [u ->].
    exact (envSat_push hE (LSPred _ _ hw hq hev)).
Qed.

Lemma learn_neg_sound {rho n env q w tq tw r}
    (hE : EnvSat rho n env) (hq : Den rho q tq) (hw : Den rho w tw)
    (hev : EvalsTo tq tw r) (hne : r <> TLeaf) :
    EnvSat rho n (selT (v_is_eq1_m q) (TFork (pair_fst_m env) (TFork (TFork N10 (TFork (pair_snd_m q) w)) (pair_snd_m env))) env).
Proof.
  sel_goal h; [| exact hE].
  destruct (v_eq1_sound h hq) as [tx [hx ->]].
  refine (envSat_push hE (LSNeq _ _ hx hw _)).
  intro E. subst tw. apply hne.
  exact (eq_trans (evalsTo_det _ _ _ _ hev (tree_eq_l2 tx tx)) (tree_eq_refl tx)).
Qed.

Lemma step_hyp_sound {n N go goM rho env goal u P steps k}
    (lt : n < N) (ok : GoOk n goM)
    (h : step_hyp_m go goM (TFork env (lenT rho)) goal u P steps k = TLeaf) :
    GoalOk N rho env goal.
Proof.
  intro he. pose proof (le_of_lt_n lt) as le.
  pose proof (envSat_le le he) as he0.
  assert (cont : forall e pf, goM (TFork (TFork (after_subst_m (TFork env (lenT rho)) e) (lenT rho)) (TFork goal pf)) = TLeaf ->
      EnvSat rho n e -> GoalResult N rho goal).
  { intros e pf yes sat. exact (GoalResult_weaken (ext_refl _) le
      (ok _ _ _ _ yes (after_subst_sound (envSat_le lt he) sat))). }
  unfold step_hyp_m in h. cbn_p_in h.
  destruct (and_inv h) as [has check].
  assert (source : exists x T, Den rho (TFork N2 u) x /\ Den rho P T /\ BUp (S n) T x).
  { destruct (or_inv has) as [typed|h1].
    - exact (env_has_type_sound (envSat_le lt he) typed).
    - destruct (or_inv h1) as [typed|pred].
      + destruct (env_has_type_sound (envSat_le lt he) typed) as [x [T [hx [ht up]]]].
        exists x,T. exact (conj (resolve_inv (es_entries _ _ _ he) hx) (conj ht up)).
      + destruct (has_pair_sat (es_entries _ _ _ he) pred) as [l [hl [tag [key val]]]].
        destruct (layer_inv3 hl tag) as [v [t [x [T [-> [hx [ht e]]]]]]].
        cbn_p_in key. cbn_p_in val. subst v t.
        exists x,T. exact (conj hx (conj ht (BUp_of_effUpK e (KTrue _ _)))). }
  destruct source as [x [T [hx [ht [[r [e good]] _]]]]].
  assert (inv : InvSim r rho (m_step_core_go_m TLeaf (resolve_head_m (pair_snd_m env) P) (resolve_head_m (pair_snd_m env) (TFork N2 u)) TLeaf)).
  { exact (m_step_core_inv (resolve_env_sound he ht) (resolve_env_sound he hx) (DSNil _) e). }
  sel_hyp check some test.
  - destruct (is_stem_inv some) as [p parts].
    rewrite parts in test. exact (cont _ _ test (learn_sequence_sound (natToTree 8) he0 inv good parts)).
  - pose proof (sequence_at_miss steps he0 inv some) as hi.
    unfold tTrue in hi.
    remember (pair_snd_m (sequence_at_m steps (TFork env (lenT rho)) TLeaf
      (m_step_core_go_m TLeaf (resolve_head_m (pair_snd_m env) P) (resolve_head_m (pair_snd_m env) (TFork N2 u)) TLeaf))) as cur in hi, test.
    sel_hyp test tri alternatives.
    { destruct (and_inv tri) as [_ tri1].
      destruct (and_inv tri1) as [stuck tri2].
      destruct (and_inv tri2) as [_ tri3].
      destruct (and_inv tri3) as [_ tri4].
      destruct (and_inv tri4) as [_ desc].
      destruct hi as [->|[machine [hd hr]]]; [discriminate desc|].
      destruct hd as [| |q w stack Q W fs hq hw hs]; try discriminate stuck.
      cbn_p_in desc. destruct (v_is_sym_inv (proj1 (and_inv desc))) as [i ->].
      destruct (and_inv (proj2 (and_inv alternatives))) as [_ checks].
      destruct (shape_choice (rho := rho) (x := W) (hyp_arm env i q stack steps goM goal) k checks)
        as [sigma [v [pf [ex [hv call]]]]].
      unfold hyp_arm in call.
      exact (GoalResult_weaken ex le (ok _ _ _ _ call
        (hyp_arm_sound (envSat_le lt he) ex (den_sym_inv hw) hq hs hv hr good))). }
    sel_hyp alternatives branch test2; [exact (cont _ _ test2 (Ops_invert_sound TLeaf tFalse he0 hi good))|].
    sel_hyp test2 frame check1; [|discriminate].
    destruct (and_inv check1) as [_ check2]. destruct (and_inv check2) as [_ decode].
    sel_hyp decode issome branches; [|discriminate].
    destruct (and_inv branches) as [_ both]. destruct (and_inv both) as [yes no].
    destruct hi as [->|[machine [hd hr]]]; [discriminate frame|].
    destruct hd as [| |q w st Q W fs hq hw hs]; try solve [exfalso; apply branch; reflexivity].
    destruct hs as [| |sf sf' st' fs' hfn hs'| |]; try discriminate frame.
    cbn_p_in issome. cbn_p_in yes. cbn_p_in no.
    destruct (decoded_pair issome) as [a [b hp]]. rewrite hp in yes, no.
    destruct (decode_branch_fn_sound hp hfn) as [t [f [hdt [hdf [et ef]]]]].
    destruct (reaches_evals_inv hr) as [z [ez hz]]. cbn [mDeliver] in hz.
    destruct (reaches_evals_inv hz) as [y [ey hy]].
    destruct (Tree_eq_dec z tTrue) as [->|ne].
    + rewrite (evalsTo_det _ _ _ _ ey et) in hy.
      exact (cont _ _ yes (inv_step_sound steps (learn_pos_sound he0 hq hw ez)
        (inv_deliver hs' hdt hy) good)).
    + rewrite (evalsTo_det _ _ _ _ ey (ef z ne)) in hy.
      exact (cont _ _ no (inv_step_sound steps (learn_neg_sound he0 hq hw ez ne)
        (inv_deliver hs' hdf hy) good)).
Qed.

Lemma split_valid_sound {n N go goM rho env goal steps k}
    (lt : n < N) (ok : GoOk n goM)
    (h : split_valid_m go goM (TFork env (lenT rho)) goal steps k = TLeaf) :
    GoalOk N rho env goal.
Proof.
  intro he. unfold split_valid_m in h. cbn_p_in h.
  sel_hyp h mode test; [|discriminate].
  destruct (tagged_inv mode) as [args ->]. intros j hj r inv.
  pose proof (m_steps_env_inv he steps inv) as hi.
  remember (m_steps_env_go_m steps env TLeaf (pair_snd_m (pair_snd_m (pair_snd_m (TFork N1 args))))) as m in hi, test.
  destruct hi as [->|[machine [hd hr]]]; [discriminate test|].
  destruct hd as [v V hv| |q w st Q W fs hq hw hs]; [|discriminate test|].
  - sel_hyp_ test done; [discriminate|]. sel_hyp_ done body; [|discriminate].
    destruct (and_inv body) as [desc next].
    destruct (v_is_sym_inv (proj1 (and_inv desc))) as [u eq].
    pose proof (resolve_env_sound he hv) as den. cbn_p_in eq. cbn_p_in next.
    rewrite eq in next.
    change (resolve_head_m (pair_snd_m env) v = TFork N2 u) in eq.
    rewrite eq in den.
    exact (split3_sound lt ok he (den_sym_inv den) next j hj r inv).
  - sel_hyp test tag stuck; [|exfalso; apply tag; reflexivity].
    sel_hyp stuck tri body.
    + cbn_p_in tri.
      destruct (v_is_sym_inv (proj1 (and_inv (proj2 (and_inv (proj2 (and_inv (proj2 (and_inv tri))))))))) as [u ->].
      exact (split3_sound lt ok he (den_sym_inv hw) body j hj r inv).
    + sel_hyp body cmp calls; [|discriminate].
      destruct (v_eq1_sound (proj1 (and_inv cmp)) hq) as [A [ha _]].
      exact (split_eq_sound k lt ok he (resolve_env_sound he ha) (resolve_env_sound he hw)
        (proj2 (and_inv calls)) j hj r inv).
Qed.

Theorem intensional_step_sound : SoundHandler intensional_step_m.
Proof.
  intros n N go goM rho env goal op k lt ok h he.
  unfold intensional_step_m in h. cbn_p_in h.
  sel_hyp_ h h1.
  - destruct (and_inv h1) as [nat h2]. destruct (and_inv h2) as [bound rest].
    destruct (symAt_nat_lt rho _ nat bound) as [W hu].
    exact (split3_sound lt ok he hu rest).
  - sel_hyp_ h1 h2; [|discriminate].
    destruct (and_inv h2) as [fa h3]. destruct (and_inv h3) as [fb calls].
    destruct (v_wf_den fa) as [a ha]. destruct (v_wf_den fb) as [b hb].
    exact (split_eq_sound k lt ok he ha hb calls).
Qed.

Theorem pure_step_sound : SoundHandler pure_step_m.
Proof.
  intros n N go goM rho env goal op k lt ok h.
  pose proof (le_of_lt_n lt) as le.
  unfold pure_step_m in h. cbn_p_in h.
  sel_hyp_ h h1.
  - intro he. destruct (or_inv h1) as [close|test].
    + exact (close_goal_sound he close).
    + destruct (and_inv test) as [gfk t1]. destruct (and_inv t1) as [glf t2].
      assert (effM : valid_goal_m goal <> TLeaf).
      { intro hm. destruct (tagged_inv hm) as [args ->]. discriminate glf. }
      unfold GoalResult. rewrite (valid_neg effM). intros M sm.
      destruct (and_inv t2) as [rfk t3]. destruct (and_inv t3) as [r1 t4].
      destruct (and_inv t4) as [empty t5]. destruct (and_inv t5) as [has dec].
      assert (run : valid_goal_m (to_call_m (pair_snd_m op) env (pair_snd_m goal)) = TLeaf).
      { unfold valid_goal_m. rewrite (selT_pos rfk). exact r1. }
      destruct (tail_call he (to_call_sim he _ sm) run empty) as [T [x [ht [hv back]]]].
      destruct (env_has_type_sound he has) as [x' [T' [dx [dt up]]]].
      pose proof (decides_sound he dt dec) as sem.
      rewrite (den_det dt ht) in sem, up. rewrite (den_det dx hv) in up.
      destruct (BLo_effLoK (n := N) (exact_transfer sem up)) as [r [ev good]].
      exists r. exact (conj (back _ ev) good).
  - sel_hyp_ h1 h2.
    + intro he. pose proof (envSat_le le he) as he0.
      destruct (and_inv h2) as [_ h3]. destruct (and_inv h3) as [some cont].
      destruct (is_stem_inv some) as [p parts]. rewrite parts in cont.
      destruct (Tree_eq_dec (valid_goal_m goal) TLeaf) as [mode|mode].
      * rewrite (selT_pos mode), mode in parts. rewrite !(selT_pos mode) in cont.
        destruct (tagged_inv mode) as [args ->]. intros j hj out inv.
        destruct (sequence_at_inv he inv parts)
          as [f [v [thunk [A [x [t [-> [hf [hx [ht [a [first seq]]]]]]]]]]]].
        destruct (and_inv cont) as [l r].
        pose proof (ok rho env _ _ l he0 j hj a
          (or_intror (ex_intro _ _ (conj (DMRun _ hf hx (DSNil _)) first)))) as valid.
        refine (ValidEff_and_then_typed (n := S n) first valid _ seq).
        intros up y ey.
        pose proof (after_subst_sound (envSat_le lt he) (ty_assume_base_sound he0 hx hf up)) as next.
        exact (ok rho _ _ _ r next j hj y (or_intror (ex_intro _ _ (conj (DMRun _ ht (DConc _ tTrue) (DSNil _)) ey)))).
      * rewrite (selT_neg mode), (valid_neg mode) in parts. rewrite !(selT_neg mode) in cont.
        unfold GoalResult. rewrite (valid_neg mode). intros M sm.
        destruct (sequence_at_sim he sm parts)
          as [f [v [thunk [A [x [t [-> [hf [hx [ht join]]]]]]]]]].
        destruct (and_inv cont) as [l r].
        pose proof (goal_call_sound (ok rho env _ _ l he0) hf hx) as left.
        pose proof (after_subst_sound (envSat_le lt he) (ty_assume_base_sound he0 hx hf (BLo_BUp _ _ _ left))) as next.
        destruct (ok rho _ _ _ r next _ (sim_den (DMRun _ ht (DConc _ tTrue) (DSNil _)))) as [out [eout right]].
        destruct (BLo_effLoK left) as [a [first good]].
        destruct (EffLoK_and_then good eout right) as [z [seq both]].
        exists z. exact (conj (join a z first seq) (effLo_mono (BLo_le le) (BUp_le le) both)).
    + sel_hyp_ h2 h3.
      * destruct (and_inv h3) as [_ h4]. destruct (and_inv h4) as [_ hyp].
        exact (step_hyp_sound lt ok hyp).
      * sel_hyp_ h3 h4; [exact (split_valid_sound lt ok h4)|].
        sel_hyp_ h4 h5; [|discriminate].
        intro he. pose proof (envSat_le le he) as he0.
        destruct (and_inv h5) as [_ h6]. destruct (and_inv h6) as [_ h7].
        destruct (and_inv h7) as [l r].
        pose proof (goal_call_sound (ok rho env _ _ l he0) (DConc _ _) (DConc _ _)) as lo.
        pose proof (after_subst_sound (envSat_le lt he) (ty_assume_base_sound he0 (DConc _ _) (DConc _ _) (BLo_BUp _ _ _ lo))) as he1.
        exact (GoalResult_weaken (ext_refl _) le (ok rho _ _ _ r he1)).
Qed.

Definition HeadOk (N : nat) (goal op : Tree) :=
  (valid_goal_m goal <> TLeaf -> EffLoK (BLo N) (BUp N) (tEffOp op t_eff_pure)) /\
  (forall args j, goal = TFork N1 args -> pair_fst_m args = natToTree j ->
    exists H, OpSem (EffTyUpto j) j op H).

Lemma read_op_sound {n N go goM rho env goal steps pf p}
    (le : n <= N) (ok : GoOk n goM) (he : EnvSat rho N env)
    (read : read_op_m env goal steps = TStem p)
    (head : forall tag a rest k t A b, p = TFork tag (TFork a (TFork rest k)) ->
      Den rho tag t -> Den rho a A -> Den rho rest b ->
      HeadOk N goal (TFork t (TFork A b)) /\
      finish_k_m go goM (TFork env (lenT rho)) goal tag a rest k pf = TLeaf) :
    GoalResult N rho goal.
Proof.
  unfold read_op_m in read. sel_hyp read done test; [|discriminate].
  destruct (tagged_leaf_inv done) as [v ed]. rewrite ed in test.
  change (request_m (resolved env v) = TStem p) in test.
  destruct (Tree_eq_dec (valid_goal_m goal) TLeaf) as [mode|mode].
  - destruct (tagged_inv mode) as [args ->]. intros j hj r inv.
    pose proof (m_steps_env_inv he steps inv) as hi.
    change (InvSim r rho (effectMach env (TFork N1 args) steps)) in hi. change (effectMach env (TFork N1 args) steps = TFork TLeaf v) in ed. rewrite ed in hi.
    destruct (request_sound (resolve_env_sound he (inv_done hi)) test)
      as [tag [a [b [k [t [A [B [K [hp [ht [ha [hb [hk ->]]]]]]]]]]]]].
    destruct (head tag a b k t A B hp ht ha hb) as [[_ heads] finish].
    destruct (heads args j eq_refl hj) as [H sem].
    apply (ValidEff_op sem). intros h y ey.
    unfold finish_k_m in finish. sel_hyp finish pureK call.
    + apply tree_eq_inv in pureK. change (k = TStem t_eff_pure) in pureK. subst k.
      rewrite (den_conc_inv hk) in ey. rewrite (evalsTo_det _ _ _ _ ey (eff_pure_eval _)).
      exists True. apply eff_t. exact I.
    + assert (good : EffSem (EffTyUpto j) j (tEffOp (TFork t (TFork A B)) t_eff_pure) H).
      { eapply step_op; [exact sem|exact (fun x => x)|intro; eexists; apply eff_pure_eval|].
        intros x z ez. rewrite (evalsTo_det _ _ _ _ ez (eff_pure_eval _)). apply eff_t. exact x. }
      pose proof (proj1 (ty_fact_sound (envSat_le le he) ht ha hb
        (effLo_up (BLo_BUp n) (sem_effLoK n good h)))) as next.
      rewrite (selT_pos mode) in call.
      exact (ok rho _ _ _ call next j hj y
        (or_intror (ex_intro _ _ (conj (DMRun _ hk (DConc _ tTrue) (DSNil _)) ey)))).
  - apply (effect_done he mode ed). intros r hd.
    destruct (request_sound hd test)
      as [tag [a [b [k [t [A [B [K [hp [ht [ha [hb [hk ->]]]]]]]]]]]]].
    destruct (head tag a b k t A B hp ht ha hb) as [[heads _] finish].
    pose proof (heads mode) as lo.
    unfold finish_k_m in finish. sel_hyp finish pureK call.
    + apply tree_eq_inv in pureK. change (k = TStem t_eff_pure) in pureK. subst k.
      rewrite (den_conc_inv hk). exact lo.
    + pose proof (proj1 (ty_fact_sound (envSat_le le he) ht ha hb
        (effUp_mono (BLo_le le) (BUp_le le) (effLo_up (BLo_BUp N) lo)))) as next.
      rewrite (selT_neg mode) in call.
      destruct (ok rho _ _ _ call next _ (sim_den (DMRun _ hk (DConc _ tTrue) (DSNil _))))
        as [y [ey hy]].
      pose proof (effLo_mono (BLo_le le) (BUp_le le) hy) as tail.
      inversion lo; subst; [eapply KForall|eapply KInUniv|eapply KInW]; eassumption.
Qed.

Theorem univ_step_sound : SoundHandler univ_step_m.
Proof.
  intros n N go goM rho env goal op k lt ok h he.
  pose proof (le_of_lt_n lt) as le. pose proof (envSat_le le he) as he0.
  unfold univ_step_m in h. cbn_p_in h.
  sel_hyp_ h h1.
  - destruct (and_inv h1) as [some h2]. destruct (is_stem_inv some) as [p read].
    rewrite read in h2. apply (read_op_sound (go := go) (pf := k) le ok he read).
    intros tag a b res t A B eq ht ha hb. subst p. cbn_p_in h2.
    destruct (and_inv h2) as [tagEq h3].
    destruct (and_inv h3) as [check finish].
    destruct (and_inv check) as [conc h4].
    destruct (and_inv h4) as [nat body].
    split; [|exact finish]. destruct (is_stem_inv conc) as [level ->].
    change (Nat_m level = TLeaf) in nat. destruct (Nat_inv _ nat) as [j ->].
    apply tree_eq_inv in tagEq. subst tag. rewrite (den_conc_inv ht), (den_conc_inv ha).
    change (HeadOk N goal (tTyInUniv j B)). split.
    + intro mode. eapply KInUniv; [|apply eff_pure_eval|apply KEffTrue].
      rewrite (selT_neg mode) in body.
      destruct (or_inv body) as [has|body1].
      * exact (has_univ_le_sound (es_entries _ _ _ he) hb has).
      * destruct (or_inv body1) as [dec|call].
        -- eexists. exact (tySemEff_cumul (nat_le_0_l j) _ _ (decides_sound he hb dec)).
        -- apply valid_eff_ty. intros x r e. pose proof (ext_app rho (x :: nil)) as ex.
           rewrite <- (lenT_snoc rho x) in call.
           exact (ok (rho ++ x :: nil) _ _ _ call
             (ty_assume_sound (envSat_le lt he) (DConc _ t_Tree)
               (BUp_of_effUpK (tree_total x) (KTrue _ _))) j eq_refl r
             (or_intror (ex_intro _ _ (conj (DMRun _ (den_ext ex hb) (DSym _ (symAt_len rho x nil)) (DSNil _)) e)))).
    + intros args lvl -> hj.
      change (nat_lt_m (natToTree j) (pair_fst_m args) = TLeaf) in body.
      rewrite hj in body. eexists. exact (op_univ _ _ _ _ (nat_lt_sound _ _ body)).
  - sel_hyp h1 cond h3; [|discriminate].
    destruct (and_inv cond) as [_ c1]. destruct (and_inv c1) as [_ c2]. destruct (and_inv c2) as [_ glf].
    assert (effM : valid_goal_m goal <> TLeaf) by (intro hm; destruct (tagged_inv hm) as [args ->]; discriminate glf).
    unfold GoalResult. rewrite (valid_neg effM). intros M sm.
    destruct (and_inv h3) as [some h4]. destruct (is_stem_inv some) as [p e].
    destruct (transfer_sim he sm _ e) as [tv [vv [T [x [-> [ht [hv [has back]]]]]]]].
    rewrite e in h4. destruct (and_inv h4) as [nat body].
    destruct (env_has_type_sound he has) as [x' [T' [dx [dt up]]]].
    rewrite (den_det dt ht), (den_det dx hv) in up.
    destruct (Nat_inv _ nat) as [j ej]. rewrite ej in body.
    assert (type : exists P, EffTy j T P).
    { destruct (or_inv body) as [known|call].
      - exact (has_univ_le_sound (es_entries _ _ _ he) ht known).
      - exact (BLo_univ_inv (goal_call_sound (ok rho env _ _ call he0) (DConc _ (tUniv j)) ht)). }
    destruct type as [P ty]. destruct (BLo_effLoK (n := N) (exact_transfer ty up)) as [r [ev good]].
    exists r. exact (conj (back _ ev) good).
Qed.

Lemma Ops_form_sound {n go goM rho env j a f k A F}
    (ok : GoOk n goM) (he : EnvSat rho (S n) env) (ha : Den rho a A) (hf : Den rho f F)
    (form : form_ty_m go goM (TFork env (lenT rho)) (natToTree j) a f k = TLeaf) :
    exists P (Q : Tree -> Tree -> Prop), EffTy j A P /\ (forall x, P x -> exists B, EvalsTo F x B) /\
      (forall x B, P x -> EvalsTo F x B -> EffTy j B (Q x)).
Proof.
  unfold form_ty_m in form. cbn_p_in form.
  destruct (and_inv form) as [_ h]. destruct (and_inv h) as [left right].
  pose proof (goal_call_sound (ok rho env _ _ left (envSat_le (le_S _ _ (le_n n)) he)) (DConc _ (tUniv j)) ha) as lo.
  destruct (BLo_univ_inv lo) as [P ty].
  assert (family : forall x, P x -> exists B, EvalsTo F x B /\ exists R, EffTy j B R).
  { intros x hx. pose proof (ty_assume_sound he ha (proj2 (bridge (S n) _ _ _ ty x) hx)) as next.
    rewrite <- (lenT_snoc rho x) in right.
    destruct (goal_result_sound (ok (rho ++ x :: nil) _ _ _ right next) (DConc _ (tUniv j))
      (den_ext (ext_app rho (x :: nil)) hf) (DSym _ (symAt_len rho x nil))) as [B [eb lo1]].
    exists B. exact (conj eb (BLo_univ_inv lo1)). }
  exists P, (fun x y => exists B R, EvalsTo F x B /\ EffTy j B R /\ R y).
  split; [exact ty|]. split.
  - intros x hx. destruct (family x hx) as [B [e _]]. exists B. exact e.
  - intros x B hx e. destruct (family x hx) as [D [ed [R hr]]].
    rewrite (evalsTo_det _ _ _ _ ed e) in hr.
    assert (iff : forall y, R y <-> exists D S, EvalsTo F x D /\ EffTy j D S /\ S y).
    { intro y. split.
      - intro p. exists B, R. exact (conj e (conj hr p)).
      - intros [D' [S [e' [hd s]]]]. rewrite (evalsTo_det _ _ _ _ e' e) in hd.
        exact (proj1 (tySemEff_det _ _ hd _ hr y) s). }
    destruct hr as [T1 P1 total valid]. apply TyEff.
    + intros y p. exact (total y (proj2 (iff y) p)).
    + intros y r ev. exact (EffSem_iff (valid y r ev) _ (iff y)).
Qed.

Lemma Ops_intro_sound {n N go goM rho env goal steps pf ind}
    (lt : n < N) (ok : GoOk n goM)
    (h : intro_fn_m go goM (TFork env (lenT rho)) goal steps pf ind = TLeaf) :
    GoalOk N rho env goal.
Proof.
  intro he. pose proof (le_of_lt_n lt) as le. pose proof (envSat_le le he) as he0.
  unfold intro_fn_m in h. destruct (and_inv h) as [some h1].
  destruct (is_stem_inv some) as [p read]. rewrite read in h1.
  apply (read_op_sound (go := go) (pf := pf) le ok he read).
  intros tag a b res t A X eq ht ha hb. subst p. cbn_p_in h1.
  destruct (and_inv h1) as [tagEq h2].
  destruct (and_inv h2) as [check finish].
  destruct (and_inv check) as [fork body]. split; [|exact finish].
  destruct (v_is_fork_sound fork hb) as [F [f [-> [hF hf]]]].
  apply tree_eq_inv in tagEq. subst tag. rewrite (den_conc_inv ht).
  change (HeadOk N goal (tTyForall A F f)). split.
  - intro mode. rewrite (selT_neg mode) in body.
    eapply KForall; [|apply eff_pure_eval|apply KEffTrue].
    intro x0. refine (strictSub_ind (P := fun x => BUp N A x -> exists B y, EvalsTo F x B /\ EvalsTo f x y /\ BLo N B y) _ x0).
    intros x ih hx. pose proof (ty_assume_sound (envSat_le lt he) ha (BUp_le lt _ _ hx)) as next.
    pose proof (ext_app rho (x :: nil)) as ex.
    assert (recSat : LayerSat (rho ++ x :: nil) n
        (TFork N6 (TFork (v_right_m b) (TFork (TFork a (v_left_m b)) (TFork N2 (lenT rho)))))).
    { refine (LSRec _ _ (den_ext ex hf) (den_ext ex ha) (den_ext ex hF) (DSym _ (symAt_len rho x nil)) _).
      intros y sub lo B e. destruct (ih y sub (BLo_BUp N _ _ (BLo_le le _ _ lo))) as [D [z [ed [ez lz]]]].
      rewrite (evalsTo_det _ _ _ _ ed e) in lz. exists z. exact (conj ez (BUp_le le _ _ (BLo_BUp N _ _ lz))). }
    rewrite <- (lenT_snoc rho x) in body. pose proof (DSym _ (symAt_len rho x nil)) as sym.
    pose proof (ok (rho ++ x :: nil) _ _ _ body) as checked.
    assert (sat : EnvSat (rho ++ x :: nil) n
      (selT ind (TFork (pair_fst_m (ty_assume_m env a (lenT rho))) (TFork (TFork N6 (TFork (v_right_m b) (TFork (TFork a (v_left_m b)) (TFork N2 (lenT rho))))) (pair_snd_m (ty_assume_m env a (lenT rho)))))
        (ty_assume_m env a (lenT rho)))).
    { refine (selT_ind (P := EnvSat (rho ++ x :: nil) n) (c := ind) _ _);
      intro; [exact (envSat_push next recSat)|exact next]. }
    destruct (goal_body_sound (checked sat) (den_ext ex hF) (den_ext ex hf) sym) as [D [y [ed [ey lo]]]].
    exists D, y. exact (conj ed (conj ey (BLo_le lt _ _ lo))).
  - intros args j -> hj. cbn [valid_goal_m is_fork_m pair_fst_m pair_snd_m triT tree_eq_m is_leaf_m selT] in body.
    destruct (and_inv body) as [_ form]. rewrite hj in form.
    destruct (Ops_form_sound ok (envSat_le lt he) ha hF form) as [P [Q [ty [total valid]]]].
    eexists. eapply op_forall; eassumption.
Qed.

Theorem pi_step_sound : SoundHandler pi_step_m.
Proof.
  intros N0 N go goM rho env goal op k hlt hgo h.
  unfold pi_step_m in h. cbn_p_in h.
  sel_hyp_ h h1; [exact (Ops_intro_sound hlt hgo h1)|].
  sel_hyp_ h1 happ; [| discriminate happ].
  intro hE.
  destruct (and_inv happ) as [_ h2]. destruct (and_inv h2) as [hp hcf].
  destruct (has_pair_sat (es_entries _ _ _ hE) hp) as [l [hlay [ht [hk hpp]]]].
  destruct (layer_inv5 hlay ht) as [f' [A' [F' [tf [TA [TF [-> [hDf [hA [hF hpi]]]]]]]]]].
  cbn_p_in hk. cbn_p_in hpp. rewrite hk in hDf. rewrite <- hpp in hcf. cbn_p_in hcf.
  exact (Ops_fn_call_sound hlt hgo hE hDf hA hF (fun tx _ => hpi tx) hcf hE).
Qed.

Theorem ind_step_sound : SoundHandler ind_step_m.
Proof.
  intros N0 N go goM rho env goal op k hlt hgo h.
  unfold ind_step_m in h. cbn_p_in h.
  sel_hyp_ h h1.
  { sel_hyp h1 mode h2; [|exact (Ops_intro_sound hlt hgo h2)].
    destruct (tagged_inv mode) as [args ->]. intros he j hj r inv.
    exact (Ops_ind_valid_sound hlt hgo h2 (pair_fst_m (pair_snd_m args)) he j hj r inv). }
  sel_hyp_ h1 h2; [| discriminate h2].
  intro hE.
  sel_hyp h2 hhit h2a; [| discriminate h2a].
  sel_hyp h2a hsub h3; [| discriminate h3].
  destruct (is_stem_inv hhit) as [p hp].
  destruct (lookup_tagged_sat (es_entries _ _ _ hE) hp) as [l [hlay [ht [hk hpp]]]].
  destruct (layer_inv6 hlay ht) as [f0 [A0 [F0 [orig0 [tf [TA [TF [to [-> [hDf [hA [hF [ho hih]]]]]]]]]]]]].
  cbn_p_in hk. cbn_p_in hpp. subst p.
  rewrite hp in h3, hsub. cbn_p_in h3. cbn_p_in hsub.
  rewrite hk in hDf.
  refine (Ops_fn_call_sound hlt hgo hE hDf hA hF _ h3 hE).
  intros tx hDx. exact (hih tx (strict_subterm_sound (deep_sound (es_entries _ _ _ hE) hDx)
    (deep_sound (es_entries _ _ _ hE) ho) hsub)).
Qed.

Lemma symAt_len2 : forall rho a b c, symAt (rho ++ a :: b :: c :: nil)
    (TFork TLeaf (TFork TLeaf (lenT rho))) = Some c.
Proof. induction rho as [| h r IH]; intros a b c; simpl; [reflexivity | exact (IH a b c)]. Qed.

Lemma lenT_snoc3 : forall rho a b c, lenT (rho ++ a :: b :: c :: nil) =
    TFork TLeaf (TFork TLeaf (TFork TLeaf (lenT rho))).
Proof. induction rho as [| h r IH]; intros a b c; simpl; [reflexivity | rewrite IH; reflexivity]. Qed.

Lemma tree_cases_sound {n goM rho env va vf vv A F fn k}
  (ok : GoOk n goM) (he : EnvSat rho (S n) env) (ha : Den rho va A) (hf : Den rho vf F) (hv : Den rho vv fn)
  (cases : let branches := tree_cases_m (TFork env (lenT rho)) va vf vv in
           let run := fun b p => goM (TFork (pair_fst_m b) (TFork (pair_snd_m b) p)) = TLeaf in
           run (pair_fst_m branches) (pair_fst_m k) /\
           run (pair_fst_m (pair_snd_m branches)) (pair_fst_m (pair_snd_m k)) /\
           run (pair_snd_m (pair_snd_m branches)) (pair_snd_m (pair_snd_m k))) :
  PiLo (BLo (S n)) (BUp (S n)) A F fn.
Proof.
  assert (parent : forall x children, BUp (S n) A x ->
    EnvSat (rho ++ x :: children) n (ty_assume_m env va (lenT rho))).
  { intros x children hx.
    pose proof (envSat_ext (ext_app (rho ++ x :: nil) children) (ty_assume_sound he ha hx)) as next.
    rewrite app_assoc_l in next. exact next. }
  assert (domain : forall x children, BUp (S n) A x ->
    ListSat (rho ++ x :: children) (S n) (TFork (TFork N8 (TFork (TFork N2 (lenT rho)) va)) TLeaf)).
  { intros x children hx. constructor; [|constructor].
    exact (LSTyped _ _ (DSym _ (symAt_len rho x children)) (den_ext (ext_app rho _) ha) hx). }
  assert (weaken : forall x, (BUp (S n) A x -> exists T y, EvalsTo F x T /\ EvalsTo fn x y /\ BLo (S n) T y) ->
    BUp (S n) A x -> exists T y, EvalsTo F x T /\ EvalsTo fn x y /\ BUp n T y).
  { intros x ih hx. destruct (ih hx) as [T [y [ht [hy hb]]]].
    exists T, y. exact (conj ht (conj hy (BUp_le (le_S _ _ (le_n n)) _ _ (BLo_BUp _ _ _ hb)))). }
  destruct cases as [leaf [stem fork]].
  cbn [tree_cases_m pair_fst_m pair_snd_m triT] in leaf, stem, fork.
  intro x. induction x as [|c ih|l il r ir]; intro hx.
  - pose proof (ext_app rho (TLeaf :: nil)) as ex.
    pose proof (envSat_push (parent _ nil hx) (LSSubst _ _ (symAt_len rho _ nil) (DConc _ _))) as e.
    rewrite <- (lenT_snoc rho TLeaf) in leaf.
    exact (goal_body_sound (ok _ _ _ _ leaf (split_facts_sound (domain _ nil hx) e)) (den_ext ex hf) (den_ext ex hv) (DConc _ _)).
  - pose proof (ext_app rho (TStem c :: c :: nil)) as ex.
    pose proof (DSym _ (symAt_len1 rho (TStem c) c nil)) as hc.
    pose proof (tree_ih_sound (parent _ (c :: nil) hx) (den_ext ex ha)
      (den_ext ex hf) (den_ext ex hv) hc (weaken c ih)) as e.
    pose proof (DStem _ hc) as hd.
    pose proof (envSat_push e (LSSubst _ _ (symAt_len rho _ (c :: nil)) hd)) as e'.
    rewrite <- (lenT_snoc2 rho (TStem c) c) in stem.
    exact (goal_body_sound (ok _ _ _ _ stem (split_facts_sound (domain _ (c :: nil) hx) e')) (den_ext ex hf) (den_ext ex hv) hd).
  - pose (x := TFork l r). pose proof (ext_app rho (x :: l :: r :: nil)) as ex.
    pose proof (DSym _ (symAt_len1 rho x l (r :: nil))) as hl.
    pose proof (DSym _ (symAt_len2 rho x l r)) as hr.
    pose proof (tree_ih_sound (parent _ (l :: r :: nil) hx) (den_ext ex ha)
      (den_ext ex hf) (den_ext ex hv) hl (weaken l il)) as e.
    pose proof (tree_ih_sound e (den_ext ex ha) (den_ext ex hf) (den_ext ex hv) hr (weaken r ir)) as e'.
    pose proof (DFork _ hl hr) as hd.
    pose proof (envSat_push e' (LSSubst _ _ (symAt_len rho _ (l :: r :: nil)) hd)) as e''.
    rewrite <- (lenT_snoc3 rho x l r) in fork.
    exact (goal_body_sound (ok _ _ _ _ fork (split_facts_sound (domain _ (l :: r :: nil) hx) e'')) (den_ext ex hf) (den_ext ex hv) hd).
Qed.

Theorem tree_rec_step_sound : SoundHandler tree_rec_step_m.
Proof.
  intros n N go goM rho env goal op k lt ok h he.
  pose proof (le_of_lt_n lt) as le.
  unfold tree_rec_step_m in h. cbn_p_in h.
  sel_hyp_ h h0; [|discriminate]. sel_hyp h0 mode h1.
  - destruct (tagged_inv mode) as [args ->]. intros j hj r inv.
    exact (Ops_ind_valid_sound lt ok h1 (pair_fst_m (pair_snd_m args)) he j hj r inv).
  - destruct (and_inv h1) as [some h2]. destruct (is_stem_inv some) as [p read].
    rewrite read in h2. apply (read_op_sound (go := go) (pf := k) le ok he read).
    intros tag a b res t A B eq ht ha hb. subst p. cbn_p_in h2.
    destruct (and_inv h2) as [tagEq h3].
    destruct (and_inv h3) as [check finish].
    destruct (and_inv check) as [fork h4].
    pose proof (proj2 (and_inv (proj2 (and_inv (proj2 (and_inv (proj2 (and_inv (proj2 (and_inv (proj2 (and_inv (proj2 (and_inv (proj2 (and_inv (proj2 (and_inv h4)))))))))))))))))) as h5.
    destruct (and_inv h5) as [l h6]. destruct (and_inv h6) as [s f].
    split; [|exact finish]. split.
    + intros _. destruct (v_is_fork_sound fork hb) as [F [fn [-> [hF hf]]]].
      apply tree_eq_inv in tagEq. subst tag. rewrite (den_conc_inv ht).
      pose proof (tree_cases_sound (k := selT (tree_eq_m res (TStem t_eff_pure)) k (pair_fst_m k)) ok (envSat_le lt he) ha hF hf
        (conj l (conj s f))) as pi.
      apply (effLo_mono (BLo_le lt) (BUp_le lt)).
      eapply KForall; [exact pi|apply eff_pure_eval|apply KEffTrue].
    + intros args j ->. exfalso. apply mode. reflexivity.
Qed.

Strategy 0 [m_steps_env_go_m eval_mach_m resolve_head_m].
Definition v_family (tag a b : Tree) :=
  v_fork_m
    (v_stem_m
      (v_fork_m
        (TStem (TStem (TFork TLeaf (TFork (TStem (TFork TLeaf TLeaf)) (TStem TLeaf)))))
        (v_fork_m
          (TStem (TStem (TFork TLeaf (TStem tag))))
          (v_fork_m (v_stem_m (v_fork_m tFalse (v_stem_m a))) (v_stem_m b)))))
    (TStem (TFork TLeaf t_eff_pure)).

Lemma buildW (a b : Tree) : construct_ty_m t_W a b = v_family N2 a b.
Proof. destruct a, b; reflexivity. Qed.
Lemma buildPi (a b : Tree) : construct_ty_m t_Pi a b = v_family TLeaf a b.
Proof. destruct a, b; reflexivity. Qed.
Lemma buildFn (a b : Tree) : construct_ty_m t_Fn a b = v_family TLeaf a (v_fork_m tFalse b).
Proof. destruct a, b; reflexivity. Qed.
Strategy opaque [m_steps_env_go_m eval_mach_m resolve_head_m].
Import EffectRecursors.

Lemma den_W {rho a b A B} (ha : Den rho a A) (hb : Den rho b B) :
    Den rho (construct_ty_m t_W a b) (tW A B).
Proof.
  rewrite buildW. unfold v_family.
  exact (den_v_fork (den_v_stem (den_v_fork (DConc _ _) (den_v_fork (DConc _ _)
    (den_v_fork (den_v_stem (den_v_fork (DConc _ _) (den_v_stem ha))) (den_v_stem hb))))) (DConc _ _)).
Qed.

Lemma den_Pi {rho a b A B} (ha : Den rho a A) (hb : Den rho b B) :
    Den rho (construct_ty_m t_Pi a b) (tPi A B).
Proof.
  rewrite buildPi. unfold v_family.
  exact (den_v_fork (den_v_stem (den_v_fork (DConc _ _) (den_v_fork (DConc _ _)
    (den_v_fork (den_v_stem (den_v_fork (DConc _ _) (den_v_stem ha))) (den_v_stem hb))))) (DConc _ _)).
Qed.

Lemma den_children {rho a b p A B P} (ha : Den rho a A) (hb : Den rho b B) (hp : Den rho p P) :
    Den rho (construct_ty_m t_Fn p (construct_ty_m t_W a b)) (tPi P (TFork TLeaf (tW A B))).
Proof.
  rewrite buildFn, <- buildPi. exact (den_Pi hp (den_v_fork (DConc _ _) (den_W ha hb))).
Qed.

Lemma child_w {n A B y} (lo : BLo (S n) (tW A B) y) : WLo (BLo n) (BUp n) A B y.
Proof.
  destruct (BLo_effLoK lo) as [r [e good]].
  rewrite (evalsTo_det _ _ _ _ e (w_eval A B y)) in good. inversion good; subst. assumption.
Qed.

Theorem w_step_sound : SoundHandler w_step_m.
Proof.
  intros n N go goM rho env goal op k lt ok h he.
  pose proof (le_of_lt_n lt) as le. pose proof (envSat_le le he) as he0.
  unfold w_step_m in h. cbn_p_in h.
  sel_hyp_ h h1.
  - destruct (and_inv h1) as [some h2]. destruct (is_stem_inv some) as [p read].
    rewrite read in h2. apply (read_op_sound (go := go) (pf := k) le ok he read).
    intros tag a b res t A X eq ht ha hb. subst p. cbn_p_in h2.
    destruct (and_inv h2) as [tagEq h3].
    destruct (and_inv h3) as [check finish].
    destruct (and_inv check) as [fork body]. split; [|exact finish].
    destruct (v_is_fork_sound fork hb) as [B [w [-> [hB hw]]]].
    apply tree_eq_inv in tagEq. subst tag. rewrite (den_conc_inv ht).
    change (HeadOk N goal (tTyInW A B w)). split.
    + intro mode. rewrite (selT_neg mode) in body.
      destruct (and_inv body) as [shape h5]. destruct (and_inv h5) as [_ h6].
      destruct (and_inv h6) as [l h7]. destruct (and_inv h7) as [pos r].
      destruct (v_is_fork_sound shape hw) as [x [f [-> [hx hf]]]].
      pose proof (goal_call_sound (ok rho env _ _ l he0) ha hx) as lo.
      destruct (is_stem_inv pos) as [v ev]. rewrite ev in r. cbn_p_in r.
      destruct (eval_mach_sim he0 (sim_den (DMRun _ hB hx (DSNil _))) ev) as [P [ep hp]].
      pose proof (goal_call_sound (ok rho env _ _ r he0) (den_children ha hB hp) hf) as children.
      eapply KInW; [|apply eff_pure_eval|apply KEffTrue].
      eapply WLoSup; [exact (BLo_le lt _ _ lo)|exact ep| |].
      * intros y' hy. destruct (apply_pi children y' (BUp_le le _ _ hy)) as [R [c [_ [ec _]]]].
        exists c. exact ec.
      * intros y' c hy ec. destruct (apply_pi children y' (BUp_le le _ _ hy)) as [R [d [er [ed ld]]]].
        rewrite (evalsTo_det _ _ _ _ er (evals_K _ _)), (evalsTo_det _ _ _ _ ed ec) in ld.
        exact (child_w (BLo_le (le_S _ _ le) _ _ ld)).
    + intros args j -> hj. cbn [valid_goal_m is_fork_m pair_fst_m pair_snd_m triT tree_eq_m is_leaf_m selT] in body.
      rewrite hj in body.
      destruct (Ops_form_sound ok (envSat_le lt he) ha hB body) as [P [Q [ty [total valid]]]].
      eexists. eapply op_w; eassumption.
  - destruct (and_inv h1) as [_ h2]. destruct (and_inv h2) as [hit call].
    destruct (is_stem_inv hit) as [ab hab].
    destruct (lookup_tagged_sat (es_entries _ _ _ he) hab) as [l [hlay [ht [hk hpp]]]].
    destruct (layer_inv11 hlay ht) as [key [a [b [w [A [B [-> [hw [ha [hb up]]]]]]]]]].
    cbn_p_in hk. cbn_p_in hpp. subst key ab. pose proof (den_sym_inv hw) as hu.
    rewrite hab in call. cbn_p_in call.
    destruct up as [x f hx tot child].
    pose proof (ext_app rho (x :: f :: nil)) as ex.
    pose proof (ty_assume_sound (envSat_le lt he) ha (BUp_le lt _ _ hx)) as first.
    pose proof (envSat_ext (ext_app (rho ++ x :: nil) (f :: nil)) first) as first'.
    rewrite app_assoc_l in first'.
    pose proof (DSym _ (symAt_len rho x (f :: nil))) as dx.
    pose proof (DSym _ (symAt_len1 rho x f nil)) as df.
    pose proof (split_facts_sound (u := env) (listSat_ext ex (es_entries _ _ _ (envSat_le lt he)))
      (envSat_push first' (LSSubst _ _ (symAt_ext ex hu) (den_v_fork dx df)))) as next.
    rewrite <- (lenT_snoc2 rho x f) in call.
    apply (GoalResult_weaken ex le).
    apply (ok _ _ _ _ call).
    refine (selT_ind (P := EnvSat (rho ++ x :: f :: nil) n) _ _); [intro some|intro; exact next].
    destruct (is_stem_inv some) as [v ev]. rewrite ev. cbn [pair_fst_m triT].
    pose proof (ext_app rho (x :: nil)) as ex1.
    destruct (eval_mach_sim first (sim_den (DMRun _ (den_ext ex1 hb) (DSym _ (symAt_len rho x nil)) (DSNil _))) ev)
      as [P [ep hp]].
    pose proof (den_ext (ext_app (rho ++ x :: nil) (f :: nil)) hp) as hp'.
    rewrite app_assoc_l in hp'.
    refine (ty_assume_base_sound next df (den_children (den_ext ex ha) (den_ext ex hb) hp') _).
    apply (BUp_le lt). apply assume_pi. intros y hy. destruct (tot P ep y hy) as [z ez].
    exists (tW A B), z. exact (conj (evals_K _ _) (conj ez (assume_w (child P ep y z hy ez)))).
Qed.

Lemma inspect_w_data {rho env tv p}
    (ev : inspect_ty_m (TFork env (lenT rho)) tv = TStem p)
    (tag : tree_eq_m (pair_fst_m p) (TStem N2) = TLeaf) :
    exists a b A B, pair_snd_m p = TFork a b /\ Den rho a A /\ Den rho b B.
Proof.
  apply tree_eq_inv in tag.
  unfold inspect_ty_m in ev. cbn_p_in ev. sel_hyp_ ev h2; [|discriminate].
  sel_hyp_ h2 h3; [|discriminate]. sel_hyp h3 guard h4; [|discriminate].
  destruct (and_inv (proj2 (and_inv guard))) as [_ wa].
  sel_hyp h4 simple h5.
  - inversion h5; subst p. cbn_p_in tag.
    destruct (or_inv (proj1 (and_inv simple))) as [univ|stem].
    + apply tree_eq_inv in univ. pose proof (eq_trans (eq_sym tag) univ) as bad. discriminate bad.
    + pose proof (eq_trans (eq_sym (f_equal v_is_stem_m tag)) stem) as bad. discriminate bad.
  - sel_hyp h5 fork h6; [|discriminate].
    destruct (and_inv (proj2 (and_inv fork))) as [_ wb].
    destruct (v_wf_den wa) as [A ha]. destruct (v_wf_den wb) as [B hb].
    inversion h6; subst p. eexists _, _, _, _. exact (conj eq_refl (conj ha hb)).
Qed.

Theorem w_rec_step_sound : SoundHandler w_rec_step_m.
Proof.
  intros n N go goM rho env goal op k lt ok h he.
  pose proof (le_of_lt_n lt) as le. pose proof (envSat_le le he) as he0.
  unfold w_rec_step_m in h. cbn_p_in h.
  destruct (and_inv h) as [mode h0]. apply not_inv in mode.
  destruct (and_inv h0) as [_ h1]. destruct (and_inv h1) as [some h2].
  destruct (is_stem_inv some) as [p read]. rewrite read in h2.
  apply (read_op_sound (go := go) (pf := k) le ok he read).
  intros tag dom b res t D X eq ht hd hb. subst p. cbn_p_in h2.
  destruct (and_inv h2) as [tagEq h3].
  destruct (and_inv h3) as [check finish].
  destruct (and_inv check) as [fork h4].
  destruct (and_inv h4) as [inspect h5]. destruct (is_stem_inv inspect) as [q eq].
  rewrite eq in h5. cbn_p_in h5.
  destruct (and_inv h5) as [codeFork h5']. destruct (and_inv codeFork) as [codeEq _].
  destruct (inspect_w_data eq codeEq) as [va [vb [A [B [hp [ha hB]]]]]].
  destruct (and_inv h5') as [wait h6]. destruct (and_inv h6) as [same call].
  split; [|exact finish]. split.
  - intros _. destruct (v_is_fork_sound fork hb) as [F [fn [-> [hf hfn]]]].
    apply tree_eq_inv in tagEq. subst tag. rewrite (den_conc_inv ht).
    change (tree_eq_m dom (construct_ty_m t_W (pair_fst_m (pair_snd_m q)) (pair_snd_m (pair_snd_m q))) = TLeaf) in same.
    rewrite hp in same. cbn_p_in same.
    apply tree_eq_inv in same.
    rewrite same in hd. rewrite (den_det hd (den_W ha hB)).
    destruct (is_wait_of_sound (h := t_w_rec_h) wait hfn) as [step [-> ds]].
    pose proof (den_v_fork (den_W ha hB) hf) as data.
    pose proof (den_Pi ha (den_v_fork (den_v_stem (den_sealed t_w_at_shape data)) hB)) as d.
    assert (call' : goM (TFork (TFork env (lenT rho)) (TFork (goal_call_m (construct_ty_m t_Pi va
        (v_fork_m (v_stem_m (v_fork_m (TStem (TStem t_w_at_shape)) (v_fork_m tFalse (v_fork_m (construct_ty_m t_W va vb) (v_left_m b))))) vb))
        (resolve_head_m (pair_snd_m env) (v_right_m (v_right_m (v_right_m b)))))
        (selT (tree_eq_m res (TStem t_eff_pure)) k (pair_fst_m k)))) = TLeaf).
    { rewrite hp in call. cbn_p_in call. exact call. }
    pose proof (goal_call_sound (ok rho env _ _ call' he0) d (resolve_env_sound he ds)) as valid.
    apply (effLo_mono (BLo_le lt) (BUp_le lt)).
    eapply KForall; [exact (w_rec_sound valid)|apply eff_pure_eval|apply KEffTrue].
  - intros args j ->. exfalso. apply mode. reflexivity.
Qed.

Lemma size_max_l (m n : nat) : m <= Nat.max m n.
Proof. revert n. induction m; intros [|n]; try apply nat_le_0_l; [apply le_n | apply le_S_both; apply IHm]. Qed.
Lemma size_max_r (m n : nat) : n <= Nat.max m n.
Proof. revert n. induction m; intros [|n]; try apply nat_le_0_l; [apply le_n | apply le_S_both; apply IHm]. Qed.

Lemma size_l {l r : Tree} {N : nat} (h : proofSize (TFork l r) <= N) : proofSize l <= N.
Proof. exact (nat_le_trans _ _ _ (size_max_l _ (proofSize r)) (le_of_lt_n h)). Qed.
Lemma size_r {l r : Tree} {N : nat} (h : proofSize (TFork l r) <= N) : proofSize r <= N.
Proof. exact (nat_le_trans _ _ _ (size_max_r (proofSize l) _) (le_of_lt_n h)). Qed.

Theorem eff_engine_sound (h : Tree) (hC1 : Tree -> (Tree -> Tree) -> Tree)
  (hM : Tree -> (Tree -> Tree) -> Tree -> Tree) (hsound : SoundHandler hM) :
  forall branch N, proofSize branch <= N -> GoOk N (eff_engine_m h hC1 hM branch).
Proof.
  induction branch as [| x _ | l il r ir]; intros N bound rho env goal pf hr;
    cbn [eff_engine_m pair_fst_m pair_snd_m triT] in hr;
    sel_hyp hr hp hr1; try (intro hE; exfalso; exact (env_not_pruned hE hp)); try discriminate hr1.
  sel_hyp_ hr1 hr2.
  - sel_hyp_ hr2 hh; [| discriminate hh].
    exact (hsound (Nat.max (proofSize l) (proofSize r)) N _ _ rho env goal _ r bound
      (ir _ (size_max_r _ _)) hh).
  - sel_hyp_ hr2 hh; [exact (il N (size_l bound) rho env goal pf hh) | exact (ir N (size_r bound) rho env goal pf hh)].
Qed.

Theorem check_eff_m_bound {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree} (hsound : SoundHandler hM)
  {T v pf : Tree} (hchk : check_eff_m h hC1 hM T v pf = TLeaf) :
  BLo (S (proofSize pf)) T v.
Proof.
  pose proof (eff_engine_sound h hC1 hM hsound pf (proofSize pf) (le_n _) nil t_empty_env
    (goal_call_m (TStem T) (TStem v)) pf hchk ESEmpty) as checked.
  exact (goal_call_sound checked (DConc _ T) (DConc _ v)).
Qed.

Theorem check_eff_m_sound {h : Tree} {hC1 : Tree -> (Tree -> Tree) -> Tree}
  {hM : Tree -> (Tree -> Tree) -> Tree -> Tree} (hsound : SoundHandler hM)
  {T v pf : Tree} (hchk : check_eff_m h hC1 hM T v pf = TLeaf) :
  SemInhabits T v.
Proof.
  intros lvl P hP.
  exact (proj1 (bridge (S (proofSize pf)) lvl T P hP v) (check_eff_m_bound hsound hchk)).
Qed.

Theorem dispatch_row_sound row : SoundHandler (dispatch_row_m row).
Proof.
  intros m n go goM rho env goal op k lt ok h.
  unfold dispatch_row_m in h. cbn_p_in h.
  sel_hyp_ h h0; [discriminate|].
  sel_hyp_ h0 h1.
  { exact (pure_step_sound m n go goM rho env goal _ k lt ok h1). }
  sel_hyp_ h1 h2.
  { exact (pi_step_sound m n go goM rho env goal _ k lt ok (proj2 (and_inv h2))). }
  sel_hyp_ h2 h3.
  { exact (univ_step_sound m n go goM rho env goal _ k lt ok (proj2 (and_inv h3))). }
  sel_hyp_ h3 h4.
  { exact (ind_step_sound m n go goM rho env goal _ k lt ok (proj2 (and_inv h4))). }
  sel_hyp_ h4 h5.
  { exact (w_step_sound m n go goM rho env goal _ k lt ok (proj2 (and_inv h5))). }
  sel_hyp_ h5 h6.
  { exact (tree_rec_step_sound m n go goM rho env goal _ k lt ok (proj2 (and_inv h6))). }
  sel_hyp_ h6 h7.
  { exact (w_rec_step_sound m n go goM rho env goal _ k lt ok (proj2 (and_inv h7))). }
  sel_hyp_ h7 h8; [|discriminate].
  exact (intensional_step_sound m n go goM rho env goal _ k lt ok (proj2 (and_inv h8))).
Qed.

Theorem row_handler_sound {h : Tree} (hv : RowHandler h) :
  exists (hC1 : Tree -> (Tree -> Tree) -> Tree) (hM : Tree -> (Tree -> Tree) -> Tree -> Tree),
    (forall go goM, (forall r, EvalsTo go r (goM r)) -> EvalsTo h go (hC1 go goM)) /\
    (forall go goM, (forall r, EvalsTo go r (goM r)) -> forall fr, EvalsTo (hC1 go goM) fr (hM go goM fr)) /\
    SoundHandler hM.
Proof.
  destruct hv as [row eval].
  rewrite (evalsTo_det _ _ _ _ eval (dispatch_row_l1 row)).
  exists (dispatch_row_c2 row), (dispatch_row_m row).
  repeat split; [exact (dispatch_row_l2 row) | exact (dispatch_row_l3 row) | exact (dispatch_row_sound row)].
Qed.

Definition GoLe (f g : Tree -> Tree) : Prop :=
  forall r, f r = TLeaf -> g r = TLeaf.

Lemma branch_mono {c a b x y : Tree}
  (yes : a = TLeaf -> x = TLeaf) (no : b = TLeaf -> y = TLeaf) :
  selT c a b = TLeaf -> selT c x y = TLeaf.
Proof. destruct c; assumption. Qed.

Lemma and_mono {a b x y : Tree}
  (left : a = TLeaf -> x = TLeaf) (right : b = TLeaf -> y = TLeaf)
  (h : selT a b (TStem TLeaf) = TLeaf) : selT x y (TStem TLeaf) = TLeaf.
Proof. destruct (and_inv h) as [ha hb]. rewrite (left ha), (right hb). reflexivity. Qed.

Ltac mono_step h :=
  repeat first [exact (fun x => x) | exact (h _) | apply branch_mono | apply and_mono | discriminate].

Lemma pure_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  pure_step_m g1 m1 fr = TLeaf -> pure_step_m g2 m2 fr = TLeaf.
Proof. unfold pure_step_m, step_hyp_m, split_valid_m, split3_m. mono_step hle. Qed.

Lemma intensional_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  intensional_step_m g1 m1 fr = TLeaf -> intensional_step_m g2 m2 fr = TLeaf.
Proof. unfold intensional_step_m, split3_m. mono_step hle. Qed.

Lemma univ_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  univ_step_m g1 m1 fr = TLeaf -> univ_step_m g2 m2 fr = TLeaf.
Proof. unfold univ_step_m, finish_k_m. mono_step hle. Qed.

Lemma pi_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  pi_step_m g1 m1 fr = TLeaf -> pi_step_m g2 m2 fr = TLeaf.
Proof. unfold pi_step_m, fn_call_m, intro_fn_m, form_ty_m, finish_k_m. mono_step hle. Qed.

Lemma ind_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  ind_step_m g1 m1 fr = TLeaf -> ind_step_m g2 m2 fr = TLeaf.
Proof. unfold ind_step_m, fn_call_m, ind_valid_m, intro_fn_m, form_ty_m, finish_k_m. mono_step hle. Qed.

Lemma tree_rec_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  tree_rec_step_m g1 m1 fr = TLeaf -> tree_rec_step_m g2 m2 fr = TLeaf.
Proof. unfold tree_rec_step_m, ind_valid_m, finish_k_m. mono_step hle. Qed.

Lemma w_rec_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  w_rec_step_m g1 m1 fr = TLeaf -> w_rec_step_m g2 m2 fr = TLeaf.
Proof. unfold w_rec_step_m, finish_k_m. mono_step hle. Qed.

Lemma w_step_mono {g1 g2 : Tree} {m1 m2 : Tree -> Tree} (hle : GoLe m1 m2) (fr : Tree) :
  w_step_m g1 m1 fr = TLeaf -> w_step_m g2 m2 fr = TLeaf.
Proof. unfold w_step_m, form_ty_m, finish_k_m. mono_step hle. Qed.

Theorem eff_engine_mono (h1 h2 : Tree)
  (c1 c2 : Tree -> (Tree -> Tree) -> Tree)
  (m1 m2 : Tree -> (Tree -> Tree) -> Tree -> Tree)
  (hstep : forall g1 g2 (f1 f2 : Tree -> Tree), GoLe f1 f2 ->
    forall fr, m1 g1 f1 fr = TLeaf -> m2 g2 f2 fr = TLeaf) :
  forall branch, GoLe (eff_engine_m h1 c1 m1 branch) (eff_engine_m h2 c2 m2 branch).
Proof.
  induction branch as [| x _ | l il r ir]; intros req h; try exact h.
  cbn [eff_engine_m] in *.
  sel_hyp h hp hr1; [rewrite hp; reflexivity |].
  rewrite (selT_ne hp).
  sel_hyp hr1 he hr2.
  - rewrite he. cbn [selT]. sel_hyp hr2 hop hm; [| discriminate hm].
    rewrite hop. exact (hstep _ _ _ _ ir _ hm).
  - rewrite (selT_ne he). sel_hyp hr2 el hm.
    + rewrite el. exact (il _ hm).
    + rewrite (selT_ne el). exact (ir _ hm).
Qed.

Lemma row_has_allowed {row larger cap : Tree} (sub : row_subset_m row larger = TLeaf)
  (hit : row_has_m row cap = TLeaf) : row_has_m larger cap = TLeaf.
Proof.
  induction row as [| x _ | hd _ tl ih]; try discriminate.
  cbn [row_subset_m] in sub. cbn [row_has_m] in hit.
  destruct (and_inv sub) as [head rest].
  sel_hyp hit heq more; [rewrite <- (tree_eq_inv _ _ heq); exact head | exact (ih rest more)].
Qed.

Theorem dispatch_row_mono {row larger : Tree} (sub : row_subset_m row larger = TLeaf)
  (g1 g2 : Tree) (m1 m2 : Tree -> Tree) (hle : GoLe m1 m2) (fr : Tree) :
  dispatch_row_m row g1 m1 fr = TLeaf -> dispatch_row_m larger g2 m2 fr = TLeaf.
Proof.
  unfold dispatch_row_m.
  apply branch_mono; [exact (fun x => x) |].
  apply branch_mono; [exact (pure_step_mono hle _) |].
  pose proof (fun cap => @row_has_allowed _ _ cap sub) as allow.
  apply branch_mono; [exact (and_mono (allow _) (pi_step_mono hle _)) |].
  apply branch_mono; [exact (and_mono (allow _) (univ_step_mono hle _)) |].
  apply branch_mono; [exact (and_mono (allow _) (ind_step_mono hle _)) |].
  apply branch_mono; [exact (and_mono (allow _) (w_step_mono hle _)) |].
  apply branch_mono; [exact (and_mono (allow _) (tree_rec_step_mono hle _)) |].
  apply branch_mono; [exact (and_mono (allow _) (w_rec_step_mono hle _)) |].
  apply branch_mono; [exact (and_mono (allow _) (intensional_step_mono hle _)) |].
  exact (fun x => x).
Qed.
