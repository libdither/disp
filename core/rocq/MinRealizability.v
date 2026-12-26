(*
  Disp Minimal Layer 1 Reference Kernel (`core/min_kernel.disp`): Realizability Semantics (Rocq 9)
  ================================================================================================
  1:1 constructive mirror of `core/lean/MinRealizability.lean` (zero axioms).
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano Lists.ListDef.
From DispCore Require Import Tree Lift Semantics Sem MinTree MinLift MinSpec MinModel MinRecursors MinSound MinProofs.
Import MinTree MinLift MinCore Effects Sequencing.

(* S can discard its right argument. *)
Record ReflectivePCA (app : Tree -> Tree -> Tree -> Prop) : Prop := {
  det : forall f x y z, app f x y -> app f x z -> y = z;
  stem : forall x, app TLeaf x (TStem x);
  fork : forall c x, app (TStem c) x (TFork c x);
  constant : forall b x, app (TFork TLeaf b) x b;
  subst_app : forall c b x u v r, app c x u -> app b x v -> app u v r ->
    app (TFork (TStem c) b) x r;
  lazyK : forall c b x w, app c x (TFork TLeaf w) -> app (TFork (TStem c) b) x w;
  leafCase : forall l s b, app (TFork (TFork l s) b) TLeaf l;
  stemCase : forall l s b c r, app s c r -> app (TFork (TFork l s) b) (TStem c) r;
  forkCase : forall l s b u v w r, app b u w -> app w v r ->
    app (TFork (TFork l s) b) (TFork u v) r;
  compare : forall a b, exists f r, app t_tree_eq a f /\ app f b r /\
    (r = tTrue \/ r = tFalse) /\ (r = tTrue <-> treeEq a b = true)
}.

Theorem treePCA : ReflectivePCA EvalsTo.
Proof.
  constructor; [exact evalsTo_det | exact evals_leaf | exact evals_stem | exact evals_K |
    exact (@evals_S) | exact (@evals_S_K) | exact evals_triage_leaf |
    exact (@evals_triage_stem) | exact (@evals_triage_fork) | ].
  intros a b. exists (tree_eq_c1 a), (tree_eq_m a b).
  refine (conj (tree_eq_l1 a) (conj (tree_eq_l2 a b) (conj (tree_eq_bool a b) _))).
  rewrite treeEq_iff. split; [apply tree_eq_inv | intros ->; apply tree_eq_refl].
Qed.

Record Assembly := {
  Carrier : Type;
  realizes : Carrier -> Tree -> Prop;
  total : forall a, exists r, realizes a r
}.

Definition subsetAssembly (P : Tree -> Prop) : Assembly :=
  {| Carrier := {x | P x}; realizes := fun x r => r = proj1_sig x;
     total := fun x => ex_intro _ (proj1_sig x) eq_refl |}.

Definition Formed (k : nat) (T : Tree) := exists P, EffTy k T P.
Definition Realizes (k : nat) (T v : Tree) := exists P, EffTy k T P /\ P v.

Theorem exact_iff {T v} : ExactIn T v <-> (exists k, Formed k T) /\ SemInhabits T v.
Proof.
  split.
  - intro h. split; [destruct h as [k [P [e _]]]; exists k, P; exact e | exact (exactIn_out h)].
  - intros [[k [P h]] ok]. exists k, P. exact (conj h (ok k P h)).
Qed.

Theorem formed_cumul {i j T} (le : i <= j) : Formed i T -> Formed j T.
Proof. intros [P h]. exists P. exact (tySemEff_cumul le _ _ h). Qed.

Theorem realizes_iff {k T P v} (h : EffTy k T P) : Realizes k T v <-> P v.
Proof.
  split; [intro a; exact (exactIn_out (T:=T) (v:=v) (ex_intro _ k a) k P h) |
          intro p; exists P; exact (conj h p)].
Qed.

Definition Interprets (k : nat) (T : Tree) (P : Tree -> Prop) :=
  Formed k T /\ forall v, Realizes k T v <-> P v.

Lemma interpret {k T P} (h : EffTy k T P) : Interprets k T P.
Proof. split; [exists P; exact h | intro v; apply (realizes_iff h)]. Qed.

Record Family (k : nat) (A F : Tree) (P : Tree -> Prop) (Q : Tree -> Tree -> Prop) : Prop := {
  dom : EffTy k A P;
  family_total : forall x, P x -> exists B, EvalsTo F x B;
  fiber : forall x B, P x -> EvalsTo F x B -> EffTy k B (Q x)
}.

Theorem sigma_join {A F x y m r} (e : EvalsTo A x m) (seq : Seq m (secondField F x y) r) :
    EvalsTo (tSigma A F) (TFork x y) r.
Proof.
  enough (h : Reaches (mAdvance 66 (mStart (tSigma A F) (TFork x y))) r).
  { destruct h as [n h]. exists (66+n). rewrite mAdvance_add. exact h. }
  rewrite sigma_start. apply reaches_run_fork.
  change (Reaches (MRun (TFork (TStem (TFork TLeaf t_and_then)) A) x
    (FS (TFork TLeaf (secondField F x y)) x :: nil)) r).
  apply reaches_run_fork. rewrite mRule_SK. apply deliver_S_lazy.
  apply (proj2 (and_then_s (mStart A x) (TFork TLeaf (secondField F x y)) x r)).
  exists m, (secondField F x y). exact (conj e (conj (evals_K _ _) seq)).
Qed.

Definition SigmaSem (P : Tree -> Prop) (Q : Tree -> Tree -> Prop) (v : Tree) :=
  match v with TFork x y => P x /\ Q x y | _ => False end.

Theorem tySemEff_sigma {k A F P Q} (fam : Family k A F P Q) :
    EffTy k (tSigma A F) (SigmaSem P Q).
Proof.
  destruct fam as [ha tot sem]. inversion ha as [T R atot asem]; subst.
  assert (combine : forall x y m, EvalsTo A x m ->
    (P x /\ Q x y -> exists r, Seq m (secondField F x y) r) /\
    (forall r, Seq m (secondField F x y) r -> EffSem (EffTyUpto k) k r (P x /\ Q x y))).
  { intros x y m em. apply (EffSem_and_then (asem x m em)).
    - intros p q. destruct (tot x p) as [B eb]. pose proof (sem x B p eb) as hb.
      inversion hb as [U S btot bsem]; subst. destruct (btot y q) as [r er].
      assert (call : EvalsTo (delayed_m F x) tTrue B) by
        exact (evals_S (evals_K F tTrue) (evals_K x tTrue) eb).
      exists r. exact (proj2 (sealed_eval (a:=y) (r:=r) call) er).
    - intros p r er. destruct (tot x p) as [B eb]. pose proof (sem x B p eb) as hb.
      inversion hb as [U S btot bsem]; subst. exact (bsem y r (field_inv eb er)). }
  constructor.
  - intros [|c|x y] h; try contradiction.
    destruct (atot x (proj1 h)) as [m e]. destruct (proj1 (combine x y m e) h) as [r seq].
    exists r. exact (sigma_join e seq).
  - intros [|c|x y] r e.
    + assert (bad : EvalsTo (tSigma A F) TLeaf tFalse) by (exists 12; reflexivity).
      rewrite (evalsTo_det _ _ _ _ e bad). apply other; [discriminate | discriminate |
        intros [? [? h]]; discriminate | exact (fun p => p)].
    + assert (bad : EvalsTo (tSigma A F) (TStem c) tFalse) by (exists 13; reflexivity).
      rewrite (evalsTo_det _ _ _ _ e bad). apply other; [discriminate | discriminate |
        intros [? [? h]]; discriminate | exact (fun p => p)].
    + destruct (sigma_split e) as [m [em seq]]. exact (proj2 (combine x y m em) r seq).
Qed.

Definition RealizedSection (P : Tree -> Prop) (Q : Tree -> Tree -> Prop) (f : Tree) :=
  forall a : Carrier (subsetAssembly P), forall x, realizes (subsetAssembly P) a x ->
    exists b : Carrier (subsetAssembly (Q x)), exists y,
      EvalsTo f x y /\ realizes (subsetAssembly (Q x)) b y.

Theorem sections {P Q f} : ForallSem P Q f <-> RealizedSection P Q f.
Proof.
  split.
  - intros h [a p] x e. change (x = a) in e. subst x.
    destruct (h a p) as [y [ey q]]. exists (exist _ y q), y. exact (conj ey eq_refl).
  - intros h x p. destruct (h (exist _ x p) x eq_refl) as [[b q] [y [ey e]]].
    change (y = b) in e. subst y. exists b. exact (conj ey q).
Qed.

Theorem constructors {k A F P Q} (fam : Family k A F P Q) :
    Interprets k (tSigma A F) (SigmaSem P Q) /\ Interprets k (tPi A F) (RealizedSection P Q) /\
    Interprets k (tW A F) (WSem P Q).
Proof.
  split; [exact (interpret (tySemEff_sigma fam)) | ]. destruct fam as [ha tot sem].
  split; [ | exact (interpret (tySemEff_w ha tot sem))].
  destruct (interpret (tySemEff_pi ha tot sem)) as [form mem].
  split; [exact form | intro f; rewrite mem; apply sections].
Qed.

Theorem w_induction {P : Tree -> Prop} {Q : Tree -> Tree -> Prop} (R : Tree -> Prop)
    (step : forall a f, P a -> (forall b, Q a b -> exists y, EvalsTo f b y) ->
      (forall b y, Q a b -> EvalsTo f b y -> WSem P Q y) ->
      (forall b y, Q a b -> EvalsTo f b y -> R y) -> R (TFork a f)) :
    forall w, WSem P Q w -> R w.
Proof. intros w h. induction h. apply step; assumption. Qed.

Theorem universe_decode (j : nat) : Interprets (S j) (tUniv j) (Formed j).
Proof.
  assert (ty : EffTy (S j) (tUniv j) (EffTyUpto (S j) j)) by
    (apply tySemEff_univ; exact (le_n _)).
  split; [eexists; exact ty | intro v; rewrite (realizes_iff ty); apply effTyUpto_lt; exact (le_n _)].
Qed.

Theorem universe_closed {k A F P Q} (fam : Family k A F P Q) :
    Realizes (S k) (tUniv k) (tSigma A F) /\ Realizes (S k) (tUniv k) (tPi A F) /\
    Realizes (S k) (tUniv k) (tW A F).
Proof.
  destruct (constructors fam) as [[sigma _] [[pi _] [w _]]].
  pose proof (proj2 (universe_decode k)) as code.
  exact (conj (proj2 (code _) sigma) (conj (proj2 (code _) pi) (proj2 (code _) w))).
Qed.

(* Tree inspects its input. Any is a constant, with the same verdict on closed trees. *)
Theorem tree_any_distinct : t_Tree <> tAny /\
    forall x, EvalsTo t_Tree x tTrue /\ EvalsTo tAny x tTrue.
Proof.
  split.
  - intro h. pose proof (f_equal pair_fst_m h) as bad.
    change (t_fix_sig = TLeaf) in bad. discriminate bad.
  - intro x. exact (conj (tree_total x) (evals_K _ _)).
Qed.

Theorem equality_decode (a b : Tree) : Interprets 0 (tEq a b) (fun v => v = tTrue /\ a = b).
Proof.
  split; [eexists; exact (tEq_tySem a b) | intro v; rewrite (realizes_iff (tEq_tySem a b))].
  split; [apply tEq_eval_true_inv | intros [-> ->]].
  pose proof (Eq_l3 b b tTrue) as e. unfold Eq_m in e. rewrite tree_eq_refl in e. exact e.
Qed.

Lemma all_trees {T} (e : forall v, EvalsTo T v tTrue) : Interprets 0 T (fun _ => True).
Proof.
  assert (h : EffTy 0 T (fun v => EvalsTo T v tTrue)).
  { apply tySemEff_bool. intros v r ev. left. exact (evalsTo_det _ _ _ _ ev (e v)). }
  split; [eexists; exact h | intro v; rewrite (realizes_iff h); split; intro; [exact I | apply e]].
Qed.

Theorem base_decode :
    Interprets 0 tEmpty (fun _ => False) /\ Interprets 0 tUnit (fun v => v = tTrue) /\
    Interprets 0 t_Bool (fun v => v = tTrue \/ v = tFalse) /\
    Interprets 0 t_Tree (fun _ => True) /\ Interprets 0 tAny (fun _ => True).
Proof.
  assert (hb : EffTy 0 t_Bool (fun v => EvalsTo t_Bool v tTrue)).
  { apply tySemEff_bool. intros v r e. rewrite (evalsTo_det _ _ _ _ e (Bool_l1 v)).
    destruct v as [|c|]; [|destruct c|]; first [left; reflexivity|right; reflexivity]. }
  split.
  { split; [eexists; exact tEmpty_tySem | intro v; rewrite (realizes_iff tEmpty_tySem)].
    split; [apply K_eval_false_absurd | contradiction]. }
  split.
  { split; [eexists; exact tUnit_tySem | intro v; rewrite (realizes_iff tUnit_tySem)].
    split; [intro h; exact (is_leaf_inv (evalsTo_det _ _ _ _ (is_leaf_l1 v) h)) |
      intros ->; exact (is_leaf_l1 tTrue)]. }
  split.
  { split; [eexists; exact hb | intro v; rewrite (realizes_iff hb)]. split.
    - intro h. pose proof (evalsTo_det _ _ _ _ (Bool_l1 v) h) as eq.
      destruct v as [|c|]; [|destruct c|]; first [left; reflexivity | right; reflexivity | discriminate].
    - intros [-> | ->]; exact (Bool_l1 _). }
  exact (conj (all_trees tree_total) (all_trees (evals_K tTrue))).
Qed.

Module Type MIN_REALIZABILITY_SPEC.
  Include MIN_B_SPEC.
  Parameter pca : ReflectivePCA EvalsTo.
  Parameter dependent : forall k A F P Q, Family k A F P Q ->
    Interprets k (tSigma A F) (SigmaSem P Q) /\ Interprets k (tPi A F) (RealizedSection P Q) /\
    Interprets k (tW A F) (WSem P Q).
  Parameter decode : forall j, Interprets (S j) (tUniv j) (Formed j).
  Parameter closed : forall k A F P Q, Family k A F P Q ->
    Realizes (S k) (tUniv k) (tSigma A F) /\ Realizes (S k) (tUniv k) (tPi A F) /\
    Realizes (S k) (tUniv k) (tW A F).
  Parameter accepted : forall {k h T v pf}, Formed k T -> RowHandler h ->
    EvalsTo4 t_check_eff h T v pf tTrue -> ExactIn T v.
  Parameter certified : forall {k row deps T v pf}, Formed k T ->
    EvalsTo t_B (TFork row (TFork deps (TFork T (TFork v pf)))) tTrue -> ExactIn T v.
End MIN_REALIZABILITY_SPEC.

Module MinRealizabilitySpec : MIN_REALIZABILITY_SPEC.
  Include MinBProofs.
  Definition pca := treePCA.
  Definition dependent := @constructors.
  Definition decode := universe_decode.
  Definition closed := @universe_closed.

  Theorem accepted {k h T v pf} (form : Formed k T) (row : RowHandler h)
      (ok : EvalsTo4 t_check_eff h T v pf tTrue) : ExactIn T v.
  Proof. apply exact_iff. split; [exists k; exact form | exact (check_eff_sound _ _ _ _ row ok)]. Qed.

  Theorem certified {k row deps T v pf} (form : Formed k T)
      (ok : EvalsTo t_B (TFork row (TFork deps (TFork T (TFork v pf)))) tTrue) : ExactIn T v.
  Proof. apply exact_iff. split; [exists k; exact form | exact (check_cert_sound _ _ _ _ _ ok)]. Qed.
End MinRealizabilitySpec.

Print Assumptions treePCA.
Print Assumptions exact_iff.
Print Assumptions formed_cumul.
Print Assumptions realizes_iff.
Print Assumptions sigma_join.
Print Assumptions tySemEff_sigma.
Print Assumptions sections.
Print Assumptions constructors.
Print Assumptions w_induction.
Print Assumptions universe_decode.
Print Assumptions universe_closed.
Print Assumptions tree_any_distinct.
Print Assumptions equality_decode.
Print Assumptions base_decode.
Print Assumptions MinRealizabilitySpec.accepted.
Print Assumptions MinRealizabilitySpec.certified.
