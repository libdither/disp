(*
  Disp Verified Seed (`T_0`): rules used by the generated lifting (`SeedLift.v`)
  =============================================================================
  `selT` and `triT` are the host-side readings of a triage node; the `evals_*` rules
  below, with the ones in `Tree.v`, are every step the generated derivations take.
*)
From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree.

(* `if c is leaf then a else b`: a triage whose stem and fork arms ignore their arguments. *)
Definition selT (c a b : Tree) : Tree :=
  match c with
  | TLeaf => a
  | _ => b
  end.

(* General triage on `x`. *)
Definition triT (l : Tree) (s : Tree -> Tree) (b : Tree -> Tree -> Tree) (x : Tree) : Tree :=
  match x with
  | TLeaf => l
  | TStem c => s c
  | TFork u w => b u w
  end.

Lemma evals_I : forall x, EvalsTo (TFork (TFork TLeaf TLeaf) TLeaf) x x.
Proof.
  intros [| c | u v].
  - apply evals_triage_leaf.
  - apply evals_triage_stem. apply evals_leaf.
  - apply evals_triage_fork with (w := TStem u). apply evals_leaf. apply evals_stem.
Qed.

Lemma evals_sel : forall l e x,
  EvalsTo (TFork (TFork l (TFork TLeaf e)) (TFork TLeaf (TFork TLeaf e))) x (selT x l e).
Proof.
  intros l e [| c | u v].
  - apply evals_triage_leaf.
  - apply evals_triage_stem. apply evals_K.
  - apply evals_triage_fork with (w := TFork TLeaf e); apply evals_K.
Qed.

Lemma evals_sel_app : forall c a b x ra rb,
  EvalsTo a x ra -> EvalsTo b x rb -> EvalsTo (selT c a b) x (selT c ra rb).
Proof.
  intros [| c | u v] a b x ra rb ha hb; assumption.
Qed.

Lemma evals_triT : forall l s b x (sf bf1 : Tree -> Tree) (bf : Tree -> Tree -> Tree),
  (forall c, EvalsTo s c (sf c)) ->
  (forall u, EvalsTo b u (bf1 u)) ->
  (forall u w, EvalsTo (bf1 u) w (bf u w)) ->
  EvalsTo (TFork (TFork l s) b) x (triT l sf bf x).
Proof.
  intros l s b [| c | u w] sf bf1 bf hs hb1 hb2.
  - apply evals_triage_leaf.
  - apply evals_triage_stem. apply hs.
  - apply evals_triage_fork with (w := bf1 u). apply hb1. apply hb2.
Qed.

Arguments evals_S {c b x v1 v2 r} & _ _ _.
Arguments evals_S_K {c b x w} & _.
Arguments evals_triage_stem {l s b c r} & _.
Arguments evals_triage_fork {l s b u v w r} & _ _.
Arguments evals_sel_app {c a b x ra rb} & _ _.
Arguments evals_triT {l s b x sf bf1 bf} & _ _ _.

Lemma payloadInd (P : Tree -> Prop)
    (leaf : P TLeaf) (stem : forall x, P x -> P (TStem x))
    (fork : forall l r, P l -> P r ->
      P (triT TLeaf (fun x => x) (fun x _ => x) r) ->
      P (triT TLeaf (fun x => x) (fun _ y => y) r) -> P (TFork l r)) :
    forall x, P x.
Proof.
  assert (all : forall t, P t /\ P (triT TLeaf (fun x => x) (fun x _ => x) t) /\
                        P (triT TLeaf (fun x => x) (fun _ y => y) t)).
  { induction t as [|c [hc _]|l [hl _] r [hr [hu hw]]].
    - exact (conj leaf (conj leaf leaf)).
    - exact (conj (stem c hc) (conj hc hc)).
    - exact (conj (fork l r hl hr hu hw) (conj hl hr)). }
  exact (fun x => proj1 (all x)).
Qed.
