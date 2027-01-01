(*
  Disp Verified Core: Shared Parameterized Certificate Walker Proofs (Rocq 9)
  ===========================================================================
  1:1 constructive mirror of `core/lean/WalkTh.lean` (zero axioms).
  Shared by `Proofs.v` (`core/kernel.disp`), `ExtProofs.v`
  (`core/power_kernels.disp`), and `MinProofs.v` (`core/min_kernel.disp`),
  with zero dependency on `KernelTree`, `MinTree`, or `Store`.
*)
From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree Lift.

Module WalkTh.

Notation askAllowed := TLeaf (only parsing).
Notation askLe := (TFork TLeaf TLeaf) (only parsing).
Notation askCheck := (TFork TLeaf (TFork TLeaf TLeaf)) (only parsing).
Notation askAssume := (TFork TLeaf (TFork TLeaf (TFork TLeaf TLeaf))) (only parsing).

Definition fst (p : Tree) : Tree := triT TLeaf (fun x => x) (fun l _ => l) p.
Definition snd (p : Tree) : Tree := triT TLeaf (fun x => x) (fun _ r => r) p.
Definition isStem (v : Tree) : Tree :=
  triT (TStem TLeaf) (fun _ => TLeaf) (fun _ _ => TStem TLeaf) v.
Definition certTy (c : Tree) : Tree := fst (snd (snd c)).
Definition certVal (c : Tree) : Tree := fst (snd (snd (snd c))).

Lemma when_true {c a : Tree} (h : selT c a (TStem TLeaf) = TLeaf) :
  c = TLeaf /\ a = TLeaf.
Proof. destruct c; try discriminate h. exact (conj eq_refl h). Qed.

(* What environments and accepted claims mean, as preserved by a theory's answers. *)
Record TheoryModel (emptyEnv : Tree) (ask : Tree -> Tree -> Tree) := {
  Inv : Tree -> Prop;
  ClaimOk : Tree -> Tree -> Tree -> Prop;
  model_empty : Inv emptyEnv;
  model_check : forall mode env T v pf, ask askAllowed mode = TLeaf -> Inv env ->
    ask askCheck (TFork mode (TFork env (TFork T (TFork v pf)))) = TLeaf -> ClaimOk mode T v;
  model_assume : forall mode env dep, ask askLe (TFork (fst dep) mode) = TLeaf -> Inv env ->
    ClaimOk (fst dep) (certTy dep) (certVal dep) -> Inv (ask askAssume (TFork env dep))
}.
Arguments Inv {emptyEnv ask}.
Arguments ClaimOk {emptyEnv ask}.
Arguments model_empty {emptyEnv ask}.
Arguments model_check {emptyEnv ask} _ {mode env T v pf}.
Arguments model_assume {emptyEnv ask} _ {mode env dep}.

(* Transitive dependency path through certificate import lists. *)
Inductive ImportPath (rowHas : Tree -> Tree -> Tree) : Tree -> Tree -> Prop :=
  | PathHere (m : Tree) : ImportPath rowHas m m
  | PathStep {row deps T v pf dep dst}
      (edge : rowHas deps dep = TLeaf) (path : ImportPath rowHas dep dst) :
      ImportPath rowHas (TFork row (TFork deps (TFork T (TFork v pf)))) dst.
Arguments PathHere {rowHas}.
Arguments PathStep {rowHas row deps T v pf dep dst}.

(* Structural unfolding equations satisfied by `cert_walk_th_m` in both kernels. *)
Record WalkSpec (emptyEnv : Tree) (ask : Tree -> Tree -> Tree) (walk : Tree -> Tree -> Tree) : Prop := {
  dep_leaf : forall mode env, isStem (walk (TStem (TFork mode env)) TLeaf) = TLeaf ->
    fst (walk (TStem (TFork mode env)) TLeaf) = env;
  dep_stem : forall mode env x, isStem (walk (TStem (TFork mode env)) (TStem x)) <> TLeaf;
  cert_shape : forall c, walk TLeaf c = TLeaf ->
    exists mode deps T v pf, c = TFork mode (TFork deps (TFork T (TFork v pf)));
  on_cert : forall mode deps T v pf,
    let list := walk (TStem (TFork mode emptyEnv)) deps in
    walk TLeaf (TFork mode (TFork deps (TFork T (TFork v pf)))) =
      selT (ask askAllowed mode) (selT (isStem list)
        (ask askCheck (TFork mode (TFork (fst list) (TFork T (TFork v pf)))))
        (TStem TLeaf)) (TStem TLeaf);
  on_cons : forall mode env dep rest,
    walk (TStem (TFork mode env)) (TFork dep rest) =
      selT (selT (ask askLe (TFork (fst dep) mode)) (walk TLeaf dep) (TStem TLeaf))
        (walk (TStem (TFork mode (ask askAssume (TFork env dep)))) rest) TLeaf
}.
Arguments dep_leaf {emptyEnv ask walk}.
Arguments dep_stem {emptyEnv ask walk}.
Arguments cert_shape {emptyEnv ask walk}.
Arguments on_cert {emptyEnv ask walk}.
Arguments on_cons {emptyEnv ask walk}.

Section Walk.
Context {emptyEnv : Tree} {ask : Tree -> Tree -> Tree} {walk : Tree -> Tree -> Tree}.

(* An accepted certificate has five fields, an allowed mode, checked imports, and a checked claim. *)
Lemma walk_cert (ws : WalkSpec emptyEnv ask walk) {c} (ok : walk TLeaf c = TLeaf) :
  exists mode deps T v pf, c = TFork mode (TFork deps (TFork T (TFork v pf))) /\
    ask askAllowed mode = TLeaf /\
    isStem (walk (TStem (TFork mode emptyEnv)) deps) = TLeaf /\
    ask askCheck (TFork mode (TFork (fst (walk (TStem (TFork mode emptyEnv)) deps))
      (TFork T (TFork v pf)))) = TLeaf.
Proof.
  destruct (cert_shape ws c ok) as [mode [deps [T [v [pf e]]]]].
  subst c. rewrite (on_cert ws) in ok.
  destruct (when_true ok) as [allowed rest].
  destruct (when_true rest) as [imports checked].
  exists mode, deps, T, v, pf. exact (conj eq_refl (conj allowed (conj imports checked))).
Qed.

(* An accepted import list admits its head, checks it, and extends the environment by it. *)
Lemma walk_import (ws : WalkSpec emptyEnv ask walk) {mode env dep rest}
    (ok : isStem (walk (TStem (TFork mode env)) (TFork dep rest)) = TLeaf) :
  let next := walk (TStem (TFork mode (ask askAssume (TFork env dep)))) rest in
  ask askLe (TFork (fst dep) mode) = TLeaf /\ walk TLeaf dep = TLeaf /\
    isStem next = TLeaf /\ walk (TStem (TFork mode env)) (TFork dep rest) = next.
Proof.
  rewrite (on_cons ws) in ok |- *.
  destruct (ask askLe (TFork (fst dep) mode)); try discriminate ok.
  destruct (walk TLeaf dep); try discriminate ok.
  exact (conj eq_refl (conj eq_refl (conj ok eq_refl))).
Qed.

(* Soundness of `cert_walk_th` for any model of its theory. *)
Theorem cert_walk_th_sound (ws : WalkSpec emptyEnv ask walk)
    (M : TheoryModel emptyEnv ask) (node : Tree) :
  (walk TLeaf node = TLeaf -> ClaimOk M (fst node) (certTy node) (certVal node)) /\
  forall mode env, Inv M env -> isStem (walk (TStem (TFork mode env)) node) = TLeaf ->
    Inv M (fst (walk (TStem (TFork mode env)) node)).
Proof.
  induction node as [| x _ | l r il ir ideps _] using payloadInd.
  - split.
    + intro h. destruct (cert_shape ws TLeaf h) as [? [? [? [? [? e]]]]]. discriminate e.
    + intros mode env he h. rewrite (dep_leaf ws mode env h). exact he.
  - split.
    + intro h. destruct (cert_shape ws (TStem x) h) as [? [? [? [? [? e]]]]]. discriminate e.
    + intros mode env _ h. exfalso. exact (dep_stem ws mode env x h).
  - split.
    + intro h. destruct (walk_cert ws h) as [mode [deps [T [v [pf [e [allowed [imports checked]]]]]]]].
      injection e as -> ->.
      exact (model_check M allowed (proj2 ideps _ _ (model_empty M) imports) checked).
    + intros mode env he h. destruct (walk_import ws h) as [le [checked [rest e]]]. rewrite e.
      exact (proj2 ir _ _ (model_assume M le he (proj1 il checked)) rest).
Qed.

(* Every listed import is admitted by the importer's mode and is itself accepted. *)
Lemma walk_dep (ws : WalkSpec emptyEnv ask walk) {rowHas : Tree -> Tree -> Tree}
    (rowHas_mem : forall deps dep, rowHas deps dep = TLeaf ->
      match deps with TFork hd tl => hd = dep \/ rowHas tl dep = TLeaf | _ => False end)
    {mode deps dep} (edge : rowHas deps dep = TLeaf) : forall env,
  isStem (walk (TStem (TFork mode env)) deps) = TLeaf ->
  ask askLe (TFork (fst dep) mode) = TLeaf /\ walk TLeaf dep = TLeaf.
Proof.
  revert edge. induction deps as [| x _ | hd _ tl ih]; intros edge env ok.
  - exfalso. exact (rowHas_mem TLeaf dep edge).
  - exfalso. exact (rowHas_mem (TStem x) dep edge).
  - destruct (walk_import ws ok) as [le [checked [rest _]]].
    destruct (rowHas_mem (TFork hd tl) dep edge) as [heq | tail].
    + subst hd. exact (conj le checked).
    + exact (ih tail _ rest).
Qed.

(* A property of modes that imports inherit holds along every import path. *)
Theorem cert_walk_th_policy (ws : WalkSpec emptyEnv ask walk) {rowHas : Tree -> Tree -> Tree}
    (rowHas_mem : forall deps dep, rowHas deps dep = TLeaf ->
      match deps with TFork hd tl => hd = dep \/ rowHas tl dep = TLeaf | _ => False end)
    {Safe : Tree -> Prop}
    (inherit : forall dep mode, ask askLe (TFork dep mode) = TLeaf -> Safe mode -> Safe dep) {m dst}
    (path : ImportPath rowHas m dst) (ok : walk TLeaf m = TLeaf) (safe : Safe (fst m)) :
  Safe (fst dst).
Proof.
  induction path as [| row deps T v pf dep dst edge path ih]; [exact safe |].
  destruct (walk_cert ws ok) as [mode' [deps' [T' [v' [pf' [e [_ [imports _]]]]]]]].
  injection e as <- <- _ _ _. destruct (walk_dep ws rowHas_mem edge _ imports) as [le checked].
  exact (ih checked (inherit _ _ le safe)).
Qed.

End Walk.
End WalkTh.
