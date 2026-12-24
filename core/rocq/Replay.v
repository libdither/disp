From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree KernelTree Lift KernelLift Store Model Proofs StoreReplay.
Import KernelTree KernelLift.

Record Replay (s : SoundStore) := {
  root : Tree;
  check : Tree -> Tree;
  deps : Tree -> Tree -> Tree -> Tree;
  ingest : Tree -> Tree -> Tree -> Tree;
  handler : Tree -> Tree;
  partialHandler : Tree -> Tree -> (Tree -> Tree) -> Tree;
  dispatch : Tree -> Tree -> (Tree -> Tree) -> Tree -> Tree;
  computes : forall c, EvalsTo root c (check c);
  node : forall c, check c = match c with
    | TFork row (TFork ds (TFork ty (TFork v pf))) =>
      let env := deps row (initial s) ds in
      selT (row_subset_m row t_ROW_INTENSIONAL)
        (selT (is_stem_m env)
          (eff_engine_m (handler row) (partialHandler row) (dispatch row) pf
            (TFork (TFork (pair_fst_m env) TLeaf) (TFork (goal_call_m (TStem ty) (TStem v)) pf)))
          tFalse) tFalse
    | _ => tFalse
    end;
  imports : forall row e ds, deps row e ds = match ds with
    | TLeaf => TStem e
    | TStem _ => TLeaf
    | TFork c cs =>
      let body := pair_snd_m (pair_snd_m c) in
      selT (selT (row_subset_m (pair_fst_m c) row) (check c) tFalse)
        (deps row (ingest e (pair_fst_m body) (pair_fst_m (pair_snd_m body))) cs) TLeaf
    end
}.

Arguments root {s}.
Arguments check {s}.
Arguments deps {s}.
Arguments ingest {s}.
Arguments handler {s}.
Arguments partialHandler {s}.
Arguments dispatch {s}.
Arguments computes {s}.
Arguments node {s}.
Arguments imports {s}.

Definition exportedReplay : Replay activeStore.
Proof.
  refine {| root := t_check_cert; check := check_cert_m;
            deps := fun row e => cert_walk_m (TStem (TFork row e));
            ingest := Ty_assume_verified_m; handler := dispatch_row_c1;
            partialHandler := dispatch_row_c2; dispatch := dispatch_row_m;
            computes := check_cert_l1 |}.
  - intros [| |l [| |ds [| |ty [| |v pf]]]]; reflexivity.
  - intros row e []; reflexivity.
Defined.

Definition Agree s t (f g : Tree -> Tree) :=
  forall x y, Related s t x y -> forall n tail,
    f (TFork (TFork x n) tail) = g (TFork (TFork y n) tail).

Definition HandlersAgree {s t} (A : Replay s) (B : Replay t) :=
  forall row code code' f g, Agree s t f g ->
    Agree s t (dispatch A row code f) (dispatch B row code' g).

Inductive ImportResult (s t : SoundStore) : Tree -> Tree -> Prop :=
  | ImportReject : ImportResult s t TLeaf TLeaf
  | ImportAccept {x y} (h : Related s t x y) : ImportResult s t (TStem x) (TStem y).

Definition ImportsAgree {s t} (A : Replay s) (B : Replay t) :=
  forall x y, Related s t x y -> forall ty v, Related s t (ingest A x ty v) (ingest B y ty v).

Section Agreement.
Context {s t : SoundStore} {A : Replay s} {B : Replay t}.
Context (handlers : HandlersAgree A B).

Theorem engine_agreement row branch :
    Agree s t (eff_engine_m (handler A row) (partialHandler A row) (dispatch A row) branch)
      (eff_engine_m (handler B row) (partialHandler B row) (dispatch B row) branch).
Proof.
  induction branch as [| |l il r ir]; intros x y h n tail;
    pose proof (proj1 (store_observations h TLeaf TLeaf TLeaf TLeaf TLeaf)) as flag;
    cbn [eff_engine_m pair_fst_m pair_snd_m triT]; rewrite flag; try reflexivity.
  pose proof (handlers row (eff_engine_c2 (handler A row) (partialHandler A row) (dispatch A row) r)
    (eff_engine_c2 (handler B row) (partialHandler B row) (dispatch B row) r)
    _ _ ir x y h n) as step.
  rewrite step, (il x y h n), (ir x y h n). reflexivity.
Qed.

Context (add : ImportsAgree A B).

Theorem walk_agreement c :
    check A c = check B c /\
    forall row x y, Related s t x y -> ImportResult s t (deps A row x c) (deps B row y c).
Proof.
  induction c as [| |l r il ir ideps _] using payloadInd; split.
  - rewrite (node A), (node B). reflexivity.
  - intros row x y h. rewrite (imports A), (imports B). constructor. exact h.
  - rewrite (node A), (node B). reflexivity.
  - intros row x y h. rewrite (imports A), (imports B). constructor.
  - rewrite (node A), (node B).
    destruct r as [| |ds [| |ty [| |v pf]]]; try reflexivity.
    assert (dep : ImportResult s t (deps A l (initial s) ds) (deps B l (initial t) ds)).
    { apply (proj2 ideps). constructor. }
    destruct dep as [|x y h]; [reflexivity |].
    apply (f_equal (fun z => selT (row_subset_m l t_ROW_INTENSIONAL) z tFalse)).
    exact (engine_agreement l pf x y h TLeaf (TFork (goal_call_m (TStem ty) (TStem v)) pf)).
  - intros row x y h. rewrite (imports A), (imports B), (proj1 il).
    destruct (selT (row_subset_m (pair_fst_m l) row) (check B l) tFalse).
    + apply (proj2 ir). apply add. exact h.
    + constructor.
    + constructor.
Qed.

Theorem replay_of_agreement c r : EvalsTo (root A) c r <-> EvalsTo (root B) c r.
Proof.
  pose proof (proj1 (walk_agreement c)) as eq. split; intro e.
  - rewrite <- (evalsTo_det _ _ _ _ (computes A c) e), eq. apply computes.
  - rewrite <- (evalsTo_det _ _ _ _ (computes B c) e), <- eq. apply computes.
Qed.
End Agreement.

Print Assumptions exportedReplay.
Print Assumptions engine_agreement.
Print Assumptions walk_agreement.
Print Assumptions replay_of_agreement.
