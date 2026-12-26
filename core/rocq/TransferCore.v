(*
  Disp Verified Core: Shared Parameterized Certified Transfer Core (Rocq 9)
  =========================================================================
  1:1 constructive mirror of `core/lean/TransferCore.lean` (zero axioms).
  Pure Layer 0+1 transfer logic shared by both `Transfer.v` (`core/kernel.disp`)
  and `MinTransfer.v` (`core/min_kernel.disp`), with ZERO dependency on `KernelTree`
  or `MinTree`.
*)
From Corelib Require Import Init.Prelude Lists.ListDef.
From DispCore Require Import Tree Lift Semantics Sem.

Module Type TRANSFER_ENV.
  Parameter t_id_comb : Tree.
  Parameter t_tree_eq : Tree.
  Parameter t_Pair : Tree.
  Parameter t_Pi : Tree.
  Parameter t_Tree : Tree.
  Parameter t_Eq : Tree.
  Parameter t_Data : Tree.
  Parameter t_ROW_ELIM : Tree.
  Parameter tEmpty : Tree.
  Parameter pair_fst_m : Tree -> Tree.
  Parameter pair_snd_m : Tree -> Tree.
  Parameter row_has_m : Tree -> Tree -> Tree.
  Parameter row_subset_m : Tree -> Tree -> Tree.
  Parameter compose_m : Tree -> Tree -> Tree.
  Parameter delayed_c1 : Tree -> Tree.
  Parameter delayed_m : Tree -> Tree -> Tree.
  Parameter Data_m : Tree -> Tree.
  Parameter Pair_c1 : Tree -> Tree.
  Parameter Pi_c1 : Tree -> Tree.
  Parameter Eq_c1 : Tree -> Tree.
  Parameter tPi : Tree -> Tree -> Tree.
  Parameter tPair : Tree -> Tree -> Tree.
  Parameter tEq : Tree -> Tree -> Tree.
  Parameter tree_eq_c1 : Tree -> Tree.
  Parameter tree_eq_m : Tree -> Tree -> Tree.
  Parameter PackedClaims : list (Tree * Tree) -> Tree -> Tree -> Prop.
  Parameter ImportPath : Tree -> Tree -> Prop.
  Parameter RowPolicy : (Tree -> Prop) -> Tree -> Prop.
  Parameter ElimRow : Tree -> Prop.
  Parameter Formed : nat -> Tree -> Prop.
  Parameter ExactIn : Tree -> Tree -> Prop.
  Parameter SigmaSem : (Tree -> Prop) -> (Tree -> Tree -> Prop) -> Tree -> Prop.

  Axiom packed_single : forall T v, PackedClaims ((T, v) :: nil) T v.
  Axiom exact_iff : forall T v, ExactIn T v <-> (exists k, Formed k T) /\ SemInhabits T v.
  Axiom elim_row_of : forall r, RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = TLeaf) r -> ElimRow r.
  Axiom elim_row_self : RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = TLeaf) t_ROW_ELIM.
  Axiom pair_fst_fork : forall a b, pair_fst_m (TFork a b) = a.
  Axiom pair_snd_fork : forall a b, pair_snd_m (TFork a b) = b.
  Axiom row_has_fork : forall hd tl x, row_has_m (TFork hd tl) x = selT (tree_eq_m hd x) tTrue (row_has_m tl x).
  Axiom row_has_leaf_ne : forall x, row_has_m TLeaf x <> tTrue.
  Axiom row_has_stem_ne : forall s x, row_has_m (TStem s) x <> tTrue.
  Axiom row_has_allowed : forall row larger cap,
    row_subset_m row larger = tTrue -> row_has_m row cap = tTrue -> row_has_m larger cap = tTrue.
  Axiom row_policy_iff : forall P row, RowPolicy P row <-> (forall cap, row_has_m row cap = tTrue -> P cap).
  Axiom import_path_ind : forall (Q : Tree -> Tree -> Prop),
    (forall c, Q c c) ->
    (forall row deps T v pf dep dst,
      row_has_m deps dep = tTrue -> ImportPath dep dst -> Q dep dst ->
      Q (TFork row (TFork deps (TFork T (TFork v pf)))) dst) ->
    forall c dst, ImportPath c dst -> Q c dst.
  Axiom import_path_cases : forall row deps T v pf dst,
    ImportPath (TFork row (TFork deps (TFork T (TFork v pf)))) dst ->
    TFork row (TFork deps (TFork T (TFork v pf))) = dst \/
      exists dep, row_has_m deps dep = tTrue /\ ImportPath dep dst.
  Axiom import_path_step : forall row deps T v pf dep dst,
    row_has_m deps dep = tTrue -> ImportPath dep dst ->
    ImportPath (TFork row (TFork deps (TFork T (TFork v pf)))) dst.
  Axiom evals_id : forall x, EvalsTo t_id_comb x x.
  Axiom compose_def : forall f g, compose_m f g = TFork (TStem (TFork TLeaf f)) g.
  Axiom delayed_l2 : forall P c, EvalsTo (delayed_c1 P) c (delayed_m P c).
  Axiom delayed_def : forall P c, delayed_m P c = TFork (TStem (TFork TLeaf P)) (TFork TLeaf c).
  Axiom Data_l1 : forall P, EvalsTo t_Data P (Data_m P).
  Axiom Data_def : forall P, Data_m P = compose_m (tree_eq_c1 tTrue) P.
  Axiom Pair_l1 : forall A, EvalsTo t_Pair A (Pair_c1 A).
  Axiom Pair_l2 : forall A B, EvalsTo (Pair_c1 A) B (tPair A B).
  Axiom Pi_l1 : forall A, EvalsTo t_Pi A (Pi_c1 A).
  Axiom Pi_l2 : forall A F, EvalsTo (Pi_c1 A) F (tPi A F).
  Axiom Eq_l1 : forall a, EvalsTo t_Eq a (Eq_c1 a).
  Axiom Eq_l2 : forall a b, EvalsTo (Eq_c1 a) b (tEq a b).
  Axiom tree_eq_l1 : forall x, EvalsTo t_tree_eq x (tree_eq_c1 x).
  Axiom tree_eq_l2 : forall x y, EvalsTo (tree_eq_c1 x) y (tree_eq_m x y).
  Axiom tree_eq_c1_notK : forall x y, tree_eq_c1 x <> TFork TLeaf y.
  Axiom tree_eq_refl : forall x, tree_eq_m x x = tTrue.
  Axiom tree_eq_inv : forall x y, tree_eq_m x y = tTrue -> x = y.
  Axiom tree_total : forall x, EvalsTo t_Tree x tTrue.
  Axiom tySemEff_data : forall P, EffTy 0 (Data_m P) (fun v => EvalsTo (Data_m P) v tTrue).
  Axiom tySemEff_pi : forall k A F PA Q,
    EffTy k A PA ->
    (forall a, PA a -> exists B, EvalsTo F a B) ->
    (forall a B, PA a -> EvalsTo F a B -> EffTy k B (Q a)) ->
    EffTy k (tPi A F) (ForallSem PA Q).
  Axiom tySemEff_pair : forall k A B PA PB,
    EffTy k A PA -> EffTy k B PB ->
    EffTy k (tPair A B) (SigmaSem PA (fun _ => PB)).
  Axiom sigma_elim : forall PA Q p, SigmaSem PA Q p -> exists x y, p = TFork x y /\ PA x /\ Q x y.
  Axiom tEq_tySem : forall a b, EffTy 0 (tEq a b) (fun v => EvalsTo (tEq a b) v tTrue).
  Axiom tEq_eval_true_inv : forall a b v, EvalsTo (tEq a b) v tTrue -> a = b.
  Axiom tEmpty_absurd : forall v, SemInhabits tEmpty v -> False.
  Axiom reaches_S_inv : forall c b x fs r,
    Reaches (MRun (TFork (TStem c) b) x fs) r ->
    Reaches (MRun c x (FS b x :: fs)) r.
  Axiom reaches_evals_inv : forall f x fs r,
    Reaches (MRun f x fs) r ->
    exists v, EvalsTo f x v /\ Reaches (mDeliver v fs) r.
  Axiom deliver_S_notK_inv : forall t b x fs r,
    (forall w, t <> TFork TLeaf w) ->
    Reaches (mDeliver t (FS b x :: fs)) r ->
    Reaches (MRun b x (FRes t :: fs)) r.
End TRANSFER_ENV.

Module MakeTransfer (E : TRANSFER_ENV).

Local Lemma selT_cases {c a b r : Tree} (h : selT c a b = r) :
    (c = TLeaf /\ a = r) \/ (c <> TLeaf /\ b = r).
Proof.
  destruct c; [left; exact (conj eq_refl h) | right; split; [discriminate | exact h] | right; split; [discriminate | exact h]].
Qed.

Definition certTy (c : Tree) : Tree := E.pair_fst_m (E.pair_snd_m (E.pair_snd_m c)).
Definition certVal (c : Tree) : Tree := E.pair_fst_m (E.pair_snd_m (E.pair_snd_m (E.pair_snd_m c))).

(* External soundness & policy guarantee for any Tree Calculus checker `M`. *)
Record CertifiedChecker (M : Tree) : Prop := {
  entries_sound : forall c entries, EvalsTo M c tTrue ->
    E.PackedClaims entries (certTy c) (certVal c) -> AllInhabit entries;
  policy_sound : forall P c dst, EvalsTo M c tTrue ->
    E.ImportPath c dst -> E.RowPolicy P (E.pair_fst_m c) -> E.RowPolicy P (E.pair_fst_m dst)
}.

Lemma certified_cert_sound {M row deps T v pf} (hM : CertifiedChecker M)
    (ok : EvalsTo M (TFork row (TFork deps (TFork T (TFork v pf)))) tTrue) :
    SemInhabits T v.
Proof.
  assert (hp : E.PackedClaims ((T, v) :: nil)
    (certTy (TFork row (TFork deps (TFork T (TFork v pf)))))
    (certVal (TFork row (TFork deps (TFork T (TFork v pf)))))).
  { unfold certTy, certVal. repeat rewrite E.pair_snd_fork. repeat rewrite E.pair_fst_fork.
    exact (E.packed_single T v). }
  exact (proj1 (entries_sound _ hM _ _ ok hp)).
Qed.

Lemma certified_realizes {M k row deps T v pf} (hM : CertifiedChecker M)
    (form : E.Formed k T)
    (ok : EvalsTo M (TFork row (TFork deps (TFork T (TFork v pf)))) tTrue) :
    E.ExactIn T v.
Proof. apply E.exact_iff. split; [exists k; exact form | exact (certified_cert_sound hM ok)]. Qed.

Lemma certified_elim_policy {M body dst} (hM : CertifiedChecker M)
    (ok : EvalsTo M (TFork E.t_ROW_ELIM body) tTrue)
    (path : E.ImportPath (TFork E.t_ROW_ELIM body) dst) :
    E.ElimRow (E.pair_fst_m dst).
Proof.
  apply E.elim_row_of.
  apply (policy_sound _ hM _ _ _ ok path).
  rewrite E.pair_fst_fork. exact E.elim_row_self.
Qed.

(* Claim, root-row, and transitive dependency-policy preservation across translation. *)
Definition SameClaim (c d : Tree) : Prop :=
  certTy c = certTy d /\
  certVal c = certVal d /\
  (forall P, E.RowPolicy P (E.pair_fst_m c) -> E.RowPolicy P (E.pair_fst_m d)) /\
  (forall P dst, E.ImportPath c dst ->
    (forall dst', E.ImportPath d dst' -> E.RowPolicy P (E.pair_fst_m d) -> E.RowPolicy P (E.pair_fst_m dst')) ->
    E.RowPolicy P (E.pair_fst_m c) -> E.RowPolicy P (E.pair_fst_m dst)).

Theorem sameClaim_refl (c : Tree) : SameClaim c c.
Proof.
  split; [reflexivity | split; [reflexivity | split; [intros P h; exact h | intros P dst path hP safe; exact (hP dst path safe)]]].
Qed.

Theorem sameClaim_trans {c c1 d : Tree} (h1 : SameClaim c c1) (h2 : SameClaim c1 d) :
    SameClaim c d.
Proof.
  destruct h1 as [ty1 [val1 [r1 p1]]]. destruct h2 as [ty2 [val2 [r2 p2]]].
  repeat split.
  - exact (eq_trans ty1 ty2).
  - exact (eq_trans val1 val2).
  - intros P safe. exact (r2 P (r1 P safe)).
  - intros P dst path hM safe.
    exact (p1 P dst path (fun dst1 path1 safe1 => p2 P dst1 path1 hM safe1) safe).
Qed.

(* Relative soundness: every `F`-accepted certificate translates via `D` to an `M`-accepted
   certificate establishing the same claim and preserving every reachable capability row. *)
Definition Refines (M F D : Tree) : Prop :=
  forall c, EvalsTo F c tTrue -> exists d, EvalsTo D c d /\ EvalsTo M d tTrue /\ SameClaim c d.

Theorem refines_refl (M : Tree) : Refines M M E.t_id_comb.
Proof. intros c ok. exists c. exact (conj (E.evals_id c) (conj ok (sameClaim_refl c))). Qed.

Theorem refines_trans {M F1 F2 D1 D2 : Tree}
    (h1 : Refines M F1 D1) (h2 : Refines F1 F2 D2) :
    Refines M F2 (E.compose_m D1 D2).
Proof.
  intros c ok2.
  destruct (h2 c ok2) as [c1 [e2 [ok1 sc1]]].
  destruct (h1 c1 ok1) as [d [e1 [okM sc2]]].
  exists d. rewrite E.compose_def.
  exact (conj (evals_S (evals_K D1 c) e2 e1) (conj okM (sameClaim_trans sc1 sc2))).
Qed.

Theorem transfer_of_refines {M F D : Tree} (hM : CertifiedChecker M) (hr : Refines M F D) :
    CertifiedChecker F.
Proof.
  constructor.
  - intros c entries ok packed.
    destruct (hr c ok) as [d [_ [okM [hty [hval _]]]]].
    rewrite hty, hval in packed. exact (entries_sound _ hM d entries okM packed).
  - intros P c dst ok path safe.
    destruct (hr c ok) as [d [_ [okM [_ [_ [_ hp]]]]]].
    exact (hp P dst path (fun dst' path' safe' => policy_sound _ hM P d dst' okM path' safe') safe).
Qed.

(* ================================================================ *)
(* Computable `SameClaim` checks and reusable soundness criteria    *)
(* ================================================================ *)

Definition SameClaimCheck (sc : Tree) : Prop :=
  forall c d, EvalsTo2 sc c d tTrue -> SameClaim c d.

Theorem sameClaimCheck_eq : SameClaimCheck E.t_tree_eq.
Proof.
  intros c d [f [e1 e2]].
  rewrite (evalsTo_det _ _ _ _ e1 (E.tree_eq_l1 c)) in e2.
  pose proof (E.tree_eq_inv c d (evalsTo_det _ _ _ _ (E.tree_eq_l2 c d) e2)) as eq.
  subst d. exact (sameClaim_refl c).
Qed.

Fixpoint certRowsOk (allowed : Tree) (node : Tree) : Tree :=
  selT (E.row_subset_m (E.pair_fst_m node) allowed)
    (match node with
     | TFork row (TFork deps (TFork _ (TFork _ _))) => depsRowsOk row deps
     | _ => tTrue
     end)
    tFalse
with depsRowsOk (allowed : Tree) (ds : Tree) : Tree :=
  match ds with
  | TFork dep rest => selT (certRowsOk allowed dep) (depsRowsOk allowed rest) tFalse
  | _ => tTrue
  end.

Local Lemma row_subset_policy {P : Tree -> Prop} {row larger : Tree}
    (sub : E.row_subset_m row larger = tTrue) (safe : E.RowPolicy P larger) :
    E.RowPolicy P row.
Proof.
  apply E.row_policy_iff. intros cap hit.
  exact (proj1 (E.row_policy_iff P larger) safe cap (E.row_has_allowed _ _ _ sub hit)).
Qed.

Local Lemma depsRowsOk_mem {allowed deps dep : Tree}
    (ok : depsRowsOk allowed deps = tTrue)
    (edge : E.row_has_m deps dep = tTrue) :
    certRowsOk allowed dep = tTrue.
Proof.
  induction deps as [| s _ | hd _ tl ih].
  - exfalso. exact (E.row_has_leaf_ne dep edge).
  - exfalso. exact (E.row_has_stem_ne s dep edge).
  - cbn [depsRowsOk] in ok.
    destruct (selT_cases ok) as [[hhd htl] | [_ hf]]; [| discriminate].
    rewrite E.row_has_fork in edge.
    destruct (selT_cases edge) as [[heq _] | [_ hrest]].
    + rewrite <- (E.tree_eq_inv _ _ heq). exact hhd.
    + exact (ih htl hrest).
Qed.

Theorem certRowsOk_policy {P : Tree -> Prop} {c dst allowed : Tree}
    (ok : certRowsOk allowed c = tTrue)
    (path : E.ImportPath c dst)
    (safe : E.RowPolicy P (E.pair_fst_m c)) :
    E.RowPolicy P (E.pair_fst_m dst).
Proof.
  refine (E.import_path_ind
    (fun a b => forall al, certRowsOk al a = tTrue -> E.RowPolicy P (E.pair_fst_m a) -> E.RowPolicy P (E.pair_fst_m b))
    (fun _ _ _ hs => hs)
    (fun row deps T v pf dep dst0 edge _ ih al ok0 safe0 => _)
    c dst path allowed ok safe).
  cbn [certRowsOk] in ok0.
  destruct (selT_cases ok0) as [[_ hdeps] | [_ hf]]; [| discriminate].
  pose proof (depsRowsOk_mem hdeps edge) as hdep.
  assert (hsub : E.row_subset_m (E.pair_fst_m dep) row = tTrue).
  { destruct dep; cbn [certRowsOk] in hdep;
    destruct (selT_cases hdep) as [[hs _] | [_ hbad]]; first [exact hs | discriminate]. }
  rewrite E.pair_fst_fork in safe0.
  exact (ih row hdep (row_subset_policy hsub safe0)).
Qed.

Theorem sameClaim_of_certRowsOk {c d : Tree}
    (hty : certTy c = certTy d) (hval : certVal c = certVal d)
    (hrow : E.row_subset_m (E.pair_fst_m d) (E.pair_fst_m c) = tTrue)
    (hdeps : certRowsOk (E.pair_fst_m c) c = tTrue) :
    SameClaim c d.
Proof.
  split; [exact hty | split; [exact hval | split; [intros P safe; exact (row_subset_policy hrow safe) |]]].
  intros P dst path _ safe. exact (certRowsOk_policy hdeps path safe).
Qed.

Theorem sameClaim_of_same_header {row deps ty val pf1 pf2 : Tree} :
    SameClaim (TFork row (TFork deps (TFork ty (TFork val pf1))))
              (TFork row (TFork deps (TFork ty (TFork val pf2)))).
Proof.
  split; [unfold certTy; repeat rewrite E.pair_snd_fork; repeat rewrite E.pair_fst_fork; reflexivity |].
  split; [unfold certVal; repeat rewrite E.pair_snd_fork; repeat rewrite E.pair_fst_fork; reflexivity |].
  split; [intros P h; repeat rewrite E.pair_fst_fork in *; exact h |].
  intros P dst path hP safe.
  destruct (E.import_path_cases _ _ _ _ _ _ path) as [heq | [dep [edge rest]]].
  - subst dst. exact safe.
  - rewrite E.pair_fst_fork in safe.
    apply (hP dst (E.import_path_step _ _ _ _ _ _ _ edge rest)).
    rewrite E.pair_fst_fork. exact safe.
Qed.

(* ================================================================ *)
(* Exported `disp` refinement type `refinesType` and `EffTy 0`      *)
(* ================================================================ *)

Definition tS (a b : Tree) : Tree := TFork (TStem a) b.
Definition tK (a : Tree) : Tree := TFork TLeaf a.

Definition refinesRhs (M D sc : Tree) : Tree :=
  tS (E.compose_m E.t_Pair (E.compose_m E.t_Data (E.delayed_c1 (E.compose_m M D))))
     (E.compose_m E.t_Data (E.delayed_c1 (tS sc D))).

Definition refinesFam (M F D sc : Tree) : Tree :=
  tS (E.compose_m E.t_Pi (E.compose_m E.t_Data (E.delayed_c1 F)))
     (E.compose_m (TStem TLeaf) (refinesRhs M D sc)).

Definition refinesType (M F D sc : Tree) : Tree :=
  E.tPi E.t_Tree (refinesFam M F D sc).

Local Lemma data_delayed_eval (P c : Tree) :
    EvalsTo (E.compose_m E.t_Data (E.delayed_c1 P)) c (E.Data_m (E.delayed_m P c)).
Proof. rewrite E.compose_def. exact (evals_S (evals_K E.t_Data c) (E.delayed_l2 P c) (E.Data_l1 (E.delayed_m P c))). Qed.

Local Lemma refinesRhs_eval (M D sc c : Tree) :
    EvalsTo (refinesRhs M D sc) c
      (E.tPair (E.Data_m (E.delayed_m (E.compose_m M D) c)) (E.Data_m (E.delayed_m (tS sc D) c))).
Proof.
  unfold refinesRhs. rewrite (E.compose_def E.t_Pair).
  exact (evals_S
    (evals_S (evals_K E.t_Pair c) (data_delayed_eval (E.compose_m M D) c) (E.Pair_l1 _))
    (data_delayed_eval (tS sc D) c)
    (E.Pair_l2 _ _)).
Qed.

Local Lemma refinesFam_eval (M F D sc c : Tree) :
    EvalsTo (refinesFam M F D sc) c
      (E.tPi (E.Data_m (E.delayed_m F c))
        (tK (E.tPair (E.Data_m (E.delayed_m (E.compose_m M D) c)) (E.Data_m (E.delayed_m (tS sc D) c))))).
Proof.
  unfold refinesFam. rewrite (E.compose_def E.t_Pi), (E.compose_def (TStem TLeaf)).
  exact (evals_S
    (evals_S (evals_K E.t_Pi c) (data_delayed_eval F c) (E.Pi_l1 _))
    (evals_S (evals_K (TStem TLeaf) c) (refinesRhs_eval M D sc c) (evals_stem TLeaf _))
    (E.Pi_l2 _ _)).
Qed.

Theorem refines_formed (M F D sc : Tree) :
    EffTy 0 (refinesType M F D sc)
      (ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
        (fun c g =>
          ForallSem (fun u => EvalsTo (E.Data_m (E.delayed_m F c)) u tTrue)
            (fun _ p =>
              E.SigmaSem (fun x => EvalsTo (E.Data_m (E.delayed_m (E.compose_m M D) c)) x tTrue)
                (fun _ y => EvalsTo (E.Data_m (E.delayed_m (tS sc D) c)) y tTrue) p) g)).
Proof.
  refine (E.tySemEff_pi 0 _ _ _ _ (tySemEff_bool (T := E.t_Tree)
    (fun x _ e => or_introl (evalsTo_det _ _ _ _ e (E.tree_total x)))) _ _).
  - intros c _. eexists. exact (refinesFam_eval M F D sc c).
  - intros c B _ e. rewrite (evalsTo_det _ _ _ _ e (refinesFam_eval M F D sc c)).
    refine (E.tySemEff_pi 0 _ _ _ _ (E.tySemEff_data (E.delayed_m F c)) _ _).
    + intros u _. eexists. exact (evals_K _ u).
    + intros u C _ eC. rewrite (evalsTo_det _ _ _ _ eC (evals_K _ u)).
      exact (E.tySemEff_pair 0 _ _ _ _
        (E.tySemEff_data (E.delayed_m (E.compose_m M D) c))
        (E.tySemEff_data (E.delayed_m (tS sc D) c))).
Qed.

Local Lemma delay_inv_tr {P c u r : Tree} (h : EvalsTo (E.delayed_m P c) u r) : EvalsTo P c r.
Proof.
  rewrite E.delayed_def in h.
  unfold EvalsTo, mStart in h. apply reaches_iff_step in h.
  destruct P as [| |l r']; try exact h.
  destruct l; try exact h.
  pose proof (mAdvance_det _ _ _ (reaches_of_step _ _ h)
    (@evals_S_K (TFork TLeaf (TFork TLeaf r')) (TFork TLeaf c) u r' (evals_K _ u))) as e.
  rewrite e. exact (evals_K r' c).
Qed.

Local Lemma data_delayed_to {P c u : Tree} (h : EvalsTo (E.Data_m (E.delayed_m P c)) u tTrue) :
    EvalsTo P c tTrue.
Proof.
  rewrite E.Data_def, E.compose_def in h.
  destruct (E.reaches_evals_inv _ _ _ _ (E.reaches_S_inv _ _ _ _ _ h)) as [g [hg rest]].
  rewrite (evalsTo_det _ _ _ _ hg (evals_K _ _)) in rest.
  destruct (E.reaches_evals_inv _ _ _ _ (E.deliver_S_notK_inv _ _ _ _ _ (E.tree_eq_c1_notK tTrue) rest)) as [v [hv heq]].
  pose proof (E.tree_eq_inv tTrue v (evalsTo_det _ _ _ _ (E.tree_eq_l2 tTrue v) heq)) as ev.
  subst v. exact (delay_inv_tr hv).
Qed.

Local Lemma data_delayed_of {P c u : Tree} (h : EvalsTo P c tTrue) :
    EvalsTo (E.Data_m (E.delayed_m P c)) u tTrue.
Proof.
  assert (hd : EvalsTo (E.delayed_m P c) u tTrue) by
    (rewrite E.delayed_def; exact (evals_S (evals_K P u) (evals_K c u) h)).
  assert (heq : EvalsTo (E.tree_eq_c1 tTrue) tTrue tTrue).
  { pose proof (E.tree_eq_l2 tTrue tTrue) as e. rewrite E.tree_eq_refl in e. exact e. }
  rewrite E.Data_def, E.compose_def.
  exact (evals_S (evals_K (E.tree_eq_c1 tTrue) u) hd heq).
Qed.

Local Lemma certified_not_const_true {M : Tree} (hM : CertifiedChecker M) :
    M <> TFork TLeaf tTrue.
Proof.
  intro heq. subst M.
  assert (bad : EvalsTo (TFork TLeaf tTrue)
    (TFork TLeaf (TFork TLeaf (TFork E.tEmpty (TFork TLeaf TLeaf)))) tTrue) by exact (evals_K _ _).
  exact (E.tEmpty_absurd _ (certified_cert_sound hM bad)).
Qed.

Local Lemma compose_eval_certified {M D c : Tree} (hM : CertifiedChecker M)
    (h : EvalsTo (E.compose_m M D) c tTrue) :
    exists d, EvalsTo D c d /\ EvalsTo M d tTrue.
Proof.
  rewrite E.compose_def in h.
  destruct (E.reaches_evals_inv _ _ _ _ (E.reaches_S_inv _ _ _ _ _ h)) as [g [hg rest]].
  rewrite (evalsTo_det _ _ _ _ hg (evals_K _ _)) in rest.
  destruct M as [|m|l w].
  - assert (hk : forall y, TLeaf <> TFork TLeaf y) by discriminate.
    destruct (E.reaches_evals_inv _ _ _ _ (E.deliver_S_notK_inv _ _ _ _ _ hk rest)) as [d [hd hm]].
    exists d. exact (conj hd hm).
  - assert (hk : forall y, TStem m <> TFork TLeaf y) by discriminate.
    destruct (E.reaches_evals_inv _ _ _ _ (E.deliver_S_notK_inv _ _ _ _ _ hk rest)) as [d [hd hm]].
    exists d. exact (conj hd hm).
  - destruct l as [|l'|l1 l2].
    + cbn [mDeliver] in rest. pose proof (mAdvance_det _ _ _ (reaches_done w) rest) as ew.
      subst w. exfalso. exact (certified_not_const_true hM eq_refl).
    + assert (hk : forall y, TFork (TStem l') w <> TFork TLeaf y) by discriminate.
      destruct (E.reaches_evals_inv _ _ _ _ (E.deliver_S_notK_inv _ _ _ _ _ hk rest)) as [d [hd hm]].
      exists d. exact (conj hd hm).
    + assert (hk : forall y, TFork (TFork l1 l2) w <> TFork TLeaf y) by discriminate.
      destruct (E.reaches_evals_inv _ _ _ _ (E.deliver_S_notK_inv _ _ _ _ _ hk rest)) as [d [hd hm]].
      exists d. exact (conj hd hm).
Qed.

Local Lemma tS_eval_with_arg {sc D c d : Tree}
    (hd : EvalsTo D c d) (h : EvalsTo (tS sc D) c tTrue) :
    EvalsTo2 sc c d tTrue.
Proof.
  destruct (E.reaches_evals_inv _ _ _ _ (E.reaches_S_inv _ _ _ _ _ h)) as [f [hf rest]].
  destruct f as [|f'|l w].
  - assert (hk : forall y, TLeaf <> TFork TLeaf y) by discriminate.
    destruct (E.reaches_evals_inv _ _ _ _ (E.deliver_S_notK_inv _ _ _ _ _ hk rest)) as [d' [hd' hsc]].
    rewrite (evalsTo_det _ _ _ _ hd' hd) in hsc. exists TLeaf. exact (conj hf hsc).
  - assert (hk : forall y, TStem f' <> TFork TLeaf y) by discriminate.
    destruct (E.reaches_evals_inv _ _ _ _ (E.deliver_S_notK_inv _ _ _ _ _ hk rest)) as [d' [hd' hsc]].
    rewrite (evalsTo_det _ _ _ _ hd' hd) in hsc. exists (TStem f'). exact (conj hf hsc).
  - destruct l as [|l'|l1 l2].
    + cbn [mDeliver] in rest. pose proof (mAdvance_det _ _ _ (reaches_done w) rest) as ew.
      subst w. exists (TFork TLeaf tTrue). exact (conj hf (evals_K tTrue d)).
    + assert (hk : forall y, TFork (TStem l') w <> TFork TLeaf y) by discriminate.
      destruct (E.reaches_evals_inv _ _ _ _ (E.deliver_S_notK_inv _ _ _ _ _ hk rest)) as [d' [hd' hsc]].
      rewrite (evalsTo_det _ _ _ _ hd' hd) in hsc. exists (TFork (TStem l') w). exact (conj hf hsc).
    + assert (hk : forall y, TFork (TFork l1 l2) w <> TFork TLeaf y) by discriminate.
      destruct (E.reaches_evals_inv _ _ _ _ (E.deliver_S_notK_inv _ _ _ _ _ hk rest)) as [d' [hd' hsc]].
      rewrite (evalsTo_det _ _ _ _ hd' hd) in hsc. exists (TFork (TFork l1 l2) w). exact (conj hf hsc).
Qed.

Theorem certified_transfer {M F D sc row deps v pf : Tree}
    (hM : CertifiedChecker M) (hsc : SameClaimCheck sc)
    (accepted : EvalsTo M (TFork row (TFork deps (TFork (refinesType M F D sc) (TFork v pf)))) tTrue) :
    Refines M F D /\ CertifiedChecker F.
Proof.
  assert (hr : Refines M F D).
  { intros c hF.
    destruct (certified_cert_sound hM accepted 0 _ (refines_formed M F D sc) c (E.tree_total c))
      as [g [_ hg]].
    destruct (hg tTrue (data_delayed_of hF)) as [p [_ hp]].
    destruct (E.sigma_elim _ _ _ hp) as [x [y [_ [hp1 hp2]]]].
    destruct (compose_eval_certified hM (data_delayed_to hp1)) as [d [hd hMd]].
    pose proof (tS_eval_with_arg hd (data_delayed_to hp2)) as hscd.
    exists d. exact (conj hd (conj hMd (hsc c d hscd))). }
  exact (conj hr (transfer_of_refines hM hr)).
Qed.

Theorem certified_chain {M F1 F2 D1 D2 sc1 sc2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree}
    (hM : CertifiedChecker M) (hsc1 : SameClaimCheck sc1) (hsc2 : SameClaimCheck sc2)
    (acc1 : EvalsTo M (TFork row1 (TFork deps1 (TFork (refinesType M F1 D1 sc1) (TFork v1 pf1)))) tTrue)
    (acc2 : EvalsTo F1 (TFork row2 (TFork deps2 (TFork (refinesType F1 F2 D2 sc2) (TFork v2 pf2)))) tTrue) :
    Refines M F2 (E.compose_m D1 D2) /\ CertifiedChecker F2.
Proof.
  destruct (certified_transfer hM hsc1 acc1) as [r1 hF1].
  destruct (certified_transfer hF1 hsc2 acc2) as [r2 hF2].
  exact (conj (refines_trans r1 r2) hF2).
Qed.

(* ================================================================ *)
(* Direct pointwise-equality specialization (`ObserveCell` / `id`)  *)
(* ================================================================ *)

Definition eqComparison (F M : Tree) : Tree :=
  tS (tS (tK E.t_Eq) F) M.

Theorem eqComparison_formed {F M : Tree} {fM mM : Tree -> Tree}
    (hf : forall c, EvalsTo F c (fM c)) (hm : forall c, EvalsTo M c (mM c)) :
    EffTy 0 (E.tPi E.t_Tree (eqComparison F M))
      (ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
        (fun c y => EvalsTo (E.tEq (fM c) (mM c)) y tTrue)).
Proof.
  assert (atC : forall c, EvalsTo (eqComparison F M) c (E.tEq (fM c) (mM c))) by
    (intro c; exact (evals_S (evals_S (evals_K _ _) (hf c) (E.Eq_l1 _)) (hm c) (E.Eq_l2 _ _))).
  refine (E.tySemEff_pi 0 _ _ _ _ (tySemEff_bool (T := E.t_Tree)
    (fun x _ e => or_introl (evalsTo_det _ _ _ _ e (E.tree_total x)))) _ _).
  - intros c _. eexists. exact (atC c).
  - intros c B _ e. rewrite (evalsTo_det _ _ _ _ e (atC c)). exact (E.tEq_tySem _ _).
Qed.

Theorem certified_transfer_eq {M F row deps v pf : Tree} {fM mM : Tree -> Tree}
    (hM : CertifiedChecker M)
    (hf : forall c, EvalsTo F c (fM c)) (hm : forall c, EvalsTo M c (mM c))
    (accepted : EvalsTo M (TFork row (TFork deps (TFork (E.tPi E.t_Tree (eqComparison F M)) (TFork v pf)))) tTrue) :
    Refines M F E.t_id_comb /\ CertifiedChecker F.
Proof.
  assert (hr : Refines M F E.t_id_comb).
  { intros c ok.
    destruct (certified_cert_sound hM accepted 0 _ (eqComparison_formed hf hm) c (E.tree_total c))
      as [y [_ h]].
    pose proof (E.tEq_eval_true_inv _ _ _ h) as eq.
    pose proof (evalsTo_det _ _ _ _ (hf c) ok) as yes.
    exists c. refine (conj (E.evals_id c) (conj _ (sameClaim_refl c))).
    rewrite <- yes, eq. exact (hm c). }
  exact (conj hr (transfer_of_refines hM hr)).
Qed.

Definition TotalChecker (M : Tree) : Prop :=
  forall c, exists r, EvalsTo M c r.

Theorem fnTreeTree_formed :
    EffTy 0 (E.tPi E.t_Tree (tK E.t_Tree))
      (ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
        (fun _ r => EvalsTo E.t_Tree r tTrue)).
Proof.
  assert (hTree : EffTy 0 E.t_Tree (fun x => EvalsTo E.t_Tree x tTrue)).
  { exact (tySemEff_bool (T := E.t_Tree)
      (fun x _ e => or_introl (evalsTo_det _ _ _ _ e (E.tree_total x)))). }
  refine (E.tySemEff_pi 0 _ _ _ _ hTree _ _).
  - intros c _. exists E.t_Tree. exact (evals_K E.t_Tree c).
  - intros c B _ e. rewrite (evalsTo_det _ _ _ _ e (evals_K E.t_Tree c)). exact hTree.
Qed.

Lemma totalChecker_inhabit {M : Tree} (hM : TotalChecker M) :
    ForallSem (fun c => EvalsTo E.t_Tree c tTrue) (fun _ r => EvalsTo E.t_Tree r tTrue) M.
Proof.
  intros c _. destruct (hM c) as [r hr]. exists r. exact (conj hr (E.tree_total r)).
Qed.

Theorem certified_transfer_param {M fam D sc row deps v pf : Tree} {mkF : Tree -> Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M) (hsc : SameClaimCheck sc)
    (hstep : forall M', TotalChecker M' -> EvalsTo fam M' (refinesType M' (mkF M') D sc))
    (accepted : EvalsTo M (TFork row (TFork deps (TFork (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam) (TFork v pf)))) tTrue) :
    Refines M (mkF M) D /\ CertifiedChecker (mkF M).
Proof.
  assert (hform : EffTy 0 (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam)
      (ForallSem (ForallSem (fun c => EvalsTo E.t_Tree c tTrue) (fun _ r => EvalsTo E.t_Tree r tTrue))
        (fun M' g =>
          ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
            (fun c h =>
              ForallSem (fun u => EvalsTo (E.Data_m (E.delayed_m (mkF M') c)) u tTrue)
                (fun _ p =>
                  E.SigmaSem (fun x => EvalsTo (E.Data_m (E.delayed_m (E.compose_m M' D) c)) x tTrue)
                    (fun _ y => EvalsTo (E.Data_m (E.delayed_m (tS sc D) c)) y tTrue) p) h) g))).
  { refine (E.tySemEff_pi 0 _ _ _ _ fnTreeTree_formed _ _).
    - intros M' hM'.
      assert (htot : TotalChecker M').
      { intro c. destruct (hM' c (E.tree_total c)) as [r [hr _]]. exists r. exact hr. }
      exists (refinesType M' (mkF M') D sc). exact (hstep M' htot).
    - intros M' B hM' eB.
      assert (htot : TotalChecker M').
      { intro c. destruct (hM' c (E.tree_total c)) as [r [hr _]]. exists r. exact hr. }
      rewrite (evalsTo_det _ _ _ _ eB (hstep M' htot)).
      exact (refines_formed M' (mkF M') D sc). }
  assert (hr : Refines M (mkF M) D).
  { intros c hFc.
    destruct (certified_cert_sound hM accepted 0 _ hform M (totalChecker_inhabit hM_tot)) as [g [_ hg]].
    destruct (hg c (E.tree_total c)) as [h [_ hh]].
    destruct (hh tTrue (data_delayed_of hFc)) as [p [_ hp]].
    destruct (E.sigma_elim _ _ _ hp) as [x [y [_ [hp1 hp2]]]].
    destruct (compose_eval_certified hM (data_delayed_to hp1)) as [d [hd hMd]].
    pose proof (tS_eval_with_arg hd (data_delayed_to hp2)) as hscd.
    exists d. exact (conj hd (conj hMd (hsc c d hscd))). }
  exact (conj hr (transfer_of_refines hM hr)).
Qed.

Theorem certified_chain_param
    {M fam1 fam2 D1 D2 sc1 sc2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree} {mkF1 mkF2 : Tree -> Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M)
    (hsc1 : SameClaimCheck sc1) (hsc2 : SameClaimCheck sc2)
    (hstep1 : forall M', TotalChecker M' -> EvalsTo fam1 M' (refinesType M' (mkF1 M') D1 sc1))
    (acc1 : EvalsTo M (TFork row1 (TFork deps1 (TFork (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam1) (TFork v1 pf1)))) tTrue)
    (hF1_tot : TotalChecker (mkF1 M))
    (hstep2 : forall M', TotalChecker M' -> EvalsTo fam2 M' (refinesType M' (mkF2 M') D2 sc2))
    (acc2 : EvalsTo (mkF1 M) (TFork row2 (TFork deps2 (TFork (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam2) (TFork v2 pf2)))) tTrue) :
    Refines M (mkF2 (mkF1 M)) (E.compose_m D1 D2) /\ CertifiedChecker (mkF2 (mkF1 M)).
Proof.
  destruct (certified_transfer_param hM hM_tot hsc1 hstep1 acc1) as [r1 hF1].
  destruct (certified_transfer_param hF1 hF1_tot hsc2 hstep2 acc2) as [r2 hF2].
  exact (conj (refines_trans r1 r2) hF2).
Qed.

Definition TotalBinary (sc : Tree) : Prop :=
  forall c, exists f, EvalsTo sc c f /\ forall d, exists r, EvalsTo f d r.

Theorem fnTreeTree2_formed :
    EffTy 0 (E.tPi E.t_Tree (tK (E.tPi E.t_Tree (tK E.t_Tree))))
      (ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
        (fun _ f => ForallSem (fun d => EvalsTo E.t_Tree d tTrue)
          (fun _ r => EvalsTo E.t_Tree r tTrue) f)).
Proof.
  assert (hTree : EffTy 0 E.t_Tree (fun x => EvalsTo E.t_Tree x tTrue)).
  { exact (tySemEff_bool (T := E.t_Tree)
      (fun x _ e => or_introl (evalsTo_det _ _ _ _ e (E.tree_total x)))). }
  refine (E.tySemEff_pi 0 _ _ _ _ hTree _ _).
  - intros c _. exists (E.tPi E.t_Tree (tK E.t_Tree)). exact (evals_K _ c).
  - intros c B _ e. rewrite (evalsTo_det _ _ _ _ e (evals_K _ c)). exact fnTreeTree_formed.
Qed.

Lemma totalBinary_inhabit {sc : Tree} (hsc : TotalBinary sc) :
    ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
      (fun _ f => ForallSem (fun d => EvalsTo E.t_Tree d tTrue)
        (fun _ r => EvalsTo E.t_Tree r tTrue) f) sc.
Proof.
  intros c _. destruct (hsc c) as [f [hf hfd]]. exists f.
  refine (conj hf (fun d _ => _)).
  destruct (hfd d) as [r hr]. exists r. exact (conj hr (E.tree_total r)).
Qed.

Theorem certified_transfer_universal
    {M fam1 D sc row deps v pf : Tree} {fam2 : Tree -> Tree} {fam3 : Tree -> Tree -> Tree}
    {mkF : Tree -> Tree -> Tree -> Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M)
    (hD_tot : TotalChecker D)
    (hsc : SameClaimCheck sc) (hsc_tot : TotalBinary sc)
    (hstep1 : forall D', TotalChecker D' -> EvalsTo fam1 D' (E.tPi (E.tPi E.t_Tree (tK (E.tPi E.t_Tree (tK E.t_Tree)))) (fam2 D')))
    (hstep2 : forall D' sc', TotalChecker D' -> TotalBinary sc' -> EvalsTo (fam2 D') sc' (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) (fam3 D' sc')))
    (hstep3 : forall D' sc' M', TotalChecker D' -> TotalBinary sc' -> TotalChecker M' ->
      EvalsTo (fam3 D' sc') M' (refinesType M' (mkF D' sc' M') D' sc'))
    (accepted : EvalsTo M (TFork row (TFork deps (TFork (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam1) (TFork v pf)))) tTrue) :
    Refines M (mkF D sc M) D /\ CertifiedChecker (mkF D sc M).
Proof.
  assert (hform : EffTy 0 (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam1)
      (ForallSem (ForallSem (fun c => EvalsTo E.t_Tree c tTrue) (fun _ r => EvalsTo E.t_Tree r tTrue))
        (fun D' g1 =>
          ForallSem (ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
            (fun _ f => ForallSem (fun d => EvalsTo E.t_Tree d tTrue) (fun _ r => EvalsTo E.t_Tree r tTrue) f))
            (fun sc' g2 =>
              ForallSem (ForallSem (fun c => EvalsTo E.t_Tree c tTrue) (fun _ r => EvalsTo E.t_Tree r tTrue))
                (fun M' g3 =>
                  ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
                    (fun c h =>
                      ForallSem (fun u => EvalsTo (E.Data_m (E.delayed_m (mkF D' sc' M') c)) u tTrue)
                        (fun _ p =>
                          E.SigmaSem (fun x => EvalsTo (E.Data_m (E.delayed_m (E.compose_m M' D') c)) x tTrue)
                            (fun _ y => EvalsTo (E.Data_m (E.delayed_m (tS sc' D') c)) y tTrue) p) h) g3) g2) g1))).
  { refine (E.tySemEff_pi 0 _ _ _ _ fnTreeTree_formed _ _).
    - intros D' hD'.
      assert (hDt : TotalChecker D') by (intro c; destruct (hD' c (E.tree_total c)) as [r [hr _]]; exists r; exact hr).
      eexists. exact (hstep1 D' hDt).
    - intros D' B1 hD' eB1.
      assert (hDt : TotalChecker D') by (intro c; destruct (hD' c (E.tree_total c)) as [r [hr _]]; exists r; exact hr).
      rewrite (evalsTo_det _ _ _ _ eB1 (hstep1 D' hDt)).
      refine (E.tySemEff_pi 0 _ _ _ _ fnTreeTree2_formed _ _).
      + intros sc' hsc'.
        assert (hsct : TotalBinary sc').
        { intro c. destruct (hsc' c (E.tree_total c)) as [f [hf hfd]]. exists f.
          refine (conj hf (fun d => _)). destruct (hfd d (E.tree_total d)) as [r [hr _]]. exists r. exact hr. }
        eexists. exact (hstep2 D' sc' hDt hsct).
      + intros sc' B2 hsc' eB2.
        assert (hsct : TotalBinary sc').
        { intro c. destruct (hsc' c (E.tree_total c)) as [f [hf hfd]]. exists f.
          refine (conj hf (fun d => _)). destruct (hfd d (E.tree_total d)) as [r [hr _]]. exists r. exact hr. }
        rewrite (evalsTo_det _ _ _ _ eB2 (hstep2 D' sc' hDt hsct)).
        refine (E.tySemEff_pi 0 _ _ _ _ fnTreeTree_formed _ _).
        * intros M' hM'.
          assert (hMt : TotalChecker M') by (intro c; destruct (hM' c (E.tree_total c)) as [r [hr _]]; exists r; exact hr).
          eexists. exact (hstep3 D' sc' M' hDt hsct hMt).
        * intros M' B3 hM' eB3.
          assert (hMt : TotalChecker M') by (intro c; destruct (hM' c (E.tree_total c)) as [r [hr _]]; exists r; exact hr).
          rewrite (evalsTo_det _ _ _ _ eB3 (hstep3 D' sc' M' hDt hsct hMt)).
          exact (refines_formed M' (mkF D' sc' M') D' sc'). }
  assert (hr : Refines M (mkF D sc M) D).
  { intros c hFc.
    destruct (certified_cert_sound hM accepted 0 _ hform D (totalChecker_inhabit hD_tot)) as [g1 [_ hg1]].
    destruct (hg1 sc (totalBinary_inhabit hsc_tot)) as [g2 [_ hg2]].
    destruct (hg2 M (totalChecker_inhabit hM_tot)) as [g3 [_ hg3]].
    destruct (hg3 c (E.tree_total c)) as [h [_ hh]].
    destruct (hh tTrue (data_delayed_of hFc)) as [p [_ hp]].
    destruct (E.sigma_elim _ _ _ hp) as [x [y [_ [hp1 hp2]]]].
    destruct (compose_eval_certified hM (data_delayed_to hp1)) as [d [hd hMd]].
    pose proof (tS_eval_with_arg hd (data_delayed_to hp2)) as hscd.
    exists d. exact (conj hd (conj hMd (hsc c d hscd))). }
  exact (conj hr (transfer_of_refines hM hr)).
Qed.

End MakeTransfer.
