(*
  Disp Minimal Layer 1 Reference Kernel: Parameterized Certified Transfer & Chaining (Rocq 9)
  ===========================================================================================
  1:1 constructive mirror of `core/lean/MinTransfer.lean` (zero axioms).
  Grounded directly at Layer 1 `MinTree.t_check_cert` with ZERO dependency on `core/kernel.disp`.
*)
From Corelib Require Import Init.Prelude Lists.ListDef.
From DispCore Require Import Tree Lift Semantics Sem MinTree MinLift MinSpec MinModel MinRecursors MinSound MinProofs MinRealizability.
Import MinTree MinLift MinCore Effects Sequencing.

Definition tData : Tree := TStem (TStem (TFork TLeaf (tree_eq_c1 tTrue))).
Definition Data_m (P : Tree) : Tree := TFork (TStem (TFork TLeaf (tree_eq_c1 tTrue))) P.
Lemma Data_l1 (P : Tree) : EvalsTo tData P (Data_m P).
Proof. exact (evals_stem _ _). Qed.

Theorem tySemEff_data (P : Tree) :
    EffTy 0 (Data_m P) (fun v => EvalsTo (Data_m P) v tTrue).
Proof.
  apply tySemEff_bool. intros v r h.
  destruct (reaches_evals_inv (reaches_S_inv h)) as [g [hg rest]].
  rewrite (evalsTo_det _ _ _ _ hg (evals_K _ _)) in rest.
  assert (hk : forall y, tree_eq_c1 tTrue <> TFork TLeaf y) by discriminate.
  destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [u [_ hu]].
  rewrite (evalsTo_det _ _ _ _ hu (tree_eq_l2 tTrue u)).
  exact (tree_eq_bool _ _).
Qed.

Definition t_ROW_ELIM : Tree :=
  TFork (TFork TLeaf TLeaf)
    (TFork (TFork (natToTree 1) TLeaf)
      (TFork (TFork (natToTree 3) TLeaf)
        (TFork (TFork (natToTree 4) TLeaf)
          (TFork (TFork (natToTree 5) TLeaf) TLeaf)))).

Definition ElimRow := RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = TLeaf).

(* External soundness & policy guarantee for any Tree Calculus checker `M`. *)
Record CertifiedChecker (M : Tree) : Prop := {
  entries_sound : forall c entries, EvalsTo M c tTrue ->
    PackedClaims entries (Cert.ty c) (Cert.val c) -> AllInhabit entries;
  policy_sound : forall P c dst, EvalsTo M c tTrue ->
    ImportPath c dst -> RowPolicy P (pair_fst_m c) -> RowPolicy P (pair_fst_m dst)
}.

Lemma certified_cert_sound {M row deps T v pf} (hM : CertifiedChecker M)
    (ok : EvalsTo M (TFork row (TFork deps (TFork T (TFork v pf)))) tTrue) :
    SemInhabits T v.
Proof. exact (proj1 (entries_sound _ hM _ _ ok (packed_single T v))). Qed.

Lemma certified_realizes {M k row deps T v pf} (hM : CertifiedChecker M)
    (form : Formed k T)
    (ok : EvalsTo M (TFork row (TFork deps (TFork T (TFork v pf)))) tTrue) :
    ExactIn T v.
Proof. apply exact_iff. split; [exists k; exact form | exact (certified_cert_sound hM ok)]. Qed.

Lemma certified_elim_policy {M body dst} (hM : CertifiedChecker M)
    (ok : EvalsTo M (TFork t_ROW_ELIM body) tTrue)
    (path : ImportPath (TFork t_ROW_ELIM body) dst) :
    ElimRow (pair_fst_m dst).
Proof. exact (policy_sound _ hM _ _ _ ok path (fun _ h => h)). Qed.

(* The minimal reference kernel `core/min_kernel.disp` checker satisfies `CertifiedChecker`. *)
Theorem minCertified : CertifiedChecker MinTree.t_check_cert.
Proof.
  constructor.
  - intros c entries ok packed. exact (check_cert_entries_sound ok packed).
  - intros P c dst ok path safe.
    exact (import_policy path (evalsTo_det _ _ _ _ (check_cert_l1 c) ok) safe).
Qed.

(* Claim, root-row, and transitive dependency-policy preservation across translation. *)
Definition SameClaim (c d : Tree) : Prop :=
  Cert.ty c = Cert.ty d /\
  Cert.val c = Cert.val d /\
  (forall P, RowPolicy P (pair_fst_m c) -> RowPolicy P (pair_fst_m d)) /\
  (forall P dst, ImportPath c dst ->
    (forall dst', ImportPath d dst' -> RowPolicy P (pair_fst_m d) -> RowPolicy P (pair_fst_m dst')) ->
    RowPolicy P (pair_fst_m c) -> RowPolicy P (pair_fst_m dst)).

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

Theorem refines_refl (M : Tree) : Refines M M t_id_comb.
Proof. intros c ok. exists c. exact (conj (evals_I c) (conj ok (sameClaim_refl c))). Qed.

Theorem refines_trans {M F1 F2 D1 D2 : Tree}
    (h1 : Refines M F1 D1) (h2 : Refines F1 F2 D2) :
    Refines M F2 (compose_m D1 D2).
Proof.
  intros c ok2.
  destruct (h2 c ok2) as [c1 [e2 [ok1 sc1]]].
  destruct (h1 c1 ok1) as [d [e1 [okM sc2]]].
  exists d. exact (conj (evals_S (evals_K D1 c) e2 e1) (conj okM (sameClaim_trans sc1 sc2))).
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

Theorem sameClaimCheck_eq : SameClaimCheck t_tree_eq.
Proof.
  intros c d [f [e1 e2]].
  rewrite (evalsTo_det _ _ _ _ e1 (tree_eq_l1 c)) in e2.
  pose proof (tree_eq_inv c d (evalsTo_det _ _ _ _ (tree_eq_l2 c d) e2)) as eq.
  subst d. exact (sameClaim_refl c).
Qed.

Fixpoint certRowsOk (allowed : Tree) (node : Tree) : Tree :=
  selT (row_subset_m (pair_fst_m node) allowed)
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
    (sub : row_subset_m row larger = tTrue) (safe : RowPolicy P larger) :
    RowPolicy P row.
Proof. intros cap hit. exact (safe cap (row_has_allowed sub hit)). Qed.

Local Lemma depsRowsOk_mem {allowed deps dep : Tree}
    (ok : depsRowsOk allowed deps = tTrue)
    (edge : row_has_m deps dep = tTrue) :
    certRowsOk allowed dep = tTrue.
Proof.
  induction deps as [| |hd _ tl ih]; try discriminate.
  cbn [depsRowsOk] in ok.
  destruct (selT_cases ok) as [[hhd htl] | [_ hf]]; [| discriminate].
  cbn [row_has_m] in edge.
  destruct (selT_cases edge) as [[heq _] | [_ hrest]].
  - rewrite <- (tree_eq_inv _ _ heq). exact hhd.
  - exact (ih htl hrest).
Qed.

Theorem certRowsOk_policy {P : Tree -> Prop} {c dst allowed : Tree}
    (ok : certRowsOk allowed c = tTrue)
    (path : ImportPath c dst)
    (safe : RowPolicy P (pair_fst_m c)) :
    RowPolicy P (pair_fst_m dst).
Proof.
  revert allowed ok. induction path; intros allowed ok; [exact safe |].
  cbn [certRowsOk] in ok.
  destruct (selT_cases ok) as [[_ hdeps] | [_ hf]]; [| discriminate].
  pose proof (depsRowsOk_mem hdeps edge) as hdep.
  assert (hsub : row_subset_m (pair_fst_m dep) row = tTrue).
  { destruct dep; cbn [certRowsOk] in hdep;
    destruct (selT_cases hdep) as [[hs _] | [_ hbad]]; first [exact hs | discriminate]. }
  exact (IHpath (row_subset_policy hsub safe) row hdep).
Qed.

Theorem sameClaim_of_certRowsOk {c d : Tree}
    (hty : Cert.ty c = Cert.ty d) (hval : Cert.val c = Cert.val d)
    (hrow : row_subset_m (pair_fst_m d) (pair_fst_m c) = tTrue)
    (hdeps : certRowsOk (pair_fst_m c) c = tTrue) :
    SameClaim c d.
Proof.
  split; [exact hty | split; [exact hval | split; [intros P safe; exact (row_subset_policy hrow safe) |]]].
  intros P dst path _ safe. exact (certRowsOk_policy hdeps path safe).
Qed.

Theorem sameClaim_of_same_header {row deps ty val pf1 pf2 : Tree} :
    SameClaim (TFork row (TFork deps (TFork ty (TFork val pf1))))
              (TFork row (TFork deps (TFork ty (TFork val pf2)))).
Proof.
  split; [reflexivity | split; [reflexivity | split; [intros P h; exact h |]]].
  intros P dst path hP safe. inversion path; subst; [exact safe |].
  exact (hP dst (PathStep edge path0) safe).
Qed.

(* ================================================================ *)
(* Exported `disp` refinement type `refinesType` and `EffTy 0`      *)
(* ================================================================ *)

Definition tS (a b : Tree) : Tree := TFork (TStem a) b.
Definition tK (a : Tree) : Tree := TFork TLeaf a.

Definition refinesRhs (M D sc : Tree) : Tree :=
  tS (compose_m t_Pair (compose_m tData (delayed_c1 (compose_m M D))))
     (compose_m tData (delayed_c1 (tS sc D))).

Definition refinesFam (M F D sc : Tree) : Tree :=
  tS (compose_m t_Pi (compose_m tData (delayed_c1 F)))
     (compose_m (TStem TLeaf) (refinesRhs M D sc)).

Definition refinesType (M F D sc : Tree) : Tree :=
  tPi t_Tree (refinesFam M F D sc).

Local Lemma data_delayed_eval (P c : Tree) :
    EvalsTo (compose_m tData (delayed_c1 P)) c (Data_m (delayed_m P c)).
Proof. exact (evals_S (evals_K tData c) (delayed_l2 P c) (Data_l1 (delayed_m P c))). Qed.

Local Lemma refinesRhs_eval (M D sc c : Tree) :
    EvalsTo (refinesRhs M D sc) c
      (tPair (Data_m (delayed_m (compose_m M D) c)) (Data_m (delayed_m (tS sc D) c))).
Proof.
  exact (evals_S
    (evals_S (evals_K t_Pair c) (data_delayed_eval (compose_m M D) c) (Pair_l1 _))
    (data_delayed_eval (tS sc D) c)
    (Pair_l2 _ _)).
Qed.

Local Lemma refinesFam_eval (M F D sc c : Tree) :
    EvalsTo (refinesFam M F D sc) c
      (tPi (Data_m (delayed_m F c))
        (tK (tPair (Data_m (delayed_m (compose_m M D) c)) (Data_m (delayed_m (tS sc D) c))))).
Proof.
  exact (evals_S
    (evals_S (evals_K t_Pi c) (data_delayed_eval F c) (Pi_l1 _))
    (evals_S (evals_K (TStem TLeaf) c) (refinesRhs_eval M D sc c) (evals_stem TLeaf _))
    (Pi_l2 _ _)).
Qed.

Theorem refines_formed (M F D sc : Tree) :
    EffTy 0 (refinesType M F D sc)
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun c g =>
          ForallSem (fun u => EvalsTo (Data_m (delayed_m F c)) u tTrue)
            (fun _ p =>
              SigmaSem (fun x => EvalsTo (Data_m (delayed_m (compose_m M D) c)) x tTrue)
                (fun _ y => EvalsTo (Data_m (delayed_m (tS sc D) c)) y tTrue) p) g)).
Proof.
  refine (tySemEff_pi (tySemEff_bool (T := t_Tree)
    (fun x _ e => or_introl (evalsTo_det _ _ _ _ e (tree_total x)))) _ _).
  - intros c _. eexists. exact (refinesFam_eval M F D sc c).
  - intros c B _ e. rewrite (evalsTo_det _ _ _ _ e (refinesFam_eval M F D sc c)).
    refine (tySemEff_pi (tySemEff_data (delayed_m F c)) _ _).
    + intros u _. eexists. exact (evals_K _ u).
    + intros u C _ eC. rewrite (evalsTo_det _ _ _ _ eC (evals_K _ u)).
      apply tySemEff_sigma.
      refine {| dom := tySemEff_data (delayed_m (compose_m M D) c);
                family_total := fun x _ => ex_intro _ _ (evals_K _ x);
                fiber := fun x D' _ eD' => _ |}.
      rewrite (evalsTo_det _ _ _ _ eD' (evals_K _ x)).
      exact (tySemEff_data (delayed_m (tS sc D) c)).
Qed.

Local Lemma delay_inv_tr {P c u r : Tree} (h : EvalsTo (delayed_m P c) u r) : EvalsTo P c r.
Proof.
  unfold EvalsTo, mStart in h. apply reaches_iff_step in h.
  destruct P as [| |l r']; try exact h.
  destruct l; try exact h.
  pose proof (mAdvance_det _ _ _ (reaches_of_step _ _ h)
    (@evals_S_K (TFork TLeaf (TFork TLeaf r')) (TFork TLeaf c) u r' (evals_K _ u))) as e.
  rewrite e. exact (evals_K r' c).
Qed.

Local Lemma data_delayed_to {P c u : Tree} (h : EvalsTo (Data_m (delayed_m P c)) u tTrue) :
    EvalsTo P c tTrue.
Proof.
  change (EvalsTo (compose_m (tree_eq_c1 tTrue) (delayed_m P c)) u tTrue) in h.
  destruct (reaches_evals_inv (reaches_S_inv h)) as [g [hg rest]].
  rewrite (evalsTo_det _ _ _ _ hg (evals_K _ _)) in rest.
  assert (hk : forall y, tree_eq_c1 tTrue <> TFork TLeaf y) by discriminate.
  destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [v [hv heq]].
  pose proof (tree_eq_inv tTrue v (evalsTo_det _ _ _ _ (tree_eq_l2 tTrue v) heq)) as ev.
  subst v. exact (delay_inv_tr hv).
Qed.

Local Lemma data_delayed_of {P c u : Tree} (h : EvalsTo P c tTrue) :
    EvalsTo (Data_m (delayed_m P c)) u tTrue.
Proof.
  assert (hd : EvalsTo (delayed_m P c) u tTrue) by exact (evals_S (evals_K P u) (evals_K c u) h).
  assert (heq : EvalsTo (tree_eq_c1 tTrue) tTrue tTrue).
  { pose proof (tree_eq_l2 tTrue tTrue) as e. rewrite tree_eq_refl in e. exact e. }
  exact (evals_S (evals_K (tree_eq_c1 tTrue) u) hd heq).
Qed.

Local Lemma certified_not_const_true {M : Tree} (hM : CertifiedChecker M) :
    M <> TFork TLeaf tTrue.
Proof.
  intro heq. subst M.
  assert (bad : EvalsTo (TFork TLeaf tTrue)
    (TFork TLeaf (TFork TLeaf (TFork tEmpty (TFork TLeaf TLeaf)))) tTrue) by exact (evals_K _ _).
  exact (K_eval_false_absurd (certified_cert_sound hM bad 0 _ tEmpty_tySem)).
Qed.

Local Lemma compose_eval_certified {M D c : Tree} (hM : CertifiedChecker M)
    (h : EvalsTo (compose_m M D) c tTrue) :
    exists d, EvalsTo D c d /\ EvalsTo M d tTrue.
Proof.
  destruct (reaches_evals_inv (reaches_S_inv h)) as [g [hg rest]].
  rewrite (evalsTo_det _ _ _ _ hg (evals_K _ _)) in rest.
  destruct M as [|m|l w].
  - assert (hk : forall y, TLeaf <> TFork TLeaf y) by discriminate.
    destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [d [hd hm]].
    exists d. exact (conj hd hm).
  - assert (hk : forall y, TStem m <> TFork TLeaf y) by discriminate.
    destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [d [hd hm]].
    exists d. exact (conj hd hm).
  - destruct l as [|l'|l1 l2].
    + cbn [mDeliver] in rest. pose proof (mAdvance_det _ _ _ (reaches_done w) rest) as ew.
      subst w. exfalso. exact (certified_not_const_true hM eq_refl).
    + assert (hk : forall y, TFork (TStem l') w <> TFork TLeaf y) by discriminate.
      destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [d [hd hm]].
      exists d. exact (conj hd hm).
    + assert (hk : forall y, TFork (TFork l1 l2) w <> TFork TLeaf y) by discriminate.
      destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [d [hd hm]].
      exists d. exact (conj hd hm).
Qed.

Local Lemma tS_eval_with_arg {sc D c d : Tree}
    (hd : EvalsTo D c d) (h : EvalsTo (tS sc D) c tTrue) :
    EvalsTo2 sc c d tTrue.
Proof.
  destruct (reaches_evals_inv (reaches_S_inv h)) as [f [hf rest]].
  destruct f as [|f'|l w].
  - assert (hk : forall y, TLeaf <> TFork TLeaf y) by discriminate.
    destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [d' [hd' hsc]].
    rewrite (evalsTo_det _ _ _ _ hd' hd) in hsc. exists TLeaf. exact (conj hf hsc).
  - assert (hk : forall y, TStem f' <> TFork TLeaf y) by discriminate.
    destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [d' [hd' hsc]].
    rewrite (evalsTo_det _ _ _ _ hd' hd) in hsc. exists (TStem f'). exact (conj hf hsc).
  - destruct l as [|l'|l1 l2].
    + cbn [mDeliver] in rest. pose proof (mAdvance_det _ _ _ (reaches_done w) rest) as ew.
      subst w. exists (TFork TLeaf tTrue). exact (conj hf (evals_K tTrue d)).
    + assert (hk : forall y, TFork (TStem l') w <> TFork TLeaf y) by discriminate.
      destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [d' [hd' hsc]].
      rewrite (evalsTo_det _ _ _ _ hd' hd) in hsc. exists (TFork (TStem l') w). exact (conj hf hsc).
    + assert (hk : forall y, TFork (TFork l1 l2) w <> TFork TLeaf y) by discriminate.
      destruct (reaches_evals_inv (deliver_S_notK_inv hk rest)) as [d' [hd' hsc]].
      rewrite (evalsTo_det _ _ _ _ hd' hd) in hsc. exists (TFork (TFork l1 l2) w). exact (conj hf hsc).
Qed.

Theorem certified_transfer {M F D sc row deps v pf : Tree}
    (hM : CertifiedChecker M) (hsc : SameClaimCheck sc)
    (accepted : EvalsTo M (TFork row (TFork deps (TFork (refinesType M F D sc) (TFork v pf)))) tTrue) :
    Refines M F D /\ CertifiedChecker F.
Proof.
  assert (hr : Refines M F D).
  { intros c hF.
    destruct (certified_cert_sound hM accepted 0 _ (refines_formed M F D sc) c (tree_total c))
      as [g [_ hg]].
    destruct (hg tTrue (data_delayed_of hF)) as [p [_ hp]].
    destruct p as [| |x y]; try contradiction.
    destruct (compose_eval_certified hM (data_delayed_to (proj1 hp))) as [d [hd hMd]].
    pose proof (tS_eval_with_arg hd (data_delayed_to (proj2 hp))) as hscd.
    exists d. exact (conj hd (conj hMd (hsc c d hscd))). }
  exact (conj hr (transfer_of_refines hM hr)).
Qed.

Theorem certified_chain {M F1 F2 D1 D2 sc1 sc2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree}
    (hM : CertifiedChecker M) (hsc1 : SameClaimCheck sc1) (hsc2 : SameClaimCheck sc2)
    (acc1 : EvalsTo M (TFork row1 (TFork deps1 (TFork (refinesType M F1 D1 sc1) (TFork v1 pf1)))) tTrue)
    (acc2 : EvalsTo F1 (TFork row2 (TFork deps2 (TFork (refinesType F1 F2 D2 sc2) (TFork v2 pf2)))) tTrue) :
    Refines M F2 (compose_m D1 D2) /\ CertifiedChecker F2.
Proof.
  destruct (certified_transfer hM hsc1 acc1) as [r1 hF1].
  destruct (certified_transfer hF1 hsc2 acc2) as [r2 hF2].
  exact (conj (refines_trans r1 r2) hF2).
Qed.

(* ================================================================ *)
(* Direct pointwise-equality specialization (`ObserveCell` / `id`)  *)
(* ================================================================ *)

Definition eqComparison (F M : Tree) : Tree :=
  tS (tS (tK t_Eq) F) M.

Theorem eqComparison_formed {F M : Tree} {fM mM : Tree -> Tree}
    (hf : forall c, EvalsTo F c (fM c)) (hm : forall c, EvalsTo M c (mM c)) :
    EffTy 0 (tPi t_Tree (eqComparison F M))
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun c y => EvalsTo (tEq (fM c) (mM c)) y tTrue)).
Proof.
  assert (atC : forall c, EvalsTo (eqComparison F M) c (tEq (fM c) (mM c))) by
    (intro c; exact (evals_S (evals_S (evals_K _ _) (hf c) (Eq_l1 _)) (hm c) (Eq_l2 _ _))).
  refine (tySemEff_pi (tySemEff_bool (T := t_Tree)
    (fun x _ e => or_introl (evalsTo_det _ _ _ _ e (tree_total x)))) _ _).
  - intros c _. eexists. exact (atC c).
  - intros c B _ e. rewrite (evalsTo_det _ _ _ _ e (atC c)). exact (tEq_tySem _ _).
Qed.

Theorem certified_transfer_eq {M F row deps v pf : Tree} {fM mM : Tree -> Tree}
    (hM : CertifiedChecker M)
    (hf : forall c, EvalsTo F c (fM c)) (hm : forall c, EvalsTo M c (mM c))
    (accepted : EvalsTo M (TFork row (TFork deps (TFork (tPi t_Tree (eqComparison F M)) (TFork v pf)))) tTrue) :
    Refines M F t_id_comb /\ CertifiedChecker F.
Proof.
  assert (hr : Refines M F t_id_comb).
  { intros c ok.
    destruct (certified_cert_sound hM accepted 0 _ (eqComparison_formed hf hm) c (tree_total c))
      as [y [_ h]].
    pose proof (proj2 (tEq_eval_true_inv h)) as eq.
    pose proof (evalsTo_det _ _ _ _ (hf c) ok) as yes.
    exists c. refine (conj (evals_I c) (conj _ (sameClaim_refl c))).
    rewrite <- yes, eq. exact (hm c). }
  exact (conj hr (transfer_of_refines hM hr)).
Qed.

Definition TotalChecker (M : Tree) : Prop :=
  forall c, exists r, EvalsTo M c r.

Theorem minTotal : TotalChecker MinTree.t_check_cert.
Proof. intro c. exists (check_cert_m c). exact (check_cert_l1 c). Qed.

Theorem fnTreeTree_formed :
    EffTy 0 (tPi t_Tree (tK t_Tree))
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun _ r => EvalsTo t_Tree r tTrue)).
Proof.
  assert (hTree : EffTy 0 t_Tree (fun x => EvalsTo t_Tree x tTrue)).
  { exact (tySemEff_bool (T := t_Tree)
      (fun x _ e => or_introl (evalsTo_det _ _ _ _ e (tree_total x)))). }
  refine (tySemEff_pi hTree _ _).
  - intros c _. exists t_Tree. exact (evals_K t_Tree c).
  - intros c B _ e. rewrite (evalsTo_det _ _ _ _ e (evals_K t_Tree c)). exact hTree.
Qed.

Lemma totalChecker_inhabit {M : Tree} (hM : TotalChecker M) :
    ForallSem (fun c => EvalsTo t_Tree c tTrue) (fun _ r => EvalsTo t_Tree r tTrue) M.
Proof.
  intros c _. destruct (hM c) as [r hr]. exists r. exact (conj hr (tree_total r)).
Qed.

Theorem certified_transfer_param {M fam D sc row deps v pf : Tree} {mkF : Tree -> Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M) (hsc : SameClaimCheck sc)
    (hstep : forall M', TotalChecker M' -> EvalsTo fam M' (refinesType M' (mkF M') D sc))
    (accepted : EvalsTo M (TFork row (TFork deps (TFork (tPi (tPi t_Tree (tK t_Tree)) fam) (TFork v pf)))) tTrue) :
    Refines M (mkF M) D /\ CertifiedChecker (mkF M).
Proof.
  assert (hform : EffTy 0 (tPi (tPi t_Tree (tK t_Tree)) fam)
      (ForallSem (ForallSem (fun c => EvalsTo t_Tree c tTrue) (fun _ r => EvalsTo t_Tree r tTrue))
        (fun M' g =>
          ForallSem (fun c => EvalsTo t_Tree c tTrue)
            (fun c h =>
              ForallSem (fun u => EvalsTo (Data_m (delayed_m (mkF M') c)) u tTrue)
                (fun _ p =>
                  SigmaSem (fun x => EvalsTo (Data_m (delayed_m (compose_m M' D) c)) x tTrue)
                    (fun _ y => EvalsTo (Data_m (delayed_m (tS sc D) c)) y tTrue) p) h) g))).
  { refine (tySemEff_pi fnTreeTree_formed _ _).
    - intros M' hM'.
      assert (htot : TotalChecker M').
      { intro c. destruct (hM' c (tree_total c)) as [r [hr _]]. exists r. exact hr. }
      exists (refinesType M' (mkF M') D sc). exact (hstep M' htot).
    - intros M' B hM' eB.
      assert (htot : TotalChecker M').
      { intro c. destruct (hM' c (tree_total c)) as [r [hr _]]. exists r. exact hr. }
      rewrite (evalsTo_det _ _ _ _ eB (hstep M' htot)).
      exact (refines_formed M' (mkF M') D sc). }
  assert (hr : Refines M (mkF M) D).
  { intros c hFc.
    destruct (certified_cert_sound hM accepted 0 _ hform M (totalChecker_inhabit hM_tot)) as [g [_ hg]].
    destruct (hg c (tree_total c)) as [h [_ hh]].
    destruct (hh tTrue (data_delayed_of hFc)) as [p [_ hp]].
    destruct p as [| |x y]; try contradiction.
    destruct (compose_eval_certified hM (data_delayed_to (proj1 hp))) as [d [hd hMd]].
    pose proof (tS_eval_with_arg hd (data_delayed_to (proj2 hp))) as hscd.
    exists d. exact (conj hd (conj hMd (hsc c d hscd))). }
  exact (conj hr (transfer_of_refines hM hr)).
Qed.

Theorem certified_chain_param
    {M fam1 fam2 D1 D2 sc1 sc2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree} {mkF1 mkF2 : Tree -> Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M)
    (hsc1 : SameClaimCheck sc1) (hsc2 : SameClaimCheck sc2)
    (hstep1 : forall M', TotalChecker M' -> EvalsTo fam1 M' (refinesType M' (mkF1 M') D1 sc1))
    (acc1 : EvalsTo M (TFork row1 (TFork deps1 (TFork (tPi (tPi t_Tree (tK t_Tree)) fam1) (TFork v1 pf1)))) tTrue)
    (hF1_tot : TotalChecker (mkF1 M))
    (hstep2 : forall M', TotalChecker M' -> EvalsTo fam2 M' (refinesType M' (mkF2 M') D2 sc2))
    (acc2 : EvalsTo (mkF1 M) (TFork row2 (TFork deps2 (TFork (tPi (tPi t_Tree (tK t_Tree)) fam2) (TFork v2 pf2)))) tTrue) :
    Refines M (mkF2 (mkF1 M)) (compose_m D1 D2) /\ CertifiedChecker (mkF2 (mkF1 M)).
Proof.
  destruct (certified_transfer_param hM hM_tot hsc1 hstep1 acc1) as [r1 hF1].
  destruct (certified_transfer_param hF1 hF1_tot hsc2 hstep2 acc2) as [r2 hF2].
  exact (conj (refines_trans r1 r2) hF2).
Qed.

Definition TotalBinary (sc : Tree) : Prop :=
  forall c, exists f, EvalsTo sc c f /\ forall d, exists r, EvalsTo f d r.

Theorem fnTreeTree2_formed :
    EffTy 0 (tPi t_Tree (tK (tPi t_Tree (tK t_Tree))))
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun _ f => ForallSem (fun d => EvalsTo t_Tree d tTrue)
          (fun _ r => EvalsTo t_Tree r tTrue) f)).
Proof.
  assert (hTree : EffTy 0 t_Tree (fun x => EvalsTo t_Tree x tTrue)).
  { exact (tySemEff_bool (T := t_Tree)
      (fun x _ e => or_introl (evalsTo_det _ _ _ _ e (tree_total x)))). }
  refine (tySemEff_pi hTree _ _).
  - intros c _. exists (tPi t_Tree (tK t_Tree)). exact (evals_K _ c).
  - intros c B _ e. rewrite (evalsTo_det _ _ _ _ e (evals_K _ c)). exact fnTreeTree_formed.
Qed.

Lemma totalBinary_inhabit {sc : Tree} (hsc : TotalBinary sc) :
    ForallSem (fun c => EvalsTo t_Tree c tTrue)
      (fun _ f => ForallSem (fun d => EvalsTo t_Tree d tTrue)
        (fun _ r => EvalsTo t_Tree r tTrue) f) sc.
Proof.
  intros c _. destruct (hsc c) as [f [hf hfd]]. exists f.
  refine (conj hf (fun d _ => _)).
  destruct (hfd d) as [r hr]. exists r. exact (conj hr (tree_total r)).
Qed.

Theorem certified_transfer_universal
    {M fam1 D sc row deps v pf : Tree} {fam2 : Tree -> Tree} {fam3 : Tree -> Tree -> Tree}
    {mkF : Tree -> Tree -> Tree -> Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M)
    (hD_tot : TotalChecker D)
    (hsc : SameClaimCheck sc) (hsc_tot : TotalBinary sc)
    (hstep1 : forall D', TotalChecker D' -> EvalsTo fam1 D' (tPi (tPi t_Tree (tK (tPi t_Tree (tK t_Tree)))) (fam2 D')))
    (hstep2 : forall D' sc', TotalChecker D' -> TotalBinary sc' -> EvalsTo (fam2 D') sc' (tPi (tPi t_Tree (tK t_Tree)) (fam3 D' sc')))
    (hstep3 : forall D' sc' M', TotalChecker D' -> TotalBinary sc' -> TotalChecker M' ->
      EvalsTo (fam3 D' sc') M' (refinesType M' (mkF D' sc' M') D' sc'))
    (accepted : EvalsTo M (TFork row (TFork deps (TFork (tPi (tPi t_Tree (tK t_Tree)) fam1) (TFork v pf)))) tTrue) :
    Refines M (mkF D sc M) D /\ CertifiedChecker (mkF D sc M).
Proof.
  assert (hform : EffTy 0 (tPi (tPi t_Tree (tK t_Tree)) fam1)
      (ForallSem (ForallSem (fun c => EvalsTo t_Tree c tTrue) (fun _ r => EvalsTo t_Tree r tTrue))
        (fun D' g1 =>
          ForallSem (ForallSem (fun c => EvalsTo t_Tree c tTrue)
            (fun _ f => ForallSem (fun d => EvalsTo t_Tree d tTrue) (fun _ r => EvalsTo t_Tree r tTrue) f))
            (fun sc' g2 =>
              ForallSem (ForallSem (fun c => EvalsTo t_Tree c tTrue) (fun _ r => EvalsTo t_Tree r tTrue))
                (fun M' g3 =>
                  ForallSem (fun c => EvalsTo t_Tree c tTrue)
                    (fun c h =>
                      ForallSem (fun u => EvalsTo (Data_m (delayed_m (mkF D' sc' M') c)) u tTrue)
                        (fun _ p =>
                          SigmaSem (fun x => EvalsTo (Data_m (delayed_m (compose_m M' D') c)) x tTrue)
                            (fun _ y => EvalsTo (Data_m (delayed_m (tS sc' D') c)) y tTrue) p) h) g3) g2) g1))).
  { refine (tySemEff_pi fnTreeTree_formed _ _).
    - intros D' hD'.
      assert (hDt : TotalChecker D') by (intro c; destruct (hD' c (tree_total c)) as [r [hr _]]; exists r; exact hr).
      eexists. exact (hstep1 D' hDt).
    - intros D' B1 hD' eB1.
      assert (hDt : TotalChecker D') by (intro c; destruct (hD' c (tree_total c)) as [r [hr _]]; exists r; exact hr).
      rewrite (evalsTo_det _ _ _ _ eB1 (hstep1 D' hDt)).
      refine (tySemEff_pi fnTreeTree2_formed _ _).
      + intros sc' hsc'.
        assert (hsct : TotalBinary sc').
        { intro c. destruct (hsc' c (tree_total c)) as [f [hf hfd]]. exists f.
          refine (conj hf (fun d => _)). destruct (hfd d (tree_total d)) as [r [hr _]]. exists r. exact hr. }
        eexists. exact (hstep2 D' sc' hDt hsct).
      + intros sc' B2 hsc' eB2.
        assert (hsct : TotalBinary sc').
        { intro c. destruct (hsc' c (tree_total c)) as [f [hf hfd]]. exists f.
          refine (conj hf (fun d => _)). destruct (hfd d (tree_total d)) as [r [hr _]]. exists r. exact hr. }
        rewrite (evalsTo_det _ _ _ _ eB2 (hstep2 D' sc' hDt hsct)).
        refine (tySemEff_pi fnTreeTree_formed _ _).
        * intros M' hM'.
          assert (hMt : TotalChecker M') by (intro c; destruct (hM' c (tree_total c)) as [r [hr _]]; exists r; exact hr).
          eexists. exact (hstep3 D' sc' M' hDt hsct hMt).
        * intros M' B3 hM' eB3.
          assert (hMt : TotalChecker M') by (intro c; destruct (hM' c (tree_total c)) as [r [hr _]]; exists r; exact hr).
          rewrite (evalsTo_det _ _ _ _ eB3 (hstep3 D' sc' M' hDt hsct hMt)).
          exact (refines_formed M' (mkF D' sc' M') D' sc'). }
  assert (hr : Refines M (mkF D sc M) D).
  { intros c hFc.
    destruct (certified_cert_sound hM accepted 0 _ hform D (totalChecker_inhabit hD_tot)) as [g1 [_ hg1]].
    destruct (hg1 sc (totalBinary_inhabit hsc_tot)) as [g2 [_ hg2]].
    destruct (hg2 M (totalChecker_inhabit hM_tot)) as [g3 [_ hg3]].
    destruct (hg3 c (tree_total c)) as [h [_ hh]].
    destruct (hh tTrue (data_delayed_of hFc)) as [p [_ hp]].
    destruct p as [| |x y]; try contradiction.
    destruct (compose_eval_certified hM (data_delayed_to (proj1 hp))) as [d [hd hMd]].
    pose proof (tS_eval_with_arg hd (data_delayed_to (proj2 hp))) as hscd.
    exists d. exact (conj hd (conj hMd (hsc c d hscd))). }
  exact (conj hr (transfer_of_refines hM hr)).
Qed.

Theorem chain_unit_demo {F1 F2 D1 D2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree}
    (acc1 : EvalsTo MinTree.t_check_cert
      (TFork row1 (TFork deps1 (TFork (refinesType MinTree.t_check_cert F1 D1 t_tree_eq) (TFork v1 pf1)))) tTrue)
    (acc2 : EvalsTo F1
      (TFork row2 (TFork deps2 (TFork (refinesType F1 F2 D2 t_tree_eq) (TFork v2 pf2)))) tTrue) :
    Refines MinTree.t_check_cert F2 (compose_m D1 D2) /\ CertifiedChecker F2.
Proof. exact (certified_chain minCertified sameClaimCheck_eq sameClaimCheck_eq acc1 acc2). Qed.

Print Assumptions minCertified.
Print Assumptions sameClaim_refl.
Print Assumptions sameClaim_trans.
Print Assumptions refines_refl.
Print Assumptions refines_trans.
Print Assumptions transfer_of_refines.
Print Assumptions sameClaimCheck_eq.
Print Assumptions certRowsOk_policy.
Print Assumptions sameClaim_of_certRowsOk.
Print Assumptions sameClaim_of_same_header.
Print Assumptions refines_formed.
Print Assumptions certified_transfer.
Print Assumptions certified_chain.
Print Assumptions eqComparison_formed.
Print Assumptions certified_transfer_eq.
Print Assumptions minTotal.
Print Assumptions fnTreeTree_formed.
Print Assumptions certified_transfer_param.
Print Assumptions certified_chain_param.
Print Assumptions fnTreeTree2_formed.
Print Assumptions certified_transfer_universal.
Print Assumptions chain_unit_demo.
