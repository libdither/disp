(*
  Disp Blessed Core (`B`): step-indexed + exact reading of types (Rocq 9)
  =======================================================================
  100% constructive mirror of `lib_new/Lean/Sem.lean` (zero axioms).
*)
From Corelib Require Import Init.Prelude Init.Nat Init.Peano.
From DispCore Require Import Tree KernelTree Spec.

(* ================================================================ *)
(* Basic arithmetic helpers (no Stdlib needed)                      *)
(* ================================================================ *)

Lemma nat_eqb_refl : forall n, Nat.eqb n n = true.
Proof. induction n as [| n IH]; simpl; [reflexivity | exact IH]. Qed.

Lemma nat_eqb_eq : forall a b, Nat.eqb a b = true -> a = b.
Proof.
  induction a as [| a IH]; destruct b as [| b]; simpl; intro H;
    try reflexivity; try discriminate.
  f_equal. exact (IH b H).
Qed.

Lemma nat_eqb_neq : forall a b, Nat.eqb a b = false -> a <> b.
Proof.
  intros a b H E. subst b. rewrite nat_eqb_refl in H. discriminate.
Qed.

Lemma nat_le_refl : forall n, n <= n.
Proof. intro n. exact (le_n n). Qed.

Lemma nat_le_trans : forall a b c, a <= b -> b <= c -> a <= c.
Proof.
  intros a b c H1 H2. induction H2 as [| c' _ IH]; [exact H1 | exact (le_S _ _ IH)].
Qed.

Lemma nat_le_0_l : forall n, 0 <= n.
Proof. induction n as [| n IH]; [exact (le_n 0) | exact (le_S _ _ IH)]. Qed.

Lemma nat_le_total : forall a b, a <= b \/ b <= a.
Proof.
  induction a as [| a IH]; intro b.
  - left. exact (nat_le_0_l b).
  - destruct b as [| b].
    + right. exact (nat_le_0_l (S a)).
    + destruct (IH b) as [H | H]; [left; exact (le_n_S _ _ H) | right; exact (le_n_S _ _ H)].
Qed.

Lemma nat_lt_succ_self : forall n, n < S n.
Proof. intro n. exact (le_n (S n)). Qed.

Lemma nat_lt_of_le_of_ne : forall j k, j <= k -> j <> k -> j < k.
Proof.
  intros j k H Hne. destruct H as [| k' H'].
  - exfalso. exact (Hne eq_refl).
  - exact (le_n_S _ _ H').
Qed.

Lemma nat_le_of_lt_succ : forall j k, j < S k -> j <= k.
Proof. intros j k H. exact (le_S_n _ _ H). Qed.

Lemma nat_lt_irrefl : forall n, ~ (n < n).
Proof.
  induction n as [| n IH]; intro H.
  - inversion H.
  - exact (IH (le_S_n _ _ H)).
Qed.

Lemma natToTree_inj : forall m n, natToTree m = natToTree n -> m = n.
Proof.
  induction m as [| m IH]; destruct n as [| n]; simpl; intro H;
    try reflexivity; try discriminate.
  injection H as H'. f_equal. exact (IH n H').
Qed.

(* ================================================================ *)
(* Properties of `TySem`: cumulativity, uniqueness, exactness       *)
(* ================================================================ *)

Lemma isTyUpto_lt : forall k j T, j < k ->
  (IsTyUpto k j T <-> exists P, TySem j T P).
Proof.
  induction k as [| k IH]; intros j T Hlt.
  - inversion Hlt.
  - simpl. destruct (Nat.eqb j k) eqn:E.
    + apply nat_eqb_eq in E. subst j. split; intro H; exact H.
    + apply nat_eqb_neq in E.
      apply IH. exact (nat_lt_of_le_of_ne j k (nat_le_of_lt_succ j k Hlt) E).
Qed.

Lemma tySemLevel_mono : forall isTy1 isTy2 l1 l2,
  l1 <= l2 ->
  (forall j T, j < l1 -> (isTy1 j T <-> isTy2 j T)) ->
  forall T P, TySemLevel isTy1 l1 T P -> TySemLevel isTy2 l2 T P.
Proof.
  intros isTy1 isTy2 l1 l2 Hle His T P H.
  induction H as [P hp | a b | A fam PA PB hA IHA htot hB IHB
    | A fam PA PB hA IHA htot hB IHB | j hj | A fam PA PB hA IHA htot hB IHB | T P Q hT IHT he].
  - exact (TyPred _ _ P hp).
  - exact (TyEq _ _ a b).
  - exact (TySigma _ _ A fam PA PB IHA htot IHB).
  - exact (TyPi _ _ A fam PA PB IHA htot IHB).
  - refine (TyExt _ _ (tUniv j) (isTy2 j) (isTy1 j)
      (TyUniv _ _ j (nat_le_trans _ _ _ hj Hle)) _).
    intro T. split; intro HT; [apply (proj2 (His j T hj)); exact HT | apply (proj1 (His j T hj)); exact HT].
  - exact (TyW _ _ A fam PA PB IHA htot IHB).
  - exact (TyExt _ _ T P Q IHT he).
Qed.

Lemma tySem_cumul : forall l1 l2, l1 <= l2 ->
  forall T P, TySem l1 T P -> TySem l2 T P.
Proof.
  intros l1 l2 Hle T P H.
  refine (tySemLevel_mono _ _ l1 l2 Hle _ T P H).
  intros j T0 hj.
  split; intro h0.
  - apply (proj2 (isTyUpto_lt l2 j T0 (nat_le_trans _ _ _ hj Hle))).
    exact (proj1 (isTyUpto_lt l1 j T0 hj) h0).
  - apply (proj2 (isTyUpto_lt l1 j T0 hj)).
    exact (proj1 (isTyUpto_lt l2 j T0 (nat_le_trans _ _ _ hj Hle)) h0).
Qed.

(* Pairwise distinctness of the 5 wait-closure handler trees *)
Lemma wait_head_ne : forall h1 h2, treeEq h1 h2 = false -> h1 <> h2.
Proof.
  intros h1 h2 hf he. pose proof (proj2 (treeEq_iff _ _) he) as ht.
  rewrite hf in ht. discriminate.
Qed.

Lemma treeEq_Eq_Sigma_false   : treeEq KernelTree.t_Eq_h    KernelTree.t_Sigma_h = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Eq_Pi_false      : treeEq KernelTree.t_Eq_h    KernelTree.t_Pi_h    = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Eq_Univ_false    : treeEq KernelTree.t_Eq_h    KernelTree.t_Univ_h  = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Eq_W_false       : treeEq KernelTree.t_Eq_h    KernelTree.t_W_h     = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Sigma_Eq_false   : treeEq KernelTree.t_Sigma_h KernelTree.t_Eq_h    = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Sigma_Pi_false   : treeEq KernelTree.t_Sigma_h KernelTree.t_Pi_h    = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Sigma_Univ_false : treeEq KernelTree.t_Sigma_h KernelTree.t_Univ_h  = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Sigma_W_false    : treeEq KernelTree.t_Sigma_h KernelTree.t_W_h     = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Pi_Eq_false      : treeEq KernelTree.t_Pi_h    KernelTree.t_Eq_h    = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Pi_Sigma_false   : treeEq KernelTree.t_Pi_h    KernelTree.t_Sigma_h = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Pi_Univ_false    : treeEq KernelTree.t_Pi_h    KernelTree.t_Univ_h  = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Pi_W_false       : treeEq KernelTree.t_Pi_h    KernelTree.t_W_h     = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Univ_Eq_false    : treeEq KernelTree.t_Univ_h  KernelTree.t_Eq_h    = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Univ_Sigma_false : treeEq KernelTree.t_Univ_h  KernelTree.t_Sigma_h = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Univ_Pi_false    : treeEq KernelTree.t_Univ_h  KernelTree.t_Pi_h    = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_Univ_W_false     : treeEq KernelTree.t_Univ_h  KernelTree.t_W_h     = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_W_Eq_false       : treeEq KernelTree.t_W_h     KernelTree.t_Eq_h    = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_W_Sigma_false    : treeEq KernelTree.t_W_h     KernelTree.t_Sigma_h = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_W_Pi_false       : treeEq KernelTree.t_W_h     KernelTree.t_Pi_h    = false. Proof. vm_compute. reflexivity. Qed.
Lemma treeEq_W_Univ_false     : treeEq KernelTree.t_W_h     KernelTree.t_Univ_h  = false. Proof. vm_compute. reflexivity. Qed.

Lemma t_Eq_h_ne_t_Sigma_h   : KernelTree.t_Eq_h    <> KernelTree.t_Sigma_h. Proof. exact (wait_head_ne _ _ treeEq_Eq_Sigma_false). Qed.
Lemma t_Eq_h_ne_t_Pi_h      : KernelTree.t_Eq_h    <> KernelTree.t_Pi_h.    Proof. exact (wait_head_ne _ _ treeEq_Eq_Pi_false). Qed.
Lemma t_Eq_h_ne_t_Univ_h    : KernelTree.t_Eq_h    <> KernelTree.t_Univ_h.  Proof. exact (wait_head_ne _ _ treeEq_Eq_Univ_false). Qed.
Lemma t_Eq_h_ne_t_W_h       : KernelTree.t_Eq_h    <> KernelTree.t_W_h.     Proof. exact (wait_head_ne _ _ treeEq_Eq_W_false). Qed.
Lemma t_Sigma_h_ne_t_Pi_h   : KernelTree.t_Sigma_h <> KernelTree.t_Pi_h.    Proof. exact (wait_head_ne _ _ treeEq_Sigma_Pi_false). Qed.
Lemma t_Sigma_h_ne_t_Univ_h : KernelTree.t_Sigma_h <> KernelTree.t_Univ_h.  Proof. exact (wait_head_ne _ _ treeEq_Sigma_Univ_false). Qed.
Lemma t_Sigma_h_ne_t_W_h    : KernelTree.t_Sigma_h <> KernelTree.t_W_h.     Proof. exact (wait_head_ne _ _ treeEq_Sigma_W_false). Qed.
Lemma t_Pi_h_ne_t_Univ_h    : KernelTree.t_Pi_h    <> KernelTree.t_Univ_h.  Proof. exact (wait_head_ne _ _ treeEq_Pi_Univ_false). Qed.
Lemma t_Pi_h_ne_t_W_h       : KernelTree.t_Pi_h    <> KernelTree.t_W_h.     Proof. exact (wait_head_ne _ _ treeEq_Pi_W_false). Qed.
Lemma t_Univ_h_ne_t_W_h     : KernelTree.t_Univ_h  <> KernelTree.t_W_h.     Proof. exact (wait_head_ne _ _ treeEq_Univ_W_false). Qed.

Lemma wait_fork_ne : forall h1 h2 p1 p2, h1 <> h2 ->
  TFork (TStem h1) (TFork TLeaf p1) <> TFork (TStem h2) (TFork TLeaf p2).
Proof. intros h1 h2 p1 p2 hne he. injection he as he1 _. exact (hne he1). Qed.

Lemma wSem_imp : forall (PA1 PA2 : Tree -> Prop) (PB1 PB2 : Tree -> Tree -> Prop),
  (forall a, PA1 a -> PA2 a) ->
  (forall a b, PA1 a -> PB2 a b -> PB1 a b) ->
  forall v, WSem PA1 PB1 v -> WSem PA2 PB2 v.
Proof.
  intros PA1 PA2 PB1 PB2 hA hB v H.
  induction H as [a f ha htot _ IH].
  exact (WSup PA2 PB2 a f (hA a ha)
    (fun b hb2 => htot b (hB a b ha hb2))
    (fun b y hb2 hy => IH b y (hB a b ha hb2) hy)).
Qed.

Lemma tySemLevel_det : forall isTy lvl T P1,
  TySemLevel isTy lvl T P1 ->
  forall T2 P2, T2 = T -> TySemLevel isTy lvl T2 P2 -> forall v, P1 v <-> P2 v.
Proof.
  intros isTy lvl T P1 H1.
  induction H1 as [P hp | a b | A fam PA PB hA IHA htot hB IHB
    | A fam PA PB hA IHA htot hB IHB | j hj | A fam PA PB hA IHA htot hB IHB | T P Q hT IHT he].
  - destruct hp as [hne [hnsig [hnpi [hnuniv hnw]]]].
    intros T2 P2 HT H2. revert HT.
    induction H2 as [P2 _ | a b | A fam PA PB _ _ _ _ _
      | A fam PA PB _ _ _ _ _ | j hj | A fam PA PB _ _ _ _ _ | T2 P2 Q2 _ IH2 he2]; intro HT.
    + subst P2. intro v. split; intro h; exact h.
    + exfalso. exact (hne (TFork a b) (eq_sym HT)).
    + exfalso. exact (hnsig (TFork A fam) (eq_sym HT)).
    + exfalso. exact (hnpi (TFork A fam) (eq_sym HT)).
    + exfalso. exact (hnuniv (natToTree j) (eq_sym HT)).
    + exfalso. exact (hnw (TFork A fam) (eq_sym HT)).
    + intro v. split; intro hv.
      * exact (proj1 (he2 v) (proj1 (IH2 HT v) hv)).
      * exact (proj2 (IH2 HT v) (proj2 (he2 v) hv)).
  - intros T2 P2 HT H2. revert HT.
    induction H2 as [P2 hp2 | a2 b2 | A fam PA PB _ _ _ _ _
      | A fam PA PB _ _ _ _ _ | j hj | A fam PA PB _ _ _ _ _ | T2 P2 Q2 _ IH2 he2]; intro HT.
    + exfalso. exact ((proj1 hp2) (TFork a b) HT).
    + unfold tEq in HT. injection HT as Ha Hb. subst a2 b2.
      intro v. split; intro h; exact h.
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Eq_h_ne_t_Sigma_h (eq_sym HT)).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Eq_h_ne_t_Pi_h (eq_sym HT)).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Eq_h_ne_t_Univ_h (eq_sym HT)).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Eq_h_ne_t_W_h (eq_sym HT)).
    + intro v. split; intro hv.
      * exact (proj1 (he2 v) (proj1 (IH2 HT v) hv)).
      * exact (proj2 (IH2 HT v) (proj2 (he2 v) hv)).
  - intros T2 P2 HT H2. revert HT.
    induction H2 as [P2 hp2 | a2 b2 | A2 fam2 PA2 PB2 hA2 _ htot2 hB2 _
      | A2 fam2 PA2 PB2 _ _ _ _ _ | j hj | A2 fam2 PA2 PB2 _ _ _ _ _ | T2 P2 Q2 _ IH2 he2]; intro HT.
    + exfalso. exact ((proj1 (proj2 hp2)) (TFork A fam) HT).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Eq_h_ne_t_Sigma_h HT).
    + unfold tSigma in HT. injection HT as HA Hfam. subst A2 fam2.
      intro v. split.
      * intros [v1 [v2 [Hv [H1a H1b]]]].
        assert (H2a : PA2 v1) by (exact (proj1 (IHA _ _ eq_refl hA2 v1) H1a)).
        destruct (htot v1 H1a) as [B Hfam].
        exists v1, v2. split; [exact Hv |]. split; [exact H2a |].
        exact (proj1 (IHB v1 B H1a Hfam _ _ eq_refl (hB2 v1 B H2a Hfam) v2) H1b).
      * intros [v1 [v2 [Hv [H2a H2b]]]].
        assert (H1a : PA v1) by (exact (proj2 (IHA _ _ eq_refl hA2 v1) H2a)).
        destruct (htot v1 H1a) as [B Hfam].
        exists v1, v2. split; [exact Hv |]. split; [exact H1a |].
        exact (proj2 (IHB v1 B H1a Hfam _ _ eq_refl (hB2 v1 B H2a Hfam) v2) H2b).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Sigma_h_ne_t_Pi_h (eq_sym HT)).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Sigma_h_ne_t_Univ_h (eq_sym HT)).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Sigma_h_ne_t_W_h (eq_sym HT)).
    + intro v. split; intro hv.
      * exact (proj1 (he2 v) (proj1 (IH2 HT v) hv)).
      * exact (proj2 (IH2 HT v) (proj2 (he2 v) hv)).
  - intros T2 P2 HT H2. revert HT.
    induction H2 as [P2 hp2 | a2 b2 | A2 fam2 PA2 PB2 _ _ _ _ _
      | A2 fam2 PA2 PB2 hA2 _ htot2 hB2 _ | j hj | A2 fam2 PA2 PB2 _ _ _ _ _ | T2 P2 Q2 _ IH2 he2]; intro HT.
    + exfalso. exact ((proj1 (proj2 (proj2 hp2))) (TFork A fam) HT).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Eq_h_ne_t_Pi_h HT).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Sigma_h_ne_t_Pi_h HT).
    + unfold tPi in HT. injection HT as HA Hfam. subst A2 fam2.
      intro f. split.
      * intros Hf a H2a.
        assert (H1a : PA a) by (exact (proj2 (IHA _ _ eq_refl hA2 a) H2a)).
        destruct (Hf a H1a) as [y [Hy H1b]].
        destruct (htot a H1a) as [B Hfam].
        exists y. split; [exact Hy |].
        exact (proj1 (IHB a B H1a Hfam _ _ eq_refl (hB2 a B H2a Hfam) y) H1b).
      * intros Hf a H1a.
        assert (H2a : PA2 a) by (exact (proj1 (IHA _ _ eq_refl hA2 a) H1a)).
        destruct (Hf a H2a) as [y [Hy H2b]].
        destruct (htot a H1a) as [B Hfam].
        exists y. split; [exact Hy |].
        exact (proj2 (IHB a B H1a Hfam _ _ eq_refl (hB2 a B H2a Hfam) y) H2b).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Pi_h_ne_t_Univ_h (eq_sym HT)).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Pi_h_ne_t_W_h (eq_sym HT)).
    + intro v. split; intro hv.
      * exact (proj1 (he2 v) (proj1 (IH2 HT v) hv)).
      * exact (proj2 (IH2 HT v) (proj2 (he2 v) hv)).
  - intros T2 P2 HT H2. revert HT.
    induction H2 as [P2 hp2 | a2 b2 | A2 fam2 PA2 PB2 _ _ _ _ _
      | A2 fam2 PA2 PB2 _ _ _ _ _ | j2 hj2 | A2 fam2 PA2 PB2 _ _ _ _ _ | T2 P2 Q2 _ IH2 he2]; intro HT.
    + exfalso. exact ((proj1 (proj2 (proj2 (proj2 hp2)))) (natToTree j) HT).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Eq_h_ne_t_Univ_h HT).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Sigma_h_ne_t_Univ_h HT).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Pi_h_ne_t_Univ_h HT).
    + unfold tUniv in HT. injection HT as Hj. apply natToTree_inj in Hj. subst j2.
      intro v. split; intro h; exact h.
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Univ_h_ne_t_W_h (eq_sym HT)).
    + intro v. split; intro hv.
      * exact (proj1 (he2 v) (proj1 (IH2 HT v) hv)).
      * exact (proj2 (IH2 HT v) (proj2 (he2 v) hv)).
  - intros T2 P2 HT H2. revert HT.
    induction H2 as [P2 hp2 | a2 b2 | A2 fam2 PA2 PB2 _ _ _ _ _
      | A2 fam2 PA2 PB2 _ _ _ _ _ | j2 hj2 | A2 fam2 PA2 PB2 hA2 _ htot2 hB2 _ | T2 P2 Q2 _ IH2 he2]; intro HT.
    + exfalso. exact ((proj2 (proj2 (proj2 (proj2 hp2)))) (TFork A fam) HT).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Eq_h_ne_t_W_h HT).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Sigma_h_ne_t_W_h HT).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Pi_h_ne_t_W_h HT).
    + exfalso. exact (wait_fork_ne _ _ _ _ t_Univ_h_ne_t_W_h HT).
    + unfold tW in HT. injection HT as HA Hfam. subst A2 fam2.
      intro v. split.
      * refine (wSem_imp PA PA2 PB PB2 (fun a h1a => proj1 (IHA _ _ eq_refl hA2 a) h1a) _ v).
        intros a b h1a h2b.
        assert (h2a : PA2 a) by exact (proj1 (IHA _ _ eq_refl hA2 a) h1a).
        destruct (htot a h1a) as [B Hfam].
        exact (proj2 (IHB a B h1a Hfam _ _ eq_refl (hB2 a B h2a Hfam) b) h2b).
      * refine (wSem_imp PA2 PA PB2 PB (fun a h2a => proj2 (IHA _ _ eq_refl hA2 a) h2a) _ v).
        intros a b h2a h1b.
        assert (h1a : PA a) by exact (proj2 (IHA _ _ eq_refl hA2 a) h2a).
        destruct (htot a h1a) as [B Hfam].
        exact (proj1 (IHB a B h1a Hfam _ _ eq_refl (hB2 a B h2a Hfam) b) h1b).
    + intro v. split; intro hv.
      * exact (proj1 (he2 v) (proj1 (IH2 HT v) hv)).
      * exact (proj2 (IH2 HT v) (proj2 (he2 v) hv)).
  - intros T2 P2 HT H2 v. split; intro hv.
    + exact (proj1 (IHT T2 P2 HT H2 v) (proj2 (he v) hv)).
    + exact (proj1 (he v) (proj2 (IHT T2 P2 HT H2 v) hv)).
Qed.

Lemma tySem_det : forall l1 l2 T P1 P2,
  TySem l1 T P1 -> TySem l2 T P2 -> forall v, P1 v <-> P2 v.
Proof.
  intros l1 l2 T P1 P2 H1 H2 v.
  destruct (nat_le_total l1 l2) as [Hle | Hle].
  - exact (tySemLevel_det _ _ _ _ (tySem_cumul l1 l2 Hle T P1 H1) T P2 eq_refl H2 v).
  - exact (tySemLevel_det _ _ _ _ H1 T P2 eq_refl (tySem_cumul l2 l1 Hle T P2 H2) v).
Qed.

(* ================================================================ *)
(* Exact inhabitation & step-indexed `BLo` / `BUp`                  *)
(* ================================================================ *)

Definition ExactIn (T v : Tree) : Prop :=
  exists k P, TySem k T P /\ P v.

Definition ExactOut (T v : Tree) : Prop :=
  forall k P, TySem k T P -> P v.

Lemma exactIn_to_P : forall k T v P, TySem k T P -> ExactIn T v -> P v.
Proof.
  intros k T v P HT [k' [P' [HT' Hv]]].
  exact (proj1 (tySem_det k' k T P' P HT' HT v) Hv).
Qed.

Lemma exactOut_of_P : forall k T v P, TySem k T P -> P v -> ExactOut T v.
Proof.
  intros k T v P HT Hv k' P' HT'.
  exact (proj1 (tySem_det k k' T P P' HT HT' v) Hv).
Qed.

Lemma exactIn_exactOut : forall T v, ExactIn T v -> ExactOut T v.
Proof.
  intros T v [k [P [HT Hv]]]. exact (exactOut_of_P k T v P HT Hv).
Qed.

Inductive TyK : Type :=
  | KPred (P : Tree)
  | KEq (a b : Tree)
  | KSigma (A F : Tree)
  | KPi (A F : Tree)
  | KUniv (k : nat)
  | KW (A F : Tree)
  | KJunk.

Fixpoint natOfTree (t : Tree) : option nat :=
  match t with
  | TLeaf => Some 0
  | TFork TLeaf t' =>
    match natOfTree t' with
    | Some n => Some (S n)
    | None => None
    end
  | _ => None
  end.

Lemma natOfTree_natToTree : forall n, natOfTree (natToTree n) = Some n.
Proof.
  induction n as [| n IH]; simpl; [reflexivity | rewrite IH; reflexivity].
Qed.

Definition tyKind (T : Tree) : TyK :=
  match T with
  | TFork (TStem h) (TFork TLeaf p) =>
    if treeEq h KernelTree.t_Eq_h then
      match p with TFork a b => KEq a b | _ => KJunk end
    else if treeEq h KernelTree.t_Sigma_h then
      match p with TFork A F => KSigma A F | _ => KJunk end
    else if treeEq h KernelTree.t_Pi_h then
      match p with TFork A F => KPi A F | _ => KJunk end
    else if treeEq h KernelTree.t_Univ_h then
      match natOfTree p with Some k => KUniv k | None => KJunk end
    else if treeEq h KernelTree.t_W_h then
      match p with TFork A F => KW A F | _ => KJunk end
    else KPred T
  | _ => KPred T
  end.

Lemma tyKind_pred : forall P, IsPredShape P -> tyKind P = KPred P.
Proof.
  intros P [hne [hnsig [hnpi [hnuniv hnw]]]].
  destruct P as [| c | l r]; [reflexivity | reflexivity |].
  destruct l as [| h | l1 l2]; [reflexivity | | reflexivity].
  destruct r as [| rc | r1 r2]; [reflexivity | reflexivity |].
  destruct r1; [| reflexivity | reflexivity].
  simpl.
  destruct (treeEq h KernelTree.t_Eq_h) eqn:he.
  - exfalso. apply (proj1 (treeEq_iff _ _)) in he. subst h. exact (hne r2 eq_refl).
  - destruct (treeEq h KernelTree.t_Sigma_h) eqn:hs.
    + exfalso. apply (proj1 (treeEq_iff _ _)) in hs. subst h. exact (hnsig r2 eq_refl).
    + destruct (treeEq h KernelTree.t_Pi_h) eqn:hp.
      * exfalso. apply (proj1 (treeEq_iff _ _)) in hp. subst h. exact (hnpi r2 eq_refl).
      * destruct (treeEq h KernelTree.t_Univ_h) eqn:hu.
        -- exfalso. apply (proj1 (treeEq_iff _ _)) in hu. subst h. exact (hnuniv r2 eq_refl).
        -- destruct (treeEq h KernelTree.t_W_h) eqn:hw.
           ++ exfalso. apply (proj1 (treeEq_iff _ _)) in hw. subst h. exact (hnw r2 eq_refl).
           ++ reflexivity.
Qed.

Lemma tyKind_eq : forall a b, tyKind (tEq a b) = KEq a b.
Proof. intros a b. unfold tyKind, tEq. rewrite treeEq_refl. reflexivity. Qed.

Lemma tyKind_sigma : forall A F, tyKind (tSigma A F) = KSigma A F.
Proof.
  intros A F. unfold tyKind, tSigma.
  rewrite treeEq_Sigma_Eq_false, treeEq_refl. reflexivity.
Qed.

Lemma tyKind_pi : forall A F, tyKind (tPi A F) = KPi A F.
Proof.
  intros A F. unfold tyKind, tPi.
  rewrite treeEq_Pi_Eq_false, treeEq_Pi_Sigma_false, treeEq_refl. reflexivity.
Qed.

Lemma tyKind_univ : forall k, tyKind (tUniv k) = KUniv k.
Proof.
  intro k. unfold tyKind, tUniv.
  rewrite treeEq_Univ_Eq_false, treeEq_Univ_Sigma_false, treeEq_Univ_Pi_false, treeEq_refl, natOfTree_natToTree.
  reflexivity.
Qed.

Lemma tyKind_w : forall A F, tyKind (tW A F) = KW A F.
Proof.
  intros A F. unfold tyKind, tW.
  rewrite treeEq_W_Eq_false, treeEq_W_Sigma_false, treeEq_W_Pi_false, treeEq_W_Univ_false, treeEq_refl.
  reflexivity.
Qed.

Inductive WLo (lo up : Tree -> Tree -> Prop) (A F : Tree) : Tree -> Prop :=
  | WLoSup : forall v1 v2 B, lo A v1 -> EvalsTo F v1 B ->
      (forall b, up B b -> exists y, EvalsTo v2 b y) ->
      (forall b y, up B b -> EvalsTo v2 b y -> WLo lo up A F y) ->
      WLo lo up A F (TFork v1 v2).

Inductive WUp (lo up : Tree -> Tree -> Prop) (A F : Tree) : Tree -> Prop :=
  | WUpSup : forall v1 v2, up A v1 ->
      (forall B, EvalsTo F v1 B -> forall b, lo B b -> exists y, EvalsTo v2 b y) ->
      (forall B, EvalsTo F v1 B -> forall b y, lo B b -> EvalsTo v2 b y -> WUp lo up A F y) ->
      WUp lo up A F (TFork v1 v2).

Inductive WStep (lo : Tree -> Tree -> Prop) (F : Tree) : Tree -> Tree -> Prop :=
  | WStepChild : forall v1 v2 B b y,
      EvalsTo F v1 B -> lo B b -> EvalsTo v2 b y ->
      WStep lo F y (TFork v1 v2).

Inductive WDesc (lo : Tree -> Tree -> Prop) (F : Tree) : Tree -> Tree -> Prop :=
  | WDescSingle : forall c p, WStep lo F c p -> WDesc lo F c p
  | WDescSnoc : forall c m p, WDesc lo F c m -> WStep lo F m p -> WDesc lo F c p.

Lemma WLo_mono : forall (lo lo' up up' : Tree -> Tree -> Prop),
  (forall T v, lo T v -> lo' T v) -> (forall T v, up' T v -> up T v) ->
  forall A F v, WLo lo up A F v -> WLo lo' up' A F v.
Proof.
  intros lo lo' up up' hl hu A F v H.
  induction H as [v1 v2 B h1 hB htot _ IH].
  exact (WLoSup _ _ _ _ v1 v2 B (hl _ _ h1) hB
    (fun b hb => htot b (hu _ _ hb))
    (fun b y hb hy => IH b y (hu _ _ hb) hy)).
Qed.

Lemma WUp_mono : forall (lo lo' up up' : Tree -> Tree -> Prop),
  (forall T v, lo' T v -> lo T v) -> (forall T v, up T v -> up' T v) ->
  forall A F v, WUp lo up A F v -> WUp lo' up' A F v.
Proof.
  intros lo lo' up up' hl hu A F v H.
  induction H as [v1 v2 h1 htot _ IH].
  exact (WUpSup _ _ _ _ v1 v2 (hu _ _ h1)
    (fun B hB b hb => htot B hB b (hl _ _ hb))
    (fun B hB b y hb hy => IH B hB b y (hl _ _ hb) hy)).
Qed.

Lemma WLo_WUp : forall (lo up : Tree -> Tree -> Prop),
  (forall T v, lo T v -> up T v) ->
  forall A F v, WLo lo up A F v -> WUp lo up A F v.
Proof.
  intros lo up hlu A F v H.
  induction H as [v1 v2 B h1 hB htot _ IH].
  refine (WUpSup _ _ _ _ v1 v2 (hlu _ _ h1) _ _).
  - intros B' hB' b hb. rewrite <- (evalsTo_det _ _ _ _ hB hB') in hb. exact (htot b (hlu _ _ hb)).
  - intros B' hB' b y hb hy. rewrite <- (evalsTo_det _ _ _ _ hB hB') in hb. exact (IH b y (hlu _ _ hb) hy).
Qed.

Lemma WStep_mono : forall (lo lo' : Tree -> Tree -> Prop),
  (forall T v, lo T v -> lo' T v) ->
  forall F c p, WStep lo F c p -> WStep lo' F c p.
Proof.
  intros lo lo' hl F c p H. destruct H as [v1 v2 B b y hB hb hy].
  exact (WStepChild _ _ v1 v2 B b y hB (hl _ _ hb) hy).
Qed.

Lemma WDesc_mono : forall (lo lo' : Tree -> Tree -> Prop),
  (forall T v, lo T v -> lo' T v) ->
  forall F c p, WDesc lo F c p -> WDesc lo' F c p.
Proof.
  intros lo lo' hl F c p H.
  induction H as [c p hs | c m p _ IH hs].
  - exact (WDescSingle _ _ _ _ (WStep_mono _ _ hl _ _ _ hs)).
  - exact (WDescSnoc _ _ _ _ _ IH (WStep_mono _ _ hl _ _ _ hs)).
Qed.

Lemma WDesc_trans : forall (lo : Tree -> Tree -> Prop) F c m p,
  WDesc lo F c m -> WDesc lo F m p -> WDesc lo F c p.
Proof.
  intros lo F c m p h1 h2.
  induction h2 as [m p hs | m m' p _ IH hs].
  - exact (WDescSnoc _ _ _ _ _ h1 hs).
  - exact (WDescSnoc _ _ _ _ _ (IH h1) hs).
Qed.

Lemma wUp_desc_ind : forall (lo up : Tree -> Tree -> Prop) A F (P : Tree -> Prop),
  (forall a, WUp lo up A F a -> (forall c, WDesc lo F c a -> P c) -> P a) ->
  forall a, WUp lo up A F a -> P a.
Proof.
  intros lo up A F P step.
  assert (H : forall a, WUp lo up A F a -> P a /\ (forall c, WDesc lo F c a -> P c)).
  { intros a ha. induction ha as [v1 v2 hv1 htot hch IH].
    assert (hdesc : forall c, WDesc lo F c (TFork v1 v2) -> P c).
    { intros c hd. remember (TFork v1 v2) as p eqn:Ep.
      destruct hd as [c p hs | c m p hcm hs]; destruct hs as [v1' v2' B b y hB hb hy];
        injection Ep as E1 E2; subst v1' v2'.
      - exact (proj1 (IH B hB b y hb hy)).
      - exact (proj2 (IH B hB b y hb hy) c hcm). }
    split; [exact (step _ (WUpSup _ _ _ _ v1 v2 hv1 htot hch) hdesc) | exact hdesc]. }
  intros a ha. exact (proj1 (H a ha)).
Qed.

Definition LoK (lo up : Tree -> Tree -> Prop) (k : TyK) (v : Tree) : Prop :=
  match k with
  | KPred P => EvalsTo P v tTrue
  | KEq a b => v = TLeaf /\ a = b
  | KSigma A F => exists v1 v2, v = TFork v1 v2 /\ lo A v1 /\ exists B, EvalsTo F v1 B /\ lo B v2
  | KPi A F => forall a, up A a -> exists B y, EvalsTo F a B /\ EvalsTo v a y /\ lo B y
  | KUniv j => exists P, TySem j v P
  | KW A F => WLo lo up A F v
  | KJunk => False
  end.

Definition UpK (lo up : Tree -> Tree -> Prop) (k : TyK) (v : Tree) : Prop :=
  match k with
  | KPred P => EvalsTo P v tTrue
  | KEq a b => v = TLeaf /\ a = b
  | KSigma A F => exists v1 v2, v = TFork v1 v2 /\ up A v1 /\ forall B, EvalsTo F v1 B -> up B v2
  | KPi A F => forall a, lo A a -> forall B, EvalsTo F a B -> exists y, EvalsTo v a y /\ up B y
  | KUniv j => exists P, TySem j v P
  | KW A F => WUp lo up A F v
  | KJunk => True
  end.

Fixpoint BLo (n : nat) (T v : Tree) {struct n} : Prop :=
  match n with
  | 0 => ExactIn T v
  | S n' => LoK (BLo n') (BUp n') (tyKind T) v \/ ExactIn T v
  end
with BUp (n : nat) (T v : Tree) {struct n} : Prop :=
  match n with
  | 0 => ExactOut T v
  | S n' => UpK (BLo n') (BUp n') (tyKind T) v /\ ExactOut T v
  end.

Lemma BLo_succ : forall n T v, BLo (S n) T v = (LoK (BLo n) (BUp n) (tyKind T) v \/ ExactIn T v).
Proof. reflexivity. Qed.

Lemma BUp_succ : forall n T v, BUp (S n) T v = (UpK (BLo n) (BUp n) (tyKind T) v /\ ExactOut T v).
Proof. reflexivity. Qed.

Lemma BLo_of_LoK : forall n T v, LoK (BLo n) (BUp n) (tyKind T) v -> BLo (S n) T v.
Proof. intros n T v H. left. exact H. Qed.

Lemma BLo_of_exact : forall n T v, ExactIn T v -> BLo n T v.
Proof. intros [| n] T v H; [exact H | right; exact H]. Qed.

Lemma BUp_exact : forall n T v, BUp n T v -> ExactOut T v.
Proof. intros [| n] T v H; [exact H | exact (proj2 H)]. Qed.

Lemma BUp_upK : forall n T v, BUp (S n) T v -> UpK (BLo n) (BUp n) (tyKind T) v.
Proof. intros n T v H. exact (proj1 H). Qed.

Lemma exact_transfer : forall k n m T v P, TySem k T P -> BUp n T v -> BLo m T v.
Proof.
  intros k n m T v P HT Hup.
  apply BLo_of_exact. exists k, P. split; [exact HT | exact (BUp_exact n T v Hup k P HT)].
Qed.

Lemma LoK_mono : forall (lo lo' up up' : Tree -> Tree -> Prop),
  (forall T v, lo T v -> lo' T v) -> (forall T v, up' T v -> up T v) ->
  forall k v, LoK lo up k v -> LoK lo' up' k v.
Proof.
  intros lo lo' up up' hl hu k v; destruct k; simpl; try (intro h; exact h).
  - intros [v1 [v2 [e [h1 [B [he h2]]]]]].
    exists v1, v2. split; [exact e |]. split; [apply hl; exact h1 |].
    exists B. split; [exact he | apply hl; exact h2].
  - intros h a ha.
    destruct (h a (hu _ _ ha)) as [B [y [h1 [h2 h3]]]].
    exists B, y. split; [exact h1 |]. split; [exact h2 | apply hl; exact h3].
  - exact (WLo_mono lo lo' up up' hl hu A F v).
Qed.

Lemma UpK_mono : forall (lo lo' up up' : Tree -> Tree -> Prop),
  (forall T v, lo' T v -> lo T v) -> (forall T v, up T v -> up' T v) ->
  forall k v, UpK lo up k v -> UpK lo' up' k v.
Proof.
  intros lo lo' up up' hl hu k v; destruct k; simpl; try (intro h; exact h).
  - intros [v1 [v2 [e [h1 h2]]]].
    exists v1, v2. split; [exact e |]. split; [apply hu; exact h1 |].
    intros B he. apply hu. exact (h2 B he).
  - intros h a ha B he.
    destruct (h a (hl _ _ ha) B he) as [y [h1 h2]].
    exists y. split; [exact h1 | apply hu; exact h2].
  - exact (WUp_mono lo lo' up up' hl hu A F v).
Qed.

Lemma LoK_UpK : forall (lo up : Tree -> Tree -> Prop),
  (forall T v, lo T v -> up T v) ->
  forall k v, LoK lo up k v -> UpK lo up k v.
Proof.
  intros lo up hlu k v; destruct k; simpl; try (intro h; exact h).
  - intros [v1 [v2 [e [h1 [B [he h2]]]]]].
    exists v1, v2. split; [exact e |]. split; [apply hlu; exact h1 |].
    intros B' he'. rewrite <- (evalsTo_det _ _ _ _ he he'). apply hlu. exact h2.
  - intros h a ha B he.
    destruct (h a (hlu _ _ ha)) as [B' [y [h1 [h2 h3]]]].
    exists y. split; [exact h2 |].
    rewrite <- (evalsTo_det _ _ _ _ h1 he). apply hlu. exact h3.
  - exact (WLo_WUp lo up hlu A F v).
  - intros _. exact I.
Qed.

Lemma B_step : forall n,
  (forall T v, BLo n T v -> BLo (S n) T v) /\ (forall T v, BUp (S n) T v -> BUp n T v).
Proof.
  induction n as [| n IHn].
  - split; [intros T v h; right; exact h | intros T v h; exact (proj2 h)].
  - split; intros T v h.
    + destruct h as [hlo | hex]; [left | right; exact hex].
      exact (LoK_mono _ _ _ _ (proj1 IHn) (proj2 IHn) _ _ hlo).
    + split; [| exact (proj2 h)].
      exact (UpK_mono _ _ _ _ (proj1 IHn) (proj2 IHn) _ _ (proj1 h)).
Qed.

Lemma BLo_le : forall m n, m <= n -> forall T v, BLo m T v -> BLo n T v.
Proof.
  intros m n Hle T v h.
  induction Hle as [| k _ IH]; [exact h | exact (proj1 (B_step k) T v IH)].
Qed.

Lemma BUp_le : forall m n, m <= n -> forall T v, BUp n T v -> BUp m T v.
Proof.
  intros m n Hle T v h.
  induction Hle as [| k _ IH]; [exact h | exact (IH (proj2 (B_step k) T v h))].
Qed.

Lemma bridge : forall n lvl T P,
  TySem lvl T P -> forall v, (BLo n T v -> P v) /\ (P v -> BUp n T v).
Proof.
  induction n as [| n IHn]; intros lvl T P hTy.
  - intro v. split; [exact (exactIn_to_P lvl T v P hTy) | exact (exactOut_of_P lvl T v P hTy)].
  - induction hTy as [P0 hp0 | a b | A fam PA PB hA _ htot hB _
      | A fam PA PB hA _ htot hB _ | j hj | A fam PA PB hA _ htot hB _ | T0 P0 Q0 hT0 IHT0 he].
    + intro v.
      assert (hP0 : TySem lvl P0 (fun x => EvalsTo P0 x tTrue)) by exact (TyPred _ _ P0 hp0).
      rewrite BLo_succ, BUp_succ, (tyKind_pred P0 hp0). simpl.
      split.
      * intros [hlo | hex]; [exact hlo | exact (exactIn_to_P lvl P0 v _ hP0 hex)].
      * intro hv. split; [exact hv | exact (exactOut_of_P lvl P0 v _ hP0 hv)].
    + intro v.
      assert (hEq : TySem lvl (tEq a b) (fun x => x = TLeaf /\ a = b)) by exact (TyEq _ _ a b).
      rewrite BLo_succ, BUp_succ, tyKind_eq. simpl.
      split.
      * intros [hlo | hex]; [exact hlo | exact (exactIn_to_P lvl _ v _ hEq hex)].
      * intro hv. split; [exact hv | exact (exactOut_of_P lvl _ v _ hEq hv)].
    + intro v.
      assert (hSig : TySem lvl (tSigma A fam) (fun x => exists v1 v2, x = TFork v1 v2 /\ PA v1 /\ PB v1 v2))
        by exact (TySigma _ _ A fam PA PB hA htot hB).
      rewrite BLo_succ, BUp_succ, tyKind_sigma. simpl.
      split.
      * intros [[v1 [v2 [e [h1 [B [hf h2]]]]]] | hex].
        -- assert (h1' : PA v1) by exact (proj1 (IHn lvl A PA hA v1) h1).
           exists v1, v2. split; [exact e |]. split; [exact h1' |].
           exact (proj1 (IHn lvl B (PB v1) (hB v1 B h1' hf) v2) h2).
        -- exact (exactIn_to_P lvl _ v _ hSig hex).
      * intro hv. split; [| exact (exactOut_of_P lvl _ v _ hSig hv)].
        destruct hv as [v1 [v2 [e [h1 h2]]]].
        exists v1, v2. split; [exact e |]. split; [exact (proj2 (IHn lvl A PA hA v1) h1) |].
        intros B hf. exact (proj2 (IHn lvl B (PB v1) (hB v1 B h1 hf) v2) h2).
    + intro f.
      assert (hPi : TySem lvl (tPi A fam) (fun g => forall a, PA a -> exists y, EvalsTo g a y /\ PB a y))
        by exact (TyPi _ _ A fam PA PB hA htot hB).
      rewrite BLo_succ, BUp_succ, tyKind_pi. simpl.
      split.
      * intros [hlo | hex].
        -- intros a ha.
           destruct (hlo a (proj2 (IHn lvl A PA hA a) ha)) as [B [y [hB' [hy hlo']]]].
           exists y. split; [exact hy |].
           exact (proj1 (IHn lvl B (PB a) (hB a B ha hB') y) hlo').
        -- exact (exactIn_to_P lvl _ f _ hPi hex).
      * intro hf. split; [| exact (exactOut_of_P lvl _ f _ hPi hf)].
        intros a ha B hev.
        assert (ha' : PA a) by exact (proj1 (IHn lvl A PA hA a) ha).
        destruct (hf a ha') as [y [hy h2]].
        exists y. split; [exact hy |].
        exact (proj2 (IHn lvl B (PB a) (hB a B ha' hev) y) h2).
    + intro v.
      assert (hU : TySem lvl (tUniv j) (IsTyUpto lvl j)) by exact (TyUniv _ _ j hj).
      rewrite BLo_succ, BUp_succ, tyKind_univ. simpl.
      split.
      * intros [hlo | hex].
        -- exact (proj2 (isTyUpto_lt lvl j v hj) hlo).
        -- exact (exactIn_to_P lvl _ v _ hU hex).
      * intro hv. split; [exact (proj1 (isTyUpto_lt lvl j v hj) hv) | exact (exactOut_of_P lvl _ v _ hU hv)].
    + intro v.
      assert (hW : TySem lvl (tW A fam) (WSem PA PB)) by exact (TyW _ _ A fam PA PB hA htot hB).
      rewrite BLo_succ, BUp_succ, tyKind_w. simpl.
      split.
      * intros [hlo | hex].
        -- induction hlo as [v1 v2 B h1 he hftot _ ihW].
           assert (h1' : PA v1) by exact (proj1 (IHn lvl A PA hA v1) h1).
           exact (WSup PA PB v1 v2 h1'
             (fun b hb => hftot b (proj2 (IHn lvl B (PB v1) (hB v1 B h1' he) b) hb))
             (fun b y hb hy => ihW b y (proj2 (IHn lvl B (PB v1) (hB v1 B h1' he) b) hb) hy)).
        -- exact (exactIn_to_P lvl _ v _ hW hex).
      * intro hv. split; [| exact (exactOut_of_P lvl _ v _ hW hv)].
        induction hv as [v1 v2 h1 hftot _ ihW].
        exact (WUpSup _ _ _ _ v1 v2 (proj2 (IHn lvl A PA hA v1) h1)
          (fun B he b hb => hftot b (proj1 (IHn lvl B (PB v1) (hB v1 B h1 he) b) hb))
          (fun B he b y hb hy => ihW b y (proj1 (IHn lvl B (PB v1) (hB v1 B h1 he) b) hb) hy)).
    + intro v. split; intro hv.
      * exact (proj1 (he v) (proj1 (IHT0 v) hv)).
      * exact (proj2 (IHT0 v) (proj2 (he v) hv)).
Qed.

Lemma BLo_BUp : forall n T v, BLo n T v -> BUp n T v.
Proof.
  induction n as [| n IHn]; intros T v h.
  - exact (exactIn_exactOut T v h).
  - destruct h as [hlo | [k [P [hT hv]]]].
    + split; [exact (LoK_UpK _ _ IHn _ _ hlo) |].
      intros k P hT. exact (proj1 (bridge (S n) k T P hT v) (BLo_of_LoK n T v hlo)).
    + exact (proj2 (bridge (S n) k T P hT v) hv).
Qed.

Lemma evalsTo_true_not_stem : forall P v, EvalsTo P v tTrue -> forall c, P <> TStem c.
Proof.
  intros P v H c E. subst P.
  assert (Hstem : EvalsTo (TStem c) v (TFork c v)).
  { unfold EvalsTo, mStart. rewrite reaches_iff_step. exists 0. reflexivity. }
  pose proof (evalsTo_det _ _ _ _ H Hstem) as Heq. discriminate.
Qed.

Lemma BLo_univ_inv : forall n lvl T, BLo (S n) (tUniv lvl) T -> exists P, TySem lvl T P.
Proof.
  intros n lvl T H. rewrite BLo_succ, tyKind_univ in H.
  destruct H as [hlo | hex]; [exact hlo |].
  apply (proj1 (isTyUpto_lt (S lvl) lvl T (nat_lt_succ_self lvl))).
  exact (exactIn_to_P (S lvl) (tUniv lvl) T (IsTyUpto (S lvl) lvl)
    (TyUniv _ _ lvl (nat_lt_succ_self lvl)) hex).
Qed.

Lemma BUp_univ_inv : forall n lvl T, BUp (S n) (tUniv lvl) T -> exists P, TySem lvl T P.
Proof.
  intros n lvl T H. pose proof (BUp_upK n (tUniv lvl) T H) as H1.
  rewrite tyKind_univ in H1. exact H1.
Qed.

Lemma tySem_sigma_of_pointwise : forall lvl A fam PA,
  TySem lvl A PA ->
  (forall a, PA a -> exists B, EvalsTo fam a B) ->
  (forall a B, PA a -> EvalsTo fam a B -> exists Q, TySem lvl B Q) ->
  exists P, TySem lvl (tSigma A fam) P.
Proof.
  intros lvl A fam PA hA htot hB.
  set (PB := fun a y => forall B, EvalsTo fam a B -> ExactIn B y).
  eexists. refine (TySigma _ _ A fam PA PB hA htot _).
  intros a B ha hf. destruct (hB a B ha hf) as [Q hQ].
  refine (TyExt _ _ B Q (PB a) hQ _).
  intro y. split.
  - intros hqy B' hf'. rewrite <- (evalsTo_det _ _ _ _ hf hf'). exists lvl, Q. split; [exact hQ | exact hqy].
  - intro hp. exact (exactIn_to_P lvl B y Q hQ (hp B hf)).
Qed.

Lemma tySem_pi_of_pointwise : forall lvl A fam PA,
  TySem lvl A PA ->
  (forall a, PA a -> exists B, EvalsTo fam a B) ->
  (forall a B, PA a -> EvalsTo fam a B -> exists Q, TySem lvl B Q) ->
  exists P, TySem lvl (tPi A fam) P.
Proof.
  intros lvl A fam PA hA htot hB.
  set (PB := fun a y => forall B, EvalsTo fam a B -> ExactIn B y).
  eexists. refine (TyPi _ _ A fam PA PB hA htot _).
  intros a B ha hf. destruct (hB a B ha hf) as [Q hQ].
  refine (TyExt _ _ B Q (PB a) hQ _).
  intro y. split.
  - intros hqy B' hf'. rewrite <- (evalsTo_det _ _ _ _ hf hf'). exists lvl, Q. split; [exact hQ | exact hqy].
  - intro hp. exact (exactIn_to_P lvl B y Q hQ (hp B hf)).
Qed.

Lemma tySem_w_of_pointwise : forall lvl A fam PA,
  TySem lvl A PA ->
  (forall a, PA a -> exists B, EvalsTo fam a B) ->
  (forall a B, PA a -> EvalsTo fam a B -> exists Q, TySem lvl B Q) ->
  exists P, TySem lvl (tW A fam) P.
Proof.
  intros lvl A fam PA hA htot hB.
  set (PB := fun a y => forall B, EvalsTo fam a B -> ExactIn B y).
  eexists. refine (TyW _ _ A fam PA PB hA htot _).
  intros a B ha hf. destruct (hB a B ha hf) as [Q hQ].
  refine (TyExt _ _ B Q (PB a) hQ _).
  intro y. split.
  - intros hqy B' hf'. rewrite <- (evalsTo_det _ _ _ _ hf hf'). exists lvl, Q. split; [exact hQ | exact hqy].
  - intro hp. exact (exactIn_to_P lvl B y Q hQ (hp B hf)).
Qed.

Lemma tySem_w_inv : forall lvl A fam P,
  TySem lvl (tW A fam) P ->
  exists PA PB, TySem lvl A PA /\
    (forall a, PA a -> exists B, EvalsTo fam a B) /\
    (forall a B, PA a -> EvalsTo fam a B -> TySem lvl B (PB a)) /\
    (forall v, P v <-> WSem PA PB v).
Proof.
  intros lvl A fam P H. remember (tW A fam) as T eqn:HE.
  induction H as [P0 hp0 | a b | A' fam' PA PB _ _ _ _ _
    | A' fam' PA PB _ _ _ _ _ | j' hj' | A' fam' PA PB hA _ htot hB _ | T0 P0 Q0 _ IHT hiff].
  - exfalso. exact ((proj2 (proj2 (proj2 (proj2 hp0)))) (TFork A fam) HE).
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Eq_h_ne_t_W_h HE).
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Sigma_h_ne_t_W_h HE).
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Pi_h_ne_t_W_h HE).
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Univ_h_ne_t_W_h HE).
  - unfold tW in HE. injection HE as HA HF. subst A' fam'.
    exists PA, PB. split; [exact hA | split; [exact htot | split; [exact hB | intro w; split; intro h; exact h]]].
  - destruct (IHT HE) as [PA [PB [hA [htot [hB hp]]]]].
    exists PA, PB. split; [exact hA | split; [exact htot | split; [exact hB |]]].
    intro w. split; intro hw; [exact (proj1 (hp w) (proj2 (hiff w) hw)) | exact (proj1 (hiff w) (proj2 (hp w) hw))].
Qed.

Lemma WSem_to_WLo : forall lvl n A F (PA : Tree -> Prop) (PB : Tree -> Tree -> Prop),
  TySem lvl A PA ->
  (forall a, PA a -> exists B, EvalsTo F a B) ->
  (forall a B, PA a -> EvalsTo F a B -> TySem lvl B (PB a)) ->
  forall v, WSem PA PB v -> WLo (BLo n) (BUp n) A F v.
Proof.
  intros lvl n A F PA PB hA htot hB v hw.
  induction hw as [v1 v2 h1 hftot _ IH].
  destruct (htot v1 h1) as [B he].
  refine (WLoSup _ _ _ _ v1 v2 B (BLo_of_exact n A v1 (ex_intro _ lvl (ex_intro _ PA (conj hA h1)))) he _ _).
  - intros b hb. exact (hftot b (BUp_exact n B b hb lvl (PB v1) (hB v1 B h1 he))).
  - intros b y hb hy. exact (IH b y (BUp_exact n B b hb lvl (PB v1) (hB v1 B h1 he)) hy).
Qed.

Lemma BLo_w_to_WLo : forall n A F v, BLo n (tW A F) v -> WLo (BLo n) (BUp n) A F v.
Proof.
  intros [| n] A F v h.
  - destruct h as [k [P [hTy hv]]].
    destruct (tySem_w_inv k A F P hTy) as [PA [PB [hA [htot [hB hiff]]]]].
    exact (WSem_to_WLo k 0 A F PA PB hA htot hB v (proj1 (hiff v) hv)).
  - rewrite BLo_succ, tyKind_w in h.
    destruct h as [hlo | [k [P [hTy hv]]]].
    + exact (WLo_mono _ _ _ _ (proj1 (B_step n)) (proj2 (B_step n)) A F v hlo).
    + destruct (tySem_w_inv k A F P hTy) as [PA [PB [hA [htot [hB hiff]]]]].
      exact (WSem_to_WLo k (S n) A F PA PB hA htot hB v (proj1 (hiff v) hv)).
Qed.

Lemma WUp_to_WSem : forall lvl n A F (PA : Tree -> Prop) (PB : Tree -> Tree -> Prop),
  TySem lvl A PA ->
  (forall a, PA a -> exists B, EvalsTo F a B) ->
  (forall a B, PA a -> EvalsTo F a B -> TySem lvl B (PB a)) ->
  forall v, WUp (BLo n) (BUp n) A F v -> WSem PA PB v.
Proof.
  intros lvl n A F PA PB hA htot hB v hw.
  induction hw as [v1 v2 h1 hftot _ IH].
  assert (h1' : PA v1) by exact (BUp_exact n A v1 h1 lvl PA hA).
  destruct (htot v1 h1') as [B he].
  refine (WSup PA PB v1 v2 h1' _ _).
  - intros b hb. exact (hftot B he b (BLo_of_exact n B b (ex_intro _ lvl (ex_intro _ (PB v1) (conj (hB v1 B h1' he) hb))))).
  - intros b y hb hy. exact (IH B he b y (BLo_of_exact n B b (ex_intro _ lvl (ex_intro _ (PB v1) (conj (hB v1 B h1' he) hb)))) hy).
Qed.

Lemma WUp_to_BUp_w : forall n A F v, WUp (BLo n) (BUp n) A F v -> BUp n (tW A F) v.
Proof.
  intros n A F v h.
  assert (hex : ExactOut (tW A F) v).
  { intros k P hTy.
    destruct (tySem_w_inv k A F P hTy) as [PA [PB [hA [htot [hB hiff]]]]].
    exact (proj2 (hiff v) (WUp_to_WSem k n A F PA PB hA htot hB v h)). }
  destruct n as [| n]; [exact hex |].
  rewrite BUp_succ, tyKind_w.
  split; [exact (WUp_mono _ _ _ _ (proj1 (B_step n)) (proj2 (B_step n)) A F v h) | exact hex].
Qed.

Lemma tySem_univ_lt : forall lvl j P, TySem lvl (tUniv j) P -> j < lvl.
Proof.
  intros lvl j P H. remember (tUniv j) as T eqn:HE.
  induction H as [P0 hp0 | a b | A fam PA PB _ _ _ _ _
    | A fam PA PB _ _ _ _ _ | j' hj' | A fam PA PB _ _ _ _ _ | T0 P0 Q0 _ IHT _].
  - exfalso. exact ((proj1 (proj2 (proj2 (proj2 hp0)))) (natToTree j) HE).
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Eq_h_ne_t_Univ_h HE).
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Sigma_h_ne_t_Univ_h HE).
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Pi_h_ne_t_Univ_h HE).
  - unfold tUniv in HE. injection HE as Hj. apply natToTree_inj in Hj. subst j'. exact hj'.
  - exfalso. exact (wait_fork_ne _ _ _ _ t_Univ_h_ne_t_W_h (eq_sym HE)).
  - exact (IHT HE).
Qed.
