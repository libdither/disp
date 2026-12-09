(*
  Disp Power-Hierarchy Extension Kernels (`core/power_kernels.disp`): Proofs (Rocq 9)
  ===================================================================================
  Proves EVERY statement of `EXT_SPEC` (`ExtSpec.v`) with ZERO `Admitted` and ZERO
  global axioms (`Closed under the global context` for all 17 theorems).
*)

From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree KernelTree Lift KernelLift Spec Sem Model Sound Proofs ExtSpec.
Import KernelTree KernelLift.

(* ================================================================ *)
(* 1. Exact Disjointness of Extension Type Formers                  *)
(* ================================================================ *)

Theorem extTy_not_pred : forall tag dat, ~ IsPredShape (tExtTy tag dat).
Proof.
  intros tag dat [_ [_ [_ [hnu _]]]].
  exact (hnu (TFork (TStem (natToTree tag)) dat) eq_refl).
Qed.

Theorem extTy_ne_univ : forall tag dat k, tExtTy tag dat <> tUniv k.
Proof.
  intros tag dat k h.
  unfold tExtTy, tUniv in h.
  injection h as hP.
  destruct k as [| k']; simpl in hP; discriminate hP.
Qed.

Lemma extTy_inj : forall t1 t2 d1 d2, tExtTy t1 d1 = tExtTy t2 d2 -> t1 = t2 /\ d1 = d2.
Proof.
  intros t1 t2 d1 d2 h.
  unfold tExtTy in h.
  injection h as hN hD.
  exact (conj (natToTree_inj _ _ hN) hD).
Qed.

Lemma extTy_ne_of_tag : forall t1 t2 d1 d2, t1 <> t2 -> tExtTy t1 d1 <> tExtTy t2 d2.
Proof.
  intros t1 t2 d1 d2 hne h.
  exact (hne (proj1 (extTy_inj _ _ _ _ h))).
Qed.

Lemma extTy_ne_eq : forall tag dat a b, tExtTy tag dat <> tEq a b.
Proof. intros tag dat a b h. unfold tExtTy, tEq in h. discriminate h. Qed.

Lemma extTy_ne_sigma : forall tag dat A F, tExtTy tag dat <> tSigma A F.
Proof. intros tag dat A F h. unfold tExtTy, tSigma in h. discriminate h. Qed.

Lemma extTy_ne_pi : forall tag dat A F, tExtTy tag dat <> tPi A F.
Proof. intros tag dat A F h. unfold tExtTy, tPi in h. discriminate h. Qed.

Lemma extTy_ne_w : forall tag dat A F, tExtTy tag dat <> tW A F.
Proof. intros tag dat A F h. unfold tExtTy, tW in h. discriminate h. Qed.

Lemma tEmpty_isPred : IsPredShape tEmpty.
Proof.
  repeat split; intros p e; discriminate e.
Qed.

Lemma extTy_ne_tEmpty : forall tag dat, tExtTy tag dat <> tEmpty.
Proof.
  intros tag dat h.
  apply (extTy_not_pred tag dat). rewrite h. exact tEmpty_isPred.
Qed.

Lemma extTy_not_tySem : forall tag dat lvl P, TySem lvl (tExtTy tag dat) P -> False.
Proof.
  intros tag dat lvl P h. unfold TySem in h.
  remember (tExtTy tag dat) as T eqn:heq.
  induction h as [P0 hp | a b | A F PA PB _ _ _ _ _ | A F PA PB _ _ _ _ _ | j _ | A F PA PB _ _ _ _ _ | T0 P0 Q0 _ ih _].
  - apply (extTy_not_pred tag dat). rewrite <- heq. exact hp.
  - exact (extTy_ne_eq tag dat a b (eq_sym heq)).
  - exact (extTy_ne_sigma tag dat A F (eq_sym heq)).
  - exact (extTy_ne_pi tag dat A F (eq_sym heq)).
  - exact (extTy_ne_univ tag dat j (eq_sym heq)).
  - exact (extTy_ne_w tag dat A F (eq_sym heq)).
  - exact (ih heq).
Qed.

Lemma extUnivFor_is_extTy : forall U req, ExtUnivFor U req -> exists tag dat, U = tExtTy tag dat.
Proof.
  intros U req h.
  destruct h as [[-> _] | [[A [B [-> _]]] | [[-> _] | [[F [-> _]] |
    [[-> _] | [[-> _] | [[j [-> _]] | [[X [-> _]] |
    [[-> _] | [[-> _] | [[-> _] | [-> _]]]]]]]]]]]].
  - exists 1, TLeaf. reflexivity.
  - exists 0, (TFork A B). reflexivity.
  - exists 3, TLeaf. reflexivity.
  - exists 2, F. reflexivity.
  - exists 4, TLeaf. reflexivity.
  - exists 5, TLeaf. reflexivity.
  - exists 6, (natToTree j). reflexivity.
  - exists 7, X. reflexivity.
  - exists 8, TLeaf. reflexivity.
  - exists 9, TLeaf. reflexivity.
  - exists 10, TLeaf. reflexivity.
  - exists 11, TLeaf. reflexivity.
Qed.

Lemma tyKind_extTy : forall tag dat, tyKind (tExtTy tag dat) = KJunk.
Proof.
  intros tag dat. unfold tyKind, tExtTy.
  rewrite treeEq_Univ_Eq_false, treeEq_Univ_Sigma_false, treeEq_Univ_Pi_false, treeEq_refl.
  reflexivity.
Qed.

Lemma extTy_not_BLo : forall n tag dat v, BLo n (tExtTy tag dat) v -> False.
Proof.
  intros n tag dat v h.
  destruct n as [| n'].
  - destruct h as [lvl [P [hTy _]]]. exact (extTy_not_tySem tag dat lvl P hTy).
  - rewrite BLo_succ in h.
    destruct h as [hlo | [lvl [P [hTy _]]]].
    + rewrite tyKind_extTy in hlo. exact hlo.
    + exact (extTy_not_tySem tag dat lvl P hTy).
Qed.

Lemma H_FULL_never_extTy : forall fl tag dat v pf,
    EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fl) (tExtTy tag dat) v pf tTrue -> False.
Proof.
  intros fl tag dat v pf hev.
  destruct (validStack_lifted_sound valid_H_FULL) as [hC1 [hM [hh1 [hh2 hsound]]]].
  pose proof (eq_sym (check_eff_eval hh1 hh2 hev)) as hchk.
  destruct (eff_engine_sound KernelTree.t_H_FULL hC1 hM hsound (natToTree fl) nil TLeaf
      (TFork (TFork TLeaf (TStem (tExtTy tag dat))) (TFork TLeaf (TStem v))) pf hchk
      (MDone (tExtTy tag dat)) (MDone v) (ESNil _)
      (sim_den (DMDone _ (DConc _ (tExtTy tag dat)))) (sim_den (DMDone _ (DConc _ v))))
    as [T' [v' [hT' [hv' hlo]]]].
  pose proof (mAdvance_det _ _ _ hT' (reaches_done _)) as ->.
  exact (extTy_not_BLo _ _ _ _ hlo).
Qed.

(* ================================================================ *)
(* 2. Stratification Lemmas                                         *)
(* ================================================================ *)

Lemma le_trans_nat : forall a b c, le a b -> le b c -> le a c.
Proof.
  intros a b c h1 h2. induction h2 as [| c' _ ih].
  - exact h1.
  - exact (le_S _ _ ih).
Qed.

Lemma le_S_n_local : forall n m, le (S n) (S m) -> le n m.
Proof.
  intros n m h. inversion h; subst.
  - exact (le_n _).
  - exact (le_trans_nat _ _ _ (le_S _ _ (le_n _)) H0).
Qed.

Lemma not_le_of_lt_nat : forall a b, lt a b -> ~ le b a.
Proof.
  intros a b hlt hle.
  assert (hself : le (S a) a) by exact (le_trans_nat _ _ _ hlt hle).
  clear - hself. induction a as [| a' ih].
  - inversion hself.
  - exact (ih (le_S_n_local _ _ hself)).
Qed.

Ltac bad_tier hreq hle :=
  exfalso;
  pose proof (le_trans_nat _ _ _ hreq hle) as hbad;
  eapply not_le_of_lt_nat; [| exact hbad]; cbn; repeat constructor.

Ltac tag_contra e := exfalso; exact (extTy_ne_of_tag _ _ _ _ ltac:(discriminate) e).

Lemma superSem_no_self : ~ SuperSem tSuperUniv.
Proof.
  intro h. remember tSuperUniv as T eqn:he.
  destruct h.
  - exact (extTy_ne_univ 1 TLeaf k (eq_sym he)).
  - apply (extTy_not_pred 1 TLeaf). subst. exact H.
  - exact (extTy_ne_eq 1 TLeaf a b (eq_sym he)).
  - exact (extTy_ne_sigma 1 TLeaf A _ (eq_sym he)).
  - exact (extTy_ne_pi 1 TLeaf A _ (eq_sym he)).
  - exact (extTy_ne_w 1 TLeaf A _ (eq_sym he)).
  - tag_contra (eq_sym he).
Qed.

Lemma mahloSem_no_self : ~ MahloSem tMahlo.
Proof.
  intro h. remember tMahlo as T eqn:he.
  destruct h.
  - destruct H as [[k ->] | ->].
    + exact (extTy_ne_univ 3 TLeaf k (eq_sym he)).
    + tag_contra (eq_sym he).
  - apply (extTy_not_pred 3 TLeaf). subst. exact H.
  - exact (extTy_ne_eq 3 TLeaf a b (eq_sym he)).
  - exact (extTy_ne_sigma 3 TLeaf A _ (eq_sym he)).
  - exact (extTy_ne_pi 3 TLeaf A _ (eq_sym he)).
  - exact (extTy_ne_w 3 TLeaf A _ (eq_sym he)).
  - tag_contra (eq_sym he).
  - tag_contra (eq_sym he).
Qed.

Lemma pi3Sem_no_self : ~ Pi3Sem tPi3Univ.
Proof.
  intro h. remember tPi3Univ as T eqn:he.
  destruct h.
  - destruct H as [[[k ->] | ->] | ->].
    + exact (extTy_ne_univ 4 TLeaf k (eq_sym he)).
    + tag_contra (eq_sym he).
    + tag_contra (eq_sym he).
  - apply (extTy_not_pred 4 TLeaf). subst. exact H.
  - exact (extTy_ne_eq 4 TLeaf a b (eq_sym he)).
  - exact (extTy_ne_sigma 4 TLeaf A _ (eq_sym he)).
  - exact (extTy_ne_pi 4 TLeaf A _ (eq_sym he)).
  - exact (extTy_ne_w 4 TLeaf A _ (eq_sym he)).
  - tag_contra (eq_sym he).
  - tag_contra (eq_sym he).
Qed.

Lemma ipropSem_no_self : ~ IPropSem tIProp.
Proof.
  intro h. remember tIProp as T eqn:he.
  destruct h.
  - apply (extTy_not_pred 5 TLeaf). subst. exact H.
  - exact (extTy_ne_eq 5 TLeaf a b (eq_sym he)).
  - exact (extTy_ne_sigma 5 TLeaf A _ (eq_sym he)).
  - exact (extTy_ne_pi 5 TLeaf A _ (eq_sym he)).
  - exact (extTy_ne_pi 5 TLeaf _ _ (eq_sym he)).
Qed.

(* ================================================================ *)
(* 3. Unconditional Soundness (`H_SUPER .. H_IMPRED`, 0 Axioms)     *)
(* ================================================================ *)

Lemma ext_inhab_of_extTy : forall tag dat v,
    (tExtTy tag dat = tSuperUniv -> SuperSem v) ->
    (forall A B, tExtTy tag dat = tSubUniv A B -> SubUnivSem A B v) ->
    (tExtTy tag dat = tMahlo -> MahloSem v) ->
    (forall F, tExtTy tag dat = tSubMahlo F -> SubMahloSem F v) ->
    (tExtTy tag dat = tPi3Univ -> Pi3Sem v) ->
    (tExtTy tag dat = tIProp -> IPropSem v) ->
    ExtUncondInhabits (tExtTy tag dat) v.
Proof.
  intros tag dat v h1 h2 h3 h4 h5 h6.
  repeat split.
  - intros lvl P hTy. exfalso. exact (extTy_not_tySem tag dat lvl P hTy).
  - exact h1.
  - exact h2.
  - exact h3.
  - exact h4.
  - exact h5.
  - exact h6.
Qed.

Theorem power_uncond_sound : forall tier fuel T v pf,
    tierLe tier pImpred -> PowerAccepts tier fuel T v pf -> ExtUncondInhabits T v.
Proof.
  intros tier fuel T v pf hle hacc.
  induction hacc.
  - pose proof (check_eff_sound_proved KernelTree.t_H_FULL fuel T v pf valid_H_FULL H) as hs.
    repeat split; [exact hs | ..]; intros; subst; exfalso; exact (H_FULL_never_extTy _ _ _ _ _ H).
  - destruct H1 as [[-> ->] | [[A [B [-> ->]]] | [[-> ->] | [[F [-> ->]] |
      [[-> ->] | [[-> ->] | [[j [-> ->]] | [[X [-> ->]] |
      [[-> ->] | [[-> ->] | [[-> ->] | [-> ->]]]]]]]]]]]].
    + apply ext_inhab_of_extTy; intros; try tag_contra H1; try tag_contra H2. exact (SS_Pred v H0).
    + apply ext_inhab_of_extTy;
        [intro e; tag_contra e
        | intros A' B' e; destruct (extTy_inj _ _ _ _ e) as [_ hd]; injection hd as -> ->; exact (SUS_Pred _ _ v H0)
        | intro e; tag_contra e | intros F0 e; tag_contra e | intro e; tag_contra e | intro e; tag_contra e].
    + apply ext_inhab_of_extTy; intros; try tag_contra H1; try tag_contra H2. exact (MS_Pred v H0).
    + apply ext_inhab_of_extTy;
        [intro e; tag_contra e | intros A0 B0 e; tag_contra e | intro e; tag_contra e
        | intros F' e; destruct (extTy_inj _ _ _ _ e) as [_ ->]; exact (SMS_Pred _ v H0)
        | intro e; tag_contra e | intro e; tag_contra e].
    + apply ext_inhab_of_extTy; intros; try tag_contra H1; try tag_contra H2. exact (P3S_Pred v H0).
    + apply ext_inhab_of_extTy; intros; try tag_contra H1; try tag_contra H2. exact (IPS_Pred v H0).
    + bad_tier H hle.
    + bad_tier H hle.
    + bad_tier H hle.
    + bad_tier H hle.
    + bad_tier H hle.
    + bad_tier H hle.
  - destruct H0 as [[-> ->] | [[A [B [-> ->]]] | [[-> ->] | [[F [-> ->]] |
      [[-> ->] | [[-> ->] | [[j [-> ->]] | [[X [-> ->]] |
      [[-> ->] | [[-> ->] | [[-> ->] | [-> ->]]]]]]]]]]]].
    + apply ext_inhab_of_extTy; intros; try tag_contra H0; try tag_contra H1. exact (SS_Eq a b).
    + apply ext_inhab_of_extTy;
        [intro e; tag_contra e
        | intros A' B' e; destruct (extTy_inj _ _ _ _ e) as [_ hd]; injection hd as -> ->; exact (SUS_Eq _ _ a b)
        | intro e; tag_contra e | intros F0 e; tag_contra e | intro e; tag_contra e | intro e; tag_contra e].
    + apply ext_inhab_of_extTy; intros; try tag_contra H0; try tag_contra H1. exact (MS_Eq a b).
    + apply ext_inhab_of_extTy;
        [intro e; tag_contra e | intros A0 B0 e; tag_contra e | intro e; tag_contra e
        | intros F' e; destruct (extTy_inj _ _ _ _ e) as [_ ->]; exact (SMS_Eq _ a b)
        | intro e; tag_contra e | intro e; tag_contra e].
    + apply ext_inhab_of_extTy; intros; try tag_contra H0; try tag_contra H1. exact (P3S_Eq a b).
    + apply ext_inhab_of_extTy; intros; try tag_contra H0; try tag_contra H1. exact (IPS_Eq a b).
    + bad_tier H hle.
    + bad_tier H hle.
    + bad_tier H hle.
    + bad_tier H hle.
    + bad_tier H hle.
    + bad_tier H hle.
  - destruct (extUnivFor_is_extTy _ _ H0) as [tag [dat ->]].
    destruct IHhacc1 as [_ [a1 [a2 [a3 [a4 [a5 a6]]]]]].
    destruct IHhacc2 as [_ [b1 [b2 [b3 [b4 [b5 b6]]]]]].
    apply ext_inhab_of_extTy.
    + intro h. exact (SS_Pair A B (a1 h) (b1 h)).
    + intros X Y h. exact (SUS_Pair X Y A B (a2 X Y h) (b2 X Y h)).
    + intro h. exact (MS_Pair A B (a3 h) (b3 h)).
    + intros F h. exact (SMS_Pair F A B (a4 F h) (b4 F h)).
    + intro h. exact (P3S_Pair A B (a5 h) (b5 h)).
    + intro h. exact (IPS_Pair A B (a6 h) (b6 h)).
  - destruct (extUnivFor_is_extTy _ _ H0) as [tag [dat ->]].
    destruct IHhacc1 as [_ [a1 [a2 [a3 [a4 [a5 _]]]]]].
    destruct IHhacc2 as [_ [b1 [b2 [b3 [b4 [b5 _]]]]]].
    apply ext_inhab_of_extTy.
    + intro h. exact (SS_Fn A B (a1 h) (b1 h)).
    + intros X Y h. exact (SUS_Fn X Y A B (a2 X Y h) (b2 X Y h)).
    + intro h. exact (MS_Fn A B (a3 h) (b3 h)).
    + intros F h. exact (SMS_Fn F A B (a4 F h) (b4 F h)).
    + intro h. exact (P3S_Fn A B (a5 h) (b5 h)).
    + intro h. destruct H0 as [[e _] | [[a0 [b0 [e _]]] | [[e _] | [[f0 [e _]] |
        [[e _] | [[_ ->] | [[j0 [e _]] | [[x0 [e _]] |
        [[e _] | [[e _] | [[e _] | [e _]]]]]]]]]]]];
      try (exfalso; exact (H1 eq_refl));
      exfalso; rewrite e in h; tag_contra h.
  - destruct (extUnivFor_is_extTy _ _ H0) as [tag [dat ->]].
    destruct IHhacc1 as [_ [a1 [a2 [a3 [a4 [a5 _]]]]]].
    destruct IHhacc2 as [_ [b1 [b2 [b3 [b4 [b5 _]]]]]].
    apply ext_inhab_of_extTy.
    + intro h. exact (SS_W A B (a1 h) (b1 h)).
    + intros X Y h. exact (SUS_W X Y A B (a2 X Y h) (b2 X Y h)).
    + intro h. exact (MS_W A B (a3 h) (b3 h)).
    + intros F h. exact (SMS_W F A B (a4 F h) (b4 F h)).
    + intro h. exact (P3S_W A B (a5 h) (b5 h)).
    + intro h. destruct H0 as [[e _] | [[a0 [b0 [e _]]] | [[e _] | [[f0 [e _]] |
        [[e _] | [[_ ->] | [[j0 [e _]] | [[x0 [e _]] |
        [[e _] | [[e _] | [[e _] | [e _]]]]]]]]]]]];
      try (exfalso; exact (H1 eq_refl));
      exfalso; rewrite e in h; tag_contra h.
  - apply ext_inhab_of_extTy; intros; try tag_contra H0; try tag_contra H1. exact (SS_Univ j).
  - destruct IHhacc1 as [_ [a1 _]]. destruct IHhacc2 as [_ [b1 _]].
    apply ext_inhab_of_extTy; intros; try tag_contra H2; try tag_contra H3.
    exact (SS_SubUniv A B (a1 eq_refl) (b1 eq_refl)).
  - apply ext_inhab_of_extTy;
      [intro e; tag_contra e
      | intros A' B' e; destruct (extTy_inj _ _ _ _ e) as [_ hd]; injection hd as -> ->; exact (SUS_SeedL _ _)
      | intro e; tag_contra e | intros F0 e; tag_contra e | intro e; tag_contra e | intro e; tag_contra e].
  - apply ext_inhab_of_extTy;
      [intro e; tag_contra e
      | intros A' B' e; destruct (extTy_inj _ _ _ _ e) as [_ hd]; injection hd as -> ->; exact (SUS_SeedR _ _)
      | intro e; tag_contra e | intros F0 e; tag_contra e | intro e; tag_contra e | intro e; tag_contra e].
  - apply ext_inhab_of_extTy; intros; try tag_contra H1; try tag_contra H2. exact (MS_Lower X H0).
  - destruct IHhacc1 as [_ [_ [_ [a3 _]]]]. destruct IHhacc2 as [_ [_ [_ [b3 _]]]].
    apply ext_inhab_of_extTy; intros; try tag_contra H2; try tag_contra H3.
    exact (MS_SubUniv A B (a3 eq_refl) (b3 eq_refl)).
  - apply ext_inhab_of_extTy; intros; try tag_contra H1; try tag_contra H2. exact (MS_SubMahlo F).
  - apply ext_inhab_of_extTy;
      [intro e; tag_contra e | intros A0 B0 e; tag_contra e | intro e; tag_contra e
      | intros F' e; destruct (extTy_inj _ _ _ _ e) as [_ ->]; exact (SMS_Lower _ X H0)
      | intro e; tag_contra e | intro e; tag_contra e].
  - destruct IHhacc as [_ [_ [_ [_ [a4 _]]]]].
    apply ext_inhab_of_extTy;
      [intro e; tag_contra e | intros A0 B0 e; tag_contra e | intro e; tag_contra e
      | intros F' e; destruct (extTy_inj _ _ _ _ e) as [_ ->]; exact (SMS_Reflect _ X Y (a4 F' eq_refl) H0)
      | intro e; tag_contra e | intro e; tag_contra e].
  - apply ext_inhab_of_extTy; intros; try tag_contra H1; try tag_contra H2. exact (P3S_Lower X H0).
  - destruct IHhacc1 as [_ [_ [_ [_ [_ [a5 _]]]]]].
    destruct IHhacc2 as [_ [_ [_ [_ [_ [b5 _]]]]]].
    apply ext_inhab_of_extTy; intros; try tag_contra H2; try tag_contra H3.
    exact (P3S_SubUniv A B (a5 eq_refl) (b5 eq_refl)).
  - apply ext_inhab_of_extTy; intros; try tag_contra H1; try tag_contra H2. exact (P3S_SubMahlo F).
  - destruct IHhacc as [_ [_ [_ [_ [_ [_ a6]]]]]].
    apply ext_inhab_of_extTy; intros; try tag_contra H2; try tag_contra H3.
    exact (IPS_Forall A B H0 (a6 eq_refl)).
  - apply ext_inhab_of_extTy; intros; try tag_contra H0; try tag_contra H1. exact IPS_PolyId.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
  - bad_tier H hle.
Qed.

Theorem no_empty_uncond_proved : forall tier fuel v pf,
    tierLe tier pImpred -> ~ PowerAccepts tier fuel tEmpty v pf.
Proof.
  intros tier fuel v pf hle hacc.
  destruct (power_uncond_sound tier fuel tEmpty v pf hle hacc) as [hs _].
  exact (K_eval_false_absurd (hs 0 _ tEmpty_tySem)).
Qed.

Theorem no_self_super_proved : forall tier fuel pf,
    tierLe tier pImpred -> ~ PowerAccepts tier fuel tSuperUniv tSuperUniv pf.
Proof.
  intros tier fuel pf hle hacc.
  destruct (power_uncond_sound tier fuel tSuperUniv tSuperUniv pf hle hacc) as [_ [h1 _]].
  exact (superSem_no_self (h1 eq_refl)).
Qed.

Theorem no_self_mahlo_proved : forall tier fuel pf,
    tierLe tier pImpred -> ~ PowerAccepts tier fuel tMahlo tMahlo pf.
Proof.
  intros tier fuel pf hle hacc.
  destruct (power_uncond_sound tier fuel tMahlo tMahlo pf hle hacc) as [_ [_ [_ [h3 _]]]].
  exact (mahloSem_no_self (h3 eq_refl)).
Qed.

Theorem no_self_pi3_proved : forall tier fuel pf,
    tierLe tier pImpred -> ~ PowerAccepts tier fuel tPi3Univ tPi3Univ pf.
Proof.
  intros tier fuel pf hle hacc.
  destruct (power_uncond_sound tier fuel tPi3Univ tPi3Univ pf hle hacc) as [_ [_ [_ [_ [_ [h5 _]]]]]].
  exact (pi3Sem_no_self (h5 eq_refl)).
Qed.

Theorem no_self_iprop_proved : forall tier fuel pf,
    tierLe tier pImpred -> ~ PowerAccepts tier fuel tIProp tIProp pf.
Proof.
  intros tier fuel pf hle hacc.
  destruct (power_uncond_sound tier fuel tIProp tIProp pf hle hacc) as [_ [_ [_ [_ [_ [_ h6]]]]]].
  exact (ipropSem_no_self (h6 eq_refl)).
Qed.

Theorem no_super_in_type0_proved : forall tier fuel pf,
    tierLe tier pImpred -> ~ PowerAccepts tier fuel (tUniv 0) tSuperUniv pf.
Proof.
  intros tier fuel pf hle hacc.
  destruct (power_uncond_sound tier fuel (tUniv 0) tSuperUniv pf hle hacc) as [hs _].
  assert (hTy : TySem 1 (tUniv 0) (IsTyUpto 1 0)) by exact (TyUniv _ 1 0 (le_n 1)).
  pose proof (hs 1 _ hTy) as h1.
  destruct (proj1 (isTyUpto_lt 1 0 tSuperUniv (le_n 1)) h1) as [P hP].
  exact (extTy_not_tySem 1 TLeaf 0 P hP).
Qed.

(* ================================================================ *)
(* 4. Full 10-Tier Monotonicity & Strict Separation                 *)
(* ================================================================ *)

Theorem power_monotone : forall t1 t2 fuel T v pf,
    tierLe t1 t2 -> PowerAccepts t1 fuel T v pf -> PowerAccepts t2 fuel T v pf.
Proof.
  intros t1 t2 fuel T v pf hle hacc.
  induction hacc.
  - exact (PA_Core _ _ _ _ _ H).
  - exact (PA_UnivPred _ _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 H1).
  - exact (PA_UnivEq _ _ _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_UnivPair _ _ _ _ _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 H1 H2 IHhacc1 IHhacc2).
  - exact (PA_UnivFn _ _ _ _ _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 H1 H2 H3 IHhacc1 IHhacc2).
  - exact (PA_UnivW _ _ _ _ _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 H1 H2 H3 IHhacc1 IHhacc2).
  - exact (PA_SuperUniv _ _ _ _ (le_trans_nat _ _ _ H hle)).
  - exact (PA_SuperSubUniv _ _ _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 H1 IHhacc1 IHhacc2).
  - exact (PA_SubUnivSeedL _ _ _ _ _ (le_trans_nat _ _ _ H hle)).
  - exact (PA_SubUnivSeedR _ _ _ _ _ (le_trans_nat _ _ _ H hle)).
  - exact (PA_MahloLower _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_MahloSubUniv _ _ _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 H1 IHhacc1 IHhacc2).
  - exact (PA_MahloSubMahlo _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 IHhacc).
  - exact (PA_SubMahloLower _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_SubMahloReflect _ _ _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 H1 IHhacc).
  - exact (PA_Pi3Lower _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_Pi3SubUniv _ _ _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 H1 IHhacc1 IHhacc2).
  - exact (PA_Pi3SubMahlo _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 IHhacc).
  - exact (PA_ImpredForall _ _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 H1 IHhacc).
  - exact (PA_ImpredPolyTy _ _ _ (le_trans_nat _ _ _ H hle)).
  - exact (PA_ClassicalLower _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_ClassicalCumul _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_ClassicalLEM _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 IHhacc).
  - exact (PA_TGSeed _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_TGLower _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_TGCumul _ _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 IHhacc).
  - exact (PA_LCMahloLower _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_LCMahloGroth _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 IHhacc).
  - exact (PA_MeasLower _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_MeasGroth _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 IHhacc).
  - exact (PA_WoodinLower _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_WoodinGroth _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 IHhacc).
  - exact (PA_VopenkaLower _ _ _ _ (le_trans_nat _ _ _ H hle) H0).
  - exact (PA_VopenkaGroth _ _ _ _ _ (le_trans_nat _ _ _ H hle) H0 IHhacc).
Qed.

Lemma extOp_inj_tag : forall a b d1 d2 k1 k2, tExtOp a d1 k1 = tExtOp b d2 k2 -> a = b.
Proof.
  intros a b d1 d2 k1 k2 h. unfold tExtOp in h.
  injection h as hN _ _. exact (natToTree_inj _ _ hN).
Qed.

Lemma power_accepts_extOp_ge : forall tier n T v opTag dat k,
    PowerAccepts tier n T v (tExtOp opTag dat k) ->
    (exists tag d, T = tExtTy tag d) ->
    le opTag (tierRank tier).
Proof.
  intros tier n T v opTag dat k hacc [tag [d hT]].
  remember (tExtOp opTag dat k) as pf eqn:hpf.
  destruct hacc;
    try (subst T; exfalso; exact (H_FULL_never_extTy _ _ _ _ _ H));
    rewrite <- (extOp_inj_tag _ _ _ _ _ _ hpf); exact H.
Qed.

Theorem power_strict_sep : forall t1 t2,
    lt (tierRank t1) (tierRank t2) ->
    exists fuel T v pf, PowerAccepts t2 fuel T v pf /\ ~ PowerAccepts t1 fuel T v pf.
Proof.
  intros t1 t2 hlt.
  destruct t2.
  - exfalso. inversion hlt.
  - exists 1, tMahlo, tSuperUniv, (tExtOp 1 (natToTree 16) TLeaf). split.
    + exact (PA_MahloLower pMahlo 0 tSuperUniv TLeaf (le_n _) (or_intror eq_refl)).
    + intro h1. exact (not_le_of_lt_nat _ _ hlt (power_accepts_extOp_ge _ _ _ _ _ _ _ h1 (ex_intro _ 3 (ex_intro _ TLeaf eq_refl)))).
  - exists 1, tPi3Univ, tMahlo, (tExtOp 2 (natToTree 16) TLeaf). split.
    + exact (PA_Pi3Lower pPi3 0 tMahlo TLeaf (le_n _) (or_intror eq_refl)).
    + intro h1. exact (not_le_of_lt_nat _ _ hlt (power_accepts_extOp_ge _ _ _ _ _ _ _ h1 (ex_intro _ 4 (ex_intro _ TLeaf eq_refl)))).
  - exists 1, tIProp, tPolyIdTy, (tExtOp 3 (natToTree 11) TLeaf). split.
    + exact (PA_ImpredPolyTy pImpred 0 TLeaf (le_n _)).
    + intro h1. exact (not_le_of_lt_nat _ _ hlt (power_accepts_extOp_ge _ _ _ _ _ _ _ h1 (ex_intro _ 5 (ex_intro _ TLeaf eq_refl)))).
  - exists 1, (tSetUniv 0), tIProp, (tExtOp 4 (natToTree 16) TLeaf). split.
    + exact (PA_ClassicalLower pClassical 0 0 tIProp TLeaf (le_n _) (or_intror eq_refl)).
    + intro h1. exact (not_le_of_lt_nat _ _ hlt (power_accepts_extOp_ge _ _ _ _ _ _ _ h1 (ex_intro _ 6 (ex_intro _ (natToTree 0) eq_refl)))).
  - exists 1, (tGrothUniv (tSetUniv 0)), (tSetUniv 0), (tExtOp 5 (natToTree 14) TLeaf). split.
    + exact (PA_TGSeed pTG 0 (tSetUniv 0) TLeaf (le_n _) (or_introl (or_intror (ex_intro _ 0 eq_refl)))).
    + intro h1. exact (not_le_of_lt_nat _ _ hlt (power_accepts_extOp_ge _ _ _ _ _ _ _ h1 (ex_intro _ 7 (ex_intro _ (tSetUniv 0) eq_refl)))).
  - exists 1, tBigMahlo, (tSetUniv 0), (tExtOp 6 (natToTree 16) TLeaf). split.
    + exact (PA_LCMahloLower pLCMahlo 0 (tSetUniv 0) TLeaf (le_n _) (or_intror (ex_intro _ 0 eq_refl))).
    + intro h1. exact (not_le_of_lt_nat _ _ hlt (power_accepts_extOp_ge _ _ _ _ _ _ _ h1 (ex_intro _ 8 (ex_intro _ TLeaf eq_refl)))).
  - exists 1, tMeasUniv, tBigMahlo, (tExtOp 7 (natToTree 16) TLeaf). split.
    + exact (PA_MeasLower pMeas 0 tBigMahlo TLeaf (le_n _) (or_intror eq_refl)).
    + intro h1. exact (not_le_of_lt_nat _ _ hlt (power_accepts_extOp_ge _ _ _ _ _ _ _ h1 (ex_intro _ 9 (ex_intro _ TLeaf eq_refl)))).
  - exists 1, tWoodinUniv, tMeasUniv, (tExtOp 8 (natToTree 16) TLeaf). split.
    + exact (PA_WoodinLower pWoodin 0 tMeasUniv TLeaf (le_n _) (or_intror eq_refl)).
    + intro h1. exact (not_le_of_lt_nat _ _ hlt (power_accepts_extOp_ge _ _ _ _ _ _ _ h1 (ex_intro _ 10 (ex_intro _ TLeaf eq_refl)))).
  - exists 1, tVopenkaUniv, tWoodinUniv, (tExtOp 9 (natToTree 16) TLeaf). split.
    + exact (PA_VopenkaLower pVopenka 0 tWoodinUniv TLeaf (le_n _) (or_intror eq_refl)).
    + intro h1. exact (not_le_of_lt_nat _ _ hlt (power_accepts_extOp_ge _ _ _ _ _ _ _ h1 (ex_intro _ 11 (ex_intro _ TLeaf eq_refl)))).
Qed.

(* ================================================================ *)
(* 5. Relative Soundness of Classical & Large-Cardinal Tiers        *)
(* ================================================================ *)

Lemma tFn_unit_empty_ne_lem : forall P,
    tFn (tFn (tFn P tEmpty) tEmpty) P <> tFn tUnit tEmpty.
Proof.
  intros P h. unfold tFn, tPi in h.
  injection h as hDom _. discriminate hDom.
Qed.

Lemma relSound_all : forall tier, RelSound tier.
Proof.
  intro tier. constructor.
  - intros fuel v pf hacc. remember tEmpty as T eqn:hT.
    destruct hacc;
      try (subst T; exact (no_empty_proved KernelTree.t_H_FULL fuel v pf valid_H_FULL H));
      try (destruct (extUnivFor_is_extTy _ _ H0) as [tag [dat hE]]; exact (extTy_ne_tEmpty tag dat (eq_trans (eq_sym hE) hT)));
      try (destruct (extUnivFor_is_extTy _ _ H1) as [tag [dat hE]]; exact (extTy_ne_tEmpty tag dat (eq_trans (eq_sym hE) hT)));
      try discriminate hT;
      exact (extTy_ne_tEmpty _ _ hT).
  - intros fuel f pf hacc. remember (tFn tUnit tEmpty) as T eqn:hT.
    destruct hacc;
      try (subst T; exact (no_unit_to_empty_proved KernelTree.t_H_FULL fuel _ _ valid_H_FULL H));
      try (destruct (extUnivFor_is_extTy _ _ H0) as [tag [dat hE]]; exact (extTy_ne_pi tag dat _ _ (eq_trans (eq_sym hE) hT)));
      try (destruct (extUnivFor_is_extTy _ _ H1) as [tag [dat hE]]; exact (extTy_ne_pi tag dat _ _ (eq_trans (eq_sym hE) hT)));
      try exact (tFn_unit_empty_ne_lem _ hT);
      exact (extTy_ne_pi _ _ _ _ hT).
  - intros fuel v pf hacc. remember (tEq (natToTree 0) (natToTree 1)) as T eqn:hT.
    destruct hacc;
      try (subst T; exact (no_false_eq_proved KernelTree.t_H_FULL fuel v pf valid_H_FULL H));
      try (destruct (extUnivFor_is_extTy _ _ H0) as [tag [dat hE]]; exact (extTy_ne_eq tag dat _ _ (eq_trans (eq_sym hE) hT)));
      try (destruct (extUnivFor_is_extTy _ _ H1) as [tag [dat hE]]; exact (extTy_ne_eq tag dat _ _ (eq_trans (eq_sym hE) hT)));
      try (unfold tFn, tPi, tEq in hT; discriminate hT);
      exact (extTy_ne_eq _ _ _ _ hT).
Qed.

Lemma classical_set_in : forall (M : OmegaInaccModel) fuel T v pf,
    PowerAccepts pClassical fuel T v pf -> forall j, T = tSetUniv j -> SetUnivIn M j v.
Proof.
  intros M fuel T v pf hacc.
  induction hacc; intros j0 hU;
    try (subst T; exfalso; exact (H_FULL_never_extTy _ _ _ _ _ H));
    try (exfalso; exact (extTy_ne_pi 6 (natToTree j0) _ _ (eq_sym hU)));
    try tag_contra hU.
  - subst U. exact (set_pred M j0 v H0).
  - subst U. exact (set_eq M j0 a b).
  - exact (set_pair M j0 A B (IHhacc1 j0 hU) (IHhacc2 j0 hU)).
  - exact (set_fn M j0 A B (IHhacc1 j0 hU) (IHhacc2 j0 hU)).
  - exact (set_w M j0 A B (IHhacc1 j0 hU) (IHhacc2 j0 hU)).
  - destruct (extTy_inj _ _ _ _ hU) as [_ hd]. rewrite <- (natToTree_inj _ _ hd). exact (set_lower M j X H0).
  - destruct (extTy_inj _ _ _ _ hU) as [_ hd]. rewrite <- (natToTree_inj _ _ hd). exact (set_cumul M i j H0).
Qed.

Lemma tg_groth_in : forall (M : TGModel) fuel T v pf,
    PowerAccepts pTG fuel T v pf -> forall X, T = tGrothUniv X -> GrothIn M X v.
Proof.
  intros M fuel T v pf hacc.
  induction hacc; intros X0 hU;
    try (subst T; exfalso; exact (H_FULL_never_extTy _ _ _ _ _ H));
    try (exfalso; exact (extTy_ne_pi 7 X0 _ _ (eq_sym hU)));
    try tag_contra hU.
  - subst U. exact (groth_pred M X0 v H0).
  - subst U. exact (groth_eq M X0 a b).
  - exact (groth_pair M X0 A B (IHhacc1 X0 hU) (IHhacc2 X0 hU)).
  - exact (groth_fn M X0 A B (IHhacc1 X0 hU) (IHhacc2 X0 hU)).
  - exact (groth_w M X0 A B (IHhacc1 X0 hU) (IHhacc2 X0 hU)).
  - destruct (extTy_inj _ _ _ _ hU) as [_ <-]. exact (groth_seed M X H0).
  - destruct (extTy_inj _ _ _ _ hU) as [_ <-]. exact (groth_lower M X v H0).
  - destruct (extTy_inj _ _ _ _ hU) as [_ <-]. exact (groth_cumul M Y v (IHhacc Y eq_refl)).
Qed.

Lemma lc_mahlo_in : forall (M : ClassicalMahloModel) fuel T v pf,
    PowerAccepts pLCMahlo fuel T v pf -> T = tBigMahlo -> BigMahloIn M v.
Proof.
  intros M fuel T v pf hacc.
  induction hacc; intro hU;
    try (subst T; exfalso; exact (H_FULL_never_extTy _ _ _ _ _ H));
    try (exfalso; exact (extTy_ne_pi 8 TLeaf _ _ (eq_sym hU)));
    try tag_contra hU.
  - subst U. exact (bm_pred M v H0).
  - subst U. exact (bm_eq M a b).
  - exact (bm_pair M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (bm_fn M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (bm_w M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (bm_lower M X H0).
  - exact (bm_groth M X (IHhacc eq_refl)).
Qed.

Lemma meas_in : forall (M : MeasurableModel) fuel T v pf,
    PowerAccepts pMeas fuel T v pf -> T = tMeasUniv -> MeasIn M v.
Proof.
  intros M fuel T v pf hacc.
  induction hacc; intro hU;
    try (subst T; exfalso; exact (H_FULL_never_extTy _ _ _ _ _ H));
    try (exfalso; exact (extTy_ne_pi 9 TLeaf _ _ (eq_sym hU)));
    try tag_contra hU.
  - subst U. exact (meas_pred M v H0).
  - subst U. exact (meas_eq M a b).
  - exact (meas_pair M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (meas_fn M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (meas_w M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (meas_lower M X H0).
  - exact (meas_groth M X (IHhacc eq_refl)).
Qed.

Lemma woodin_in : forall (M : WoodinModel) fuel T v pf,
    PowerAccepts pWoodin fuel T v pf -> T = tWoodinUniv -> WoodinIn M v.
Proof.
  intros M fuel T v pf hacc.
  induction hacc; intro hU;
    try (subst T; exfalso; exact (H_FULL_never_extTy _ _ _ _ _ H));
    try (exfalso; exact (extTy_ne_pi 10 TLeaf _ _ (eq_sym hU)));
    try tag_contra hU.
  - subst U. exact (woodin_pred M v H0).
  - subst U. exact (woodin_eq M a b).
  - exact (woodin_pair M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (woodin_fn M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (woodin_w M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (woodin_lower M X H0).
  - exact (woodin_groth M X (IHhacc eq_refl)).
Qed.

Lemma vopenka_in : forall (M : VopenkaModel) fuel T v pf,
    PowerAccepts pVopenka fuel T v pf -> T = tVopenkaUniv -> VopenkaIn M v.
Proof.
  intros M fuel T v pf hacc.
  induction hacc; intro hU;
    try (subst T; exfalso; exact (H_FULL_never_extTy _ _ _ _ _ H));
    try (exfalso; exact (extTy_ne_pi 11 TLeaf _ _ (eq_sym hU)));
    try tag_contra hU.
  - subst U. exact (vopenka_pred M v H0).
  - subst U. exact (vopenka_eq M a b).
  - exact (vopenka_pair M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (vopenka_fn M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (vopenka_w M A B (IHhacc1 hU) (IHhacc2 hU)).
  - exact (vopenka_lower M X H0).
  - exact (vopenka_groth M X (IHhacc eq_refl)).
Qed.

Module ExtProofs : EXT_SPEC.
  Definition ext_not_pred      := extTy_not_pred.
  Definition ext_ne_univ       := extTy_ne_univ.
  Definition sound_uncond      := power_uncond_sound.
  Definition no_empty_uncond   := no_empty_uncond_proved.
  Definition no_self_super     := no_self_super_proved.
  Definition no_self_mahlo     := no_self_mahlo_proved.
  Definition no_self_pi3       := no_self_pi3_proved.
  Definition no_self_iprop     := no_self_iprop_proved.
  Definition no_super_in_type0 := no_super_in_type0_proved.
  Definition monotone          := power_monotone.
  Definition strict_sep        := power_strict_sep.
  Definition sound_classical (M : OmegaInaccModel) :=
    conj (relSound_all pClassical) (fun fuel k pf h => no_self M k (classical_set_in M fuel _ _ pf h k eq_refl)).
  Definition sound_tg (M : TGModel) :=
    conj (relSound_all pTG) (fun fuel X pf h => no_groth_self M X (tg_groth_in M fuel _ _ pf h X eq_refl)).
  Definition sound_lc_mahlo (M : ClassicalMahloModel) :=
    conj (relSound_all pLCMahlo) (fun fuel pf h => no_bm_self M (lc_mahlo_in M fuel _ _ pf h eq_refl)).
  Definition sound_meas (M : MeasurableModel) :=
    conj (relSound_all pMeas) (fun fuel pf h => no_meas_self M (meas_in M fuel _ _ pf h eq_refl)).
  Definition sound_woodin (M : WoodinModel) :=
    conj (relSound_all pWoodin) (fun fuel pf h => no_woodin_self M (woodin_in M fuel _ _ pf h eq_refl)).
  Definition sound_vopenka (M : VopenkaModel) :=
    conj (relSound_all pVopenka) (fun fuel pf h => no_vopenka_self M (vopenka_in M fuel _ _ pf h eq_refl)).
End ExtProofs.

Print Assumptions ExtProofs.sound_uncond.
Print Assumptions ExtProofs.no_empty_uncond.
Print Assumptions ExtProofs.no_self_super.
Print Assumptions ExtProofs.no_self_mahlo.
Print Assumptions ExtProofs.no_self_pi3.
Print Assumptions ExtProofs.no_self_iprop.
Print Assumptions ExtProofs.no_super_in_type0.
Print Assumptions ExtProofs.monotone.
Print Assumptions ExtProofs.strict_sep.
Print Assumptions ExtProofs.sound_classical.
Print Assumptions ExtProofs.sound_tg.
Print Assumptions ExtProofs.sound_lc_mahlo.
Print Assumptions ExtProofs.sound_meas.
Print Assumptions ExtProofs.sound_woodin.
Print Assumptions ExtProofs.sound_vopenka.
