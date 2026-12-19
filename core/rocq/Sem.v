(*
  Disp Blessed Core (`B`): step-indexed + exact reading of types (Rocq 9)
  =======================================================================
  100% constructive mirror of `core/lean/Sem.lean` (zero axioms).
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

Scheme TyEff_ind' := Induction for TySemEff Sort Prop
with EffSem_ind' := Induction for EffSem Sort Prop
with OpSem_ind' := Induction for OpSem Sort Prop.

Lemma effTyUpto_lt : forall k j T, j < k ->
  (EffTyUpto k j T <-> exists P, EffTy j T P).
Proof.
  induction k as [|k IH]; intros j T lt.
  - inversion lt.
  - simpl. destruct (Nat.eqb j k) eqn:E.
    + apply nat_eqb_eq in E. subst j. split; intro h; exact h.
    + apply nat_eqb_neq in E.
      apply IH. exact (nat_lt_of_le_of_ne j k (nat_le_of_lt_succ j k lt) E).
Qed.

Lemma tySemEff_cumul {i j} (le : i <= j) : forall T P, EffTy i T P -> EffTy j T P.
Proof.
  refine (TyEff_ind' (EffTyUpto i) i (fun T P _ => EffTy j T P)
    (fun r P _ => EffSem (EffTyUpto j) j r P)
    (fun op H _ => exists H', OpSem (EffTyUpto j) j op H' /\ (H <-> H')) _ _ _ _ _ _ _ _).
  - intros T P term _ valid. exact (TyEff _ _ _ _ term valid).
  - intros P h. exact (pure_t _ _ P h).
  - intros P h. exact (eff_t _ _ P h).
  - intros r P ht he ho hp. exact (other _ _ _ _ ht he ho hp).
  - intros op k H P _ [H' [head iff]] hh ht _ rest.
    exact (step_op _ _ _ _ _ _ head (fun p => proj1 iff (hh p)) ht (fun h => rest (proj2 iff h))).
  - intros A F f PA Q _ ha tot _ hb.
    exists (ForallSem PA Q f). split; [exact (op_forall _ _ A F f PA Q ha tot hb) | reflexivity].
  - intros n X lt. pose proof (nat_le_trans _ _ _ lt le) as lt'.
    exists (EffTyUpto j n X). split; [exact (op_univ _ _ n X lt') |].
    rewrite (effTyUpto_lt _ _ X lt), (effTyUpto_lt _ _ X lt'). reflexivity.
  - intros A F w PA Q _ ha tot _ hb.
    exists (WSem PA Q w). split; [exact (op_w _ _ A F w PA Q ha tot hb) | reflexivity].
Qed.

Lemma tySemEff_det {lower lvl} : forall T P, TySemEff lower lvl T P ->
    forall P', TySemEff lower lvl T P' -> forall v, P v <-> P' v.
Proof.
  refine (TyEff_ind' lower lvl
    (fun T P _ => forall P', TySemEff lower lvl T P' -> forall v, P v <-> P' v)
    (fun r P _ => forall P', EffSem lower lvl r P' -> (P <-> P'))
    (fun op H _ => forall H', OpSem lower lvl op H' -> (H <-> H')) _ _ _ _ _ _ _ _).
  - intros T P ht _ ih P' h v. inversion h as [T0 Q ht' hv']; subst.
    split; intro p.
    + destruct (ht v p) as [r e]. exact (proj1 (ih v r e _ (hv' v r e)) p).
    + destruct (ht' v p) as [r e]. exact (proj2 (ih v r e _ (hv' v r e)) p).
  - intros P hp Q hq. inversion hq; subst; [split; auto | exfalso; auto].
  - intros P hp Q hq. inversion hq; subst; [split; auto | exfalso; auto].
  - intros r P ht he ho hp Q hq. inversion hq; subst.
    + exfalso. exact (ht eq_refl).
    + exfalso. exact (he eq_refl).
    + split; intro h; exfalso; auto.
    + exfalso. apply ho. do 2 eexists. reflexivity.
  - intros op k H P _ ih hh ht _ rest Q hq.
    inversion hq as [| | ? ? _ _ ho |op' k' H' P' head hh' ht' rest']; subst.
    + exfalso. apply ho. exists op, k. reflexivity.
    + pose proof (ih _ head) as iff. split; intro p.
      * destruct (ht p) as [r e].
        exact (proj1 (rest (hh p) r e _ (rest' (proj1 iff (hh p)) r e)) p).
      * destruct (ht' p) as [r e].
        exact (proj2 (rest (proj2 iff (hh' p)) r e _ (rest' (hh' p) r e)) p).
  - intros A F f PA Q _ ha tot _ hb P' hp.
    inversion hp as [A' F' f' PA' Q' ha' t' hb' | | ]; subst.
    pose proof (ha _ ha') as dom. split; intros hf a h.
    + pose proof (proj2 (dom a) h) as p.
      destruct (tot a p) as [B e]. destruct (hf a p) as [y [hy q]].
      exists y. split; [exact hy | exact (proj1 (hb a B p e _ (hb' a B h e) y) q)].
    + pose proof (proj1 (dom a) h) as p.
      destruct (tot a h) as [B e]. destruct (hf a p) as [y [hy q]].
      exists y. split; [exact hy | exact (proj2 (hb a B h e _ (hb' a B p e) y) q)].
  - intros j X lt P' hp. inversion hp; subst.
    match goal with e : natToTree _ = natToTree _ |- _ => apply natToTree_inj in e; subst end.
    reflexivity.
  - intros A F w PA Q _ ha tot _ hb P' hp.
    inversion hp as [| | A' F' w' PA' Q' ha' t' hb']; subst.
    pose proof (ha _ ha') as dom. split.
    + apply (wSem_imp _ _ _ _ (fun a => proj1 (dom a))).
      intros a b h. destruct (tot a h) as [B e].
      exact (proj2 (hb a B h e _ (hb' a B (proj1 (dom a) h) e) b)).
    + apply (wSem_imp _ _ _ _ (fun a => proj2 (dom a))).
      intros a b h. pose proof (proj2 (dom a) h) as p. destruct (tot a p) as [B e].
      exact (proj1 (hb a B p e _ (hb' a B h e) b)).
Qed.

Lemma tySemEff_bool {T} (h : forall v r, EvalsTo T v r -> r = tTrue \/ r = tFalse) :
    EffTy 0 T (fun v => EvalsTo T v tTrue).
Proof.
  refine (TyEff _ _ T (fun v => EvalsTo T v tTrue) (fun v e => ex_intro (EvalsTo T v) tTrue e) _).
  intros v r e. destruct (h v r e) as [->| ->].
  - exact (pure_t _ _ _ e).
  - apply other; [discriminate | discriminate | | ].
    + intros [op [k eq]]. discriminate.
    + intro p. discriminate (evalsTo_det _ _ _ _ e p).
Qed.

Module Effects.
Definition Rel := Tree -> Tree -> Prop.
Definition Ternary := Tree -> Tree -> Tree -> Prop.

(* Only the domain/codomain variance changes between the two bounds. *)
Inductive EffK (pi w : Ternary) : Tree -> Prop :=
  | KTrue : EffK pi w tTrue
  | KEffTrue : EffK pi w (tEffPure tTrue)
  | KForall : forall A F f k r, pi A F f -> EvalsTo k tTrue r -> EffK pi w r ->
      EffK pi w (tEffOp (tTyForall A F f) k)
  | KInUniv : forall j X k r, (exists P, EffTy j X P) -> EvalsTo k tTrue r -> EffK pi w r ->
      EffK pi w (tEffOp (tTyInUniv j X) k)
  | KInW : forall A B x k r, w A B x -> EvalsTo k tTrue r -> EffK pi w r ->
      EffK pi w (tEffOp (tTyInW A B x) k).

Definition PiLo (lo up : Rel) (A F f : Tree) :=
  forall a, up A a -> exists B y, EvalsTo F a B /\ EvalsTo f a y /\ lo B y.
Definition PiUp (lo up : Rel) (A F f : Tree) :=
  forall a, lo A a -> forall B, EvalsTo F a B -> exists y, EvalsTo f a y /\ up B y.
Definition EffLoK (lo up : Rel) := EffK (PiLo lo up) (WLo lo up).
Definition EffUpK (lo up : Rel) := EffK (PiUp lo up) (WUp lo up).

Definition ExactIn (T v : Tree) := exists k P, EffTy k T P /\ P v.
Definition ExactOut (T v : Tree) := forall k P, EffTy k T P -> P v.

Fixpoint BLo (n : nat) : Rel :=
  match n with
  | 0 => ExactIn
  | S m => fun T v => (exists r, EvalsTo T v r /\ EffLoK (BLo m) (BUp m) r) \/ ExactIn T v
  end
with BUp (n : nat) : Rel :=
  match n with
  | 0 => ExactOut
  | S m => fun T v => (exists r, EvalsTo T v r /\ EffUpK (BLo m) (BUp m) r) /\ ExactOut T v
  end.

Lemma EffK_map {pi w pi' w' : Ternary}
    (p : forall A F f, pi A F f -> pi' A F f) (q : forall A B x, w A B x -> w' A B x)
    {r} (h : EffK pi w r) : EffK pi' w' r.
Proof.
  induction h; [constructor | constructor | eapply KForall | eapply KInUniv | eapply KInW]; eauto.
Qed.

Lemma effLo_mono {lo up lo' up' : Rel} (hl : forall T v, lo T v -> lo' T v)
    (hu : forall T v, up' T v -> up T v) {r} : EffLoK lo up r -> EffLoK lo' up' r.
Proof.
  apply EffK_map; [|exact (WLo_mono _ _ _ _ hl hu)].
  intros A F f pi a ha. destruct (pi a (hu _ _ ha)) as [B [y [e [h t]]]].
  exists B, y. split; [exact e | split; [exact h | exact (hl _ _ t)]].
Qed.

Lemma effUp_mono {lo up lo' up' : Rel} (hl : forall T v, lo T v -> lo' T v)
    (hu : forall T v, up' T v -> up T v) {r} : EffUpK lo' up' r -> EffUpK lo up r.
Proof.
  apply EffK_map; [|exact (WUp_mono _ _ _ _ hl hu)].
  intros A F f pi a ha B e. destruct (pi a (hl _ _ ha) B e) as [y [h t]].
  exists y. split; [exact h | exact (hu _ _ t)].
Qed.

Lemma effLo_up {lo up : Rel} (hlu : forall T v, lo T v -> up T v) {r} :
    EffLoK lo up r -> EffUpK lo up r.
Proof.
  apply EffK_map; [|exact (WLo_WUp _ _ hlu)].
  intros A F f pi a ha B e. destruct (pi a (hlu _ _ ha)) as [B' [y [e' [h t]]]].
  rewrite (evalsTo_det _ _ _ _ e' e) in t. exists y. split; [exact h | exact (hlu _ _ t)].
Qed.

Lemma exactIn_out {T v} (h : ExactIn T v) : ExactOut T v.
Proof.
  destruct h as [i [P [h p]]]. intros j Q g. destruct (nat_le_total i j) as [le|le].
  - exact (proj1 (tySemEff_det _ _ (tySemEff_cumul le _ _ h) _ g v) p).
  - exact (proj1 (tySemEff_det _ _ h _ (tySemEff_cumul le _ _ g) v) p).
Qed.

Lemma exact_transfer {n m k T P v} (h : EffTy k T P) (hv : BUp n T v) : BLo m T v.
Proof.
  assert (up : ExactOut T v) by (destruct n; [exact hv | exact (proj2 hv)]).
  assert (e : ExactIn T v) by (exists k, P; split; [exact h | exact (up k P h)]).
  destruct m; [exact e | right; exact e].
Qed.

Lemma step (n : nat) :
    (forall T v, BLo n T v -> BLo (S n) T v) /\ (forall T v, BUp (S n) T v -> BUp n T v).
Proof.
  induction n as [|n [hl hu]].
  - split; intros T v h; [right; exact h | exact (proj2 h)].
  - split.
    + intros T v [[r [e h]] | ex]; [left | right; exact ex].
      exists r. split; [exact e | exact (effLo_mono hl hu h)].
    + intros T v [[r [e h]] ex]. split; [| exact ex].
      exists r. split; [exact e | exact (effUp_mono hl hu h)].
Qed.

Lemma BLo_le {m n} (le : m <= n) (T v : Tree) : BLo m T v -> BLo n T v.
Proof. induction le; intro h; [exact h | exact (proj1 (step _) T v (IHle h))]. Qed.
Lemma BUp_le {m n} (le : m <= n) (T v : Tree) : BUp n T v -> BUp m T v.
Proof. induction le; intro h; [exact h | exact (IHle (proj2 (step _) T v h))]. Qed.

Definition Brackets (lo up : Rel) :=
  forall lvl T P, EffTy lvl T P -> forall v, (lo T v -> P v) /\ (P v -> up T v).

Definition ValidEff (lvl : nat) (r : Tree) := exists P, EffSem (EffTyUpto lvl) lvl r P.

Lemma BUp_exact {n T v} (h : BUp n T v) : ExactOut T v.
Proof. exact (BUp_le (nat_le_0_l n) T v h). Qed.

Lemma BLo_of_exact {n T v} (h : ExactIn T v) : BLo n T v.
Proof. exact (BLo_le (nat_le_0_l n) T v h). Qed.

(* Upper and lower approximations agree on interpreted effects. Use the
   domain's interpretation to switch bounds in negative positions. *)
Lemma eff_bridge {lvl r P} (n : nat) (sem : EffSem (EffTyUpto lvl) lvl r P) :
    (EffUpK (BLo n) (BUp n) r -> P) /\ (P -> EffLoK (BLo n) (BUp n) r).
Proof.
  refine (EffSem_ind' _ _ (fun _ _ _ => True)
    (fun r P _ => (EffUpK (BLo n) (BUp n) r -> P) /\ (P -> EffLoK (BLo n) (BUp n) r))
    (fun _ _ _ => True) _ _ _ _ _ _ _ _ _ _ sem).
  - intros. exact I.
  - intros Q p. split; intro; [exact p | constructor].
  - intros Q p. split; intro; [exact p | constructor].
  - intros u Q ht he ho hp. split.
    + intro h. inversion h; subst; exfalso; [exact (ht eq_refl) | exact (he eq_refl) | | | ];
        apply ho; do 2 eexists; reflexivity.
    + intro p. exact (False_rect _ (hp p)).
  - intros op k H Q head _ hh ht guard ih. split.
    + intro h. destruct head as [A F f PA R ha tot hb | j X lt | A B w PA R ha tot hb].
      * inversion h as [ | | ? ? ? ? s app e tail | | ]; subst.
        refine (proj1 (ih _ s e) tail). intros a p.
        destruct (tot a p) as [T ef].
        assert (lo : BLo n A a) by (apply BLo_of_exact; exists lvl, PA; split; assumption).
        destruct (app a lo T ef) as [y [ey up]].
        exists y. split; [exact ey | exact (BUp_exact up _ _ (hb a T p ef))].
      * inversion h as [ | | | j' ? ? s t e tail | ]; subst.
        match goal with he : natToTree _ = natToTree _ |- _ => apply natToTree_inj in he; subst end.
        exact (proj1 (ih (proj2 (effTyUpto_lt _ _ _ lt) t) s e) tail).
      * inversion h as [ | | | | ? ? ? ? s hw e tail]; subst.
        refine (proj1 (ih _ s e) tail). clear - ha tot hb hw.
        induction hw as [a f up total _ kids].
        pose proof (BUp_exact up _ _ ha) as p.
        destruct (tot a p) as [T ef].
        assert (lo : forall b, R a b -> BLo n T b).
        { intros b q. apply BLo_of_exact. exists lvl, (R a). split; [exact (hb a T p ef) | exact q]. }
        exact (WSup _ _ a f p (fun b q => total T ef b (lo b q))
          (fun b y q ey => kids T ef b y (lo b q) ey)).
    + intro p. destruct (ht p) as [s e]. pose proof (proj2 (ih (hh p) s e) p) as tail.
      pose proof (hh p) as ok. clear hh ih.
      destruct head as [A F f PA R ha tot hb | j X lt | A B w PA R ha tot hb].
      * refine (KForall _ _ _ _ _ k s _ e tail). intros a up.
        pose proof (BUp_exact up _ _ ha) as h.
        destruct (tot a h) as [T ef]. destruct (ok a h) as [y [ey hy]].
        exists T, y. split; [exact ef | split; [exact ey | ]].
        apply BLo_of_exact. exists lvl, (R a). split; [exact (hb a T h ef) | exact hy].
      * exact (KInUniv _ _ j X k s (proj1 (effTyUpto_lt _ _ X lt) ok) e tail).
      * refine (KInW _ _ _ _ _ k s _ e tail).
        clear - ha tot hb ok. induction ok as [a f h total _ kids].
        destruct (tot a h) as [T ef]. pose proof (hb a T h ef) as pos.
        refine (WLoSup _ _ _ _ a f T _ ef _ _).
        -- apply BLo_of_exact. exists lvl, PA. split; assumption.
        -- intros b up. exact (total b (BUp_exact up _ _ pos)).
        -- intros b y up ey. exact (kids b y (BUp_exact up _ _ pos) ey).
  - intros. exact I.
  - intros. exact I.
  - intros. exact I.
Qed.

Lemma sem_effLoK {lvl r P} (n : nat) (sem : EffSem (EffTyUpto lvl) lvl r P) :
    P -> EffLoK (BLo n) (BUp n) r.
Proof. exact (proj2 (eff_bridge n sem)). Qed.

(* An individual computation can supply a typing fact even if it returned
   an operation. A predicate rewrite still requires a literal true. *)
Lemma BUp_of_effUpK {n T v r} (e : EvalsTo T v r) (h : EffUpK (BLo n) (BUp n) r) :
    BUp (S n) T v.
Proof.
  split; [exists r; split; assumption | ].
  intros lvl P ty. inversion ty as [? ? _ sem]; subst.
  exact (proj1 (eff_bridge n (sem v r e)) h).
Qed.

Lemma exactIn_effLoK (n : nat) {T v} (h : ExactIn T v) :
    exists r, EvalsTo T v r /\ EffLoK (BLo n) (BUp n) r.
Proof.
  destruct h as [lvl [P [ty p]]]. inversion ty as [? ? ht hs]; subst.
  destruct (ht v p) as [r e]. exists r. split; [exact e | exact (sem_effLoK n (hs v r e) p)].
Qed.

Lemma BLo_effLoK {n T v} (h : BLo (S n) T v) :
    exists r, EvalsTo T v r /\ EffLoK (BLo n) (BUp n) r.
Proof. destruct h as [ok|ex]; [exact ok | exact (exactIn_effLoK n ex)]. Qed.

Lemma BLo_BUp (n : nat) : forall T v, BLo n T v -> BUp n T v.
Proof.
  induction n as [|n ih]; intros T v h.
  - exact (exactIn_out h).
  - destruct (BLo_effLoK h) as [r [e ok]].
    exact (BUp_of_effUpK e (effLo_up ih ok)).
Qed.

Lemma bridge (n : nat) : Brackets (BLo n) (BUp n).
Proof.
  intros lvl T P ty v. split.
  - intro h. exact (BUp_exact (BLo_BUp n T v h) _ _ ty).
  - intro p. apply BLo_BUp. apply BLo_of_exact. exists lvl, P. split; assumption.
Qed.

Lemma BUp_of_success {lvl T v r P} (e : EvalsTo T v r)
    (sem : EffSem (EffTyUpto lvl) lvl r P) (p : P) (n : nat) : BUp n T v.
Proof.
  apply (BUp_le (le_S _ _ (le_n n))). apply BLo_BUp. left.
  exists r. split; [exact e | exact (sem_effLoK n sem p)].
Qed.

End Effects.
