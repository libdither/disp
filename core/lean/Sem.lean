/-
  Disp Blessed Core (`B`): step-indexed + exact reading of types (Lean 4)
  =======================================================================
  `TySem` (in `Spec.lean`) defines well-formed types at universe level `lvl`.
  `BLo n` ("checked") and `BUp n` ("assumed") extend this to EVERY tree,
  bracketing `TySem` (`bridge`), and collapsing to exact `P` on well-formed
  types (`exact_transfer`) so opaque `A : Type_k` values pass through at any
  fuel level `n`.
-/
import Tree
import KernelTree
import Spec

namespace DispCore

-- ================================================================
-- Properties of `TySem`: cumulativity, uniqueness, exactness
-- ================================================================

theorem isTyUpto_lt : ∀ {k j : Nat} {T : Tree}, j < k →
    (IsTyUpto k j T ↔ ∃ P, TySem j T P) := by
  intro k
  induction k with
  | zero => intro j T h; exact absurd h (Nat.not_lt_zero j)
  | succ k ih =>
    intro j T h
    unfold IsTyUpto
    by_cases he : j = k
    · subst he
      simp only [ite_true]
      rfl
    · simp only [he, ite_false]
      have hlt : j < k := Nat.lt_of_le_of_ne (Nat.le_of_lt_succ h) he
      exact ih hlt

theorem tySemLevel_mono {isTy1 isTy2 : Nat → Tree → Prop} {l1 l2 : Nat}
    (hle : l1 ≤ l2) (his : ∀ j T, j < l1 → (isTy1 j T ↔ isTy2 j T))
    {T : Tree} {P : Tree → Prop} (h : TySemLevel isTy1 l1 T P) :
    TySemLevel isTy2 l2 T P := by
  induction h with
  | pred P hp => exact TySemLevel.pred P hp
  | eq a b => exact TySemLevel.eq a b
  | sigma A fam PA PB _ htot _ ihA ihB => exact TySemLevel.sigma A fam PA PB ihA htot ihB
  | pi A fam PA PB _ htot _ ihA ihB => exact TySemLevel.pi A fam PA PB ihA htot ihB
  | univ j hj =>
    exact TySemLevel.ext (tUniv j) (isTy2 j) (isTy1 j)
      (TySemLevel.univ j (Nat.lt_of_lt_of_le hj hle)) (fun T => (his j T hj).symm)
  | w A fam PA PB _ htot _ ihA ihB => exact TySemLevel.w A fam PA PB ihA htot ihB
  | ext T P Q _ he ih => exact TySemLevel.ext T P Q ih he

theorem tySem_cumul {l1 l2 : Nat} (hle : l1 ≤ l2) {T : Tree} {P : Tree → Prop}
    (h : TySem l1 T P) : TySem l2 T P :=
  tySemLevel_mono hle (fun _ _ hj =>
    (isTyUpto_lt hj).trans (isTyUpto_lt (Nat.lt_of_lt_of_le hj hle)).symm) h

theorem natToTree_inj : ∀ {m n : Nat}, natToTree m = natToTree n → m = n := by
  intro m
  induction m with
  | zero =>
    intro n h
    cases n with
    | zero => rfl
    | succ _ => exact Tree.noConfusion h
  | succ m ih =>
    intro n h
    cases n with
    | zero => exact Tree.noConfusion h
    | succ n =>
      have e : natToTree m = natToTree n := by injection h
      exact congrArg Nat.succ (ih e)

private theorem wait_head_ne {a b : Tree} (h : treeEq a b = false) : a ≠ b :=
  fun e => by rw [(treeEq_eq_true_iff a b).2 e] at h; exact Bool.noConfusion h

theorem t_Eq_h_ne_t_Sigma_h : KernelTree.t_Eq_h    ≠ KernelTree.t_Sigma_h := wait_head_ne (by decide)
theorem t_Eq_h_ne_t_Pi_h    : KernelTree.t_Eq_h    ≠ KernelTree.t_Pi_h    := wait_head_ne (by decide)
theorem t_Eq_h_ne_t_Univ_h  : KernelTree.t_Eq_h    ≠ KernelTree.t_Univ_h  := wait_head_ne (by decide)
theorem t_Eq_h_ne_t_W_h     : KernelTree.t_Eq_h    ≠ KernelTree.t_W_h     := wait_head_ne (by decide)
theorem t_Sigma_h_ne_t_Pi_h   : KernelTree.t_Sigma_h ≠ KernelTree.t_Pi_h   := wait_head_ne (by decide)
theorem t_Sigma_h_ne_t_Univ_h : KernelTree.t_Sigma_h ≠ KernelTree.t_Univ_h := wait_head_ne (by decide)
theorem t_Sigma_h_ne_t_W_h    : KernelTree.t_Sigma_h ≠ KernelTree.t_W_h    := wait_head_ne (by decide)
theorem t_Pi_h_ne_t_Univ_h    : KernelTree.t_Pi_h    ≠ KernelTree.t_Univ_h := wait_head_ne (by decide)
theorem t_Pi_h_ne_t_W_h       : KernelTree.t_Pi_h    ≠ KernelTree.t_W_h    := wait_head_ne (by decide)
theorem t_Univ_h_ne_t_W_h     : KernelTree.t_Univ_h  ≠ KernelTree.t_W_h    := wait_head_ne (by decide)

private theorem wait_fork_ne {h1 h2 d1 d2 : Tree} (hne : h1 ≠ h2)
    (he : Tree.fork (Tree.stem h1) (Tree.fork Tree.leaf d1) =
          Tree.fork (Tree.stem h2) (Tree.fork Tree.leaf d2)) : False := by
  injection he with hL _
  injection hL with hH
  exact hne hH

theorem wSem_imp {PA1 PA2 : Tree → Prop} {PB1 PB2 : Tree → Tree → Prop}
    (hA : ∀ a, PA1 a → PA2 a) (hB : ∀ a b, PA1 a → PB2 a b → PB1 a b) :
    ∀ {v}, WSem PA1 PB1 v → WSem PA2 PB2 v := by
  intro v h
  induction h with
  | sup a f ha htot _ ih =>
    exact WSem.sup a f (hA a ha)
      (fun b hb2 => htot b (hB a b ha hb2))
      (fun b y hb2 hy => ih b y (hB a b ha hb2) hy)

theorem tySemLevel_det {isTy : Nat → Tree → Prop} {lvl : Nat}
    {T : Tree} {P1 : Tree → Prop} (h1 : TySemLevel isTy lvl T P1) :
    ∀ {T2 : Tree} {P2 : Tree → Prop}, T2 = T → TySemLevel isTy lvl T2 P2 → ∀ v, P1 v ↔ P2 v := by
  induction h1 with
  | ext T P Q _ he ih =>
    intro T2 P2 hT h2 v
    exact (he v).symm.trans (ih hT h2 v)
  | pred P hp =>
    intro T2 P2 hT h2
    obtain ⟨hne, hnsig, hnpi, hnu, hnw⟩ := hp
    induction h2 with
    | ext _ _ _ _ he ih => intro v; exact (ih hT v).trans (he v)
    | pred _ _ => subst hT; intro _; exact Iff.rfl
    | eq a b => exact absurd hT.symm (hne (Tree.fork a b))
    | sigma A fam _ _ _ _ _ _ _ => exact absurd hT.symm (hnsig (Tree.fork A fam))
    | pi A fam _ _ _ _ _ _ _ => exact absurd hT.symm (hnpi (Tree.fork A fam))
    | univ j _ => exact absurd hT.symm (hnu (natToTree j))
    | w A fam _ _ _ _ _ _ _ => exact absurd hT.symm (hnw (Tree.fork A fam))
  | eq a b =>
    intro T2 P2 hT h2
    induction h2 with
    | ext _ _ _ _ he ih => intro v; exact (ih hT v).trans (he v)
    | pred _ hp => exact absurd hT (hp.1 (Tree.fork a b))
    | eq a2 b2 => unfold tEq at hT; cases hT; intro _; exact Iff.rfl
    | sigma _ _ _ _ _ _ _ _ _ => exact absurd hT.symm (wait_fork_ne t_Eq_h_ne_t_Sigma_h)
    | pi _ _ _ _ _ _ _ _ _ => exact absurd hT.symm (wait_fork_ne t_Eq_h_ne_t_Pi_h)
    | univ _ _ => exact absurd hT.symm (wait_fork_ne t_Eq_h_ne_t_Univ_h)
    | w _ _ _ _ _ _ _ _ _ => exact absurd hT.symm (wait_fork_ne t_Eq_h_ne_t_W_h)
  | sigma A fam PA PB hA htot hB ihA ihB =>
    intro T2 P2 hT h2
    induction h2 with
    | ext _ _ _ _ he ih => intro v; exact (ih hT v).trans (he v)
    | pred _ hp => exact absurd hT (hp.2.1 (Tree.fork A fam))
    | eq _ _ => exact absurd hT (wait_fork_ne t_Eq_h_ne_t_Sigma_h)
    | pi _ _ _ _ _ _ _ _ _ => exact absurd hT.symm (wait_fork_ne t_Sigma_h_ne_t_Pi_h)
    | univ _ _ => exact absurd hT.symm (wait_fork_ne t_Sigma_h_ne_t_Univ_h)
    | w _ _ _ _ _ _ _ _ _ => exact absurd hT.symm (wait_fork_ne t_Sigma_h_ne_t_W_h)
    | sigma A2 fam2 PA2 PB2 hA2 htot2 hB2 _ _ =>
      unfold tSigma at hT; cases hT
      intro v; constructor
      · rintro ⟨v1, v2, rfl, h1a, h1b⟩
        have h2a : PA2 v1 := (ihA rfl hA2 v1).1 h1a
        obtain ⟨B, hfam⟩ := htot v1 h1a
        exact ⟨v1, v2, rfl, h2a, (ihB v1 B h1a hfam rfl (hB2 v1 B h2a hfam) v2).1 h1b⟩
      · rintro ⟨v1, v2, rfl, h2a, h2b⟩
        have h1a : PA v1 := (ihA rfl hA2 v1).2 h2a
        obtain ⟨B, hfam⟩ := htot v1 h1a
        exact ⟨v1, v2, rfl, h1a, (ihB v1 B h1a hfam rfl (hB2 v1 B h2a hfam) v2).2 h2b⟩
  | pi A fam PA PB hA htot hB ihA ihB =>
    intro T2 P2 hT h2
    induction h2 with
    | ext _ _ _ _ he ih => intro v; exact (ih hT v).trans (he v)
    | pred _ hp => exact absurd hT (hp.2.2.1 (Tree.fork A fam))
    | eq _ _ => exact absurd hT (wait_fork_ne t_Eq_h_ne_t_Pi_h)
    | sigma _ _ _ _ _ _ _ _ _ => exact absurd hT (wait_fork_ne t_Sigma_h_ne_t_Pi_h)
    | univ _ _ => exact absurd hT.symm (wait_fork_ne t_Pi_h_ne_t_Univ_h)
    | w _ _ _ _ _ _ _ _ _ => exact absurd hT.symm (wait_fork_ne t_Pi_h_ne_t_W_h)
    | pi A2 fam2 PA2 PB2 hA2 htot2 hB2 _ _ =>
      unfold tPi at hT; cases hT
      intro f; constructor
      · intro hf a h2a
        have h1a : PA a := (ihA rfl hA2 a).2 h2a
        obtain ⟨y, hy, h1b⟩ := hf a h1a
        obtain ⟨B, hfam⟩ := htot a h1a
        exact ⟨y, hy, (ihB a B h1a hfam rfl (hB2 a B h2a hfam) y).1 h1b⟩
      · intro hf a h1a
        have h2a : PA2 a := (ihA rfl hA2 a).1 h1a
        obtain ⟨y, hy, h2b⟩ := hf a h2a
        obtain ⟨B, hfam⟩ := htot a h1a
        exact ⟨y, hy, (ihB a B h1a hfam rfl (hB2 a B h2a hfam) y).2 h2b⟩
  | univ j hj =>
    intro T2 P2 hT h2
    induction h2 with
    | ext _ _ _ _ he ih => intro v; exact (ih hT v).trans (he v)
    | pred _ hp => exact absurd hT (hp.2.2.2.1 (natToTree j))
    | eq _ _ => exact absurd hT (wait_fork_ne t_Eq_h_ne_t_Univ_h)
    | sigma _ _ _ _ _ _ _ _ _ => exact absurd hT (wait_fork_ne t_Sigma_h_ne_t_Univ_h)
    | pi _ _ _ _ _ _ _ _ _ => exact absurd hT (wait_fork_ne t_Pi_h_ne_t_Univ_h)
    | w _ _ _ _ _ _ _ _ _ => exact absurd hT.symm (wait_fork_ne t_Univ_h_ne_t_W_h)
    | univ j2 hj2 =>
      unfold tUniv at hT
      injection hT with _ hR
      injection hR with _ h2
      have ej := natToTree_inj h2
      subst ej
      intro _; exact Iff.rfl
  | w A fam PA PB hA htot hB ihA ihB =>
    intro T2 P2 hT h2
    induction h2 with
    | ext _ _ _ _ he ih => intro v; exact (ih hT v).trans (he v)
    | pred _ hp => exact absurd hT (hp.2.2.2.2 (Tree.fork A fam))
    | eq _ _ => exact absurd hT (wait_fork_ne t_Eq_h_ne_t_W_h)
    | sigma _ _ _ _ _ _ _ _ _ => exact absurd hT (wait_fork_ne t_Sigma_h_ne_t_W_h)
    | pi _ _ _ _ _ _ _ _ _ => exact absurd hT (wait_fork_ne t_Pi_h_ne_t_W_h)
    | univ _ _ => exact absurd hT (wait_fork_ne t_Univ_h_ne_t_W_h)
    | w A2 fam2 PA2 PB2 hA2 htot2 hB2 _ _ =>
      unfold tW at hT; cases hT
      intro v; constructor
      · exact wSem_imp (fun a h1a => (ihA rfl hA2 a).1 h1a) (fun a b h1a h2b => by
          have h2a := (ihA rfl hA2 a).1 h1a
          obtain ⟨B, hfam⟩ := htot a h1a
          exact (ihB a B h1a hfam rfl (hB2 a B h2a hfam) b).2 h2b)
      · exact wSem_imp (fun a h2a => (ihA rfl hA2 a).2 h2a) (fun a b h2a h1b => by
          have h1a := (ihA rfl hA2 a).2 h2a
          obtain ⟨B, hfam⟩ := htot a h1a
          exact (ihB a B h1a hfam rfl (hB2 a B h2a hfam) b).1 h1b)

theorem tySem_det {l1 l2 : Nat} {T : Tree} {P1 P2 : Tree → Prop}
    (h1 : TySem l1 T P1) (h2 : TySem l2 T P2) : ∀ v, P1 v ↔ P2 v := by
  intro v
  rcases Nat.le_total l1 l2 with hle | hle
  · exact tySemLevel_det (tySem_cumul hle h1) rfl h2 v
  · exact tySemLevel_det h1 rfl (tySem_cumul hle h2) v

-- ================================================================
-- Exact inhabitation & step-indexed `BLo` / `BUp`
-- ================================================================

def ExactIn (T v : Tree) : Prop :=
  ∃ k P, TySem k T P ∧ P v

def ExactOut (T v : Tree) : Prop :=
  ∀ k P, TySem k T P → P v

theorem exactIn_to_P {k : Nat} {T v : Tree} {P : Tree → Prop}
    (hT : TySem k T P) (h : ExactIn T v) : P v := by
  obtain ⟨k', P', hT', hv⟩ := h
  exact (tySem_det hT' hT v).1 hv

theorem exactOut_of_P {k : Nat} {T v : Tree} {P : Tree → Prop}
    (hT : TySem k T P) (hv : P v) : ExactOut T v :=
  fun _ _ hT' => (tySem_det hT hT' v).1 hv

theorem exactIn_exactOut {T v : Tree} (h : ExactIn T v) : ExactOut T v := by
  obtain ⟨k, P, hT, hv⟩ := h
  exact exactOut_of_P hT hv

/-- A type tree classified by its stem tag (non-stems are raw predicates). -/
inductive TyK : Type where
  | pred (P : Tree)
  | eq (a b : Tree)
  | sigma (A F : Tree)
  | pi (A F : Tree)
  | univ (k : Nat)
  | w (A F : Tree)
  | junk

def natOfTree : Tree → Option Nat
  | Tree.leaf => some 0
  | Tree.fork Tree.leaf t =>
    match natOfTree t with
    | some n => some (n + 1)
    | none => none
  | _ => none

theorem natOfTree_natToTree : ∀ n, natOfTree (natToTree n) = some n := by
  intro n
  induction n with
  | zero => rfl
  | succ n ih =>
    show (match natOfTree (natToTree n) with | some m => some (m + 1) | none => none) = some (n + 1)
    rw [ih]

theorem natOfTree_sound : ∀ {t : Tree} {n : Nat}, natOfTree t = some n → t = natToTree n := by
  intro t
  induction t with
  | leaf => intro n h; cases h; rfl
  | stem _ => intro n h; cases h
  | fork l r _ ihr =>
    intro n h
    cases l with
    | leaf =>
      unfold natOfTree at h
      cases h' : natOfTree r with
      | none => rw [h'] at h; cases h
      | some m =>
        rw [h'] at h; cases h; rw [ihr h']; rfl
    | stem _ => cases h
    | fork _ _ => cases h

def tyKind (T : Tree) : TyK :=
  match T with
  | Tree.fork (Tree.stem h) (Tree.fork Tree.leaf p) =>
    if h = KernelTree.t_Eq_h then
      match p with | Tree.fork a b => TyK.eq a b | _ => TyK.junk
    else if h = KernelTree.t_Sigma_h then
      match p with | Tree.fork A F => TyK.sigma A F | _ => TyK.junk
    else if h = KernelTree.t_Pi_h then
      match p with | Tree.fork A F => TyK.pi A F | _ => TyK.junk
    else if h = KernelTree.t_Univ_h then
      match natOfTree p with | some k => TyK.univ k | none => TyK.junk
    else if h = KernelTree.t_W_h then
      match p with | Tree.fork A F => TyK.w A F | _ => TyK.junk
    else TyK.pred T
  | _ => TyK.pred T

theorem tyKind_pred {P : Tree} (hp : IsPredShape P) : tyKind P = TyK.pred P := by
  obtain ⟨hne, hnsig, hnpi, hnu, hnw⟩ := hp
  cases P with
  | leaf => rfl
  | stem _ => rfl
  | fork l r =>
    cases l with
    | leaf => rfl
    | fork _ _ => rfl
    | stem h =>
      cases r with
      | leaf => rfl
      | stem _ => rfl
      | fork rl rr =>
        cases rl with
        | stem _ => rfl
        | fork _ _ => rfl
        | leaf =>
          simp only [tyKind]
          have h1 : h ≠ KernelTree.t_Eq_h    := fun e => hne   rr (e ▸ rfl)
          have h2 : h ≠ KernelTree.t_Sigma_h := fun e => hnsig rr (e ▸ rfl)
          have h3 : h ≠ KernelTree.t_Pi_h    := fun e => hnpi  rr (e ▸ rfl)
          have h4 : h ≠ KernelTree.t_Univ_h  := fun e => hnu   rr (e ▸ rfl)
          have h5 : h ≠ KernelTree.t_W_h     := fun e => hnw   rr (e ▸ rfl)
          simp [h1, h2, h3, h4, h5]

theorem tyKind_eq (a b : Tree) : tyKind (tEq a b) = TyK.eq a b := by
  simp only [tyKind, tEq, ite_true]

theorem tyKind_sigma (A F : Tree) : tyKind (tSigma A F) = TyK.sigma A F := by
  simp only [tyKind, tSigma, t_Eq_h_ne_t_Sigma_h.symm, ite_false, ite_true]

theorem tyKind_pi (A F : Tree) : tyKind (tPi A F) = TyK.pi A F := by
  simp only [tyKind, tPi, t_Eq_h_ne_t_Pi_h.symm, t_Sigma_h_ne_t_Pi_h.symm, ite_false, ite_true]

theorem tyKind_univ (k : Nat) : tyKind (tUniv k) = TyK.univ k := by
  simp only [tyKind, tUniv, t_Eq_h_ne_t_Univ_h.symm, t_Sigma_h_ne_t_Univ_h.symm,
    t_Pi_h_ne_t_Univ_h.symm, ite_false, ite_true, natOfTree_natToTree]

theorem tyKind_w (A F : Tree) : tyKind (tW A F) = TyK.w A F := by
  simp only [tyKind, tW, t_Eq_h_ne_t_W_h.symm, t_Sigma_h_ne_t_W_h.symm,
    t_Pi_h_ne_t_W_h.symm, t_Univ_h_ne_t_W_h.symm, ite_false, ite_true]

inductive WLo (lo up : Tree → Tree → Prop) (A F : Tree) : Tree → Prop where
  | sup : ∀ v1 v2 B, lo A v1 → EvalsTo F v1 B →
      (∀ b, up B b → ∃ y, EvalsTo v2 b y) →
      (∀ b y, up B b → EvalsTo v2 b y → WLo lo up A F y) →
      WLo lo up A F (Tree.fork v1 v2)

inductive WUp (lo up : Tree → Tree → Prop) (A F : Tree) : Tree → Prop where
  | sup : ∀ v1 v2, up A v1 →
      (∀ B, EvalsTo F v1 B → ∀ b, lo B b → ∃ y, EvalsTo v2 b y) →
      (∀ B, EvalsTo F v1 B → ∀ b y, lo B b → EvalsTo v2 b y → WUp lo up A F y) →
      WUp lo up A F (Tree.fork v1 v2)

inductive WStep (lo : Tree → Tree → Prop) (F : Tree) : Tree → Tree → Prop where
  | child {v1 v2 B b y : Tree} :
      EvalsTo F v1 B → lo B b → EvalsTo v2 b y →
      WStep lo F y (Tree.fork v1 v2)

inductive WDesc (lo : Tree → Tree → Prop) (F : Tree) : Tree → Tree → Prop where
  | single {c p : Tree} : WStep lo F c p → WDesc lo F c p
  | snoc {c m p : Tree} : WDesc lo F c m → WStep lo F m p → WDesc lo F c p

theorem WLo_mono {lo lo' up up' : Tree → Tree → Prop}
    (hl : ∀ T v, lo T v → lo' T v) (hu : ∀ T v, up' T v → up T v)
    {A F v : Tree} (h : WLo lo up A F v) : WLo lo' up' A F v := by
  induction h with
  | sup v1 v2 B h1 hB htot _ ih =>
    exact WLo.sup v1 v2 B (hl _ _ h1) hB
      (fun b hb => htot b (hu _ _ hb))
      (fun b y hb hy => ih b y (hu _ _ hb) hy)

theorem WUp_mono {lo lo' up up' : Tree → Tree → Prop}
    (hl : ∀ T v, lo' T v → lo T v) (hu : ∀ T v, up T v → up' T v)
    {A F v : Tree} (h : WUp lo up A F v) : WUp lo' up' A F v := by
  induction h with
  | sup v1 v2 h1 htot _ ih =>
    exact WUp.sup v1 v2 (hu _ _ h1)
      (fun B hB b hb => htot B hB b (hl _ _ hb))
      (fun B hB b y hb hy => ih B hB b y (hl _ _ hb) hy)

theorem WLo_WUp {lo up : Tree → Tree → Prop} (hlu : ∀ T v, lo T v → up T v)
    {A F v : Tree} (h : WLo lo up A F v) : WUp lo up A F v := by
  induction h with
  | sup v1 v2 B h1 hB htot _ ih =>
    refine WUp.sup v1 v2 (hlu _ _ h1) (fun B' hB' b hb => ?_) (fun B' hB' b y hb hy => ?_)
    · have eB : B = B' := evalsTo_det hB hB'; subst eB
      exact htot b (hlu _ _ hb)
    · have eB : B = B' := evalsTo_det hB hB'; subst eB
      exact ih b y (hlu _ _ hb) hy

theorem WStep_mono {lo lo' : Tree → Tree → Prop} (hl : ∀ T v, lo T v → lo' T v)
    {F c p : Tree} (h : WStep lo F c p) : WStep lo' F c p := by
  cases h with
  | child hB hb hy => exact WStep.child hB (hl _ _ hb) hy

theorem WDesc_mono {lo lo' : Tree → Tree → Prop} (hl : ∀ T v, lo T v → lo' T v)
    {F c p : Tree} (h : WDesc lo F c p) : WDesc lo' F c p := by
  induction h with
  | single hs => exact WDesc.single (WStep_mono hl hs)
  | snoc _ hs ih => exact WDesc.snoc ih (WStep_mono hl hs)

theorem WDesc_trans {lo : Tree → Tree → Prop} {F c m p : Tree}
    (h1 : WDesc lo F c m) (h2 : WDesc lo F m p) : WDesc lo F c p := by
  induction h2 with
  | single hs => exact WDesc.snoc h1 hs
  | snoc _ hs ih => exact WDesc.snoc ih hs

theorem wUp_desc_ind {lo up : Tree → Tree → Prop} {A F : Tree} {P : Tree → Prop}
    (step : ∀ a, WUp lo up A F a → (∀ c, WDesc lo F c a → P c) → P a) :
    ∀ a, WUp lo up A F a → P a := by
  suffices ∀ a, WUp lo up A F a → P a ∧ (∀ c, WDesc lo F c a → P c) from
    fun a h => (this a h).1
  intro a ha
  induction ha with
  | sup v1 v2 hv1 htot hch ih =>
    have hdesc : ∀ c, WDesc lo F c (Tree.fork v1 v2) → P c := by
      intro c hd
      cases hd with
      | single hs =>
        cases hs with
        | child hB hb hy => exact (ih _ hB _ _ hb hy).1
      | snoc hcm hs =>
        cases hs with
        | child hB hb hy => exact (ih _ hB _ _ hb hy).2 c hcm
    exact ⟨step _ (WUp.sup v1 v2 hv1 htot hch) hdesc, hdesc⟩

/-- One level of "checked". -/
def LoK (lo up : Tree → Tree → Prop) (k : TyK) (v : Tree) : Prop :=
  match k with
  | TyK.pred P => EvalsTo P v tTrue
  | TyK.eq a b => v = Tree.leaf ∧ a = b
  | TyK.sigma A F => ∃ v1 v2, v = Tree.fork v1 v2 ∧ lo A v1 ∧ ∃ B, EvalsTo F v1 B ∧ lo B v2
  | TyK.pi A F => ∀ a, up A a → ∃ B y, EvalsTo F a B ∧ EvalsTo v a y ∧ lo B y
  | TyK.univ j => ∃ P, TySem j v P
  | TyK.w A F => WLo lo up A F v
  | TyK.junk => False

/-- One level of "assumed". -/
def UpK (lo up : Tree → Tree → Prop) (k : TyK) (v : Tree) : Prop :=
  match k with
  | TyK.pred P => EvalsTo P v tTrue
  | TyK.eq a b => v = Tree.leaf ∧ a = b
  | TyK.sigma A F => ∃ v1 v2, v = Tree.fork v1 v2 ∧ up A v1 ∧ ∀ B, EvalsTo F v1 B → up B v2
  | TyK.pi A F => ∀ a, lo A a → ∀ B, EvalsTo F a B → ∃ y, EvalsTo v a y ∧ up B y
  | TyK.univ j => ∃ P, TySem j v P
  | TyK.w A F => WUp lo up A F v
  | TyK.junk => True

mutual
def BLo : Nat → Tree → Tree → Prop
  | 0, T, v => ExactIn T v
  | n + 1, T, v => LoK (BLo n) (BUp n) (tyKind T) v ∨ ExactIn T v

def BUp : Nat → Tree → Tree → Prop
  | 0, T, v => ExactOut T v
  | n + 1, T, v => UpK (BLo n) (BUp n) (tyKind T) v ∧ ExactOut T v
end

theorem BLo_succ (n : Nat) (T v : Tree) :
    BLo (n + 1) T v = (LoK (BLo n) (BUp n) (tyKind T) v ∨ ExactIn T v) := by
  simp only [BLo]

theorem BUp_succ (n : Nat) (T v : Tree) :
    BUp (n + 1) T v = (UpK (BLo n) (BUp n) (tyKind T) v ∧ ExactOut T v) := by
  simp only [BUp]

theorem BLo_of_LoK {n : Nat} {T v : Tree} (h : LoK (BLo n) (BUp n) (tyKind T) v) :
    BLo (n + 1) T v := by
  rw [BLo_succ]; exact Or.inl h

theorem BLo_of_exact {n : Nat} {T v : Tree} (h : ExactIn T v) : BLo n T v := by
  cases n with
  | zero => exact h
  | succ n => rw [BLo_succ]; exact Or.inr h

theorem BUp_exact {n : Nat} {T v : Tree} (h : BUp n T v) : ExactOut T v := by
  cases n with
  | zero => exact h
  | succ n => rw [BUp_succ] at h; exact h.2

theorem BUp_upK {n : Nat} {T v : Tree} (h : BUp (n + 1) T v) :
    UpK (BLo n) (BUp n) (tyKind T) v := by
  rw [BUp_succ] at h; exact h.1

/-- Exactness transfer: for any well-formed `T : Type_k`, `BUp n T v → BLo m T v` at ALL levels. -/
theorem exact_transfer {k n m : Nat} {T v : Tree} {P : Tree → Prop}
    (hT : TySem k T P) (hup : BUp n T v) : BLo m T v :=
  BLo_of_exact ⟨k, P, hT, BUp_exact hup k P hT⟩

theorem LoK_mono {lo lo' up up' : Tree → Tree → Prop}
    (hl : ∀ T v, lo T v → lo' T v) (hu : ∀ T v, up' T v → up T v)
    (k : TyK) (v : Tree) : LoK lo up k v → LoK lo' up' k v := by
  cases k with
  | sigma A F =>
    rintro ⟨v1, v2, e, h1, B, he, h2⟩
    exact ⟨v1, v2, e, hl _ _ h1, B, he, hl _ _ h2⟩
  | pi A F =>
    intro h a ha
    obtain ⟨B, y, h1, h2, h3⟩ := h a (hu _ _ ha)
    exact ⟨B, y, h1, h2, hl _ _ h3⟩
  | w A F => exact WLo_mono hl hu
  | _ => exact fun h => h

theorem UpK_mono {lo lo' up up' : Tree → Tree → Prop}
    (hl : ∀ T v, lo' T v → lo T v) (hu : ∀ T v, up T v → up' T v)
    (k : TyK) (v : Tree) : UpK lo up k v → UpK lo' up' k v := by
  cases k with
  | sigma A F =>
    rintro ⟨v1, v2, e, h1, h2⟩
    exact ⟨v1, v2, e, hu _ _ h1, fun B he => hu _ _ (h2 B he)⟩
  | pi A F =>
    intro h a ha B he
    obtain ⟨y, h1, h2⟩ := h a (hl _ _ ha) B he
    exact ⟨y, h1, hu _ _ h2⟩
  | w A F => exact WUp_mono hl hu
  | _ => exact fun h => h

theorem LoK_UpK {lo up : Tree → Tree → Prop} (hlu : ∀ T v, lo T v → up T v)
    (k : TyK) (v : Tree) : LoK lo up k v → UpK lo up k v := by
  cases k with
  | sigma A F =>
    rintro ⟨v1, v2, e, h1, B, he, h2⟩
    refine ⟨v1, v2, e, hlu _ _ h1, fun B' he' => ?_⟩
    have hB : B = B' := evalsTo_det he he'
    subst hB
    exact hlu _ _ h2
  | pi A F =>
    intro h a ha B he
    obtain ⟨B', y, h1, h2, h3⟩ := h a (hlu _ _ ha)
    have hB : B' = B := evalsTo_det h1 he
    subst hB
    exact ⟨y, h2, hlu _ _ h3⟩
  | w A F => exact WLo_WUp hlu
  | junk => exact fun _ => True.intro
  | _ => exact fun h => h

theorem B_step (n : Nat) :
    (∀ T v, BLo n T v → BLo (n + 1) T v) ∧ (∀ T v, BUp (n + 1) T v → BUp n T v) := by
  induction n with
  | zero =>
    refine ⟨fun T v h => BLo_of_exact h, fun T v h => BUp_exact h⟩
  | succ n ih =>
    refine ⟨fun T v h => ?_, fun T v h => ?_⟩
    · rw [BLo_succ] at h ⊢
      rcases h with hlo | hex
      · exact Or.inl (LoK_mono ih.1 ih.2 _ _ hlo)
      · exact Or.inr hex
    · rw [BUp_succ] at h ⊢
      exact ⟨UpK_mono ih.1 ih.2 _ _ h.1, h.2⟩

theorem BLo_le {m n : Nat} (h : m ≤ n) (T v : Tree) : BLo m T v → BLo n T v := by
  induction h with
  | refl => exact fun x => x
  | step _ ih => exact fun x => (B_step _).1 T v (ih x)

theorem BUp_le {m n : Nat} (h : m ≤ n) (T v : Tree) : BUp n T v → BUp m T v := by
  induction h with
  | refl => exact fun x => x
  | step _ ih => exact fun x => ih ((B_step _).2 T v x)

/-- `BLo n T ⊆ P ⊆ BUp n T` whenever `TySem lvl T P`. -/
theorem bridge : ∀ (n : Nat) {lvl : Nat} {T : Tree} {P : Tree → Prop},
    TySem lvl T P → ∀ v, (BLo n T v → P v) ∧ (P v → BUp n T v) := by
  intro n
  induction n with
  | zero =>
    intro lvl T P hTy v
    exact ⟨exactIn_to_P hTy, exactOut_of_P hTy⟩
  | succ n ih =>
    intro lvl T P hTy
    induction hTy with
    | ext T P Q _ he ihE =>
      intro v
      exact ⟨fun h => (he v).1 ((ihE v).1 h), fun hv => (ihE v).2 ((he v).2 hv)⟩
    | pred P0 hp =>
      intro v
      have hP0 : TySem lvl P0 _ := TySemLevel.pred P0 hp
      rw [BLo_succ, BUp_succ, tyKind_pred hp]
      refine ⟨fun h => ?_, fun hv => ⟨hv, exactOut_of_P hP0 hv⟩⟩
      rcases h with hlo | hex
      · exact hlo
      · exact exactIn_to_P (P := fun x => EvalsTo P0 x tTrue) hP0 hex
    | eq a b =>
      intro v
      have hEq : TySem lvl (tEq a b) _ := TySemLevel.eq a b
      rw [BLo_succ, BUp_succ, tyKind_eq]
      refine ⟨fun h => ?_, fun hv => ⟨hv, exactOut_of_P hEq hv⟩⟩
      rcases h with hlo | hex
      · exact hlo
      · exact exactIn_to_P hEq hex
    | sigma A fam PA PB hA htot hB _ _ =>
      intro v
      have hSig : TySem lvl (tSigma A fam) _ := TySemLevel.sigma A fam PA PB hA htot hB
      rw [BLo_succ, BUp_succ, tyKind_sigma]
      constructor
      · intro h
        rcases h with hlo | hex
        · obtain ⟨v1, v2, e, h1, B, he, h2⟩ := hlo
          have h1' : PA v1 := (ih hA v1).1 h1
          exact ⟨v1, v2, e, h1', (ih (hB v1 B h1' he) v2).1 h2⟩
        · exact exactIn_to_P hSig hex
      · intro hv
        refine ⟨?_, exactOut_of_P hSig hv⟩
        obtain ⟨v1, v2, e, h1, h2⟩ := hv
        exact ⟨v1, v2, e, (ih hA v1).2 h1, fun B he => (ih (hB v1 B h1 he) v2).2 h2⟩
    | pi A fam PA PB hA htot hB _ _ =>
      intro f
      have hPi : TySem lvl (tPi A fam) _ := TySemLevel.pi A fam PA PB hA htot hB
      rw [BLo_succ, BUp_succ, tyKind_pi]
      constructor
      · intro h
        rcases h with hlo | hex
        · intro a ha
          obtain ⟨B, y, hB', hy, hlo'⟩ := hlo a ((ih hA a).2 ha)
          exact ⟨y, hy, (ih (hB a B ha hB') y).1 hlo'⟩
        · exact exactIn_to_P hPi hex
      · intro hf
        refine ⟨?_, exactOut_of_P hPi hf⟩
        intro a ha B he
        have ha' : PA a := (ih hA a).1 ha
        obtain ⟨y, hy, h2⟩ := hf a ha'
        exact ⟨y, hy, (ih (hB a B ha' he) y).2 h2⟩
    | univ j hj =>
      intro v
      have hU : TySem lvl (tUniv j) (IsTyUpto lvl j) := TySemLevel.univ j hj
      rw [BLo_succ, BUp_succ, tyKind_univ]
      constructor
      · intro h
        rcases h with hlo | hex
        · exact (isTyUpto_lt hj).2 hlo
        · exact exactIn_to_P hU hex
      · intro hv
        exact ⟨(isTyUpto_lt hj).1 hv, exactOut_of_P hU hv⟩
    | w A fam PA PB hA htot hB _ _ =>
      intro v
      have hW : TySem lvl (tW A fam) (WSem PA PB) := TySemLevel.w A fam PA PB hA htot hB
      rw [BLo_succ, BUp_succ, tyKind_w]
      constructor
      · intro h
        rcases h with hlo | hex
        · induction hlo with
          | sup v1 v2 B h1 he hftot _ ihW =>
            have h1' : PA v1 := (ih hA v1).1 h1
            exact WSem.sup v1 v2 h1'
              (fun b hb => hftot b ((ih (hB v1 B h1' he) b).2 hb))
              (fun b y hb hy => ihW b y ((ih (hB v1 B h1' he) b).2 hb) hy)
        · exact exactIn_to_P hW hex
      · intro hv
        refine ⟨?_, exactOut_of_P hW hv⟩
        induction hv with
        | sup v1 v2 h1 hftot _ ihW =>
          exact WUp.sup v1 v2 ((ih hA v1).2 h1)
            (fun B he b hb => hftot b ((ih (hB v1 B h1 he) b).1 hb))
            (fun B he b y hb hy => ihW b y ((ih (hB v1 B h1 he) b).1 hb) hy)

theorem BLo_BUp : ∀ (n : Nat) (T v : Tree), BLo n T v → BUp n T v := by
  intro n
  induction n with
  | zero =>
    intro T v h
    exact exactIn_exactOut h
  | succ n ih =>
    intro T v h
    rw [BLo_succ] at h
    rcases h with hlo | hex
    · rw [BUp_succ]
      refine ⟨LoK_UpK ih _ _ hlo, fun k P hT => ?_⟩
      exact (bridge (n + 1) hT v).1 (BLo_of_LoK hlo)
    · obtain ⟨k, P, hT, hv⟩ := hex
      exact (bridge (n + 1) hT v).2 hv

/-- Constructive non-stem lemma: if `EvalsTo P v tTrue`, then `P` cannot be a stem. -/
theorem evalsTo_true_not_stem {P v : Tree} (h : EvalsTo P v tTrue) : ∀ c, P ≠ Tree.stem c := by
  intro c e
  subst e
  have hstem : EvalsTo (Tree.stem c) v (Tree.fork c v) := by
    unfold EvalsTo mStart
    rw [reaches_iff_step]
    exact ⟨0, rfl⟩
  have eq := evalsTo_det h hstem
  exact Tree.noConfusion eq

/-- Any `BLo (n+1) (tUniv lvl) T` gives a `TySem lvl T P` witness. -/
theorem BLo_univ_inv {n lvl : Nat} {T : Tree} (h : BLo (n + 1) (tUniv lvl) T) :
    ∃ P, TySem lvl T P := by
  rw [BLo_succ, tyKind_univ] at h
  rcases h with hlo | hex
  · exact hlo
  · exact (isTyUpto_lt (Nat.lt_succ_self lvl)).1
      (exactIn_to_P (TySemLevel.univ lvl (Nat.lt_succ_self lvl)) hex)

theorem BUp_univ_inv {n lvl : Nat} {T : Tree} (h : BUp (n + 1) (tUniv lvl) T) :
    ∃ P, TySem lvl T P := by
  have h1 := BUp_upK h
  rw [tyKind_univ] at h1
  exact h1

/-- Constructive `TySem` witness for `tSigma` from `PA` and pointwise `∃ Q, TySem lvl B Q`. -/
theorem tySem_sigma_of_pointwise {lvl : Nat} {A fam : Tree} {PA : Tree → Prop}
    (hA : TySem lvl A PA)
    (htot : ∀ a, PA a → ∃ B, EvalsTo fam a B)
    (hB : ∀ a B, PA a → EvalsTo fam a B → ∃ Q, TySem lvl B Q) :
    ∃ P, TySem lvl (tSigma A fam) P := by
  let PB : Tree → Tree → Prop := fun a y => ∀ B, EvalsTo fam a B → ExactIn B y
  refine ⟨_, TySemLevel.sigma A fam PA PB hA htot (fun a B ha hf => ?_)⟩
  obtain ⟨Q, hQ⟩ := hB a B ha hf
  refine TySemLevel.ext B Q (PB a) hQ (fun y => ⟨fun hqy B' hf' => ?_, fun hp => exactIn_to_P hQ (hp B hf)⟩)
  have e : B = B' := evalsTo_det hf hf'
  subst e
  exact ⟨lvl, Q, hQ, hqy⟩

/-- Constructive `TySem` witness for `tPi` from `PA` and pointwise `∃ Q, TySem lvl B Q`. -/
theorem tySem_pi_of_pointwise {lvl : Nat} {A fam : Tree} {PA : Tree → Prop}
    (hA : TySem lvl A PA)
    (htot : ∀ a, PA a → ∃ B, EvalsTo fam a B)
    (hB : ∀ a B, PA a → EvalsTo fam a B → ∃ Q, TySem lvl B Q) :
    ∃ P, TySem lvl (tPi A fam) P := by
  let PB : Tree → Tree → Prop := fun a y => ∀ B, EvalsTo fam a B → ExactIn B y
  refine ⟨_, TySemLevel.pi A fam PA PB hA htot (fun a B ha hf => ?_)⟩
  obtain ⟨Q, hQ⟩ := hB a B ha hf
  refine TySemLevel.ext B Q (PB a) hQ (fun y => ⟨fun hqy B' hf' => ?_, fun hp => exactIn_to_P hQ (hp B hf)⟩)
  have e : B = B' := evalsTo_det hf hf'
  subst e
  exact ⟨lvl, Q, hQ, hqy⟩

/-- Constructive `TySem` witness for `tW` from `PA` and pointwise `∃ Q, TySem lvl B Q`. -/
theorem tySem_w_of_pointwise {lvl : Nat} {A fam : Tree} {PA : Tree → Prop}
    (hA : TySem lvl A PA)
    (htot : ∀ a, PA a → ∃ B, EvalsTo fam a B)
    (hB : ∀ a B, PA a → EvalsTo fam a B → ∃ Q, TySem lvl B Q) :
    ∃ P, TySem lvl (tW A fam) P := by
  let PB : Tree → Tree → Prop := fun a y => ∀ B, EvalsTo fam a B → ExactIn B y
  refine ⟨_, TySemLevel.w A fam PA PB hA htot (fun a B ha hf => ?_)⟩
  obtain ⟨Q, hQ⟩ := hB a B ha hf
  refine TySemLevel.ext B Q (PB a) hQ (fun y => ⟨fun hqy B' hf' => ?_, fun hp => exactIn_to_P hQ (hp B hf)⟩)
  have e : B = B' := evalsTo_det hf hf'
  subst e
  exact ⟨lvl, Q, hQ, hqy⟩

/-- Inversion: `TySem lvl (tW A fam) P` exposes `PA`, `PB` with `P ↔ WSem PA PB`. -/
theorem tySem_w_inv {lvl : Nat} {A fam : Tree} {P : Tree → Prop}
    (h : TySem lvl (tW A fam) P) :
    ∃ PA PB, TySem lvl A PA ∧
      (∀ a, PA a → ∃ B, EvalsTo fam a B) ∧
      (∀ a B, PA a → EvalsTo fam a B → TySem lvl B (PB a)) ∧
      (∀ v, P v ↔ WSem PA PB v) := by
  generalize he : tW A fam = T at h
  induction h with
  | ext _ _ _ _ hiff ih =>
    obtain ⟨PA, PB, hA, htot, hB, hp⟩ := ih he
    exact ⟨PA, PB, hA, htot, hB, fun v => (hiff v).symm.trans (hp v)⟩
  | pred _ hp => exact absurd he.symm (hp.2.2.2.2 (Tree.fork A fam))
  | eq _ _ => exact absurd he (wait_fork_ne t_Eq_h_ne_t_W_h.symm)
  | sigma _ _ _ _ _ _ _ _ _ => exact absurd he (wait_fork_ne t_Sigma_h_ne_t_W_h.symm)
  | pi _ _ _ _ _ _ _ _ _ => exact absurd he (wait_fork_ne t_Pi_h_ne_t_W_h.symm)
  | univ _ _ => exact absurd he (wait_fork_ne t_Univ_h_ne_t_W_h.symm)
  | w A' fam' PA PB hA htot hB _ _ =>
    unfold tW at he
    cases he
    exact ⟨PA, PB, hA, htot, hB, fun _ => Iff.rfl⟩

theorem WSem_to_WLo {lvl n : Nat} {A F : Tree} {PA : Tree → Prop} {PB : Tree → Tree → Prop}
    (hA : TySem lvl A PA)
    (htot : ∀ a, PA a → ∃ B, EvalsTo F a B)
    (hB : ∀ a B, PA a → EvalsTo F a B → TySem lvl B (PB a)) :
    ∀ {v}, WSem PA PB v → WLo (BLo n) (BUp n) A F v := by
  intro v hw
  induction hw with
  | sup v1 v2 h1 hftot _ ih =>
    obtain ⟨B, he⟩ := htot v1 h1
    exact WLo.sup v1 v2 B (BLo_of_exact ⟨lvl, PA, hA, h1⟩) he
      (fun b hb => hftot b (BUp_exact hb lvl (PB v1) (hB v1 B h1 he)))
      (fun b y hb hy => ih b y (BUp_exact hb lvl (PB v1) (hB v1 B h1 he)) hy)

theorem BLo_w_to_WLo {n : Nat} {A F v : Tree} (h : BLo n (tW A F) v) :
    WLo (BLo n) (BUp n) A F v := by
  cases n with
  | zero =>
    obtain ⟨k, P, hTy, hv⟩ := h
    obtain ⟨PA, PB, hA, htot, hB, hiff⟩ := tySem_w_inv hTy
    exact WSem_to_WLo hA htot hB ((hiff v).1 hv)
  | succ n =>
    rw [BLo_succ, tyKind_w] at h
    rcases h with hlo | ⟨k, P, hTy, hv⟩
    · exact WLo_mono (B_step n).1 (B_step n).2 hlo
    · obtain ⟨PA, PB, hA, htot, hB, hiff⟩ := tySem_w_inv hTy
      exact WSem_to_WLo hA htot hB ((hiff v).1 hv)

theorem WUp_to_WSem {lvl n : Nat} {A F : Tree} {PA : Tree → Prop} {PB : Tree → Tree → Prop}
    (hA : TySem lvl A PA)
    (htot : ∀ a, PA a → ∃ B, EvalsTo F a B)
    (hB : ∀ a B, PA a → EvalsTo F a B → TySem lvl B (PB a)) :
    ∀ {v}, WUp (BLo n) (BUp n) A F v → WSem PA PB v := by
  intro v hw
  induction hw with
  | sup v1 v2 h1 hftot _ ih =>
    have h1' : PA v1 := BUp_exact h1 lvl PA hA
    obtain ⟨B, he⟩ := htot v1 h1'
    exact WSem.sup v1 v2 h1'
      (fun b hb => hftot B he b (BLo_of_exact ⟨lvl, PB v1, hB v1 B h1' he, hb⟩))
      (fun b y hb hy => ih B he b y (BLo_of_exact ⟨lvl, PB v1, hB v1 B h1' he, hb⟩) hy)

theorem WUp_to_BUp_w {n : Nat} {A F v : Tree} (h : WUp (BLo n) (BUp n) A F v) :
    BUp n (tW A F) v := by
  have hex : ExactOut (tW A F) v := by
    intro k P hTy
    obtain ⟨PA, PB, hA, htot, hB, hiff⟩ := tySem_w_inv hTy
    exact (hiff v).2 (WUp_to_WSem hA htot hB h)
  cases n with
  | zero => exact hex
  | succ n =>
    rw [BUp_succ, tyKind_w]
    exact ⟨WUp_mono (B_step n).1 (B_step n).2 h, hex⟩

/-- Inversion: `tUniv k` has NO `TySem k` proof (blocks Girard's paradox `Type_k : Type_k`). -/
theorem tySem_univ_lt : ∀ {lvl j : Nat} {P : Tree → Prop},
    TySem lvl (tUniv j) P → j < lvl := by
  intro lvl j P h
  generalize he : tUniv j = T at h
  induction h with
  | ext _ _ _ _ _ ih => exact ih he
  | pred _ hp => exact absurd he.symm (hp.2.2.2.1 (natToTree j))
  | eq _ _ => exact absurd he (wait_fork_ne t_Eq_h_ne_t_Univ_h.symm)
  | sigma _ _ _ _ _ _ _ _ _ => exact absurd he (wait_fork_ne t_Sigma_h_ne_t_Univ_h.symm)
  | pi _ _ _ _ _ _ _ _ _ => exact absurd he (wait_fork_ne t_Pi_h_ne_t_Univ_h.symm)
  | w _ _ _ _ _ _ _ _ _ => exact absurd he (wait_fork_ne t_Univ_h_ne_t_W_h)
  | univ j' hj' =>
    unfold tUniv at he
    injection he with _ hR
    injection hR with _ h2
    have ej := natToTree_inj h2
    subst ej
    exact hj'

end DispCore
