/- Step-indexed bounds for callable effect types. -/
import Tree
import KernelTree
import Spec

namespace DispCore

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

theorem wSem_imp {PA1 PA2 : Tree → Prop} {PB1 PB2 : Tree → Tree → Prop}
    (hA : ∀ a, PA1 a → PA2 a) (hB : ∀ a b, PA1 a → PB2 a b → PB1 a b) :
    ∀ {v}, WSem PA1 PB1 v → WSem PA2 PB2 v := by
  intro v h
  induction h with
  | sup a f ha htot _ ih =>
    exact WSem.sup a f (hA a ha)
      (fun b hb2 => htot b (hB a b ha hb2))
      (fun b y hb2 hy => ih b y (hB a b ha hb2) hy)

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

/-- One level of "checked". -/
theorem effTyUpto_lt : ∀ {k j : Nat} {T : Tree}, j < k →
    (EffTyUpto k j T ↔ ∃ P, EffTy j T P) := by
  intro k
  induction k with
  | zero => intro j T h; exact absurd h (Nat.not_lt_zero j)
  | succ k ih =>
    intro j T h
    unfold EffTyUpto
    split
    · subst j; rfl
    · exact ih (Nat.lt_of_le_of_ne (Nat.le_of_lt_succ h) (by assumption))

theorem tySemEff_cumul {i j T P} (le : i ≤ j) (h : EffTy i T P) : EffTy j T P := by
  induction h using TySemEff.rec
      (motive_2 := fun r Q _ => EffSem (EffTyUpto j) j r Q)
      (motive_3 := fun op H _ => ∃ H', OpSem (EffTyUpto j) j op H' ∧ (H ↔ H')) with
  | intro term _ ih => exact .intro term ih
  | pure_t hp => exact .pure_t hp
  | eff_t hp => exact .eff_t hp
  | other ht he ho hp => exact .other ht he ho hp
  | op _ hh ht _ ih rest =>
    obtain ⟨_, head, iff⟩ := ih
    exact .op head (fun p => iff.mp (hh p)) ht (fun h => rest (iff.mpr h))
  | op_forall _ tot _ ha hb => exact ⟨_, .op_forall ha tot hb, Iff.rfl⟩
  | op_w _ tot _ ha hb => exact ⟨_, .op_w ha tot hb, Iff.rfl⟩
  | op_univ lt =>
    have lt' := Nat.lt_of_lt_of_le lt le
    exact ⟨_, .op_univ lt', (effTyUpto_lt lt).trans (effTyUpto_lt lt').symm⟩

theorem tySemEff_det {lower lvl T P} (h : TySemEff lower lvl T P) :
    ∀ {P'}, TySemEff lower lvl T P' → ∀ v, P v ↔ P' v := by
  induction h using TySemEff.rec
      (motive_2 := fun r Q _ => ∀ {Q'}, EffSem lower lvl r Q' → (Q ↔ Q'))
      (motive_3 := fun op H _ => ∀ {H'}, OpSem lower lvl op H' → (H ↔ H')) with
  | intro ht _ ih =>
    rintro P' ⟨ht', hv'⟩ v
    constructor
    · intro p; obtain ⟨r, e⟩ := ht v p; exact (ih v r e (hv' v r e)).mp p
    · intro p; obtain ⟨r, e⟩ := ht' v p; exact (ih v r e (hv' v r e)).mpr p
  | pure_t hp =>
    rename_i Q hq
    cases hq with
    | pure_t hq => exact iff_of_true hp hq
    | other ne _ _ _ => exact absurd rfl ne
  | eff_t hp =>
    rename_i Q hq
    cases hq with
    | eff_t hq => exact iff_of_true hp hq
    | other _ ne _ _ => exact absurd rfl ne
  | other ht he ho hp =>
    rename_i Q hq
    cases hq with
    | pure_t _ => exact absurd rfl ht
    | eff_t _ => exact absurd rfl he
    | op => exact absurd ⟨_, _, rfl⟩ ho
    | other _ _ _ hq => exact iff_of_false hp hq
  | op _ hh ht _ ih rest =>
    rename_i Q hq
    cases hq with
    | other _ _ no _ => exact absurd ⟨_, _, rfl⟩ no
    | op head hh' ht' rest' =>
      have iff := ih head
      constructor
      · intro p
        obtain ⟨r, e⟩ := ht p
        exact (rest (hh p) r e (rest' (iff.mp (hh p)) r e)).mp p
      · intro p
        obtain ⟨r, e⟩ := ht' p
        exact (rest (iff.mpr (hh' p)) r e (rest' (hh' p) r e)).mpr p
  | op_univ lt =>
    rename_i Q hq
    generalize e : tTyInUniv _ _ = op at hq
    cases hq with
    | op_forall | op_w => cases e
    | op_univ _ =>
      have ex := (Tree.fork.inj (Tree.fork.inj e).2).2
      have e := natToTree_inj (Tree.fork.inj (Tree.fork.inj e).2).1
      cases e
      cases ex
      rfl
  | op_forall _ tot _ ha hb =>
    rename_i Q hq
    cases hq with
    | op_forall ha' _ hb' =>
      have dom := ha ha'
      constructor
      · intro hf a a'
        have h := (dom a).mpr a'
        obtain ⟨B, e⟩ := tot a h
        obtain ⟨y, hy, q⟩ := hf a h
        exact ⟨y, hy, (hb a B h e (hb' a B a' e) y).mp q⟩
      · intro hf a h
        have a' := (dom a).mp h
        obtain ⟨B, e⟩ := tot a h
        obtain ⟨y, hy, q⟩ := hf a a'
        exact ⟨y, hy, (hb a B h e (hb' a B a' e) y).mpr q⟩
  | op_w _ tot _ ha hb =>
    rename_i Q hq
    cases hq with
    | op_w ha' _ hb' =>
      have dom := ha ha'
      constructor
      · apply wSem_imp (fun a => (dom a).mp)
        intro a b h
        obtain ⟨B, e⟩ := tot a h
        exact (hb a B h e (hb' a B ((dom a).mp h) e) b).mpr
      · apply wSem_imp (fun a => (dom a).mpr)
        intro a b h
        have a' := (dom a).mpr h
        obtain ⟨B, e⟩ := tot a a'
        exact (hb a B a' e (hb' a B h e) b).mp

theorem tySemEff_bool {T} (h : ∀ v r, EvalsTo T v r → r = tTrue ∨ r = tFalse) :
    EffTy 0 T (fun v => EvalsTo T v tTrue) := by
  refine .intro (fun _ e => ⟨_, e⟩) ?_
  intro v r e
  rcases h v r e with rfl | rfl
  · exact .pure_t e
  · exact .other (by intro e; cases e) (by intro e; cases e)
      (by rintro ⟨_, _, e⟩; cases e) (fun p => Tree.noConfusion (evalsTo_det e p))

namespace Effects

abbrev Rel := Tree → Tree → Prop
abbrev Ternary := Tree → Tree → Tree → Prop

-- Only the domain/codomain variance changes between the two bounds.
inductive EffK (pi w : Ternary) : Tree → Prop where
  | pure_t : EffK pi w tTrue
  | eff_t : EffK pi w (tEffPure tTrue)
  | forall_ {A F f k r} : pi A F f → EvalsTo k tTrue r → EffK pi w r →
      EffK pi w (tEffOp (tTyForall A F f) k)
  | in_univ {j X k r} : (∃ P, EffTy j X P) → EvalsTo k tTrue r → EffK pi w r →
      EffK pi w (tEffOp (tTyInUniv j X) k)
  | in_w {A B x k r} : w A B x → EvalsTo k tTrue r → EffK pi w r →
      EffK pi w (tEffOp (tTyInW A B x) k)

def PiLo (lo up : Rel) (A F f : Tree) :=
  ∀ a, up A a → ∃ B y, EvalsTo F a B ∧ EvalsTo f a y ∧ lo B y

def PiUp (lo up : Rel) (A F f : Tree) :=
  ∀ a, lo A a → ∀ B, EvalsTo F a B → ∃ y, EvalsTo f a y ∧ up B y

abbrev EffLoK (lo up : Rel) := EffK (PiLo lo up) (WLo lo up)
abbrev EffUpK (lo up : Rel) := EffK (PiUp lo up) (WUp lo up)

def ExactIn (T v : Tree) := ∃ k P, EffTy k T P ∧ P v
def ExactOut (T v : Tree) := ∀ k P, EffTy k T P → P v

mutual
def BLo : Nat → Rel
  | 0 => ExactIn
  | n + 1 => fun T v => (∃ r, EvalsTo T v r ∧ EffLoK (BLo n) (BUp n) r) ∨ ExactIn T v
def BUp : Nat → Rel
  | 0 => ExactOut
  | n + 1 => fun T v => (∃ r, EvalsTo T v r ∧ EffUpK (BLo n) (BUp n) r) ∧ ExactOut T v
end

theorem EffK.map {pi w pi' w' : Ternary} {r}
    (p : ∀ A F f, pi A F f → pi' A F f) (q : ∀ A B x, w A B x → w' A B x)
    (h : EffK pi w r) : EffK pi' w' r := by
  induction h with
  | pure_t => exact .pure_t
  | eff_t => exact .eff_t
  | forall_ hp e _ ih => exact .forall_ (p _ _ _ hp) e ih
  | in_univ hu e _ ih => exact .in_univ hu e ih
  | in_w hw e _ ih => exact .in_w (q _ _ _ hw) e ih

theorem effLo_mono {lo up lo' up' : Rel} (hl : ∀ T v, lo T v → lo' T v)
    (hu : ∀ T v, up' T v → up T v) {r} : EffLoK lo up r → EffLoK lo' up' r := by
  refine EffK.map (fun _ _ _ pi a ha => ?_) (fun _ _ _ => WLo_mono hl hu)
  obtain ⟨B, y, e, h, t⟩ := pi a (hu _ _ ha)
  exact ⟨B, y, e, h, hl _ _ t⟩

theorem effUp_mono {lo up lo' up' : Rel} (hl : ∀ T v, lo T v → lo' T v)
    (hu : ∀ T v, up' T v → up T v) {r} : EffUpK lo' up' r → EffUpK lo up r := by
  refine EffK.map (fun _ _ _ pi a ha B e => ?_) (fun _ _ _ => WUp_mono hl hu)
  obtain ⟨y, h, t⟩ := pi a (hl _ _ ha) B e
  exact ⟨y, h, hu _ _ t⟩

theorem effLo_up {lo up : Rel} (hlu : ∀ T v, lo T v → up T v) {r} :
    EffLoK lo up r → EffUpK lo up r := by
  refine EffK.map (fun _ _ _ pi a ha B e => ?_) (fun _ _ _ => WLo_WUp hlu)
  obtain ⟨B', y, e', h, t⟩ := pi a (hlu _ _ ha)
  cases evalsTo_det e' e
  exact ⟨y, h, hlu _ _ t⟩

theorem exactIn_out {T v} (h : ExactIn T v) : ExactOut T v := by
  obtain ⟨i, P, h, p⟩ := h
  intro j Q g
  rcases Nat.le_total i j with le | le
  · exact (tySemEff_det (tySemEff_cumul le h) g v).mp p
  · exact (tySemEff_det h (tySemEff_cumul le g) v).mp p

theorem exact_transfer {n m k T P v} (h : EffTy k T P) (hv : BUp n T v) : BLo m T v := by
  have up : ExactOut T v := by cases n with
    | zero => exact hv
    | succ n => exact hv.2
  have e : ExactIn T v := ⟨_, _, h, up k P h⟩
  cases m with
  | zero => exact e
  | succ => exact Or.inr e

private theorem step (n) :
    (∀ T v, BLo n T v → BLo (n+1) T v) ∧ (∀ T v, BUp (n+1) T v → BUp n T v) := by
  induction n with
  | zero => exact ⟨fun _ _ e => .inr e, fun _ _ e => e.2⟩
  | succ n ih =>
    constructor
    · rintro T v (⟨r, e, h⟩ | ex)
      · exact .inl ⟨r, e, effLo_mono ih.1 ih.2 h⟩
      · exact .inr ex
    · rintro T v ⟨⟨r, e, h⟩, ex⟩
      exact ⟨⟨r, e, effUp_mono ih.1 ih.2 h⟩, ex⟩

theorem BLo_le {m n} (le : m ≤ n) (T v) : BLo m T v → BLo n T v := by
  induction le with
  | refl => exact id
  | step _ ih => exact fun h => (step _).1 T v (ih h)

theorem BUp_le {m n} (le : m ≤ n) (T v) : BUp n T v → BUp m T v := by
  induction le with
  | refl => exact id
  | step _ ih => exact fun h => ih ((step _).2 T v h)

abbrev Brackets (lo up : Rel) :=
  ∀ {lvl T P}, EffTy lvl T P → ∀ v, (lo T v → P v) ∧ (P v → up T v)

theorem univ_inv {pi w j X k} (h : EffK pi w (tEffOp (tTyInUniv j X) k)) :
    (∃ P, EffTy j X P) ∧ ∃ r, EvalsTo k tTrue r ∧ EffK pi w r := by
  generalize he : tEffOp (tTyInUniv j X) k = z at h
  cases h with
  | in_univ ht e rest =>
    obtain ⟨e1, e2⟩ := Tree.fork.inj he
    obtain ⟨e3, e4⟩ := Tree.fork.inj (Tree.fork.inj (Tree.fork.inj e1).2).2
    cases natToTree_inj e3
    cases e4
    cases e2
    exact ⟨ht, _, e, rest⟩
  | _ => cases he

def ValidEff (lvl : Nat) (r : Tree) := ∃ P, EffSem (EffTyUpto lvl) lvl r P

theorem BUp_exact {n T v} (h : BUp n T v) : ExactOut T v :=
  BUp_le (Nat.zero_le n) T v h

theorem BLo_of_exact {n T v} (h : ExactIn T v) : BLo n T v :=
  BLo_le (Nat.zero_le n) T v h

-- Upper and lower approximations agree on an interpreted effect. In a
-- negative position use the domain's interpretation to move between them.
theorem eff_bridge {lvl r P} (n : Nat) (sem : EffSem (EffTyUpto lvl) lvl r P) :
    (EffUpK (BLo n) (BUp n) r → P) ∧ (P → EffLoK (BLo n) (BUp n) r) := by
  induction sem using EffSem.rec
      (motive_1 := fun _ _ _ => True) (motive_3 := fun _ _ _ => True) with
  | pure_t hp => exact ⟨fun _ => hp, fun _ => .pure_t⟩
  | eff_t hp => exact ⟨fun _ => hp, fun _ => .eff_t⟩
  | other ht he ho hp =>
    refine ⟨?_, fun h => absurd h hp⟩
    intro h
    cases h with
    | pure_t => exact absurd rfl ht
    | eff_t => exact absurd rfl he
    | _ => exact absurd ⟨_, _, rfl⟩ ho
  | op head hh ht guard _ ih =>
    constructor
    · intro h
      cases head with
      | op_forall ha tot hb =>
        cases h with
        | forall_ app e tail =>
          refine (ih ?_ _ e).1 tail
          intro a p
          obtain ⟨B, ef⟩ := tot a p
          obtain ⟨y, ey, up⟩ := app a (BLo_of_exact ⟨_, _, ha, p⟩) B ef
          exact ⟨y, ey, BUp_exact up _ _ (hb a B p ef)⟩
      | op_univ lt =>
        obtain ⟨t, r, e, tail⟩ := univ_inv h
        exact (ih ((effTyUpto_lt lt).mpr t) r e).1 tail
      | op_w ha tot hb =>
        cases h with
        | in_w hw e tail =>
          refine (ih ?_ _ e).1 tail
          clear hh guard ih
          induction hw with
          | sup a f up total _ kids =>
            have h := BUp_exact up _ _ ha
            obtain ⟨B, ef⟩ := tot a h
            have pos := hb a B h ef
            exact .sup a f h (fun b p => total B ef b (BLo_of_exact ⟨_, _, pos, p⟩))
              (fun b y p ey => kids B ef b y (BLo_of_exact ⟨_, _, pos, p⟩) ey)
    · intro p
      obtain ⟨r, e⟩ := ht p
      have tail := (ih (hh p) r e).2 p
      have headOk := hh p
      clear hh ih
      cases head with
      | op_forall ha tot hb =>
        refine .forall_ ?_ e tail
        intro a up
        have h := BUp_exact up _ _ ha
        obtain ⟨B, ef⟩ := tot a h
        obtain ⟨y, ey, hy⟩ := headOk a h
        exact ⟨B, y, ef, ey, BLo_of_exact ⟨_, _, hb a B h ef, hy⟩⟩
      | op_univ lt => exact .in_univ ((effTyUpto_lt lt).mp headOk) e tail
      | op_w ha tot hb =>
        refine .in_w ?_ e tail
        clear guard
        induction headOk with
        | sup a f h total _ kids =>
          obtain ⟨B, ef⟩ := tot a h
          have pos := hb a B h ef
          exact .sup a f B (BLo_of_exact ⟨_, _, ha, h⟩) ef
            (fun b up => total b (BUp_exact up _ _ pos))
            (fun b y up ey => kids b y (BUp_exact up _ _ pos) ey)
  | _ => trivial

theorem sem_effLoK {lvl r P} (n : Nat) (sem : EffSem (EffTyUpto lvl) lvl r P) :
    P → EffLoK (BLo n) (BUp n) r := (eff_bridge n sem).2

-- StepHyp can learn a typing from an individual computation, including
-- either side of a successful and_then, without assuming it returned true.
theorem BUp_of_effUpK {n T v r} (e : EvalsTo T v r) (h : EffUpK (BLo n) (BUp n) r) :
    BUp (n+1) T v := by
  refine ⟨⟨_, e, h⟩, ?_⟩
  rintro lvl P ⟨_, sem⟩
  exact (eff_bridge n (sem v r e)).1 h

theorem exactIn_effLoK (n : Nat) {T v} (h : ExactIn T v) :
    ∃ r, EvalsTo T v r ∧ EffLoK (BLo n) (BUp n) r := by
  obtain ⟨lvl, P, ⟨ht, hs⟩, p⟩ := h
  obtain ⟨r, e⟩ := ht v p
  exact ⟨r, e, sem_effLoK n (hs v r e) p⟩

theorem BLo_effLoK {n T v} (h : BLo (n+1) T v) :
    ∃ r, EvalsTo T v r ∧ EffLoK (BLo n) (BUp n) r :=
  h.elim id (exactIn_effLoK n)

theorem BLo_BUp (n) : ∀ T v, BLo n T v → BUp n T v := by
  induction n with
  | zero => exact fun _ _ => exactIn_out
  | succ n ih =>
    intro T v h
    obtain ⟨r, e, ok⟩ := BLo_effLoK h
    exact BUp_of_effUpK e (effLo_up ih ok)

theorem bridge (n) : Brackets (BLo n) (BUp n) := by
  intro lvl T P ty v
  exact ⟨fun h => BUp_exact (BLo_BUp n T v h) _ _ ty,
    fun h => BLo_BUp n T v (BLo_of_exact ⟨_, _, ty, h⟩)⟩

theorem BUp_of_success {lvl T v r P} (e : EvalsTo T v r)
    (sem : EffSem (EffTyUpto lvl) lvl r P) (p : P) (n : Nat) : BUp n T v :=
  BUp_le (Nat.le_succ n) _ _ (BLo_BUp (n+1) _ _ (.inl ⟨_, e, sem_effLoK n sem p⟩))

end Effects

end DispCore
