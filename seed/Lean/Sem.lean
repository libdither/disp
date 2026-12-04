/-
  Disp Verified Seed (`T_0`): step-indexed reading of the type codes (Lean 4)
  ==========================================================================
  `TySem` (in `Spec.lean`) only speaks about well-formed type codes. The checker never
  asks whether a code is well formed, so its soundness proof needs a reading that is
  defined for EVERY tree. `BLo n` ("checked at level `n`") and `BUp n` ("assumed at
  level `n`") are that reading, by recursion on a level instead of on the code:

    BLo n T ⊆ P ⊆ BUp n T      whenever `TySem T P`      (`bridge`)

  A `Pi` checked at level `n+1` takes arguments assumed at level `n` and returns results
  checked at level `n`; an assumed `Pi` is the mirror image. Level 0 checks nothing and
  assumes everything.
-/
import Tree
import SeedTree
import Spec

namespace DispSeed

/-- A type code, by its tag. -/
inductive TyK : Type where
  | any | empty | unit | bool | nat | tree
  | eq (a b : Tree)
  | sigma (A F : Tree)
  | pi (A F : Tree)
  | junk

def natOfTree : Tree → Option Nat
  | Tree.leaf => some 0
  | Tree.fork Tree.leaf t =>
    match natOfTree t with
    | some n => some (n + 1)
    | none => none
  | _ => none

def tyKind (T : Tree) : TyK :=
  match T with
  | Tree.fork tag dat =>
    match natOfTree tag with
    | some 0 => TyK.any
    | some 1 => TyK.empty
    | some 2 => TyK.unit
    | some 3 => TyK.bool
    | some 4 => TyK.nat
    | some 5 => TyK.tree
    | some 6 => match dat with
      | Tree.fork a b => TyK.eq a b
      | _ => TyK.junk
    | some 7 => match dat with
      | Tree.fork A F => TyK.sigma A F
      | _ => TyK.junk
    | some 8 => match dat with
      | Tree.fork A F => TyK.pi A F
      | _ => TyK.junk
    | _ => TyK.junk
  | _ => TyK.junk

/-- One level of "checked": components are read through `lo` (checked) and `up` (assumed). -/
def LoK (lo up : Tree → Tree → Prop) (k : TyK) (v : Tree) : Prop :=
  match k with
  | TyK.any => True
  | TyK.empty => False
  | TyK.unit => v = Tree.leaf
  | TyK.bool => v = Tree.leaf ∨ v = Tree.stem Tree.leaf
  | TyK.nat => ∃ n, v = natToTree n
  | TyK.tree => True
  | TyK.eq a b => v = Tree.leaf ∧ a = b
  | TyK.sigma A F => ∃ v1 v2, v = Tree.fork v1 v2 ∧ lo A v1 ∧ ∃ B, EvalsTo F v1 B ∧ lo B v2
  | TyK.pi A F => ∀ a, up A a → ∃ B y, EvalsTo F a B ∧ EvalsTo v a y ∧ lo B y
  | TyK.junk => False

/-- One level of "assumed". -/
def UpK (lo up : Tree → Tree → Prop) (k : TyK) (v : Tree) : Prop :=
  match k with
  | TyK.any => True
  | TyK.empty => False
  | TyK.unit => v = Tree.leaf
  | TyK.bool => v = Tree.leaf ∨ v = Tree.stem Tree.leaf
  | TyK.nat => ∃ n, v = natToTree n
  | TyK.tree => True
  | TyK.eq a b => v = Tree.leaf ∧ a = b
  | TyK.sigma A F => ∃ v1 v2, v = Tree.fork v1 v2 ∧ up A v1 ∧ ∀ B, EvalsTo F v1 B → up B v2
  | TyK.pi A F => ∀ a, lo A a → ∀ B, EvalsTo F a B → ∃ y, EvalsTo v a y ∧ up B y
  | TyK.junk => True

mutual
def BLo : Nat → Tree → Tree → Prop
  | 0, _, _ => False
  | n + 1, T, v => LoK (BLo n) (BUp n) (tyKind T) v
def BUp : Nat → Tree → Tree → Prop
  | 0, _, _ => True
  | n + 1, T, v => UpK (BLo n) (BUp n) (tyKind T) v
end

theorem BLo_succ (n : Nat) (T v : Tree) :
    BLo (n + 1) T v = LoK (BLo n) (BUp n) (tyKind T) v := by
  simp only [BLo]

theorem BUp_succ (n : Nat) (T v : Tree) :
    BUp (n + 1) T v = UpK (BLo n) (BUp n) (tyKind T) v := by
  simp only [BUp]

theorem LoK_mono {lo lo' up up' : Tree → Tree → Prop}
    (hl : ∀ T v, lo T v → lo' T v) (hu : ∀ T v, up' T v → up T v)
    (k : TyK) (v : Tree) : LoK lo up k v → LoK lo' up' k v := by
  cases k with
  | sigma A F =>
    intro h
    obtain ⟨v1, v2, e, h1, B, he, h2⟩ := h
    exact ⟨v1, v2, e, hl _ _ h1, B, he, hl _ _ h2⟩
  | pi A F =>
    intro h a ha
    obtain ⟨B, y, h1, h2, h3⟩ := h a (hu _ _ ha)
    exact ⟨B, y, h1, h2, hl _ _ h3⟩
  | _ => exact fun h => h

theorem UpK_mono {lo lo' up up' : Tree → Tree → Prop}
    (hl : ∀ T v, lo' T v → lo T v) (hu : ∀ T v, up T v → up' T v)
    (k : TyK) (v : Tree) : UpK lo up k v → UpK lo' up' k v := by
  cases k with
  | sigma A F =>
    intro h
    obtain ⟨v1, v2, e, h1, h2⟩ := h
    exact ⟨v1, v2, e, hu _ _ h1, fun B he => hu _ _ (h2 B he)⟩
  | pi A F =>
    intro h a ha B he
    obtain ⟨y, h1, h2⟩ := h a (hl _ _ ha) B he
    exact ⟨y, h1, hu _ _ h2⟩
  | _ => exact fun h => h

theorem LoK_UpK {lo up : Tree → Tree → Prop} (hlu : ∀ T v, lo T v → up T v)
    (k : TyK) (v : Tree) : LoK lo up k v → UpK lo up k v := by
  cases k with
  | sigma A F =>
    intro h
    obtain ⟨v1, v2, e, h1, B, he, h2⟩ := h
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
  | junk => exact fun _ => True.intro
  | _ => exact fun h => h

/-- One level up: more is checked, less is assumed. -/
theorem B_step (n : Nat) :
    (∀ T v, BLo n T v → BLo (n + 1) T v) ∧ (∀ T v, BUp (n + 1) T v → BUp n T v) := by
  induction n with
  | zero =>
    refine ⟨fun T v h => ?_, fun T v _ => ?_⟩
    · simp only [BLo] at h
    · simp only [BUp]
  | succ n ih =>
    refine ⟨fun T v h => ?_, fun T v h => ?_⟩
    · rw [BLo_succ] at h ⊢
      exact LoK_mono ih.1 ih.2 _ _ h
    · rw [BUp_succ] at h ⊢
      exact UpK_mono ih.1 ih.2 _ _ h

theorem BLo_le {m n : Nat} (h : m ≤ n) (T v : Tree) : BLo m T v → BLo n T v := by
  induction h with
  | refl => exact fun x => x
  | step _ ih => exact fun x => (B_step _).1 T v (ih x)

theorem BUp_le {m n : Nat} (h : m ≤ n) (T v : Tree) : BUp n T v → BUp m T v := by
  induction h with
  | refl => exact fun x => x
  | step _ ih => exact fun x => ih ((B_step _).2 T v x)

theorem BLo_BUp (n : Nat) : ∀ T v, BLo n T v → BUp n T v := by
  induction n with
  | zero =>
    intro T v _
    simp only [BUp]
  | succ n ih =>
    intro T v h
    rw [BLo_succ] at h
    rw [BUp_succ]
    exact LoK_UpK ih _ _ h

/-- The step-indexed reading brackets `TySem` at every level. -/
theorem bridge {T : Tree} {P : Tree → Prop} (h : TySem T P) :
    ∀ n v, (BLo n T v → P v) ∧ (P v → BUp n T v) := by
  induction h with
  | any =>
    intro n v
    exact ⟨fun _ => True.intro, fun _ => by cases n <;> simp [BUp, tyKind, tAny, natOfTree, natToTree, UpK]⟩
  | empty =>
    intro n v
    refine ⟨fun h => ?_, fun h => h.elim⟩
    cases n with
    | zero => simp only [BLo] at h
    | succ n => simp [BLo, tyKind, tEmpty, natOfTree, natToTree, LoK] at h
  | unit =>
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero => simp only [BLo] at h
      | succ n => simpa [BLo, tyKind, tUnit, natOfTree, natToTree, LoK] using h
    · cases n <;> simp [BUp, tyKind, tUnit, natOfTree, natToTree, UpK, h]
  | bool =>
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero => simp only [BLo] at h
      | succ n => simpa [BLo, tyKind, tBool, natOfTree, natToTree, LoK, tTrue, tFalse] using h
    · cases n with
      | zero => simp only [BUp]
      | succ n => simpa [BUp, tyKind, tBool, natOfTree, natToTree, UpK, tTrue, tFalse] using h
  | nat =>
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero => simp only [BLo] at h
      | succ n => simpa [BLo, tyKind, tNat, natOfTree, natToTree, LoK] using h
    · cases n with
      | zero => simp only [BUp]
      | succ n => simpa [BUp, tyKind, tNat, natOfTree, natToTree, UpK] using h
  | tree =>
    intro n v
    exact ⟨fun _ => True.intro, fun _ => by cases n <;> simp [BUp, tyKind, tTree, natOfTree, natToTree, UpK]⟩
  | eq a b =>
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero => simp only [BLo] at h
      | succ n => simpa [BLo, tyKind, tEq, natOfTree, natToTree, LoK] using h
    · cases n with
      | zero => simp only [BUp]
      | succ n => simpa [BUp, tyKind, tEq, natOfTree, natToTree, UpK] using h
  | sigma A fam PA PB _ _ hB ihA ihB =>
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero => simp only [BLo] at h
      | succ n =>
        have h' : LoK (BLo n) (BUp n) (TyK.sigma A fam) v := by
          simpa [BLo, tyKind, tSigma, natOfTree, natToTree] using h
        obtain ⟨v1, v2, e, h1, B, he, h2⟩ := h'
        have hPA : PA v1 := (ihA n v1).1 h1
        exact ⟨v1, v2, e, hPA, (ihB v1 B hPA he n v2).1 h2⟩
    · cases n with
      | zero => simp only [BUp]
      | succ n =>
        have h' : UpK (BLo n) (BUp n) (TyK.sigma A fam) v := by
          obtain ⟨v1, v2, e, hPA, hPB⟩ := h
          exact ⟨v1, v2, e, (ihA n v1).2 hPA, fun B he => (ihB v1 B hPA he n v2).2 hPB⟩
        simpa [BUp, tyKind, tSigma, natOfTree, natToTree] using h'
  | pi A fam PA PB _ _ hB ihA ihB =>
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero => simp only [BLo] at h
      | succ n =>
        have h' : LoK (BLo n) (BUp n) (TyK.pi A fam) v := by
          simpa [BLo, tyKind, tPi, natOfTree, natToTree] using h
        intro a hPA
        obtain ⟨B, y, h1, h2, h3⟩ := h' a ((ihA n a).2 hPA)
        exact ⟨y, h2, (ihB a B hPA h1 n y).1 h3⟩
    · cases n with
      | zero => simp only [BUp]
      | succ n =>
        have h' : UpK (BLo n) (BUp n) (TyK.pi A fam) v := by
          intro a ha B he
          have hPA : PA a := (ihA n a).1 ha
          obtain ⟨y, h1, h2⟩ := h a hPA
          exact ⟨y, h1, (ihB a B hPA he n y).2 h2⟩
        simpa [BUp, tyKind, tPi, natOfTree, natToTree] using h'

end DispSeed
