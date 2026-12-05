/-
  Disp Verified Seed (`T_0`): step-indexed reading of the type codes (Lean 4)
  ==========================================================================
  `TySem` (in `Spec.lean`) only speaks about well-formed type codes. The checker never
  asks whether a code is well formed, so its soundness proof needs a reading that is
  defined for EVERY tree. `BLo n` ("checked at level `n`") and `BUp n` ("assumed at
  level `n`") are that reading, by recursion on a level instead of on the code:

    BLo n T ⊆ P ⊆ BUp n T      whenever `TySem T P`      (`bridge`)

  A `Pi` checked at level `n+1` takes arguments assumed at level `n` and returns results
  checked at level `n`; an assumed `Pi` is the mirror image. On well-formed types
  (`TySemE T P`, tags 0..8), `BLo n T` and `BUp n T` both coincide with `P` at every
  level, so abstract inhabitants (`LHas`) of a `TType` variable (`LType`, tag 9) are
  exact across all fuel levels.
-/
import Tree
import SeedTree
import Spec

namespace DispSeed

def tType : Tree := Tree.fork (natToTree 9) Tree.leaf

/-- `TySem` closed under extensional equivalence (keeps the Rocq proof axiom-free). -/
inductive TySemE : Tree → (Tree → Prop) → Prop where
  | any : TySemE tAny (fun _ => True)
  | empty : TySemE tEmpty (fun _ => False)
  | unit : TySemE tUnit (fun v => v = Tree.leaf)
  | bool : TySemE tBool (fun v => v = tTrue ∨ v = tFalse)
  | nat : TySemE tNat (fun v => ∃ n, v = natToTree n)
  | tree : TySemE tTree (fun _ => True)
  | eq (a b : Tree) : TySemE (tEq a b) (fun v => v = Tree.leaf ∧ a = b)
  | sigma (A fam : Tree) (PA : Tree → Prop) (PB : Tree → Tree → Prop) :
      TySemE A PA →
      (∀ a, PA a → ∃ B, EvalsTo fam a B) →
      (∀ a B, PA a → EvalsTo fam a B → TySemE B (PB a)) →
      TySemE (tSigma A fam) (fun v => ∃ v1 v2, v = Tree.fork v1 v2 ∧ PA v1 ∧ PB v1 v2)
  | pi (A fam : Tree) (PA : Tree → Prop) (PB : Tree → Tree → Prop) :
      TySemE A PA →
      (∀ a, PA a → ∃ B, EvalsTo fam a B) →
      (∀ a B, PA a → EvalsTo fam a B → TySemE B (PB a)) →
      TySemE (tPi A fam) (fun f => ∀ a, PA a → ∃ y, EvalsTo f a y ∧ PB a y)
  | equiv {T : Tree} {P Q : Tree → Prop} :
      TySemE T P → (∀ v, P v ↔ Q v) → TySemE T Q

theorem tySem_to_E {T : Tree} {P : Tree → Prop} (h : TySem T P) : TySemE T P := by
  induction h with
  | any => exact TySemE.any
  | empty => exact TySemE.empty
  | unit => exact TySemE.unit
  | bool => exact TySemE.bool
  | nat => exact TySemE.nat
  | tree => exact TySemE.tree
  | eq a b => exact TySemE.eq a b
  | sigma A fam PA PB _ htot _ ihA ihB => exact TySemE.sigma A fam PA PB ihA htot ihB
  | pi A fam PA PB _ htot _ ihA ihB => exact TySemE.pi A fam PA PB ihA htot ihB

/-- A type code, by its tag. -/
inductive TyK : Type where
  | any | empty | unit | bool | nat | tree
  | eq (a b : Tree)
  | sigma (A F : Tree)
  | pi (A F : Tree)
  | type0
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
    | some 9 => TyK.type0
    | _ => TyK.junk
  | _ => TyK.junk

-- Inversion helpers on `TySemE` (by induction to peel `TySemE.equiv`).

theorem no_tySemE_type0 {d : Tree} {P : Tree → Prop} (h : TySemE (Tree.fork (natToTree 9) d) P) :
    False := by
  generalize e : Tree.fork (natToTree 9) d = T at h
  induction h with
  | equiv _ _ ih => exact ih e
  | _ => cases e

theorem tySemE_nat_inv {d : Tree} {P : Tree → Prop} (h : TySemE (Tree.fork (natToTree 4) d) P) :
    ∀ v, P v → ∃ m, v = natToTree m := by
  generalize e : Tree.fork (natToTree 4) d = T at h
  induction h with
  | nat => intro v hv; exact hv
  | equiv _ hiff ih => intro v hv; exact ih e v ((hiff v).mpr hv)
  | _ => cases e

theorem tySemE_pi_inv {A F : Tree} {P : Tree → Prop} (h : TySemE (tPi A F) P) :
    ∃ (PA : Tree → Prop) (PB : Tree → Tree → Prop), TySemE A PA ∧
      (∀ a, PA a → ∃ B, EvalsTo F a B) ∧
      (∀ a B, PA a → EvalsTo F a B → TySemE B (PB a)) ∧
      (∀ f, P f ↔ ∀ a, PA a → ∃ y, EvalsTo f a y ∧ PB a y) := by
  generalize e : tPi A F = T at h
  induction h with
  | pi A0 F0 PA PB hA htot hB _ _ =>
    cases e
    exact ⟨PA, PB, hA, htot, hB, fun _ => Iff.rfl⟩
  | equiv _ hiff ih =>
    obtain ⟨PA, PB, hA, htot, hB, hP⟩ := ih e
    exact ⟨PA, PB, hA, htot, hB, fun f => (hiff f).symm.trans (hP f)⟩
  | _ => cases e

theorem tySemE_any_inv {P : Tree → Prop} (h : TySemE tAny P) : ∀ v, P v ↔ True := by
  generalize e : tAny = T at h
  induction h with
  | any => intro _; exact Iff.rfl
  | equiv _ hiff ih => intro v; exact (hiff v).symm.trans (ih e v)
  | _ => cases e

theorem tySemE_empty_inv {P : Tree → Prop} (h : TySemE tEmpty P) : ∀ v, P v ↔ False := by
  generalize e : tEmpty = T at h
  induction h with
  | empty => intro _; exact Iff.rfl
  | equiv _ hiff ih => intro v; exact (hiff v).symm.trans (ih e v)
  | _ => cases e

theorem tySemE_unit_inv {P : Tree → Prop} (h : TySemE tUnit P) : ∀ v, P v ↔ v = Tree.leaf := by
  generalize e : tUnit = T at h
  induction h with
  | unit => intro _; exact Iff.rfl
  | equiv _ hiff ih => intro v; exact (hiff v).symm.trans (ih e v)
  | _ => cases e

theorem tySemE_bool_inv {P : Tree → Prop} (h : TySemE tBool P) :
    ∀ v, P v ↔ (v = tTrue ∨ v = tFalse) := by
  generalize e : tBool = T at h
  induction h with
  | bool => intro _; exact Iff.rfl
  | equiv _ hiff ih => intro v; exact (hiff v).symm.trans (ih e v)
  | _ => cases e

theorem tySemE_nat_iff {P : Tree → Prop} (h : TySemE tNat P) :
    ∀ v, P v ↔ ∃ n, v = natToTree n := by
  generalize e : tNat = T at h
  induction h with
  | nat => intro _; exact Iff.rfl
  | equiv _ hiff ih => intro v; exact (hiff v).symm.trans (ih e v)
  | _ => cases e

theorem tySemE_tree_inv {P : Tree → Prop} (h : TySemE tTree P) : ∀ v, P v ↔ True := by
  generalize e : tTree = T at h
  induction h with
  | tree => intro _; exact Iff.rfl
  | equiv _ hiff ih => intro v; exact (hiff v).symm.trans (ih e v)
  | _ => cases e

theorem tySemE_eq_inv {a b : Tree} {P : Tree → Prop} (h : TySemE (tEq a b) P) :
    ∀ v, P v ↔ (v = Tree.leaf ∧ a = b) := by
  generalize e : tEq a b = T at h
  induction h with
  | eq a0 b0 => cases e; intro _; exact Iff.rfl
  | equiv _ hiff ih => intro v; exact (hiff v).symm.trans (ih e v)
  | _ => cases e

theorem tySemE_sigma_inv {A F : Tree} {P : Tree → Prop} (h : TySemE (tSigma A F) P) :
    ∃ (PA : Tree → Prop) (PB : Tree → Tree → Prop), TySemE A PA ∧
      (∀ a, PA a → ∃ B, EvalsTo F a B) ∧
      (∀ a B, PA a → EvalsTo F a B → TySemE B (PB a)) ∧
      (∀ v, P v ↔ ∃ v1 v2, v = Tree.fork v1 v2 ∧ PA v1 ∧ PB v1 v2) := by
  generalize e : tSigma A F = T at h
  induction h with
  | sigma A0 F0 PA PB hA htot hB _ _ =>
    cases e
    exact ⟨PA, PB, hA, htot, hB, fun _ => Iff.rfl⟩
  | equiv _ hiff ih =>
    obtain ⟨PA, PB, hA, htot, hB, hP⟩ := ih e
    exact ⟨PA, PB, hA, htot, hB, fun v => (hiff v).symm.trans (hP v)⟩
  | _ => cases e

/-- Every well-formed type code determines a unique predicate up to extensional equivalence. -/
theorem tySemE_det {T : Tree} {P Q : Tree → Prop} (h1 : TySemE T P) (h2 : TySemE T Q) :
    ∀ v, P v ↔ Q v := by
  induction h1 generalizing Q with
  | any => intro v; exact (tySemE_any_inv h2 v).symm
  | empty => intro v; exact (tySemE_empty_inv h2 v).symm
  | unit => intro v; exact (tySemE_unit_inv h2 v).symm
  | bool => intro v; exact (tySemE_bool_inv h2 v).symm
  | nat => intro v; exact (tySemE_nat_iff h2 v).symm
  | tree => intro v; exact (tySemE_tree_inv h2 v).symm
  | eq a b => intro v; exact (tySemE_eq_inv h2 v).symm
  | sigma A fam PA PB _ htot _ ihA ihB =>
    obtain ⟨PA', PB', hA', htot', hB', hQ⟩ := tySemE_sigma_inv h2
    intro v
    rw [hQ v]
    constructor
    · rintro ⟨v1, v2, rfl, h1, h2'⟩
      have h1' := (ihA hA' v1).mp h1
      obtain ⟨B, hBe⟩ := htot v1 h1
      exact ⟨v1, v2, rfl, h1', (ihB v1 B h1 hBe (hB' v1 B h1' hBe) v2).mp h2'⟩
    · rintro ⟨v1, v2, rfl, h1', h2'⟩
      have h1 := (ihA hA' v1).mpr h1'
      obtain ⟨B, hBe⟩ := htot v1 h1
      exact ⟨v1, v2, rfl, h1, (ihB v1 B h1 hBe (hB' v1 B h1' hBe) v2).mpr h2'⟩
  | pi A fam PA PB _ htot _ ihA ihB =>
    obtain ⟨PA', PB', hA', htot', hB', hQ⟩ := tySemE_pi_inv h2
    intro f
    rw [hQ f]
    constructor
    · intro hf a h1'
      have h1 := (ihA hA' a).mpr h1'
      obtain ⟨B, hBe⟩ := htot a h1
      obtain ⟨y, hy, hpb⟩ := hf a h1
      exact ⟨y, hy, (ihB a B h1 hBe (hB' a B h1' hBe) y).mp hpb⟩
    · intro hf a h1
      have h1' := (ihA hA' a).mp h1
      obtain ⟨B, hBe⟩ := htot a h1
      obtain ⟨y, hy, hpb'⟩ := hf a h1'
      exact ⟨y, hy, (ihB a B h1 hBe (hB' a B h1' hBe) y).mpr hpb'⟩
  | equiv _ hiff ih =>
    intro v
    exact (hiff v).symm.trans (ih h2 v)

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
  | TyK.type0 => ∃ P, TySemE v P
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
  | TyK.type0 => ∃ P, TySemE v P
  | TyK.junk => True

mutual
def BLo : Nat → Tree → Tree → Prop
  | 0, T, v => ∃ P, TySemE T P ∧ P v
  | n + 1, T, v => (∃ P, TySemE T P ∧ P v) ∨ LoK (BLo n) (BUp n) (tyKind T) v
def BUp : Nat → Tree → Tree → Prop
  | 0, T, v => ∀ P, TySemE T P → P v
  | n + 1, T, v => (∀ P, TySemE T P → P v) ∧ UpK (BLo n) (BUp n) (tyKind T) v
end

theorem BLo_zero (T v : Tree) : BLo 0 T v = (∃ P, TySemE T P ∧ P v) := rfl
theorem BUp_zero (T v : Tree) : BUp 0 T v = (∀ P, TySemE T P → P v) := rfl

theorem BLo_succ (n : Nat) (T v : Tree) :
    BLo (n + 1) T v = ((∃ P, TySemE T P ∧ P v) ∨ LoK (BLo n) (BUp n) (tyKind T) v) := by
  simp only [BLo]

theorem BUp_succ (n : Nat) (T v : Tree) :
    BUp (n + 1) T v = ((∀ P, TySemE T P → P v) ∧ UpK (BLo n) (BUp n) (tyKind T) v) := by
  simp only [BUp]

theorem BLo_exact {n : Nat} {T v : Tree} {P : Tree → Prop} (hT : TySemE T P) (hv : P v) :
    BLo n T v := by
  cases n with
  | zero => exact ⟨P, hT, hv⟩
  | succ _ => exact Or.inl ⟨P, hT, hv⟩

theorem BUp_exact {n : Nat} {T v : Tree} {P : Tree → Prop} (hT : TySemE T P) (h : BUp n T v) :
    P v := by
  cases n with
  | zero => exact h P hT
  | succ _ => exact h.1 P hT

theorem BLo_of_LoK {n : Nat} {T v : Tree} (h : LoK (BLo n) (BUp n) (tyKind T) v) :
    BLo (n + 1) T v := Or.inr h

theorem BUp_to_UpK {n : Nat} {T v : Tree} (h : BUp (n + 1) T v) :
    UpK (BLo n) (BUp n) (tyKind T) v := h.2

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
    refine ⟨fun T v h => Or.inl h, fun T v h => h.1⟩
  | succ n ih =>
    refine ⟨fun T v h => ?_, fun T v h => ?_⟩
    · rw [BLo_succ] at h ⊢
      rcases h with h | h
      · exact Or.inl h
      · exact Or.inr (LoK_mono ih.1 ih.2 _ _ h)
    · rw [BUp_succ] at h ⊢
      exact ⟨h.1, UpK_mono ih.1 ih.2 _ _ h.2⟩

theorem BLo_le {m n : Nat} (h : m ≤ n) (T v : Tree) : BLo m T v → BLo n T v := by
  induction h with
  | refl => exact fun x => x
  | step _ ih => exact fun x => (B_step _).1 T v (ih x)

theorem BUp_le {m n : Nat} (h : m ≤ n) (T v : Tree) : BUp n T v → BUp m T v := by
  induction h with
  | refl => exact fun x => x
  | step _ ih => exact fun x => ih ((B_step _).2 T v x)

/-- The step-indexed reading brackets `TySemE` at every level. -/
theorem bridgeE {T : Tree} {P : Tree → Prop} (h : TySemE T P) :
    ∀ n v, (BLo n T v → P v) ∧ (P v → BUp n T v) := by
  induction h with
  | any =>
    intro n v
    refine ⟨fun _ => True.intro, fun _ => ?_⟩
    cases n with
    | zero => intro Q hQ; exact (tySemE_any_inv hQ v).mpr True.intro
    | succ _ =>
      exact ⟨fun Q hQ => (tySemE_any_inv hQ v).mpr True.intro,
        by simp [tyKind, tAny, natOfTree, natToTree, UpK]⟩
  | empty =>
    intro n v
    refine ⟨fun h => ?_, fun h => h.elim⟩
    cases n with
    | zero =>
      obtain ⟨Q, hQ, hQv⟩ := h
      exact (tySemE_empty_inv hQ v).mp hQv
    | succ _ =>
      rcases h with ⟨Q, hQ, hQv⟩ | h
      · exact (tySemE_empty_inv hQ v).mp hQv
      · simp [tyKind, tEmpty, natOfTree, natToTree, LoK] at h
  | unit =>
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero => obtain ⟨Q, hQ, hQv⟩ := h; exact (tySemE_unit_inv hQ v).mp hQv
      | succ _ =>
        rcases h with ⟨Q, hQ, hQv⟩ | h
        · exact (tySemE_unit_inv hQ v).mp hQv
        · simpa [tyKind, tUnit, natOfTree, natToTree, LoK] using h
    · cases n with
      | zero => intro Q hQ; exact (tySemE_unit_inv hQ v).mpr h
      | succ _ =>
        exact ⟨fun Q hQ => (tySemE_unit_inv hQ v).mpr h,
          by simpa [tyKind, tUnit, natOfTree, natToTree, UpK] using h⟩
  | bool =>
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero => obtain ⟨Q, hQ, hQv⟩ := h; exact (tySemE_bool_inv hQ v).mp hQv
      | succ _ =>
        rcases h with ⟨Q, hQ, hQv⟩ | h
        · exact (tySemE_bool_inv hQ v).mp hQv
        · simpa [tyKind, tBool, natOfTree, natToTree, LoK, tTrue, tFalse] using h
    · cases n with
      | zero => intro Q hQ; exact (tySemE_bool_inv hQ v).mpr h
      | succ _ =>
        exact ⟨fun Q hQ => (tySemE_bool_inv hQ v).mpr h,
          by simpa [tyKind, tBool, natOfTree, natToTree, UpK, tTrue, tFalse] using h⟩
  | nat =>
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero => obtain ⟨Q, hQ, hQv⟩ := h; exact (tySemE_nat_iff hQ v).mp hQv
      | succ _ =>
        rcases h with ⟨Q, hQ, hQv⟩ | h
        · exact (tySemE_nat_iff hQ v).mp hQv
        · simpa [tyKind, tNat, natOfTree, natToTree, LoK] using h
    · cases n with
      | zero => intro Q hQ; exact (tySemE_nat_iff hQ v).mpr h
      | succ _ =>
        exact ⟨fun Q hQ => (tySemE_nat_iff hQ v).mpr h,
          by simpa [tyKind, tNat, natOfTree, natToTree, UpK] using h⟩
  | tree =>
    intro n v
    refine ⟨fun _ => True.intro, fun _ => ?_⟩
    cases n with
    | zero => intro Q hQ; exact (tySemE_tree_inv hQ v).mpr True.intro
    | succ _ =>
      exact ⟨fun Q hQ => (tySemE_tree_inv hQ v).mpr True.intro,
        by simp [tyKind, tTree, natOfTree, natToTree, UpK]⟩
  | eq a b =>
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero => obtain ⟨Q, hQ, hQv⟩ := h; exact (tySemE_eq_inv hQ v).mp hQv
      | succ _ =>
        rcases h with ⟨Q, hQ, hQv⟩ | h
        · exact (tySemE_eq_inv hQ v).mp hQv
        · simpa [tyKind, tEq, natOfTree, natToTree, LoK] using h
    · cases n with
      | zero => intro Q hQ; exact (tySemE_eq_inv hQ v).mpr h
      | succ _ =>
        exact ⟨fun Q hQ => (tySemE_eq_inv hQ v).mpr h,
          by simpa [tyKind, tEq, natOfTree, natToTree, UpK] using h⟩
  | sigma A fam PA PB hA htot hB ihA ihB =>
    have hself : TySemE (tSigma A fam) _ := TySemE.sigma A fam PA PB hA htot hB
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero =>
        obtain ⟨Q, hQ, hQv⟩ := h
        exact (tySemE_det hself hQ v).mpr hQv
      | succ n =>
        rcases h with ⟨Q, hQ, hQv⟩ | h
        · exact (tySemE_det hself hQ v).mpr hQv
        · have h' : LoK (BLo n) (BUp n) (TyK.sigma A fam) v := by
            simpa [tyKind, tSigma, natOfTree, natToTree] using h
          obtain ⟨v1, v2, e, h1, B, he, h2⟩ := h'
          have hPA : PA v1 := (ihA n v1).1 h1
          exact ⟨v1, v2, e, hPA, (ihB v1 B hPA he n v2).1 h2⟩
    · cases n with
      | zero => intro Q hQ; exact (tySemE_det hself hQ v).mp h
      | succ n =>
        refine ⟨fun Q hQ => (tySemE_det hself hQ v).mp h, ?_⟩
        have h' : UpK (BLo n) (BUp n) (TyK.sigma A fam) v := by
          obtain ⟨v1, v2, e, hPA, hPB⟩ := h
          exact ⟨v1, v2, e, (ihA n v1).2 hPA, fun B he => (ihB v1 B hPA he n v2).2 hPB⟩
        simpa [tyKind, tSigma, natOfTree, natToTree] using h'
  | pi A fam PA PB hA htot hB ihA ihB =>
    have hself : TySemE (tPi A fam) _ := TySemE.pi A fam PA PB hA htot hB
    intro n v
    refine ⟨fun h => ?_, fun h => ?_⟩
    · cases n with
      | zero =>
        obtain ⟨Q, hQ, hQv⟩ := h
        exact (tySemE_det hself hQ v).mpr hQv
      | succ n =>
        rcases h with ⟨Q, hQ, hQv⟩ | h
        · exact (tySemE_det hself hQ v).mpr hQv
        · have h' : LoK (BLo n) (BUp n) (TyK.pi A fam) v := by
            simpa [tyKind, tPi, natOfTree, natToTree] using h
          intro a hPA
          obtain ⟨B, y, h1, h2, h3⟩ := h' a ((ihA n a).2 hPA)
          exact ⟨y, h2, (ihB a B hPA h1 n y).1 h3⟩
    · cases n with
      | zero => intro Q hQ; exact (tySemE_det hself hQ v).mp h
      | succ n =>
        refine ⟨fun Q hQ => (tySemE_det hself hQ v).mp h, ?_⟩
        have h' : UpK (BLo n) (BUp n) (TyK.pi A fam) v := by
          intro a ha B he
          have hPA : PA a := (ihA n a).1 ha
          obtain ⟨y, h1, h2⟩ := h a hPA
          exact ⟨y, h1, (ihB a B hPA he n y).2 h2⟩
        simpa [tyKind, tPi, natOfTree, natToTree] using h'
  | equiv _ hiff ih =>
    intro n v
    exact ⟨fun h => (hiff v).mp ((ih n v).1 h), fun h => (ih n v).2 ((hiff v).mpr h)⟩

/-- The step-indexed reading brackets `TySem` at every level. -/
theorem bridge {T : Tree} {P : Tree → Prop} (h : TySem T P) :
    ∀ n v, (BLo n T v → P v) ∧ (P v → BUp n T v) :=
  bridgeE (tySem_to_E h)

theorem BLo_BUp (n : Nat) : ∀ T v, BLo n T v → BUp n T v := by
  induction n with
  | zero =>
    intro T v ⟨P, hP, hPv⟩ Q hQ
    exact (tySemE_det hP hQ v).mp hPv
  | succ n ih =>
    intro T v h
    rw [BLo_succ] at h
    rcases h with ⟨P, hP, hPv⟩ | hlo
    · exact (bridgeE hP (n + 1) v).2 hPv
    · rw [BUp_succ]
      exact ⟨fun P hP => (bridgeE hP (n + 1) v).1 (Or.inr hlo), LoK_UpK ih _ _ hlo⟩

/-- Checking against `TType` yields a well-formed type in `TySemE`. -/
theorem BLo_type0_inv {n : Nat} {d v : Tree} (h : BLo n (Tree.fork (natToTree 9) d) v) :
    ∃ P, TySemE v P := by
  cases n with
  | zero =>
    obtain ⟨Q, hQ, _⟩ := h
    exact (no_tySemE_type0 hQ).elim
  | succ n =>
    rcases h with ⟨Q, hQ, _⟩ | hlo
    · exact (no_tySemE_type0 hQ).elim
    · simpa [tyKind, natOfTree, natToTree, LoK] using hlo

/-- Checking against `Nat` (any payload) yields a numeral. -/
theorem BLo_nat_inv {n : Nat} {d v : Tree} (h : BLo (n + 1) (Tree.fork (natToTree 4) d) v) :
    ∃ m, v = natToTree m := by
  rcases h with ⟨Q, hQ, hQv⟩ | hlo
  · exact tySemE_nat_inv hQ v hQv
  · simpa [tyKind, natOfTree, natToTree, LoK] using hlo

/-- Checking a type family `fam : A → TType` yields a family of `TySemE` types over `A`. -/
theorem BLo_fam_type0 {n : Nat} {A fam : Tree} {PA : Tree → Prop}
    (hA : TySemE A PA) (hf : BLo n (tPi A (Tree.fork Tree.leaf tType)) fam) :
    (∀ a, PA a → ∃ B, EvalsTo fam a B) ∧
    (∀ a B, PA a → EvalsTo fam a B → ∃ Q, TySemE B Q) := by
  cases n with
  | zero =>
    obtain ⟨Q, hQ, _⟩ := hf
    obtain ⟨PA', PB', hA', htot', hB', _⟩ := tySemE_pi_inv hQ
    have hempty : ∀ a, ¬ PA a := fun a ha => by
      have ha' := (tySemE_det hA hA' a).mp ha
      exact no_tySemE_type0 (hB' a tType ha' (evals_K tType a))
    exact ⟨fun a ha => (hempty a ha).elim, fun a _ ha _ => (hempty a ha).elim⟩
  | succ n =>
    rcases hf with ⟨Q, hQ, _⟩ | hlo
    · obtain ⟨PA', PB', hA', htot', hB', _⟩ := tySemE_pi_inv hQ
      have hempty : ∀ a, ¬ PA a := fun a ha => by
        have ha' := (tySemE_det hA hA' a).mp ha
        exact no_tySemE_type0 (hB' a tType ha' (evals_K tType a))
      exact ⟨fun a ha => (hempty a ha).elim, fun a _ ha _ => (hempty a ha).elim⟩
    · have hlo' : LoK (BLo n) (BUp n) (TyK.pi A (Tree.fork Tree.leaf tType)) fam := by
        simpa [tyKind, tPi, natOfTree, natToTree] using hlo
      have hkey : ∀ a, PA a → ∃ B, EvalsTo fam a B ∧ ∃ Q, TySemE B Q := by
        intro a ha
        obtain ⟨K0, B, hK, hB, hloB⟩ := hlo' a ((bridgeE hA n a).2 ha)
        have eK : K0 = tType := evalsTo_det hK (evals_K tType a)
        subst eK
        exact ⟨B, hB, BLo_type0_inv hloB⟩
      refine ⟨fun a ha => ?_, fun a B ha hB => ?_⟩
      · obtain ⟨B, hB, _⟩ := hkey a ha
        exact ⟨B, hB⟩
      · obtain ⟨B', hB', hQ⟩ := hkey a ha
        have e : B' = B := evalsTo_det hB' hB
        subst e
        exact hQ

/-- From a checked domain `A : TType` and family `fam : A → TType`, build `TySemE` for `Sigma` or `Pi`. -/
theorem tySemE_of_fam {A fam : Tree} {PA : Tree → Prop}
    (hA : TySemE A PA)
    (htot : ∀ a, PA a → ∃ B, EvalsTo fam a B)
    (hB : ∀ a B, PA a → EvalsTo fam a B → ∃ Q, TySemE B Q) :
    (∃ P, TySemE (tSigma A fam) P) ∧ (∃ P, TySemE (tPi A fam) P) := by
  let PB : Tree → Tree → Prop := fun a y => ∃ B Q, EvalsTo fam a B ∧ TySemE B Q ∧ Q y
  have hPB : ∀ a B, PA a → EvalsTo fam a B → TySemE B (PB a) := by
    intro a B ha hBe
    obtain ⟨Q, hQ⟩ := hB a B ha hBe
    refine TySemE.equiv hQ (fun y => ?_)
    constructor
    · intro hy; exact ⟨B, Q, hBe, hQ, hy⟩
    · rintro ⟨B', Q', hBe', hQ', hy'⟩
      have e : B' = B := evalsTo_det hBe' hBe
      subst e
      exact (tySemE_det hQ' hQ y).mp hy'
  exact ⟨⟨_, TySemE.sigma A fam PA PB hA htot hPB⟩, ⟨_, TySemE.pi A fam PA PB hA htot hPB⟩⟩

end DispSeed
