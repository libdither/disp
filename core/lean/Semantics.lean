/-
  Disp Layer 0 Semantic Specification: Stratified Effect Realizability (Lean 4)
  =============================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `sorry`.
  Pure Tree Calculus realizability semantics shared by every Layer 1 checker
  (`core/kernel.disp` and `core/min_kernel.disp`), independent of any checker code.
-/
import Tree

namespace DispCore

-- The unused continuation in eff_pure is the constant leaf function.
def tEffPure (x : Tree) : Tree :=
  .fork (.fork tFalse x) (.fork .leaf .leaf)

-- ================================================================
-- Stratified Semantic Realizability (strictly positive, cumulative)
-- ================================================================

inductive WSem (PA : Tree → Prop) (PB : Tree → Tree → Prop) : Tree → Prop where
  | sup : ∀ a f, PA a →
      (∀ b, PB a b → ∃ y, EvalsTo f b y) →
      (∀ b y, PB a b → EvalsTo f b y → WSem PA PB y) →
      WSem PA PB (Tree.fork a f)

def tEffOp (op k : Tree) : Tree := .fork (.fork tTrue op) k
def IsEffOp (r : Tree) := ∃ op k, r = tEffOp op k
def tTyForall (A F f : Tree) := Tree.fork .leaf (.fork A (.fork F f))
def tTyInUniv (j : Nat) (X : Tree) := Tree.fork (natToTree 1) (.fork (natToTree j) X)
def tTyInW (A B w : Tree) := Tree.fork (natToTree 2) (.fork A (.fork B w))

def ForallSem (PA : Tree → Prop) (Q : Tree → Tree → Prop) (f : Tree) :=
  ∀ a, PA a → ∃ y, EvalsTo f a y ∧ Q a y

-- A positive answer witnesses termination. Every result must have a meaning,
-- without deciding whether an arbitrary computation will return.
mutual
inductive TySemEff (lower : Nat → Tree → Prop) (lvl : Nat) : Tree → (Tree → Prop) → Prop where
  | intro {T P} :
      (∀ v, P v → ∃ r, EvalsTo T v r) →
      (∀ v r, EvalsTo T v r → EffSem lower lvl r (P v)) →
      TySemEff lower lvl T P

inductive EffSem (lower : Nat → Tree → Prop) (lvl : Nat) : Tree → Prop → Prop where
  | pure_t {P} : P → EffSem lower lvl tTrue P
  | eff_t {P} : P → EffSem lower lvl (tEffPure tTrue) P
  | other {r P} : r ≠ tTrue → r ≠ tEffPure tTrue → ¬ IsEffOp r → ¬ P → EffSem lower lvl r P
  -- Under H the result P is precisely the meaning of the continuation.
  | op {op k H P} : OpSem lower lvl op H →
      (P → H) → (P → ∃ r, EvalsTo k tTrue r) →
      (H → ∀ r, EvalsTo k tTrue r → EffSem lower lvl r P) →
      EffSem lower lvl (tEffOp op k) P

inductive OpSem (lower : Nat → Tree → Prop) (lvl : Nat) : Tree → Prop → Prop where
  | op_forall {A F f PA Q} :
      TySemEff lower lvl A PA →
      (∀ a, PA a → ∃ B, EvalsTo F a B) →
      (∀ a B, PA a → EvalsTo F a B → TySemEff lower lvl B (Q a)) →
      OpSem lower lvl (tTyForall A F f) (ForallSem PA Q f)
  | op_univ {j X} : j < lvl → OpSem lower lvl (tTyInUniv j X) (lower j X)
  | op_w {A B w PA Q} :
      TySemEff lower lvl A PA →
      (∀ a, PA a → ∃ T, EvalsTo B a T) →
      (∀ a T, PA a → EvalsTo B a T → TySemEff lower lvl T (Q a)) →
      OpSem lower lvl (tTyInW A B w) (WSem PA Q w)
end

def EffTyUpto : Nat → Nat → Tree → Prop
  | 0, _, _ => False
  | k + 1, j, T => if j = k then ∃ P, TySemEff (EffTyUpto k) k T P else EffTyUpto k j T

abbrev EffTy (k : Nat) := TySemEff (EffTyUpto k) k

abbrev TySem := EffTy

def SemInhabits (T v : Tree) : Prop :=
  ∀ lvl P, EffTy lvl T P → P v

def AllInhabit (entries : List (Tree × Tree)) : Prop :=
  ∀ T v, (T, v) ∈ entries → SemInhabits T v

end DispCore
