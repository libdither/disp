/-
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Specification ONLY (Lean 4)
  ======================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `sorry`.

  Each row denotes one handler. The untrusted proof tree supplies no executable rules.
-/
import Tree
import KernelTree
import KernelLift

namespace DispCore

-- ================================================================
-- Partial applications from the checked derivations of the exported constructors.
def tEq    := KernelLift.Eq_c2
def tSigma := KernelLift.Sigma_m
def tPi    := KernelLift.Pi_c2
def tUniv  (k : Nat) := KernelLift.Universe_c1 (natToTree k)
def tW     := KernelLift.W_c2

def tPair (A B : Tree) : Tree := tSigma A (Tree.fork Tree.leaf B)
def tFn   (A B : Tree) : Tree := tPi    A (Tree.fork Tree.leaf B)

-- Standard base types are ordinary unmarked raw tree-calculus predicates
def tAny   : Tree := KernelTree.t_Any
def tEmpty : Tree := KernelTree.t_Empty
def tUnit  : Tree := KernelTree.t_Unit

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

-- pack_claims ends its right spine in Unit. A standalone certificate can also
-- carry a single claim directly. Each product uses the exported Pair program.
inductive PackedClaims : List (Tree × Tree) → Tree → Tree → Prop where
  | nil : PackedClaims [] KernelTree.t_Unit .leaf
  | single {T v} : PackedClaims [(T, v)] T v
  | cons {T v rest U w P} : PackedClaims rest U w →
      EvalsTo2 KernelTree.t_Pair T U P → PackedClaims ((T, v) :: rest) P (.fork v w)

namespace Cert
open KernelLift
def ty (c : Tree) := pair_fst_m (pair_snd_m (pair_snd_m c))
def val (c : Tree) := pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m c)))
end Cert

-- ================================================================
-- Capability rows
-- ================================================================

def RowHandler (h : Tree) : Prop := ∃ row, EvalsTo KernelTree.t_dispatch_row row h

-- ================================================================
-- Master Modular Soundness Specification (`BSpec`)
-- ================================================================

def StackLe (h k : Tree) : Prop :=
  ∀ T v pf, EvalsTo4 KernelTree.t_check_eff h T v pf tTrue →
    EvalsTo4 KernelTree.t_check_eff k T v pf tTrue

structure BSpec : Prop where
  /-- The canonical handlers are all instances of the row dispatcher. -/
  valid_stacks :
    RowHandler KernelTree.t_H_PURE ∧
    RowHandler KernelTree.t_H_BASE ∧
    RowHandler KernelTree.t_H_IND ∧
    RowHandler KernelTree.t_H_DATA ∧
    RowHandler KernelTree.t_H_ELIM ∧
    RowHandler KernelTree.t_H_FULL ∧
    RowHandler KernelTree.t_H_HYBRID ∧
    RowHandler KernelTree.t_H_INTENSIONAL ∧
    (∀ row h, EvalsTo KernelTree.t_dispatch_row row h → RowHandler h)

  /-- Universal handler-stack soundness: for EVERY valid stack `h`, if `check_eff`
      returns `true`, then `v` semantically inhabits `T`. -/
  check_eff_sound :
    ∀ h T v pf,
      RowHandler h →
      EvalsTo4 KernelTree.t_check_eff h T v pf tTrue →
      SemInhabits T v

  /-- Consistency: `Empty` is uninhabited under every valid handler stack. -/
  no_empty :
    ∀ h v pf,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h tEmpty v pf tTrue

  /-- Consistency: `Unit → Empty` is uninhabited under every valid handler stack. -/
  no_unit_to_empty :
    ∀ h f pf,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue

  /-- Consistency: `Eq(0, 1)` is uninhabited under every valid handler stack. -/
  no_false_eq :
    ∀ h v pf,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h
          (tEq (natToTree 0) (natToTree 1)) v pf tTrue

  /-- Stratification: Girard's paradox (`Type_k : Type_k`) is rejected at every level `k`. -/
  no_type_in_type :
    ∀ h k pf,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue

  /-- Well-foundedness: leaf-free `W(Unit, K(Unit))` is uninhabited (inductive, not coinductive). -/
  no_inf_w :
    ∀ h v pf,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h
          (tW tUnit (Tree.fork Tree.leaf tUnit)) v pf tTrue

  /-- Anti-cheat invariant: `eff_pure(x)` NEVER closes any goal under any valid stack. -/
  no_eff_pure :
    ∀ h T v x,
      RowHandler h →
      ¬ EvalsTo4 KernelTree.t_check_eff h T v (tEffPure x) tTrue

  /-- Any proof remains valid when the caller grants more capabilities. -/
  stack_monotone :
    ∀ row larger h k, EvalsTo2 KernelTree.t_row_subset row larger tTrue →
      EvalsTo KernelTree.t_dispatch_row row h → EvalsTo KernelTree.t_dispatch_row larger k → StackLe h k

  /-- A closed certificate proves its claim after verifying its dependencies. -/
  check_cert_sound :
    ∀ row deps T v proof,
      EvalsTo KernelTree.t_B (.fork row (.fork deps (.fork T (.fork v proof)))) tTrue →
      SemInhabits T v

end DispCore
