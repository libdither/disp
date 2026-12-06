/-
  Disp Blessed Core (`B`): Theorem Specification ONLY (Lean 4)
  ============================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `sorry`.
  It states the exact semantic model of `lib_new/B.disp` — raw tree-calculus
  predicates plus the 4 stem-tagged formers (`Eq`, `Sigma`, `Pi`, `Univ`) —
  and the master soundness contract (`BSpec`) over the exported trees
  `KernelTree.t_B` (`b_check_module`) and `KernelTree.t_b_check`.
-/
import Tree
import KernelTree

namespace DispCore

-- ================================================================
-- Structured Type Formers (2 wait-forks + 2 stems, disjoint from predicates)
-- ================================================================

def tEq    (a b : Tree)   : Tree := Tree.fork (Tree.stem KernelTree.t_TEq_h) (Tree.fork Tree.leaf (Tree.fork a b))
def tSigma (A fam : Tree) : Tree := Tree.fork (Tree.stem KernelTree.t_TSigma_h) (Tree.fork Tree.leaf (Tree.fork A fam))
def tPi    (A fam : Tree) : Tree := Tree.stem (Tree.fork (natToTree 2) (Tree.fork A fam))
def tUniv  (k : Nat)      : Tree := Tree.stem (Tree.fork (natToTree 3) (natToTree k))

def tPair (A B : Tree) : Tree := tSigma A (Tree.fork Tree.leaf B)
def tFn   (A B : Tree) : Tree := tPi    A (Tree.fork Tree.leaf B)

-- Standard base types are just ordinary unmarked raw tree-calculus predicates
def tAny   : Tree := KernelTree.t_TAny
def tEmpty : Tree := KernelTree.t_TEmpty
def tUnit  : Tree := KernelTree.t_TUnit

-- ================================================================
-- Stratified Semantic Realizability (strictly positive, cumulative)
-- ================================================================

inductive TySemLevel (isTy : Nat → Tree → Prop) (lvl : Nat) : Tree → (Tree → Prop) → Prop where
  | pred  : ∀ P, (∀ c, P ≠ Tree.stem c) →
      (∀ p, P ≠ Tree.fork (Tree.stem KernelTree.t_TEq_h) (Tree.fork Tree.leaf p)) →
      (∀ p, P ≠ Tree.fork (Tree.stem KernelTree.t_TSigma_h) (Tree.fork Tree.leaf p)) →
      TySemLevel isTy lvl P (fun v => EvalsTo P v tTrue)
  | eq    : ∀ a b,
      TySemLevel isTy lvl (tEq a b) (fun v => v = Tree.leaf ∧ a = b)
  | sigma : ∀ A fam PA (PB : Tree → Tree → Prop),
      TySemLevel isTy lvl A PA →
      (∀ a, PA a → ∃ B, EvalsTo fam a B) →
      (∀ a B, PA a → EvalsTo fam a B → TySemLevel isTy lvl B (PB a)) →
      TySemLevel isTy lvl (tSigma A fam)
        (fun v => ∃ v1 v2, v = Tree.fork v1 v2 ∧ PA v1 ∧ PB v1 v2)
  | pi    : ∀ A fam PA (PB : Tree → Tree → Prop),
      TySemLevel isTy lvl A PA →
      (∀ a, PA a → ∃ B, EvalsTo fam a B) →
      (∀ a B, PA a → EvalsTo fam a B → TySemLevel isTy lvl B (PB a)) →
      TySemLevel isTy lvl (tPi A fam)
        (fun f => ∀ a, PA a → ∃ y, EvalsTo f a y ∧ PB a y)
  | univ  : ∀ j, j < lvl →
      TySemLevel isTy lvl (tUniv j) (isTy j)
  | ext   : ∀ T P Q,
      TySemLevel isTy lvl T P → (∀ v, P v ↔ Q v) →
      TySemLevel isTy lvl T Q

def IsTyUpto : Nat → Nat → Tree → Prop
  | 0, _, _ => False
  | k + 1, j, T => if j = k then ∃ P, TySemLevel (IsTyUpto k) k T P else IsTyUpto k j T

def TySem (lvl : Nat) (T : Tree) (P : Tree → Prop) : Prop :=
  TySemLevel (IsTyUpto lvl) lvl T P

def SemInhabits (T v : Tree) : Prop :=
  ∀ lvl P, TySem lvl T P → P v

inductive AllInhabit : Tree → Prop where
  | nil  : AllInhabit Tree.leaf
  | cons : ∀ name T v rest,
      SemInhabits T v →
      AllInhabit rest →
      AllInhabit (Tree.fork (Tree.fork name (Tree.fork T v)) rest)

-- ================================================================
-- Master Soundness Specification for `KernelTree.t_B`
-- ================================================================

structure BSpec : Prop where
  /-- Cut combinator `b_as(T, f)` is extensionally identical to `f` at runtime. -/
  b_as_identity :
    ∀ T f cut x v,
      EvalsTo2 KernelTree.t_b_as T f cut →
      (EvalsTo cut x v ↔ EvalsTo f x v)

  /-- Core soundness: if exported `t_b_check` returns `true`, `v` semantically inhabits `T`. -/
  b_check_sound :
    ∀ depth fuel T v,
      EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) T v tTrue →
      SemInhabits T v

  /-- Consistency: `Empty` is uninhabited. -/
  b_no_empty :
    ∀ depth fuel v,
      ¬ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) tEmpty v tTrue

  /-- Consistency: `Unit → Empty` is uninhabited. -/
  b_no_unit_to_empty :
    ∀ depth fuel f,
      ¬ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) (tFn tUnit tEmpty) f tTrue

  /-- Consistency: `Eq(0, 1)` is uninhabited. -/
  b_no_false_eq :
    ∀ depth fuel v,
      ¬ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel)
          (tEq (natToTree 0) (natToTree 1)) v tTrue

  /-- Stratification: Girard's paradox (`Type_k : Type_k`) is rejected at every level `k`. -/
  b_no_type_in_type :
    ∀ depth fuel k,
      ¬ EvalsTo4 KernelTree.t_b_check (natToTree depth) (natToTree fuel) (tUniv k) (tUniv k) tTrue

  /-- Module entrypoint (`B`): if exported `t_B` returns `true`, every entry inhabits its type. -/
  b_check_module_sound :
    ∀ depth fuel entries,
      EvalsTo3 KernelTree.t_B (natToTree depth) (natToTree fuel) entries tTrue →
      AllInhabit entries

end DispCore
