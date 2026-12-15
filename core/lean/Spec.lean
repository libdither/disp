/-
  Disp Verified Algebraic-Effect Core (`core/kernel.disp`): Specification ONLY (Lean 4)
  ======================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `sorry`.

  States the exact semantic model of `core/kernel.disp` — raw tree-calculus
  predicates plus the 5 pairwise-disjoint callable wait-closure type formers
  (`Eq`, `Sigma`, `Pi`, `Universe`, `W`) — and the modular soundness contract
  (`BSpec`) over the exported trees:
    - `KernelTree.t_h_fail`, `t_h_pure`, `t_h_pi`, `t_h_univ`, `t_h_ind`, `t_h_w`, `t_h_w_data`, `t_h_tree_rec`, `t_h_w_rec`
    - `KernelTree.t_H_PURE`, `t_H_BASE`, `t_H_IND`, `t_H_DATA`, `t_H_ELIM`, `t_H_FULL`, `t_H_HYBRID`, `t_stack_of_row`
    - `KernelTree.t_check_eff` and `KernelTree.t_B` (`t_check_module_eff`).
-/
import Tree
import KernelTree

namespace DispCore

-- ================================================================
-- Structured Type Formers (5 pairwise-disjoint callable wait-closures)
-- ================================================================

def tEq    (a b : Tree)   : Tree := Tree.fork (Tree.stem KernelTree.t_Eq_h)    (Tree.fork Tree.leaf (Tree.fork a b))
def tSigma (A fam : Tree) : Tree := Tree.fork (Tree.stem KernelTree.t_Sigma_h) (Tree.fork Tree.leaf (Tree.fork A fam))
def tPi    (A fam : Tree) : Tree := Tree.fork (Tree.stem KernelTree.t_Pi_h)    (Tree.fork Tree.leaf (Tree.fork A fam))
def tUniv  (k : Nat)      : Tree := Tree.fork (Tree.stem KernelTree.t_Univ_h)  (Tree.fork Tree.leaf (natToTree k))
def tW     (A fam : Tree) : Tree := Tree.fork (Tree.stem KernelTree.t_W_h)     (Tree.fork Tree.leaf (Tree.fork A fam))

def tPair (A B : Tree) : Tree := tSigma A (Tree.fork Tree.leaf B)
def tFn   (A B : Tree) : Tree := tPi    A (Tree.fork Tree.leaf B)

-- Standard base types are ordinary unmarked raw tree-calculus predicates
def tAny   : Tree := KernelTree.t_Any
def tEmpty : Tree := KernelTree.t_Empty
def tUnit  : Tree := KernelTree.t_Unit

-- Algebraic effect `Eff` constructors (`eff_pure x = fork (fork (stem leaf) leaf) x`)
def tEffPure (x : Tree) : Tree := Tree.fork (Tree.fork (Tree.stem Tree.leaf) Tree.leaf) x

-- ================================================================
-- Stratified Semantic Realizability (strictly positive, cumulative)
-- ================================================================

inductive WSem (PA : Tree → Prop) (PB : Tree → Tree → Prop) : Tree → Prop where
  | sup : ∀ a f, PA a →
      (∀ b, PB a b → ∃ y, EvalsTo f b y) →
      (∀ b y, PB a b → EvalsTo f b y → WSem PA PB y) →
      WSem PA PB (Tree.fork a f)

def IsPredShape (P : Tree) : Prop :=
  (∀ p, P ≠ Tree.fork (Tree.stem KernelTree.t_Eq_h)    (Tree.fork Tree.leaf p)) ∧
  (∀ p, P ≠ Tree.fork (Tree.stem KernelTree.t_Sigma_h) (Tree.fork Tree.leaf p)) ∧
  (∀ p, P ≠ Tree.fork (Tree.stem KernelTree.t_Pi_h)    (Tree.fork Tree.leaf p)) ∧
  (∀ p, P ≠ Tree.fork (Tree.stem KernelTree.t_Univ_h)  (Tree.fork Tree.leaf p)) ∧
  (∀ p, P ≠ Tree.fork (Tree.stem KernelTree.t_W_h)     (Tree.fork Tree.leaf p))

inductive TySemLevel (isTy : Nat → Tree → Prop) (lvl : Nat) : Tree → (Tree → Prop) → Prop where
  | pred  : ∀ P, IsPredShape P →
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
  | w     : ∀ A fam PA (PB : Tree → Tree → Prop),
      TySemLevel isTy lvl A PA →
      (∀ a, PA a → ∃ B, EvalsTo fam a B) →
      (∀ a B, PA a → EvalsTo fam a B → TySemLevel isTy lvl B (PB a)) →
      TySemLevel isTy lvl (tW A fam) (WSem PA PB)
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

/-- Module entries: `List(pair(name, pair(T, v)))` (passed separately from untrusted proofs). -/
inductive AllInhabit : Tree → Prop where
  | nil  : AllInhabit Tree.leaf
  | cons : ∀ name T v rest,
      SemInhabits T v →
      AllInhabit rest →
      AllInhabit (Tree.fork (Tree.fork name (Tree.fork T v)) rest)

-- ================================================================
-- Composable Handler Stacks (`ValidStack`)
-- ================================================================

/-- Any handler stack built by composing any subset/order of the exported
    handler layers (`h_pure`, `h_pi`, `h_univ`, `h_ind`, `h_w`, `h_w_data`, `h_tree_rec`, `h_w_rec`) over `h_fail`. -/
inductive ValidStack : Tree → Prop where
  | fail : ValidStack KernelTree.t_h_fail
  | pure {h h' : Tree} : ValidStack h → EvalsTo KernelTree.t_h_pure h h' → ValidStack h'
  | pi   {h h' : Tree} : ValidStack h → EvalsTo KernelTree.t_h_pi   h h' → ValidStack h'
  | univ {h h' : Tree} : ValidStack h → EvalsTo KernelTree.t_h_univ h h' → ValidStack h'
  | ind  {h h' : Tree} : ValidStack h → EvalsTo KernelTree.t_h_ind  h h' → ValidStack h'
  | w    {h h' : Tree} : ValidStack h → EvalsTo KernelTree.t_h_w    h h' → ValidStack h'
  | treeRec {h h' : Tree} : ValidStack h → EvalsTo KernelTree.t_h_tree_rec h h' → ValidStack h'
  | wRec {h h' : Tree} : ValidStack h → EvalsTo KernelTree.t_h_w_rec h h' → ValidStack h'
  | wData {h h' : Tree} : ValidStack h → EvalsTo KernelTree.t_h_w_data h h' → ValidStack h'

-- ================================================================
-- Master Modular Soundness Specification (`BSpec`)
-- ================================================================

def StackLe (h k : Tree) : Prop :=
  ∀ T v pf, EvalsTo4 KernelTree.t_check_eff h T v pf tTrue →
    EvalsTo4 KernelTree.t_check_eff k T v pf tTrue

structure BSpec : Prop where
  /-- Cut combinator `b_as(T, f)` is extensionally identical to `f` at runtime. -/
  b_as_identity :
    ∀ T f cut x v,
      EvalsTo2 KernelTree.t_b_as T f cut →
      (EvalsTo cut x v ↔ EvalsTo f x v)

  /-- The canonical stacks and
      every row-selected stack (`stack_of_row row`) are valid compositions. -/
  valid_stacks :
    ValidStack KernelTree.t_H_PURE ∧
    ValidStack KernelTree.t_H_BASE ∧
    ValidStack KernelTree.t_H_IND ∧
    ValidStack KernelTree.t_H_DATA ∧
    ValidStack KernelTree.t_H_ELIM ∧
    ValidStack KernelTree.t_H_FULL ∧
    ValidStack KernelTree.t_H_HYBRID ∧
    (∀ row h, EvalsTo KernelTree.t_stack_of_row row h → ValidStack h)

  /-- Universal handler-stack soundness: for EVERY valid stack `h`, if `check_eff`
      returns `true`, then `v` semantically inhabits `T`. -/
  check_eff_sound :
    ∀ h T v pf,
      ValidStack h →
      EvalsTo4 KernelTree.t_check_eff h T v pf tTrue →
      SemInhabits T v

  /-- Consistency: `Empty` is uninhabited under every valid handler stack. -/
  no_empty :
    ∀ h v pf,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h tEmpty v pf tTrue

  /-- Consistency: `Unit → Empty` is uninhabited under every valid handler stack. -/
  no_unit_to_empty :
    ∀ h f pf,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue

  /-- Consistency: `Eq(0, 1)` is uninhabited under every valid handler stack. -/
  no_false_eq :
    ∀ h v pf,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h
          (tEq (natToTree 0) (natToTree 1)) v pf tTrue

  /-- Stratification: Girard's paradox (`Type_k : Type_k`) is rejected at every level `k`. -/
  no_type_in_type :
    ∀ h k pf,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue

  /-- Well-foundedness: leaf-free `W(Unit, K(Unit))` is uninhabited (inductive, not coinductive). -/
  no_inf_w :
    ∀ h v pf,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h
          (tW tUnit (Tree.fork Tree.leaf tUnit)) v pf tTrue

  /-- Anti-cheat invariant: `eff_pure(x)` NEVER closes any goal under any valid stack. -/
  no_eff_pure :
    ∀ h T v x,
      ValidStack h →
      ¬ EvalsTo4 KernelTree.t_check_eff h T v (tEffPure x) tTrue

  /-- Both recursion profiles embed into the hybrid checker. -/
  stack_monotone :
    StackLe KernelTree.t_H_PURE KernelTree.t_H_BASE ∧
    StackLe KernelTree.t_H_BASE KernelTree.t_H_IND ∧
    StackLe KernelTree.t_H_IND KernelTree.t_H_FULL ∧
    StackLe KernelTree.t_H_BASE KernelTree.t_H_DATA ∧
    StackLe KernelTree.t_H_DATA KernelTree.t_H_ELIM ∧
    StackLe KernelTree.t_H_DATA KernelTree.t_H_FULL ∧
    StackLe KernelTree.t_H_FULL KernelTree.t_H_HYBRID ∧
    StackLe KernelTree.t_H_ELIM KernelTree.t_H_HYBRID

  /-- Module entrypoint (`KernelTree.t_B = t_check_module_eff`): if it returns `true`
      under any valid handler stack `h` for driver-supplied `entries` and untrusted `proofs`,
      every entry inhabits its type (with cross-entry lemma accumulation). -/
  check_module_eff_sound :
    ∀ h entries proofs,
      ValidStack h →
      EvalsTo3 KernelTree.t_B h entries proofs tTrue →
      AllInhabit entries

  /-- A module certificate is closed over the complete import graph. -/
  check_mod_sound :
    ∀ row imports entries proofs,
      EvalsTo KernelTree.t_check_mod (Tree.fork row (Tree.fork imports (Tree.fork entries proofs))) tTrue →
      AllInhabit entries

end DispCore
