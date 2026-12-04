/-
  Disp Verified Seed (`T_0`): Theorem Specification ONLY (Lean 4)
  ===============================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `sorry`.
  It states the exact semantic model of `seed/seed.disp`'s closed type universe
  and the exact soundness contract (`SeedSpec`) over the exported tree
  `SeedTree.t_seed_T0` (`seed_check_module`) and `SeedTree.t_seed_check`.

  All supporting lemmas, reverse-HOAS lifting combinators, and proofs live in
  `Proofs.lean`.
-/
import Tree
import SeedTree

namespace DispSeed

-- ================================================================
-- Closed Seed Type Descriptors (exact match to `seed/seed.disp` tags 0..8)
-- ================================================================

def tAny   : Tree := Tree.fork (natToTree 0) Tree.leaf
def tEmpty : Tree := Tree.fork (natToTree 1) Tree.leaf
def tUnit  : Tree := Tree.fork (natToTree 2) Tree.leaf
def tBool  : Tree := Tree.fork (natToTree 3) Tree.leaf
def tNat   : Tree := Tree.fork (natToTree 4) Tree.leaf
def tTree  : Tree := Tree.fork (natToTree 5) Tree.leaf

def tEq    (a b : Tree)   : Tree := Tree.fork (natToTree 6) (Tree.fork a b)
def tSigma (A fam : Tree) : Tree := Tree.fork (natToTree 7) (Tree.fork A fam)
def tPi    (A fam : Tree) : Tree := Tree.fork (natToTree 8) (Tree.fork A fam)

def tPair (A B : Tree) : Tree := tSigma A (Tree.fork Tree.leaf B)
def tFn   (A B : Tree) : Tree := tPi    A (Tree.fork Tree.leaf B)

-- ================================================================
-- Semantic Realizability of Closed Seed Types (strictly positive)
-- ================================================================

inductive TySem : Tree → (Tree → Prop) → Prop where
  | any   : TySem tAny   (fun _ => True)
  | empty : TySem tEmpty (fun _ => False)
  | unit  : TySem tUnit  (fun v => v = Tree.leaf)
  | bool  : TySem tBool  (fun v => v = tTrue ∨ v = tFalse)
  | nat   : TySem tNat   (fun v => ∃ n, v = natToTree n)
  | tree  : TySem tTree  (fun _ => True)
  | eq    : ∀ a b, TySem (tEq a b) (fun v => v = Tree.leaf ∧ a = b)
  | sigma : ∀ A fam PA (PB : Tree → Tree → Prop),
      TySem A PA →
      (∀ a, PA a → ∃ B, EvalsTo fam a B) →
      (∀ a B, PA a → EvalsTo fam a B → TySem B (PB a)) →
      TySem (tSigma A fam)
        (fun v => ∃ v1 v2, v = Tree.fork v1 v2 ∧ PA v1 ∧ PB v1 v2)
  | pi    : ∀ A fam PA (PB : Tree → Tree → Prop),
      TySem A PA →
      (∀ a, PA a → ∃ B, EvalsTo fam a B) →
      (∀ a B, PA a → EvalsTo fam a B → TySem B (PB a)) →
      TySem (tPi A fam)
        (fun f => ∀ a, PA a → ∃ y, EvalsTo f a y ∧ PB a y)

def SemInhabits (T v : Tree) : Prop :=
  ∀ P, TySem T P → P v

inductive AllInhabit : Tree → Prop where
  | nil  : AllInhabit Tree.leaf
  | cons : ∀ name T v rest,
      SemInhabits T v →
      AllInhabit rest →
      AllInhabit (Tree.fork (Tree.fork name (Tree.fork T v)) rest)

-- ================================================================
-- Master Soundness Specification for `SeedTree.t_seed_T0`
-- ================================================================

structure SeedSpec : Prop where
  /-- Cut combinator `seed_as(T, f)` is extensionally identical to `f` at runtime. -/
  seed_as_identity :
    ∀ T f cut x v,
      EvalsTo2 SeedTree.t_seed_as T f cut →
      (EvalsTo cut x v ↔ EvalsTo f x v)

  /-- Core soundness: if exported `t_seed_check` returns `true`, `v` semantically inhabits `T`. -/
  seed_check_sound :
    ∀ depth fuel T v,
      EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) T v tTrue →
      SemInhabits T v

  /-- Direct consistency corollary: `Empty` is uninhabited. -/
  seed_no_empty :
    ∀ depth fuel v,
      ¬ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) tEmpty v tTrue

  /-- Direct consistency corollary: `Unit → Empty` is uninhabited. -/
  seed_no_unit_to_empty :
    ∀ depth fuel f,
      ¬ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel) (tFn tUnit tEmpty) f tTrue

  /-- Direct consistency corollary: `Eq(0, 1)` is uninhabited. -/
  seed_no_false_eq :
    ∀ depth fuel v,
      ¬ EvalsTo4 SeedTree.t_seed_check (natToTree depth) (natToTree fuel)
          (tEq (natToTree 0) (natToTree 1)) v tTrue

  /-- Module entrypoint (`T_0`): if exported `t_seed_T0` returns `true`, every entry inhabits its type. -/
  seed_check_module_sound :
    ∀ depth fuel entries,
      EvalsTo3 SeedTree.t_seed_T0 (natToTree depth) (natToTree fuel) entries tTrue →
      AllInhabit entries

end DispSeed
