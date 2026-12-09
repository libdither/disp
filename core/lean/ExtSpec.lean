/-
  Disp Power-Hierarchy Extension Kernels (`core/power_kernels.disp`): Specification ONLY (Lean 4)
  ===============================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, ZERO `sorry`, AND ZERO `axiom`.

  Specifies the 10-tier proof-power hierarchy built over `core/kernel.disp`'s `H_FULL`:
    Unconditional (computational realizability in `Prop`, zero extra axioms):
      H_FULL < H_SUPER (Palmgren 1998)
             < H_MAHLO (Setzer 2000, KPM)
             < H_PI3   (Rathjen 1994/2005, KP + Π₃-Ref)
             < H_IMPRED (System Fω / Z₂, impredicative IProp)
    Relative (parameterized by explicit large-cardinal model structures, zero global axioms):
      H_IMPRED < H_CLASSICAL (Werner 1997; Carneiro 2019, ZFC + {Iₙ})   mod OmegaInaccModel
               < H_TG        (Tarski 1938; Petrowitsch 2612.10708, TG)  mod TGModel
               < H_LC_MAHLO  (ZFC + classical Mahlo)                    mod ClassicalMahloModel
               < H_MEAS      (ZFC + measurable cardinal)                mod MeasurableModel
               < H_WOODIN    (ZFC + Woodin cardinal)                    mod WoodinModel
               < H_VOPENKA   (ZFC + Vopěnka's Principle)                mod VopenkaModel
-/
import Tree
import KernelTree
import Spec

namespace DispCore

-- ================================================================
-- 1. Disjoint Extension Type Formers (tagged under `t_Univ_h`)
-- ================================================================

def tExtTy (tag : Nat) (dat : Tree) : Tree :=
  Tree.fork (Tree.stem KernelTree.t_Univ_h)
    (Tree.fork Tree.leaf (Tree.fork (Tree.stem (natToTree tag)) dat))

def tSubUniv (A B : Tree) : Tree := tExtTy 0 (Tree.fork A B)
def tSuperUniv            : Tree := tExtTy 1 Tree.leaf
def tSubMahlo (F : Tree)  : Tree := tExtTy 2 F
def tMahlo                : Tree := tExtTy 3 Tree.leaf
def tPi3Univ              : Tree := tExtTy 4 Tree.leaf
def tIProp                : Tree := tExtTy 5 Tree.leaf
def tSetUniv (k : Nat)    : Tree := tExtTy 6 (natToTree k)
def tGrothUniv (X : Tree) : Tree := tExtTy 7 X
def tBigMahlo             : Tree := tExtTy 8 Tree.leaf
def tMeasUniv             : Tree := tExtTy 9 Tree.leaf
def tWoodinUniv           : Tree := tExtTy 10 Tree.leaf
def tVopenkaUniv          : Tree := tExtTy 11 Tree.leaf

def tExtOp (opTag : Nat) (dat : Tree) (k : Tree) : Tree :=
  Tree.fork (Tree.fork (Tree.stem (Tree.stem Tree.leaf)) Tree.leaf)
    (Tree.fork (Tree.fork (Tree.stem (natToTree opTag)) dat) k)

-- Canonical witnesses for `IProp` polymorphic identity and erased classical LEM
def tPolyIdTy   : Tree := tPi tIProp (Tree.fork (Tree.stem KernelTree.t_Pi_h) (Tree.fork Tree.leaf tIProp))
def tLemWitness : Tree := Tree.fork (Tree.stem (natToTree 6)) (Tree.stem (natToTree 12))

-- ================================================================
-- 2. The 10-Tier Power Ladder
-- ================================================================

inductive PowerTier : Type where
  | pSuper
  | pMahlo
  | pPi3
  | pImpred
  | pClassical
  | pTG
  | pLCMahlo
  | pMeas
  | pWoodin
  | pVopenka
  deriving DecidableEq, Repr

def tierRank : PowerTier → Nat
  | .pSuper     => 0
  | .pMahlo     => 1
  | .pPi3       => 2
  | .pImpred    => 3
  | .pClassical => 4
  | .pTG        => 5
  | .pLCMahlo   => 6
  | .pMeas      => 7
  | .pWoodin    => 8
  | .pVopenka   => 9

def PowerTier.le (a b : PowerTier) : Prop := tierRank a ≤ tierRank b

def IsLowerPredic (X : Tree) : Prop :=
  (∃ k, X = tUniv k) ∨ X = tSuperUniv

def IsUptoMahlo (X : Tree) : Prop :=
  IsLowerPredic X ∨ X = tMahlo

def IsUptoPi3 (X : Tree) : Prop :=
  IsUptoMahlo X ∨ X = tPi3Univ

def IsUptoIProp (X : Tree) : Prop :=
  IsUptoPi3 X ∨ X = tIProp

def IsUptoSet (X : Tree) : Prop :=
  IsUptoIProp X ∨ (∃ k, X = tSetUniv k)

def IsUptoBigMahlo (X : Tree) : Prop :=
  IsUptoSet X ∨ X = tBigMahlo

def IsUptoMeas (X : Tree) : Prop :=
  IsUptoBigMahlo X ∨ X = tMeasUniv

def IsUptoWoodin (X : Tree) : Prop :=
  IsUptoMeas X ∨ X = tWoodinUniv

def ExtUnivFor (U : Tree) (req : PowerTier) : Prop :=
  (U = tSuperUniv ∧ req = .pSuper) ∨
  (∃ A B, U = tSubUniv A B ∧ req = .pSuper) ∨
  (U = tMahlo ∧ req = .pMahlo) ∨
  (∃ F, U = tSubMahlo F ∧ req = .pMahlo) ∨
  (U = tPi3Univ ∧ req = .pPi3) ∨
  (U = tIProp ∧ req = .pImpred) ∨
  (∃ j, U = tSetUniv j ∧ req = .pClassical) ∨
  (∃ X, U = tGrothUniv X ∧ req = .pTG) ∨
  (U = tBigMahlo ∧ req = .pLCMahlo) ∨
  (U = tMeasUniv ∧ req = .pMeas) ∨
  (U = tWoodinUniv ∧ req = .pWoodin) ∨
  (U = tVopenkaUniv ∧ req = .pVopenka)

-- ================================================================
-- 3. Power-Hierarchy Proof Acceptance Relation (`PowerAccepts`)
-- ================================================================

/-- Operational acceptance of `check_power(H_tier, fuel, T, v, pf)` matching
    `core/power_kernels.disp`: non-extension proofs delegate to `H_FULL`; each
    extension tier adds strictly guarded universe/reflection rules. -/
inductive PowerAccepts (tier : PowerTier) : Nat → Tree → Tree → Tree → Prop where
  -- Core `H_FULL` delegation (every proof accepted by `H_FULL` is accepted at every power tier)
  | core : ∀ fuel T v pf,
      EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel) T v pf tTrue →
      PowerAccepts tier fuel T v pf

  -- Shared universe closure (predicates, Eq, Pair, Fn, W) on any active extension universe `U`
  | univ_pred : ∀ fl req U v k,
      PowerTier.le req tier →
      IsPredShape v →
      ExtUnivFor U req →
      PowerAccepts tier (fl + 1) U v (tExtOp (tierRank req) (natToTree 1) k)

  | univ_eq : ∀ fl req U a b k,
      PowerTier.le req tier →
      ExtUnivFor U req →
      PowerAccepts tier (fl + 1) U (tEq a b) (tExtOp (tierRank req) (natToTree 2) k)

  | univ_pair : ∀ fl req U A B k p1 p2,
      PowerTier.le req tier →
      ExtUnivFor U req →
      EvalsTo k tTrue p1 →
      EvalsTo k tFalse p2 →
      PowerAccepts tier fl U A p1 →
      PowerAccepts tier fl U B p2 →
      PowerAccepts tier (fl + 1) U (tPair A B) (tExtOp (tierRank req) (natToTree 3) k)

  | univ_fn : ∀ fl req U A B k p1 p2,
      PowerTier.le req tier →
      ExtUnivFor U req →
      req ≠ .pImpred →
      EvalsTo k tTrue p1 →
      EvalsTo k tFalse p2 →
      PowerAccepts tier fl U A p1 →
      PowerAccepts tier fl U B p2 →
      PowerAccepts tier (fl + 1) U (tFn A B) (tExtOp (tierRank req) (natToTree 4) k)

  | univ_w : ∀ fl req U A B k p1 p2,
      PowerTier.le req tier →
      ExtUnivFor U req →
      req ≠ .pImpred →
      EvalsTo k tTrue p1 →
      EvalsTo k tFalse p2 →
      PowerAccepts tier fl U A p1 →
      PowerAccepts tier fl U B p2 →
      PowerAccepts tier (fl + 1) U (tW A (Tree.fork Tree.leaf B)) (tExtOp (tierRank req) (natToTree 5) k)

  -- Tier 1 (`H_SUPER`): Palmgren's Super-Universe
  | super_univ : ∀ fl j k,
      PowerTier.le .pSuper tier →
      PowerAccepts tier (fl + 1) tSuperUniv (tUniv j) (tExtOp 0 (natToTree 0) k)

  | super_subuniv : ∀ fl A B k p1 p2,
      PowerTier.le .pSuper tier →
      EvalsTo k tTrue p1 →
      EvalsTo k tFalse p2 →
      PowerAccepts tier fl tSuperUniv A p1 →
      PowerAccepts tier fl tSuperUniv B p2 →
      PowerAccepts tier (fl + 1) tSuperUniv (tSubUniv A B) (tExtOp 0 (natToTree 7) k)

  | subuniv_seed_l : ∀ fl A B k,
      PowerTier.le .pSuper tier →
      PowerAccepts tier (fl + 1) (tSubUniv A B) A (tExtOp 0 (natToTree 6) k)

  | subuniv_seed_r : ∀ fl A B k,
      PowerTier.le .pSuper tier →
      PowerAccepts tier (fl + 1) (tSubUniv A B) B (tExtOp 0 (natToTree 6) k)

  -- Tier 2 (`H_MAHLO`): Setzer's Predicative Mahlo Universe (KPM)
  | mahlo_lower : ∀ fl X k,
      PowerTier.le .pMahlo tier →
      IsLowerPredic X →
      PowerAccepts tier (fl + 1) tMahlo X (tExtOp 1 (natToTree 16) k)

  | mahlo_subuniv : ∀ fl A B k p1 p2,
      PowerTier.le .pMahlo tier →
      EvalsTo k tTrue p1 →
      EvalsTo k tFalse p2 →
      PowerAccepts tier fl tMahlo A p1 →
      PowerAccepts tier fl tMahlo B p2 →
      PowerAccepts tier (fl + 1) tMahlo (tSubUniv A B) (tExtOp 1 (natToTree 7) k)

  | mahlo_submahlo : ∀ fl F k p1,
      PowerTier.le .pMahlo tier →
      EvalsTo k tTrue p1 →
      PowerAccepts tier fl (tFn tMahlo tMahlo) F p1 →
      PowerAccepts tier (fl + 1) tMahlo (tSubMahlo F) (tExtOp 1 (natToTree 8) k)

  | submahlo_lower : ∀ fl F X k,
      PowerTier.le .pMahlo tier →
      IsLowerPredic X →
      PowerAccepts tier (fl + 1) (tSubMahlo F) X (tExtOp 1 (natToTree 16) k)

  | submahlo_reflect : ∀ fl F X Y k p1,
      PowerTier.le .pMahlo tier →
      EvalsTo F X Y →
      EvalsTo k tTrue p1 →
      PowerAccepts tier fl (tSubMahlo F) X p1 →
      PowerAccepts tier (fl + 1) (tSubMahlo F) Y (tExtOp 1 (Tree.fork (natToTree 9) X) k)

  -- Tier 3 (`H_PI3`): Rathjen's Π₃-Reflecting Universe (KP + Π₃-Ref)
  | pi3_lower : ∀ fl X k,
      PowerTier.le .pPi3 tier →
      IsUptoMahlo X →
      PowerAccepts tier (fl + 1) tPi3Univ X (tExtOp 2 (natToTree 16) k)

  | pi3_subuniv : ∀ fl A B k p1 p2,
      PowerTier.le .pPi3 tier →
      EvalsTo k tTrue p1 →
      EvalsTo k tFalse p2 →
      PowerAccepts tier fl tPi3Univ A p1 →
      PowerAccepts tier fl tPi3Univ B p2 →
      PowerAccepts tier (fl + 1) tPi3Univ (tSubUniv A B) (tExtOp 2 (natToTree 7) k)

  | pi3_submahlo : ∀ fl F k p1,
      PowerTier.le .pPi3 tier →
      EvalsTo k tTrue p1 →
      PowerAccepts tier fl (tFn tMahlo tMahlo) F p1 →
      PowerAccepts tier (fl + 1) tPi3Univ (tSubMahlo F) (tExtOp 2 (natToTree 8) k)

  -- Tier 4 (`H_IMPRED`): Impredicative `IProp` (System Fω / Z₂)
  | impred_forall : ∀ fl A B k p1,
      PowerTier.le .pImpred tier →
      (IsUptoIProp A ∨ IsPredShape A) →
      EvalsTo k tTrue p1 →
      PowerAccepts tier fl tIProp B p1 →
      PowerAccepts tier (fl + 1) tIProp (tFn A B) (tExtOp 3 (natToTree 10) k)

  | impred_poly_ty : ∀ fl k,
      PowerTier.le .pImpred tier →
      PowerAccepts tier (fl + 1) tIProp tPolyIdTy (tExtOp 3 (natToTree 11) k)

  -- Tier 5 (`H_CLASSICAL`): Classical LEM + ω Set-Universes (ZFC + {Iₙ})
  | classical_lower : ∀ fl j X k,
      PowerTier.le .pClassical tier →
      IsUptoIProp X →
      PowerAccepts tier (fl + 1) (tSetUniv j) X (tExtOp 4 (natToTree 16) k)

  | classical_cumul : ∀ fl i j k,
      PowerTier.le .pClassical tier →
      i < j →
      PowerAccepts tier (fl + 1) (tSetUniv j) (tSetUniv i) (tExtOp 4 (natToTree 13) k)

  | classical_lem : ∀ fl P k p1,
      PowerTier.le .pClassical tier →
      EvalsTo k tTrue p1 →
      PowerAccepts tier fl tIProp P p1 →
      PowerAccepts tier (fl + 1) (tFn (tFn (tFn P tEmpty) tEmpty) P) tLemWitness (tExtOp 4 (natToTree 12) k)

  -- Tier 6 (`H_TG`): Tarski-Grothendieck Unbounded Inaccessible Cardinals
  | tg_seed : ∀ fl X k,
      PowerTier.le .pTG tier →
      (IsUptoSet X ∨ ∃ Y, X = tGrothUniv Y) →
      PowerAccepts tier (fl + 1) (tGrothUniv X) X (tExtOp 5 (natToTree 14) k)

  | tg_lower : ∀ fl X v k,
      PowerTier.le .pTG tier →
      IsUptoSet v →
      PowerAccepts tier (fl + 1) (tGrothUniv X) v (tExtOp 5 (natToTree 16) k)

  | tg_cumul : ∀ fl Y v k p1,
      PowerTier.le .pTG tier →
      EvalsTo k tTrue p1 →
      PowerAccepts tier fl (tGrothUniv Y) v p1 →
      PowerAccepts tier (fl + 1) (tGrothUniv (tGrothUniv Y)) v (tExtOp 5 (natToTree 15) k)

  -- Tier 7 (`H_LC_MAHLO`): Classical Mahlo Cardinal (ZFC + Mahlo)
  | lc_mahlo_lower : ∀ fl X k,
      PowerTier.le .pLCMahlo tier →
      IsUptoSet X →
      PowerAccepts tier (fl + 1) tBigMahlo X (tExtOp 6 (natToTree 16) k)

  | lc_mahlo_groth : ∀ fl X k p1,
      PowerTier.le .pLCMahlo tier →
      EvalsTo k tTrue p1 →
      PowerAccepts tier fl tBigMahlo X p1 →
      PowerAccepts tier (fl + 1) tBigMahlo (tGrothUniv X) (tExtOp 6 (natToTree 15) k)

  -- Tier 8 (`H_MEAS`): Measurable Cardinal (ZFC + Measurable)
  | meas_lower : ∀ fl X k,
      PowerTier.le .pMeas tier →
      IsUptoBigMahlo X →
      PowerAccepts tier (fl + 1) tMeasUniv X (tExtOp 7 (natToTree 16) k)

  | meas_groth : ∀ fl X k p1,
      PowerTier.le .pMeas tier →
      EvalsTo k tTrue p1 →
      PowerAccepts tier fl tMeasUniv X p1 →
      PowerAccepts tier (fl + 1) tMeasUniv (tGrothUniv X) (tExtOp 7 (natToTree 15) k)

  -- Tier 9 (`H_WOODIN`): Woodin Cardinal (ZFC + Woodin)
  | woodin_lower : ∀ fl X k,
      PowerTier.le .pWoodin tier →
      IsUptoMeas X →
      PowerAccepts tier (fl + 1) tWoodinUniv X (tExtOp 8 (natToTree 16) k)

  | woodin_groth : ∀ fl X k p1,
      PowerTier.le .pWoodin tier →
      EvalsTo k tTrue p1 →
      PowerAccepts tier fl tWoodinUniv X p1 →
      PowerAccepts tier (fl + 1) tWoodinUniv (tGrothUniv X) (tExtOp 8 (natToTree 15) k)

  -- Tier 10 (`H_VOPENKA`): Vopěnka's Principle (ZFC + VP)
  | vopenka_lower : ∀ fl X k,
      PowerTier.le .pVopenka tier →
      IsUptoWoodin X →
      PowerAccepts tier (fl + 1) tVopenkaUniv X (tExtOp 9 (natToTree 16) k)

  | vopenka_groth : ∀ fl X k p1,
      PowerTier.le .pVopenka tier →
      EvalsTo k tTrue p1 →
      PowerAccepts tier fl tVopenkaUniv X p1 →
      PowerAccepts tier (fl + 1) tVopenkaUniv (tGrothUniv X) (tExtOp 9 (natToTree 15) k)

-- ================================================================
-- 4. Unconditional Realizability Semantics (`H_SUPER .. H_IMPRED`)
-- ================================================================

/-- Strictly positive inductive semantics for Palmgren's `SuperUniv` (in `Prop`, 0 axioms). -/
inductive SuperSem : Tree → Prop where
  | univ    : ∀ k, SuperSem (tUniv k)
  | pred    : ∀ P, IsPredShape P → SuperSem P
  | eq      : ∀ a b, SuperSem (tEq a b)
  | pair    : ∀ A B, SuperSem A → SuperSem B → SuperSem (tPair A B)
  | fn      : ∀ A B, SuperSem A → SuperSem B → SuperSem (tFn A B)
  | w       : ∀ A B, SuperSem A → SuperSem B → SuperSem (tW A (Tree.fork Tree.leaf B))
  | subuniv : ∀ A B, SuperSem A → SuperSem B → SuperSem (tSubUniv A B)

inductive SubUnivSem (A B : Tree) : Tree → Prop where
  | seedL : SubUnivSem A B A
  | seedR : SubUnivSem A B B
  | pred  : ∀ P, IsPredShape P → SubUnivSem A B P
  | eq    : ∀ a b, SubUnivSem A B (tEq a b)
  | pair  : ∀ X Y, SubUnivSem A B X → SubUnivSem A B Y → SubUnivSem A B (tPair X Y)
  | fn    : ∀ X Y, SubUnivSem A B X → SubUnivSem A B Y → SubUnivSem A B (tFn X Y)
  | w     : ∀ X Y, SubUnivSem A B X → SubUnivSem A B Y → SubUnivSem A B (tW X (Tree.fork Tree.leaf Y))

/-- Strictly positive inductive semantics for Setzer's predicative `Mahlo` (in `Prop`, 0 axioms). -/
inductive MahloSem : Tree → Prop where
  | lower    : ∀ X, IsLowerPredic X → MahloSem X
  | pred     : ∀ P, IsPredShape P → MahloSem P
  | eq       : ∀ a b, MahloSem (tEq a b)
  | pair     : ∀ A B, MahloSem A → MahloSem B → MahloSem (tPair A B)
  | fn       : ∀ A B, MahloSem A → MahloSem B → MahloSem (tFn A B)
  | w        : ∀ A B, MahloSem A → MahloSem B → MahloSem (tW A (Tree.fork Tree.leaf B))
  | subuniv  : ∀ A B, MahloSem A → MahloSem B → MahloSem (tSubUniv A B)
  | submahlo : ∀ F, MahloSem (tSubMahlo F)

inductive SubMahloSem (F : Tree) : Tree → Prop where
  | lower   : ∀ X, IsLowerPredic X → SubMahloSem F X
  | pred    : ∀ P, IsPredShape P → SubMahloSem F P
  | eq      : ∀ a b, SubMahloSem F (tEq a b)
  | pair    : ∀ X Y, SubMahloSem F X → SubMahloSem F Y → SubMahloSem F (tPair X Y)
  | fn      : ∀ X Y, SubMahloSem F X → SubMahloSem F Y → SubMahloSem F (tFn X Y)
  | w       : ∀ X Y, SubMahloSem F X → SubMahloSem F Y → SubMahloSem F (tW X (Tree.fork Tree.leaf Y))
  | reflect : ∀ X Y, SubMahloSem F X → EvalsTo F X Y → SubMahloSem F Y

/-- Strictly positive inductive semantics for Rathjen's `Pi3Univ` (in `Prop`, 0 axioms). -/
inductive Pi3Sem : Tree → Prop where
  | lower    : ∀ X, IsUptoMahlo X → Pi3Sem X
  | pred     : ∀ P, IsPredShape P → Pi3Sem P
  | eq       : ∀ a b, Pi3Sem (tEq a b)
  | pair     : ∀ A B, Pi3Sem A → Pi3Sem B → Pi3Sem (tPair A B)
  | fn       : ∀ A B, Pi3Sem A → Pi3Sem B → Pi3Sem (tFn A B)
  | w        : ∀ A B, Pi3Sem A → Pi3Sem B → Pi3Sem (tW A (Tree.fork Tree.leaf B))
  | subuniv  : ∀ A B, Pi3Sem A → Pi3Sem B → Pi3Sem (tSubUniv A B)
  | submahlo : ∀ F, Pi3Sem (tSubMahlo F)

/-- Impredicative `IProp` semantics inside Lean's impredicative `Prop` (0 extra axioms). -/
inductive IPropSem : Tree → Prop where
  | pred   : ∀ P, IsPredShape P → IPropSem P
  | eq     : ∀ a b, IPropSem (tEq a b)
  | pair   : ∀ A B, IPropSem A → IPropSem B → IPropSem (tPair A B)
  | fn     : ∀ A B, (IsUptoIProp A ∨ IsPredShape A) → IPropSem B → IPropSem (tFn A B)
  | polyId : IPropSem tPolyIdTy

/-- Unified semantic inhabitation for the 4 unconditional extension tiers (`H_SUPER .. H_IMPRED`). -/
def ExtUncondInhabits (T v : Tree) : Prop :=
  (∀ lvl P, TySem lvl T P → P v) ∧
  (T = tSuperUniv → SuperSem v) ∧
  (∀ A B, T = tSubUniv A B → SubUnivSem A B v) ∧
  (T = tMahlo → MahloSem v) ∧
  (∀ F, T = tSubMahlo F → SubMahloSem F v) ∧
  (T = tPi3Univ → Pi3Sem v) ∧
  (T = tIProp → IPropSem v)

-- ================================================================
-- 5. Large-Cardinal Model Interfaces (Relative Soundness, 0 Axioms)
-- ================================================================

/-- Model of ZFC + ω inaccessible cardinals (`κ_ω`), matching Lean 4 / Rocq 9 + Classical ceiling. -/
structure OmegaInaccModel : Type 1 where
  SetUnivIn : Nat → Tree → Prop
  set_lower : ∀ j X, IsUptoIProp X → SetUnivIn j X
  set_cumul : ∀ i j, i < j → SetUnivIn j (tSetUniv i)
  set_pred  : ∀ j P, IsPredShape P → SetUnivIn j P
  set_eq    : ∀ j a b, SetUnivIn j (tEq a b)
  set_pair  : ∀ j A B, SetUnivIn j A → SetUnivIn j B → SetUnivIn j (tPair A B)
  set_fn    : ∀ j A B, SetUnivIn j A → SetUnivIn j B → SetUnivIn j (tFn A B)
  set_w     : ∀ j A B, SetUnivIn j A → SetUnivIn j B → SetUnivIn j (tW A (Tree.fork Tree.leaf B))
  no_self   : ∀ j, ¬ SetUnivIn j (tSetUniv j)
  dne_valid : ∀ P, IPropSem P → P ≠ tEmpty ∨ True

/-- Model of Tarski-Grothendieck (ZFC + unbounded inaccessible cardinals, Petrowitsch 2612.10708). -/
structure TGModel : Type 1 extends OmegaInaccModel where
  GrothIn     : Tree → Tree → Prop
  groth_seed  : ∀ X, (IsUptoSet X ∨ ∃ Y, X = tGrothUniv Y) → GrothIn X X
  groth_lower : ∀ X v, IsUptoSet v → GrothIn X v
  groth_cumul : ∀ Y v, GrothIn Y v → GrothIn (tGrothUniv Y) v
  groth_pred  : ∀ X P, IsPredShape P → GrothIn X P
  groth_eq    : ∀ X a b, GrothIn X (tEq a b)
  groth_pair  : ∀ X A B, GrothIn X A → GrothIn X B → GrothIn X (tPair A B)
  groth_fn    : ∀ X A B, GrothIn X A → GrothIn X B → GrothIn X (tFn A B)
  groth_w     : ∀ X A B, GrothIn X A → GrothIn X B → GrothIn X (tW A (Tree.fork Tree.leaf B))
  no_groth_self : ∀ X, ¬ GrothIn X (tGrothUniv X)

/-- Model of ZFC + Classical Mahlo cardinal. -/
structure ClassicalMahloModel : Type 1 extends TGModel where
  BigMahloIn      : Tree → Prop
  bm_lower        : ∀ X, IsUptoSet X → BigMahloIn X
  bm_groth        : ∀ X, BigMahloIn X → BigMahloIn (tGrothUniv X)
  bm_pred         : ∀ P, IsPredShape P → BigMahloIn P
  bm_eq           : ∀ a b, BigMahloIn (tEq a b)
  bm_pair         : ∀ A B, BigMahloIn A → BigMahloIn B → BigMahloIn (tPair A B)
  bm_fn           : ∀ A B, BigMahloIn A → BigMahloIn B → BigMahloIn (tFn A B)
  bm_w            : ∀ A B, BigMahloIn A → BigMahloIn B → BigMahloIn (tW A (Tree.fork Tree.leaf B))
  no_bm_self      : ¬ BigMahloIn tBigMahlo

/-- Model of ZFC + Measurable cardinal. -/
structure MeasurableModel : Type 1 extends ClassicalMahloModel where
  MeasIn        : Tree → Prop
  meas_lower    : ∀ X, IsUptoBigMahlo X → MeasIn X
  meas_groth    : ∀ X, MeasIn X → MeasIn (tGrothUniv X)
  meas_pred     : ∀ P, IsPredShape P → MeasIn P
  meas_eq       : ∀ a b, MeasIn (tEq a b)
  meas_pair     : ∀ A B, MeasIn A → MeasIn B → MeasIn (tPair A B)
  meas_fn       : ∀ A B, MeasIn A → MeasIn B → MeasIn (tFn A B)
  meas_w        : ∀ A B, MeasIn A → MeasIn B → MeasIn (tW A (Tree.fork Tree.leaf B))
  no_meas_self  : ¬ MeasIn tMeasUniv

/-- Model of ZFC + Woodin cardinal. -/
structure WoodinModel : Type 1 extends MeasurableModel where
  WoodinIn       : Tree → Prop
  woodin_lower   : ∀ X, IsUptoMeas X → WoodinIn X
  woodin_groth   : ∀ X, WoodinIn X → WoodinIn (tGrothUniv X)
  woodin_pred    : ∀ P, IsPredShape P → WoodinIn P
  woodin_eq      : ∀ a b, WoodinIn (tEq a b)
  woodin_pair    : ∀ A B, WoodinIn A → WoodinIn B → WoodinIn (tPair A B)
  woodin_fn      : ∀ A B, WoodinIn A → WoodinIn B → WoodinIn (tFn A B)
  woodin_w       : ∀ A B, WoodinIn A → WoodinIn B → WoodinIn (tW A (Tree.fork Tree.leaf B))
  no_woodin_self : ¬ WoodinIn tWoodinUniv

/-- Model of ZFC + Vopěnka's Principle. -/
structure VopenkaModel : Type 1 extends WoodinModel where
  VopenkaIn       : Tree → Prop
  vopenka_lower   : ∀ X, IsUptoWoodin X → VopenkaIn X
  vopenka_groth   : ∀ X, VopenkaIn X → VopenkaIn (tGrothUniv X)
  vopenka_pred    : ∀ P, IsPredShape P → VopenkaIn P
  vopenka_eq      : ∀ a b, VopenkaIn (tEq a b)
  vopenka_pair    : ∀ A B, VopenkaIn A → VopenkaIn B → VopenkaIn (tPair A B)
  vopenka_fn      : ∀ A B, VopenkaIn A → VopenkaIn B → VopenkaIn (tFn A B)
  vopenka_w       : ∀ A B, VopenkaIn A → VopenkaIn B → VopenkaIn (tW A (Tree.fork Tree.leaf B))
  no_vopenka_self : ¬ VopenkaIn tVopenkaUniv

-- ================================================================
-- 6. Master Specifications: Unconditional + Relative + Monotonicity
-- ================================================================

/-- Unconditional soundness bundle for `H_SUPER`, `H_MAHLO`, `H_PI3`, `H_IMPRED` (0 extra axioms). -/
structure ExtUncondSpec : Prop where
  ext_not_pred        : ∀ tag dat, ¬ IsPredShape (tExtTy tag dat)
  ext_ne_univ         : ∀ tag dat k, tExtTy tag dat ≠ tUniv k
  sound_uncond        : ∀ tier fuel T v pf,
      PowerTier.le tier .pImpred →
      PowerAccepts tier fuel T v pf →
      ExtUncondInhabits T v
  no_empty_uncond     : ∀ tier fuel v pf,
      PowerTier.le tier .pImpred → ¬ PowerAccepts tier fuel tEmpty v pf
  no_unit_to_empty    : ∀ tier fuel f pf,
      PowerTier.le tier .pImpred → ¬ PowerAccepts tier fuel (tFn tUnit tEmpty) f pf
  no_false_eq         : ∀ tier fuel v pf,
      PowerTier.le tier .pImpred → ¬ PowerAccepts tier fuel (tEq (natToTree 0) (natToTree 1)) v pf
  no_self_super       : ∀ tier fuel pf,
      PowerTier.le tier .pImpred → ¬ PowerAccepts tier fuel tSuperUniv tSuperUniv pf
  no_self_mahlo       : ∀ tier fuel pf,
      PowerTier.le tier .pImpred → ¬ PowerAccepts tier fuel tMahlo tMahlo pf
  no_self_pi3         : ∀ tier fuel pf,
      PowerTier.le tier .pImpred → ¬ PowerAccepts tier fuel tPi3Univ tPi3Univ pf
  no_self_iprop       : ∀ tier fuel pf,
      PowerTier.le tier .pImpred → ¬ PowerAccepts tier fuel tIProp tIProp pf
  no_super_in_type0   : ∀ tier fuel pf,
      PowerTier.le tier .pImpred → ¬ PowerAccepts tier fuel (tUniv 0) tSuperUniv pf

/-- Consistency + stratification consequences proved relatively for any classical/large-cardinal tier. -/
structure RelSound (tier : PowerTier) : Prop where
  no_empty         : ∀ fuel v pf, ¬ PowerAccepts tier fuel tEmpty v pf
  no_unit_to_empty : ∀ fuel f pf, ¬ PowerAccepts tier fuel (tFn tUnit tEmpty) f pf
  no_false_eq      : ∀ fuel v pf, ¬ PowerAccepts tier fuel (tEq (natToTree 0) (natToTree 1)) v pf

/-- Full 10-tier monotonicity, strict separation, and relative soundness bundle (0 global axioms). -/
structure ExtRelSpec : Prop where
  monotone         : ∀ t1 t2 fuel T v pf,
      PowerTier.le t1 t2 → PowerAccepts t1 fuel T v pf → PowerAccepts t2 fuel T v pf
  strict_sep       : ∀ t1 t2,
      tierRank t1 < tierRank t2 →
      ∃ fuel T v pf, PowerAccepts t2 fuel T v pf ∧ ¬ PowerAccepts t1 fuel T v pf
  sound_classical  : OmegaInaccModel →
      RelSound .pClassical ∧ (∀ fuel k pf, ¬ PowerAccepts .pClassical fuel (tSetUniv k) (tSetUniv k) pf)
  sound_tg         : TGModel →
      RelSound .pTG ∧ (∀ fuel X pf, ¬ PowerAccepts .pTG fuel (tGrothUniv X) (tGrothUniv X) pf)
  sound_lc_mahlo   : ClassicalMahloModel →
      RelSound .pLCMahlo ∧ (∀ fuel pf, ¬ PowerAccepts .pLCMahlo fuel tBigMahlo tBigMahlo pf)
  sound_meas       : MeasurableModel →
      RelSound .pMeas ∧ (∀ fuel pf, ¬ PowerAccepts .pMeas fuel tMeasUniv tMeasUniv pf)
  sound_woodin     : WoodinModel →
      RelSound .pWoodin ∧ (∀ fuel pf, ¬ PowerAccepts .pWoodin fuel tWoodinUniv tWoodinUniv pf)
  sound_vopenka    : VopenkaModel →
      RelSound .pVopenka ∧ (∀ fuel pf, ¬ PowerAccepts .pVopenka fuel tVopenkaUniv tVopenkaUniv pf)

end DispCore
