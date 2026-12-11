/-
  Disp Power-Hierarchy Extension Kernels (`core/power_kernels.disp`): Specification ONLY (Lean 4)
  ===============================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, ZERO `sorry`, AND ZERO `axiom`.

  Specifies the 10-tier proof-power hierarchy built directly over `core/kernel.disp`'s
  `eff_engine` (`check_eff`) via composable `Frame` handlers in `core/power_kernels.disp`,
  verified directly on the exported binary trees in `ExtTree.lean`:
    Unconditional (computational realizability in `Prop`, zero extra axioms):
      H_FULL < H_SUPER  (Palmgren 1998 — SuperUniv & SubUniv)
             < H_MAHLO  (Setzer 2000 — Mahlo & SubMahlo, KPM)
             < H_PI3    (Rathjen 1994/2005 — Pi3Univ, KP + Π₃-Ref)
             < H_IMPRED (Girard 1972; Coquand–Huet 1988 — impredicative IProp)
    Relative (parameterized by explicit large-cardinal model records, zero global axioms):
      H_IMPRED < H_CLASSICAL (Werner 1997; Carneiro 2019, ZFC + {Iₙ})   mod OmegaInaccModel
               < H_TG        (Tarski 1938; Petrowitsch 2612.10708, TG)  mod TGModel
               < H_LC_MAHLO  (ZFC + classical Mahlo)                    mod ClassicalMahloModel
               < H_MEAS      (ZFC + measurable cardinal)                mod MeasurableModel
               < H_WOODIN    (ZFC + Woodin cardinal)                    mod WoodinModel
               < H_VOPENKA   (ZFC + Vopěnka's Principle)                mod VopenkaModel
-/
import Tree
import KernelTree
import ExtTree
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

/-- Canonical erased classical double-negation witness (`lem_witness` in `core/power_kernels.disp`). -/
def tLemWitness : Tree :=
  Tree.fork (Tree.stem (natToTree 6)) (Tree.stem (natToTree 12))

-- ================================================================
-- 2. The 10-Tier Power Ladder (Direct Compiled Binary Trees)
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

def tierHandler : PowerTier → Tree
  | .pSuper     => ExtTree.t_H_SUPER
  | .pMahlo     => ExtTree.t_H_MAHLO
  | .pPi3       => ExtTree.t_H_PI3
  | .pImpred    => ExtTree.t_H_IMPRED
  | .pClassical => ExtTree.t_H_CLASSICAL
  | .pTG        => ExtTree.t_H_TG
  | .pLCMahlo   => ExtTree.t_H_LC_MAHLO
  | .pMeas      => ExtTree.t_H_MEAS
  | .pWoodin    => ExtTree.t_H_WOODIN
  | .pVopenka   => ExtTree.t_H_VOPENKA

/-- Operational acceptance of the ACTUAL compiled `core/power_kernels.disp` handler
    tree running directly inside `core/kernel.disp`'s `check_eff` (`eff_engine`). -/
def PowerChecks (tier : PowerTier) (fuel : Nat) (T v pf : Tree) : Prop :=
  EvalsTo5 KernelTree.t_check_eff (tierHandler tier) (natToTree fuel) T v pf tTrue

-- ================================================================
-- 3. Tier Stratification Predicates & Unconditional Realizability
-- ================================================================

def CoreElem (A a : Tree) : Prop :=
  ∃ lvl P, TySem lvl A P ∧ P a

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

/-- Strictly positive inductive semantics for Palmgren's `SuperUniv` (in `Prop`, 0 axioms). -/
inductive SuperSem : Tree → Prop where
  | univ    : ∀ k, SuperSem (tUniv k)
  | pred    : ∀ P, IsPredShape P → SuperSem P
  | eq      : ∀ a b, SuperSem (tEq a b)
  | sigma   : ∀ A F, SuperSem A → (∀ a B, CoreElem A a → EvalsTo F a B → SuperSem B) → SuperSem (tSigma A F)
  | pi      : ∀ A F, SuperSem A → (∀ a B, CoreElem A a → EvalsTo F a B → SuperSem B) → SuperSem (tPi A F)
  | w       : ∀ A F, SuperSem A → (∀ a B, CoreElem A a → EvalsTo F a B → SuperSem B) → SuperSem (tW A F)
  | subuniv : ∀ A B, SuperSem A → SuperSem B → SuperSem (tSubUniv A B)

inductive SubUnivSem (X Y : Tree) : Tree → Prop where
  | seedL : SubUnivSem X Y X
  | seedR : SubUnivSem X Y Y
  | pred  : ∀ P, IsPredShape P → SubUnivSem X Y P
  | eq    : ∀ a b, SubUnivSem X Y (tEq a b)
  | sigma : ∀ A F, SubUnivSem X Y A → (∀ a B, CoreElem A a → EvalsTo F a B → SubUnivSem X Y B) → SubUnivSem X Y (tSigma A F)
  | pi    : ∀ A F, SubUnivSem X Y A → (∀ a B, CoreElem A a → EvalsTo F a B → SubUnivSem X Y B) → SubUnivSem X Y (tPi A F)
  | w     : ∀ A F, SubUnivSem X Y A → (∀ a B, CoreElem A a → EvalsTo F a B → SubUnivSem X Y B) → SubUnivSem X Y (tW A F)

/-- Strictly positive inductive semantics for Setzer's predicative `Mahlo` (in `Prop`, 0 axioms). -/
inductive MahloSem : Tree → Prop where
  | lower    : ∀ X, IsLowerPredic X → MahloSem X
  | pred     : ∀ P, IsPredShape P → MahloSem P
  | eq       : ∀ a b, MahloSem (tEq a b)
  | sigma    : ∀ A F, MahloSem A →
      (∀ a B, (CoreElem A a ∨ (A = tSuperUniv ∧ SuperSem a)) → EvalsTo F a B → MahloSem B) →
      MahloSem (tSigma A F)
  | pi       : ∀ A F, MahloSem A →
      (∀ a B, (CoreElem A a ∨ (A = tSuperUniv ∧ SuperSem a)) → EvalsTo F a B → MahloSem B) →
      MahloSem (tPi A F)
  | w        : ∀ A F, MahloSem A →
      (∀ a B, (CoreElem A a ∨ (A = tSuperUniv ∧ SuperSem a)) → EvalsTo F a B → MahloSem B) →
      MahloSem (tW A F)
  | subuniv  : ∀ A B, MahloSem A → MahloSem B → MahloSem (tSubUniv A B)
  | submahlo : ∀ F, MahloSem (tSubMahlo F)

inductive SubMahloSem (F : Tree) : Tree → Prop where
  | lower   : ∀ X, IsLowerPredic X → SubMahloSem F X
  | pred    : ∀ P, IsPredShape P → SubMahloSem F P
  | eq      : ∀ a b, SubMahloSem F (tEq a b)
  | sigma   : ∀ A G, SubMahloSem F A →
      (∀ a B, (CoreElem A a ∨ (A = tSuperUniv ∧ SuperSem a)) → EvalsTo G a B → SubMahloSem F B) →
      SubMahloSem F (tSigma A G)
  | pi      : ∀ A G, SubMahloSem F A →
      (∀ a B, (CoreElem A a ∨ (A = tSuperUniv ∧ SuperSem a)) → EvalsTo G a B → SubMahloSem F B) →
      SubMahloSem F (tPi A G)
  | w       : ∀ A G, SubMahloSem F A →
      (∀ a B, (CoreElem A a ∨ (A = tSuperUniv ∧ SuperSem a)) → EvalsTo G a B → SubMahloSem F B) →
      SubMahloSem F (tW A G)
  | reflect : ∀ X Y, SubMahloSem F X → EvalsTo F X Y → SubMahloSem F Y

/-- Strictly positive inductive semantics for Rathjen's `Pi3Univ` (in `Prop`, 0 axioms). -/
inductive Pi3Sem : Tree → Prop where
  | lower    : ∀ X, IsUptoMahlo X → Pi3Sem X
  | pred     : ∀ P, IsPredShape P → Pi3Sem P
  | eq       : ∀ a b, Pi3Sem (tEq a b)
  | sigma    : ∀ A F, Pi3Sem A →
      (∀ a B, (CoreElem A a ∨ (A = tSuperUniv ∧ SuperSem a) ∨ (A = tMahlo ∧ MahloSem a)) →
        EvalsTo F a B → Pi3Sem B) →
      Pi3Sem (tSigma A F)
  | pi       : ∀ A F, Pi3Sem A →
      (∀ a B, (CoreElem A a ∨ (A = tSuperUniv ∧ SuperSem a) ∨ (A = tMahlo ∧ MahloSem a)) →
        EvalsTo F a B → Pi3Sem B) →
      Pi3Sem (tPi A F)
  | w        : ∀ A F, Pi3Sem A →
      (∀ a B, (CoreElem A a ∨ (A = tSuperUniv ∧ SuperSem a) ∨ (A = tMahlo ∧ MahloSem a)) →
        EvalsTo F a B → Pi3Sem B) →
      Pi3Sem (tW A F)
  | subuniv  : ∀ A B, Pi3Sem A → Pi3Sem B → Pi3Sem (tSubUniv A B)
  | submahlo : ∀ F, Pi3Sem (tSubMahlo F)

/-- Impredicative `IProp` semantics inside Lean's impredicative `Prop` (0 extra axioms). -/
inductive IPropSem : Tree → Prop where
  | pred  : ∀ P, IsPredShape P → IPropSem P
  | eq    : ∀ a b, IPropSem (tEq a b)
  | sigma : ∀ A F, IPropSem A →
      (∀ a B, CoreElem A a → EvalsTo F a B → IPropSem B) →
      IPropSem (tSigma A F)
  | pi    : ∀ A F,
      (∀ a B, (CoreElem A a ∨ (A = tSuperUniv ∧ SuperSem a) ∨ (A = tMahlo ∧ MahloSem a) ∨
               (A = tPi3Univ ∧ Pi3Sem a) ∨ (A = tIProp ∧ IsPredShape a)) →
        EvalsTo F a B → IPropSem B) →
      IPropSem (tPi A F)

/-- Unified semantic inhabitation for the 4 unconditional extension tiers (`H_SUPER .. H_IMPRED`). -/
def ExtUncondInhabits (T v : Tree) : Prop :=
  SemInhabits T v ∧
  (T = tSuperUniv → SuperSem v) ∧
  (∀ A B, T = tSubUniv A B → SubUnivSem A B v) ∧
  (T = tMahlo → MahloSem v) ∧
  (∀ F, T = tSubMahlo F → SubMahloSem F v) ∧
  (T = tPi3Univ → Pi3Sem v) ∧
  (T = tIProp → IPropSem v)

-- ================================================================
-- 4. Large-Cardinal Model Interfaces (Relative Soundness, 0 Axioms)
-- ================================================================

/-- Model of ZFC + ω inaccessible cardinals (`κ_ω`), matching Lean 4 / Rocq 9 + Classical ceiling.
    Carries genuine classical excluded middle (`em`) as a model hypothesis, never a global axiom. -/
structure OmegaInaccModel : Type 1 where
  em        : ∀ Q : Prop, Q ∨ ¬ Q
  SetUnivIn : Nat → Tree → Prop
  set_lower : ∀ j X, IsUptoIProp X → SetUnivIn j X
  set_cumul : ∀ i j, i < j → SetUnivIn j (tSetUniv i)
  set_pred  : ∀ j P, IsPredShape P → SetUnivIn j P
  set_eq    : ∀ j a b, SetUnivIn j (tEq a b)
  set_sigma : ∀ j A F, SetUnivIn j A → (∀ a B, CoreElem A a → EvalsTo F a B → SetUnivIn j B) → SetUnivIn j (tSigma A F)
  set_pi    : ∀ j A F, SetUnivIn j A → (∀ a B, CoreElem A a → EvalsTo F a B → SetUnivIn j B) → SetUnivIn j (tPi A F)
  set_w     : ∀ j A F, SetUnivIn j A → (∀ a B, CoreElem A a → EvalsTo F a B → SetUnivIn j B) → SetUnivIn j (tW A F)
  no_self   : ∀ j, ¬ SetUnivIn j (tSetUniv j)

/-- Model of Tarski–Grothendieck (ZFC + unbounded inaccessible cardinals, Petrowitsch 2612.10708). -/
structure TGModel : Type 1 extends OmegaInaccModel where
  GrothIn       : Tree → Tree → Prop
  groth_seed    : ∀ X, (IsUptoSet X ∨ ∃ Y, X = tGrothUniv Y) → GrothIn X X
  groth_lower   : ∀ X v, IsUptoSet v → GrothIn X v
  groth_cumul   : ∀ Y v, GrothIn Y v → GrothIn (tGrothUniv Y) v
  groth_pred    : ∀ X P, IsPredShape P → GrothIn X P
  groth_eq      : ∀ X a b, GrothIn X (tEq a b)
  groth_sigma   : ∀ X A F, GrothIn X A → (∀ a B, CoreElem A a → EvalsTo F a B → GrothIn X B) → GrothIn X (tSigma A F)
  groth_pi      : ∀ X A F, GrothIn X A → (∀ a B, CoreElem A a → EvalsTo F a B → GrothIn X B) → GrothIn X (tPi A F)
  groth_w       : ∀ X A F, GrothIn X A → (∀ a B, CoreElem A a → EvalsTo F a B → GrothIn X B) → GrothIn X (tW A F)
  no_groth_self : ∀ X, ¬ GrothIn X (tGrothUniv X)

/-- Model of ZFC + Classical Mahlo cardinal. -/
structure ClassicalMahloModel : Type 1 extends TGModel where
  BigMahloIn : Tree → Prop
  bm_lower   : ∀ X, IsUptoSet X → BigMahloIn X
  bm_groth   : ∀ X, BigMahloIn X → BigMahloIn (tGrothUniv X)
  bm_pred    : ∀ P, IsPredShape P → BigMahloIn P
  bm_eq      : ∀ a b, BigMahloIn (tEq a b)
  bm_sigma   : ∀ A F, BigMahloIn A → (∀ a B, CoreElem A a → EvalsTo F a B → BigMahloIn B) → BigMahloIn (tSigma A F)
  bm_pi      : ∀ A F, BigMahloIn A → (∀ a B, CoreElem A a → EvalsTo F a B → BigMahloIn B) → BigMahloIn (tPi A F)
  bm_w       : ∀ A F, BigMahloIn A → (∀ a B, CoreElem A a → EvalsTo F a B → BigMahloIn B) → BigMahloIn (tW A F)
  no_bm_self : ¬ BigMahloIn tBigMahlo

/-- Model of ZFC + Measurable cardinal. -/
structure MeasurableModel : Type 1 extends ClassicalMahloModel where
  MeasIn       : Tree → Prop
  meas_lower   : ∀ X, IsUptoBigMahlo X → MeasIn X
  meas_groth   : ∀ X, MeasIn X → MeasIn (tGrothUniv X)
  meas_pred    : ∀ P, IsPredShape P → MeasIn P
  meas_eq      : ∀ a b, MeasIn (tEq a b)
  meas_sigma   : ∀ A F, MeasIn A → (∀ a B, CoreElem A a → EvalsTo F a B → MeasIn B) → MeasIn (tSigma A F)
  meas_pi      : ∀ A F, MeasIn A → (∀ a B, CoreElem A a → EvalsTo F a B → MeasIn B) → MeasIn (tPi A F)
  meas_w       : ∀ A F, MeasIn A → (∀ a B, CoreElem A a → EvalsTo F a B → MeasIn B) → MeasIn (tW A F)
  no_meas_self : ¬ MeasIn tMeasUniv

/-- Model of ZFC + Woodin cardinal. -/
structure WoodinModel : Type 1 extends MeasurableModel where
  WoodinIn       : Tree → Prop
  woodin_lower   : ∀ X, IsUptoMeas X → WoodinIn X
  woodin_groth   : ∀ X, WoodinIn X → WoodinIn (tGrothUniv X)
  woodin_pred    : ∀ P, IsPredShape P → WoodinIn P
  woodin_eq      : ∀ a b, WoodinIn (tEq a b)
  woodin_sigma   : ∀ A F, WoodinIn A → (∀ a B, CoreElem A a → EvalsTo F a B → WoodinIn B) → WoodinIn (tSigma A F)
  woodin_pi      : ∀ A F, WoodinIn A → (∀ a B, CoreElem A a → EvalsTo F a B → WoodinIn B) → WoodinIn (tPi A F)
  woodin_w       : ∀ A F, WoodinIn A → (∀ a B, CoreElem A a → EvalsTo F a B → WoodinIn B) → WoodinIn (tW A F)
  no_woodin_self : ¬ WoodinIn tWoodinUniv

/-- Model of ZFC + Vopěnka's Principle. -/
structure VopenkaModel : Type 1 extends WoodinModel where
  VopenkaIn       : Tree → Prop
  vopenka_lower   : ∀ X, IsUptoWoodin X → VopenkaIn X
  vopenka_groth   : ∀ X, VopenkaIn X → VopenkaIn (tGrothUniv X)
  vopenka_pred    : ∀ P, IsPredShape P → VopenkaIn P
  vopenka_eq      : ∀ a b, VopenkaIn (tEq a b)
  vopenka_sigma   : ∀ A F, VopenkaIn A → (∀ a B, CoreElem A a → EvalsTo F a B → VopenkaIn B) → VopenkaIn (tSigma A F)
  vopenka_pi      : ∀ A F, VopenkaIn A → (∀ a B, CoreElem A a → EvalsTo F a B → VopenkaIn B) → VopenkaIn (tPi A F)
  vopenka_w       : ∀ A F, VopenkaIn A → (∀ a B, CoreElem A a → EvalsTo F a B → VopenkaIn B) → VopenkaIn (tW A F)
  no_vopenka_self : ¬ VopenkaIn tVopenkaUniv

-- ================================================================
-- 5. Master Specifications: Unconditional + Relative + Monotonicity
-- ================================================================

/-- Unconditional soundness bundle for `H_SUPER`, `H_MAHLO`, `H_PI3`, `H_IMPRED`
    proved directly on the exported binary trees in `ExtTree.lean` (0 extra axioms). -/
structure ExtUncondSpec : Prop where
  ext_not_pred        : ∀ tag dat, ¬ IsPredShape (tExtTy tag dat)
  ext_ne_univ         : ∀ tag dat k, tExtTy tag dat ≠ tUniv k
  sound_uncond        : ∀ tier fuel T v pf,
      PowerTier.le tier .pImpred →
      PowerChecks tier fuel T v pf →
      ExtUncondInhabits T v
  no_empty_uncond     : ∀ tier fuel v pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier fuel tEmpty v pf
  no_unit_to_empty    : ∀ tier fuel f pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier fuel (tFn tUnit tEmpty) f pf
  no_false_eq         : ∀ tier fuel v pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier fuel (tEq (natToTree 0) (natToTree 1)) v pf
  no_eff_pure_uncond  : ∀ tier fuel T v x,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier fuel T v (tEffPure x)
  no_self_super       : ∀ tier fuel pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier fuel tSuperUniv tSuperUniv pf
  no_self_mahlo       : ∀ tier fuel pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier fuel tMahlo tMahlo pf
  no_self_pi3         : ∀ tier fuel pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier fuel tPi3Univ tPi3Univ pf
  no_self_iprop       : ∀ tier fuel pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier fuel tIProp tIProp pf
  no_super_in_type0   : ∀ tier fuel pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier fuel (tUniv 0) tSuperUniv pf

/-- Consistency & anti-cheat consequences proved relatively for each classical/large-cardinal tier. -/
structure RelSound (tier : PowerTier) : Prop where
  no_empty         : ∀ fuel v pf, ¬ PowerChecks tier fuel tEmpty v pf
  no_unit_to_empty : ∀ fuel f pf, ¬ PowerChecks tier fuel (tFn tUnit tEmpty) f pf
  no_false_eq      : ∀ fuel v pf, ¬ PowerChecks tier fuel (tEq (natToTree 0) (natToTree 1)) v pf
  no_eff_pure      : ∀ fuel T v x, ¬ PowerChecks tier fuel T v (tEffPure x)

/-- Full 10-tier monotonicity, strict separation, and relative soundness bundle
    directly on `PowerChecks` (`EvalsTo5 t_check_eff ExtTree.t_H_<TIER> ...`, 0 global axioms). -/
structure ExtRelSpec : Prop where
  core_le_super    : ∀ fuel T v pf,
      EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel) T v pf tTrue →
      PowerChecks .pSuper fuel T v pf
  monotone         : ∀ t1 t2 fuel T v pf,
      PowerTier.le t1 t2 → PowerChecks t1 fuel T v pf → PowerChecks t2 fuel T v pf
  strict_sep_core  : ∃ fuel T v pf,
      PowerChecks .pSuper fuel T v pf ∧
      ∀ fuel' pf', ¬ EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel') T v pf' tTrue
  strict_sep       : ∀ t1 t2,
      tierRank t1 < tierRank t2 →
      ∃ fuel T v pf,
        PowerChecks t2 fuel T v pf ∧
        ∀ fuel' pf', ¬ PowerChecks t1 fuel' T v pf'
  sound_classical  : OmegaInaccModel →
      RelSound .pClassical ∧
      (∀ fuel k pf, ¬ PowerChecks .pClassical fuel (tSetUniv k) (tSetUniv k) pf) ∧
      (∀ fuel P v pf, PowerChecks .pClassical fuel (tFn (tFn (tFn P tEmpty) tEmpty) P) v pf →
        ∀ Q, TySem 0 P Q → ¬ (¬ ∃ x, Q x) → ∃ x, Q x)
  sound_tg         : TGModel →
      RelSound .pTG ∧ (∀ fuel X pf, ¬ PowerChecks .pTG fuel (tGrothUniv X) (tGrothUniv X) pf)
  sound_lc_mahlo   : ClassicalMahloModel →
      RelSound .pLCMahlo ∧ (∀ fuel pf, ¬ PowerChecks .pLCMahlo fuel tBigMahlo tBigMahlo pf)
  sound_meas       : MeasurableModel →
      RelSound .pMeas ∧ (∀ fuel pf, ¬ PowerChecks .pMeas fuel tMeasUniv tMeasUniv pf)
  sound_woodin     : WoodinModel →
      RelSound .pWoodin ∧ (∀ fuel pf, ¬ PowerChecks .pWoodin fuel tWoodinUniv tWoodinUniv pf)
  sound_vopenka    : VopenkaModel →
      RelSound .pVopenka ∧ (∀ fuel pf, ¬ PowerChecks .pVopenka fuel tVopenkaUniv tVopenkaUniv pf)

end DispCore
