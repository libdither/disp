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
import ExtLift
import Spec

namespace DispCore

-- ================================================================
-- 1. Disjoint Extension Type Formers (stem-tagged effects)
-- ================================================================

-- The model orders each subuniverse before its parent. Runtime tags 1–10
-- are exactly the universe ranks. Subuniverses have no rank.
def extCode (i : Nat) : Nat :=
  if i = 0 then 11 else if i = 1 then 1 else if i = 2 then 12
  else if i < 12 then i - 1 else i + 1

def tExtTy (tag : Nat) (dat : Tree) : Tree :=
  ExtLift.ext_ty_c2 (natToTree (extCode tag)) dat

def SmallType (T : Tree) : Prop := ∃ P, EffTy 0 T P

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
  Tree.fork (Tree.stem (natToTree 5)) (Tree.stem (natToTree 12))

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
def PowerChecks (tier : PowerTier) (T v pf : Tree) : Prop :=
  EvalsTo4 KernelTree.t_check_eff (tierHandler tier) T v pf tTrue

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
  | pred    : ∀ P, SmallType P → SuperSem P
  | eq      : ∀ a b, SuperSem (tEq a b)
  | sigma   : ∀ A F, SuperSem A → (∀ a B, CoreElem A a → EvalsTo F a B → SuperSem B) → SuperSem (tSigma A F)
  | pi      : ∀ A F, SuperSem A → (∀ a B, CoreElem A a → EvalsTo F a B → SuperSem B) → SuperSem (tPi A F)
  | w       : ∀ A F, SuperSem A → (∀ a B, CoreElem A a → EvalsTo F a B → SuperSem B) → SuperSem (tW A F)
  | subuniv : ∀ A B, SuperSem A → SuperSem B → SuperSem (tSubUniv A B)

inductive SubUnivSem (X Y : Tree) : Tree → Prop where
  | seedL : SubUnivSem X Y X
  | seedR : SubUnivSem X Y Y
  | pred  : ∀ P, SmallType P → SubUnivSem X Y P
  | eq    : ∀ a b, SubUnivSem X Y (tEq a b)
  | sigma : ∀ A F, SubUnivSem X Y A → (∀ a B, CoreElem A a → EvalsTo F a B → SubUnivSem X Y B) → SubUnivSem X Y (tSigma A F)
  | pi    : ∀ A F, SubUnivSem X Y A → (∀ a B, CoreElem A a → EvalsTo F a B → SubUnivSem X Y B) → SubUnivSem X Y (tPi A F)
  | w     : ∀ A F, SubUnivSem X Y A → (∀ a B, CoreElem A a → EvalsTo F a B → SubUnivSem X Y B) → SubUnivSem X Y (tW A F)

/-- Strictly positive inductive semantics for Setzer's predicative `Mahlo` (in `Prop`, 0 axioms). -/
inductive MahloSem : Tree → Prop where
  | lower    : ∀ X, IsLowerPredic X → MahloSem X
  | pred     : ∀ P, SmallType P → MahloSem P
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
  | pred    : ∀ P, SmallType P → SubMahloSem F P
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
  | pred     : ∀ P, SmallType P → Pi3Sem P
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
  | pred  : ∀ P, SmallType P → IPropSem P
  | eq    : ∀ a b, IPropSem (tEq a b)
  | sigma : ∀ A F, IPropSem A →
      (∀ a B, CoreElem A a → EvalsTo F a B → IPropSem B) →
      IPropSem (tSigma A F)
  | pi    : ∀ A F,
      (∀ a B, (CoreElem A a ∨ (A = tSuperUniv ∧ SuperSem a) ∨ (A = tMahlo ∧ MahloSem a) ∨
               (A = tPi3Univ ∧ Pi3Sem a) ∨ (A = tIProp ∧ SmallType a)) →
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
  set_pred  : ∀ j P, SmallType P → SetUnivIn j P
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
  groth_pred    : ∀ X P, SmallType P → GrothIn X P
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
  bm_pred    : ∀ P, SmallType P → BigMahloIn P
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
  meas_pred    : ∀ P, SmallType P → MeasIn P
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
  woodin_pred    : ∀ P, SmallType P → WoodinIn P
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
  vopenka_pred    : ∀ P, SmallType P → VopenkaIn P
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
  ext_not_pred        : ∀ tag dat, ¬ SmallType (tExtTy tag dat)
  ext_ne_univ         : ∀ tag dat k, tExtTy tag dat ≠ tUniv k
  sound_uncond        : ∀ tier T v pf,
      PowerTier.le tier .pImpred →
      PowerChecks tier T v pf →
      ExtUncondInhabits T v
  no_empty_uncond     : ∀ tier v pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier tEmpty v pf
  no_unit_to_empty    : ∀ tier f pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier (tFn tUnit tEmpty) f pf
  no_false_eq         : ∀ tier v pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier (tEq (natToTree 0) (natToTree 1)) v pf
  no_eff_pure_uncond  : ∀ tier T v x,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier T v (tEffPure x)
  no_self_super       : ∀ tier pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier tSuperUniv tSuperUniv pf
  no_self_mahlo       : ∀ tier pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier tMahlo tMahlo pf
  no_self_pi3         : ∀ tier pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier tPi3Univ tPi3Univ pf
  no_self_iprop       : ∀ tier pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier tIProp tIProp pf
  no_super_in_type0   : ∀ tier pf,
      PowerTier.le tier .pImpred → ¬ PowerChecks tier (tUniv 0) tSuperUniv pf

/-- Consistency & anti-cheat consequences proved relatively for each classical/large-cardinal tier. -/
structure RelSound (tier : PowerTier) : Prop where
  no_empty         : ∀ v pf, ¬ PowerChecks tier tEmpty v pf
  no_unit_to_empty : ∀ f pf, ¬ PowerChecks tier (tFn tUnit tEmpty) f pf
  no_false_eq      : ∀ v pf, ¬ PowerChecks tier (tEq (natToTree 0) (natToTree 1)) v pf
  no_eff_pure      : ∀ T v x, ¬ PowerChecks tier T v (tEffPure x)

/-- Full 10-tier monotonicity, strict separation, and relative soundness bundle
    directly on `PowerChecks` (`EvalsTo4 t_check_eff ExtTree.t_H_<TIER> ...`, 0 global axioms). -/
structure ExtRelSpec : Prop where
  core_le_super    : ∀ T v pf,
      EvalsTo4 KernelTree.t_check_eff KernelTree.t_H_FULL T v pf tTrue →
      PowerChecks .pSuper T v pf
  monotone         : ∀ t1 t2 T v pf,
      PowerTier.le t1 t2 → PowerChecks t1 T v pf → PowerChecks t2 T v pf
  strict_sep_core  : ∃ T v pf,
      PowerChecks .pSuper T v pf ∧
      ∀ pf', ¬ EvalsTo4 KernelTree.t_check_eff KernelTree.t_H_FULL T v pf' tTrue
  strict_sep       : ∀ t1 t2,
      tierRank t1 < tierRank t2 →
      ∃ T v pf,
        PowerChecks t2 T v pf ∧
        ∀ pf', ¬ PowerChecks t1 T v pf'
  sound_classical  : OmegaInaccModel →
      RelSound .pClassical ∧
      (∀ k pf, ¬ PowerChecks .pClassical (tSetUniv k) (tSetUniv k) pf) ∧
      (∀ P v pf, PowerChecks .pClassical (tFn (tFn (tFn P tEmpty) tEmpty) P) v pf →
        ∀ Q, TySem 0 P Q → ¬ (¬ ∃ x, Q x) → ∃ x, Q x)
  sound_tg         : TGModel →
      RelSound .pTG ∧ (∀ X pf, ¬ PowerChecks .pTG (tGrothUniv X) (tGrothUniv X) pf)
  sound_lc_mahlo   : ClassicalMahloModel →
      RelSound .pLCMahlo ∧ (∀ pf, ¬ PowerChecks .pLCMahlo tBigMahlo tBigMahlo pf)
  sound_meas       : MeasurableModel →
      RelSound .pMeas ∧ (∀ pf, ¬ PowerChecks .pMeas tMeasUniv tMeasUniv pf)
  sound_woodin     : WoodinModel →
      RelSound .pWoodin ∧ (∀ pf, ¬ PowerChecks .pWoodin tWoodinUniv tWoodinUniv pf)
  sound_vopenka    : VopenkaModel →
      RelSound .pVopenka ∧ (∀ pf, ¬ PowerChecks .pVopenka tVopenkaUniv tVopenkaUniv pf)

-- ================================================================
-- 6. Tier Certificates (`check_power_cert`)
-- ================================================================

/-- Operational acceptance of the certificate `(t(tier), deps, T, v, pf)` by the
    compiled `check_power_cert`. -/
def PowerCertChecks (tier : PowerTier) (deps T v pf : Tree) : Prop :=
  EvalsTo ExtTree.t_check_power_cert
    (.fork (.stem (natToTree (tierRank tier))) (.fork deps (.fork T (.fork v pf)))) tTrue

/-- `dep` is an entry of an encoded dependency list. -/
inductive DepIn (dep : Tree) : Tree → Prop where
  | head (rest) : DepIn dep (.fork dep rest)
  | tail (hd) {rest} (h : DepIn dep rest) : DepIn dep (.fork hd rest)

/-- Which certificates `check_power_cert` accepts, and what they may import. -/
structure PowerCertPolicy : Prop where
  /-- Without a tier mode it is the core certificate checker. -/
  core_mode     : ∀ row body, (∀ m, row ≠ .stem m) →
      (EvalsTo ExtTree.t_check_power_cert (.fork row body) tTrue ↔
       EvalsTo KernelTree.t_check_cert (.fork row body) tTrue)
  /-- Every other accepted certificate names one of the ten tiers. -/
  tier_mode     : ∀ m body, EvalsTo ExtTree.t_check_power_cert (.fork (.stem m) body) tTrue →
      ∃ tier deps T v pf, m = natToTree (tierRank tier) ∧
        body = .fork deps (.fork T (.fork v pf)) ∧ PowerCertChecks tier deps T v pf
  /-- The core checker never accepts a tier certificate, so core certificates cannot import one. -/
  core_rejects  : ∀ m body, ¬ EvalsTo KernelTree.t_check_cert (.fork (.stem m) body) tTrue
  /-- Every import is a checked core certificate whose row lies within `ROW_FULL`. -/
  imports       : ∀ tier deps T v pf dep, PowerCertChecks tier deps T v pf → DepIn dep deps →
      EvalsTo2 KernelTree.t_row_subset (KernelLift.pair_fst_m dep) KernelTree.t_ROW_FULL tTrue ∧
      EvalsTo KernelTree.t_check_cert dep tTrue ∧
      ∀ m, KernelLift.pair_fst_m dep ≠ .stem m
  /-- Without imports, a tier certificate is exactly a tier check. -/
  no_imports    : ∀ tier T v pf, PowerCertChecks tier .leaf T v pf ↔ PowerChecks tier T v pf
  monotone      : ∀ t1 t2 deps T v pf,
      PowerTier.le t1 t2 → PowerCertChecks t1 deps T v pf → PowerCertChecks t2 deps T v pf

/-- Consistency of tier certificates, whatever they import. -/
structure CertSound (tier : PowerTier) : Prop where
  no_empty         : ∀ deps v pf, ¬ PowerCertChecks tier deps tEmpty v pf
  no_unit_to_empty : ∀ deps f pf, ¬ PowerCertChecks tier deps (tFn tUnit tEmpty) f pf
  no_false_eq      : ∀ deps v pf, ¬ PowerCertChecks tier deps (tEq (natToTree 0) (natToTree 1)) v pf
  no_eff_pure      : ∀ deps T v x, ¬ PowerCertChecks tier deps T v (tEffPure x)

/-- Tier certificates up to `H_IMPRED` are sound without assumptions. -/
structure ExtCertUncondSpec : Prop where
  policy            : PowerCertPolicy
  cert_sound        : ∀ tier deps T v pf,
      PowerTier.le tier .pImpred → PowerCertChecks tier deps T v pf → ExtUncondInhabits T v
  cert_consistent   : ∀ tier, PowerTier.le tier .pImpred → CertSound tier
  no_self_super     : ∀ tier deps pf,
      PowerTier.le tier .pImpred → ¬ PowerCertChecks tier deps tSuperUniv tSuperUniv pf
  no_self_mahlo     : ∀ tier deps pf,
      PowerTier.le tier .pImpred → ¬ PowerCertChecks tier deps tMahlo tMahlo pf
  no_self_pi3       : ∀ tier deps pf,
      PowerTier.le tier .pImpred → ¬ PowerCertChecks tier deps tPi3Univ tPi3Univ pf
  no_self_iprop     : ∀ tier deps pf,
      PowerTier.le tier .pImpred → ¬ PowerCertChecks tier deps tIProp tIProp pf

/-- Tier certificates from `H_CLASSICAL` up are sound relative to the same model records as `ExtRelSpec`. -/
structure ExtCertRelSpec : Prop where
  sound_classical  : OmegaInaccModel →
      CertSound .pClassical ∧
      (∀ k deps pf, ¬ PowerCertChecks .pClassical deps (tSetUniv k) (tSetUniv k) pf)
  sound_tg         : TGModel →
      CertSound .pTG ∧ (∀ X deps pf, ¬ PowerCertChecks .pTG deps (tGrothUniv X) (tGrothUniv X) pf)
  sound_lc_mahlo   : ClassicalMahloModel →
      CertSound .pLCMahlo ∧ (∀ deps pf, ¬ PowerCertChecks .pLCMahlo deps tBigMahlo tBigMahlo pf)
  sound_meas       : MeasurableModel →
      CertSound .pMeas ∧ (∀ deps pf, ¬ PowerCertChecks .pMeas deps tMeasUniv tMeasUniv pf)
  sound_woodin     : WoodinModel →
      CertSound .pWoodin ∧ (∀ deps pf, ¬ PowerCertChecks .pWoodin deps tWoodinUniv tWoodinUniv pf)
  sound_vopenka    : VopenkaModel →
      CertSound .pVopenka ∧ (∀ deps pf, ¬ PowerCertChecks .pVopenka deps tVopenkaUniv tVopenkaUniv pf)

end DispCore
