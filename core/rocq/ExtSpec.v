(*
  Disp Power-Hierarchy Extension Kernels (`core/power_kernels.disp`): Specification ONLY (Rocq 9)
  ===============================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, ZERO `Admitted`, AND ZERO `Axiom`.

  Independent Rocq 9 mirror of `core/lean/ExtSpec.lean`:
    - Direct verification on the exported binary trees in `ExtTree.v` running inside
      `core/kernel.disp`'s `check_eff` (`eff_engine`)
    - Unconditional realizability soundness for `H_SUPER`, `H_MAHLO`, `H_PI3`, `H_IMPRED`
    - `H_FULL ⊆ H_SUPER`, 10-tier monotonicity & fuel/proof-independent strict separation
    - Relative soundness parameterized over explicit large-cardinal model records
      (`OmegaInaccModel`, `TGModel`, `ClassicalMahloModel`, `MeasurableModel`,
      `WoodinModel`, `VopenkaModel`).
*)

From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree KernelTree ExtTree Spec.

(* ================================================================ *)
(* 1. Disjoint Extension Type Formers (tagged under `t_Univ_h`)     *)
(* ================================================================ *)

Definition tExtTy (tag : nat) (dat : Tree) : Tree :=
  TFork (TStem KernelTree.t_Univ_h)
    (TFork TLeaf (TFork (TStem (natToTree tag)) dat)).

Definition tSubUniv (A B : Tree) : Tree := tExtTy 0 (TFork A B).
Definition tSuperUniv            : Tree := tExtTy 1 TLeaf.
Definition tSubMahlo (F : Tree)  : Tree := tExtTy 2 F.
Definition tMahlo                : Tree := tExtTy 3 TLeaf.
Definition tPi3Univ              : Tree := tExtTy 4 TLeaf.
Definition tIProp                : Tree := tExtTy 5 TLeaf.
Definition tSetUniv (k : nat)    : Tree := tExtTy 6 (natToTree k).
Definition tGrothUniv (X : Tree) : Tree := tExtTy 7 X.
Definition tBigMahlo             : Tree := tExtTy 8 TLeaf.
Definition tMeasUniv             : Tree := tExtTy 9 TLeaf.
Definition tWoodinUniv           : Tree := tExtTy 10 TLeaf.
Definition tVopenkaUniv          : Tree := tExtTy 11 TLeaf.

Definition tLemWitness : Tree := TFork (TStem (natToTree 6)) (TStem (natToTree 12)).

(* ================================================================ *)
(* 2. The 10-Tier Power Ladder (Direct Compiled Binary Trees)       *)
(* ================================================================ *)

Inductive PowerTier : Type :=
  | pSuper
  | pMahlo
  | pPi3
  | pImpred
  | pClassical
  | pTG
  | pLCMahlo
  | pMeas
  | pWoodin
  | pVopenka.

Definition tierRank (t : PowerTier) : nat :=
  match t with
  | pSuper     => 0
  | pMahlo     => 1
  | pPi3       => 2
  | pImpred    => 3
  | pClassical => 4
  | pTG        => 5
  | pLCMahlo   => 6
  | pMeas      => 7
  | pWoodin    => 8
  | pVopenka   => 9
  end.

Definition tierLe (a b : PowerTier) : Prop := le (tierRank a) (tierRank b).

Definition tierHandler (t : PowerTier) : Tree :=
  match t with
  | pSuper     => ExtTree.t_H_SUPER
  | pMahlo     => ExtTree.t_H_MAHLO
  | pPi3       => ExtTree.t_H_PI3
  | pImpred    => ExtTree.t_H_IMPRED
  | pClassical => ExtTree.t_H_CLASSICAL
  | pTG        => ExtTree.t_H_TG
  | pLCMahlo   => ExtTree.t_H_LC_MAHLO
  | pMeas      => ExtTree.t_H_MEAS
  | pWoodin    => ExtTree.t_H_WOODIN
  | pVopenka   => ExtTree.t_H_VOPENKA
  end.

Definition PowerChecks (tier : PowerTier) (fuel : nat) (T v pf : Tree) : Prop :=
  EvalsTo5 KernelTree.t_check_eff (tierHandler tier) (natToTree fuel) T v pf tTrue.

(* ================================================================ *)
(* 3. Tier Stratification & Unconditional Realizability Semantics   *)
(* ================================================================ *)

Definition CoreElem (A a : Tree) : Prop :=
  exists lvl P, TySem lvl A P /\ P a.

Definition IsLowerPredic (X : Tree) : Prop := (exists k, X = tUniv k) \/ X = tSuperUniv.
Definition IsUptoMahlo (X : Tree) : Prop   := IsLowerPredic X \/ X = tMahlo.
Definition IsUptoPi3 (X : Tree) : Prop     := IsUptoMahlo X \/ X = tPi3Univ.
Definition IsUptoIProp (X : Tree) : Prop   := IsUptoPi3 X \/ X = tIProp.
Definition IsUptoSet (X : Tree) : Prop     := IsUptoIProp X \/ (exists k, X = tSetUniv k).
Definition IsUptoBigMahlo (X : Tree) : Prop := IsUptoSet X \/ X = tBigMahlo.
Definition IsUptoMeas (X : Tree) : Prop    := IsUptoBigMahlo X \/ X = tMeasUniv.
Definition IsUptoWoodin (X : Tree) : Prop  := IsUptoMeas X \/ X = tWoodinUniv.

Inductive SuperSem : Tree -> Prop :=
  | SS_Univ    : forall k, SuperSem (tUniv k)
  | SS_Pred    : forall P, IsPredShape P -> SuperSem P
  | SS_Eq      : forall a b, SuperSem (tEq a b)
  | SS_Sigma   : forall A F, SuperSem A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> SuperSem B) ->
      SuperSem (tSigma A F)
  | SS_Pi      : forall A F, SuperSem A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> SuperSem B) ->
      SuperSem (tPi A F)
  | SS_W       : forall A F, SuperSem A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> SuperSem B) ->
      SuperSem (tW A F)
  | SS_SubUniv : forall A B, SuperSem A -> SuperSem B -> SuperSem (tSubUniv A B).

Inductive SubUnivSem (X Y : Tree) : Tree -> Prop :=
  | SUS_SeedL : SubUnivSem X Y X
  | SUS_SeedR : SubUnivSem X Y Y
  | SUS_Pred  : forall P, IsPredShape P -> SubUnivSem X Y P
  | SUS_Eq    : forall a b, SubUnivSem X Y (tEq a b)
  | SUS_Sigma : forall A F, SubUnivSem X Y A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> SubUnivSem X Y B) ->
      SubUnivSem X Y (tSigma A F)
  | SUS_Pi    : forall A F, SubUnivSem X Y A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> SubUnivSem X Y B) ->
      SubUnivSem X Y (tPi A F)
  | SUS_W     : forall A F, SubUnivSem X Y A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> SubUnivSem X Y B) ->
      SubUnivSem X Y (tW A F).

Inductive MahloSem : Tree -> Prop :=
  | MS_Lower    : forall X, IsLowerPredic X -> MahloSem X
  | MS_Pred     : forall P, IsPredShape P -> MahloSem P
  | MS_Eq       : forall a b, MahloSem (tEq a b)
  | MS_Sigma    : forall A F, MahloSem A ->
      (forall a B, (CoreElem A a \/ (A = tSuperUniv /\ SuperSem a)) -> EvalsTo F a B -> MahloSem B) ->
      MahloSem (tSigma A F)
  | MS_Pi       : forall A F, MahloSem A ->
      (forall a B, (CoreElem A a \/ (A = tSuperUniv /\ SuperSem a)) -> EvalsTo F a B -> MahloSem B) ->
      MahloSem (tPi A F)
  | MS_W        : forall A F, MahloSem A ->
      (forall a B, (CoreElem A a \/ (A = tSuperUniv /\ SuperSem a)) -> EvalsTo F a B -> MahloSem B) ->
      MahloSem (tW A F)
  | MS_SubUniv  : forall A B, MahloSem A -> MahloSem B -> MahloSem (tSubUniv A B)
  | MS_SubMahlo : forall F, MahloSem (tSubMahlo F).

Inductive SubMahloSem (F : Tree) : Tree -> Prop :=
  | SMS_Lower   : forall X, IsLowerPredic X -> SubMahloSem F X
  | SMS_Pred    : forall P, IsPredShape P -> SubMahloSem F P
  | SMS_Eq      : forall a b, SubMahloSem F (tEq a b)
  | SMS_Sigma   : forall A G, SubMahloSem F A ->
      (forall a B, (CoreElem A a \/ (A = tSuperUniv /\ SuperSem a)) -> EvalsTo G a B -> SubMahloSem F B) ->
      SubMahloSem F (tSigma A G)
  | SMS_Pi      : forall A G, SubMahloSem F A ->
      (forall a B, (CoreElem A a \/ (A = tSuperUniv /\ SuperSem a)) -> EvalsTo G a B -> SubMahloSem F B) ->
      SubMahloSem F (tPi A G)
  | SMS_W       : forall A G, SubMahloSem F A ->
      (forall a B, (CoreElem A a \/ (A = tSuperUniv /\ SuperSem a)) -> EvalsTo G a B -> SubMahloSem F B) ->
      SubMahloSem F (tW A G)
  | SMS_Reflect : forall X Y, SubMahloSem F X -> EvalsTo F X Y -> SubMahloSem F Y.

Inductive Pi3Sem : Tree -> Prop :=
  | P3S_Lower    : forall X, IsUptoMahlo X -> Pi3Sem X
  | P3S_Pred     : forall P, IsPredShape P -> Pi3Sem P
  | P3S_Eq       : forall a b, Pi3Sem (tEq a b)
  | P3S_Sigma    : forall A F, Pi3Sem A ->
      (forall a B, (CoreElem A a \/ (A = tSuperUniv /\ SuperSem a) \/ (A = tMahlo /\ MahloSem a)) ->
        EvalsTo F a B -> Pi3Sem B) ->
      Pi3Sem (tSigma A F)
  | P3S_Pi       : forall A F, Pi3Sem A ->
      (forall a B, (CoreElem A a \/ (A = tSuperUniv /\ SuperSem a) \/ (A = tMahlo /\ MahloSem a)) ->
        EvalsTo F a B -> Pi3Sem B) ->
      Pi3Sem (tPi A F)
  | P3S_W        : forall A F, Pi3Sem A ->
      (forall a B, (CoreElem A a \/ (A = tSuperUniv /\ SuperSem a) \/ (A = tMahlo /\ MahloSem a)) ->
        EvalsTo F a B -> Pi3Sem B) ->
      Pi3Sem (tW A F)
  | P3S_SubUniv  : forall A B, Pi3Sem A -> Pi3Sem B -> Pi3Sem (tSubUniv A B)
  | P3S_SubMahlo : forall F, Pi3Sem (tSubMahlo F).

Inductive IPropSem : Tree -> Prop :=
  | IPS_Pred  : forall P, IsPredShape P -> IPropSem P
  | IPS_Eq    : forall a b, IPropSem (tEq a b)
  | IPS_Sigma : forall A F, IPropSem A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> IPropSem B) ->
      IPropSem (tSigma A F)
  | IPS_Pi    : forall A F,
      (forall a B, (CoreElem A a \/ (A = tSuperUniv /\ SuperSem a) \/ (A = tMahlo /\ MahloSem a) \/
                    (A = tPi3Univ /\ Pi3Sem a) \/ (A = tIProp /\ IsPredShape a)) ->
        EvalsTo F a B -> IPropSem B) ->
      IPropSem (tPi A F).

Definition ExtUncondInhabits (T v : Tree) : Prop :=
  SemInhabits T v /\
  (T = tSuperUniv -> SuperSem v) /\
  (forall A B, T = tSubUniv A B -> SubUnivSem A B v) /\
  (T = tMahlo -> MahloSem v) /\
  (forall F, T = tSubMahlo F -> SubMahloSem F v) /\
  (T = tPi3Univ -> Pi3Sem v) /\
  (T = tIProp -> IPropSem v).

(* ================================================================ *)
(* 4. Large-Cardinal Model Interfaces (Relative Soundness, 0 Axioms)*)
(* ================================================================ *)

Record OmegaInaccModel : Type := mkOmegaInaccModel {
  om_em        : forall Q : Prop, Q \/ ~ Q;
  SetUnivIn    : nat -> Tree -> Prop;
  om_set_lower : forall j X, IsUptoIProp X -> SetUnivIn j X;
  om_set_cumul : forall i j, lt i j -> SetUnivIn j (tSetUniv i);
  om_set_pred  : forall j P, IsPredShape P -> SetUnivIn j P;
  om_set_eq    : forall j a b, SetUnivIn j (tEq a b);
  om_set_sigma : forall j A F, SetUnivIn j A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> SetUnivIn j B) -> SetUnivIn j (tSigma A F);
  om_set_pi    : forall j A F, SetUnivIn j A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> SetUnivIn j B) -> SetUnivIn j (tPi A F);
  om_set_w     : forall j A F, SetUnivIn j A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> SetUnivIn j B) -> SetUnivIn j (tW A F);
  om_no_self   : forall j, ~ SetUnivIn j (tSetUniv j)
}.

Record TGModel : Type := mkTGModel {
  tg_base       : OmegaInaccModel;
  GrothIn       : Tree -> Tree -> Prop;
  tg_seed       : forall X, (IsUptoSet X \/ exists Y, X = tGrothUniv Y) -> GrothIn X X;
  tg_lower      : forall X v, IsUptoSet v -> GrothIn X v;
  tg_cumul      : forall Y v, GrothIn Y v -> GrothIn (tGrothUniv Y) v;
  tg_pred       : forall X P, IsPredShape P -> GrothIn X P;
  tg_eq         : forall X a b, GrothIn X (tEq a b);
  tg_sigma      : forall X A F, GrothIn X A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> GrothIn X B) -> GrothIn X (tSigma A F);
  tg_pi         : forall X A F, GrothIn X A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> GrothIn X B) -> GrothIn X (tPi A F);
  tg_w          : forall X A F, GrothIn X A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> GrothIn X B) -> GrothIn X (tW A F);
  tg_no_self    : forall X, ~ GrothIn X (tGrothUniv X)
}.

Record ClassicalMahloModel : Type := mkClassicalMahloModel {
  cm_base       : TGModel;
  BigMahloIn    : Tree -> Prop;
  cm_lower      : forall X, IsUptoSet X -> BigMahloIn X;
  cm_groth      : forall X, BigMahloIn X -> BigMahloIn (tGrothUniv X);
  cm_pred       : forall P, IsPredShape P -> BigMahloIn P;
  cm_eq         : forall a b, BigMahloIn (tEq a b);
  cm_sigma      : forall A F, BigMahloIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> BigMahloIn B) -> BigMahloIn (tSigma A F);
  cm_pi         : forall A F, BigMahloIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> BigMahloIn B) -> BigMahloIn (tPi A F);
  cm_w          : forall A F, BigMahloIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> BigMahloIn B) -> BigMahloIn (tW A F);
  cm_no_self    : ~ BigMahloIn tBigMahlo
}.

Record MeasurableModel : Type := mkMeasurableModel {
  mm_base       : ClassicalMahloModel;
  MeasIn        : Tree -> Prop;
  mm_lower      : forall X, IsUptoBigMahlo X -> MeasIn X;
  mm_groth      : forall X, MeasIn X -> MeasIn (tGrothUniv X);
  mm_pred       : forall P, IsPredShape P -> MeasIn P;
  mm_eq         : forall a b, MeasIn (tEq a b);
  mm_sigma      : forall A F, MeasIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> MeasIn B) -> MeasIn (tSigma A F);
  mm_pi         : forall A F, MeasIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> MeasIn B) -> MeasIn (tPi A F);
  mm_w          : forall A F, MeasIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> MeasIn B) -> MeasIn (tW A F);
  mm_no_self    : ~ MeasIn tMeasUniv
}.

Record WoodinModel : Type := mkWoodinModel {
  wm_base       : MeasurableModel;
  WoodinIn      : Tree -> Prop;
  wm_lower      : forall X, IsUptoMeas X -> WoodinIn X;
  wm_groth      : forall X, WoodinIn X -> WoodinIn (tGrothUniv X);
  wm_pred       : forall P, IsPredShape P -> WoodinIn P;
  wm_eq         : forall a b, WoodinIn (tEq a b);
  wm_sigma      : forall A F, WoodinIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> WoodinIn B) -> WoodinIn (tSigma A F);
  wm_pi         : forall A F, WoodinIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> WoodinIn B) -> WoodinIn (tPi A F);
  wm_w          : forall A F, WoodinIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> WoodinIn B) -> WoodinIn (tW A F);
  wm_no_self    : ~ WoodinIn tWoodinUniv
}.

Record VopenkaModel : Type := mkVopenkaModel {
  vm_base       : WoodinModel;
  VopenkaIn     : Tree -> Prop;
  vm_lower      : forall X, IsUptoWoodin X -> VopenkaIn X;
  vm_groth      : forall X, VopenkaIn X -> VopenkaIn (tGrothUniv X);
  vm_pred       : forall P, IsPredShape P -> VopenkaIn P;
  vm_eq         : forall a b, VopenkaIn (tEq a b);
  vm_sigma      : forall A F, VopenkaIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> VopenkaIn B) -> VopenkaIn (tSigma A F);
  vm_pi         : forall A F, VopenkaIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> VopenkaIn B) -> VopenkaIn (tPi A F);
  vm_w          : forall A F, VopenkaIn A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> VopenkaIn B) -> VopenkaIn (tW A F);
  vm_no_self    : ~ VopenkaIn tVopenkaUniv
}.

(* ================================================================ *)
(* 5. Master Specifications: Unconditional + Relative + Monotonicity*)
(* ================================================================ *)

Definition RelSound (tier : PowerTier) : Prop :=
  (forall fuel v pf, ~ PowerChecks tier fuel tEmpty v pf) /\
  (forall fuel f pf, ~ PowerChecks tier fuel (tFn tUnit tEmpty) f pf) /\
  (forall fuel v pf, ~ PowerChecks tier fuel (tEq (natToTree 0) (natToTree 1)) v pf) /\
  (forall fuel T v x, ~ PowerChecks tier fuel T v (tEffPure x)).

Module Type EXT_SPEC.
  Parameter ext_not_pred       : forall tag dat, ~ IsPredShape (tExtTy tag dat).
  Parameter ext_ne_univ        : forall tag dat k, tExtTy tag dat <> tUniv k.
  Parameter sound_uncond       : forall tier fuel T v pf,
      tierLe tier pImpred -> PowerChecks tier fuel T v pf -> ExtUncondInhabits T v.
  Parameter no_empty_uncond    : forall tier fuel v pf,
      tierLe tier pImpred -> ~ PowerChecks tier fuel tEmpty v pf.
  Parameter no_unit_to_empty   : forall tier fuel f pf,
      tierLe tier pImpred -> ~ PowerChecks tier fuel (tFn tUnit tEmpty) f pf.
  Parameter no_false_eq        : forall tier fuel v pf,
      tierLe tier pImpred -> ~ PowerChecks tier fuel (tEq (natToTree 0) (natToTree 1)) v pf.
  Parameter no_eff_pure_uncond : forall tier fuel T v x,
      tierLe tier pImpred -> ~ PowerChecks tier fuel T v (tEffPure x).
  Parameter no_self_super      : forall tier fuel pf,
      tierLe tier pImpred -> ~ PowerChecks tier fuel tSuperUniv tSuperUniv pf.
  Parameter no_self_mahlo      : forall tier fuel pf,
      tierLe tier pImpred -> ~ PowerChecks tier fuel tMahlo tMahlo pf.
  Parameter no_self_pi3        : forall tier fuel pf,
      tierLe tier pImpred -> ~ PowerChecks tier fuel tPi3Univ tPi3Univ pf.
  Parameter no_self_iprop      : forall tier fuel pf,
      tierLe tier pImpred -> ~ PowerChecks tier fuel tIProp tIProp pf.
  Parameter no_super_in_type0  : forall tier fuel pf,
      tierLe tier pImpred -> ~ PowerChecks tier fuel (tUniv 0) tSuperUniv pf.
  Parameter core_le_super      : forall fuel T v pf,
      EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel) T v pf tTrue ->
      PowerChecks pSuper fuel T v pf.
  Parameter monotone           : forall t1 t2 fuel T v pf,
      tierLe t1 t2 -> PowerChecks t1 fuel T v pf -> PowerChecks t2 fuel T v pf.
  Parameter strict_sep_core    : exists fuel T v pf,
      PowerChecks pSuper fuel T v pf /\
      forall fuel' pf', ~ EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel') T v pf' tTrue.
  Parameter strict_sep         : forall t1 t2,
      lt (tierRank t1) (tierRank t2) ->
      exists fuel T v pf, PowerChecks t2 fuel T v pf /\ forall fuel' pf', ~ PowerChecks t1 fuel' T v pf'.
  Parameter sound_classical    : OmegaInaccModel ->
      RelSound pClassical /\
      (forall fuel k pf, ~ PowerChecks pClassical fuel (tSetUniv k) (tSetUniv k) pf) /\
      (forall fuel P v pf, PowerChecks pClassical fuel (tFn (tFn (tFn P tEmpty) tEmpty) P) v pf ->
        forall Q, TySem 0 P Q -> ~ (~ exists x, Q x) -> exists x, Q x).
  Parameter sound_tg           : TGModel ->
      RelSound pTG /\ (forall fuel X pf, ~ PowerChecks pTG fuel (tGrothUniv X) (tGrothUniv X) pf).
  Parameter sound_lc_mahlo     : ClassicalMahloModel ->
      RelSound pLCMahlo /\ (forall fuel pf, ~ PowerChecks pLCMahlo fuel tBigMahlo tBigMahlo pf).
  Parameter sound_meas         : MeasurableModel ->
      RelSound pMeas /\ (forall fuel pf, ~ PowerChecks pMeas fuel tMeasUniv tMeasUniv pf).
  Parameter sound_woodin       : WoodinModel ->
      RelSound pWoodin /\ (forall fuel pf, ~ PowerChecks pWoodin fuel tWoodinUniv tWoodinUniv pf).
  Parameter sound_vopenka      : VopenkaModel ->
      RelSound pVopenka /\ (forall fuel pf, ~ PowerChecks pVopenka fuel tVopenkaUniv tVopenkaUniv pf).
End EXT_SPEC.
