(*
  Disp Power-Hierarchy Extension Kernels (`core/power_kernels.disp`): Specification ONLY (Rocq 9)
  ===============================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, ZERO `Admitted`, AND ZERO `Axiom`.

  Independent Rocq 9 mirror of `core/lean/ExtSpec.lean`:
    - Unconditional realizability soundness for `H_SUPER`, `H_MAHLO`, `H_PI3`, `H_IMPRED`
    - 10-tier monotonicity & strict separation across `H_SUPER .. H_VOPENKA`
    - Relative soundness parameterized over explicit large-cardinal model records
      (`OmegaInaccModel`, `TGModel`, `ClassicalMahloModel`, `MeasurableModel`,
      `WoodinModel`, `VopenkaModel`).
*)

From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree KernelTree Spec.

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

Definition tExtOp (opTag : nat) (dat k : Tree) : Tree :=
  TFork (TFork (TStem (TStem TLeaf)) TLeaf)
    (TFork (TFork (TStem (natToTree opTag)) dat) k).

Definition tPolyIdTy   : Tree := tPi tIProp (TFork (TStem KernelTree.t_Pi_h) (TFork TLeaf tIProp)).
Definition tLemWitness : Tree := TFork (TStem (natToTree 6)) (TStem (natToTree 12)).

(* ================================================================ *)
(* 2. The 10-Tier Power Ladder                                      *)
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

Definition IsLowerPredic (X : Tree) : Prop := (exists k, X = tUniv k) \/ X = tSuperUniv.
Definition IsUptoMahlo (X : Tree) : Prop   := IsLowerPredic X \/ X = tMahlo.
Definition IsUptoPi3 (X : Tree) : Prop     := IsUptoMahlo X \/ X = tPi3Univ.
Definition IsUptoIProp (X : Tree) : Prop   := IsUptoPi3 X \/ X = tIProp.
Definition IsUptoSet (X : Tree) : Prop     := IsUptoIProp X \/ (exists k, X = tSetUniv k).
Definition IsUptoBigMahlo (X : Tree) : Prop := IsUptoSet X \/ X = tBigMahlo.
Definition IsUptoMeas (X : Tree) : Prop    := IsUptoBigMahlo X \/ X = tMeasUniv.
Definition IsUptoWoodin (X : Tree) : Prop  := IsUptoMeas X \/ X = tWoodinUniv.

Definition ExtUnivFor (U : Tree) (req : PowerTier) : Prop :=
  (U = tSuperUniv /\ req = pSuper) \/
  (exists A B, U = tSubUniv A B /\ req = pSuper) \/
  (U = tMahlo /\ req = pMahlo) \/
  (exists F, U = tSubMahlo F /\ req = pMahlo) \/
  (U = tPi3Univ /\ req = pPi3) \/
  (U = tIProp /\ req = pImpred) \/
  (exists j, U = tSetUniv j /\ req = pClassical) \/
  (exists X, U = tGrothUniv X /\ req = pTG) \/
  (U = tBigMahlo /\ req = pLCMahlo) \/
  (U = tMeasUniv /\ req = pMeas) \/
  (U = tWoodinUniv /\ req = pWoodin) \/
  (U = tVopenkaUniv /\ req = pVopenka).

(* ================================================================ *)
(* 3. Power-Hierarchy Proof Acceptance Relation (`PowerAccepts`)    *)
(* ================================================================ *)

Inductive PowerAccepts (tier : PowerTier) : nat -> Tree -> Tree -> Tree -> Prop :=
  | PA_Core : forall fuel T v pf,
      EvalsTo5 KernelTree.t_check_eff KernelTree.t_H_FULL (natToTree fuel) T v pf tTrue ->
      PowerAccepts tier fuel T v pf
  | PA_UnivPred : forall fl req U v k,
      tierLe req tier -> IsPredShape v -> ExtUnivFor U req ->
      PowerAccepts tier (S fl) U v (tExtOp (tierRank req) (natToTree 1) k)
  | PA_UnivEq : forall fl req U a b k,
      tierLe req tier -> ExtUnivFor U req ->
      PowerAccepts tier (S fl) U (tEq a b) (tExtOp (tierRank req) (natToTree 2) k)
  | PA_UnivPair : forall fl req U A B k p1 p2,
      tierLe req tier -> ExtUnivFor U req ->
      EvalsTo k tTrue p1 -> EvalsTo k tFalse p2 ->
      PowerAccepts tier fl U A p1 -> PowerAccepts tier fl U B p2 ->
      PowerAccepts tier (S fl) U (tPair A B) (tExtOp (tierRank req) (natToTree 3) k)
  | PA_UnivFn : forall fl req U A B k p1 p2,
      tierLe req tier -> ExtUnivFor U req -> req <> pImpred ->
      EvalsTo k tTrue p1 -> EvalsTo k tFalse p2 ->
      PowerAccepts tier fl U A p1 -> PowerAccepts tier fl U B p2 ->
      PowerAccepts tier (S fl) U (tFn A B) (tExtOp (tierRank req) (natToTree 4) k)
  | PA_UnivW : forall fl req U A B k p1 p2,
      tierLe req tier -> ExtUnivFor U req -> req <> pImpred ->
      EvalsTo k tTrue p1 -> EvalsTo k tFalse p2 ->
      PowerAccepts tier fl U A p1 -> PowerAccepts tier fl U B p2 ->
      PowerAccepts tier (S fl) U (tW A (TFork TLeaf B)) (tExtOp (tierRank req) (natToTree 5) k)
  | PA_SuperUniv : forall fl j k,
      tierLe pSuper tier ->
      PowerAccepts tier (S fl) tSuperUniv (tUniv j) (tExtOp 0 (natToTree 0) k)
  | PA_SuperSubUniv : forall fl A B k p1 p2,
      tierLe pSuper tier -> EvalsTo k tTrue p1 -> EvalsTo k tFalse p2 ->
      PowerAccepts tier fl tSuperUniv A p1 -> PowerAccepts tier fl tSuperUniv B p2 ->
      PowerAccepts tier (S fl) tSuperUniv (tSubUniv A B) (tExtOp 0 (natToTree 7) k)
  | PA_SubUnivSeedL : forall fl A B k,
      tierLe pSuper tier ->
      PowerAccepts tier (S fl) (tSubUniv A B) A (tExtOp 0 (natToTree 6) k)
  | PA_SubUnivSeedR : forall fl A B k,
      tierLe pSuper tier ->
      PowerAccepts tier (S fl) (tSubUniv A B) B (tExtOp 0 (natToTree 6) k)
  | PA_MahloLower : forall fl X k,
      tierLe pMahlo tier -> IsLowerPredic X ->
      PowerAccepts tier (S fl) tMahlo X (tExtOp 1 (natToTree 16) k)
  | PA_MahloSubUniv : forall fl A B k p1 p2,
      tierLe pMahlo tier -> EvalsTo k tTrue p1 -> EvalsTo k tFalse p2 ->
      PowerAccepts tier fl tMahlo A p1 -> PowerAccepts tier fl tMahlo B p2 ->
      PowerAccepts tier (S fl) tMahlo (tSubUniv A B) (tExtOp 1 (natToTree 7) k)
  | PA_MahloSubMahlo : forall fl F k p1,
      tierLe pMahlo tier -> EvalsTo k tTrue p1 ->
      PowerAccepts tier fl (tFn tMahlo tMahlo) F p1 ->
      PowerAccepts tier (S fl) tMahlo (tSubMahlo F) (tExtOp 1 (natToTree 8) k)
  | PA_SubMahloLower : forall fl F X k,
      tierLe pMahlo tier -> IsLowerPredic X ->
      PowerAccepts tier (S fl) (tSubMahlo F) X (tExtOp 1 (natToTree 16) k)
  | PA_SubMahloReflect : forall fl F X Y k p1,
      tierLe pMahlo tier -> EvalsTo F X Y -> EvalsTo k tTrue p1 ->
      PowerAccepts tier fl (tSubMahlo F) X p1 ->
      PowerAccepts tier (S fl) (tSubMahlo F) Y (tExtOp 1 (TFork (natToTree 9) X) k)
  | PA_Pi3Lower : forall fl X k,
      tierLe pPi3 tier -> IsUptoMahlo X ->
      PowerAccepts tier (S fl) tPi3Univ X (tExtOp 2 (natToTree 16) k)
  | PA_Pi3SubUniv : forall fl A B k p1 p2,
      tierLe pPi3 tier -> EvalsTo k tTrue p1 -> EvalsTo k tFalse p2 ->
      PowerAccepts tier fl tPi3Univ A p1 -> PowerAccepts tier fl tPi3Univ B p2 ->
      PowerAccepts tier (S fl) tPi3Univ (tSubUniv A B) (tExtOp 2 (natToTree 7) k)
  | PA_Pi3SubMahlo : forall fl F k p1,
      tierLe pPi3 tier -> EvalsTo k tTrue p1 ->
      PowerAccepts tier fl (tFn tMahlo tMahlo) F p1 ->
      PowerAccepts tier (S fl) tPi3Univ (tSubMahlo F) (tExtOp 2 (natToTree 8) k)
  | PA_ImpredForall : forall fl A B k p1,
      tierLe pImpred tier -> (IsUptoIProp A \/ IsPredShape A) ->
      EvalsTo k tTrue p1 -> PowerAccepts tier fl tIProp B p1 ->
      PowerAccepts tier (S fl) tIProp (tFn A B) (tExtOp 3 (natToTree 10) k)
  | PA_ImpredPolyTy : forall fl k,
      tierLe pImpred tier ->
      PowerAccepts tier (S fl) tIProp tPolyIdTy (tExtOp 3 (natToTree 11) k)
  | PA_ClassicalLower : forall fl j X k,
      tierLe pClassical tier -> IsUptoIProp X ->
      PowerAccepts tier (S fl) (tSetUniv j) X (tExtOp 4 (natToTree 16) k)
  | PA_ClassicalCumul : forall fl i j k,
      tierLe pClassical tier -> lt i j ->
      PowerAccepts tier (S fl) (tSetUniv j) (tSetUniv i) (tExtOp 4 (natToTree 13) k)
  | PA_ClassicalLEM : forall fl P k p1,
      tierLe pClassical tier -> EvalsTo k tTrue p1 ->
      PowerAccepts tier fl tIProp P p1 ->
      PowerAccepts tier (S fl) (tFn (tFn (tFn P tEmpty) tEmpty) P) tLemWitness (tExtOp 4 (natToTree 12) k)
  | PA_TGSeed : forall fl X k,
      tierLe pTG tier -> (IsUptoSet X \/ exists Y, X = tGrothUniv Y) ->
      PowerAccepts tier (S fl) (tGrothUniv X) X (tExtOp 5 (natToTree 14) k)
  | PA_TGLower : forall fl X v k,
      tierLe pTG tier -> IsUptoSet v ->
      PowerAccepts tier (S fl) (tGrothUniv X) v (tExtOp 5 (natToTree 16) k)
  | PA_TGCumul : forall fl Y v k p1,
      tierLe pTG tier -> EvalsTo k tTrue p1 ->
      PowerAccepts tier fl (tGrothUniv Y) v p1 ->
      PowerAccepts tier (S fl) (tGrothUniv (tGrothUniv Y)) v (tExtOp 5 (natToTree 15) k)
  | PA_LCMahloLower : forall fl X k,
      tierLe pLCMahlo tier -> IsUptoSet X ->
      PowerAccepts tier (S fl) tBigMahlo X (tExtOp 6 (natToTree 16) k)
  | PA_LCMahloGroth : forall fl X k p1,
      tierLe pLCMahlo tier -> EvalsTo k tTrue p1 ->
      PowerAccepts tier fl tBigMahlo X p1 ->
      PowerAccepts tier (S fl) tBigMahlo (tGrothUniv X) (tExtOp 6 (natToTree 15) k)
  | PA_MeasLower : forall fl X k,
      tierLe pMeas tier -> IsUptoBigMahlo X ->
      PowerAccepts tier (S fl) tMeasUniv X (tExtOp 7 (natToTree 16) k)
  | PA_MeasGroth : forall fl X k p1,
      tierLe pMeas tier -> EvalsTo k tTrue p1 ->
      PowerAccepts tier fl tMeasUniv X p1 ->
      PowerAccepts tier (S fl) tMeasUniv (tGrothUniv X) (tExtOp 7 (natToTree 15) k)
  | PA_WoodinLower : forall fl X k,
      tierLe pWoodin tier -> IsUptoMeas X ->
      PowerAccepts tier (S fl) tWoodinUniv X (tExtOp 8 (natToTree 16) k)
  | PA_WoodinGroth : forall fl X k p1,
      tierLe pWoodin tier -> EvalsTo k tTrue p1 ->
      PowerAccepts tier fl tWoodinUniv X p1 ->
      PowerAccepts tier (S fl) tWoodinUniv (tGrothUniv X) (tExtOp 8 (natToTree 15) k)
  | PA_VopenkaLower : forall fl X k,
      tierLe pVopenka tier -> IsUptoWoodin X ->
      PowerAccepts tier (S fl) tVopenkaUniv X (tExtOp 9 (natToTree 16) k)
  | PA_VopenkaGroth : forall fl X k p1,
      tierLe pVopenka tier -> EvalsTo k tTrue p1 ->
      PowerAccepts tier fl tVopenkaUniv X p1 ->
      PowerAccepts tier (S fl) tVopenkaUniv (tGrothUniv X) (tExtOp 9 (natToTree 15) k).

(* ================================================================ *)
(* 4. Unconditional Realizability Semantics (`H_SUPER .. H_IMPRED`) *)
(* ================================================================ *)

Inductive SuperSem : Tree -> Prop :=
  | SS_Univ    : forall k, SuperSem (tUniv k)
  | SS_Pred    : forall P, IsPredShape P -> SuperSem P
  | SS_Eq      : forall a b, SuperSem (tEq a b)
  | SS_Pair    : forall A B, SuperSem A -> SuperSem B -> SuperSem (tPair A B)
  | SS_Fn      : forall A B, SuperSem A -> SuperSem B -> SuperSem (tFn A B)
  | SS_W       : forall A B, SuperSem A -> SuperSem B -> SuperSem (tW A (TFork TLeaf B))
  | SS_SubUniv : forall A B, SuperSem A -> SuperSem B -> SuperSem (tSubUniv A B).

Inductive SubUnivSem (A B : Tree) : Tree -> Prop :=
  | SUS_SeedL : SubUnivSem A B A
  | SUS_SeedR : SubUnivSem A B B
  | SUS_Pred  : forall P, IsPredShape P -> SubUnivSem A B P
  | SUS_Eq    : forall a b, SubUnivSem A B (tEq a b)
  | SUS_Pair  : forall X Y, SubUnivSem A B X -> SubUnivSem A B Y -> SubUnivSem A B (tPair X Y)
  | SUS_Fn    : forall X Y, SubUnivSem A B X -> SubUnivSem A B Y -> SubUnivSem A B (tFn X Y)
  | SUS_W     : forall X Y, SubUnivSem A B X -> SubUnivSem A B Y -> SubUnivSem A B (tW X (TFork TLeaf Y)).

Inductive MahloSem : Tree -> Prop :=
  | MS_Lower    : forall X, IsLowerPredic X -> MahloSem X
  | MS_Pred     : forall P, IsPredShape P -> MahloSem P
  | MS_Eq       : forall a b, MahloSem (tEq a b)
  | MS_Pair     : forall A B, MahloSem A -> MahloSem B -> MahloSem (tPair A B)
  | MS_Fn       : forall A B, MahloSem A -> MahloSem B -> MahloSem (tFn A B)
  | MS_W        : forall A B, MahloSem A -> MahloSem B -> MahloSem (tW A (TFork TLeaf B))
  | MS_SubUniv  : forall A B, MahloSem A -> MahloSem B -> MahloSem (tSubUniv A B)
  | MS_SubMahlo : forall F, MahloSem (tSubMahlo F).

Inductive SubMahloSem (F : Tree) : Tree -> Prop :=
  | SMS_Lower   : forall X, IsLowerPredic X -> SubMahloSem F X
  | SMS_Pred    : forall P, IsPredShape P -> SubMahloSem F P
  | SMS_Eq      : forall a b, SubMahloSem F (tEq a b)
  | SMS_Pair    : forall X Y, SubMahloSem F X -> SubMahloSem F Y -> SubMahloSem F (tPair X Y)
  | SMS_Fn      : forall X Y, SubMahloSem F X -> SubMahloSem F Y -> SubMahloSem F (tFn X Y)
  | SMS_W       : forall X Y, SubMahloSem F X -> SubMahloSem F Y -> SubMahloSem F (tW X (TFork TLeaf Y))
  | SMS_Reflect : forall X Y, SubMahloSem F X -> EvalsTo F X Y -> SubMahloSem F Y.

Inductive Pi3Sem : Tree -> Prop :=
  | P3S_Lower    : forall X, IsUptoMahlo X -> Pi3Sem X
  | P3S_Pred     : forall P, IsPredShape P -> Pi3Sem P
  | P3S_Eq       : forall a b, Pi3Sem (tEq a b)
  | P3S_Pair     : forall A B, Pi3Sem A -> Pi3Sem B -> Pi3Sem (tPair A B)
  | P3S_Fn       : forall A B, Pi3Sem A -> Pi3Sem B -> Pi3Sem (tFn A B)
  | P3S_W        : forall A B, Pi3Sem A -> Pi3Sem B -> Pi3Sem (tW A (TFork TLeaf B))
  | P3S_SubUniv  : forall A B, Pi3Sem A -> Pi3Sem B -> Pi3Sem (tSubUniv A B)
  | P3S_SubMahlo : forall F, Pi3Sem (tSubMahlo F).

Inductive IPropSem : Tree -> Prop :=
  | IPS_Pred   : forall P, IsPredShape P -> IPropSem P
  | IPS_Eq     : forall a b, IPropSem (tEq a b)
  | IPS_Pair   : forall A B, IPropSem A -> IPropSem B -> IPropSem (tPair A B)
  | IPS_Forall : forall A B, (IsUptoIProp A \/ IsPredShape A) -> IPropSem B -> IPropSem (tFn A B)
  | IPS_PolyId : IPropSem tPolyIdTy.

Definition ExtUncondInhabits (T v : Tree) : Prop :=
  (forall lvl P, TySem lvl T P -> P v) /\
  (T = tSuperUniv -> SuperSem v) /\
  (forall A B, T = tSubUniv A B -> SubUnivSem A B v) /\
  (T = tMahlo -> MahloSem v) /\
  (forall F, T = tSubMahlo F -> SubMahloSem F v) /\
  (T = tPi3Univ -> Pi3Sem v) /\
  (T = tIProp -> IPropSem v).

(* ================================================================ *)
(* 5. Large-Cardinal Model Interfaces (Relative Soundness, 0 Axioms)*)
(* ================================================================ *)

Record OmegaInaccModel : Type := {
  SetUnivIn : nat -> Tree -> Prop;
  set_lower : forall j X, IsUptoIProp X -> SetUnivIn j X;
  set_cumul : forall i j, lt i j -> SetUnivIn j (tSetUniv i);
  set_pred  : forall j P, IsPredShape P -> SetUnivIn j P;
  set_eq    : forall j a b, SetUnivIn j (tEq a b);
  set_pair  : forall j A B, SetUnivIn j A -> SetUnivIn j B -> SetUnivIn j (tPair A B);
  set_fn    : forall j A B, SetUnivIn j A -> SetUnivIn j B -> SetUnivIn j (tFn A B);
  set_w     : forall j A B, SetUnivIn j A -> SetUnivIn j B -> SetUnivIn j (tW A (TFork TLeaf B));
  no_self   : forall j, ~ SetUnivIn j (tSetUniv j);
}.

Record TGModel : Type := {
  tg_base       : OmegaInaccModel;
  GrothIn       : Tree -> Tree -> Prop;
  groth_seed    : forall X, (IsUptoSet X \/ exists Y, X = tGrothUniv Y) -> GrothIn X X;
  groth_lower   : forall X v, IsUptoSet v -> GrothIn X v;
  groth_cumul   : forall Y v, GrothIn Y v -> GrothIn (tGrothUniv Y) v;
  groth_pred    : forall X P, IsPredShape P -> GrothIn X P;
  groth_eq      : forall X a b, GrothIn X (tEq a b);
  groth_pair    : forall X A B, GrothIn X A -> GrothIn X B -> GrothIn X (tPair A B);
  groth_fn      : forall X A B, GrothIn X A -> GrothIn X B -> GrothIn X (tFn A B);
  groth_w       : forall X A B, GrothIn X A -> GrothIn X B -> GrothIn X (tW A (TFork TLeaf B));
  no_groth_self : forall X, ~ GrothIn X (tGrothUniv X);
}.

Record ClassicalMahloModel : Type := {
  bm_base    : TGModel;
  BigMahloIn : Tree -> Prop;
  bm_lower   : forall X, IsUptoSet X -> BigMahloIn X;
  bm_groth   : forall X, BigMahloIn X -> BigMahloIn (tGrothUniv X);
  bm_pred    : forall P, IsPredShape P -> BigMahloIn P;
  bm_eq      : forall a b, BigMahloIn (tEq a b);
  bm_pair    : forall A B, BigMahloIn A -> BigMahloIn B -> BigMahloIn (tPair A B);
  bm_fn      : forall A B, BigMahloIn A -> BigMahloIn B -> BigMahloIn (tFn A B);
  bm_w       : forall A B, BigMahloIn A -> BigMahloIn B -> BigMahloIn (tW A (TFork TLeaf B));
  no_bm_self : ~ BigMahloIn tBigMahlo;
}.

Record MeasurableModel : Type := {
  meas_base    : ClassicalMahloModel;
  MeasIn       : Tree -> Prop;
  meas_lower   : forall X, IsUptoBigMahlo X -> MeasIn X;
  meas_groth   : forall X, MeasIn X -> MeasIn (tGrothUniv X);
  meas_pred    : forall P, IsPredShape P -> MeasIn P;
  meas_eq      : forall a b, MeasIn (tEq a b);
  meas_pair    : forall A B, MeasIn A -> MeasIn B -> MeasIn (tPair A B);
  meas_fn      : forall A B, MeasIn A -> MeasIn B -> MeasIn (tFn A B);
  meas_w       : forall A B, MeasIn A -> MeasIn B -> MeasIn (tW A (TFork TLeaf B));
  no_meas_self : ~ MeasIn tMeasUniv;
}.

Record WoodinModel : Type := {
  woodin_base    : MeasurableModel;
  WoodinIn       : Tree -> Prop;
  woodin_lower   : forall X, IsUptoMeas X -> WoodinIn X;
  woodin_groth   : forall X, WoodinIn X -> WoodinIn (tGrothUniv X);
  woodin_pred    : forall P, IsPredShape P -> WoodinIn P;
  woodin_eq      : forall a b, WoodinIn (tEq a b);
  woodin_pair    : forall A B, WoodinIn A -> WoodinIn B -> WoodinIn (tPair A B);
  woodin_fn      : forall A B, WoodinIn A -> WoodinIn B -> WoodinIn (tFn A B);
  woodin_w       : forall A B, WoodinIn A -> WoodinIn B -> WoodinIn (tW A (TFork TLeaf B));
  no_woodin_self : ~ WoodinIn tWoodinUniv;
}.

Record VopenkaModel : Type := {
  vopenka_base    : WoodinModel;
  VopenkaIn       : Tree -> Prop;
  vopenka_lower   : forall X, IsUptoWoodin X -> VopenkaIn X;
  vopenka_groth   : forall X, VopenkaIn X -> VopenkaIn (tGrothUniv X);
  vopenka_pred    : forall P, IsPredShape P -> VopenkaIn P;
  vopenka_eq      : forall a b, VopenkaIn (tEq a b);
  vopenka_pair    : forall A B, VopenkaIn A -> VopenkaIn B -> VopenkaIn (tPair A B);
  vopenka_fn      : forall A B, VopenkaIn A -> VopenkaIn B -> VopenkaIn (tFn A B);
  vopenka_w       : forall A B, VopenkaIn A -> VopenkaIn B -> VopenkaIn (tW A (TFork TLeaf B));
  no_vopenka_self : ~ VopenkaIn tVopenkaUniv;
}.

Record RelSound (tier : PowerTier) : Prop := {
  rs_no_empty         : forall fuel v pf, ~ PowerAccepts tier fuel tEmpty v pf;
  rs_no_unit_to_empty : forall fuel f pf, ~ PowerAccepts tier fuel (tFn tUnit tEmpty) f pf;
  rs_no_false_eq      : forall fuel v pf, ~ PowerAccepts tier fuel (tEq (natToTree 0) (natToTree 1)) v pf;
}.

Module Type EXT_SPEC.
  Parameter ext_not_pred      : forall tag dat, ~ IsPredShape (tExtTy tag dat).
  Parameter ext_ne_univ       : forall tag dat k, tExtTy tag dat <> tUniv k.
  Parameter sound_uncond      : forall tier fuel T v pf,
      tierLe tier pImpred -> PowerAccepts tier fuel T v pf -> ExtUncondInhabits T v.
  Parameter no_empty_uncond   : forall tier fuel v pf,
      tierLe tier pImpred -> ~ PowerAccepts tier fuel tEmpty v pf.
  Parameter no_self_super     : forall tier fuel pf,
      tierLe tier pImpred -> ~ PowerAccepts tier fuel tSuperUniv tSuperUniv pf.
  Parameter no_self_mahlo     : forall tier fuel pf,
      tierLe tier pImpred -> ~ PowerAccepts tier fuel tMahlo tMahlo pf.
  Parameter no_self_pi3       : forall tier fuel pf,
      tierLe tier pImpred -> ~ PowerAccepts tier fuel tPi3Univ tPi3Univ pf.
  Parameter no_self_iprop     : forall tier fuel pf,
      tierLe tier pImpred -> ~ PowerAccepts tier fuel tIProp tIProp pf.
  Parameter no_super_in_type0 : forall tier fuel pf,
      tierLe tier pImpred -> ~ PowerAccepts tier fuel (tUniv 0) tSuperUniv pf.
  Parameter monotone          : forall t1 t2 fuel T v pf,
      tierLe t1 t2 -> PowerAccepts t1 fuel T v pf -> PowerAccepts t2 fuel T v pf.
  Parameter strict_sep        : forall t1 t2,
      lt (tierRank t1) (tierRank t2) ->
      exists fuel T v pf, PowerAccepts t2 fuel T v pf /\ ~ PowerAccepts t1 fuel T v pf.
  Parameter sound_classical   : OmegaInaccModel ->
      RelSound pClassical /\ (forall fuel k pf, ~ PowerAccepts pClassical fuel (tSetUniv k) (tSetUniv k) pf).
  Parameter sound_tg          : TGModel ->
      RelSound pTG /\ (forall fuel X pf, ~ PowerAccepts pTG fuel (tGrothUniv X) (tGrothUniv X) pf).
  Parameter sound_lc_mahlo    : ClassicalMahloModel ->
      RelSound pLCMahlo /\ (forall fuel pf, ~ PowerAccepts pLCMahlo fuel tBigMahlo tBigMahlo pf).
  Parameter sound_meas        : MeasurableModel ->
      RelSound pMeas /\ (forall fuel pf, ~ PowerAccepts pMeas fuel tMeasUniv tMeasUniv pf).
  Parameter sound_woodin      : WoodinModel ->
      RelSound pWoodin /\ (forall fuel pf, ~ PowerAccepts pWoodin fuel tWoodinUniv tWoodinUniv pf).
  Parameter sound_vopenka     : VopenkaModel ->
      RelSound pVopenka /\ (forall fuel pf, ~ PowerAccepts pVopenka fuel tVopenkaUniv tVopenkaUniv pf).
End EXT_SPEC.
