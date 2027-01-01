(*
  Disp Power-Hierarchy Extension Kernels (`core/power_kernels.disp`): Specification ONLY (Rocq 9)
  ===============================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, ZERO `Admitted`, AND ZERO `Axiom`.

  Independent Rocq 9 mirror of `core/lean/ExtSpec.lean`:
    - Direct verification on the exported binary trees in `ExtTree.v` running inside
      `core/kernel.disp`'s `check_eff` (`eff_engine`)
    - Unconditional realizability soundness for `H_SUPER`, `H_MAHLO`, `H_PI3`, `H_IMPRED`
    - `H_FULL ⊆ H_SUPER`, 10-tier monotonicity & proof-independent strict separation
    - Relative soundness parameterized over explicit large-cardinal model records
      (`OmegaInaccModel`, `TGModel`, `ClassicalMahloModel`, `MeasurableModel`,
      `WoodinModel`, `VopenkaModel`).
*)

From Corelib Require Import Init.Prelude.
From DispCore Require Import Tree KernelTree KernelLift ExtTree ExtLift Spec.

(* ================================================================ *)
(* 1. Disjoint Extension Type Formers (stem-tagged effects)     *)
(* ================================================================ *)

(* The model orders subuniverses before their parents. The machine uses
   tags 1 through 10 for ranks and two separate, unranked tags. *)
Definition extCode (i : nat) : nat :=
  match i with
  | 0 => 11 | 1 => 1 | 2 => 12
  | 3 => 2 | 4 => 3 | 5 => 4 | 6 => 5 | 7 => 6
  | 8 => 7 | 9 => 8 | 10 => 9 | 11 => 10
  | _ => S i
  end.

Definition tExtTy (tag : nat) (dat : Tree) : Tree :=
  ExtLift.ext_ty_c2 (natToTree (extCode tag)) dat.

Definition SmallType (T : Tree) : Prop := exists P, EffTy 0 T P.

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

Definition tLemWitness : Tree := TFork (TStem (natToTree 5)) (TStem (natToTree 12)).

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

Definition PowerChecks (tier : PowerTier) (T v pf : Tree) : Prop :=
  EvalsTo4 KernelTree.t_check_eff (tierHandler tier) T v pf tTrue.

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
  | SS_Pred    : forall P, SmallType P -> SuperSem P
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
  | SUS_Pred  : forall P, SmallType P -> SubUnivSem X Y P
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
  | MS_Pred     : forall P, SmallType P -> MahloSem P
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
  | SMS_Pred    : forall P, SmallType P -> SubMahloSem F P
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
  | P3S_Pred     : forall P, SmallType P -> Pi3Sem P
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
  | IPS_Pred  : forall P, SmallType P -> IPropSem P
  | IPS_Eq    : forall a b, IPropSem (tEq a b)
  | IPS_Sigma : forall A F, IPropSem A ->
      (forall a B, CoreElem A a -> EvalsTo F a B -> IPropSem B) ->
      IPropSem (tSigma A F)
  | IPS_Pi    : forall A F,
      (forall a B, (CoreElem A a \/ (A = tSuperUniv /\ SuperSem a) \/ (A = tMahlo /\ MahloSem a) \/
                    (A = tPi3Univ /\ Pi3Sem a) \/ (A = tIProp /\ SmallType a)) ->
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
  om_set_pred  : forall j P, SmallType P -> SetUnivIn j P;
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
  tg_pred       : forall X P, SmallType P -> GrothIn X P;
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
  cm_pred       : forall P, SmallType P -> BigMahloIn P;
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
  mm_pred       : forall P, SmallType P -> MeasIn P;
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
  wm_pred       : forall P, SmallType P -> WoodinIn P;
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
  vm_pred       : forall P, SmallType P -> VopenkaIn P;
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
  (forall v pf, ~ PowerChecks tier tEmpty v pf) /\
  (forall f pf, ~ PowerChecks tier (tFn tUnit tEmpty) f pf) /\
  (forall v pf, ~ PowerChecks tier (tEq (natToTree 0) (natToTree 1)) v pf) /\
  (forall T v x, ~ PowerChecks tier T v (tEffPure x)).

Module Type EXT_SPEC.
  Parameter ext_not_pred       : forall tag dat, ~ SmallType (tExtTy tag dat).
  Parameter ext_ne_univ        : forall tag dat k, tExtTy tag dat <> tUniv k.
  Parameter sound_uncond       : forall tier T v pf,
      tierLe tier pImpred -> PowerChecks tier T v pf -> ExtUncondInhabits T v.
  Parameter no_empty_uncond    : forall tier v pf,
      tierLe tier pImpred -> ~ PowerChecks tier tEmpty v pf.
  Parameter no_unit_to_empty   : forall tier f pf,
      tierLe tier pImpred -> ~ PowerChecks tier (tFn tUnit tEmpty) f pf.
  Parameter no_false_eq        : forall tier v pf,
      tierLe tier pImpred -> ~ PowerChecks tier (tEq (natToTree 0) (natToTree 1)) v pf.
  Parameter no_eff_pure_uncond : forall tier T v x,
      tierLe tier pImpred -> ~ PowerChecks tier T v (tEffPure x).
  Parameter no_self_super      : forall tier pf,
      tierLe tier pImpred -> ~ PowerChecks tier tSuperUniv tSuperUniv pf.
  Parameter no_self_mahlo      : forall tier pf,
      tierLe tier pImpred -> ~ PowerChecks tier tMahlo tMahlo pf.
  Parameter no_self_pi3        : forall tier pf,
      tierLe tier pImpred -> ~ PowerChecks tier tPi3Univ tPi3Univ pf.
  Parameter no_self_iprop      : forall tier pf,
      tierLe tier pImpred -> ~ PowerChecks tier tIProp tIProp pf.
  Parameter no_super_in_type0  : forall tier pf,
      tierLe tier pImpred -> ~ PowerChecks tier (tUniv 0) tSuperUniv pf.
  Parameter core_le_super      : forall T v pf,
      EvalsTo4 KernelTree.t_check_eff KernelTree.t_H_FULL T v pf tTrue ->
      PowerChecks pSuper T v pf.
  Parameter monotone           : forall t1 t2 T v pf,
      tierLe t1 t2 -> PowerChecks t1 T v pf -> PowerChecks t2 T v pf.
  Parameter strict_sep_core    : exists T v pf,
      PowerChecks pSuper T v pf /\
      forall pf', ~ EvalsTo4 KernelTree.t_check_eff KernelTree.t_H_FULL T v pf' tTrue.
  Parameter strict_sep         : forall t1 t2,
      lt (tierRank t1) (tierRank t2) ->
      exists T v pf, PowerChecks t2 T v pf /\ forall pf', ~ PowerChecks t1 T v pf'.
  Parameter sound_classical    : OmegaInaccModel ->
      RelSound pClassical /\
      (forall k pf, ~ PowerChecks pClassical (tSetUniv k) (tSetUniv k) pf) /\
      (forall P v pf, PowerChecks pClassical (tFn (tFn (tFn P tEmpty) tEmpty) P) v pf ->
        forall Q, TySem 0 P Q -> ~ (~ exists x, Q x) -> exists x, Q x).
  Parameter sound_tg           : TGModel ->
      RelSound pTG /\ (forall X pf, ~ PowerChecks pTG (tGrothUniv X) (tGrothUniv X) pf).
  Parameter sound_lc_mahlo     : ClassicalMahloModel ->
      RelSound pLCMahlo /\ (forall pf, ~ PowerChecks pLCMahlo tBigMahlo tBigMahlo pf).
  Parameter sound_meas         : MeasurableModel ->
      RelSound pMeas /\ (forall pf, ~ PowerChecks pMeas tMeasUniv tMeasUniv pf).
  Parameter sound_woodin       : WoodinModel ->
      RelSound pWoodin /\ (forall pf, ~ PowerChecks pWoodin tWoodinUniv tWoodinUniv pf).
  Parameter sound_vopenka      : VopenkaModel ->
      RelSound pVopenka /\ (forall pf, ~ PowerChecks pVopenka tVopenkaUniv tVopenkaUniv pf).
End EXT_SPEC.

(* ================================================================ *)
(* 6. Tier Certificates (`check_power_cert`)                        *)
(* ================================================================ *)

(* Acceptance of the certificate `(t(tier), deps, T, v, pf)` by the compiled `check_power_cert`. *)
Definition PowerCertChecks (tier : PowerTier) (deps T v pf : Tree) : Prop :=
  EvalsTo ExtTree.t_check_power_cert
    (TFork (TStem (natToTree (tierRank tier))) (TFork deps (TFork T (TFork v pf)))) tTrue.

(* `dep` is an entry of an encoded dependency list. *)
Inductive DepIn (dep : Tree) : Tree -> Prop :=
  | dep_head rest : DepIn dep (TFork dep rest)
  | dep_tail hd rest (h : DepIn dep rest) : DepIn dep (TFork hd rest).

Definition CertSound (tier : PowerTier) : Prop :=
  (forall deps v pf, ~ PowerCertChecks tier deps tEmpty v pf) /\
  (forall deps f pf, ~ PowerCertChecks tier deps (tFn tUnit tEmpty) f pf) /\
  (forall deps v pf, ~ PowerCertChecks tier deps (tEq (natToTree 0) (natToTree 1)) v pf) /\
  (forall deps T v x, ~ PowerCertChecks tier deps T v (tEffPure x)).

Module Type EXT_CERT_SPEC.
  (* Without a tier mode it is the core certificate checker. *)
  Parameter core_mode       : forall row body, (forall m, row <> TStem m) ->
      (EvalsTo ExtTree.t_check_power_cert (TFork row body) tTrue <->
       EvalsTo KernelTree.t_check_cert (TFork row body) tTrue).
  (* Every other accepted certificate names one of the ten tiers. *)
  Parameter tier_mode       : forall m body,
      EvalsTo ExtTree.t_check_power_cert (TFork (TStem m) body) tTrue ->
      exists tier deps T v pf, m = natToTree (tierRank tier) /\
        body = TFork deps (TFork T (TFork v pf)) /\ PowerCertChecks tier deps T v pf.
  (* The core checker never accepts a tier certificate, so core certificates cannot import one. *)
  Parameter core_rejects    : forall m body,
      ~ EvalsTo KernelTree.t_check_cert (TFork (TStem m) body) tTrue.
  (* Every import is a checked core certificate whose row lies within `ROW_FULL`. *)
  Parameter imports         : forall tier deps T v pf dep,
      PowerCertChecks tier deps T v pf -> DepIn dep deps ->
      EvalsTo2 KernelTree.t_row_subset (KernelLift.pair_fst_m dep) KernelTree.t_ROW_FULL tTrue /\
      EvalsTo KernelTree.t_check_cert dep tTrue /\
      forall m, KernelLift.pair_fst_m dep <> TStem m.
  (* Without imports, a tier certificate is exactly a tier check. *)
  Parameter no_imports      : forall tier T v pf,
      PowerCertChecks tier TLeaf T v pf <-> PowerChecks tier T v pf.
  Parameter monotone        : forall t1 t2 deps T v pf,
      tierLe t1 t2 -> PowerCertChecks t1 deps T v pf -> PowerCertChecks t2 deps T v pf.
  Parameter cert_sound      : forall tier deps T v pf,
      tierLe tier pImpred -> PowerCertChecks tier deps T v pf -> ExtUncondInhabits T v.
  Parameter cert_consistent : forall tier, tierLe tier pImpred -> CertSound tier.
  Parameter no_self_super   : forall tier deps pf,
      tierLe tier pImpred -> ~ PowerCertChecks tier deps tSuperUniv tSuperUniv pf.
  Parameter no_self_mahlo   : forall tier deps pf,
      tierLe tier pImpred -> ~ PowerCertChecks tier deps tMahlo tMahlo pf.
  Parameter no_self_pi3     : forall tier deps pf,
      tierLe tier pImpred -> ~ PowerCertChecks tier deps tPi3Univ tPi3Univ pf.
  Parameter no_self_iprop   : forall tier deps pf,
      tierLe tier pImpred -> ~ PowerCertChecks tier deps tIProp tIProp pf.
  Parameter sound_classical : OmegaInaccModel ->
      CertSound pClassical /\
      (forall k deps pf, ~ PowerCertChecks pClassical deps (tSetUniv k) (tSetUniv k) pf).
  Parameter sound_tg        : TGModel ->
      CertSound pTG /\ (forall X deps pf, ~ PowerCertChecks pTG deps (tGrothUniv X) (tGrothUniv X) pf).
  Parameter sound_lc_mahlo  : ClassicalMahloModel ->
      CertSound pLCMahlo /\ (forall deps pf, ~ PowerCertChecks pLCMahlo deps tBigMahlo tBigMahlo pf).
  Parameter sound_meas      : MeasurableModel ->
      CertSound pMeas /\ (forall deps pf, ~ PowerCertChecks pMeas deps tMeasUniv tMeasUniv pf).
  Parameter sound_woodin    : WoodinModel ->
      CertSound pWoodin /\ (forall deps pf, ~ PowerCertChecks pWoodin deps tWoodinUniv tWoodinUniv pf).
  Parameter sound_vopenka   : VopenkaModel ->
      CertSound pVopenka /\ (forall deps pf, ~ PowerCertChecks pVopenka deps tVopenkaUniv tVopenkaUniv pf).
End EXT_CERT_SPEC.
