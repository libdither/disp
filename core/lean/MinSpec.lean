/-
  Disp Minimal Layer 1 Reference Kernel (`core/min_kernel.disp`): Specification ONLY (Lean 4)
  ===========================================================================================
  THIS FILE CONTAINS ZERO TACTICS, ZERO PROOFS, AND ZERO `sorry`.
  Standalone against Layer 0 (`Tree` + `Semantics`) with ZERO dependency on `core/kernel.disp`.
-/
import Tree
import Semantics
import MinTree
import MinLift

namespace DispCore
namespace MinCore

def tEq    := MinLift.Eq_c2
def tSigma := MinLift.Sigma_m
def tPi    := MinLift.Pi_c2
def tUniv  (k : Nat) := MinLift.Universe_c1 (natToTree k)
def tW     := MinLift.W_c2

def tPair (A B : Tree) : Tree := tSigma A (Tree.fork Tree.leaf B)
def tFn   (A B : Tree) : Tree := tPi    A (Tree.fork Tree.leaf B)

def tAny   : Tree := MinTree.t_Any
def tEmpty : Tree := Tree.fork Tree.leaf tFalse
def tUnit  : Tree := MinTree.t_Unit

inductive PackedClaims : List (Tree × Tree) → Tree → Tree → Prop where
  | nil : PackedClaims [] MinTree.t_Unit .leaf
  | single {T v} : PackedClaims [(T, v)] T v
  | cons {T v rest U w P} : PackedClaims rest U w →
      EvalsTo2 MinTree.t_Pair T U P → PackedClaims ((T, v) :: rest) P (.fork v w)

namespace Cert
open MinLift
def ty (c : Tree) := pair_fst_m (pair_snd_m (pair_snd_m c))
def val (c : Tree) := pair_fst_m (pair_snd_m (pair_snd_m (pair_snd_m c)))
end Cert

def RowHandler (h : Tree) : Prop := ∃ row, EvalsTo MinTree.t_dispatch_row row h

def StackLe (h k : Tree) : Prop :=
  ∀ T v pf, EvalsTo4 MinTree.t_check_eff h T v pf tTrue →
    EvalsTo4 MinTree.t_check_eff k T v pf tTrue

structure MinBSpec : Prop where
  valid_rows : ∀ row h, EvalsTo MinTree.t_dispatch_row row h → RowHandler h
  check_eff_sound :
    ∀ h T v pf, RowHandler h → EvalsTo4 MinTree.t_check_eff h T v pf tTrue → SemInhabits T v
  no_empty :
    ∀ h v pf, RowHandler h → ¬ EvalsTo4 MinTree.t_check_eff h tEmpty v pf tTrue
  no_unit_to_empty :
    ∀ h f pf, RowHandler h → ¬ EvalsTo4 MinTree.t_check_eff h (tFn tUnit tEmpty) f pf tTrue
  no_false_eq :
    ∀ h v pf, RowHandler h →
      ¬ EvalsTo4 MinTree.t_check_eff h (tEq (natToTree 0) (natToTree 1)) v pf tTrue
  no_type_in_type :
    ∀ h k pf, RowHandler h → ¬ EvalsTo4 MinTree.t_check_eff h (tUniv k) (tUniv k) pf tTrue
  no_inf_w :
    ∀ h v pf, RowHandler h →
      ¬ EvalsTo4 MinTree.t_check_eff h (tW tUnit (Tree.fork Tree.leaf tUnit)) v pf tTrue
  no_eff_pure :
    ∀ h T v x, RowHandler h → ¬ EvalsTo4 MinTree.t_check_eff h T v (tEffPure x) tTrue
  stack_monotone :
    ∀ row larger h k, EvalsTo2 MinTree.t_row_subset row larger tTrue →
      EvalsTo MinTree.t_dispatch_row row h → EvalsTo MinTree.t_dispatch_row larger k → StackLe h k
  check_cert_sound :
    ∀ row deps T v proof,
      EvalsTo MinTree.t_B (.fork row (.fork deps (.fork T (.fork v proof)))) tTrue →
      SemInhabits T v

end MinCore
end DispCore
