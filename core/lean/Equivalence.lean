import Handlers
import Transfer

namespace DispCore.Paired
open KernelTree KernelLift

theorem paired_imports : ImportsAgree exportedReplay flat :=
  fun _ _ h ty v => r_Ty_assume_verified_m h (same ty) (same v)

theorem paired_handlers : HandlersAgree exportedReplay flat :=
  fun row _ _ _ _ h _ _ hx n tail =>
    r_dispatch_row_m (same row) (useHandler h) (pack (pack hx (same n)) (same tail))

/-- Both actual exports, with arbitrary raw input and output. -/
theorem store_replay (c r : Tree) :
    EvalsTo KernelTree.t_check_cert c r ↔ EvalsTo FlatTree.t_check_cert c r :=
  replay_of_agreement paired_handlers paired_imports c r

/-- Identity translation preserves the entire tree, including all dependency rows. -/
def Transfer (c : Tree) : Prop :=
  ∃ d, EvalsTo t_id_comb c d ∧ c = d ∧ EvalsTo t_check_cert d tTrue ∧
    (∀ entries, PackedClaims entries (Cert.ty c) (Cert.val c) → AllInhabit entries) ∧
    (∀ P dst, ImportPath c dst → RowPolicy P (pair_fst_m c) → RowPolicy P (pair_fst_m dst))

private theorem transfer {c} (ok : EvalsTo t_check_cert c tTrue) : Transfer c :=
  ⟨c, evals_I c, rfl, ok, fun _ => check_cert_entries_sound ok,
    fun _ _ path => import_policy path (evalsTo_det (check_cert_l1 c) ok)⟩

theorem flat_transfer {c} (ok : EvalsTo FlatTree.t_check_cert c tTrue) : Transfer c :=
  transfer ((store_replay c tTrue).mpr ok)

/-- The closed claim compares the two actual results on each raw tree. -/
def comparison : Tree :=
  .fork (.stem (.fork (.stem (.fork .leaf t_Eq)) FlatTree.t_check_cert)) t_check_cert

def verdict (c : Tree) := tEq (FlatLift.check_cert_m c) (check_cert_m c)

private theorem compare_at (c : Tree) : EvalsTo comparison c (verdict c) :=
  evals_S (evals_S (evals_K _ _) (FlatLift.check_cert_l1 c) (Eq_l1 _))
    (check_cert_l1 c) (Eq_l2 _ _)

theorem comparison_formed : EffTy 0 (tPi t_Tree comparison)
    (ForallSem (fun c => EvalsTo t_Tree c tTrue) (fun c y => EvalsTo (verdict c) y tTrue)) := by
  apply Effects.tySemEff_pi (tySemEff_bool (T := t_Tree)
    (fun x _ e => .inl (evalsTo_det e (tree_total x))))
  · exact fun c _ => ⟨_, compare_at c⟩
  · intro c B _ e
    rw [evalsTo_det e (compare_at c)]
    exact tEq_tySem _ _

/-- This route requires a checked proof of the comparison. It does not use store_replay. -/
theorem certified_transfer {row deps v pf c}
    (accepted : EvalsTo t_B (.fork row (.fork deps (.fork (tPi t_Tree comparison) (.fork v pf)))) tTrue)
    (ok : EvalsTo FlatTree.t_check_cert c tTrue) : Transfer c := by
  have ⟨hr, _⟩ := DispCore.certified_transfer_eq kernelCertified FlatLift.check_cert_l1 check_cert_l1 accepted
  obtain ⟨d, hd, hM, _⟩ := hr c ok
  rw [evalsTo_det hd (evals_I c)] at hM
  exact transfer hM

/-- General parameterized route: any `refinesType` witness accepted by `t_check_cert`
    certifies `FlatTree.t_check_cert` as a `CertifiedChecker` without `store_replay`. -/
theorem flat_certified_of_refines {row deps v pf}
    (accepted : EvalsTo t_B
      (.fork row (.fork deps (.fork (refinesType t_check_cert FlatTree.t_check_cert t_id_comb t_tree_eq) (.fork v pf)))) tTrue) :
    CertifiedChecker FlatTree.t_check_cert :=
  (DispCore.certified_transfer kernelCertified sameClaimCheck_eq accepted).2

#print axioms r_passed_m
#print axioms paired_imports
#print axioms paired_handlers
#print axioms store_replay
#print axioms flat_transfer
#print axioms comparison_formed
#print axioms certified_transfer
#print axioms flat_certified_of_refines
end DispCore.Paired
