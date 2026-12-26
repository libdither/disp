/-
  Disp Minimal Layer 1 Reference Kernel: Zero-Axiom External Refinement Witnesses (Lean 4)
  ========================================================================================
  Grounded directly at Layer 1 `core/min_kernel.disp` (`MinTree.t_check_cert`, 819 total `.disp` LOC)
  with ZERO dependency on `core/kernel.disp`!
    Hop 1: `MinTree.t_check_cert ←[id]     F_min_fast`  (O(1) structural header guard)
    Hop 2: `F_min_fast           ←[D_prod] F_prod_min`  (production-syntax Poly translator eliminating
                                                         BOTH `StepGoal` and `MemoEval` + `SameClaimCheck`
                                                         enforcing `(ty, val)` & transitive `ImportPath` rows)
  Every theorem depends ONLY on Lean's `[propext, Quot.sound]`.
-/
import MinTransfer
import MinWitnessTree
import MinWitnessLift
import MinWitnessSteps

namespace DispCore
namespace MinWitness
open MinTree MinLift MinCore MinWitnessTree MinWitnessLift MinWitnessSteps

set_option maxRecDepth 200000
set_option maxHeartbeats 4000000

-- ================================================================
-- 1. Hop 1: `MinTree.t_check_cert ← F_min_fast` (`D = id_comb`, `sc = tree_eq`)
-- ================================================================

theorem mhop1_accepted : EvalsTo MinTree.t_check_cert MinWitnessTree.t_cert_mhop1 tTrue :=
  cert_mhop1_ok ▸ check_cert_l1 MinWitnessTree.t_cert_mhop1

private theorem make_mfast_at_min : make_mfast_m MinTree.t_check_cert = MinWitnessTree.t_F_min_fast := rfl

private theorem fam_mhop1_eq (M : Tree) :
    fam_mhop1_m M = refinesType M (make_mfast_m M) t_id_comb t_tree_eq := rfl

theorem mhop1_certified :
    Refines MinTree.t_check_cert MinWitnessTree.t_F_min_fast t_id_comb ∧
    CertifiedChecker MinWitnessTree.t_F_min_fast := by
  have h := certified_transfer_param (mkF := make_mfast_m)
    minCertified minTotal sameClaimCheck_eq
    (fun M _ => by rw [← fam_mhop1_eq M]; exact fam_mhop1_l1 M)
    mhop1_accepted
  rw [make_mfast_at_min] at h
  exact h

theorem F_min_fast_total : TotalChecker MinWitnessTree.t_F_min_fast :=
  fun c => ⟨F_min_fast_m c, F_min_fast_l1 c⟩

-- ================================================================
-- 2. Computable `SameClaimCheck` witness for `msame_claim_check`
-- ================================================================

private theorem row_subset_is_bool (r a : Tree) : row_subset_m r a = .leaf ∨ row_subset_m r a = .stem .leaf := by
  induction r with
  | leaf => exact Or.inl rfl
  | stem _ _ => exact Or.inr rfl
  | fork c rest _ ih =>
    unfold row_subset_m
    cases row_has_m a c with
    | leaf => exact ih
    | stem _ | fork _ _ => exact Or.inr rfl

private theorem mcert_rows_go_eq (node : Tree) :
    (∀ allowed, mcert_rows_go_m node .leaf allowed = certRowsOk allowed node) ∧
    (∀ allowed, mcert_rows_go_m node (.stem .leaf) allowed = certRowsOk.depsRowsOk allowed node) := by
  induction node using payloadInd with
  | leaf =>
    refine ⟨fun allowed => ?_, fun allowed => rfl⟩
    unfold mcert_rows_go_m certRowsOk TransferCore.certRowsOk
    dsimp only [minTransferEnv]
    have hrs : row_subset_m (pair_fst_m .leaf) allowed = .leaf := rfl
    rw [hrs]; rfl
  | stem xs _ =>
    refine ⟨fun allowed => ?_, fun allowed => rfl⟩
    unfold mcert_rows_go_m certRowsOk TransferCore.certRowsOk
    dsimp only [minTransferEnv]
    simp only [pair_fst_m, triT, selT]
    rcases row_subset_is_bool xs allowed with h | h <;> rw [h] <;> rfl
  | fork xl xr ihl ihr ihf _ =>
    constructor
    · intro allowed
      unfold mcert_rows_go_m certRowsOk TransferCore.certRowsOk
      dsimp only [minTransferEnv]
      simp only [selT, pair_fst_m, triT]
      cases hsub : row_subset_m xl allowed with
      | leaf =>
        cases xr with
        | leaf => rfl
        | stem _ => rfl
        | fork deps rest1 =>
          cases rest1 with
          | leaf => rfl
          | stem _ => rfl
          | fork ty rest2 =>
            cases rest2 with
            | leaf => rfl
            | stem _ => rfl
            | fork val pf =>
              simp only [is_fork_m, pair_snd_m, triT]
              exact ihf.2 xl
      | stem _ | fork _ _ => rfl
    · intro allowed
      unfold mcert_rows_go_m certRowsOk.depsRowsOk TransferCore.certRowsOk.depsRowsOk
      simp only [selT]
      rw [ihl.1 allowed, ihr.2 allowed]
      rfl

theorem msameClaimCheck_witness : SameClaimCheck MinWitnessTree.t_msame_claim_check := by
  intro c d ⟨f, e1, e2⟩
  rw [evalsTo_det e1 (msame_claim_check_l1 c)] at e2
  have hm := evalsTo_det (msame_claim_check_l2 c d) e2
  unfold msame_claim_check_m at hm
  rcases selT_cases hm with ⟨hty, hm1⟩ | ⟨_, hbad⟩
  · rcases selT_cases hm1 with ⟨hval, hm2⟩ | ⟨_, hbad⟩
    · rcases selT_cases hm2 with ⟨hrow, hdeps⟩ | ⟨_, hbad⟩
      · unfold mcert_rows_ok_m at hdeps
        rw [(mcert_rows_go_eq c).1 (pair_fst_m c)] at hdeps
        exact sameClaim_of_certRowsOk (tree_eq_inv _ _ hty) (tree_eq_inv _ _ hval) hrow hdeps
      · cases hbad
    · cases hbad
  · cases hbad

private theorem msameClaimCheck_total : TotalBinary MinWitnessTree.t_msame_claim_check :=
  fun c => ⟨msame_claim_check_c1 c, msame_claim_check_l1 c,
            fun d => ⟨msame_claim_check_m c d, msame_claim_check_l2 c d⟩⟩

private theorem D_prod_total : TotalChecker MinWitnessTree.t_D_prod :=
  fun c => ⟨D_prod_m c, D_prod_l1 c⟩

-- ================================================================
-- 3. Hop 2: `F_min_fast ← F_prod_min` (non-identity `D_prod`, chained!)
-- ================================================================

private theorem F_min_fast_of_fork {c : Tree} (hf : is_fork_m c = .leaf) (hc : check_cert_m c = tTrue) :
    F_min_fast_m c = tTrue := by
  unfold F_min_fast_m; rw [hf]; exact hc

theorem mhop2_accepted : EvalsTo MinWitnessTree.t_F_min_fast MinWitnessTree.t_cert_mhop2 tTrue :=
  F_min_fast_of_fork rfl cert_mhop2_ok ▸ F_min_fast_l1 MinWitnessTree.t_cert_mhop2

private theorem make_mchecked_at_prod :
    make_mchecked_m MinWitnessTree.t_D_prod MinWitnessTree.t_msame_claim_check MinWitnessTree.t_F_min_fast =
    MinWitnessTree.t_F_prod_min := rfl

private theorem fam_mhop2_1_eq (D : Tree) :
    fam_mhop2_1_m D = tPi (tPi t_Tree (tK (tPi t_Tree (tK t_Tree)))) (fam_mhop2_2_c1 D) := rfl

private theorem fam_mhop2_2_eq (D sc : Tree) :
    fam_mhop2_2_m D sc = tPi (tPi t_Tree (tK t_Tree)) (fam_mhop2_c2 D sc) := rfl

private theorem fam_mhop2_eq (D sc M : Tree) :
    fam_mhop2_m D sc M = refinesType M (make_mchecked_m D sc M) D sc := rfl

theorem mhop2_chained :
    Refines MinTree.t_check_cert MinWitnessTree.t_F_prod_min
      (compose_m t_id_comb MinWitnessTree.t_D_prod) ∧
    CertifiedChecker MinWitnessTree.t_F_prod_min := by
  have h2 := certified_transfer_universal (mkF := make_mchecked_m)
    mhop1_certified.2 F_min_fast_total D_prod_total msameClaimCheck_witness msameClaimCheck_total
    (fun D _ => by rw [← fam_mhop2_1_eq D]; exact fam_mhop2_1_l1 D)
    (fun D sc _ _ => by rw [← fam_mhop2_2_eq D sc]; exact fam_mhop2_2_l2 D sc)
    (fun D sc M _ _ _ => by rw [← fam_mhop2_eq D sc M]; exact fam_mhop2_l3 D sc M)
    mhop2_accepted
  rw [make_mchecked_at_prod] at h2
  exact ⟨refines_trans mhop1_certified.1 h2.1, h2.2⟩

#print axioms mhop1_accepted
#print axioms mhop1_certified
#print axioms F_min_fast_total
#print axioms msameClaimCheck_witness
#print axioms mhop2_accepted
#print axioms mhop2_chained

end MinWitness
end DispCore
