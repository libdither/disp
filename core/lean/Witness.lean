/-
  Disp Verified Core: Zero-Axiom External Refinement Witnesses (Lean 4)
  =====================================================================
  Independently verifies a 2-hop checker refinement chain grounded at locked `core/kernel.disp`:
    Hop 1 (Phase B2): `check_cert ← F_fast`   (`D = id`, `sc = tree_eq`)
    Hop 2 (Phase C1): `F_fast     ← F_batch`  (non-identity Poly monad morphism `D_batch`,
                                               `sc = same_claim_check` enforcing `(ty, val)` +
                                               transitive `ImportPath` `RowPolicy`),
  where Hop 1 is witnessed under `EvalsTo t_check_cert t_cert_hop1 tTrue`, Hop 2 is witnessed
  under `EvalsTo t_F_fast t_cert_hop2 tTrue`, and the 2-hop composition transfers full
  `CertifiedChecker` soundness to `F_batch` via `Transfer.certified_transfer_param` and
  `Transfer.certified_transfer_universal` with zero `sorry` and zero extra axioms.
-/
import Transfer
import WitnessTree
import WitnessLift
import WitnessSteps

namespace DispCore
namespace Witness
open KernelTree KernelLift WitnessTree WitnessLift WitnessSteps

set_option maxRecDepth 200000
set_option maxHeartbeats 4000000

-- ================================================================
-- 1. Hop 1: `check_cert ← F_fast` (`D = id_comb`, `sc = tree_eq`)
-- ================================================================

/-- Independent `EvalsTo` acceptance witness for Hop 1 under locked `core/kernel.disp`. -/
theorem hop1_accepted : EvalsTo KernelTree.t_check_cert WitnessTree.t_cert_hop1 tTrue :=
  cert_hop1_ok ▸ check_cert_l1 WitnessTree.t_cert_hop1

private theorem make_fast_at_kernel : make_fast_m KernelTree.t_check_cert = WitnessTree.t_F_fast := rfl

private theorem fam_hop1_eq (M : Tree) :
    fam_hop1_m M = refinesType M (make_fast_m M) t_id_comb t_tree_eq := rfl

/-- Hop 1 soundness transfer: `F_fast` refines `check_cert` via `id` and is a `CertifiedChecker`. -/
theorem hop1_certified :
    Refines KernelTree.t_check_cert WitnessTree.t_F_fast t_id_comb ∧
    CertifiedChecker WitnessTree.t_F_fast := by
  have h := certified_transfer_param (mkF := make_fast_m)
    kernelCertified kernelTotal sameClaimCheck_eq
    (fun M _ => by rw [← fam_hop1_eq M]; exact fam_hop1_l1 M)
    hop1_accepted
  rw [make_fast_at_kernel] at h
  exact h

/-- `F_fast` is total on all raw input trees (needed to instantiate Hop 2). -/
theorem F_fast_total : TotalChecker WitnessTree.t_F_fast :=
  fun c => ⟨F_fast_m c, F_fast_l1 c⟩

-- ================================================================
-- 2. Computable `SameClaimCheck` witness for `same_claim_check`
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

private theorem cert_rows_go_eq (node : Tree) :
    (∀ allowed, cert_rows_go_m node .leaf allowed = certRowsOk allowed node) ∧
    (∀ allowed, cert_rows_go_m node (.stem .leaf) allowed = certRowsOk.depsRowsOk allowed node) := by
  induction node using payloadInd with
  | leaf =>
    refine ⟨fun allowed => ?_, fun allowed => rfl⟩
    unfold cert_rows_go_m certRowsOk TransferCore.certRowsOk
    dsimp only [kernelTransferEnv]
    have hrs : row_subset_m (pair_fst_m .leaf) allowed = .leaf := rfl
    rw [hrs]; rfl
  | stem xs _ =>
    refine ⟨fun allowed => ?_, fun allowed => rfl⟩
    unfold cert_rows_go_m certRowsOk TransferCore.certRowsOk
    dsimp only [kernelTransferEnv]
    simp only [pair_fst_m, triT, selT]
    rcases row_subset_is_bool xs allowed with h | h <;> rw [h] <;> rfl
  | fork xl xr ihl ihr ihf _ =>
    constructor
    · intro allowed
      unfold cert_rows_go_m certRowsOk TransferCore.certRowsOk
      dsimp only [kernelTransferEnv]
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
      unfold cert_rows_go_m certRowsOk.depsRowsOk TransferCore.certRowsOk.depsRowsOk
      simp only [selT]
      rw [ihl.1 allowed, ihr.2 allowed]
      rfl

/-- `same_claim_check` satisfies `Transfer.SameClaimCheck`: enforces `(ty, val)` equality,
    root capability-row subset, and transitive `ImportPath` `RowPolicy` via `certRowsOk`. -/
theorem sameClaimCheck_witness : SameClaimCheck WitnessTree.t_same_claim_check := by
  intro c d ⟨f, e1, e2⟩
  rw [evalsTo_det e1 (same_claim_check_l1 c)] at e2
  have hm := evalsTo_det (same_claim_check_l2 c d) e2
  unfold same_claim_check_m at hm
  rcases selT_cases hm with ⟨hty, hm1⟩ | ⟨_, hbad⟩
  · rcases selT_cases hm1 with ⟨hval, hm2⟩ | ⟨_, hbad⟩
    · rcases selT_cases hm2 with ⟨hrow, hdeps⟩ | ⟨_, hbad⟩
      · unfold cert_rows_ok_m at hdeps
        rw [(cert_rows_go_eq c).1 (pair_fst_m c)] at hdeps
        exact sameClaim_of_certRowsOk (tree_eq_inv _ _ hty) (tree_eq_inv _ _ hval) hrow hdeps
      · cases hbad
    · cases hbad
  · cases hbad

private theorem sameClaimCheck_total : TotalBinary WitnessTree.t_same_claim_check :=
  fun c => ⟨same_claim_check_c1 c, same_claim_check_l1 c,
            fun d => ⟨same_claim_check_m c d, same_claim_check_l2 c d⟩⟩

private theorem D_batch_total : TotalChecker WitnessTree.t_D_batch :=
  fun c => ⟨D_batch_m c, D_batch_l1 c⟩

-- ================================================================
-- 3. Hop 2: `F_fast ← F_batch` (non-identity `D_batch`, chained!)
-- ================================================================

private theorem F_fast_of_fork {c : Tree} (hf : is_fork_m c = .leaf) (hc : check_cert_m c = tTrue) :
    F_fast_m c = tTrue := by
  unfold F_fast_m; rw [hf]; exact hc

/-- Independent `EvalsTo` acceptance witness for Hop 2 under Hop 1's certified checker `F_fast`. -/
theorem hop2_accepted : EvalsTo WitnessTree.t_F_fast WitnessTree.t_cert_hop2 tTrue :=
  F_fast_of_fork rfl cert_hop2_ok ▸ F_fast_l1 WitnessTree.t_cert_hop2

private theorem make_checked_at_batch :
    make_checked_m WitnessTree.t_D_batch WitnessTree.t_same_claim_check WitnessTree.t_F_fast =
    WitnessTree.t_F_batch := rfl

private theorem fam_hop2_1_eq (D : Tree) :
    fam_hop2_1_m D = tPi (tPi t_Tree (tK (tPi t_Tree (tK t_Tree)))) (fam_hop2_2_c1 D) := rfl

private theorem fam_hop2_2_eq (D sc : Tree) :
    fam_hop2_2_m D sc = tPi (tPi t_Tree (tK t_Tree)) (fam_hop2_c2 D sc) := rfl

private theorem fam_hop2_eq (D sc M : Tree) :
    fam_hop2_m D sc M = refinesType M (make_checked_m D sc M) D sc := rfl

/-- End-to-end 2-hop transitive refinement chain grounded at locked `core/kernel.disp`:
    `check_cert ←[id] F_fast ←[D_batch] F_batch` with zero extra axioms. -/
theorem hop2_chained :
    Refines KernelTree.t_check_cert WitnessTree.t_F_batch
      (compose_m t_id_comb WitnessTree.t_D_batch) ∧
    CertifiedChecker WitnessTree.t_F_batch := by
  have h2 := certified_transfer_universal (mkF := make_checked_m)
    hop1_certified.2 F_fast_total D_batch_total sameClaimCheck_witness sameClaimCheck_total
    (fun D _ => by rw [← fam_hop2_1_eq D]; exact fam_hop2_1_l1 D)
    (fun D sc _ _ => by rw [← fam_hop2_2_eq D sc]; exact fam_hop2_2_l2 D sc)
    (fun D sc M _ _ _ => by rw [← fam_hop2_eq D sc M]; exact fam_hop2_l3 D sc M)
    hop2_accepted
  rw [make_checked_at_batch] at h2
  exact ⟨refines_trans hop1_certified.1 h2.1, h2.2⟩

#print axioms hop1_accepted
#print axioms hop1_certified
#print axioms F_fast_total
#print axioms sameClaimCheck_witness
#print axioms hop2_accepted
#print axioms hop2_chained

end Witness
end DispCore
