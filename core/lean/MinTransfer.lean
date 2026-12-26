/-
  Disp Minimal Reference Kernel: Parameterized Certified Transfer & Transitive Chaining (Lean 4)
  ==============================================================================================
  Instantiates `TransferCore` for standalone Layer 1 `core/min_kernel.disp` (`MinTree.t_check_cert`),
  with ZERO dependency on `core/kernel.disp`.
-/
import MinRealizability
import TransferCore

namespace DispCore
namespace MinCore
open MinTree MinLift DispCore.Effects DispCore.MinCore.Effects

set_option maxRecDepth 100000
set_option maxHeartbeats 4000000

def tData : Tree := Tree.stem (Tree.stem (Tree.fork Tree.leaf (tree_eq_c1 tTrue)))
def Data_m (P : Tree) : Tree := Tree.fork (Tree.stem (Tree.fork Tree.leaf (tree_eq_c1 tTrue))) P
theorem Data_l1 (P : Tree) : EvalsTo tData P (Data_m P) := evals_stem _ _

theorem tySemEff_data (P : Tree) :
    EffTy 0 (Data_m P) (fun v => EvalsTo (Data_m P) v tTrue) := by
  apply tySemEff_bool
  intro v r h
  obtain ⟨g, hg, rest⟩ := reaches_evals_inv (reaches_S_inv h)
  have eq := evalsTo_det hg (evals_K _ _)
  subst g
  have hk : ∀ y, tree_eq_c1 tTrue ≠ Tree.fork Tree.leaf y := by intro y e; cases e
  obtain ⟨u, _, hu⟩ := reaches_evals_inv (deliver_S_notK_inv hk rest)
  rw [mDeliver_res] at hu
  rw [evalsTo_det (show EvalsTo (tree_eq_c1 tTrue) u r from hu) (tree_eq_l2 tTrue u)]
  exact tree_eq_bool _ _

def t_ROW_ELIM : Tree :=
  Tree.fork (Tree.fork .leaf .leaf)
    (Tree.fork (Tree.fork (natToTree 1) .leaf)
      (Tree.fork (Tree.fork (natToTree 3) .leaf)
        (Tree.fork (Tree.fork (natToTree 4) .leaf)
          (Tree.fork (Tree.fork (natToTree 5) .leaf) .leaf))))

def ElimRow := RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = Tree.leaf)

abbrev minTransferEnv : TransferCore.TransferEnv where
  t_id_comb := MinTree.t_id_comb
  t_tree_eq := MinTree.t_tree_eq
  t_Pair := MinTree.t_Pair
  t_Pi := MinTree.t_Pi
  t_Tree := MinTree.t_Tree
  t_Eq := MinTree.t_Eq
  t_Data := tData
  t_ROW_ELIM := t_ROW_ELIM
  tEmpty := tEmpty
  pair_fst_m := pair_fst_m
  pair_snd_m := pair_snd_m
  row_has_m := row_has_m
  row_subset_m := row_subset_m
  compose_m := compose_m
  delayed_c1 := delayed_c1
  delayed_m := delayed_m
  Data_m := Data_m
  Pair_c1 := Pair_c1
  Pi_c1 := Pi_c1
  Eq_c1 := Eq_c1
  tPi := tPi
  tPair := tPair
  tEq := tEq
  tree_eq_c1 := tree_eq_c1
  tree_eq_m := tree_eq_m
  PackedClaims := PackedClaims
  ImportPath := ImportPath
  RowPolicy := RowPolicy
  ElimRow := ElimRow
  Formed := Formed
  ExactIn := ExactIn
  SigmaSem := SigmaSem
  packed_single := fun _ _ => .single
  exact_iff := exact_iff
  elim_row_of := fun h => h
  elim_row_self := fun _ h => h
  pair_fst_fork := fun _ _ => rfl
  pair_snd_fork := fun _ _ => rfl
  row_has_fork := fun _ _ _ => rfl
  row_has_leaf_ne := fun _ h => Tree.noConfusion h
  row_has_stem_ne := fun _ _ h => Tree.noConfusion h
  row_has_allowed := fun sub hit => row_has_allowed sub hit
  row_policy_iff := Iff.rfl
  import_path_ind := fun Q h1 h2 _ _ path => by
    induction path with
    | here => exact h1 _
    | step edge rest ih => exact h2 _ _ _ _ _ _ _ edge rest ih
  import_path_cases := fun path => by
    cases path with
    | here => exact Or.inl rfl
    | step edge rest => exact Or.inr ⟨_, edge, rest⟩
  import_path_step := fun edge rest => .step edge rest
  evals_id := evals_I
  compose_def := fun _ _ => rfl
  delayed_l2 := delayed_l2
  delayed_def := fun _ _ => rfl
  Data_l1 := Data_l1
  Data_def := fun _ => rfl
  Pair_l1 := Pair_l1
  Pair_l2 := Pair_l2
  Pi_l1 := Pi_l1
  Pi_l2 := Pi_l2
  Eq_l1 := Eq_l1
  Eq_l2 := Eq_l2
  tree_eq_l1 := tree_eq_l1
  tree_eq_l2 := tree_eq_l2
  tree_eq_c1_notK := fun x _ h => by cases x <;> cases h
  tree_eq_refl := tree_eq_refl
  tree_eq_inv := tree_eq_inv
  tree_total := tree_total
  tySemEff_data := tySemEff_data
  tySemEff_pi := fun hA hF hB => tySemEff_pi hA hF hB
  tySemEff_pair := fun hA hB => tySemEff_sigma
    ⟨hA, fun x _ => ⟨_, evals_K _ x⟩, fun x _ _ e => by rw [evalsTo_det e (evals_K _ x)]; exact hB⟩
  sigma_elim := fun {PA Q p} hp => by
    cases p with
    | leaf | stem => exact False.elim hp
    | fork x y => exact ⟨x, y, rfl, hp.1, hp.2⟩
  tEq_tySem := tEq_tySem
  tEq_eval_true_inv := fun h => (tEq_eval_true_inv h).2
  tEmpty_absurd := fun h => K_eval_false_absurd (h 0 (fun v => EvalsTo tEmpty v tTrue) tEmpty_tySem)
  reaches_S_inv := reaches_S_inv
  reaches_evals_inv := reaches_evals_inv
  deliver_S_notK_inv := deliver_S_notK_inv
  mDeliver_res := mDeliver_res

abbrev CertifiedChecker := TransferCore.CertifiedChecker minTransferEnv
abbrev SameClaim := TransferCore.SameClaim minTransferEnv
abbrev Refines := TransferCore.Refines minTransferEnv
abbrev SameClaimCheck := TransferCore.SameClaimCheck minTransferEnv
abbrev TotalChecker := TransferCore.TotalChecker
abbrev TotalBinary := TransferCore.TotalBinary
abbrev tS := TransferCore.tS
abbrev tK := TransferCore.tK
abbrev refinesRhs := TransferCore.refinesRhs minTransferEnv
abbrev refinesFam := TransferCore.refinesFam minTransferEnv
abbrev refinesType := TransferCore.refinesType minTransferEnv
abbrev eqComparison := TransferCore.eqComparison minTransferEnv
abbrev certRowsOk := TransferCore.certRowsOk minTransferEnv
abbrev certRowsOk.depsRowsOk := TransferCore.certRowsOk.depsRowsOk minTransferEnv

theorem CertifiedChecker.cert_sound {M row deps T v pf} (hM : CertifiedChecker M)
    (ok : EvalsTo M (.fork row (.fork deps (.fork T (.fork v pf)))) tTrue) :
    SemInhabits T v := TransferCore.CertifiedChecker.cert_sound hM ok
theorem CertifiedChecker.realizes {M k row deps T v pf} (hM : CertifiedChecker M)
    (form : Formed k T)
    (ok : EvalsTo M (.fork row (.fork deps (.fork T (.fork v pf)))) tTrue) :
    ExactIn T v := TransferCore.CertifiedChecker.realizes hM form ok
theorem CertifiedChecker.elim_policy {M body dst} (hM : CertifiedChecker M)
    (ok : EvalsTo M (.fork t_ROW_ELIM body) tTrue)
    (path : ImportPath (.fork t_ROW_ELIM body) dst) :
    ElimRow (pair_fst_m dst) := TransferCore.CertifiedChecker.elim_policy hM ok path

theorem minCertified : CertifiedChecker MinTree.t_check_cert where
  entries_sound ok packed := check_cert_entries_sound ok packed
  policy_sound ok path safe := import_policy path (evalsTo_det (check_cert_l1 _) ok) safe

theorem minTotal : TotalChecker MinTree.t_check_cert :=
  fun c => ⟨check_cert_m c, check_cert_l1 c⟩

theorem sameClaim_refl (c : Tree) : SameClaim c c := TransferCore.sameClaim_refl minTransferEnv c
theorem sameClaim_trans {c c1 d : Tree} (h1 : SameClaim c c1) (h2 : SameClaim c1 d) : SameClaim c d :=
  TransferCore.sameClaim_trans h1 h2
theorem refines_refl (M : Tree) : Refines M M t_id_comb := TransferCore.refines_refl minTransferEnv M
theorem refines_trans {M F1 F2 D1 D2 : Tree} (h1 : Refines M F1 D1) (h2 : Refines F1 F2 D2) :
    Refines M F2 (compose_m D1 D2) := TransferCore.refines_trans h1 h2
theorem transfer_of_refines {M F D : Tree} (hM : CertifiedChecker M) (hr : Refines M F D) :
    CertifiedChecker F := TransferCore.transfer_of_refines hM hr
theorem sameClaimCheck_eq : SameClaimCheck t_tree_eq := TransferCore.sameClaimCheck_eq minTransferEnv
theorem certRowsOk_policy {P : Tree → Prop} {c dst allowed : Tree}
    (ok : certRowsOk allowed c = tTrue) (path : ImportPath c dst) (safe : RowPolicy P (pair_fst_m c)) :
    RowPolicy P (pair_fst_m dst) := TransferCore.certRowsOk_policy ok path safe
theorem sameClaim_of_certRowsOk {c d : Tree}
    (hty : Cert.ty c = Cert.ty d) (hval : Cert.val c = Cert.val d)
    (hrow : row_subset_m (pair_fst_m d) (pair_fst_m c) = tTrue)
    (hdeps : certRowsOk (pair_fst_m c) c = tTrue) : SameClaim c d :=
  TransferCore.sameClaim_of_certRowsOk hty hval hrow hdeps
theorem sameClaim_of_same_header {row deps ty val pf1 pf2 : Tree} :
    SameClaim (.fork row (.fork deps (.fork ty (.fork val pf1))))
              (.fork row (.fork deps (.fork ty (.fork val pf2)))) :=
  TransferCore.sameClaim_of_same_header
theorem refines_formed (M F D sc : Tree) :
    EffTy 0 (refinesType M F D sc)
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun c g =>
          ForallSem (fun u => EvalsTo (Data_m (delayed_m F c)) u tTrue)
            (fun _ p =>
              SigmaSem (fun x => EvalsTo (Data_m (delayed_m (compose_m M D) c)) x tTrue)
                (fun _ y => EvalsTo (Data_m (delayed_m (tS sc D) c)) y tTrue) p) g)) :=
  TransferCore.refines_formed minTransferEnv M F D sc
theorem certified_transfer {M F D sc row deps v pf : Tree}
    (hM : CertifiedChecker M) (hsc : SameClaimCheck sc)
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (refinesType M F D sc) (.fork v pf)))) tTrue) :
    Refines M F D ∧ CertifiedChecker F := TransferCore.certified_transfer hM hsc accepted
theorem certified_chain {M F1 F2 D1 D2 sc1 sc2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree}
    (hM : CertifiedChecker M) (hsc1 : SameClaimCheck sc1) (hsc2 : SameClaimCheck sc2)
    (acc1 : EvalsTo M (.fork row1 (.fork deps1 (.fork (refinesType M F1 D1 sc1) (.fork v1 pf1)))) tTrue)
    (acc2 : EvalsTo F1 (.fork row2 (.fork deps2 (.fork (refinesType F1 F2 D2 sc2) (.fork v2 pf2)))) tTrue) :
    Refines M F2 (compose_m D1 D2) ∧ CertifiedChecker F2 :=
  TransferCore.certified_chain hM hsc1 hsc2 acc1 acc2
theorem eqComparison_formed {F M : Tree} {fM mM : Tree → Tree}
    (hf : ∀ c, EvalsTo F c (fM c)) (hm : ∀ c, EvalsTo M c (mM c)) :
    EffTy 0 (tPi t_Tree (eqComparison F M))
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun c y => EvalsTo (tEq (fM c) (mM c)) y tTrue)) :=
  TransferCore.eqComparison_formed (E := minTransferEnv) hf hm
theorem certified_transfer_eq {M F row deps v pf : Tree} {fM mM : Tree → Tree}
    (hM : CertifiedChecker M) (hf : ∀ c, EvalsTo F c (fM c)) (hm : ∀ c, EvalsTo M c (mM c))
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (tPi t_Tree (eqComparison F M)) (.fork v pf)))) tTrue) :
    Refines M F t_id_comb ∧ CertifiedChecker F := TransferCore.certified_transfer_eq hM hf hm accepted
theorem fnTreeTree_formed :
    EffTy 0 (tPi t_Tree (tK t_Tree))
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun _ r => EvalsTo t_Tree r tTrue)) :=
  TransferCore.fnTreeTree_formed minTransferEnv
theorem totalChecker_inhabit {M : Tree} (hM : TotalChecker M) :
    ForallSem (fun c => EvalsTo t_Tree c tTrue) (fun _ r => EvalsTo t_Tree r tTrue) M :=
  TransferCore.totalChecker_inhabit (E := minTransferEnv) hM
theorem certified_transfer_param {M fam D sc row deps v pf : Tree} {mkF : Tree → Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M) (hsc : SameClaimCheck sc)
    (hstep : ∀ M', TotalChecker M' → EvalsTo fam M' (refinesType M' (mkF M') D sc))
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (tPi (tPi t_Tree (tK t_Tree)) fam) (.fork v pf)))) tTrue) :
    Refines M (mkF M) D ∧ CertifiedChecker (mkF M) :=
  TransferCore.certified_transfer_param hM hM_tot hsc hstep accepted
theorem certified_chain_param
    {M fam1 fam2 D1 D2 sc1 sc2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree} {mkF1 mkF2 : Tree → Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M)
    (hsc1 : SameClaimCheck sc1) (hsc2 : SameClaimCheck sc2)
    (hstep1 : ∀ M', TotalChecker M' → EvalsTo fam1 M' (refinesType M' (mkF1 M') D1 sc1))
    (acc1 : EvalsTo M (.fork row1 (.fork deps1 (.fork (tPi (tPi t_Tree (tK t_Tree)) fam1) (.fork v1 pf1)))) tTrue)
    (hF1_tot : TotalChecker (mkF1 M))
    (hstep2 : ∀ M', TotalChecker M' → EvalsTo fam2 M' (refinesType M' (mkF2 M') D2 sc2))
    (acc2 : EvalsTo (mkF1 M) (.fork row2 (.fork deps2 (.fork (tPi (tPi t_Tree (tK t_Tree)) fam2) (.fork v2 pf2)))) tTrue) :
    Refines M (mkF2 (mkF1 M)) (compose_m D1 D2) ∧ CertifiedChecker (mkF2 (mkF1 M)) :=
  TransferCore.certified_chain_param hM hM_tot hsc1 hsc2 hstep1 acc1 hF1_tot hstep2 acc2
theorem fnTreeTree2_formed :
    EffTy 0 (tPi t_Tree (tK (tPi t_Tree (tK t_Tree))))
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun _ f => ForallSem (fun d => EvalsTo t_Tree d tTrue)
          (fun _ r => EvalsTo t_Tree r tTrue) f)) :=
  TransferCore.fnTreeTree2_formed minTransferEnv
theorem totalBinary_inhabit {sc : Tree} (hsc : TotalBinary sc) :
    ForallSem (fun c => EvalsTo t_Tree c tTrue)
      (fun _ f => ForallSem (fun d => EvalsTo t_Tree d tTrue)
        (fun _ r => EvalsTo t_Tree r tTrue) f) sc :=
  TransferCore.totalBinary_inhabit (E := minTransferEnv) hsc
theorem certified_transfer_universal
    {M fam1 D sc row deps v pf : Tree} {fam2 : Tree → Tree} {fam3 : Tree → Tree → Tree}
    {mkF : Tree → Tree → Tree → Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M) (hD_tot : TotalChecker D)
    (hsc : SameClaimCheck sc) (hsc_tot : TotalBinary sc)
    (hstep1 : ∀ D', TotalChecker D' → EvalsTo fam1 D' (tPi (tPi t_Tree (tK (tPi t_Tree (tK t_Tree)))) (fam2 D')))
    (hstep2 : ∀ D' sc', TotalChecker D' → TotalBinary sc' → EvalsTo (fam2 D') sc' (tPi (tPi t_Tree (tK t_Tree)) (fam3 D' sc')))
    (hstep3 : ∀ D' sc' M', TotalChecker D' → TotalBinary sc' → TotalChecker M' →
      EvalsTo (fam3 D' sc') M' (refinesType M' (mkF D' sc' M') D' sc'))
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (tPi (tPi t_Tree (tK t_Tree)) fam1) (.fork v pf)))) tTrue) :
    Refines M (mkF D sc M) D ∧ CertifiedChecker (mkF D sc M) :=
  TransferCore.certified_transfer_universal hM hM_tot hD_tot hsc hsc_tot hstep1 hstep2 hstep3 accepted
theorem chain_unit_demo {F1 F2 D1 D2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree}
    (acc1 : EvalsTo MinTree.t_check_cert
      (.fork row1 (.fork deps1 (.fork (refinesType MinTree.t_check_cert F1 D1 t_tree_eq) (.fork v1 pf1)))) tTrue)
    (acc2 : EvalsTo F1
      (.fork row2 (.fork deps2 (.fork (refinesType F1 F2 D2 t_tree_eq) (.fork v2 pf2)))) tTrue) :
    Refines MinTree.t_check_cert F2 (compose_m D1 D2) ∧ CertifiedChecker F2 :=
  certified_chain minCertified sameClaimCheck_eq sameClaimCheck_eq acc1 acc2

#print axioms minCertified
#print axioms sameClaim_refl
#print axioms sameClaim_trans
#print axioms refines_refl
#print axioms refines_trans
#print axioms transfer_of_refines
#print axioms sameClaimCheck_eq
#print axioms certRowsOk_policy
#print axioms sameClaim_of_certRowsOk
#print axioms sameClaim_of_same_header
#print axioms refines_formed
#print axioms certified_transfer
#print axioms certified_chain
#print axioms eqComparison_formed
#print axioms certified_transfer_eq
#print axioms minTotal
#print axioms fnTreeTree_formed
#print axioms certified_transfer_param
#print axioms certified_chain_param
#print axioms fnTreeTree2_formed
#print axioms certified_transfer_universal
#print axioms chain_unit_demo

end MinCore
end DispCore
