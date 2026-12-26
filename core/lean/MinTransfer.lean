/-
  Disp Verified Core: Parameterized Certified Transfer & Transitive Chaining (Lean 4)
  ===================================================================================
  Generalizes relative-soundness transfer to arbitrary `(M, F, D, sc)` triples without
  totality assumptions on `M`, `F`, `D`, or `sc`, and composes arbitrary chains
  `M ← F₁ ← F₂ ← ...` grounded at an externally verified reference checker `M`.
-/
import MinRealizability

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

/-- External soundness & policy guarantee for any Tree Calculus checker `M`. -/
structure CertifiedChecker (M : Tree) : Prop where
  entries_sound : ∀ {c entries}, EvalsTo M c tTrue →
    PackedClaims entries (Cert.ty c) (Cert.val c) → AllInhabit entries
  policy_sound : ∀ {P c dst}, EvalsTo M c tTrue →
    ImportPath c dst → RowPolicy P (pair_fst_m c) → RowPolicy P (pair_fst_m dst)

theorem CertifiedChecker.cert_sound {M row deps T v pf} (hM : CertifiedChecker M)
    (ok : EvalsTo M (.fork row (.fork deps (.fork T (.fork v pf)))) tTrue) :
    SemInhabits T v :=
  hM.entries_sound ok .single T v (List.mem_singleton.mpr rfl)

theorem CertifiedChecker.realizes {M k row deps T v pf} (hM : CertifiedChecker M)
    (form : Formed k T)
    (ok : EvalsTo M (.fork row (.fork deps (.fork T (.fork v pf)))) tTrue) :
    ExactIn T v :=
  exact_iff.mpr ⟨⟨k, form⟩, hM.cert_sound ok⟩

theorem CertifiedChecker.elim_policy {M body dst} (hM : CertifiedChecker M)
    (ok : EvalsTo M (.fork t_ROW_ELIM body) tTrue)
    (path : ImportPath (.fork t_ROW_ELIM body) dst) :
    ElimRow (pair_fst_m dst) :=
  hM.policy_sound ok path (fun _ h => h)

/-- The locked `core/kernel.disp` checker satisfies `CertifiedChecker`. -/
theorem minCertified : CertifiedChecker MinTree.t_check_cert where
  entries_sound ok packed := check_cert_entries_sound ok packed
  policy_sound ok path safe := import_policy path (evalsTo_det (check_cert_l1 _) ok) safe

/-- Claim, root-row, and transitive dependency-policy preservation across translation. -/
def SameClaim (c d : Tree) : Prop :=
  Cert.ty c = Cert.ty d ∧
  Cert.val c = Cert.val d ∧
  (∀ P, RowPolicy P (pair_fst_m c) → RowPolicy P (pair_fst_m d)) ∧
  (∀ P dst, ImportPath c dst →
    (∀ dst', ImportPath d dst' → RowPolicy P (pair_fst_m d) → RowPolicy P (pair_fst_m dst')) →
    RowPolicy P (pair_fst_m c) → RowPolicy P (pair_fst_m dst))

theorem sameClaim_refl (c : Tree) : SameClaim c c :=
  ⟨rfl, rfl, fun _ h => h, fun _ _ path hP safe => hP _ path safe⟩

theorem sameClaim_trans {c c1 d : Tree} (h1 : SameClaim c c1) (h2 : SameClaim c1 d) :
    SameClaim c d :=
  ⟨h1.1.trans h2.1, h1.2.1.trans h2.2.1,
   fun P safe => h2.2.2.1 P (h1.2.2.1 P safe),
   fun P dst path hM safe =>
     h1.2.2.2 P dst path (fun dst1 path1 safe1 => h2.2.2.2 P dst1 path1 hM safe1) safe⟩

/-- Relative soundness: every `F`-accepted certificate translates via `D` to an `M`-accepted
    certificate establishing the same claim and preserving every reachable capability row. -/
def Refines (M F D : Tree) : Prop :=
  ∀ c, EvalsTo F c tTrue → ∃ d, EvalsTo D c d ∧ EvalsTo M d tTrue ∧ SameClaim c d

theorem refines_refl (M : Tree) : Refines M M t_id_comb :=
  fun c ok => ⟨c, evals_I c, ok, sameClaim_refl c⟩

theorem refines_trans {M F1 F2 D1 D2 : Tree}
    (h1 : Refines M F1 D1) (h2 : Refines F1 F2 D2) :
    Refines M F2 (compose_m D1 D2) := by
  intro c ok2
  obtain ⟨c1, e2, ok1, sc1⟩ := h2 c ok2
  obtain ⟨d, e1, okM, sc2⟩ := h1 c1 ok1
  exact ⟨d, evals_S (evals_K D1 c) e2 e1, okM, sameClaim_trans sc1 sc2⟩

theorem transfer_of_refines {M F D : Tree} (hM : CertifiedChecker M) (hr : Refines M F D) :
    CertifiedChecker F where
  entries_sound {c entries} ok packed := by
    obtain ⟨d, _, okM, sc⟩ := hr c ok
    rw [sc.1, sc.2.1] at packed
    exact hM.entries_sound okM packed
  policy_sound {P c dst} ok path safe := by
    obtain ⟨d, _, okM, sc⟩ := hr c ok
    exact sc.2.2.2 P dst path (fun dst' path' safe' => hM.policy_sound okM path' safe') safe

-- ================================================================
-- Computable `SameClaim` checks and reusable soundness criteria
-- ================================================================

/-- A Tree Calculus binary predicate `sc` is sound when `sc c d ⇓ true` implies `SameClaim c d`. -/
def SameClaimCheck (sc : Tree) : Prop :=
  ∀ c d, EvalsTo2 sc c d tTrue → SameClaim c d

theorem sameClaimCheck_eq : SameClaimCheck t_tree_eq := by
  intro c d ⟨f, e1, e2⟩
  rw [evalsTo_det e1 (tree_eq_l1 c)] at e2
  have eq := tree_eq_inv c d (evalsTo_det (tree_eq_l2 c d) e2)
  subst eq
  exact sameClaim_refl c

/-- Transitive row-subset check on every node reachable in a raw certificate's dependency DAG. -/
def certRowsOk (allowed : Tree) (node : Tree) : Tree :=
  selT (row_subset_m (pair_fst_m node) allowed)
    (match node with
     | .fork row (.fork deps (.fork _ (.fork _ _))) => depsRowsOk row deps
     | _ => tTrue)
    tFalse
where
  depsRowsOk (allowed : Tree) : Tree → Tree
    | .fork dep rest => selT (certRowsOk allowed dep) (depsRowsOk allowed rest) tFalse
    | _ => tTrue

private theorem row_subset_policy {P : Tree → Prop} {row larger : Tree}
    (sub : row_subset_m row larger = tTrue) (safe : RowPolicy P larger) :
    RowPolicy P row :=
  fun cap hit => safe cap (row_has_allowed sub hit)

private theorem depsRowsOk_mem {allowed deps dep : Tree}
    (ok : certRowsOk.depsRowsOk allowed deps = tTrue)
    (edge : row_has_m deps dep = tTrue) :
    certRowsOk allowed dep = tTrue := by
  induction deps with
  | leaf | stem => cases edge
  | fork hd tl _ ih =>
    unfold certRowsOk.depsRowsOk at ok
    rcases selT_cases ok with ⟨hhd, htl⟩ | ⟨_, hf⟩
    · unfold row_has_m at edge
      rcases selT_cases edge with ⟨heq, _⟩ | ⟨_, hrest⟩
      · rw [← tree_eq_inv hd dep heq]; exact hhd
      · exact ih htl hrest
    · cases hf

theorem certRowsOk_policy {P : Tree → Prop} {c dst allowed : Tree}
    (ok : certRowsOk allowed c = tTrue)
    (path : ImportPath c dst)
    (safe : RowPolicy P (pair_fst_m c)) :
    RowPolicy P (pair_fst_m dst) := by
  induction path generalizing allowed with
  | here => exact safe
  | @step row deps T v pf dep dst edge _ ih =>
    unfold certRowsOk at ok
    rcases selT_cases ok with ⟨_, hdeps⟩ | ⟨_, hf⟩
    · have hdep := depsRowsOk_mem hdeps edge
      have hsub : row_subset_m (pair_fst_m dep) row = tTrue := by
        unfold certRowsOk at hdep
        rcases selT_cases hdep with ⟨hs, _⟩ | ⟨_, hbad⟩
        · exact hs
        · cases hbad
      exact ih hdep (row_subset_policy hsub safe)
    · cases hf

theorem sameClaim_of_certRowsOk {c d : Tree}
    (hty : Cert.ty c = Cert.ty d) (hval : Cert.val c = Cert.val d)
    (hrow : row_subset_m (pair_fst_m d) (pair_fst_m c) = tTrue)
    (hdeps : certRowsOk (pair_fst_m c) c = tTrue) :
    SameClaim c d :=
  ⟨hty, hval,
   fun _ safe => row_subset_policy hrow safe,
   fun _ _ path _ safe => certRowsOk_policy hdeps path safe⟩

/-- Proof-only translation criterion: identical `(row, deps, ty, val)` preserves `SameClaim`. -/
theorem sameClaim_of_same_header {row deps ty val pf1 pf2 : Tree} :
    SameClaim (.fork row (.fork deps (.fork ty (.fork val pf1))))
              (.fork row (.fork deps (.fork ty (.fork val pf2)))) := by
  refine ⟨rfl, rfl, fun _ h => h, fun P dst path hP safe => ?_⟩
  cases path with
  | here => exact safe
  | step edge rest => exact hP dst (.step edge rest) safe

-- ================================================================
-- Exported `disp` refinement type `refinesType` and `EffTy 0` formation
-- ================================================================

def tS (a b : Tree) : Tree := .fork (.stem a) b
def tK (a : Tree) : Tree := .fork .leaf a

def refinesRhs (M D sc : Tree) : Tree :=
  tS (compose_m t_Pair (compose_m tData (delayed_c1 (compose_m M D))))
     (compose_m tData (delayed_c1 (tS sc D)))

def refinesFam (M F D sc : Tree) : Tree :=
  tS (compose_m t_Pi (compose_m tData (delayed_c1 F)))
     (compose_m (.stem .leaf) (refinesRhs M D sc))

/-- Exact combinator tree matching `disp`'s
    `Pi(Tree, {c} => Pi(Data(delayed(F, c)), {_} =>
      Pair(Data(delayed(compose(M, D), c)), Data(delayed({x} => sc(x, D(x)), c)))))`. -/
def refinesType (M F D sc : Tree) : Tree :=
  tPi t_Tree (refinesFam M F D sc)

private theorem data_delayed_eval (P c : Tree) :
    EvalsTo (compose_m tData (delayed_c1 P)) c (Data_m (delayed_m P c)) :=
  evals_S (evals_K tData c) (delayed_l2 P c) (Data_l1 (delayed_m P c))

private theorem refinesRhs_eval (M D sc c : Tree) :
    EvalsTo (refinesRhs M D sc) c
      (tPair (Data_m (delayed_m (compose_m M D) c)) (Data_m (delayed_m (tS sc D) c))) :=
  evals_S
    (evals_S (evals_K t_Pair c) (data_delayed_eval (compose_m M D) c) (Pair_l1 _))
    (data_delayed_eval (tS sc D) c)
    (Pair_l2 _ _)

private theorem refinesFam_eval (M F D sc c : Tree) :
    EvalsTo (refinesFam M F D sc) c
      (tPi (Data_m (delayed_m F c))
        (tK (tPair (Data_m (delayed_m (compose_m M D) c)) (Data_m (delayed_m (tS sc D) c))))) :=
  evals_S
    (evals_S (evals_K t_Pi c) (data_delayed_eval F c) (Pi_l1 _))
    (evals_S (evals_K (.stem .leaf) c) (refinesRhs_eval M D sc c) (evals_stem .leaf _))
    (Pi_l2 _ _)

/-- `refinesType M F D sc` is formed at universe 0 for ALL trees `M F D sc` (no totality assumptions). -/
theorem refines_formed (M F D sc : Tree) :
    EffTy 0 (refinesType M F D sc)
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun c g =>
          ForallSem (fun u => EvalsTo (Data_m (delayed_m F c)) u tTrue)
            (fun _ p =>
              SigmaSem (fun x => EvalsTo (Data_m (delayed_m (compose_m M D) c)) x tTrue)
                (fun _ y => EvalsTo (Data_m (delayed_m (tS sc D) c)) y tTrue) p) g)) := by
  apply tySemEff_pi (tySemEff_bool (T := t_Tree)
    (fun x _ e => .inl (evalsTo_det e (tree_total x))))
  · exact fun c _ => ⟨_, refinesFam_eval M F D sc c⟩
  · intro c B _ e
    rw [evalsTo_det e (refinesFam_eval M F D sc c)]
    apply tySemEff_pi (tySemEff_data (delayed_m F c))
    · exact fun u _ => ⟨_, evals_K _ u⟩
    · intro u C _ eC
      rw [evalsTo_det eC (evals_K _ u)]
      exact tySemEff_sigma
        ⟨tySemEff_data (delayed_m (compose_m M D) c),
         fun x _ => ⟨_, evals_K _ x⟩,
         fun x D' _ eD' => by rw [evalsTo_det eD' (evals_K _ x)]; exact tySemEff_data (delayed_m (tS sc D) c)⟩

private theorem delay_inv {P c u r : Tree} (h : EvalsTo (delayed_m P c) u r) : EvalsTo P c r := by
  unfold EvalsTo mStart at h
  rw [reaches_iff_step] at h
  cases P with
  | fork l r' =>
    cases l with
    | leaf =>
      have e := mAdvance_det (reaches_of_step h)
        (show EvalsTo (delayed_m (.fork .leaf r') c) u r' from evals_S_K (evals_K _ u))
      exact e.symm ▸ evals_K r' c
    | _ => exact h
  | _ => exact h

private theorem data_delayed_to {P c u : Tree} (h : EvalsTo (Data_m (delayed_m P c)) u tTrue) :
    EvalsTo P c tTrue := by
  change EvalsTo (compose_m (tree_eq_c1 tTrue) (delayed_m P c)) u tTrue at h
  obtain ⟨g, hg, rest⟩ := reaches_evals_inv (reaches_S_inv h)
  have eg := evalsTo_det hg (evals_K _ _)
  subst eg
  have hk : ∀ y, tree_eq_c1 tTrue ≠ Tree.fork Tree.leaf y := by intro y e; cases e
  obtain ⟨v, hv, heq⟩ := reaches_evals_inv (deliver_S_notK_inv hk rest)
  rw [mDeliver_res] at heq
  have ev := tree_eq_inv tTrue v (evalsTo_det (tree_eq_l2 tTrue v) heq)
  subst ev
  exact delay_inv hv

private theorem data_delayed_of {P c u : Tree} (h : EvalsTo P c tTrue) :
    EvalsTo (Data_m (delayed_m P c)) u tTrue := by
  have hd : EvalsTo (delayed_m P c) u tTrue := evals_S (evals_K P u) (evals_K c u) h
  have heq : EvalsTo (tree_eq_c1 tTrue) tTrue tTrue := by
    have e := tree_eq_l2 tTrue tTrue
    rw [tree_eq_refl] at e
    exact e
  exact evals_S (evals_K (tree_eq_c1 tTrue) u) hd heq

private theorem certified_not_const_true {M : Tree} (hM : CertifiedChecker M) :
    M ≠ .fork .leaf tTrue := by
  intro heq
  subst heq
  have bad : EvalsTo (.fork .leaf tTrue)
      (.fork .leaf (.fork .leaf (.fork tEmpty (.fork .leaf .leaf)))) tTrue :=
    evals_K _ _
  exact K_eval_false_absurd (hM.cert_sound bad 0 (fun v => EvalsTo tEmpty v tTrue) tEmpty_tySem)

private theorem compose_eval_certified {M D c : Tree} (hM : CertifiedChecker M)
    (h : EvalsTo (compose_m M D) c tTrue) :
    ∃ d, EvalsTo D c d ∧ EvalsTo M d tTrue := by
  obtain ⟨g, hg, rest⟩ := reaches_evals_inv (reaches_S_inv h)
  have eg := evalsTo_det hg (evals_K M c)
  subst g
  cases M with
  | fork l w =>
    cases l with
    | leaf =>
      simp only [mDeliver] at rest
      have ew : w = tTrue := mAdvance_det (reaches_done w) rest
      subst ew
      exact absurd rfl (certified_not_const_true hM)
    | _ =>
      obtain ⟨d, hd, hm⟩ := reaches_evals_inv (deliver_S_notK_inv (by intro y e; cases e) rest)
      rw [mDeliver_res] at hm
      exact ⟨d, hd, hm⟩
  | _ =>
    obtain ⟨d, hd, hm⟩ := reaches_evals_inv (deliver_S_notK_inv (by intro y e; cases e) rest)
    rw [mDeliver_res] at hm
    exact ⟨d, hd, hm⟩

private theorem tS_eval_with_arg {sc D c d : Tree}
    (hd : EvalsTo D c d) (h : EvalsTo (tS sc D) c tTrue) :
    EvalsTo2 sc c d tTrue := by
  obtain ⟨f, hf, rest⟩ := reaches_evals_inv (reaches_S_inv h)
  cases f with
  | fork l w =>
    cases l with
    | leaf =>
      simp only [mDeliver] at rest
      have ew : w = tTrue := mAdvance_det (reaches_done w) rest
      subst ew
      exact ⟨.fork .leaf tTrue, hf, evals_K tTrue d⟩
    | _ =>
      obtain ⟨d', hd', hsc⟩ := reaches_evals_inv (deliver_S_notK_inv (by intro y e; cases e) rest)
      rw [mDeliver_res] at hsc
      rw [evalsTo_det hd' hd] at hsc
      exact ⟨_, hf, hsc⟩
  | _ =>
    obtain ⟨d', hd', hsc⟩ := reaches_evals_inv (deliver_S_notK_inv (by intro y e; cases e) rest)
    rw [mDeliver_res] at hsc
    rw [evalsTo_det hd' hd] at hsc
    exact ⟨_, hf, hsc⟩

/-- One-time parameterized certified transfer: if a certified checker `M` accepts a proof of
    `refinesType M F D sc` for a sound `SameClaimCheck sc`, then `F` refines `M` via `D`
    and inherits full `CertifiedChecker` soundness and capability-row policies. -/
theorem certified_transfer {M F D sc row deps v pf : Tree}
    (hM : CertifiedChecker M) (hsc : SameClaimCheck sc)
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (refinesType M F D sc) (.fork v pf)))) tTrue) :
    Refines M F D ∧ CertifiedChecker F := by
  have hr : Refines M F D := by
    intro c hF
    obtain ⟨g, _, hg⟩ := hM.cert_sound accepted 0 _ (refines_formed M F D sc) c (tree_total c)
    obtain ⟨p, _, hp⟩ := hg tTrue (data_delayed_of hF)
    cases p with
    | leaf | stem => exact False.elim hp
    | fork x y =>
      obtain ⟨d, hd, hMd⟩ := compose_eval_certified hM (data_delayed_to hp.1)
      have hscd := tS_eval_with_arg hd (data_delayed_to hp.2)
      exact ⟨d, hd, hMd, hsc c d hscd⟩
  exact ⟨hr, transfer_of_refines hM hr⟩

/-- Transitive chaining: `M` verifies `F1`, and `F1` verifies `F2` (no checker proves its own
    soundness). Composes translators via `compose_m D1 D2` and transfers `CertifiedChecker` to `F2`. -/
theorem certified_chain {M F1 F2 D1 D2 sc1 sc2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree}
    (hM : CertifiedChecker M) (hsc1 : SameClaimCheck sc1) (hsc2 : SameClaimCheck sc2)
    (acc1 : EvalsTo M (.fork row1 (.fork deps1 (.fork (refinesType M F1 D1 sc1) (.fork v1 pf1)))) tTrue)
    (acc2 : EvalsTo F1 (.fork row2 (.fork deps2 (.fork (refinesType F1 F2 D2 sc2) (.fork v2 pf2)))) tTrue) :
    Refines M F2 (compose_m D1 D2) ∧ CertifiedChecker F2 := by
  obtain ⟨r1, hF1⟩ := certified_transfer hM hsc1 acc1
  obtain ⟨r2, hF2⟩ := certified_transfer hF1 hsc2 acc2
  exact ⟨refines_trans r1 r2, hF2⟩

-- ================================================================
-- Direct pointwise-equality specialization (`ObserveCell` / `D = id`)
-- ================================================================

def eqComparison (F M : Tree) : Tree :=
  tS (tS (tK t_Eq) F) M

theorem eqComparison_formed {F M : Tree} {fM mM : Tree → Tree}
    (hf : ∀ c, EvalsTo F c (fM c)) (hm : ∀ c, EvalsTo M c (mM c)) :
    EffTy 0 (tPi t_Tree (eqComparison F M))
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun c y => EvalsTo (tEq (fM c) (mM c)) y tTrue)) := by
  have atC : ∀ c, EvalsTo (eqComparison F M) c (tEq (fM c) (mM c)) :=
    fun c => evals_S (evals_S (evals_K _ _) (hf c) (Eq_l1 _)) (hm c) (Eq_l2 _ _)
  apply tySemEff_pi (tySemEff_bool (T := t_Tree)
    (fun x _ e => .inl (evalsTo_det e (tree_total x))))
  · exact fun c _ => ⟨_, atC c⟩
  · intro c B _ e
    rw [evalsTo_det e (atC c)]
    exact tEq_tySem _ _

theorem certified_transfer_eq {M F row deps v pf : Tree} {fM mM : Tree → Tree}
    (hM : CertifiedChecker M)
    (hf : ∀ c, EvalsTo F c (fM c)) (hm : ∀ c, EvalsTo M c (mM c))
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (tPi t_Tree (eqComparison F M)) (.fork v pf)))) tTrue) :
    Refines M F t_id_comb ∧ CertifiedChecker F := by
  have hr : Refines M F t_id_comb := by
    intro c ok
    obtain ⟨y, _, h⟩ := hM.cert_sound accepted 0 _ (eqComparison_formed hf hm) c (tree_total c)
    have eq := (tEq_eval_true_inv h).2
    have yes := evalsTo_det (hf c) ok
    exact ⟨c, evals_I c, by rw [← yes, eq]; exact hm c, sameClaim_refl c⟩
  exact ⟨hr, transfer_of_refines hM hr⟩

/-- A total checker evaluates every raw input tree to some result tree. -/
def TotalChecker (M : Tree) : Prop :=
  ∀ c, ∃ r, EvalsTo M c r

theorem minTotal : TotalChecker MinTree.t_check_cert :=
  fun c => ⟨check_cert_m c, check_cert_l1 c⟩

/-- Formation of `Fn(Tree, Tree) = Pi(Tree, K(Tree))` at universe 0. -/
theorem fnTreeTree_formed :
    EffTy 0 (tPi t_Tree (tK t_Tree))
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun _ r => EvalsTo t_Tree r tTrue)) := by
  have hTree : EffTy 0 t_Tree (fun x => EvalsTo t_Tree x tTrue) :=
    tySemEff_bool (T := t_Tree) (fun x _ e => .inl (evalsTo_det e (tree_total x)))
  apply tySemEff_pi hTree
  · exact fun c _ => ⟨t_Tree, evals_K t_Tree c⟩
  · intro c B _ e
    rw [evalsTo_det e (evals_K t_Tree c)]
    exact hTree

theorem totalChecker_inhabit {M : Tree} (hM : TotalChecker M) :
    ForallSem (fun c => EvalsTo t_Tree c tTrue) (fun _ r => EvalsTo t_Tree r tTrue) M := by
  intro c _
  obtain ⟨r, hr⟩ := hM c
  exact ⟨r, hr, tree_total r⟩

/-- Parametric refinement transfer: a single certificate proving
    `∀ M : Tree -> Tree, RefinesType(M, mkF M, D, sc)` instantiates at ANY total
    certified checker `M` without embedding `M`'s code inside the certificate. -/
theorem certified_transfer_param {M fam D sc row deps v pf : Tree} {mkF : Tree → Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M) (hsc : SameClaimCheck sc)
    (hstep : ∀ M', TotalChecker M' → EvalsTo fam M' (refinesType M' (mkF M') D sc))
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (tPi (tPi t_Tree (tK t_Tree)) fam) (.fork v pf)))) tTrue) :
    Refines M (mkF M) D ∧ CertifiedChecker (mkF M) := by
  have hform : EffTy 0 (tPi (tPi t_Tree (tK t_Tree)) fam)
      (ForallSem (ForallSem (fun c => EvalsTo t_Tree c tTrue) (fun _ r => EvalsTo t_Tree r tTrue))
        (fun M' g =>
          ForallSem (fun c => EvalsTo t_Tree c tTrue)
            (fun c h =>
              ForallSem (fun u => EvalsTo (Data_m (delayed_m (mkF M') c)) u tTrue)
                (fun _ p =>
                  SigmaSem (fun x => EvalsTo (Data_m (delayed_m (compose_m M' D) c)) x tTrue)
                    (fun _ y => EvalsTo (Data_m (delayed_m (tS sc D) c)) y tTrue) p) h) g)) := by
    apply tySemEff_pi fnTreeTree_formed
    · intro M' hM'
      have htot : TotalChecker M' := fun c =>
        let ⟨r, hr, _⟩ := hM' c (tree_total c); ⟨r, hr⟩
      exact ⟨refinesType M' (mkF M') D sc, hstep M' htot⟩
    · intro M' B hM' eB
      have htot : TotalChecker M' := fun c =>
        let ⟨r, hr, _⟩ := hM' c (tree_total c); ⟨r, hr⟩
      rw [evalsTo_det eB (hstep M' htot)]
      exact refines_formed M' (mkF M') D sc
  have hr : Refines M (mkF M) D := by
    intro c hFc
    obtain ⟨g, _, hg⟩ := hM.cert_sound accepted 0 _ hform M (totalChecker_inhabit hM_tot)
    obtain ⟨h, _, hh⟩ := hg c (tree_total c)
    obtain ⟨p, _, hp⟩ := hh tTrue (data_delayed_of hFc)
    cases p with
    | leaf | stem => exact False.elim hp
    | fork x y =>
      obtain ⟨d, hd, hMd⟩ := compose_eval_certified hM (data_delayed_to hp.1)
      have hscd := tS_eval_with_arg hd (data_delayed_to hp.2)
      exact ⟨d, hd, hMd, hsc c d hscd⟩
  exact ⟨hr, transfer_of_refines hM hr⟩

/-- Transitive chaining of two parametric refinement witnesses: `M` verifies Hop 1 (`mkF1 M`),
    and `mkF1 M` verifies Hop 2 (`mkF2 (mkF1 M)`). Composes translators via `compose_m D1 D2`. -/
theorem certified_chain_param
    {M fam1 fam2 D1 D2 sc1 sc2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree} {mkF1 mkF2 : Tree → Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M)
    (hsc1 : SameClaimCheck sc1) (hsc2 : SameClaimCheck sc2)
    (hstep1 : ∀ M', TotalChecker M' → EvalsTo fam1 M' (refinesType M' (mkF1 M') D1 sc1))
    (acc1 : EvalsTo M (.fork row1 (.fork deps1 (.fork (tPi (tPi t_Tree (tK t_Tree)) fam1) (.fork v1 pf1)))) tTrue)
    (hF1_tot : TotalChecker (mkF1 M))
    (hstep2 : ∀ M', TotalChecker M' → EvalsTo fam2 M' (refinesType M' (mkF2 M') D2 sc2))
    (acc2 : EvalsTo (mkF1 M) (.fork row2 (.fork deps2 (.fork (tPi (tPi t_Tree (tK t_Tree)) fam2) (.fork v2 pf2)))) tTrue) :
    Refines M (mkF2 (mkF1 M)) (compose_m D1 D2) ∧ CertifiedChecker (mkF2 (mkF1 M)) := by
  obtain ⟨r1, hF1⟩ := certified_transfer_param hM hM_tot hsc1 hstep1 acc1
  obtain ⟨r2, hF2⟩ := certified_transfer_param hF1 hF1_tot hsc2 hstep2 acc2
  exact ⟨refines_trans r1 r2, hF2⟩

/-- A total binary predicate evaluates every pair of trees `(c, d)` to some result tree. -/
def TotalBinary (sc : Tree) : Prop :=
  ∀ c, ∃ f, EvalsTo sc c f ∧ ∀ d, ∃ r, EvalsTo f d r

/-- Formation of `Fn(Tree, Fn(Tree, Tree))` at universe 0. -/
theorem fnTreeTree2_formed :
    EffTy 0 (tPi t_Tree (tK (tPi t_Tree (tK t_Tree))))
      (ForallSem (fun c => EvalsTo t_Tree c tTrue)
        (fun _ f => ForallSem (fun d => EvalsTo t_Tree d tTrue)
          (fun _ r => EvalsTo t_Tree r tTrue) f)) := by
  have hTree : EffTy 0 t_Tree (fun x => EvalsTo t_Tree x tTrue) :=
    tySemEff_bool (T := t_Tree) (fun x _ e => .inl (evalsTo_det e (tree_total x)))
  apply tySemEff_pi hTree
  · exact fun c _ => ⟨tPi t_Tree (tK t_Tree), evals_K _ c⟩
  · intro c B _ e
    rw [evalsTo_det e (evals_K _ c)]
    exact fnTreeTree_formed

theorem totalBinary_inhabit {sc : Tree} (hsc : TotalBinary sc) :
    ForallSem (fun c => EvalsTo t_Tree c tTrue)
      (fun _ f => ForallSem (fun d => EvalsTo t_Tree d tTrue)
        (fun _ r => EvalsTo t_Tree r tTrue) f) sc := by
  intro c _
  obtain ⟨f, hf, hfd⟩ := hsc c
  refine ⟨f, hf, fun d _ => ?_⟩
  obtain ⟨r, hr⟩ := hfd d
  exact ⟨r, hr, tree_total r⟩

/-- Universal translator transfer: a single certificate proving
    `∀ D sc M, RefinesType(M, mkF D sc M, D, sc)` instantiates at ANY total translator `D`,
    total sound claim comparator `sc`, and total certified checker `M`. -/
theorem certified_transfer_universal
    {M fam1 D sc row deps v pf : Tree} {fam2 : Tree → Tree} {fam3 : Tree → Tree → Tree}
    {mkF : Tree → Tree → Tree → Tree}
    (hM : CertifiedChecker M) (hM_tot : TotalChecker M)
    (hD_tot : TotalChecker D)
    (hsc : SameClaimCheck sc) (hsc_tot : TotalBinary sc)
    (hstep1 : ∀ D', TotalChecker D' → EvalsTo fam1 D' (tPi (tPi t_Tree (tK (tPi t_Tree (tK t_Tree)))) (fam2 D')))
    (hstep2 : ∀ D' sc', TotalChecker D' → TotalBinary sc' → EvalsTo (fam2 D') sc' (tPi (tPi t_Tree (tK t_Tree)) (fam3 D' sc')))
    (hstep3 : ∀ D' sc' M', TotalChecker D' → TotalBinary sc' → TotalChecker M' →
      EvalsTo (fam3 D' sc') M' (refinesType M' (mkF D' sc' M') D' sc'))
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (tPi (tPi t_Tree (tK t_Tree)) fam1) (.fork v pf)))) tTrue) :
    Refines M (mkF D sc M) D ∧ CertifiedChecker (mkF D sc M) := by
  have hform : EffTy 0 (tPi (tPi t_Tree (tK t_Tree)) fam1)
      (ForallSem (ForallSem (fun c => EvalsTo t_Tree c tTrue) (fun _ r => EvalsTo t_Tree r tTrue))
        (fun D' g1 =>
          ForallSem (ForallSem (fun c => EvalsTo t_Tree c tTrue)
            (fun _ f => ForallSem (fun d => EvalsTo t_Tree d tTrue) (fun _ r => EvalsTo t_Tree r tTrue) f))
            (fun sc' g2 =>
              ForallSem (ForallSem (fun c => EvalsTo t_Tree c tTrue) (fun _ r => EvalsTo t_Tree r tTrue))
                (fun M' g3 =>
                  ForallSem (fun c => EvalsTo t_Tree c tTrue)
                    (fun c h =>
                      ForallSem (fun u => EvalsTo (Data_m (delayed_m (mkF D' sc' M') c)) u tTrue)
                        (fun _ p =>
                          SigmaSem (fun x => EvalsTo (Data_m (delayed_m (compose_m M' D') c)) x tTrue)
                            (fun _ y => EvalsTo (Data_m (delayed_m (tS sc' D') c)) y tTrue) p) h) g3) g2) g1)) := by
    apply tySemEff_pi fnTreeTree_formed
    · intro D' hD'
      have hDt : TotalChecker D' := fun c => let ⟨r, hr, _⟩ := hD' c (tree_total c); ⟨r, hr⟩
      exact ⟨_, hstep1 D' hDt⟩
    · intro D' B1 hD' eB1
      have hDt : TotalChecker D' := fun c => let ⟨r, hr, _⟩ := hD' c (tree_total c); ⟨r, hr⟩
      rw [evalsTo_det eB1 (hstep1 D' hDt)]
      apply tySemEff_pi fnTreeTree2_formed
      · intro sc' hsc'
        have hsct : TotalBinary sc' := fun c =>
          let ⟨f, hf, hfd⟩ := hsc' c (tree_total c)
          ⟨f, hf, fun d => let ⟨r, hr, _⟩ := hfd d (tree_total d); ⟨r, hr⟩⟩
        exact ⟨_, hstep2 D' sc' hDt hsct⟩
      · intro sc' B2 hsc' eB2
        have hsct : TotalBinary sc' := fun c =>
          let ⟨f, hf, hfd⟩ := hsc' c (tree_total c)
          ⟨f, hf, fun d => let ⟨r, hr, _⟩ := hfd d (tree_total d); ⟨r, hr⟩⟩
        rw [evalsTo_det eB2 (hstep2 D' sc' hDt hsct)]
        apply tySemEff_pi fnTreeTree_formed
        · intro M' hM'
          have hMt : TotalChecker M' := fun c => let ⟨r, hr, _⟩ := hM' c (tree_total c); ⟨r, hr⟩
          exact ⟨_, hstep3 D' sc' M' hDt hsct hMt⟩
        · intro M' B3 hM' eB3
          have hMt : TotalChecker M' := fun c => let ⟨r, hr, _⟩ := hM' c (tree_total c); ⟨r, hr⟩
          rw [evalsTo_det eB3 (hstep3 D' sc' M' hDt hsct hMt)]
          exact refines_formed M' (mkF D' sc' M') D' sc'
  have hr : Refines M (mkF D sc M) D := by
    intro c hFc
    obtain ⟨g1, _, hg1⟩ := hM.cert_sound accepted 0 _ hform D (totalChecker_inhabit hD_tot)
    obtain ⟨g2, _, hg2⟩ := hg1 sc (totalBinary_inhabit hsc_tot)
    obtain ⟨g3, _, hg3⟩ := hg2 M (totalChecker_inhabit hM_tot)
    obtain ⟨h, _, hh⟩ := hg3 c (tree_total c)
    obtain ⟨p, _, hp⟩ := hh tTrue (data_delayed_of hFc)
    cases p with
    | leaf | stem => exact False.elim hp
    | fork x y =>
      obtain ⟨d, hd, hMd⟩ := compose_eval_certified hM (data_delayed_to hp.1)
      have hscd := tS_eval_with_arg hd (data_delayed_to hp.2)
      exact ⟨d, hd, hMd, hsc c d hscd⟩
  exact ⟨hr, transfer_of_refines hM hr⟩

/-- Unit instantiation of a 2-hop transitive chain grounded at locked `t_check_cert`. -/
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
