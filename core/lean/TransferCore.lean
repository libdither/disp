/-
  Disp Verified Core: Shared Parameterized Certified Transfer Core (Lean 4)
  =========================================================================
  Pure Layer 0+1 transfer logic shared by both `Transfer.lean` (`core/kernel.disp`)
  and `MinTransfer.lean` (`core/min_kernel.disp`), with ZERO dependency on `KernelTree`
  or `MinTree`. Proves all 20 generic relative-soundness, policy-preservation,
  pointwise-equality, parametric, universal, and transitive-chaining theorems once.
-/
import Tree
import Lift
import Semantics
import Sem

namespace DispCore
namespace TransferCore

set_option maxRecDepth 100000
set_option maxHeartbeats 4000000

/-- Pure Tree Calculus interface satisfied by any Layer 1 verified kernel (`KernelLift` or `MinLift`). -/
structure TransferEnv where
  t_id_comb : Tree
  t_tree_eq : Tree
  t_Pair : Tree
  t_Pi : Tree
  t_Tree : Tree
  t_Eq : Tree
  t_Data : Tree
  t_ROW_ELIM : Tree
  tEmpty : Tree
  pair_fst_m : Tree → Tree
  pair_snd_m : Tree → Tree
  row_has_m : Tree → Tree → Tree
  row_subset_m : Tree → Tree → Tree
  compose_m : Tree → Tree → Tree
  delayed_c1 : Tree → Tree
  delayed_m : Tree → Tree → Tree
  Data_m : Tree → Tree
  Pair_c1 : Tree → Tree
  Pi_c1 : Tree → Tree
  Eq_c1 : Tree → Tree
  tPi : Tree → Tree → Tree
  tPair : Tree → Tree → Tree
  tEq : Tree → Tree → Tree
  tree_eq_c1 : Tree → Tree
  tree_eq_m : Tree → Tree → Tree
  PackedClaims : List (Tree × Tree) → Tree → Tree → Prop
  ImportPath : Tree → Tree → Prop
  RowPolicy : (Tree → Prop) → Tree → Prop
  ElimRow : Tree → Prop
  Formed : Nat → Tree → Prop
  ExactIn : Tree → Tree → Prop
  SigmaSem : (Tree → Prop) → (Tree → Tree → Prop) → Tree → Prop
  packed_single : ∀ T v, PackedClaims [(T, v)] T v
  exact_iff : ∀ {T v}, ExactIn T v ↔ (∃ k, Formed k T) ∧ SemInhabits T v
  elim_row_of : ∀ {r}, RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = .leaf) r → ElimRow r
  elim_row_self : RowPolicy (fun cap => row_has_m t_ROW_ELIM cap = .leaf) t_ROW_ELIM
  pair_fst_fork : ∀ a b, pair_fst_m (.fork a b) = a
  pair_snd_fork : ∀ a b, pair_snd_m (.fork a b) = b
  row_has_fork : ∀ hd tl x, row_has_m (.fork hd tl) x = selT (tree_eq_m hd x) tTrue (row_has_m tl x)
  row_has_leaf_ne : ∀ x, row_has_m .leaf x ≠ tTrue
  row_has_stem_ne : ∀ s x, row_has_m (.stem s) x ≠ tTrue
  row_has_allowed : ∀ {row larger cap},
    row_subset_m row larger = tTrue → row_has_m row cap = tTrue → row_has_m larger cap = tTrue
  row_policy_iff : ∀ {P row}, RowPolicy P row ↔ ∀ cap, row_has_m row cap = tTrue → P cap
  import_path_ind : ∀ (Q : Tree → Tree → Prop),
    (∀ c, Q c c) →
    (∀ row deps T v pf dep dst,
      row_has_m deps dep = tTrue → ImportPath dep dst → Q dep dst →
      Q (.fork row (.fork deps (.fork T (.fork v pf)))) dst) →
    ∀ {c dst}, ImportPath c dst → Q c dst
  import_path_cases : ∀ {row deps T v pf dst},
    ImportPath (.fork row (.fork deps (.fork T (.fork v pf)))) dst →
    .fork row (.fork deps (.fork T (.fork v pf))) = dst ∨
      ∃ dep, row_has_m deps dep = tTrue ∧ ImportPath dep dst
  import_path_step : ∀ {row deps T v pf dep dst},
    row_has_m deps dep = tTrue → ImportPath dep dst →
    ImportPath (.fork row (.fork deps (.fork T (.fork v pf)))) dst
  evals_id : ∀ x, EvalsTo t_id_comb x x
  compose_def : ∀ f g, compose_m f g = .fork (.stem (.fork .leaf f)) g
  delayed_l2 : ∀ P c, EvalsTo (delayed_c1 P) c (delayed_m P c)
  delayed_def : ∀ P c, delayed_m P c = .fork (.stem (.fork .leaf P)) (.fork .leaf c)
  Data_l1 : ∀ P, EvalsTo t_Data P (Data_m P)
  Data_def : ∀ P, Data_m P = compose_m (tree_eq_c1 tTrue) P
  Pair_l1 : ∀ A, EvalsTo t_Pair A (Pair_c1 A)
  Pair_l2 : ∀ A B, EvalsTo (Pair_c1 A) B (tPair A B)
  Pi_l1 : ∀ A, EvalsTo t_Pi A (Pi_c1 A)
  Pi_l2 : ∀ A F, EvalsTo (Pi_c1 A) F (tPi A F)
  Eq_l1 : ∀ a, EvalsTo t_Eq a (Eq_c1 a)
  Eq_l2 : ∀ a b, EvalsTo (Eq_c1 a) b (tEq a b)
  tree_eq_l1 : ∀ x, EvalsTo t_tree_eq x (tree_eq_c1 x)
  tree_eq_l2 : ∀ x y, EvalsTo (tree_eq_c1 x) y (tree_eq_m x y)
  tree_eq_c1_notK : ∀ x y, tree_eq_c1 x ≠ .fork .leaf y
  tree_eq_refl : ∀ x, tree_eq_m x x = tTrue
  tree_eq_inv : ∀ x y, tree_eq_m x y = tTrue → x = y
  tree_total : ∀ x, EvalsTo t_Tree x tTrue
  tySemEff_data : ∀ P, EffTy 0 (Data_m P) (fun v => EvalsTo (Data_m P) v tTrue)
  tySemEff_pi : ∀ {k A F PA Q},
    EffTy k A PA →
    (∀ a, PA a → ∃ B, EvalsTo F a B) →
    (∀ a B, PA a → EvalsTo F a B → EffTy k B (Q a)) →
    EffTy k (tPi A F) (ForallSem PA Q)
  tySemEff_pair : ∀ {k A B PA PB},
    EffTy k A PA → EffTy k B PB →
    EffTy k (tPair A B) (SigmaSem PA (fun _ => PB))
  sigma_elim : ∀ {PA Q p}, SigmaSem PA Q p → ∃ x y, p = .fork x y ∧ PA x ∧ Q x y
  tEq_tySem : ∀ a b, EffTy 0 (tEq a b) (fun v => EvalsTo (tEq a b) v tTrue)
  tEq_eval_true_inv : ∀ {a b v}, EvalsTo (tEq a b) v tTrue → a = b
  tEmpty_absurd : ∀ {v}, SemInhabits tEmpty v → False
  reaches_S_inv : ∀ {c b x : Tree} {fs : List Frame} {r : Tree},
    Reaches (Machine.run (Tree.fork (Tree.stem c) b) x fs) r →
    Reaches (Machine.run c x (Frame.s b x :: fs)) r
  reaches_evals_inv : ∀ {f x : Tree} {fs : List Frame} {r : Tree},
    Reaches (Machine.run f x fs) r →
    ∃ v, EvalsTo f x v ∧ Reaches (mDeliver v fs) r
  deliver_S_notK_inv : ∀ {t b x : Tree} {fs : List Frame} {r : Tree},
    (∀ w, t ≠ Tree.fork Tree.leaf w) →
    Reaches (mDeliver t (Frame.s b x :: fs)) r →
    Reaches (Machine.run b x (Frame.res t :: fs)) r
  mDeliver_res : ∀ (v fn : Tree) (fs : List Frame),
    mDeliver v (Frame.res fn :: fs) = Machine.run fn v fs

private theorem selT_cases {c a b r : Tree} (h : selT c a b = r) :
    (c = .leaf ∧ a = r) ∨ (c ≠ .leaf ∧ b = r) := by
  cases c with
  | leaf => exact Or.inl ⟨rfl, h⟩
  | stem _ => exact Or.inr ⟨Tree.noConfusion, h⟩
  | fork _ _ => exact Or.inr ⟨Tree.noConfusion, h⟩

abbrev certTy (E : TransferEnv) (c : Tree) : Tree :=
  E.pair_fst_m (E.pair_snd_m (E.pair_snd_m c))

abbrev certVal (E : TransferEnv) (c : Tree) : Tree :=
  E.pair_fst_m (E.pair_snd_m (E.pair_snd_m (E.pair_snd_m c)))

/-- External soundness & policy guarantee for any Tree Calculus checker `M`. -/
structure CertifiedChecker (E : TransferEnv) (M : Tree) : Prop where
  entries_sound : ∀ {c entries}, EvalsTo M c tTrue →
    E.PackedClaims entries (certTy E c) (certVal E c) → AllInhabit entries
  policy_sound : ∀ {P c dst}, EvalsTo M c tTrue →
    E.ImportPath c dst → E.RowPolicy P (E.pair_fst_m c) → E.RowPolicy P (E.pair_fst_m dst)

theorem CertifiedChecker.cert_sound {E : TransferEnv} {M row deps T v pf}
    (hM : CertifiedChecker E M)
    (ok : EvalsTo M (.fork row (.fork deps (.fork T (.fork v pf)))) tTrue) :
    SemInhabits T v := by
  have hp : E.PackedClaims [(T, v)]
      (certTy E (.fork row (.fork deps (.fork T (.fork v pf)))))
      (certVal E (.fork row (.fork deps (.fork T (.fork v pf))))) := by
    simp only [certTy, certVal, E.pair_fst_fork, E.pair_snd_fork]
    exact E.packed_single T v
  exact hM.entries_sound ok hp T v (List.mem_singleton.mpr rfl)

theorem CertifiedChecker.realizes {E : TransferEnv} {M k row deps T v pf}
    (hM : CertifiedChecker E M)
    (form : E.Formed k T)
    (ok : EvalsTo M (.fork row (.fork deps (.fork T (.fork v pf)))) tTrue) :
    E.ExactIn T v :=
  E.exact_iff.mpr ⟨⟨k, form⟩, hM.cert_sound ok⟩

theorem CertifiedChecker.elim_policy {E : TransferEnv} {M body dst}
    (hM : CertifiedChecker E M)
    (ok : EvalsTo M (.fork E.t_ROW_ELIM body) tTrue)
    (path : E.ImportPath (.fork E.t_ROW_ELIM body) dst) :
    E.ElimRow (E.pair_fst_m dst) := by
  apply E.elim_row_of
  have hself : E.RowPolicy (fun cap => E.row_has_m E.t_ROW_ELIM cap = .leaf)
      (E.pair_fst_m (.fork E.t_ROW_ELIM body)) := by
    rw [E.pair_fst_fork]
    exact E.elim_row_self
  exact hM.policy_sound ok path hself

/-- Claim, root-row, and transitive dependency-policy preservation across translation. -/
def SameClaim (E : TransferEnv) (c d : Tree) : Prop :=
  certTy E c = certTy E d ∧
  certVal E c = certVal E d ∧
  (∀ P, E.RowPolicy P (E.pair_fst_m c) → E.RowPolicy P (E.pair_fst_m d)) ∧
  (∀ P dst, E.ImportPath c dst →
    (∀ dst', E.ImportPath d dst' → E.RowPolicy P (E.pair_fst_m d) → E.RowPolicy P (E.pair_fst_m dst')) →
    E.RowPolicy P (E.pair_fst_m c) → E.RowPolicy P (E.pair_fst_m dst))

theorem sameClaim_refl (E : TransferEnv) (c : Tree) : SameClaim E c c :=
  ⟨rfl, rfl, fun _ h => h, fun _ _ path hP safe => hP _ path safe⟩

theorem sameClaim_trans {E : TransferEnv} {c c1 d : Tree}
    (h1 : SameClaim E c c1) (h2 : SameClaim E c1 d) : SameClaim E c d :=
  ⟨h1.1.trans h2.1, h1.2.1.trans h2.2.1,
   fun P safe => h2.2.2.1 P (h1.2.2.1 P safe),
   fun P dst path hM safe =>
     h1.2.2.2 P dst path (fun dst1 path1 safe1 => h2.2.2.2 P dst1 path1 hM safe1) safe⟩

/-- Relative soundness: every `F`-accepted certificate translates via `D` to an `M`-accepted
    certificate establishing the same claim and preserving every reachable capability row. -/
def Refines (E : TransferEnv) (M F D : Tree) : Prop :=
  ∀ c, EvalsTo F c tTrue → ∃ d, EvalsTo D c d ∧ EvalsTo M d tTrue ∧ SameClaim E c d

theorem refines_refl (E : TransferEnv) (M : Tree) : Refines E M M E.t_id_comb :=
  fun c ok => ⟨c, E.evals_id c, ok, sameClaim_refl E c⟩

theorem refines_trans {E : TransferEnv} {M F1 F2 D1 D2 : Tree}
    (h1 : Refines E M F1 D1) (h2 : Refines E F1 F2 D2) :
    Refines E M F2 (E.compose_m D1 D2) := by
  intro c ok2
  obtain ⟨c1, e2, ok1, sc1⟩ := h2 c ok2
  obtain ⟨d, e1, okM, sc2⟩ := h1 c1 ok1
  exact ⟨d, by rw [E.compose_def]; exact evals_S (evals_K D1 c) e2 e1, okM, sameClaim_trans sc1 sc2⟩

theorem transfer_of_refines {E : TransferEnv} {M F D : Tree}
    (hM : CertifiedChecker E M) (hr : Refines E M F D) :
    CertifiedChecker E F where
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

/-- A Tree Calculus binary predicate `sc` is sound when `sc c d ⇓ true` implies `SameClaim E c d`. -/
def SameClaimCheck (E : TransferEnv) (sc : Tree) : Prop :=
  ∀ c d, EvalsTo2 sc c d tTrue → SameClaim E c d

theorem sameClaimCheck_eq (E : TransferEnv) : SameClaimCheck E E.t_tree_eq := by
  intro c d ⟨f, e1, e2⟩
  rw [evalsTo_det e1 (E.tree_eq_l1 c)] at e2
  have eq := E.tree_eq_inv c d (evalsTo_det (E.tree_eq_l2 c d) e2)
  subst eq
  exact sameClaim_refl E c

/-- Transitive row-subset check on every node reachable in a raw certificate's dependency DAG. -/
def certRowsOk (E : TransferEnv) (allowed : Tree) (node : Tree) : Tree :=
  selT (E.row_subset_m (E.pair_fst_m node) allowed)
    (match node with
     | .fork row (.fork deps (.fork _ (.fork _ _))) => depsRowsOk E row deps
     | _ => tTrue)
    tFalse
where
  depsRowsOk (E : TransferEnv) (allowed : Tree) : Tree → Tree
    | .fork dep rest => selT (certRowsOk E allowed dep) (depsRowsOk E allowed rest) tFalse
    | _ => tTrue

private theorem row_subset_policy {E : TransferEnv} {P : Tree → Prop} {row larger : Tree}
    (sub : E.row_subset_m row larger = tTrue) (safe : E.RowPolicy P larger) :
    E.RowPolicy P row :=
  E.row_policy_iff.mpr fun cap hit => (E.row_policy_iff.mp safe) cap (E.row_has_allowed sub hit)

private theorem depsRowsOk_mem {E : TransferEnv} {allowed deps dep : Tree}
    (ok : certRowsOk.depsRowsOk E allowed deps = tTrue)
    (edge : E.row_has_m deps dep = tTrue) :
    certRowsOk E allowed dep = tTrue := by
  induction deps with
  | leaf => exact absurd edge (E.row_has_leaf_ne dep)
  | stem s => exact absurd edge (E.row_has_stem_ne s dep)
  | fork hd tl _ ih =>
    unfold certRowsOk.depsRowsOk at ok
    rcases selT_cases ok with ⟨hhd, htl⟩ | ⟨_, hf⟩
    · rw [E.row_has_fork] at edge
      rcases selT_cases edge with ⟨heq, _⟩ | ⟨_, hrest⟩
      · rw [← E.tree_eq_inv hd dep heq]; exact hhd
      · exact ih htl hrest
    · cases hf

theorem certRowsOk_policy {E : TransferEnv} {P : Tree → Prop} {c dst allowed : Tree}
    (ok : certRowsOk E allowed c = tTrue)
    (path : E.ImportPath c dst)
    (safe : E.RowPolicy P (E.pair_fst_m c)) :
    E.RowPolicy P (E.pair_fst_m dst) := by
  refine E.import_path_ind
    (fun a b => ∀ allowed, certRowsOk E allowed a = tTrue → E.RowPolicy P (E.pair_fst_m a) → E.RowPolicy P (E.pair_fst_m b))
    (fun _ _ _ hs => hs)
    (fun row deps T v pf dep dst edge _ ih allowed ok safe => ?_)
    path allowed ok safe
  unfold certRowsOk at ok
  rcases selT_cases ok with ⟨_, hdeps⟩ | ⟨_, hf⟩
  · have hdep := depsRowsOk_mem hdeps edge
    have hsub : E.row_subset_m (E.pair_fst_m dep) row = tTrue := by
      unfold certRowsOk at hdep
      rcases selT_cases hdep with ⟨hs, _⟩ | ⟨_, hbad⟩
      · exact hs
      · cases hbad
    rw [E.pair_fst_fork] at safe
    exact ih row hdep (row_subset_policy hsub safe)
  · cases hf

theorem sameClaim_of_certRowsOk {E : TransferEnv} {c d : Tree}
    (hty : certTy E c = certTy E d) (hval : certVal E c = certVal E d)
    (hrow : E.row_subset_m (E.pair_fst_m d) (E.pair_fst_m c) = tTrue)
    (hdeps : certRowsOk E (E.pair_fst_m c) c = tTrue) :
    SameClaim E c d :=
  ⟨hty, hval,
   fun _ safe => row_subset_policy hrow safe,
   fun _ _ path _ safe => certRowsOk_policy hdeps path safe⟩

/-- Proof-only translation criterion: identical `(row, deps, ty, val)` preserves `SameClaim`. -/
theorem sameClaim_of_same_header {E : TransferEnv} {row deps ty val pf1 pf2 : Tree} :
    SameClaim E (.fork row (.fork deps (.fork ty (.fork val pf1))))
                (.fork row (.fork deps (.fork ty (.fork val pf2)))) := by
  refine ⟨by simp only [certTy, E.pair_fst_fork, E.pair_snd_fork],
          by simp only [certVal, E.pair_fst_fork, E.pair_snd_fork],
          fun _ h => by simp only [E.pair_fst_fork] at h ⊢; exact h,
          fun P dst path hP safe => ?_⟩
  rcases E.import_path_cases path with heq | ⟨dep, edge, rest⟩
  · subst heq; exact safe
  · rw [E.pair_fst_fork] at safe
    exact hP dst (E.import_path_step edge rest) (by rw [E.pair_fst_fork]; exact safe)

-- ================================================================
-- Exported `disp` refinement type `refinesType` and `EffTy 0` formation
-- ================================================================

abbrev tS (a b : Tree) : Tree := .fork (.stem a) b
abbrev tK (a : Tree) : Tree := .fork .leaf a

abbrev refinesRhs (E : TransferEnv) (M D sc : Tree) : Tree :=
  tS (E.compose_m E.t_Pair (E.compose_m E.t_Data (E.delayed_c1 (E.compose_m M D))))
     (E.compose_m E.t_Data (E.delayed_c1 (tS sc D)))

abbrev refinesFam (E : TransferEnv) (M F D sc : Tree) : Tree :=
  tS (E.compose_m E.t_Pi (E.compose_m E.t_Data (E.delayed_c1 F)))
     (E.compose_m (.stem .leaf) (refinesRhs E M D sc))

abbrev refinesType (E : TransferEnv) (M F D sc : Tree) : Tree :=
  E.tPi E.t_Tree (refinesFam E M F D sc)

private theorem data_delayed_eval (E : TransferEnv) (P c : Tree) :
    EvalsTo (E.compose_m E.t_Data (E.delayed_c1 P)) c (E.Data_m (E.delayed_m P c)) := by
  rw [E.compose_def]
  exact evals_S (evals_K E.t_Data c) (E.delayed_l2 P c) (E.Data_l1 (E.delayed_m P c))

private theorem refinesRhs_eval (E : TransferEnv) (M D sc c : Tree) :
    EvalsTo (refinesRhs E M D sc) c
      (E.tPair (E.Data_m (E.delayed_m (E.compose_m M D) c)) (E.Data_m (E.delayed_m (tS sc D) c))) := by
  unfold refinesRhs
  rw [E.compose_def E.t_Pair]
  exact evals_S
    (evals_S (evals_K E.t_Pair c) (data_delayed_eval E (E.compose_m M D) c) (E.Pair_l1 _))
    (data_delayed_eval E (tS sc D) c)
    (E.Pair_l2 _ _)

private theorem refinesFam_eval (E : TransferEnv) (M F D sc c : Tree) :
    EvalsTo (refinesFam E M F D sc) c
      (E.tPi (E.Data_m (E.delayed_m F c))
        (tK (E.tPair (E.Data_m (E.delayed_m (E.compose_m M D) c)) (E.Data_m (E.delayed_m (tS sc D) c))))) := by
  unfold refinesFam
  rw [E.compose_def E.t_Pi, E.compose_def (.stem .leaf)]
  exact evals_S
    (evals_S (evals_K E.t_Pi c) (data_delayed_eval E F c) (E.Pi_l1 _))
    (evals_S (evals_K (.stem .leaf) c) (refinesRhs_eval E M D sc c) (evals_stem .leaf _))
    (E.Pi_l2 _ _)

/-- `refinesType E M F D sc` is formed at universe 0 for ALL trees `M F D sc`. -/
theorem refines_formed (E : TransferEnv) (M F D sc : Tree) :
    EffTy 0 (refinesType E M F D sc)
      (ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
        (fun c g =>
          ForallSem (fun u => EvalsTo (E.Data_m (E.delayed_m F c)) u tTrue)
            (fun _ p =>
              E.SigmaSem (fun x => EvalsTo (E.Data_m (E.delayed_m (E.compose_m M D) c)) x tTrue)
                (fun _ y => EvalsTo (E.Data_m (E.delayed_m (tS sc D) c)) y tTrue) p) g)) := by
  apply E.tySemEff_pi (tySemEff_bool (T := E.t_Tree)
    (fun x _ e => .inl (evalsTo_det e (E.tree_total x))))
  · exact fun c _ => ⟨_, refinesFam_eval E M F D sc c⟩
  · intro c B _ e
    rw [evalsTo_det e (refinesFam_eval E M F D sc c)]
    apply E.tySemEff_pi (E.tySemEff_data (E.delayed_m F c))
    · exact fun u _ => ⟨_, evals_K _ u⟩
    · intro u C _ eC
      rw [evalsTo_det eC (evals_K _ u)]
      exact E.tySemEff_pair
        (E.tySemEff_data (E.delayed_m (E.compose_m M D) c))
        (E.tySemEff_data (E.delayed_m (tS sc D) c))

private theorem delay_inv {E : TransferEnv} {P c u r : Tree}
    (h : EvalsTo (E.delayed_m P c) u r) : EvalsTo P c r := by
  rw [E.delayed_def] at h
  unfold EvalsTo mStart at h
  rw [reaches_iff_step] at h
  cases P with
  | fork l r' =>
    cases l with
    | leaf =>
      have e := mAdvance_det (reaches_of_step h)
        (show EvalsTo (.fork (.stem (.fork .leaf (.fork .leaf r'))) (.fork .leaf c)) u r' from
          evals_S_K (evals_K _ u))
      exact e.symm ▸ evals_K r' c
    | _ => exact h
  | _ => exact h

private theorem data_delayed_to {E : TransferEnv} {P c u : Tree}
    (h : EvalsTo (E.Data_m (E.delayed_m P c)) u tTrue) :
    EvalsTo P c tTrue := by
  rw [E.Data_def, E.compose_def] at h
  obtain ⟨g, hg, rest⟩ := E.reaches_evals_inv (E.reaches_S_inv h)
  have eg := evalsTo_det hg (evals_K _ _)
  subst eg
  obtain ⟨v, hv, heq⟩ := E.reaches_evals_inv (E.deliver_S_notK_inv (E.tree_eq_c1_notK tTrue) rest)
  rw [E.mDeliver_res] at heq
  have ev := E.tree_eq_inv tTrue v (evalsTo_det (E.tree_eq_l2 tTrue v) heq)
  subst ev
  exact delay_inv hv

private theorem data_delayed_of {E : TransferEnv} {P c u : Tree} (h : EvalsTo P c tTrue) :
    EvalsTo (E.Data_m (E.delayed_m P c)) u tTrue := by
  have hd : EvalsTo (E.delayed_m P c) u tTrue := by
    rw [E.delayed_def]
    exact evals_S (evals_K P u) (evals_K c u) h
  have heq : EvalsTo (E.tree_eq_c1 tTrue) tTrue tTrue := by
    have e := E.tree_eq_l2 tTrue tTrue
    rw [E.tree_eq_refl] at e
    exact e
  rw [E.Data_def, E.compose_def]
  exact evals_S (evals_K (E.tree_eq_c1 tTrue) u) hd heq

private theorem certified_not_const_true {E : TransferEnv} {M : Tree}
    (hM : CertifiedChecker E M) : M ≠ .fork .leaf tTrue := by
  intro heq
  subst heq
  have bad : EvalsTo (.fork .leaf tTrue)
      (.fork .leaf (.fork .leaf (.fork E.tEmpty (.fork .leaf .leaf)))) tTrue :=
    evals_K _ _
  exact E.tEmpty_absurd (hM.cert_sound bad)

private theorem compose_eval_certified {E : TransferEnv} {M D c : Tree}
    (hM : CertifiedChecker E M) (h : EvalsTo (E.compose_m M D) c tTrue) :
    ∃ d, EvalsTo D c d ∧ EvalsTo M d tTrue := by
  rw [E.compose_def] at h
  obtain ⟨g, hg, rest⟩ := E.reaches_evals_inv (E.reaches_S_inv h)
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
      obtain ⟨d, hd, hm⟩ := E.reaches_evals_inv (E.deliver_S_notK_inv (by intro y e; cases e) rest)
      rw [E.mDeliver_res] at hm
      exact ⟨d, hd, hm⟩
  | _ =>
    obtain ⟨d, hd, hm⟩ := E.reaches_evals_inv (E.deliver_S_notK_inv (by intro y e; cases e) rest)
    rw [E.mDeliver_res] at hm
    exact ⟨d, hd, hm⟩

private theorem tS_eval_with_arg {E : TransferEnv} {sc D c d : Tree}
    (hd : EvalsTo D c d) (h : EvalsTo (tS sc D) c tTrue) :
    EvalsTo2 sc c d tTrue := by
  obtain ⟨f, hf, rest⟩ := E.reaches_evals_inv (E.reaches_S_inv h)
  cases f with
  | fork l w =>
    cases l with
    | leaf =>
      simp only [mDeliver] at rest
      have ew : w = tTrue := mAdvance_det (reaches_done w) rest
      subst ew
      exact ⟨.fork .leaf tTrue, hf, evals_K tTrue d⟩
    | _ =>
      obtain ⟨d', hd', hsc⟩ := E.reaches_evals_inv (E.deliver_S_notK_inv (by intro y e; cases e) rest)
      rw [E.mDeliver_res] at hsc
      rw [evalsTo_det hd' hd] at hsc
      exact ⟨_, hf, hsc⟩
  | _ =>
    obtain ⟨d', hd', hsc⟩ := E.reaches_evals_inv (E.deliver_S_notK_inv (by intro y e; cases e) rest)
    rw [E.mDeliver_res] at hsc
    rw [evalsTo_det hd' hd] at hsc
    exact ⟨_, hf, hsc⟩

/-- One-time parameterized certified transfer: if a certified checker `M` accepts a proof of
    `refinesType E M F D sc` for a sound `SameClaimCheck E sc`, then `F` refines `M` via `D`
    and inherits full `CertifiedChecker` soundness and capability-row policies. -/
theorem certified_transfer {E : TransferEnv} {M F D sc row deps v pf : Tree}
    (hM : CertifiedChecker E M) (hsc : SameClaimCheck E sc)
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (refinesType E M F D sc) (.fork v pf)))) tTrue) :
    Refines E M F D ∧ CertifiedChecker E F := by
  have hr : Refines E M F D := by
    intro c hF
    obtain ⟨g, _, hg⟩ := hM.cert_sound accepted 0 _ (refines_formed E M F D sc) c (E.tree_total c)
    obtain ⟨p, _, hp⟩ := hg tTrue (data_delayed_of hF)
    obtain ⟨_, _, _, hp1, hp2⟩ := E.sigma_elim hp
    obtain ⟨d, hd, hMd⟩ := compose_eval_certified hM (data_delayed_to hp1)
    have hscd := tS_eval_with_arg (E := E) hd (data_delayed_to hp2)
    exact ⟨d, hd, hMd, hsc c d hscd⟩
  exact ⟨hr, transfer_of_refines hM hr⟩

/-- Transitive chaining: `M` verifies `F1`, and `F1` verifies `F2` (no checker proves its own
    soundness). Composes translators via `E.compose_m D1 D2` and transfers `CertifiedChecker` to `F2`. -/
theorem certified_chain {E : TransferEnv} {M F1 F2 D1 D2 sc1 sc2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree}
    (hM : CertifiedChecker E M) (hsc1 : SameClaimCheck E sc1) (hsc2 : SameClaimCheck E sc2)
    (acc1 : EvalsTo M (.fork row1 (.fork deps1 (.fork (refinesType E M F1 D1 sc1) (.fork v1 pf1)))) tTrue)
    (acc2 : EvalsTo F1 (.fork row2 (.fork deps2 (.fork (refinesType E F1 F2 D2 sc2) (.fork v2 pf2)))) tTrue) :
    Refines E M F2 (E.compose_m D1 D2) ∧ CertifiedChecker E F2 := by
  obtain ⟨r1, hF1⟩ := certified_transfer hM hsc1 acc1
  obtain ⟨r2, hF2⟩ := certified_transfer hF1 hsc2 acc2
  exact ⟨refines_trans r1 r2, hF2⟩

-- ================================================================
-- Direct pointwise-equality specialization (`ObserveCell` / `D = id`)
-- ================================================================

abbrev eqComparison (E : TransferEnv) (F M : Tree) : Tree :=
  tS (tS (tK E.t_Eq) F) M

theorem eqComparison_formed {E : TransferEnv} {F M : Tree} {fM mM : Tree → Tree}
    (hf : ∀ c, EvalsTo F c (fM c)) (hm : ∀ c, EvalsTo M c (mM c)) :
    EffTy 0 (E.tPi E.t_Tree (eqComparison E F M))
      (ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
        (fun c y => EvalsTo (E.tEq (fM c) (mM c)) y tTrue)) := by
  have atC : ∀ c, EvalsTo (eqComparison E F M) c (E.tEq (fM c) (mM c)) :=
    fun c => evals_S (evals_S (evals_K _ _) (hf c) (E.Eq_l1 _)) (hm c) (E.Eq_l2 _ _)
  apply E.tySemEff_pi (tySemEff_bool (T := E.t_Tree)
    (fun x _ e => .inl (evalsTo_det e (E.tree_total x))))
  · exact fun c _ => ⟨_, atC c⟩
  · intro c B _ e
    rw [evalsTo_det e (atC c)]
    exact E.tEq_tySem _ _

theorem certified_transfer_eq {E : TransferEnv} {M F row deps v pf : Tree} {fM mM : Tree → Tree}
    (hM : CertifiedChecker E M)
    (hf : ∀ c, EvalsTo F c (fM c)) (hm : ∀ c, EvalsTo M c (mM c))
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (E.tPi E.t_Tree (eqComparison E F M)) (.fork v pf)))) tTrue) :
    Refines E M F E.t_id_comb ∧ CertifiedChecker E F := by
  have hr : Refines E M F E.t_id_comb := by
    intro c ok
    obtain ⟨y, _, h⟩ := hM.cert_sound accepted 0 _ (eqComparison_formed hf hm) c (E.tree_total c)
    have eq := E.tEq_eval_true_inv h
    have yes := evalsTo_det (hf c) ok
    exact ⟨c, E.evals_id c, by rw [← yes, eq]; exact hm c, sameClaim_refl E c⟩
  exact ⟨hr, transfer_of_refines hM hr⟩

/-- A total checker evaluates every raw input tree to some result tree. -/
def TotalChecker (M : Tree) : Prop :=
  ∀ c, ∃ r, EvalsTo M c r

/-- Formation of `Fn(Tree, Tree) = Pi(Tree, K(Tree))` at universe 0. -/
theorem fnTreeTree_formed (E : TransferEnv) :
    EffTy 0 (E.tPi E.t_Tree (tK E.t_Tree))
      (ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
        (fun _ r => EvalsTo E.t_Tree r tTrue)) := by
  have hTree : EffTy 0 E.t_Tree (fun x => EvalsTo E.t_Tree x tTrue) :=
    tySemEff_bool (T := E.t_Tree) (fun x _ e => .inl (evalsTo_det e (E.tree_total x)))
  apply E.tySemEff_pi hTree
  · exact fun c _ => ⟨E.t_Tree, evals_K E.t_Tree c⟩
  · intro c B _ e
    rw [evalsTo_det e (evals_K E.t_Tree c)]
    exact hTree

theorem totalChecker_inhabit {E : TransferEnv} {M : Tree} (hM : TotalChecker M) :
    ForallSem (fun c => EvalsTo E.t_Tree c tTrue) (fun _ r => EvalsTo E.t_Tree r tTrue) M := by
  intro c _
  obtain ⟨r, hr⟩ := hM c
  exact ⟨r, hr, E.tree_total r⟩

/-- Parametric refinement transfer: a single certificate proving
    `∀ M : Tree -> Tree, RefinesType(M, mkF M, D, sc)` instantiates at ANY total
    certified checker `M` without embedding `M`'s code inside the certificate. -/
theorem certified_transfer_param {E : TransferEnv} {M fam D sc row deps v pf : Tree} {mkF : Tree → Tree}
    (hM : CertifiedChecker E M) (hM_tot : TotalChecker M) (hsc : SameClaimCheck E sc)
    (hstep : ∀ M', TotalChecker M' → EvalsTo fam M' (refinesType E M' (mkF M') D sc))
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam) (.fork v pf)))) tTrue) :
    Refines E M (mkF M) D ∧ CertifiedChecker E (mkF M) := by
  have hform : EffTy 0 (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam)
      (ForallSem (ForallSem (fun c => EvalsTo E.t_Tree c tTrue) (fun _ r => EvalsTo E.t_Tree r tTrue))
        (fun M' g =>
          ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
            (fun c h =>
              ForallSem (fun u => EvalsTo (E.Data_m (E.delayed_m (mkF M') c)) u tTrue)
                (fun _ p =>
                  E.SigmaSem (fun x => EvalsTo (E.Data_m (E.delayed_m (E.compose_m M' D) c)) x tTrue)
                    (fun _ y => EvalsTo (E.Data_m (E.delayed_m (tS sc D) c)) y tTrue) p) h) g)) := by
    apply E.tySemEff_pi (fnTreeTree_formed E)
    · intro M' hM'
      have htot : TotalChecker M' := fun c =>
        let ⟨r, hr, _⟩ := hM' c (E.tree_total c); ⟨r, hr⟩
      exact ⟨refinesType E M' (mkF M') D sc, hstep M' htot⟩
    · intro M' B hM' eB
      have htot : TotalChecker M' := fun c =>
        let ⟨r, hr, _⟩ := hM' c (E.tree_total c); ⟨r, hr⟩
      rw [evalsTo_det eB (hstep M' htot)]
      exact refines_formed E M' (mkF M') D sc
  have hr : Refines E M (mkF M) D := by
    intro c hFc
    obtain ⟨g, _, hg⟩ := hM.cert_sound accepted 0 _ hform M (totalChecker_inhabit hM_tot)
    obtain ⟨h, _, hh⟩ := hg c (E.tree_total c)
    obtain ⟨p, _, hp⟩ := hh tTrue (data_delayed_of hFc)
    obtain ⟨_, _, _, hp1, hp2⟩ := E.sigma_elim hp
    obtain ⟨d, hd, hMd⟩ := compose_eval_certified hM (data_delayed_to hp1)
    have hscd := tS_eval_with_arg (E := E) hd (data_delayed_to hp2)
    exact ⟨d, hd, hMd, hsc c d hscd⟩
  exact ⟨hr, transfer_of_refines hM hr⟩

/-- Transitive chaining of two parametric refinement witnesses. -/
theorem certified_chain_param {E : TransferEnv}
    {M fam1 fam2 D1 D2 sc1 sc2 row1 deps1 v1 pf1 row2 deps2 v2 pf2 : Tree} {mkF1 mkF2 : Tree → Tree}
    (hM : CertifiedChecker E M) (hM_tot : TotalChecker M)
    (hsc1 : SameClaimCheck E sc1) (hsc2 : SameClaimCheck E sc2)
    (hstep1 : ∀ M', TotalChecker M' → EvalsTo fam1 M' (refinesType E M' (mkF1 M') D1 sc1))
    (acc1 : EvalsTo M (.fork row1 (.fork deps1 (.fork (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam1) (.fork v1 pf1)))) tTrue)
    (hF1_tot : TotalChecker (mkF1 M))
    (hstep2 : ∀ M', TotalChecker M' → EvalsTo fam2 M' (refinesType E M' (mkF2 M') D2 sc2))
    (acc2 : EvalsTo (mkF1 M) (.fork row2 (.fork deps2 (.fork (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam2) (.fork v2 pf2)))) tTrue) :
    Refines E M (mkF2 (mkF1 M)) (E.compose_m D1 D2) ∧ CertifiedChecker E (mkF2 (mkF1 M)) := by
  obtain ⟨r1, hF1⟩ := certified_transfer_param hM hM_tot hsc1 hstep1 acc1
  obtain ⟨r2, hF2⟩ := certified_transfer_param hF1 hF1_tot hsc2 hstep2 acc2
  exact ⟨refines_trans r1 r2, hF2⟩

/-- A total binary predicate evaluates every pair of trees `(c, d)` to some result tree. -/
def TotalBinary (sc : Tree) : Prop :=
  ∀ c, ∃ f, EvalsTo sc c f ∧ ∀ d, ∃ r, EvalsTo f d r

/-- Formation of `Fn(Tree, Fn(Tree, Tree))` at universe 0. -/
theorem fnTreeTree2_formed (E : TransferEnv) :
    EffTy 0 (E.tPi E.t_Tree (tK (E.tPi E.t_Tree (tK E.t_Tree))))
      (ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
        (fun _ f => ForallSem (fun d => EvalsTo E.t_Tree d tTrue)
          (fun _ r => EvalsTo E.t_Tree r tTrue) f)) := by
  have hTree : EffTy 0 E.t_Tree (fun x => EvalsTo E.t_Tree x tTrue) :=
    tySemEff_bool (T := E.t_Tree) (fun x _ e => .inl (evalsTo_det e (E.tree_total x)))
  apply E.tySemEff_pi hTree
  · exact fun c _ => ⟨E.tPi E.t_Tree (tK E.t_Tree), evals_K _ c⟩
  · intro c B _ e
    rw [evalsTo_det e (evals_K _ c)]
    exact fnTreeTree_formed E

theorem totalBinary_inhabit {E : TransferEnv} {sc : Tree} (hsc : TotalBinary sc) :
    ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
      (fun _ f => ForallSem (fun d => EvalsTo E.t_Tree d tTrue)
        (fun _ r => EvalsTo E.t_Tree r tTrue) f) sc := by
  intro c _
  obtain ⟨f, hf, hfd⟩ := hsc c
  refine ⟨f, hf, fun d _ => ?_⟩
  obtain ⟨r, hr⟩ := hfd d
  exact ⟨r, hr, E.tree_total r⟩

/-- Universal translator transfer: a single certificate proving
    `∀ D sc M, RefinesType(M, mkF D sc M, D, sc)` instantiates at ANY total translator `D`,
    total sound claim comparator `sc`, and total certified checker `M`. -/
theorem certified_transfer_universal {E : TransferEnv}
    {M fam1 D sc row deps v pf : Tree} {fam2 : Tree → Tree} {fam3 : Tree → Tree → Tree}
    {mkF : Tree → Tree → Tree → Tree}
    (hM : CertifiedChecker E M) (hM_tot : TotalChecker M)
    (hD_tot : TotalChecker D)
    (hsc : SameClaimCheck E sc) (hsc_tot : TotalBinary sc)
    (hstep1 : ∀ D', TotalChecker D' → EvalsTo fam1 D' (E.tPi (E.tPi E.t_Tree (tK (E.tPi E.t_Tree (tK E.t_Tree)))) (fam2 D')))
    (hstep2 : ∀ D' sc', TotalChecker D' → TotalBinary sc' → EvalsTo (fam2 D') sc' (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) (fam3 D' sc')))
    (hstep3 : ∀ D' sc' M', TotalChecker D' → TotalBinary sc' → TotalChecker M' →
      EvalsTo (fam3 D' sc') M' (refinesType E M' (mkF D' sc' M') D' sc'))
    (accepted : EvalsTo M (.fork row (.fork deps (.fork (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam1) (.fork v pf)))) tTrue) :
    Refines E M (mkF D sc M) D ∧ CertifiedChecker E (mkF D sc M) := by
  have hform : EffTy 0 (E.tPi (E.tPi E.t_Tree (tK E.t_Tree)) fam1)
      (ForallSem (ForallSem (fun c => EvalsTo E.t_Tree c tTrue) (fun _ r => EvalsTo E.t_Tree r tTrue))
        (fun D' g1 =>
          ForallSem (ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
            (fun _ f => ForallSem (fun d => EvalsTo E.t_Tree d tTrue) (fun _ r => EvalsTo E.t_Tree r tTrue) f))
            (fun sc' g2 =>
              ForallSem (ForallSem (fun c => EvalsTo E.t_Tree c tTrue) (fun _ r => EvalsTo E.t_Tree r tTrue))
                (fun M' g3 =>
                  ForallSem (fun c => EvalsTo E.t_Tree c tTrue)
                    (fun c h =>
                      ForallSem (fun u => EvalsTo (E.Data_m (E.delayed_m (mkF D' sc' M') c)) u tTrue)
                        (fun _ p =>
                          E.SigmaSem (fun x => EvalsTo (E.Data_m (E.delayed_m (E.compose_m M' D') c)) x tTrue)
                            (fun _ y => EvalsTo (E.Data_m (E.delayed_m (tS sc' D') c)) y tTrue) p) h) g3) g2) g1)) := by
    apply E.tySemEff_pi (fnTreeTree_formed E)
    · intro D' hD'
      have hDt : TotalChecker D' := fun c => let ⟨r, hr, _⟩ := hD' c (E.tree_total c); ⟨r, hr⟩
      exact ⟨_, hstep1 D' hDt⟩
    · intro D' B1 hD' eB1
      have hDt : TotalChecker D' := fun c => let ⟨r, hr, _⟩ := hD' c (E.tree_total c); ⟨r, hr⟩
      rw [evalsTo_det eB1 (hstep1 D' hDt)]
      apply E.tySemEff_pi (fnTreeTree2_formed E)
      · intro sc' hsc'
        have hsct : TotalBinary sc' := fun c =>
          let ⟨f, hf, hfd⟩ := hsc' c (E.tree_total c)
          ⟨f, hf, fun d => let ⟨r, hr, _⟩ := hfd d (E.tree_total d); ⟨r, hr⟩⟩
        exact ⟨_, hstep2 D' sc' hDt hsct⟩
      · intro sc' B2 hsc' eB2
        have hsct : TotalBinary sc' := fun c =>
          let ⟨f, hf, hfd⟩ := hsc' c (E.tree_total c)
          ⟨f, hf, fun d => let ⟨r, hr, _⟩ := hfd d (E.tree_total d); ⟨r, hr⟩⟩
        rw [evalsTo_det eB2 (hstep2 D' sc' hDt hsct)]
        apply E.tySemEff_pi (fnTreeTree_formed E)
        · intro M' hM'
          have hMt : TotalChecker M' := fun c => let ⟨r, hr, _⟩ := hM' c (E.tree_total c); ⟨r, hr⟩
          exact ⟨_, hstep3 D' sc' M' hDt hsct hMt⟩
        · intro M' B3 hM' eB3
          have hMt : TotalChecker M' := fun c => let ⟨r, hr, _⟩ := hM' c (E.tree_total c); ⟨r, hr⟩
          rw [evalsTo_det eB3 (hstep3 D' sc' M' hDt hsct hMt)]
          exact refines_formed E M' (mkF D' sc' M') D' sc'
  have hr : Refines E M (mkF D sc M) D := by
    intro c hFc
    obtain ⟨g1, _, hg1⟩ := hM.cert_sound accepted 0 _ hform D (totalChecker_inhabit hD_tot)
    obtain ⟨g2, _, hg2⟩ := hg1 sc (totalBinary_inhabit hsc_tot)
    obtain ⟨g3, _, hg3⟩ := hg2 M (totalChecker_inhabit hM_tot)
    obtain ⟨h, _, hh⟩ := hg3 c (E.tree_total c)
    obtain ⟨p, _, hp⟩ := hh tTrue (data_delayed_of hFc)
    obtain ⟨_, _, _, hp1, hp2⟩ := E.sigma_elim hp
    obtain ⟨d, hd, hMd⟩ := compose_eval_certified hM (data_delayed_to hp1)
    have hscd := tS_eval_with_arg (E := E) hd (data_delayed_to hp2)
    exact ⟨d, hd, hMd, hsc c d hscd⟩
  exact ⟨hr, transfer_of_refines hM hr⟩

end TransferCore
end DispCore
