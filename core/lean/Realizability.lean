import Proofs

namespace DispCore
open KernelTree KernelLift Effects

set_option maxRecDepth 100000
set_option maxHeartbeats 4000000

/-- Laws of the concrete tree encodings. S can discard its right argument. -/
structure ReflectivePCA (app : Tree → Tree → Tree → Prop) : Prop where
  det : ∀ {f x y z}, app f x y → app f x z → y = z
  stem : ∀ x, app .leaf x (.stem x)
  fork : ∀ c x, app (.stem c) x (.fork c x)
  k : ∀ b x, app (.fork .leaf b) x b
  s : ∀ {c b x u v r}, app c x u → app b x v → app u v r → app (.fork (.stem c) b) x r
  lazyK : ∀ {c b x w}, app c x (.fork .leaf w) → app (.fork (.stem c) b) x w
  leafCase : ∀ l s b, app (.fork (.fork l s) b) .leaf l
  stemCase : ∀ {l s b c r}, app s c r → app (.fork (.fork l s) b) (.stem c) r
  forkCase : ∀ {l s b u v w r}, app b u w → app w v r → app (.fork (.fork l s) b) (.fork u v) r
  compare : ∀ a b, ∃ f r, app t_tree_eq a f ∧ app f b r ∧
    (r = tTrue ∨ r = tFalse) ∧ (r = tTrue ↔ treeEq a b = true)

theorem treePCA : ReflectivePCA EvalsTo := by
  refine ⟨evalsTo_det, evals_leaf, evals_stem, evals_K, evals_S, evals_S_K,
    evals_triage_leaf, evals_triage_stem, evals_triage_fork, ?_⟩
  intro a b
  refine ⟨_, _, tree_eq_l1 a, tree_eq_l2 a b, tree_eq_bool a b, ?_⟩
  rw [treeEq_eq_true_iff]
  exact ⟨tree_eq_inv a b, by rintro rfl; exact tree_eq_refl _⟩

structure Assembly where
  Carrier : Type
  realizes : Carrier → Tree → Prop
  total : ∀ a, ∃ r, realizes a r

def subsetAssembly (P : Tree → Prop) : Assembly :=
  ⟨{x // P x}, fun x r => r = x.val, fun x => ⟨x.val, rfl⟩⟩

def Formed (k : Nat) (T : Tree) := ∃ P, EffTy k T P
def Realizes (k : Nat) (T v : Tree) := ∃ P, EffTy k T P ∧ P v

theorem exact_iff {T v} : ExactIn T v ↔ (∃ k, Formed k T) ∧ SemInhabits T v := by
  constructor
  · rintro ⟨k, P, h, p⟩
    exact ⟨⟨k, P, h⟩, exactIn_out ⟨k, P, h, p⟩⟩
  · rintro ⟨⟨k, P, h⟩, ok⟩
    exact ⟨k, P, h, ok k P h⟩

theorem formed_cumul {i j T} (le : i ≤ j) : Formed i T → Formed j T := by
  rintro ⟨P, h⟩
  exact ⟨P, tySemEff_cumul le h⟩

theorem realizes_iff {k T P v} (h : EffTy k T P) : Realizes k T v ↔ P v :=
  ⟨fun a => exactIn_out ⟨k, a⟩ k P h, fun p => ⟨P, h, p⟩⟩

def Interprets (k : Nat) (T : Tree) (P : Tree → Prop) :=
  Formed k T ∧ ∀ v, Realizes k T v ↔ P v

private theorem interpret {k T P} (h : EffTy k T P) : Interprets k T P :=
  ⟨⟨P, h⟩, fun _ => realizes_iff h⟩

structure Family (k : Nat) (A F : Tree) (P : Tree → Prop) (Q : Tree → Tree → Prop) : Prop where
  dom : EffTy k A P
  total : ∀ x, P x → ∃ B, EvalsTo F x B
  fiber : ∀ x B, P x → EvalsTo F x B → EffTy k B (Q x)

private theorem rewind {m r} (k : Nat) (h : Reaches (mAdvance k m) r) : Reaches m r := by
  obtain ⟨n, e⟩ := h
  exact ⟨k+n, by rw [mAdvance_add, e]⟩

theorem sigma_join {A F x y m r} (e : EvalsTo A x m) (seq : Seq m (secondField F x y) r) :
    EvalsTo (tSigma A F) (.fork x y) r := by
  apply rewind 66
  rw [sigma_start]
  apply reaches_run_fork
  apply reaches_run_fork
  rw [mRule_SK]
  exact deliver_S_lazy ((and_then_s (mStart A x) (.fork .leaf (secondField F x y)) x r).mpr
    ⟨m, _, e, evals_K _ _, seq⟩)

def SigmaSem (P : Tree → Prop) (Q : Tree → Tree → Prop) : Tree → Prop
  | .fork x y => P x ∧ Q x y
  | _ => False

theorem tySemEff_sigma {k A F P Q} (fam : Family k A F P Q) :
    EffTy k (tSigma A F) (SigmaSem P Q) := by
  obtain ⟨atot, asem⟩ := fam.dom
  have combine (x y m : Tree) (e : EvalsTo A x m) :=
    EffSem_and_then (t := secondField F x y) (Q := Q x y) (asem x m e)
      (by
        intro p q
        obtain ⟨B, eb⟩ := fam.total x p
        obtain ⟨btot, _⟩ := fam.fiber x B p eb
        obtain ⟨r, er⟩ := btot y q
        exact ⟨r, (field_eval eb).mpr er⟩)
      (by
        intro p r er
        obtain ⟨B, eb⟩ := fam.total x p
        obtain ⟨_, bsem⟩ := fam.fiber x B p eb
        exact bsem y r ((field_eval eb).mp er))
  constructor
  · rintro (_ | _ | ⟨x,y⟩) h
    · exact False.elim h
    · exact False.elim h
    obtain ⟨m, e⟩ := atot x h.1
    obtain ⟨r, seq⟩ := (combine x y m e).1 h
    exact ⟨r, sigma_join e seq⟩
  · rintro (_ | _ | ⟨x,y⟩) r e
    · rw [evalsTo_det e (show EvalsTo _ _ tFalse from ⟨12, rfl⟩)]
      exact .other (by intro h; cases h) (by intro h; cases h) (by rintro ⟨_,_,h⟩; cases h) id
    · rw [evalsTo_det e (show EvalsTo _ _ tFalse from ⟨13, rfl⟩)]
      exact .other (by intro h; cases h) (by intro h; cases h) (by rintro ⟨_,_,h⟩; cases h) id
    · obtain ⟨m, em, seq⟩ := sigma_split e
      exact (combine x y m em).2 r seq

/-- A total relation on realized inputs. Determinism makes the output unique. -/
def Section (P : Tree → Prop) (Q : Tree → Tree → Prop) (f : Tree) :=
  ∀ a : (subsetAssembly P).Carrier, ∀ x, (subsetAssembly P).realizes a x →
    ∃ b : (subsetAssembly (Q x)).Carrier, ∃ y, EvalsTo f x y ∧ (subsetAssembly (Q x)).realizes b y

theorem sections {P Q f} : ForallSem P Q f ↔ Section P Q f := by
  constructor
  · intro h a x e
    change x = a.val at e
    subst x
    obtain ⟨y, ey, q⟩ := h _ a.property
    exact ⟨⟨y, q⟩, y, ey, rfl⟩
  · intro h x p
    obtain ⟨b, y, ey, e⟩ := h ⟨x,p⟩ x rfl
    change y = b.val at e
    exact ⟨y, ey, e.symm ▸ b.property⟩

theorem constructors {k A F P Q} (fam : Family k A F P Q) :
    Interprets k (tSigma A F) (SigmaSem P Q) ∧ Interprets k (tPi A F) (Section P Q) ∧
    Interprets k (tW A F) (WSem P Q) := by
  obtain ⟨form, mem⟩ := interpret (tySemEff_pi fam.dom fam.total fam.fiber)
  exact ⟨interpret (tySemEff_sigma fam), ⟨form, fun f => (mem f).trans sections⟩,
    interpret (tySemEff_w fam.dom fam.total fam.fiber)⟩

theorem w_induction {P Q} (R : Tree → Prop)
    (step : ∀ a f, P a → (∀ b, Q a b → ∃ y, EvalsTo f b y) →
      (∀ b y, Q a b → EvalsTo f b y → WSem P Q y) →
      (∀ b y, Q a b → EvalsTo f b y → R y) → R (.fork a f)) :
    ∀ w, WSem P Q w → R w := by
  intro w h
  induction h with
  | sup a f p term children ih => exact step a f p term children ih

theorem universe_decode (j : Nat) : Interprets (j+1) (tUniv j) (Formed j) := by
  have ty : EffTy (j+1) (tUniv j) (EffTyUpto (j+1) j) := tySemEff_univ (Nat.lt_succ_self _)
  exact ⟨⟨_, ty⟩, fun _ => (realizes_iff ty).trans (effTyUpto_lt (Nat.lt_succ_self _))⟩

theorem universe_closed {k A F P Q} (fam : Family k A F P Q) :
    Realizes (k+1) (tUniv k) (tSigma A F) ∧ Realizes (k+1) (tUniv k) (tPi A F) ∧
    Realizes (k+1) (tUniv k) (tW A F) := by
  obtain ⟨sigma, pi, w⟩ := constructors fam
  have code := (universe_decode k).2
  exact ⟨(code _).mpr sigma.1, (code _).mpr pi.1, (code _).mpr w.1⟩

/-- Tree inspects its input. Any is a constant, with the same verdict on closed trees. -/
theorem tree_any_distinct : t_Tree ≠ tAny ∧
    ∀ x, EvalsTo t_Tree x tTrue ∧ EvalsTo tAny x tTrue := by
  refine ⟨fun h => ?_, fun x => ⟨tree_total x, evals_K _ _⟩⟩
  have impossible : t_fix_sig = Tree.leaf := congrArg pair_fst_m h
  cases impossible

theorem tree_elimination :
    Ops_triage_domain_m (.fork t_empty_env .leaf) (.stem t_Tree) .leaf (natToTree 128) = tTrue ∧
    Ops_triage_domain_m (.fork t_empty_env .leaf) (.stem tAny) .leaf (natToTree 128) = tFalse := by
  constructor <;> rfl

theorem equality_decode (a b : Tree) : Interprets 0 (tEq a b) (fun v => v = tTrue ∧ a = b) := by
  have h := tEq_tySem a b
  refine ⟨⟨_, h⟩, fun v => (realizes_iff h).trans ⟨tEq_eval_true_inv, ?_⟩⟩
  rintro ⟨rfl, rfl⟩
  have e := Eq_l3 a a tTrue
  change EvalsTo (tEq a a) tTrue (tree_eq_m (.fork .leaf a) (.fork .leaf a)) at e
  rw [tree_eq_refl] at e
  exact e

private theorem all_trees {T} (e : ∀ v, EvalsTo T v tTrue) : Interprets 0 T (fun _ => True) := by
  have h := tySemEff_bool (T := T) (fun v _ ev => .inl (evalsTo_det ev (e v)))
  exact ⟨⟨_, h⟩, fun v => ⟨fun _ => trivial, fun _ => ⟨_, h, e v⟩⟩⟩

theorem base_decode :
    Interprets 0 tEmpty (fun _ => False) ∧ Interprets 0 tUnit (fun v => v = tTrue) ∧
    Interprets 0 t_Bool (fun v => v = tTrue ∨ v = tFalse) ∧
    Interprets 0 t_Tree (fun _ => True) ∧ Interprets 0 tAny (fun _ => True) := by
  have hb : EffTy 0 t_Bool (fun v => EvalsTo t_Bool v tTrue) := by
    apply tySemEff_bool
    intro v r e
    rw [evalsTo_det e (Bool_l1 v)]
    rcases v with _ | (_ | _ | _) | _ <;> first | exact .inl rfl | exact .inr rfl
  refine ⟨⟨⟨_, tEmpty_tySem⟩, fun v => (realizes_iff tEmpty_tySem).trans
    ⟨K_eval_false_absurd, False.elim⟩⟩, ⟨⟨_, tUnit_tySem⟩, ?_⟩, ⟨⟨_, hb⟩, ?_⟩,
    all_trees tree_total, all_trees (evals_K tTrue)⟩
  · intro v
    rw [realizes_iff tUnit_tySem]
    exact ⟨fun h => is_leaf_inv (evalsTo_det (is_leaf_l1 _) h), by rintro rfl; exact is_leaf_l1 _⟩
  · intro v
    rw [realizes_iff hb]
    constructor
    · intro h
      have eq := evalsTo_det (Bool_l1 _) h
      rcases v with _ | (_ | _ | _) | _ <;> first | exact .inl rfl | exact .inr rfl | cases eq
    · rintro (rfl | rfl) <;> exact Bool_l1 _

structure RealizabilitySpec : Prop extends BSpec where
  pca : ReflectivePCA EvalsTo
  dependent : ∀ {k A F P Q}, Family k A F P Q →
    Interprets k (tSigma A F) (SigmaSem P Q) ∧ Interprets k (tPi A F) (Section P Q) ∧
    Interprets k (tW A F) (WSem P Q)
  decode : ∀ j, Interprets (j+1) (tUniv j) (Formed j)
  closed : ∀ {k A F P Q}, Family k A F P Q →
    Realizes (k+1) (tUniv k) (tSigma A F) ∧ Realizes (k+1) (tUniv k) (tPi A F) ∧
    Realizes (k+1) (tUniv k) (tW A F)
  accepted : ∀ {k h T v pf}, Formed k T → RowHandler h →
    EvalsTo4 t_check_eff h T v pf tTrue → ExactIn T v
  certified : ∀ {k row deps T v pf}, Formed k T →
    EvalsTo t_B (.fork row (.fork deps (.fork T (.fork v pf)))) tTrue → ExactIn T v

theorem realizability : RealizabilitySpec where
  toBSpec := bProofs
  pca := treePCA
  dependent := constructors
  decode := universe_decode
  closed := universe_closed
  accepted form row ok := exact_iff.mpr ⟨⟨_, form⟩, bProofs.check_eff_sound _ _ _ _ row ok⟩
  certified form ok := exact_iff.mpr ⟨⟨_, form⟩, bProofs.check_cert_sound _ _ _ _ _ ok⟩

#print axioms treePCA
#print axioms exact_iff
#print axioms formed_cumul
#print axioms realizes_iff
#print axioms sigma_join
#print axioms tySemEff_sigma
#print axioms sections
#print axioms constructors
#print axioms w_induction
#print axioms universe_decode
#print axioms universe_closed
#print axioms tree_any_distinct
#print axioms tree_elimination
#print axioms equality_decode
#print axioms base_decode
#print axioms realizability

end DispCore
