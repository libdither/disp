import StoreReplay

namespace DispCore
open KernelTree KernelLift SoundStore

-- Both interfaces carry the actual callback code as well as its lifted function.
structure Replay (s : SoundStore) where
  root : Tree
  check : Tree → Tree
  deps : Tree → Tree → Tree → Tree
  ingest : Tree → Tree → Tree → Tree
  handler : Tree → Tree
  partialHandler : Tree → Tree → (Tree → Tree) → Tree
  dispatch : Tree → Tree → (Tree → Tree) → Tree → Tree
  computes : ∀ c, EvalsTo root c (check c)
  node : ∀ c, check c = match c with
    | .fork row (.fork ds (.fork ty (.fork v pf))) =>
      let env := deps row s.empty ds
      selT (row_subset_m row t_ROW_INTENSIONAL)
        (selT (is_stem_m env)
          (eff_engine_m (handler row) (partialHandler row) (dispatch row) pf
            (.fork (.fork (pair_fst_m env) .leaf) (.fork (goal_call_m (.stem ty) (.stem v)) pf)))
          tFalse) tFalse
    | _ => tFalse
  imports : ∀ row e ds, deps row e ds = match ds with
    | .leaf => .stem e
    | .stem _ => .leaf
    | .fork c cs =>
      let body := pair_snd_m (pair_snd_m c)
      selT (selT (row_subset_m (pair_fst_m c) row) (check c) tFalse)
        (deps row (ingest e (pair_fst_m body) (pair_fst_m (pair_snd_m body))) cs) .leaf

def exportedReplay : Replay activeStore where
  root := t_check_cert
  check := check_cert_m
  deps row e := cert_walk_m (.stem (.fork row e))
  ingest := Ty_assume_verified_m
  handler := dispatch_row_c1
  partialHandler := dispatch_row_c2
  dispatch := dispatch_row_m
  computes := check_cert_l1
  node c := by
    rcases c with _ | _ | ⟨_, _ | _ | ⟨_, _ | _ | ⟨_, _ | _ | _⟩⟩⟩ <;> rfl
  imports _ _ ds := by cases ds <;> rw [cert_walk_m, cert_walk_th_m] <;> rfl

variable {s t : SoundStore} {A : Replay s} {B : Replay t}

/-- Requests and handler frames differ only in their context's physical store. -/
def Agree (s t : SoundStore) (f g : Tree → Tree) :=
  ∀ x y, Related s t x y → ∀ n tail, f (.fork (.fork x n) tail) = g (.fork (.fork y n) tail)

def HandlersAgree (A : Replay s) (B : Replay t) :=
  ∀ row code code' f g, Agree s t f g → Agree s t (A.dispatch row code f) (B.dispatch row code' g)

theorem engine_agreement (handlers : HandlersAgree A B) (row branch : Tree) :
    Agree s t (eff_engine_m (A.handler row) (A.partialHandler row) (A.dispatch row) branch)
      (eff_engine_m (B.handler row) (B.partialHandler row) (B.dispatch row) branch) := by
  induction branch with
  | leaf | stem =>
    intro x y h n tail
    have flag := (store_observations h .leaf .leaf .leaf .leaf .leaf).1
    change selT (pair_fst_m x) .leaf tFalse = selT (pair_fst_m y) .leaf tFalse
    rw [flag]
  | fork l r il ir =>
    intro x y h n tail
    have flag := (store_observations h .leaf .leaf .leaf .leaf .leaf).1
    let code := fun {u : SoundStore} (D : Replay u) =>
      eff_engine_c2 (D.handler row) (D.partialHandler row) (D.dispatch row) r
    have step := handlers row (code A) (code B) _ _ ir x y h n
    dsimp only [code] at step
    simp only [eff_engine_m, show pair_fst_m (.fork (.fork x n) tail) = .fork x n from rfl,
      show pair_fst_m (.fork (.fork y n) tail) = .fork y n from rfl,
      show pair_fst_m (.fork x n) = x from rfl, show pair_fst_m (.fork y n) = y from rfl,
      show pair_snd_m (.fork (.fork x n) tail) = tail from rfl,
      show pair_snd_m (.fork (.fork y n) tail) = tail from rfl,
      flag, step, il x y h n, ir x y h n]

inductive ImportResult (s t : SoundStore) : Tree → Tree → Prop where
  | reject : ImportResult s t .leaf .leaf
  | accept {x y} (h : Related s t x y) : ImportResult s t (.stem x) (.stem y)

def ImportsAgree (A : Replay s) (B : Replay t) :=
  ∀ x y, Related s t x y → ∀ ty v, Related s t (A.ingest x ty v) (B.ingest y ty v)

/-- Simultaneous induction on raw certificate nodes and their dependency lists. -/
theorem walk_agreement (handlers : HandlersAgree A B) (ingest : ImportsAgree A B) (c : Tree) :
    A.check c = B.check c ∧
    ∀ row x y, Related s t x y → ImportResult s t (A.deps row x c) (B.deps row y c) := by
  induction c using payloadInd with
  | leaf =>
    constructor
    · rw [A.node, B.node]
    · intro row x y h; rw [A.imports, B.imports]; exact .accept h
  | stem =>
    constructor
    · rw [A.node, B.node]
    · intro row x y h; rw [A.imports, B.imports]; exact .reject
  | fork l r il ir ideps _ =>
    constructor
    · rw [A.node, B.node]
      rcases r with _ | _ | ⟨ds, _ | _ | ⟨ty, _ | _ | ⟨v,pf⟩⟩⟩ <;> try rfl
      have dep : ImportResult s t (A.deps l s.empty ds) (B.deps l t.empty ds) := ideps.2 l _ _ .empty
      dsimp only
      generalize A.deps l s.empty ds = left, B.deps l t.empty ds = right at dep ⊢
      cases dep with
      | reject => rfl
      | accept h =>
        apply congrArg (fun z => selT (row_subset_m l t_ROW_INTENSIONAL) z tFalse)
        exact engine_agreement handlers l pf _ _ h .leaf (.fork (goal_call_m (.stem ty) (.stem v)) pf)
    · intro row x y h
      rw [A.imports, B.imports]
      dsimp only
      rw [il.1]
      cases selT (row_subset_m (pair_fst_m l) row) (B.check l) tFalse
      · exact ir.2 row _ _ (ingest x y h _ _)
      all_goals exact .reject

theorem replay_of_agreement (handlers : HandlersAgree A B) (ingest : ImportsAgree A B) (c r : Tree) :
    EvalsTo A.root c r ↔ EvalsTo B.root c r := by
  have eq := (walk_agreement handlers ingest c).1
  constructor
  · intro e; rw [← evalsTo_det (A.computes c) e, eq]; exact B.computes c
  · intro e; rw [← evalsTo_det (B.computes c) e, ← eq]; exact A.computes c

#print axioms exportedReplay
#print axioms engine_agreement
#print axioms walk_agreement
#print axioms replay_of_agreement
end DispCore
