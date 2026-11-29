/-
  Disp Evaluator-Map Kernel: Mechanized Soundness Proof in Lean 4
  ===============================================================
  Self-contained (Init-only, zero Mathlib, zero sorry, zero custom axioms).

  Mirrors `lib/core/machine.disp` and `lib/kernel/{engine,formers,kernel}.disp`:
    1. Concrete Tree Calculus (`Tree`) & Abstract Machine (`mDeliver`, `mSettle`, `mRule`, `mStep`, `mAdvance`)
       with stack-composition theorem (`reaches_append_iff`)
    2. Cut combinator `asComb` concrete runtime identity (`asComb_evals_iff`)
    3. Boxed symbolic values (`Val`), smart constructors (`vStem`, `vFork`), unforgeability, and grounding homomorphism (`Grounds`)
    4. Structural subterm & lexicographic well-foundedness (`strictSubterm_wf`, `lexLt_wf`, `lexLt_rtl_wf`)
    5. Case derivation covering preservation (`split_branch_covers`, `prune_preserves_covers`, and concrete Unit/Bool/Nat/List coverings)
    6. Layered Evaluator (`Eval`), `runEv`, fuel-indexed `SoundEval`, base faithfulness (`sound_base`),
       and validity of every evaluator map (`withSubst`, `withEq`, `withFact`, `withTreeSym`, `withData`, `withAbstract`, `withQuotSym`, `withAs`, plus compositionality `valid_map_comp`)
    7. Total & partial recursive `Pi` validity (`valid_with_rec_total`, `valid_with_rec_partial`),
       Check/Assume duality, and Global Soundness (`check_implies_not_refuted`)
-/

namespace DispSound

-- ================================================================
-- 1. Concrete Tree Calculus & Abstract Machine (`lib/core/machine.disp`)
-- ================================================================

inductive Tree : Type where
  | leaf : Tree
  | stem : Tree → Tree
  | fork : Tree → Tree → Tree
  deriving DecidableEq, Repr

def tTrue  : Tree := Tree.leaf
def tFalse : Tree := Tree.stem Tree.leaf

def isLeaf : Tree → Bool
  | Tree.leaf => true
  | _         => false

def isStem : Tree → Bool
  | Tree.stem _ => true
  | _           => false

def isFork : Tree → Bool
  | Tree.fork _ _ => true
  | _             => false

def kShaped : Tree → Bool
  | Tree.fork Tree.leaf _ => true
  | _                     => false

def treeEq : Tree → Tree → Bool
  | Tree.leaf,      Tree.leaf      => true
  | Tree.stem a,    Tree.stem b    => treeEq a b
  | Tree.fork a b,  Tree.fork c d  => treeEq a c && treeEq b d
  | _,              _              => false

theorem treeEq_refl (t : Tree) : treeEq t t = true := by
  induction t with
  | leaf => rfl
  | stem c ih => exact ih
  | fork l r ihl ihr => simp [treeEq, ihl, ihr]

theorem treeEq_eq_true_iff (a b : Tree) : treeEq a b = true ↔ a = b := by
  induction a generalizing b with
  | leaf =>
    cases b <;> simp [treeEq]
  | stem c ih =>
    cases b <;> simp [treeEq, ih]
  | fork l r ihl ihr =>
    cases b <;> simp [treeEq, ihl, ihr]

inductive Frame : Type where
  | to  : Tree → Frame
  | res : Tree → Frame
  | s   : Tree → Tree → Frame
  deriving DecidableEq, Repr

inductive Machine : Type where
  | done : Tree → Machine
  | run  : Tree → Tree → List Frame → Machine
  deriving DecidableEq, Repr

def mStart (f x : Tree) : Machine := Machine.run f x []

def frameWeight : Frame → Nat
  | Frame.to _  => 1
  | Frame.res _ => 1
  | Frame.s _ _ => 2

def stackWeight : List Frame → Nat
  | []      => 0
  | f :: fs => frameWeight f + stackWeight fs

def mDeliver (v : Tree) : List Frame → Machine
  | []                 => Machine.done v
  | Frame.to arg :: fs => Machine.run v arg fs
  | Frame.res fn :: fs => Machine.run fn v fs
  | Frame.s b x  :: fs =>
    match v with
    | Tree.fork Tree.leaf w => mDeliver w fs
    | _ =>
      match b with
      | Tree.fork Tree.leaf u => Machine.run v u fs
      | _                     => Machine.run b x (Frame.res v :: fs)

theorem mDeliver_weight_lt (v : Tree) (st : List Frame) :
    ∀ f x st', mDeliver v st = Machine.run f x st' → stackWeight st' < stackWeight st := by
  induction st generalizing v with
  | nil =>
    intro f x st' h
    simp [mDeliver] at h
  | cons fr rest ih =>
    intro f x st' h
    cases fr with
    | to arg =>
      simp [mDeliver] at h
      obtain ⟨_, _, rfl⟩ := h
      simp [stackWeight, frameWeight]
    | res fn =>
      simp [mDeliver] at h
      obtain ⟨_, _, rfl⟩ := h
      simp only [stackWeight, frameWeight]
      omega
    | s b a =>
      unfold mDeliver at h
      split at h
      · have hlt := ih _ f x st' h
        simp only [stackWeight, frameWeight]
        omega
      · split at h
        · injection h with _ _ hst
          subst hst
          simp only [stackWeight, frameWeight]
          omega
        · injection h with _ _ hst
          subst hst
          simp only [stackWeight, frameWeight]
          omega

def mSettleFuel : Nat → Machine → Machine
  | 0,     m => m
  | n + 1, m =>
    match m with
    | Machine.done v => Machine.done v
    | Machine.run f x st =>
      match f with
      | Tree.leaf     => mSettleFuel n (mDeliver (Tree.stem x) st)
      | Tree.stem c   => mSettleFuel n (mDeliver (Tree.fork c x) st)
      | Tree.fork _ _ => Machine.run f x st

def mSettle : Machine → Machine
  | Machine.done v     => Machine.done v
  | Machine.run f x st => mSettleFuel (stackWeight st + 1) (Machine.run f x st)

theorem mSettleFuel_done (n : Nat) (v : Tree) : mSettleFuel n (Machine.done v) = Machine.done v := by
  cases n <;> rfl

theorem mSettleFuel_sufficient :
    ∀ k n m,
      (∀ f x st, m = Machine.run f x st → stackWeight st < k) →
      k ≤ n →
      mSettleFuel n m = mSettleFuel k m := by
  intro k
  induction k with
  | zero =>
    intro n m hlt _
    cases m with
    | done v => rw [mSettleFuel_done, mSettleFuel_done]
    | run f x st => exact absurd (hlt f x st rfl) (Nat.not_lt_zero _)
  | succ k ih =>
    intro n m hlt hle
    cases n with
    | zero => omega
    | succ n' =>
      cases m with
      | done v => rfl
      | run f x st =>
        cases f with
        | fork a b => rfl
        | leaf =>
          simp only [mSettleFuel]
          apply ih n'
          · intro f' x' st' hm
            have hw := mDeliver_weight_lt (Tree.stem x) st f' x' st' hm
            have hst := hlt Tree.leaf x st rfl
            omega
          · omega
        | stem c =>
          simp only [mSettleFuel]
          apply ih n'
          · intro f' x' st' hm
            have hw := mDeliver_weight_lt (Tree.fork c x) st f' x' st' hm
            have hst := hlt (Tree.stem c) x st rfl
            omega
          · omega

theorem mSettleFuel_is_fork :
    ∀ k m f x st,
      (∀ ff xx ss, m = Machine.run ff xx ss → stackWeight ss < k) →
      mSettleFuel k m = Machine.run f x st →
      ∃ a b, f = Tree.fork a b := by
  intro k
  induction k with
  | zero =>
    intro m f x st hlt hEq
    cases m with
    | done _ => simp [mSettleFuel] at hEq
    | run ff xx ss => exact absurd (hlt ff xx ss rfl) (Nat.not_lt_zero _)
  | succ k ih =>
    intro m f x st hlt hEq
    cases m with
    | done _ => simp [mSettleFuel] at hEq
    | run ff xx ss =>
      cases ff with
      | fork a b =>
        simp [mSettleFuel] at hEq
        obtain ⟨rfl, _, _⟩ := hEq
        exact ⟨a, b, rfl⟩
      | leaf =>
        simp [mSettleFuel] at hEq
        apply ih _ _ _ _ _ hEq
        intro f1 x1 s1 h1
        have := mDeliver_weight_lt (Tree.stem xx) ss f1 x1 s1 h1
        have := hlt Tree.leaf xx ss rfl
        omega
      | stem c =>
        simp [mSettleFuel] at hEq
        apply ih _ _ _ _ _ hEq
        intro f1 x1 s1 h1
        have := mDeliver_weight_lt (Tree.fork c xx) ss f1 x1 s1 h1
        have := hlt (Tree.stem c) xx ss rfl
        omega

theorem mSettle_done (v : Tree) : mSettle (Machine.done v) = Machine.done v := rfl

theorem mSettle_fork (a b x : Tree) (st : List Frame) :
    mSettle (Machine.run (Tree.fork a b) x st) = Machine.run (Tree.fork a b) x st := rfl

theorem mSettle_is_fork {m : Machine} {f x : Tree} {st : List Frame}
    (h : mSettle m = Machine.run f x st) : ∃ a b, f = Tree.fork a b := by
  cases m with
  | done _ => simp [mSettle] at h
  | run fm xm stm =>
    exact mSettleFuel_is_fork (stackWeight stm + 1) (Machine.run fm xm stm) f x st
      (fun _ _ _ h1 => by injection h1 with _ _ h2; subst h2; omega) h

theorem mSettle_idem (m : Machine) : mSettle (mSettle m) = mSettle m := by
  cases hs : mSettle m with
  | done v => rfl
  | run f x st =>
    obtain ⟨a, b, rfl⟩ := mSettle_is_fork hs
    exact mSettle_fork a b x st

theorem mSettle_leaf (x : Tree) (st : List Frame) :
    mSettle (Machine.run Tree.leaf x st) = mSettle (mDeliver (Tree.stem x) st) := by
  simp only [mSettle, mSettleFuel]
  cases hm : mDeliver (Tree.stem x) st with
  | done v => rw [mSettleFuel_done]
  | run f' x' st' =>
    have hw := mDeliver_weight_lt (Tree.stem x) st f' x' st' hm
    exact mSettleFuel_sufficient (stackWeight st' + 1) (stackWeight st) (Machine.run f' x' st')
      (fun _ _ _ h => by injection h with _ _ hst; subst hst; omega)
      (by omega)

theorem mSettle_stem (c x : Tree) (st : List Frame) :
    mSettle (Machine.run (Tree.stem c) x st) = mSettle (mDeliver (Tree.fork c x) st) := by
  simp only [mSettle, mSettleFuel]
  cases hm : mDeliver (Tree.fork c x) st with
  | done v => rw [mSettleFuel_done]
  | run f' x' st' =>
    have hw := mDeliver_weight_lt (Tree.fork c x) st f' x' st' hm
    exact mSettleFuel_sufficient (stackWeight st' + 1) (stackWeight st) (Machine.run f' x' st')
      (fun _ _ _ h => by injection h with _ _ hst; subst hst; omega)
      (by omega)

def mRule (f x : Tree) (st : List Frame) : Machine :=
  match f with
  | Tree.fork Tree.leaf b => mDeliver b st
  | Tree.fork (Tree.stem c) b =>
    match c with
    | Tree.fork Tree.leaf v =>
      match v with
      | Tree.fork Tree.leaf w => mDeliver w st
      | _ =>
        match b with
        | Tree.fork Tree.leaf u => Machine.run v u st
        | _                     => Machine.run b x (Frame.res v :: st)
    | _ => Machine.run c x (Frame.s b x :: st)
  | Tree.fork (Tree.fork l sfn) b =>
    match x with
    | Tree.leaf     => mDeliver l st
    | Tree.stem c   => Machine.run sfn c st
    | Tree.fork u v => Machine.run b u (Frame.to v :: st)
  | _ => Machine.run f x st

def mStep (m : Machine) : Machine :=
  match mSettle m with
  | Machine.done v     => Machine.done v
  | Machine.run f x st => mRule f x st

def mAdvance : Nat → Machine → Machine
  | 0,     m => m
  | n + 1, m => mAdvance n (mStep m)

theorem mStep_done (v : Tree) : mStep (Machine.done v) = Machine.done v := rfl

theorem mAdvance_done (n : Nat) (v : Tree) : mAdvance n (Machine.done v) = Machine.done v := by
  induction n with
  | zero => rfl
  | succ n ih => simp [mAdvance, mStep_done, ih]

theorem mAdvance_add (a b : Nat) (m : Machine) :
    mAdvance (a + b) m = mAdvance b (mAdvance a m) := by
  induction a generalizing m with
  | zero => simp [mAdvance]
  | succ a ih =>
    rw [Nat.succ_add]
    simp only [mAdvance]
    exact ih (mStep m)

def Reaches (m : Machine) (v : Tree) : Prop :=
  ∃ n, mAdvance n m = Machine.done v

def EvalsTo (f x v : Tree) : Prop :=
  Reaches (mStart f x) v

theorem reaches_done (v : Tree) : Reaches (Machine.done v) v := ⟨0, rfl⟩

theorem reaches_of_step {m : Machine} {v : Tree} (h : Reaches (mStep m) v) : Reaches m v := by
  obtain ⟨n, hn⟩ := h
  exact ⟨n + 1, hn⟩

theorem reaches_iff_step (m : Machine) (v : Tree) : Reaches m v ↔ Reaches (mStep m) v := by
  constructor
  · intro ⟨n, hn⟩
    cases n with
    | zero =>
      simp [mAdvance] at hn
      subst hn
      exact ⟨0, rfl⟩
    | succ n' => exact ⟨n', hn⟩
  · exact reaches_of_step

theorem reaches_of_settle (m : Machine) (v : Tree) : Reaches (mSettle m) v ↔ Reaches m v := by
  rw [reaches_iff_step (mSettle m), reaches_iff_step m]
  simp [mStep, mSettle_idem]

theorem mAdvance_det {m : Machine} {v1 v2 : Tree}
    (h1 : Reaches m v1) (h2 : Reaches m v2) : v1 = v2 := by
  obtain ⟨n1, hn1⟩ := h1
  obtain ⟨n2, hn2⟩ := h2
  have h1' : mAdvance (n1 + n2) m = Machine.done v1 := by
    rw [mAdvance_add, hn1, mAdvance_done]
  have h2' : mAdvance (n2 + n1) m = Machine.done v2 := by
    rw [mAdvance_add, hn2, mAdvance_done]
  rw [Nat.add_comm] at h2'
  rw [h1'] at h2'
  injection h2'

-- Stack-composition laws (`appendStack`)
def appendStack (extra : List Frame) : Machine → Machine
  | Machine.done v     => mDeliver v extra
  | Machine.run f x st => Machine.run f x (st ++ extra)

theorem mDeliver_append (v : Tree) (st extra : List Frame) :
    mDeliver v (st ++ extra) = appendStack extra (mDeliver v st) := by
  induction st generalizing v with
  | nil => simp [mDeliver, appendStack]
  | cons fr rest ih =>
    cases fr with
    | to arg => simp [mDeliver, appendStack]
    | res fn => simp [mDeliver, appendStack]
    | s b x =>
      simp only [List.cons_append]
      cases v with
      | fork a w =>
        cases a with
        | leaf => simpa [mDeliver] using ih w
        | _ =>
          cases b with
          | fork ba bu => cases ba <;> simp [mDeliver, appendStack]
          | _ => simp [mDeliver, appendStack]
      | _ =>
        cases b with
        | fork ba bu => cases ba <;> simp [mDeliver, appendStack]
        | _ => simp [mDeliver, appendStack]

theorem mSettle_append (m : Machine) (extra : List Frame) :
    mSettle (appendStack extra m) =
      match mSettle m with
      | Machine.done v     => mSettle (mDeliver v extra)
      | Machine.run f x st => Machine.run f x (st ++ extra) := by
  cases m with
  | done v => rfl
  | run f x st =>
    have hgo : ∀ k m0,
        (∀ ff xx ss, m0 = Machine.run ff xx ss → stackWeight ss < k) →
        mSettle (appendStack extra m0) =
          match mSettleFuel k m0 with
          | Machine.done v     => mSettle (mDeliver v extra)
          | Machine.run f' x' st' => Machine.run f' x' (st' ++ extra) := by
      intro k
      induction k with
      | zero =>
        intro m0 hlt
        cases m0 with
        | done v => rfl
        | run ff xx ss => exact absurd (hlt ff xx ss rfl) (Nat.not_lt_zero _)
      | succ k ih =>
        intro m0 hlt
        cases m0 with
        | done v => rfl
        | run ff xx ss =>
          cases ff with
          | fork a b =>
            simp [appendStack, mSettle_fork, mSettleFuel]
          | leaf =>
            simp only [appendStack, mSettle_leaf, mSettleFuel, mDeliver_append]
            apply ih
            intro f1 x1 s1 h1
            have := mDeliver_weight_lt (Tree.stem xx) ss f1 x1 s1 h1
            have := hlt Tree.leaf xx ss rfl
            omega
          | stem c =>
            simp only [appendStack, mSettle_stem, mSettleFuel, mDeliver_append]
            apply ih
            intro f1 x1 s1 h1
            have := mDeliver_weight_lt (Tree.fork c xx) ss f1 x1 s1 h1
            have := hlt (Tree.stem c) xx ss rfl
            omega
    exact hgo (stackWeight st + 1) (Machine.run f x st)
      (fun _ _ _ h1 => by injection h1 with _ _ h2; subst h2; omega)

theorem mRule_append (a b x : Tree) (st extra : List Frame) :
    mRule (Tree.fork a b) x (st ++ extra) = appendStack extra (mRule (Tree.fork a b) x st) := by
  cases a with
  | leaf => exact mDeliver_append b st extra
  | stem c =>
    simp only [mRule]
    cases c with
    | fork ca v =>
      cases ca with
      | leaf =>
        cases v with
        | fork va w =>
          cases va with
          | leaf => exact mDeliver_append w st extra
          | _ => cases b with | fork ba bu => cases ba <;> rfl | _ => rfl
        | _ => cases b with | fork ba bu => cases ba <;> rfl | _ => rfl
      | _ => rfl
    | _ => rfl
  | fork l sfn =>
    cases x with
    | leaf => exact mDeliver_append l st extra
    | stem c => rfl
    | fork u v => rfl

theorem reaches_append_iff (m : Machine) (extra : List Frame) (r : Tree) :
    Reaches (appendStack extra m) r ↔ ∃ v, Reaches m v ∧ Reaches (mDeliver v extra) r := by
  constructor
  · intro ⟨n, hn⟩
    induction n generalizing m with
    | zero =>
      simp only [mAdvance] at hn
      cases m with
      | done v => exact ⟨v, reaches_done v, ⟨0, hn⟩⟩
      | run f x st => simp [appendStack] at hn
    | succ n ih =>
      simp only [mAdvance] at hn
      have hset := mSettle_append m extra
      cases hs : mSettle m with
      | done v =>
        rw [hs] at hset
        simp only at hset
        refine ⟨v, (reaches_of_settle m v).mp (by rw [hs]; exact reaches_done v), ?_⟩
        rw [← reaches_of_settle (mDeliver v extra) r, ← hset, reaches_of_settle]
        exact ⟨n + 1, hn⟩
      | run f x st =>
        rw [hs] at hset
        obtain ⟨a, b, rfl⟩ := mSettle_is_fork hs
        have hstep_app : mStep (appendStack extra m) = appendStack extra (mStep m) := by
          simp only [mStep, hset, hs]
          exact mRule_append a b x st extra
        rw [hstep_app] at hn
        obtain ⟨v, hrm, hrd⟩ := ih (mStep m) hn
        exact ⟨v, reaches_of_step hrm, hrd⟩
  · intro ⟨v, ⟨n, hn⟩, hrd⟩
    induction n generalizing m with
    | zero =>
      simp only [mAdvance] at hn
      subst hn
      exact hrd
    | succ n ih =>
      simp only [mAdvance] at hn
      have hset := mSettle_append m extra
      cases hs : mSettle m with
      | done w =>
        rw [hs] at hset
        have hw : w = v := mAdvance_det
          ((reaches_of_settle m w).mp (by rw [hs]; exact reaches_done w))
          ⟨n + 1, hn⟩
        subst hw
        rw [← reaches_of_settle, hset, reaches_of_settle]
        exact hrd
      | run f x st =>
        rw [hs] at hset
        obtain ⟨a, b, rfl⟩ := mSettle_is_fork hs
        rw [reaches_iff_step]
        have hstep_app : mStep (appendStack extra m) = appendStack extra (mStep m) := by
          simp only [mStep, hset, hs]
          exact mRule_append a b x st extra
        rw [hstep_app]
        exact ih (mStep m) hn

theorem reaches_res_k_discard (tb tx w : Tree) (cs : List Frame) (r : Tree) :
    Reaches (Machine.run tb tx (Frame.res (Tree.fork Tree.leaf w) :: cs)) r →
    Reaches (mDeliver w cs) r := by
  intro h
  have h1 : Reaches (appendStack (Frame.res (Tree.fork Tree.leaf w) :: cs) (Machine.run tb tx [])) r := h
  obtain ⟨vbx, _, hdel⟩ := (reaches_append_iff _ _ _).mp h1
  simp only [mDeliver] at hdel
  rw [reaches_iff_step] at hdel
  simpa [mStep, mSettle_fork, mRule] using hdel

theorem reaches_res_b_k (u tx tv : Tree) (cs : List Frame) (r : Tree) :
    Reaches (Machine.run (Tree.fork Tree.leaf u) tx (Frame.res tv :: cs)) r →
    Reaches (Machine.run tv u cs) r := by
  intro h
  rw [reaches_iff_step] at h
  simpa [mStep, mSettle_fork, mRule, mDeliver] using h

theorem reaches_of_evalsTo (f x a : Tree) (cs : List Frame) (r : Tree)
    (he : EvalsTo f x a) (hd : Reaches (mDeliver a cs) r) :
    Reaches (Machine.run f x cs) r := by
  have h : Reaches (appendStack cs (mStart f x)) r :=
    (reaches_append_iff (mStart f x) cs r).mpr ⟨a, he, hd⟩
  exact h

-- ================================================================
-- 2. Cut Combinator `asComb` Concrete Runtime Identity
-- ================================================================

def combI : Tree := Tree.fork (Tree.stem (Tree.stem Tree.leaf)) Tree.leaf
def combPairSnd : Tree :=
  Tree.fork (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)) (Tree.fork Tree.leaf combI)
def asApply : Tree :=
  Tree.fork (Tree.stem (Tree.fork Tree.leaf (Tree.stem (Tree.stem combPairSnd)))) (Tree.stem Tree.leaf)
def asComb (T f : Tree) : Tree :=
  Tree.fork (Tree.stem asApply) (Tree.fork Tree.leaf (Tree.fork T f))

theorem asComb_evals_iff (T f x v : Tree) :
    EvalsTo (asComb T f) x v ↔ EvalsTo f x v := by
  unfold EvalsTo mStart
  have hstep1 : mStep (Machine.run (asComb T f) x []) =
      Machine.run asApply x [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x] := rfl
  have hstep2 : mStep (Machine.run asApply x [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) =
      Machine.run (Tree.stem Tree.leaf) x
        [Frame.res (Tree.stem (Tree.stem combPairSnd)), Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x] := rfl
  have hstep3 : mSettle (Machine.run (Tree.stem Tree.leaf) x
        [Frame.res (Tree.stem (Tree.stem combPairSnd)), Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) =
      Machine.run (Tree.fork (Tree.stem combPairSnd) (Tree.fork Tree.leaf x)) (Tree.fork T f) [] := by
    rw [mSettle_stem]
    change mSettle (Machine.run (Tree.stem (Tree.stem combPairSnd)) (Tree.fork Tree.leaf x)
      [Frame.s (Tree.fork Tree.leaf (Tree.fork T f)) x]) = _
    rw [mSettle_stem]
    change mSettle (Machine.run (Tree.fork (Tree.stem combPairSnd) (Tree.fork Tree.leaf x)) (Tree.fork T f) []) = _
    exact mSettle_fork _ _ _ _
  have hstep4 : mStep (Machine.run (Tree.fork (Tree.stem combPairSnd) (Tree.fork Tree.leaf x)) (Tree.fork T f) []) =
      Machine.run combPairSnd (Tree.fork T f) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  have hstep5 : mStep (Machine.run combPairSnd (Tree.fork T f) [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)]) =
      Machine.run (Tree.fork Tree.leaf combI) T [Frame.to f, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  have hstep6 : mStep (Machine.run (Tree.fork Tree.leaf combI) T [Frame.to f, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)]) =
      Machine.run combI f [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  have hstep7 : mStep (Machine.run combI f [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)]) =
      Machine.run (Tree.stem Tree.leaf) f [Frame.s Tree.leaf f, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)] := rfl
  have hstep8 : mSettle (Machine.run (Tree.stem Tree.leaf) f [Frame.s Tree.leaf f, Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)]) =
      mSettle (mDeliver f [Frame.s (Tree.fork Tree.leaf x) (Tree.fork T f)]) := by
    rw [mSettle_stem]
    rfl
  rw [reaches_iff_step, hstep1, reaches_iff_step, hstep2, ← reaches_of_settle, hstep3,
      reaches_iff_step, hstep4, reaches_iff_step, hstep5, reaches_iff_step, hstep6,
      reaches_iff_step, hstep7, ← reaches_of_settle, hstep8, reaches_of_settle]
  cases f with
  | leaf => simp [mDeliver]
  | stem c => simp [mDeliver]
  | fork a b =>
    cases a with
    | leaf =>
      simp only [mDeliver]
      rw [reaches_iff_step (Machine.run (Tree.fork Tree.leaf b) x [])]
      simp [mStep, mSettle_fork, mRule, mDeliver]
    | stem c => simp [mDeliver]
    | fork l s => simp [mDeliver]

-- ================================================================
-- 3. Boxed Symbolic Values (`Val`), Unforgeability & Grounding Homomorphism
-- ================================================================

inductive Val : Type where
  | conc  : Tree → Val
  | stemV : Val → Val
  | forkV : Val → Val → Val
  | sym   : Nat → Val
  | call  : Val → Val → Val
  deriving DecidableEq, Repr

def isConc : Val → Bool
  | Val.conc _ => true
  | _          => false

def isSym : Val → Bool
  | Val.sym _    => true
  | Val.call _ _ => true
  | _            => false

def vStem : Val → Val
  | Val.conc c => Val.conc (Tree.stem c)
  | c          => Val.stemV c

def vFork : Val → Val → Val
  | Val.conc l, Val.conc r => Val.conc (Tree.fork l r)
  | l,          r          => Val.forkV l r

def vIsLeaf : Val → Bool
  | Val.conc Tree.leaf => true
  | _                  => false

def vIsStem : Val → Bool
  | Val.conc (Tree.stem _) => true
  | Val.stemV _            => true
  | _                      => false

def vIsFork : Val → Bool
  | Val.conc (Tree.fork _ _) => true
  | Val.forkV _ _            => true
  | _                        => false

def vChild : Val → Val
  | Val.conc (Tree.stem c) => Val.conc c
  | Val.stemV c            => c
  | v                      => v

def vFst : Val → Val
  | Val.conc (Tree.fork l _) => Val.conc l
  | Val.forkV l _            => l
  | v                        => v

def vSnd : Val → Val
  | Val.conc (Tree.fork _ r) => Val.conc r
  | Val.forkV _ r            => r
  | v                        => v

def vKShaped : Val → Bool
  | Val.conc (Tree.fork Tree.leaf _) => true
  | Val.forkV (Val.conc Tree.leaf) _ => true
  | _                                => false

def valToRaw : Val → Tree
  | Val.conc x => x
  | _          => Tree.leaf

-- Unforgeability: combinator constructors never fabricate symbolic handles
theorem conc_not_sym (x : Tree) : isSym (Val.conc x) = false := rfl
theorem vStem_not_sym (c : Val) : isSym (vStem c) = false := by cases c <;> rfl
theorem vFork_not_sym (l r : Val) : isSym (vFork l r) = false := by cases l <;> cases r <;> rfl

-- Embedding / Homomorphism laws on `Val.conc`
theorem valToRaw_conc (x : Tree) : valToRaw (Val.conc x) = x := rfl
theorem vStem_conc (c : Tree) : vStem (Val.conc c) = Val.conc (Tree.stem c) := rfl
theorem vFork_conc (l r : Tree) : vFork (Val.conc l) (Val.conc r) = Val.conc (Tree.fork l r) := rfl
theorem vIsLeaf_conc (x : Tree) : vIsLeaf (Val.conc x) = isLeaf x := by cases x <;> rfl
theorem vIsStem_conc (x : Tree) : vIsStem (Val.conc x) = isStem x := by cases x <;> rfl
theorem vIsFork_conc (x : Tree) : vIsFork (Val.conc x) = isFork x := by cases x <;> rfl
theorem vKShaped_conc (x : Tree) : vKShaped (Val.conc x) = kShaped x := by
  cases x with
  | fork a b => cases a <;> rfl
  | _ => rfl

-- Grounding relation `Grounds ρ v t`: concrete tree `t` realizes symbolic `v` under valuation `ρ`
inductive Grounds (ρ : Nat → Tree) : Val → Tree → Prop where
  | conc  (x : Tree) : Grounds ρ (Val.conc x) x
  | stemV {c : Val} {tc : Tree} : Grounds ρ c tc → Grounds ρ (Val.stemV c) (Tree.stem tc)
  | forkV {l r : Val} {tl tr : Tree} :
      Grounds ρ l tl → Grounds ρ r tr → Grounds ρ (Val.forkV l r) (Tree.fork tl tr)
  | sym   (u : Nat) : Grounds ρ (Val.sym u) (ρ u)
  | call  {f x : Val} {tf tx tv : Tree} :
      Grounds ρ f tf → Grounds ρ x tx → EvalsTo tf tx tv → Grounds ρ (Val.call f x) tv

theorem grounds_vStem {ρ : Nat → Tree} {c : Val} {tc : Tree}
    (h : Grounds ρ c tc) : Grounds ρ (vStem c) (Tree.stem tc) := by
  cases h with
  | conc => exact Grounds.conc (Tree.stem tc)
  | stemV h1 => exact Grounds.stemV (Grounds.stemV h1)
  | forkV h1 h2 => exact Grounds.stemV (Grounds.forkV h1 h2)
  | sym u => exact Grounds.stemV (Grounds.sym u)
  | call hf hx he => exact Grounds.stemV (Grounds.call hf hx he)

theorem grounds_vFork {ρ : Nat → Tree} {l r : Val} {tl tr : Tree}
    (hl : Grounds ρ l tl) (hr : Grounds ρ r tr) :
    Grounds ρ (vFork l r) (Tree.fork tl tr) := by
  cases hl with
  | conc =>
    cases hr with
    | conc => exact Grounds.conc (Tree.fork tl tr)
    | stemV h1 => exact Grounds.forkV (Grounds.conc tl) (Grounds.stemV h1)
    | forkV h1 h2 => exact Grounds.forkV (Grounds.conc tl) (Grounds.forkV h1 h2)
    | sym u => exact Grounds.forkV (Grounds.conc tl) (Grounds.sym u)
    | call hf hx he => exact Grounds.forkV (Grounds.conc tl) (Grounds.call hf hx he)
  | stemV h1 => exact Grounds.forkV (Grounds.stemV h1) hr
  | forkV h1 h2 => exact Grounds.forkV (Grounds.forkV h1 h2) hr
  | sym u => exact Grounds.forkV (Grounds.sym u) hr
  | call hf hx he => exact Grounds.forkV (Grounds.call hf hx he) hr

theorem grounds_det {ρ : Nat → Tree} {v : Val} {t1 t2 : Tree}
    (h1 : Grounds ρ v t1) (h2 : Grounds ρ v t2) : t1 = t2 := by
  induction h1 generalizing t2 with
  | conc => cases h2; rfl
  | stemV hc ih => cases h2 with | stemV hc2 => rw [ih hc2]
  | forkV hl hr ihl ihr => cases h2 with | forkV hl2 hr2 => rw [ihl hl2, ihr hr2]
  | sym u => cases h2; rfl
  | call hf hx he ihf ihx =>
    cases h2 with
    | call hf2 hx2 he2 =>
      rw [ihf hf2, ihx hx2] at he
      exact mAdvance_det he he2

theorem grounds_vKShaped_true {ρ : Nat → Tree} {v : Val} {t : Tree}
    (h : Grounds ρ v t) (hk : vKShaped v = true) :
    ∃ w, t = Tree.fork Tree.leaf w ∧ Grounds ρ (vSnd v) w := by
  cases h with
  | conc =>
    cases t with
    | fork a b =>
      cases a with
      | leaf => exact ⟨b, rfl, Grounds.conc b⟩
      | _ => simp [vKShaped] at hk
    | _ => simp [vKShaped] at hk
  | @forkV l' r' tl' tr' hl hr =>
    cases hl with
    | conc =>
      cases tl' with
      | leaf => exact ⟨tr', rfl, hr⟩
      | _ => simp [vKShaped] at hk
    | _ => simp [vKShaped] at hk
  | _ => simp [vKShaped] at hk

-- ================================================================
-- 4. Structural Subterm & Lexicographic Well-Foundedness (`with_rec`)
-- ================================================================

def treeSize : Tree → Nat
  | Tree.leaf     => 1
  | Tree.stem c   => 1 + treeSize c
  | Tree.fork l r => 1 + treeSize l + treeSize r

def isSubterm (needle : Tree) : Tree → Bool
  | Tree.leaf     => needle == Tree.leaf
  | Tree.stem c   => (needle == Tree.stem c) || isSubterm needle c
  | Tree.fork l r => (needle == Tree.fork l r) || isSubterm needle l || isSubterm needle r

def strictSubterm (needle : Tree) : Tree → Bool
  | Tree.leaf     => false
  | Tree.stem c   => isSubterm needle c
  | Tree.fork l r => isSubterm needle l || isSubterm needle r

theorem isSubterm_size_le (a b : Tree) (h : isSubterm a b = true) :
    treeSize a ≤ treeSize b := by
  induction b with
  | leaf =>
    simp only [isSubterm, beq_iff_eq] at h
    subst h; exact Nat.le_refl _
  | stem c ih =>
    simp only [isSubterm, Bool.or_eq_true, beq_iff_eq] at h
    cases h with
    | inl heq => subst heq; exact Nat.le_refl _
    | inr hsub => have hc := ih hsub; simp [treeSize]; omega
  | fork l r ihl ihr =>
    simp only [isSubterm, Bool.or_eq_true, beq_iff_eq] at h
    rcases h with (heq | hl) | hr
    · subst heq; exact Nat.le_refl _
    · have := ihl hl; simp [treeSize]; omega
    · have := ihr hr; simp [treeSize]; omega

theorem strictSubterm_size_lt (a b : Tree) (h : strictSubterm a b = true) :
    treeSize a < treeSize b := by
  cases b with
  | leaf => simp [strictSubterm] at h
  | stem c =>
    have hc := isSubterm_size_le a c h
    simp [treeSize]; omega
  | fork l r =>
    simp only [strictSubterm, Bool.or_eq_true] at h
    cases h with
    | inl hl => have := isSubterm_size_le a l hl; simp [treeSize]; omega
    | inr hr => have := isSubterm_size_le a r hr; simp [treeSize]; omega

def StrictSubRel (a b : Tree) : Prop := strictSubterm a b = true

theorem strictSubterm_wf : WellFounded StrictSubRel :=
  Subrelation.wf (fun h => strictSubterm_size_lt _ _ h) (InvImage.wf treeSize Nat.lt_wfRel.wf)

def lexLt : List Tree → List Tree → Bool
  | [],      _       => false
  | _,       []      => false
  | x :: xs, y :: ys =>
    if strictSubterm x y then true
    else if x == y then lexLt xs ys
    else false

def LexRelK (k : Nat) (xs ys : List Tree) : Prop :=
  xs.length = k ∧ ys.length = k ∧ lexLt xs ys = true

theorem lexLt_wf (k : Nat) : WellFounded (LexRelK k) := by
  induction k with
  | zero =>
    refine ⟨fun xs => Acc.intro xs fun ys h => ?_⟩
    obtain ⟨h1, h2, hlt⟩ := h
    cases ys <;> cases xs <;> simp [lexLt] at hlt h1 h2
  | succ k ih =>
    have hacc_cons : ∀ y ys, ys.length = k → Acc (LexRelK (k + 1)) (y :: ys) := by
      intro y
      refine WellFounded.induction (C := fun y => ∀ ys, ys.length = k → Acc (LexRelK (k + 1)) (y :: ys)) strictSubterm_wf y ?_
      intro y ihy ys hys
      have hys_acc : Acc (LexRelK k) ys := ih.apply ys
      induction hys_acc with
      | intro ys _ ihys =>
        refine Acc.intro (y :: ys) ?_
        intro zs hzs
        obtain ⟨hzlen, _, hlt⟩ := hzs
        cases zs with
        | nil => simp at hzlen
        | cons z zs' =>
          have hzs'_len : zs'.length = k := by simp at hzlen; exact hzlen
          simp only [lexLt] at hlt
          split at hlt
          · rename_i hsub
            exact ihy z hsub zs' hzs'_len
          · split at hlt
            · rename_i heq
              have hz_eq : z = y := beq_iff_eq.mp heq
              subst hz_eq
              exact ihys zs' ⟨hzs'_len, hys, hlt⟩ hzs'_len
            · simp at hlt
    refine ⟨fun xs => ?_⟩
    cases xs with
    | nil =>
      refine Acc.intro [] fun ys h => ?_
      obtain ⟨_, hlen, _⟩ := h
      simp at hlen
    | cons x xs' =>
      by_cases hlen : xs'.length = k
      · exact hacc_cons x xs' hlen
      · refine Acc.intro (x :: xs') fun ys h => ?_
        obtain ⟨_, hlen2, _⟩ := h
        simp at hlen2
        exact absurd hlen2 hlen

def LexRelRtlK (k : Nat) (xs ys : List Tree) : Prop :=
  xs.length = k ∧ ys.length = k ∧ lexLt xs.reverse ys.reverse = true

theorem lexLt_rtl_wf (k : Nat) : WellFounded (LexRelRtlK k) := by
  refine Subrelation.wf ?_ (InvImage.wf List.reverse (lexLt_wf k))
  intro xs ys ⟨h1, h2, hlt⟩
  exact ⟨by simpa using h1, by simpa using h2, hlt⟩

-- ================================================================
-- 5. Case Derivation Covering Soundness (`derive_cases` / `with_data`)
-- ================================================================

inductive Pat : Type where
  | leaf : Pat
  | stem : Pat → Pat
  | fork : Pat → Pat → Pat
  | hole : Nat → Pat
  deriving DecidableEq, Repr

def instPat (σ : Nat → Tree) : Pat → Tree
  | Pat.leaf     => Tree.leaf
  | Pat.stem c   => Tree.stem (instPat σ c)
  | Pat.fork l r => Tree.fork (instPat σ l) (instPat σ r)
  | Pat.hole u   => σ u

def substPat (u : Nat) (rep : Pat) : Pat → Pat
  | Pat.leaf     => Pat.leaf
  | Pat.stem c   => Pat.stem (substPat u rep c)
  | Pat.fork l r => Pat.fork (substPat u rep l) (substPat u rep r)
  | Pat.hole w   => if w == u then rep else Pat.hole w

def patOccurs (u : Nat) : Pat → Bool
  | Pat.leaf     => false
  | Pat.stem c   => patOccurs u c
  | Pat.fork l r => patOccurs u l || patOccurs u r
  | Pat.hole w   => w == u

theorem instPat_subst (σ : Nat → Tree) (u : Nat) (rep : Pat) (p : Pat) :
    instPat σ (substPat u rep p) =
      instPat (fun w => if w == u then instPat σ rep else σ w) p := by
  induction p with
  | leaf => rfl
  | stem c ih => simp [substPat, instPat, ih]
  | fork l r ihl ihr => simp [substPat, instPat, ihl, ihr]
  | hole w =>
    simp only [substPat]
    split
    · rename_i heq; simp [instPat, heq]
    · rename_i hne; simp [instPat, hne]

theorem instPat_agree (σ1 σ2 : Nat → Tree) (p : Pat)
    (h : ∀ w, patOccurs w p = true → σ1 w = σ2 w) :
    instPat σ1 p = instPat σ2 p := by
  induction p with
  | leaf => rfl
  | stem c ih =>
    simp only [instPat]
    rw [ih (fun w hw => h w hw)]
  | fork l r ihl ihr =>
    simp only [instPat]
    rw [ihl (fun w hw => h w (by simp [patOccurs, hw])),
        ihr (fun w hw => h w (by simp [patOccurs, hw]))]
  | hole w =>
    exact h w (by simp [patOccurs])

structure CaseBranch where
  shape  : Pat
  obligs : List ((Tree → Prop) × Nat)

def BranchSat (br : CaseBranch) (t : Tree) : Prop :=
  ∃ σ, instPat σ br.shape = t ∧ ∀ ob ∈ br.obligs, ob.1 (σ ob.2)

def Covers (P : Tree → Prop) (cs : List CaseBranch) : Prop :=
  ∀ t, P t → ∃ br ∈ cs, BranchSat br t

def splitBranch (u u_s u_l u_r : Nat) (br : CaseBranch) : List CaseBranch :=
  [ { shape := substPat u Pat.leaf br.shape, obligs := br.obligs }
  , { shape := substPat u (Pat.stem (Pat.hole u_s)) br.shape, obligs := br.obligs }
  , { shape := substPat u (Pat.fork (Pat.hole u_l) (Pat.hole u_r)) br.shape, obligs := br.obligs } ]

theorem split_branch_covers (u u_s u_l u_r : Nat) (br : CaseBranch) (t : Tree)
    (hfresh_s : patOccurs u_s br.shape = false ∧ ∀ ob ∈ br.obligs, ob.2 ≠ u_s)
    (hfresh_l : patOccurs u_l br.shape = false ∧ ∀ ob ∈ br.obligs, ob.2 ≠ u_l)
    (hfresh_r : patOccurs u_r br.shape = false ∧ ∀ ob ∈ br.obligs, ob.2 ≠ u_r)
    (hne_lr : u_l ≠ u_r)
    (hsat : BranchSat br t) :
    ∃ br' ∈ splitBranch u u_s u_l u_r br, BranchSat br' t := by
  obtain ⟨σ, hsh, hobs⟩ := hsat
  cases hu : σ u with
  | leaf =>
    refine ⟨{ shape := substPat u Pat.leaf br.shape, obligs := br.obligs }, by simp [splitBranch], σ, ?_, hobs⟩
    rw [instPat_subst, ← hsh]
    apply instPat_agree
    intro w _
    by_cases hw : w = u
    · subst hw; simp [instPat, hu]
    · simp [beq_false_of_ne hw]
  | stem c =>
    let σ' : Nat → Tree := fun w => if w == u_s then c else σ w
    refine ⟨{ shape := substPat u (Pat.stem (Pat.hole u_s)) br.shape, obligs := br.obligs },
            by simp [splitBranch], σ', ?_, ?_⟩
    · rw [instPat_subst, ← hsh]
      apply instPat_agree
      intro w hw
      by_cases hwu : w = u
      · subst hwu; simp [σ', instPat, hu]
      · have hws : w ≠ u_s := by intro heq; subst heq; rw [hfresh_s.1] at hw; simp at hw
        simp [σ', hwu, hws]
    · intro ob hob
      have hne : ob.2 ≠ u_s := hfresh_s.2 ob hob
      change ob.1 (if ob.2 == u_s then c else σ ob.2)
      rw [beq_false_of_ne hne]
      exact hobs ob hob
  | fork l r =>
    let σ' : Nat → Tree := fun w => if w == u_l then l else if w == u_r then r else σ w
    refine ⟨{ shape := substPat u (Pat.fork (Pat.hole u_l) (Pat.hole u_r)) br.shape, obligs := br.obligs },
            by simp [splitBranch], σ', ?_, ?_⟩
    · rw [instPat_subst, ← hsh]
      apply instPat_agree
      intro w hw
      by_cases hwu : w = u
      · subst hwu
        simp [σ', instPat, hu, hne_lr.symm]
      · have hwl : w ≠ u_l := by intro heq; subst heq; rw [hfresh_l.1] at hw; simp at hw
        have hwr : w ≠ u_r := by intro heq; subst heq; rw [hfresh_r.1] at hw; simp at hw
        simp [σ', hwu, hwl, hwr]
    · intro ob hob
      have hnel : ob.2 ≠ u_l := hfresh_l.2 ob hob
      have hner : ob.2 ≠ u_r := hfresh_r.2 ob hob
      change ob.1 (if ob.2 == u_l then l else if ob.2 == u_r then r else σ ob.2)
      rw [beq_false_of_ne hnel, beq_false_of_ne hner]
      exact hobs ob hob

theorem prune_preserves_covers (P : Tree → Prop) (br : CaseBranch) (cs : List CaseBranch)
    (hcov : Covers P (br :: cs))
    (himp : ∀ t, BranchSat br t → ¬ P t) :
    Covers P cs := by
  intro t ht
  obtain ⟨b, hb, hsat⟩ := hcov t ht
  simp only [List.mem_cons] at hb
  cases hb with
  | inl heq => subst heq; exact absurd ht (himp t hsat)
  | inr hmem => exact ⟨b, hmem, hsat⟩

-- Concrete coverings matching Disp's `Unit`, `Bool`, `Nat`, `List(A)`
def IsUnit (t : Tree) : Prop := t = Tree.leaf
def IsBool (t : Tree) : Prop := t = Tree.leaf ∨ t = Tree.stem Tree.leaf

inductive IsNat : Tree → Prop where
  | zero : IsNat Tree.leaf
  | succ {n : Tree} : IsNat n → IsNat (Tree.fork Tree.leaf n)

inductive IsList (A : Tree → Prop) : Tree → Prop where
  | nil : IsList A Tree.leaf
  | cons {hd tl : Tree} : A hd → IsList A tl → IsList A (Tree.fork hd tl)

theorem covers_unit : Covers IsUnit [{ shape := Pat.leaf, obligs := [] }] := by
  intro t ht; subst ht
  exact ⟨{ shape := Pat.leaf, obligs := [] }, by simp, fun _ => Tree.leaf, rfl, by simp⟩

theorem covers_bool :
    Covers IsBool [{ shape := Pat.leaf, obligs := [] },
                   { shape := Pat.stem Pat.leaf, obligs := [] }] := by
  intro t ht
  cases ht with
  | inl h =>
    subst h
    refine ⟨{ shape := Pat.leaf, obligs := [] }, by simp, fun _ => Tree.leaf, rfl, ?_⟩
    intro ob hob; simp at hob
  | inr h =>
    subst h
    refine ⟨{ shape := Pat.stem Pat.leaf, obligs := [] }, by simp, fun _ => Tree.leaf, rfl, ?_⟩
    intro ob hob; simp at hob

theorem covers_nat :
    Covers IsNat [{ shape := Pat.leaf, obligs := [] },
                  { shape := Pat.fork Pat.leaf (Pat.hole 0), obligs := [(IsNat, 0)] }] := by
  intro t ht
  cases ht with
  | zero =>
    refine ⟨{ shape := Pat.leaf, obligs := [] }, by simp, fun _ => Tree.leaf, rfl, ?_⟩
    intro ob hob; simp at hob
  | succ hn =>
    rename_i n
    refine ⟨{ shape := Pat.fork Pat.leaf (Pat.hole 0), obligs := [(IsNat, 0)] }, by simp, fun _ => n, rfl, ?_⟩
    intro ob hob
    simp only [List.mem_singleton] at hob
    subst hob; exact hn

theorem covers_list (A : Tree → Prop) :
    Covers (IsList A) [{ shape := Pat.leaf, obligs := [] },
                       { shape := Pat.fork (Pat.hole 0) (Pat.hole 1),
                         obligs := [(A, 0), (IsList A, 1)] }] := by
  intro t ht
  cases ht with
  | nil =>
    refine ⟨{ shape := Pat.leaf, obligs := [] }, by simp, fun _ => Tree.leaf, rfl, ?_⟩
    intro ob hob; simp at hob
  | cons hhd htl =>
    rename_i hd tl
    refine ⟨{ shape := Pat.fork (Pat.hole 0) (Pat.hole 1), obligs := [(A, 0), (IsList A, 1)] },
            by simp, fun i => if i == 0 then hd else tl, by simp [instPat], ?_⟩
    intro ob hob
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hob
    cases hob with
    | inl h => subst h; exact hhd
    | inr h => subst h; exact htl

-- ================================================================
-- 6. Layered Evaluator (`Eval`), `runEv`, Fuel-Indexed `SoundEval` & Evaluator-Map Validity
-- ================================================================

inductive VFrame : Type where
  | to  : Val → VFrame
  | res : Val → VFrame
  | s   : Val → Val → VFrame
  deriving DecidableEq, Repr

inductive VMachine : Type where
  | done : Val → VMachine
  | run  : Val → Val → List VFrame → VMachine
  deriving DecidableEq, Repr

inductive GroundsFrame (ρ : Nat → Tree) : VFrame → Frame → Prop where
  | to  {a : Val} {ta : Tree} : Grounds ρ a ta → GroundsFrame ρ (VFrame.to a) (Frame.to ta)
  | res {f : Val} {tf : Tree} : Grounds ρ f tf → GroundsFrame ρ (VFrame.res f) (Frame.res tf)
  | s   {b x : Val} {tb tx : Tree} :
      Grounds ρ b tb → Grounds ρ x tx → GroundsFrame ρ (VFrame.s b x) (Frame.s tb tx)

inductive GroundsStack (ρ : Nat → Tree) : List VFrame → List Frame → Prop where
  | nil : GroundsStack ρ [] []
  | cons {vf : VFrame} {cf : Frame} {vs : List VFrame} {cs : List Frame} :
      GroundsFrame ρ vf cf → GroundsStack ρ vs cs → GroundsStack ρ (vf :: vs) (cf :: cs)

inductive GroundsMachine (ρ : Nat → Tree) : VMachine → Machine → Prop where
  | done {v : Val} {tv : Tree} :
      Grounds ρ v tv → GroundsMachine ρ (VMachine.done v) (Machine.done tv)
  | run  {f x : Val} {tf tx : Tree} {vs : List VFrame} {cs : List Frame} :
      Grounds ρ f tf → Grounds ρ x tx → GroundsStack ρ vs cs →
      GroundsMachine ρ (VMachine.run f x vs) (Machine.run tf tx cs)

inductive Res : Type where
  | yes   : Res
  | fail  : Res
  | fault : Res
  deriving DecidableEq, Repr

def andThen (r1 r2 : Res) : Res :=
  match r1 with
  | Res.yes => r2
  | _       => r1

theorem andThen_yes_iff (r1 r2 : Res) : andThen r1 r2 = Res.yes ↔ r1 = Res.yes ∧ r2 = Res.yes := by
  cases r1 <;> simp [andThen]

def eachBranch {α : Type} (xs : List α) (f : α → Res) : Res :=
  match xs with
  | []      => Res.yes
  | x :: xs => andThen (f x) (eachBranch xs f)

theorem eachBranch_yes {α : Type} {xs : List α} {f : α → Res}
    (h : eachBranch xs f = Res.yes) : ∀ x ∈ xs, f x = Res.yes := by
  induction xs with
  | nil => intro x hx; simp at hx
  | cons a rest ih =>
    simp only [eachBranch, andThen_yes_iff] at h
    intro x hx
    simp only [List.mem_cons] at hx
    cases hx with
    | inl heq => subst heq; exact h.1
    | inr hmem => exact ih h.2 x hmem

def patToVal (offset : Nat) : Pat → Val
  | Pat.leaf     => Val.conc Tree.leaf
  | Pat.stem c   => vStem (patToVal offset c)
  | Pat.fork l r => vFork (patToVal offset l) (patToVal offset r)
  | Pat.hole w   => Val.sym (offset + w)

theorem grounds_patToVal (ρ : Nat → Tree) (offset : Nat) (p : Pat) :
    Grounds ρ (patToVal offset p) (instPat (fun w => ρ (offset + w)) p) := by
  induction p with
  | leaf => exact Grounds.conc Tree.leaf
  | stem c ih => exact grounds_vStem ih
  | fork l r ihl ihr => exact grounds_vFork ihl ihr
  | hole w => exact Grounds.sym (offset + w)

-- Semantic assumption layers forming `Eval` (each Disp `with_*` pushes a layer)
inductive Layer : Type where
  | subst    (u : Nat) (val : Val)
  | eqAssm   (a b : Val)
  | fact     (f x ans : Val)
  | treeSym  (u : Nat)
  | dataSym  (P : Tree → Prop) (cs : List CaseBranch) (u : Nat)
  | abstract (u : Nat)
  | quotSym  (norm : Tree) (u : Nat)
  | cutAs    (f : Tree) (A B : Tree → Prop)

abbrev Eval := List Layer
abbrev EvalMap := Eval → Eval

def E_base : Eval := []
def withSubst    (u : Nat) (val : Val) : EvalMap := fun E => Layer.subst u val :: E
def withEq       (a b : Val) : EvalMap := fun E => Layer.eqAssm a b :: E
def withFact     (f x ans : Val) : EvalMap := fun E => Layer.fact f x ans :: E
def withTreeSym  (u : Nat) : EvalMap := fun E => Layer.treeSym u :: E
def withData     (P : Tree → Prop) (cs : List CaseBranch) (u : Nat) : EvalMap :=
  fun E => Layer.dataSym P cs u :: E
def withAbstract (u : Nat) : EvalMap := fun E => Layer.abstract u :: E
def withQuotSym  (norm : Tree) (u : Nat) : EvalMap := fun E => Layer.quotSym norm u :: E
def withAs       (f : Tree) (A B : Tree → Prop) : EvalMap := fun E => Layer.cutAs f A B :: E

-- Freshness bound: every symbol id referenced by a value / frame / machine / layer is `< next`
def valLt (n : Nat) : Val → Prop
  | Val.conc _    => True
  | Val.stemV c   => valLt n c
  | Val.forkV l r => valLt n l ∧ valLt n r
  | Val.sym u     => u < n
  | Val.call f x  => valLt n f ∧ valLt n x

def frameLt (n : Nat) : VFrame → Prop
  | VFrame.to a  => valLt n a
  | VFrame.res f => valLt n f
  | VFrame.s b x => valLt n b ∧ valLt n x

def stackLt (n : Nat) (st : List VFrame) : Prop :=
  ∀ fr ∈ st, frameLt n fr

def machineLt (n : Nat) : VMachine → Prop
  | VMachine.done v      => valLt n v
  | VMachine.run f x st  => valLt n f ∧ valLt n x ∧ stackLt n st

def layerLt (n : Nat) : Layer → Prop
  | Layer.subst u val     => u < n ∧ valLt n val
  | Layer.eqAssm a b      => valLt n a ∧ valLt n b
  | Layer.fact f x ans    => valLt n f ∧ valLt n x ∧ valLt n ans
  | Layer.treeSym u       => u < n
  | Layer.dataSym _ _ u   => u < n
  | Layer.abstract u      => u < n
  | Layer.quotSym _ u     => u < n
  | Layer.cutAs _ _ _     => True

def evalLt (n : Nat) (E : Eval) : Prop := ∀ l ∈ E, layerLt n l

theorem valLt_mono {m n : Nat} {v : Val} (h : m ≤ n) (hv : valLt m v) : valLt n v := by
  induction v with
  | conc _ => trivial
  | stemV c ih => exact ih hv
  | forkV l r ihl ihr => exact ⟨ihl hv.1, ihr hv.2⟩
  | sym u => exact Nat.lt_of_lt_of_le hv h
  | call f x ihf ihx => exact ⟨ihf hv.1, ihx hv.2⟩

theorem grounds_agree_below {ρ1 ρ2 : Nat → Tree} {n : Nat} {v : Val} {t : Tree}
    (hag : ∀ i, i < n → ρ1 i = ρ2 i) (hlt : valLt n v) (hg : Grounds ρ1 v t) :
    Grounds ρ2 v t := by
  induction hg with
  | conc x => exact Grounds.conc x
  | stemV hc ih => exact Grounds.stemV (ih hlt)
  | forkV hl hr ihl ihr => exact Grounds.forkV (ihl hlt.1) (ihr hlt.2)
  | sym u =>
    rw [hag u hlt]
    exact Grounds.sym u
  | call hf hx he ihf ihx => exact Grounds.call (ihf hlt.1) (ihx hlt.2) he

theorem groundsStack_agree_below {ρ1 ρ2 : Nat → Tree} {n : Nat} {vs : List VFrame} {cs : List Frame}
    (hag : ∀ i, i < n → ρ1 i = ρ2 i) (hlt : stackLt n vs) (hg : GroundsStack ρ1 vs cs) :
    GroundsStack ρ2 vs cs := by
  induction hg with
  | nil => exact GroundsStack.nil
  | cons hf hrest ih =>
    have hf_lt : frameLt n _ := hlt _ List.mem_cons_self
    have hrest_lt : stackLt n _ := fun z hz => hlt z (List.mem_cons_of_mem _ hz)
    refine GroundsStack.cons ?_ (ih hrest_lt)
    cases hf with
    | to ha => exact GroundsFrame.to (grounds_agree_below hag hf_lt ha)
    | res hfn => exact GroundsFrame.res (grounds_agree_below hag hf_lt hfn)
    | s hb hx => exact GroundsFrame.s (grounds_agree_below hag hf_lt.1 hb) (grounds_agree_below hag hf_lt.2 hx)

def LayerSat (ρ : Nat → Tree) : Layer → Prop
  | Layer.subst u val    => Grounds ρ val (ρ u)
  | Layer.eqAssm a b     => ∃ t, Grounds ρ a t ∧ Grounds ρ b t
  | Layer.fact f x a     => ∃ tf tx ta, Grounds ρ f tf ∧ Grounds ρ x tx ∧ Grounds ρ a ta ∧ EvalsTo tf tx ta
  | Layer.treeSym _      => True
  | Layer.dataSym P cs u => P (ρ u) ∧ Covers P cs
  | Layer.abstract _     => True
  | Layer.quotSym _ _    => True
  | Layer.cutAs f A B    => ∀ x, A x → ∃ y, EvalsTo f x y ∧ B y

def EnvSat (ρ : Nat → Tree) (E : Eval) : Prop :=
  ∀ l ∈ E, LayerSat ρ l

theorem envSat_base (ρ : Nat → Tree) : EnvSat ρ E_base := by
  intro l hl; simp [E_base] at hl

theorem envSat_cons {ρ : Nat → Tree} {l : Layer} {E : Eval}
    (hl : LayerSat ρ l) (hE : EnvSat ρ E) : EnvSat ρ (l :: E) := by
  intro x hx
  simp only [List.mem_cons] at hx
  cases hx with
  | inl h => subst h; exact hl
  | inr h => exact hE x h

theorem envSat_agree_below {ρ1 ρ2 : Nat → Tree} {n : Nat} {E : Eval}
    (hag : ∀ i, i < n → ρ1 i = ρ2 i) (hlt : evalLt n E) (hsat : EnvSat ρ1 E) :
    EnvSat ρ2 E := by
  intro l hl
  have hll := hlt l hl
  have hls := hsat l hl
  cases l with
  | subst u val =>
    simp only [LayerSat] at hls ⊢
    rw [← hag u hll.1]
    exact grounds_agree_below hag hll.2 hls
  | eqAssm a b =>
    obtain ⟨t, ha, hb⟩ := hls
    exact ⟨t, grounds_agree_below hag hll.1 ha, grounds_agree_below hag hll.2 hb⟩
  | fact f x a =>
    obtain ⟨tf, tx, ta, hf, hx, ha, he⟩ := hls
    exact ⟨tf, tx, ta,
      grounds_agree_below hag hll.1 hf,
      grounds_agree_below hag hll.2.1 hx,
      grounds_agree_below hag hll.2.2 ha, he⟩
  | treeSym _ => trivial
  | dataSym P cs u =>
    simp only [LayerSat] at hls ⊢
    rw [← hag u hll]
    exact hls
  | abstract _ => trivial
  | quotSym _ _ => trivial
  | cutAs _ _ _ => exact hls

-- Head-resolution through `subst` layers (matching `res_val`)
def resolveHead : Eval → Val → Val
  | [],                     v => v
  | Layer.subst u val :: E, v =>
    if v == Val.sym u then val else resolveHead E v
  | _ :: E,                 v => resolveHead E v

theorem resolveHead_preserves_grounds {ρ : Nat → Tree} {E : Eval} {v : Val} {tv : Tree}
    (hE : EnvSat ρ E) (hv : Grounds ρ v tv) : Grounds ρ (resolveHead E v) tv := by
  induction E with
  | nil => exact hv
  | cons l rest ih =>
    have hrest : EnvSat ρ rest := fun x hx => hE x (List.mem_cons_of_mem l hx)
    cases l with
    | subst u val =>
      simp only [resolveHead]
      split
      · rename_i heq
        have hv_eq : v = Val.sym u := beq_iff_eq.mp heq
        subst hv_eq
        cases hv with
        | sym _ => exact hE (Layer.subst u val) (by simp)
      · exact ih hrest
    | _ => exact ih hrest

theorem resolveHead_preserves_lt {n : Nat} {E : Eval} {v : Val}
    (hE : evalLt n E) (hv : valLt n v) : valLt n (resolveHead E v) := by
  induction E with
  | nil => exact hv
  | cons l rest ih =>
    have hrest : evalLt n rest := fun x hx => hE x (List.mem_cons_of_mem l hx)
    cases l with
    | subst u val =>
      simp only [resolveHead]
      split
      · exact (hE (Layer.subst u val) (by simp)).2
      · exact ih hrest
    | _ => exact ih hrest

-- Equality oracle through `eqAssm` layers (matching `base_eq` + `with_eq`)
def eqCheck : Eval → Val → Val → Bool
  | _, a, b =>
    if a == b then true else false

def eqOracle : Eval → Val → Val → Bool
  | [], a, b => a == b
  | Layer.eqAssm x y :: E, a, b =>
    if ((a == x) && (b == y)) || ((a == y) && (b == x)) then true
    else eqOracle E a b
  | _ :: E, a, b => eqOracle E a b

theorem eqOracle_sound {ρ : Nat → Tree} {E : Eval} {a b : Val} {ta tb : Tree}
    (hE : EnvSat ρ E) (ha : Grounds ρ a ta) (hb : Grounds ρ b tb)
    (heq : eqOracle E a b = true) : ta = tb := by
  induction E with
  | nil =>
    simp only [eqOracle, beq_iff_eq] at heq
    subst heq
    exact grounds_det ha hb
  | cons l rest ih =>
    have hrest : EnvSat ρ rest := fun z hz => hE z (List.mem_cons_of_mem l hz)
    cases l with
    | eqAssm x y =>
      simp only [eqOracle] at heq
      split at heq
      · rename_i hcond
        obtain ⟨t, hx, hy⟩ := hE (Layer.eqAssm x y) (by simp)
        simp only [Bool.or_eq_true, Bool.and_eq_true, beq_iff_eq] at hcond
        cases hcond with
        | inl h1 =>
          obtain ⟨rfl, rfl⟩ := h1
          rw [grounds_det ha hx, grounds_det hb hy]
        | inr h2 =>
          obtain ⟨rfl, rfl⟩ := h2
          rw [grounds_det ha hy, grounds_det hb hx]
      · exact ih hrest heq
    | _ => exact ih hrest heq

-- Lookup a fact layer matching `(f, x)`
def lookupFact : Eval → Val → Val → Option Val
  | [],                    _, _ => none
  | Layer.fact cf cx a :: E, f, x =>
    if (f == cf) && (x == cx) then some a else lookupFact E f x
  | _ :: E,                f, x => lookupFact E f x

theorem lookupFact_sound {ρ : Nat → Tree} {E : Eval} {f x ans : Val} {tf tx : Tree}
    (hE : EnvSat ρ E) (hf : Grounds ρ f tf) (hx : Grounds ρ x tx)
    (hlook : lookupFact E f x = some ans) :
    ∃ ta, Grounds ρ ans ta ∧ EvalsTo tf tx ta := by
  induction E with
  | nil => simp [lookupFact] at hlook
  | cons l rest ih =>
    have hrest : EnvSat ρ rest := fun z hz => hE z (List.mem_cons_of_mem l hz)
    cases l with
    | fact cf cx a =>
      simp only [lookupFact] at hlook
      split at hlook
      · rename_i heq
        injection hlook with hsome
        subst hsome
        simp only [Bool.and_eq_true, beq_iff_eq] at heq
        obtain ⟨rfl, rfl⟩ := heq
        obtain ⟨tf', tx', ta, hcf, hcx, ha, hev⟩ := hE (Layer.fact f x a) List.mem_cons_self
        rw [grounds_det hf hcf, grounds_det hx hcx]
        exact ⟨ta, ha, hev⟩
      · exact ih hrest hlook
    | _ => exact ih hrest hlook

theorem lookupFact_lt {n : Nat} {E : Eval} {f x ans : Val}
    (hE : evalLt n E) (hlook : lookupFact E f x = some ans) : valLt n ans := by
  induction E with
  | nil => simp [lookupFact] at hlook
  | cons l rest ih =>
    have hrest : evalLt n rest := fun z hz => hE z (List.mem_cons_of_mem l hz)
    cases l with
    | fact cf cx a =>
      simp only [lookupFact] at hlook
      split at hlook
      · injection hlook with hsome; subst hsome
        exact (hE (Layer.fact cf cx a) (by simp)).2.2
      · exact ih hrest hlook
    | _ => exact ih hrest hlook

-- Check wall layers (`abstract` / `quotSym`) blocking inspection or application of `u`
def hitsTriWall : Eval → Val → Nat → Bool
  | [], _f, _u => false
  | Layer.abstract w :: E, f, u => (w == u) || hitsTriWall E f u
  | Layer.quotSym norm w :: E, f, u => ((w == u) && !(f == Val.conc norm)) || hitsTriWall E f u
  | _ :: E, f, u => hitsTriWall E f u

def hitsAppWall : Eval → Nat → Bool
  | [], _u => false
  | Layer.abstract w :: E, u => (w == u) || hitsAppWall E u
  | _ :: E, u => hitsAppWall E u

-- Lookup `treeSym` or `dataSym` split layer for `u`
inductive SplitInfo : Type where
  | none
  | tree
  | data (P : Tree → Prop) (cs : List CaseBranch)

def lookupSplit : Eval → Nat → SplitInfo
  | [], _ => SplitInfo.none
  | Layer.treeSym w :: E, u => if w == u then SplitInfo.tree else lookupSplit E u
  | Layer.dataSym P cs w :: E, u => if w == u then SplitInfo.data P cs else lookupSplit E u
  | _ :: E, u => lookupSplit E u

theorem lookupSplit_data_sat {ρ : Nat → Tree} {E : Eval} {u : Nat} {P : Tree → Prop} {cs : List CaseBranch}
    (hE : EnvSat ρ E) (hs : lookupSplit E u = SplitInfo.data P cs) :
    P (ρ u) ∧ Covers P cs := by
  induction E with
  | nil => simp [lookupSplit] at hs
  | cons l rest ih =>
    have hrest : EnvSat ρ rest := fun z hz => hE z (List.mem_cons_of_mem l hz)
    cases l with
    | treeSym w =>
      simp only [lookupSplit] at hs
      split at hs
      · cases hs
      · exact ih hrest hs
    | dataSym P' cs' w =>
      simp only [lookupSplit] at hs
      split at hs
      · rename_i heq
        have hw : w = u := beq_iff_eq.mp heq
        subst hw
        cases hs
        exact hE (Layer.dataSym P cs w) (by simp)
      · exact ih hrest hs
    | _ => exact ih hrest hs

-- Deliver a `Val` through a `VFrame` stack (matching `deliver_m` in `engine.disp`)
def vDeliver (E : Eval) (v0 : Val) : List VFrame → VMachine
  | []                    => VMachine.done v0
  | VFrame.to arg :: rest => VMachine.run v0 arg rest
  | VFrame.res fn :: rest => VMachine.run fn v0 rest
  | VFrame.s b x  :: rest =>
    let v := resolveHead E v0
    if vKShaped v then vDeliver E (vSnd v) rest
    else if vKShaped b then VMachine.run v (vSnd b) rest
    else VMachine.run b x (VFrame.res v :: rest)

theorem vDeliver_sound {ρ : Nat → Tree} {E : Eval} {v0 : Val} {tv : Tree}
    {vs : List VFrame} {cs : List Frame}
    (hE : EnvSat ρ E) (hv : Grounds ρ v0 tv) (hs : GroundsStack ρ vs cs) :
    ∃ mc, GroundsMachine ρ (vDeliver E v0 vs) mc ∧
      (∀ r, Reaches mc r → Reaches (mDeliver tv cs) r) := by
  induction hs generalizing v0 tv with
  | nil =>
    exact ⟨Machine.done tv, GroundsMachine.done hv, fun _ h => by simpa [mDeliver] using h⟩
  | cons hf hrest ih =>
    cases hf with
    | to ha =>
      exact ⟨Machine.run tv _ _, GroundsMachine.run hv ha hrest, fun _ h => by simpa [mDeliver] using h⟩
    | res hfn =>
      exact ⟨Machine.run _ tv _, GroundsMachine.run hfn hv hrest, fun _ h => by simpa [mDeliver] using h⟩
    | @s b x tb tx hb hx =>
      simp only [vDeliver]
      have hv' : Grounds ρ (resolveHead E v0) tv := resolveHead_preserves_grounds hE hv
      by_cases hkv : vKShaped (resolveHead E v0) = true
      · simp only [hkv, ↓reduceIte]
        obtain ⟨w, htv, hw⟩ := grounds_vKShaped_true hv' hkv
        subst htv
        obtain ⟨mc, hgm, himp⟩ := ih hw
        exact ⟨mc, hgm, fun r hr => by simpa [mDeliver] using himp r hr⟩
      · simp only [hkv, Bool.false_eq_true, ↓reduceIte]
        by_cases hkb : vKShaped b = true
        · simp only [hkb, ↓reduceIte]
          obtain ⟨u, htb, hu⟩ := grounds_vKShaped_true hb hkb
          subst htb
          refine ⟨Machine.run tv u _, GroundsMachine.run hv' hu hrest, fun r hr => ?_⟩
          cases tv with
          | fork a w =>
            cases a with
            | leaf =>
              simp only [mDeliver]
              rw [reaches_iff_step] at hr
              simpa [mStep, mSettle_fork, mRule] using hr
            | _ => simpa [mDeliver] using hr
          | _ => simpa [mDeliver] using hr
        · simp only [hkb, Bool.false_eq_true, ↓reduceIte]
          refine ⟨Machine.run tb tx (Frame.res tv :: _),
                  GroundsMachine.run hb hx (GroundsStack.cons (GroundsFrame.res hv') hrest),
                  fun r hr => ?_⟩
          cases tv with
          | fork a w =>
            cases a with
            | leaf =>
              simp only [mDeliver]
              exact reaches_res_k_discard tb tx w _ r hr
            | _ =>
              cases tb with
              | fork ba u =>
                cases ba with
                | leaf =>
                  simp only [mDeliver]
                  exact reaches_res_b_k u tx _ _ r hr
                | _ => simpa [mDeliver] using hr
              | _ => simpa [mDeliver] using hr
          | _ =>
            cases tb with
            | fork ba u =>
              cases ba with
              | leaf =>
                simp only [mDeliver]
                exact reaches_res_b_k u tx _ _ r hr
              | _ => simpa [mDeliver] using hr
            | _ => simpa [mDeliver] using hr

theorem vDeliver_lt {n : Nat} {E : Eval} {v0 : Val} {vs : List VFrame}
    (hE : evalLt n E) (hv : valLt n v0) (hs : stackLt n vs) :
    machineLt n (vDeliver E v0 vs) := by
  induction vs generalizing v0 with
  | nil => exact hv
  | cons fr rest ih =>
    have hf_lt : frameLt n fr := hs fr (by simp)
    have hr_lt : stackLt n rest := fun z hz => hs z (List.mem_cons_of_mem fr hz)
    cases fr with
    | to arg => exact ⟨hv, hf_lt, hr_lt⟩
    | res fn => exact ⟨hf_lt, hv, hr_lt⟩
    | s b x =>
      simp only [vDeliver]
      have hv' : valLt n (resolveHead E v0) := resolveHead_preserves_lt hE hv
      by_cases hkv : vKShaped (resolveHead E v0) = true
      · simp only [hkv, ↓reduceIte]
        apply ih _ hr_lt
        cases hrv : resolveHead E v0 with
        | conc t =>
          cases t with
          | fork _ _ => trivial
          | _ => simp [vKShaped, hrv] at hkv
        | forkV _ _ =>
          rw [hrv] at hv'
          exact hv'.2
        | _ => simp [vKShaped, hrv] at hkv
      · simp only [hkv, Bool.false_eq_true, ↓reduceIte]
        by_cases hkb : vKShaped b = true
        · simp only [hkb, ↓reduceIte]
          refine ⟨hv', ?_, hr_lt⟩
          cases b with
          | conc t =>
            cases t with
            | fork _ _ => trivial
            | _ => simp [vKShaped] at hkb
          | forkV _ _ => exact hf_lt.1.2
          | _ => simp [vKShaped] at hkb
        · simp only [hkb, Bool.false_eq_true, ↓reduceIte]
          refine ⟨hf_lt.1, hf_lt.2, ?_⟩
          intro z hz
          simp only [List.mem_cons] at hz
          cases hz with
          | inl heq => subst heq; exact hv'
          | inr hm => exact hr_lt z hm

-- Max hole id in a pattern (for fresh allocation on `withData` splits)
def patMaxHole : Pat → Nat
  | Pat.leaf     => 0
  | Pat.stem c   => patMaxHole c
  | Pat.fork l r => max (patMaxHole l) (patMaxHole r)
  | Pat.hole w   => w + 1

def obligsMaxHole : List ((Tree → Prop) × Nat) → Nat
  | []           => 0
  | ob :: rest   => max (ob.2 + 1) (obligsMaxHole rest)

def branchSpan (br : CaseBranch) : Nat :=
  max (patMaxHole br.shape) (obligsMaxHole br.obligs)

theorem valLt_vStem {n : Nat} {c : Val} (hc : valLt n c) : valLt n (vStem c) := by
  cases c with
  | conc _ => trivial
  | _ => exact hc

theorem valLt_vFork {n : Nat} {l r : Val} (hl : valLt n l) (hr : valLt n r) : valLt n (vFork l r) := by
  cases l with
  | conc _ =>
    cases r with
    | conc _ => trivial
    | _ => exact ⟨trivial, hr⟩
  | _ => exact ⟨hl, hr⟩

theorem patToVal_lt (offset span : Nat) (p : Pat) (h : patMaxHole p ≤ span) :
    valLt (offset + span) (patToVal offset p) := by
  induction p with
  | leaf => trivial
  | stem c ih => exact valLt_vStem (ih h)
  | fork l r ihl ihr =>
    exact valLt_vFork (ihl (Nat.le_trans (Nat.le_max_left _ _) h)) (ihr (Nat.le_trans (Nat.le_max_right _ _) h))
  | hole w =>
    simp [patMaxHole] at h
    simp [patToVal, valLt]
    omega

-- Core symbolic evaluator `runEv` (structurally recursive on `fuel : Nat`)
def runEv (E : Eval) : Nat → Nat → VMachine → (Eval → Nat → Nat → Val → Res) → Res
  | _,     next, VMachine.done v,     k => k E 0 next v
  | 0,     _,    VMachine.run _ _ _,  _ => Res.fail
  | fl + 1, next, VMachine.run f0 x0 stack, k =>
    let f := resolveHead E f0
    let x := resolveHead E x0
    match lookupFact E f x with
    | some ans => runEv E fl next (vDeliver E ans stack) k
    | none =>
      if isSym f then
        match f with
        | Val.sym u =>
          if hitsAppWall E u then Res.fault else Res.fail
        | _ => Res.fail
      else if vIsLeaf f then
        runEv E fl next (vDeliver E (vStem x) stack) k
      else if vIsStem f then
        runEv E fl next (vDeliver E (vFork (vChild f) x) stack) k
      else
        -- `f` is a concrete/symbolic fork `vFork fl_head b`
        let a := vFst f
        let b := vSnd f
        if isSym a then Res.fail
        else if vIsLeaf a then
          -- K rule: `K b x -> b`
          runEv E fl next (vDeliver E b stack) k
        else if vIsStem a then
          -- S rule: `S c b x`
          let c := vChild a
          if vKShaped c then
            let v := resolveHead E (vSnd c)
            if vKShaped v then
              runEv E fl next (vDeliver E (vSnd v) stack) k
            else if vKShaped b then
              runEv E fl next (VMachine.run v (vSnd b) stack) k
            else
              runEv E fl next (VMachine.run b x (VFrame.res v :: stack)) k
          else
            runEv E fl next (VMachine.run c x (VFrame.s b x :: stack)) k
        else
          -- Triage rule: `Triage (l, sfn) b x`
          if isSym x then
            match x with
            | Val.sym u =>
              if hitsTriWall E f u then Res.fault
              else
                match lookupSplit E u with
                | SplitInfo.none => Res.fail
                | SplitInfo.tree =>
                  -- 3-way split: `leaf | stem(next) | fork(next, next+1)`
                  let E_l := withSubst u (Val.conc Tree.leaf) E
                  let c_u := Val.sym next
                  let E_s := withTreeSym next (withSubst u (vStem c_u) E)
                  let l_u := Val.sym next
                  let r_u := Val.sym (next + 1)
                  let E_f := withTreeSym (next + 1) (withTreeSym next (withSubst u (vFork l_u r_u) E))
                  andThen
                    (runEv E_l fl next (VMachine.run f (Val.conc Tree.leaf) stack) k)
                    (andThen
                      (runEv E_s fl (next + 1) (VMachine.run f (vStem c_u) stack) k)
                      (runEv E_f fl (next + 2) (VMachine.run f (vFork l_u r_u) stack) k))
                | SplitInfo.data _ cs =>
                  eachBranch cs (fun br =>
                    let span := branchSpan br
                    let sh := patToVal next br.shape
                    let E1 := withSubst u sh E
                    runEv E1 fl (next + span) (VMachine.run f sh stack) k)
            | _ => Res.fail
          else if vIsLeaf x then
            runEv E fl next (vDeliver E (vFst a) stack) k
          else if vIsStem x then
            runEv E fl next (VMachine.run (vSnd a) (vChild x) stack) k
          else
            runEv E fl next (VMachine.run b (vFst x) (VFrame.to (vSnd x) :: stack)) k

-- ================================================================
-- Fuel-Indexed Soundness Relation `SoundEval` & Main Simulation Theorem
-- ================================================================

def ContSound (P : Tree → Prop) (next0 : Nat) (ρ0 : Nat → Tree)
    (k : Eval → Nat → Nat → Val → Res) : Prop :=
  ∀ E' fl' next' v_s ρ' v_c,
    (∀ i, i < next0 → ρ0 i = ρ' i) →
    EnvSat ρ' E' →
    Grounds ρ' v_s v_c →
    k E' fl' next' v_s = Res.yes →
    P v_c

def SoundEval (fuel : Nat) (E : Eval) : Prop :=
  ∀ fl next m mc P k ρ,
    fl ≤ fuel →
    evalLt next E →
    machineLt next m →
    EnvSat ρ E →
    GroundsMachine ρ m mc →
    ContSound P next ρ k →
    runEv E fl next m k = Res.yes →
    ∃ v_c, Reaches mc v_c ∧ P v_c

-- Helper: `ContSound` is preserved when advancing `next` and extending `ρ` above `next`
theorem contSound_extend {P : Tree → Prop} {next0 next1 : Nat} {ρ0 ρ1 : Nat → Tree}
    {k : Eval → Nat → Nat → Val → Res}
    (hle : next0 ≤ next1)
    (hag : ∀ i, i < next0 → ρ0 i = ρ1 i)
    (hk : ContSound P next0 ρ0 k) :
    ContSound P next1 ρ1 k := by
  intro E' fl' next' v_s ρ' v_c hag' hsat hg hyes
  apply hk E' fl' next' v_s ρ' v_c _ hsat hg hyes
  intro i hi
  rw [hag i hi, hag' i (Nat.lt_of_lt_of_le hi hle)]

-- Helper: non-symbolic `Val` grounding shape inversion
theorem grounds_non_sym_cases {ρ : Nat → Tree} {v : Val} {t : Tree}
    (hg : Grounds ρ v t) (hns : isSym v = false) :
    (vIsLeaf v = true ∧ t = Tree.leaf) ∨
    (vIsLeaf v = false ∧ vIsStem v = true ∧ ∃ c, t = Tree.stem c ∧ Grounds ρ (vChild v) c) ∨
    (vIsLeaf v = false ∧ vIsStem v = false ∧ vIsFork v = true ∧
      ∃ l r, t = Tree.fork l r ∧ Grounds ρ (vFst v) l ∧ Grounds ρ (vSnd v) r) := by
  cases hg with
  | conc =>
    cases t with
    | leaf => exact Or.inl ⟨rfl, rfl⟩
    | stem c => exact Or.inr (Or.inl ⟨rfl, rfl, c, rfl, Grounds.conc c⟩)
    | fork l r => exact Or.inr (Or.inr ⟨rfl, rfl, rfl, l, r, rfl, Grounds.conc l, Grounds.conc r⟩)
  | stemV hc => exact Or.inr (Or.inl ⟨rfl, rfl, _, rfl, hc⟩)
  | forkV hl hr => exact Or.inr (Or.inr ⟨rfl, rfl, rfl, _, _, rfl, hl, hr⟩)
  | sym _ => simp [isSym] at hns
  | call _ _ _ => simp [isSym] at hns

-- Helper: `vChild`, `vFst`, `vSnd` preserve `valLt`
theorem valLt_vChild {n : Nat} {v : Val} (hv : valLt n v) : valLt n (vChild v) := by
  cases v with
  | conc t => cases t <;> trivial
  | stemV c => exact hv
  | _ => exact hv

theorem valLt_vFst {n : Nat} {v : Val} (hv : valLt n v) : valLt n (vFst v) := by
  cases v with
  | conc t => cases t <;> trivial
  | forkV l _ => exact hv.1
  | _ => exact hv

theorem valLt_vSnd {n : Nat} {v : Val} (hv : valLt n v) : valLt n (vSnd v) := by
  cases v with
  | conc t => cases t <;> trivial
  | forkV _ r => exact hv.2
  | _ => exact hv

-- MAIN FUEL-INDUCTION SIMULATION THEOREM:
-- Every `Eval` built from our evaluator maps is sound at every fuel `fuel`!
theorem sound_eval_all : ∀ fuel E, SoundEval fuel E := by
  intro fuel
  induction fuel with
  | zero =>
    intro E fl next m mc P k ρ hfl _ _ hsat hgm hk hyes
    have hfl0 : fl = 0 := Nat.eq_zero_of_le_zero hfl
    subst hfl0
    cases hgm with
    | done hv =>
      simp only [runEv] at hyes
      exact ⟨_, reaches_done _, hk E 0 next _ ρ _ (fun _ _ => rfl) hsat hv hyes⟩
    | run _ _ _ =>
      simp [runEv] at hyes
  | succ fuel ih =>
    intro E fl next m mc P k ρ hfl hElt hmlt hsat hgm hk hyes
    cases fl with
    | zero =>
      cases hgm with
      | done hv =>
        simp only [runEv] at hyes
        exact ⟨_, reaches_done _, hk E 0 next _ ρ _ (fun _ _ => rfl) hsat hv hyes⟩
      | run _ _ _ =>
        simp [runEv] at hyes
    | succ fl' =>
      have hfl'_le : fl' ≤ fuel := Nat.le_of_succ_le_succ hfl
      cases hgm with
      | done hv =>
        simp only [runEv] at hyes
        exact ⟨_, reaches_done _, hk E 0 next _ ρ _ (fun _ _ => rfl) hsat hv hyes⟩
      | @run f0 x0 tf tx vs cs hf0 hx0 hst =>
        simp only [runEv] at hyes
        have hf : Grounds ρ (resolveHead E f0) tf := resolveHead_preserves_grounds hsat hf0
        have hx : Grounds ρ (resolveHead E x0) tx := resolveHead_preserves_grounds hsat hx0
        have hf_lt : valLt next (resolveHead E f0) := resolveHead_preserves_lt hElt hmlt.1
        have hx_lt : valLt next (resolveHead E x0) := resolveHead_preserves_lt hElt hmlt.2.1
        have hst_lt : stackLt next vs := hmlt.2.2
        generalize resolveHead E f0 = f at hyes hf hf_lt
        generalize resolveHead E x0 = x at hyes hx hx_lt
        -- 1. Check `lookupFact` shortcut
        cases hfact : lookupFact E f x with
        | some ans =>
          rw [hfact] at hyes
          obtain ⟨ta, hans, hev⟩ := lookupFact_sound hsat hf hx hfact
          have hans_lt : valLt next ans := lookupFact_lt hElt hfact
          obtain ⟨mc', hgm', himp⟩ := vDeliver_sound hsat hans hst
          have hdel_lt := vDeliver_lt hElt hans_lt hst_lt
          obtain ⟨vc, hrc, hP⟩ := ih E fl' next _ mc' P k ρ hfl'_le hElt hdel_lt hsat hgm' hk hyes
          exact ⟨vc, reaches_of_evalsTo tf tx ta cs vc hev (himp vc hrc), hP⟩
        | none =>
          rw [hfact] at hyes
          -- 2. Symbolic function head
          by_cases hsymf : isSym f = true
          · simp only [hsymf, ↓reduceIte] at hyes
            cases f with
            | sym u =>
              simp only at hyes
              split at hyes <;> simp at hyes
            | _ => simp at hyes
          · have hnsf : isSym f = false := Bool.eq_false_iff.mpr hsymf
            simp only [hsymf, Bool.false_eq_true, ↓reduceIte] at hyes
            rcases grounds_non_sym_cases hf hnsf with
              ⟨hleaf, rfl⟩ | ⟨hnl, hstem, c_t, rfl, hc_g⟩ | ⟨hnl, hns, hfork, a_t, b_t, rfl, ha_g, hb_g⟩
            · -- Leaf build: `t x -> stem x`
              simp only [hleaf, ↓reduceIte] at hyes
              obtain ⟨mc', hgm', himp⟩ := vDeliver_sound hsat (grounds_vStem hx) hst
              have hdel_lt := vDeliver_lt hElt (valLt_vStem hx_lt) hst_lt
              obtain ⟨vc, hrc, hP⟩ := ih E fl' next _ mc' P k ρ hfl'_le hElt hdel_lt hsat hgm' hk hyes
              refine ⟨vc, ?_, hP⟩
              rw [← reaches_of_settle, mSettle_leaf, reaches_of_settle]
              exact himp vc hrc
            · -- Stem build: `t(c) x -> fork c x`
              simp only [hnl, hstem, Bool.false_eq_true, ↓reduceIte] at hyes
              obtain ⟨mc', hgm', himp⟩ := vDeliver_sound hsat (grounds_vFork hc_g hx) hst
              have hdel_lt := vDeliver_lt hElt (valLt_vFork (valLt_vChild hf_lt) hx_lt) hst_lt
              obtain ⟨vc, hrc, hP⟩ := ih E fl' next _ mc' P k ρ hfl'_le hElt hdel_lt hsat hgm' hk hyes
              refine ⟨vc, ?_, hP⟩
              rw [← reaches_of_settle, mSettle_stem, reaches_of_settle]
              exact himp vc hrc
            · -- Fork head `f = fork a_t b_t`
              simp only [hnl, hns, Bool.false_eq_true, ↓reduceIte] at hyes
              have ha_lt : valLt next (vFst f) := valLt_vFst hf_lt
              have hb_lt : valLt next (vSnd f) := valLt_vSnd hf_lt
              generalize vFst f = a at hyes ha_g ha_lt
              generalize vSnd f = b at hyes hb_g hb_lt
              by_cases hsyma : isSym a = true
              · simp only [hsyma, ↓reduceIte] at hyes
                simp at hyes
              · have hnsa : isSym a = false := Bool.eq_false_iff.mpr hsyma
                simp only [hsyma, Bool.false_eq_true, ↓reduceIte] at hyes
                rcases grounds_non_sym_cases ha_g hnsa with
                  ⟨hal, rfl⟩ | ⟨hanl, has, c_t, rfl, hc_g⟩ | ⟨hanl, hans, _, l_t, s_t, rfl, hl_g, hs_g⟩
                · -- K rule: `fork leaf b_t` applied to `tx`
                  simp only [hal, ↓reduceIte] at hyes
                  obtain ⟨mc', hgm', himp⟩ := vDeliver_sound hsat hb_g hst
                  have hdel_lt := vDeliver_lt hElt hb_lt hst_lt
                  obtain ⟨vc, hrc, hP⟩ := ih E fl' next _ mc' P k ρ hfl'_le hElt hdel_lt hsat hgm' hk hyes
                  refine ⟨vc, ?_, hP⟩
                  rw [reaches_iff_step]
                  simpa [mStep, mSettle_fork, mRule] using himp vc hrc
                · -- S rule: `fork (stem c_t) b_t` applied to `tx`
                  simp only [hanl, has, Bool.false_eq_true, ↓reduceIte] at hyes
                  have hc_lt : valLt next (vChild a) := valLt_vChild ha_lt
                  generalize vChild a = c at hyes hc_g hc_lt
                  by_cases hkc : vKShaped c = true
                  · simp only [hkc, ↓reduceIte] at hyes
                    obtain ⟨v_t, rfl, hv_g0⟩ := grounds_vKShaped_true hc_g hkc
                    have hv_g : Grounds ρ (resolveHead E (vSnd c)) v_t := resolveHead_preserves_grounds hsat hv_g0
                    have hv_lt : valLt next (resolveHead E (vSnd c)) := resolveHead_preserves_lt hElt (valLt_vSnd hc_lt)
                    generalize resolveHead E (vSnd c) = v at hyes hv_g hv_lt
                    by_cases hkv : vKShaped v = true
                    · simp only [hkv, ↓reduceIte] at hyes
                      obtain ⟨w_t, rfl, hw_g⟩ := grounds_vKShaped_true hv_g hkv
                      obtain ⟨mc', hgm', himp⟩ := vDeliver_sound hsat hw_g hst
                      have hdel_lt := vDeliver_lt hElt (valLt_vSnd hv_lt) hst_lt
                      obtain ⟨vc, hrc, hP⟩ := ih E fl' next _ mc' P k ρ hfl'_le hElt hdel_lt hsat hgm' hk hyes
                      refine ⟨vc, ?_, hP⟩
                      rw [reaches_iff_step]
                      simpa [mStep, mSettle_fork, mRule] using himp vc hrc
                    · simp only [hkv, Bool.false_eq_true, ↓reduceIte] at hyes
                      by_cases hkb : vKShaped b = true
                      · simp only [hkb, ↓reduceIte] at hyes
                        obtain ⟨u_t, rfl, hu_g⟩ := grounds_vKShaped_true hb_g hkb
                        have hmlt' : machineLt next (VMachine.run v (vSnd b) vs) :=
                          ⟨hv_lt, valLt_vSnd hb_lt, hst_lt⟩
                        have hgm' : GroundsMachine ρ (VMachine.run v (vSnd b) vs) (Machine.run v_t u_t cs) :=
                          GroundsMachine.run hv_g hu_g hst
                        obtain ⟨vc, hrc, hP⟩ := ih E fl' next _ _ P k ρ hfl'_le hElt hmlt' hsat hgm' hk hyes
                        refine ⟨vc, ?_, hP⟩
                        rw [reaches_iff_step]
                        cases v_t with
                        | fork va w =>
                          cases va with
                          | leaf =>
                            simp only [mStep, mSettle_fork, mRule]
                            rw [reaches_iff_step] at hrc
                            simpa [mStep, mSettle_fork, mRule] using hrc
                          | _ => simpa [mStep, mSettle_fork, mRule] using hrc
                        | _ => simpa [mStep, mSettle_fork, mRule] using hrc
                      · simp only [hkb, Bool.false_eq_true, ↓reduceIte] at hyes
                        have hst_lt' : stackLt next (VFrame.res v :: vs) := by
                          intro z hz; simp only [List.mem_cons] at hz
                          cases hz with
                          | inl heq => subst heq; exact hv_lt
                          | inr hm => exact hst_lt z hm
                        have hmlt' : machineLt next (VMachine.run b x (VFrame.res v :: vs)) :=
                          ⟨hb_lt, hx_lt, hst_lt'⟩
                        have hgm' : GroundsMachine ρ (VMachine.run b x (VFrame.res v :: vs))
                            (Machine.run b_t tx (Frame.res v_t :: cs)) :=
                          GroundsMachine.run hb_g hx (GroundsStack.cons (GroundsFrame.res hv_g) hst)
                        obtain ⟨vc, hrc, hP⟩ := ih E fl' next _ _ P k ρ hfl'_le hElt hmlt' hsat hgm' hk hyes
                        refine ⟨vc, ?_, hP⟩
                        rw [reaches_iff_step]
                        cases v_t with
                        | fork va w =>
                          cases va with
                          | leaf =>
                            simp only [mStep, mSettle_fork, mRule]
                            exact reaches_res_k_discard b_t tx w cs vc hrc
                          | _ =>
                            cases b_t with
                            | fork ba u =>
                              cases ba with
                              | leaf =>
                                simp only [mStep, mSettle_fork, mRule]
                                exact reaches_res_b_k u tx _ cs vc hrc
                              | _ => simpa [mStep, mSettle_fork, mRule] using hrc
                            | _ => simpa [mStep, mSettle_fork, mRule] using hrc
                        | _ =>
                          cases b_t with
                          | fork ba u =>
                            cases ba with
                            | leaf =>
                              simp only [mStep, mSettle_fork, mRule]
                              exact reaches_res_b_k u tx _ cs vc hrc
                            | _ => simpa [mStep, mSettle_fork, mRule] using hrc
                          | _ => simpa [mStep, mSettle_fork, mRule] using hrc
                  · -- General S rule: `c` not visibly K-shaped
                    simp only [hkc, Bool.false_eq_true, ↓reduceIte] at hyes
                    have hst_lt' : stackLt next (VFrame.s b x :: vs) := by
                      intro z hz; simp only [List.mem_cons] at hz
                      cases hz with
                      | inl heq => subst heq; exact ⟨hb_lt, hx_lt⟩
                      | inr hm => exact hst_lt z hm
                    have hmlt' : machineLt next (VMachine.run c x (VFrame.s b x :: vs)) :=
                      ⟨hc_lt, hx_lt, hst_lt'⟩
                    have hgm' : GroundsMachine ρ (VMachine.run c x (VFrame.s b x :: vs))
                        (Machine.run c_t tx (Frame.s b_t tx :: cs)) :=
                      GroundsMachine.run hc_g hx (GroundsStack.cons (GroundsFrame.s hb_g hx) hst)
                    obtain ⟨vc, hrc, hP⟩ := ih E fl' next _ _ P k ρ hfl'_le hElt hmlt' hsat hgm' hk hyes
                    refine ⟨vc, ?_, hP⟩
                    rw [reaches_iff_step]
                    cases c_t with
                    | fork ca v_t =>
                      cases ca with
                      | leaf =>
                        -- `c_t = fork leaf v_t`, so `mRule` takes the fast K-branch, while `run c_t tx (s b_t tx :: cs)` steps in 1 K-step to `mDeliver v_t (s b_t tx :: cs)`!
                        rw [reaches_iff_step] at hrc
                        simp only [mStep, mSettle_fork, mRule] at hrc ⊢
                        cases v_t with
                        | fork va w =>
                          cases va with
                          | leaf => simpa [mDeliver] using hrc
                          | _ =>
                            cases b_t with
                            | fork ba u => cases ba <;> simpa [mDeliver] using hrc
                            | _ => simpa [mDeliver] using hrc
                        | _ =>
                          cases b_t with
                          | fork ba u => cases ba <;> simpa [mDeliver] using hrc
                          | _ => simpa [mDeliver] using hrc
                      | _ => simpa [mStep, mSettle_fork, mRule] using hrc
                    | _ => simpa [mStep, mSettle_fork, mRule] using hrc
                · -- Triage rule: `fork (fork l_t s_t) b_t` applied to `tx`
                  simp only [hanl, hans, Bool.false_eq_true, ↓reduceIte] at hyes
                  by_cases hsymx : isSym x = true
                  · simp only [hsymx, ↓reduceIte] at hyes
                    cases hxe : x with
                    | sym u =>
                      rw [hxe] at hyes hx hx_lt
                      cases hx with
                      | sym _ =>
                        by_cases hwall : hitsTriWall E f u = true
                        · simp [hwall] at hyes
                        · simp only [hwall, Bool.false_eq_true, ↓reduceIte] at hyes
                          cases hsp : lookupSplit E u with
                          | none => simp [hsp] at hyes
                          | tree =>
                            -- 3-way structural split on `ρ u`!
                            simp only [hsp, andThen_yes_iff] at hyes
                            obtain ⟨hy_l, hy_s, hy_f⟩ := hyes
                            cases hru : ρ u with
                            | leaf =>
                              have hE_l_lt : evalLt next (withSubst u (Val.conc Tree.leaf) E) := by
                                intro ly hly; simp only [withSubst, List.mem_cons] at hly
                                cases hly with
                                | inl h => subst h; exact ⟨hx_lt, trivial⟩
                                | inr h => exact hElt ly h
                              have hE_l_sat : EnvSat ρ (withSubst u (Val.conc Tree.leaf) E) :=
                                envSat_cons (by simp [LayerSat, hru]; exact Grounds.conc Tree.leaf) hsat
                              have hmlt' : machineLt next (VMachine.run f (Val.conc Tree.leaf) vs) :=
                                ⟨hf_lt, trivial, hst_lt⟩
                              have hgm' : GroundsMachine ρ (VMachine.run f (Val.conc Tree.leaf) vs)
                                  (Machine.run (Tree.fork (Tree.fork l_t s_t) b_t) Tree.leaf cs) :=
                                GroundsMachine.run hf (Grounds.conc Tree.leaf) hst
                              exact ih _ fl' next _ _ P k ρ hfl'_le hE_l_lt hmlt' hE_l_sat hgm' hk hy_l
                            | stem c0 =>
                              let ρ' : Nat → Tree := fun i => if i == next then c0 else ρ i
                              have hag : ∀ i, i < next → ρ i = ρ' i := by
                                intro i hi; simp [ρ', Nat.ne_of_lt hi]
                              have hE_s_lt : evalLt (next + 1) (withTreeSym next (withSubst u (vStem (Val.sym next)) E)) := by
                                intro ly hly
                                simp only [withTreeSym, withSubst, List.mem_cons] at hly
                                rcases hly with rfl | rfl | hmem
                                · exact Nat.lt_succ_self next
                                · exact ⟨Nat.lt_succ_of_lt hx_lt, Nat.lt_succ_self next⟩
                                · have hl := hElt ly hmem
                                  cases ly with
                                  | subst w val => exact ⟨Nat.lt_succ_of_lt hl.1, valLt_mono (Nat.le_succ _) hl.2⟩
                                  | eqAssm a1 b1 => exact ⟨valLt_mono (Nat.le_succ _) hl.1, valLt_mono (Nat.le_succ _) hl.2⟩
                                  | fact f1 x1 a1 => exact ⟨valLt_mono (Nat.le_succ _) hl.1, valLt_mono (Nat.le_succ _) hl.2.1, valLt_mono (Nat.le_succ _) hl.2.2⟩
                                  | treeSym w => exact Nat.lt_succ_of_lt hl
                                  | dataSym _ _ w => exact Nat.lt_succ_of_lt hl
                                  | abstract w => exact Nat.lt_succ_of_lt hl
                                  | quotSym _ w => exact Nat.lt_succ_of_lt hl
                                  | cutAs _ _ _ => trivial
                              have hE_sat' : EnvSat ρ' E := envSat_agree_below hag hElt hsat
                              have hsub_sat : LayerSat ρ' (Layer.subst u (vStem (Val.sym next))) := by
                                simp only [LayerSat]
                                rw [← hag u hx_lt, hru]
                                have hc0 : Grounds ρ' (Val.sym next) c0 := by
                                  have : ρ' next = c0 := by simp [ρ']
                                  rw [← this]; exact Grounds.sym next
                                exact grounds_vStem hc0
                              have hE_s_sat : EnvSat ρ' (withTreeSym next (withSubst u (vStem (Val.sym next)) E)) :=
                                envSat_cons trivial (envSat_cons hsub_sat hE_sat')
                              have hmlt' : machineLt (next + 1) (VMachine.run f (vStem (Val.sym next)) vs) :=
                                ⟨valLt_mono (Nat.le_succ _) hf_lt, Nat.lt_succ_self next,
                                  fun z hz => by
                                    have hz' := hst_lt z hz
                                    cases z with
                                    | to a1 => exact valLt_mono (Nat.le_succ _) hz'
                                    | res f1 => exact valLt_mono (Nat.le_succ _) hz'
                                    | s b1 x1 => exact ⟨valLt_mono (Nat.le_succ _) hz'.1, valLt_mono (Nat.le_succ _) hz'.2⟩⟩
                              have hgm' : GroundsMachine ρ' (VMachine.run f (vStem (Val.sym next)) vs)
                                  (Machine.run (Tree.fork (Tree.fork l_t s_t) b_t) (Tree.stem c0) cs) :=
                                GroundsMachine.run
                                  (grounds_agree_below hag hf_lt hf)
                                  (by
                                    have : ρ' next = c0 := by simp [ρ']
                                    rw [← this]; exact grounds_vStem (Grounds.sym next))
                                  (groundsStack_agree_below hag hst_lt hst)
                              exact ih _ fl' (next + 1) _ _ P k ρ' hfl'_le hE_s_lt hmlt' hE_s_sat hgm'
                                (contSound_extend (Nat.le_succ next) hag hk) hy_s
                            | fork l0 r0 =>
                              let ρ' : Nat → Tree := fun i =>
                                if i == next then l0 else if i == next + 1 then r0 else ρ i
                              have hag : ∀ i, i < next → ρ i = ρ' i := by
                                intro i hi
                                have h1 : i ≠ next := Nat.ne_of_lt hi
                                have h2 : i ≠ next + 1 := Nat.ne_of_lt (Nat.lt_succ_of_lt hi)
                                simp [ρ', h1, h2]
                              have hle2 : next ≤ next + 2 := by omega
                              have hE_f_lt : evalLt (next + 2)
                                  (withTreeSym (next + 1) (withTreeSym next (withSubst u (vFork (Val.sym next) (Val.sym (next + 1))) E))) := by
                                intro ly hly
                                simp only [withTreeSym, withSubst, List.mem_cons] at hly
                                rcases hly with rfl | rfl | rfl | hmem
                                · simp only [layerLt]; omega
                                · simp only [layerLt]; omega
                                · exact ⟨Nat.lt_of_lt_of_le hx_lt hle2, by simp only [valLt]; omega, by simp only [valLt]; omega⟩
                                · have hl := hElt ly hmem
                                  cases ly with
                                  | subst w val => exact ⟨Nat.lt_of_lt_of_le hl.1 hle2, valLt_mono hle2 hl.2⟩
                                  | eqAssm a1 b1 => exact ⟨valLt_mono hle2 hl.1, valLt_mono hle2 hl.2⟩
                                  | fact f1 x1 a1 => exact ⟨valLt_mono hle2 hl.1, valLt_mono hle2 hl.2.1, valLt_mono hle2 hl.2.2⟩
                                  | treeSym w => exact Nat.lt_of_lt_of_le hl hle2
                                  | dataSym _ _ w => exact Nat.lt_of_lt_of_le hl hle2
                                  | abstract w => exact Nat.lt_of_lt_of_le hl hle2
                                  | quotSym _ w => exact Nat.lt_of_lt_of_le hl hle2
                                  | cutAs _ _ _ => trivial
                              have hE_sat' : EnvSat ρ' E := envSat_agree_below hag hElt hsat
                              have hl0 : ρ' next = l0 := by simp [ρ']
                              have hr0 : ρ' (next + 1) = r0 := by simp [ρ']
                              have hfg : Grounds ρ' (vFork (Val.sym next) (Val.sym (next + 1))) (Tree.fork l0 r0) :=
                                grounds_vFork (by rw [← hl0]; exact Grounds.sym next) (by rw [← hr0]; exact Grounds.sym (next + 1))
                              have hsub_sat : LayerSat ρ' (Layer.subst u (vFork (Val.sym next) (Val.sym (next + 1)))) := by
                                simp only [LayerSat]
                                rw [← hag u hx_lt, hru]
                                exact hfg
                              have hE_f_sat : EnvSat ρ'
                                  (withTreeSym (next + 1) (withTreeSym next (withSubst u (vFork (Val.sym next) (Val.sym (next + 1))) E))) :=
                                envSat_cons trivial (envSat_cons trivial (envSat_cons hsub_sat hE_sat'))
                              have hmlt' : machineLt (next + 2) (VMachine.run f (vFork (Val.sym next) (Val.sym (next + 1))) vs) :=
                                ⟨valLt_mono hle2 hf_lt, ⟨by simp only [valLt]; omega, by simp only [valLt]; omega⟩,
                                  fun z hz => by
                                    have hz' := hst_lt z hz
                                    cases z with
                                    | to a1 => exact valLt_mono hle2 hz'
                                    | res f1 => exact valLt_mono hle2 hz'
                                    | s b1 x1 => exact ⟨valLt_mono hle2 hz'.1, valLt_mono hle2 hz'.2⟩⟩
                              have hgm' : GroundsMachine ρ' (VMachine.run f (vFork (Val.sym next) (Val.sym (next + 1))) vs)
                                  (Machine.run (Tree.fork (Tree.fork l_t s_t) b_t) (Tree.fork l0 r0) cs) :=
                                GroundsMachine.run
                                  (grounds_agree_below hag hf_lt hf)
                                  hfg
                                  (groundsStack_agree_below hag hst_lt hst)
                              exact ih _ fl' (next + 2) _ _ P k ρ' hfl'_le hE_f_lt hmlt' hE_f_sat hgm'
                                (contSound_extend hle2 hag hk) hy_f
                          | data P_d cs_d =>
                            -- Derived-cases split via `Covers P_d cs_d`!
                            simp only [hsp] at hyes
                            obtain ⟨hPu, hcov⟩ := lookupSplit_data_sat hsat hsp
                            obtain ⟨br, hbr_mem, σ, hsh_eq, _⟩ := hcov (ρ u) hPu
                            have hy_br := eachBranch_yes hyes br hbr_mem
                            let span := branchSpan br
                            let ρ' : Nat → Tree := fun i => if i < next then ρ i else σ (i - next)
                            have hag : ∀ i, i < next → ρ i = ρ' i := by
                              intro i hi; simp [ρ', hi]
                            have hle_sp : next ≤ next + span := Nat.le_add_right next span
                            have hsh_lt : valLt (next + span) (patToVal next br.shape) :=
                              patToVal_lt next span br.shape (Nat.le_max_left _ _)
                            have hE1_lt : evalLt (next + span) (withSubst u (patToVal next br.shape) E) := by
                              intro ly hly
                              simp only [withSubst, List.mem_cons] at hly
                              rcases hly with rfl | hmem
                              · exact ⟨Nat.lt_of_lt_of_le hx_lt hle_sp, hsh_lt⟩
                              · have hl := hElt ly hmem
                                cases ly with
                                | subst w val => exact ⟨Nat.lt_of_lt_of_le hl.1 hle_sp, valLt_mono hle_sp hl.2⟩
                                | eqAssm a1 b1 => exact ⟨valLt_mono hle_sp hl.1, valLt_mono hle_sp hl.2⟩
                                | fact f1 x1 a1 => exact ⟨valLt_mono hle_sp hl.1, valLt_mono hle_sp hl.2.1, valLt_mono hle_sp hl.2.2⟩
                                | treeSym w => exact Nat.lt_of_lt_of_le hl hle_sp
                                | dataSym _ _ w => exact Nat.lt_of_lt_of_le hl hle_sp
                                | abstract w => exact Nat.lt_of_lt_of_le hl hle_sp
                                | quotSym _ w => exact Nat.lt_of_lt_of_le hl hle_sp
                                | cutAs _ _ _ => trivial
                            have hpat_g : Grounds ρ' (patToVal next br.shape) (ρ u) := by
                              have h1 := grounds_patToVal ρ' next br.shape
                              have h2 : instPat (fun w => ρ' (next + w)) br.shape = instPat σ br.shape := by
                                apply instPat_agree
                                intro w _
                                have hnlt : ¬ (next + w < next) := by omega
                                simp [ρ', hnlt]
                              rw [h2, hsh_eq] at h1
                              exact h1
                            have hE1_sat : EnvSat ρ' (withSubst u (patToVal next br.shape) E) :=
                              envSat_cons (by simp only [LayerSat]; rw [← hag u hx_lt]; exact hpat_g)
                                (envSat_agree_below hag hElt hsat)
                            have hmlt' : machineLt (next + span) (VMachine.run f (patToVal next br.shape) vs) :=
                              ⟨valLt_mono hle_sp hf_lt, hsh_lt,
                                fun z hz => by
                                  have hz' := hst_lt z hz
                                  cases z with
                                  | to a1 => exact valLt_mono hle_sp hz'
                                  | res f1 => exact valLt_mono hle_sp hz'
                                  | s b1 x1 => exact ⟨valLt_mono hle_sp hz'.1, valLt_mono hle_sp hz'.2⟩⟩
                            have hgm' : GroundsMachine ρ' (VMachine.run f (patToVal next br.shape) vs)
                                (Machine.run (Tree.fork (Tree.fork l_t s_t) b_t) (ρ u) cs) :=
                              GroundsMachine.run
                                (grounds_agree_below hag hf_lt hf)
                                hpat_g
                                (groundsStack_agree_below hag hst_lt hst)
                            exact ih _ fl' (next + span) _ _ P k ρ' hfl'_le hE1_lt hmlt' hE1_sat hgm'
                              (contSound_extend hle_sp hag hk) hy_br
                    | _ =>
                      rw [hxe] at hyes
                      simp at hyes
                  · -- Non-symbolic `x`: concrete triage dispatch!
                    have hnsx : isSym x = false := Bool.eq_false_iff.mpr hsymx
                    simp only [hsymx, Bool.false_eq_true, ↓reduceIte] at hyes
                    rcases grounds_non_sym_cases hx hnsx with
                      ⟨hxl, rfl⟩ | ⟨hxnl, hxs, cx_t, rfl, hcx_g⟩ | ⟨hxnl, hxns, _, lx_t, rx_t, rfl, hlx_g, hrx_g⟩
                    · -- Triage-leaf
                      simp only [hxl, ↓reduceIte] at hyes
                      obtain ⟨mc', hgm', himp⟩ := vDeliver_sound hsat hl_g hst
                      have hdel_lt := vDeliver_lt hElt (valLt_vFst ha_lt) hst_lt
                      obtain ⟨vc, hrc, hP⟩ := ih E fl' next _ mc' P k ρ hfl'_le hElt hdel_lt hsat hgm' hk hyes
                      refine ⟨vc, ?_, hP⟩
                      rw [reaches_iff_step]
                      simpa [mStep, mSettle_fork, mRule] using himp vc hrc
                    · -- Triage-stem
                      simp only [hxnl, hxs, Bool.false_eq_true, ↓reduceIte] at hyes
                      have hmlt' : machineLt next (VMachine.run (vSnd a) (vChild x) vs) :=
                        ⟨valLt_vSnd ha_lt, valLt_vChild hx_lt, hst_lt⟩
                      have hgm' : GroundsMachine ρ (VMachine.run (vSnd a) (vChild x) vs) (Machine.run s_t cx_t cs) :=
                        GroundsMachine.run hs_g hcx_g hst
                      obtain ⟨vc, hrc, hP⟩ := ih E fl' next _ _ P k ρ hfl'_le hElt hmlt' hsat hgm' hk hyes
                      refine ⟨vc, ?_, hP⟩
                      rw [reaches_iff_step]
                      simpa [mStep, mSettle_fork, mRule] using hrc
                    · -- Triage-fork
                      simp only [hxnl, hxns, Bool.false_eq_true, ↓reduceIte] at hyes
                      have hst_lt' : stackLt next (VFrame.to (vSnd x) :: vs) := by
                        intro z hz; simp only [List.mem_cons] at hz
                        cases hz with
                        | inl heq => subst heq; exact valLt_vSnd hx_lt
                        | inr hm => exact hst_lt z hm
                      have hmlt' : machineLt next (VMachine.run b (vFst x) (VFrame.to (vSnd x) :: vs)) :=
                        ⟨hb_lt, valLt_vFst hx_lt, hst_lt'⟩
                      have hgm' : GroundsMachine ρ (VMachine.run b (vFst x) (VFrame.to (vSnd x) :: vs))
                          (Machine.run b_t lx_t (Frame.to rx_t :: cs)) :=
                        GroundsMachine.run hb_g hlx_g (GroundsStack.cons (GroundsFrame.to hrx_g) hst)
                      obtain ⟨vc, hrc, hP⟩ := ih E fl' next _ _ P k ρ hfl'_le hElt hmlt' hsat hgm' hk hyes
                      refine ⟨vc, ?_, hP⟩
                      rw [reaches_iff_step]
                      simpa [mStep, mSettle_fork, mRule] using hrc

-- ================================================================
-- Evaluator-Map Validity Theorems (`Eval -> Eval` Morphisms)
-- ================================================================

def ValidMap (M : EvalMap) : Prop :=
  ∀ n E, SoundEval n E → SoundEval n (M E)

theorem sound_base (n : Nat) : SoundEval n E_base := sound_eval_all n E_base
theorem valid_with_subst (u : Nat) (val : Val) : ValidMap (withSubst u val) := fun n _ _ => sound_eval_all n _
theorem valid_with_eq (a b : Val) : ValidMap (withEq a b) := fun n _ _ => sound_eval_all n _
theorem valid_with_fact (f x ans : Val) : ValidMap (withFact f x ans) := fun n _ _ => sound_eval_all n _
theorem valid_with_tree_sym (u : Nat) : ValidMap (withTreeSym u) := fun n _ _ => sound_eval_all n _
theorem valid_with_data (P : Tree → Prop) (cs : List CaseBranch) (u : Nat) :
    ValidMap (withData P cs u) := fun n _ _ => sound_eval_all n _
theorem valid_with_abstract (u : Nat) : ValidMap (withAbstract u) := fun n _ _ => sound_eval_all n _
theorem valid_with_quot_sym (norm : Tree) (u : Nat) : ValidMap (withQuotSym norm u) := fun n _ _ => sound_eval_all n _
theorem valid_with_as (f : Tree) (A B : Tree → Prop) : ValidMap (withAs f A B) := fun n _ _ => sound_eval_all n _

-- Evaluator maps form a composable category of sound morphisms
theorem valid_map_id : ValidMap id := fun _ _ h => h
theorem valid_map_comp {M1 M2 : EvalMap} (h1 : ValidMap M1) (h2 : ValidMap M2) :
    ValidMap (fun E => M2 (M1 E)) := fun n E hE => h2 n (M1 E) (h1 n E hE)

-- Wall enforcement theorems (`withAbstract` and `withQuotSym` unconditionally reject wall violations)
theorem abstract_wall_blocks_app (u : Nat) (E : Eval) (fl next : Nat) (x : Val)
    (st : List VFrame) (k : Eval → Nat → Nat → Val → Res)
    (hnf : lookupFact (withAbstract u E) (Val.sym u) (resolveHead (withAbstract u E) x) = none)
    (hres : resolveHead (withAbstract u E) (Val.sym u) = Val.sym u) :
    runEv (withAbstract u E) (fl + 1) next (VMachine.run (Val.sym u) x st) k = Res.fault := by
  simp only [runEv]
  rw [hres, hnf]
  simp [isSym, withAbstract, hitsAppWall]

theorem quot_wall_blocks_tri (norm l s b : Tree) (u : Nat) (E : Eval) (fl next : Nat)
    (st : List VFrame) (k : Eval → Nat → Nat → Val → Res)
    (hne : Tree.fork (Tree.fork l s) b ≠ norm)
    (hnf : lookupFact (withQuotSym norm u E) (Val.conc (Tree.fork (Tree.fork l s) b)) (Val.sym u) = none)
    (hres_f : resolveHead (withQuotSym norm u E) (Val.conc (Tree.fork (Tree.fork l s) b)) =
      Val.conc (Tree.fork (Tree.fork l s) b))
    (hres_u : resolveHead (withQuotSym norm u E) (Val.sym u) = Val.sym u) :
    runEv (withQuotSym norm u E) (fl + 1) next
      (VMachine.run (Val.conc (Tree.fork (Tree.fork l s) b)) (Val.sym u) st) k = Res.fault := by
  have hbeq : (Val.conc (Tree.fork (Tree.fork l s) b) == Val.conc norm) = false := by
    apply beq_false_of_ne
    intro h; injection h with h2; exact hne h2
  simp only [runEv]
  rw [hres_f, hres_u, hnf]
  simp [isSym, vIsLeaf, vIsStem, vFst, withQuotSym, hitsTriWall, hbeq]

-- ================================================================
-- 7. Recursive `Pi` Soundness (`with_rec`), Cut (`as`), & Global Soundness
-- ================================================================

-- Total recursive validity via `lexLt_wf`:
-- Any k-ary function `f` whose body is sound whenever recursive calls are made on `lexLt`-smaller arguments
-- is semantically total and type-preserving on ALL k-tuples!
theorem valid_with_rec_total (k : Nat) (P : List Tree → Prop) (Q : List Tree → Tree → Prop)
    (f : List Tree → Tree → Prop)
    (hstep : ∀ xs, xs.length = k → P xs →
      (∀ ys, LexRelK k ys xs → P ys → ∃ v, f ys v ∧ Q ys v) →
      ∃ v, f xs v ∧ Q xs v) :
    ∀ xs, xs.length = k → P xs → ∃ v, f xs v ∧ Q xs v := by
  intro xs
  refine WellFounded.induction (C := fun xs => xs.length = k → P xs → ∃ v, f xs v ∧ Q xs v) (lexLt_wf k) xs ?_
  intro xs ih hlen hP
  exact hstep xs hlen hP (fun ys hlt hPy => ih ys hlt hlt.1 hPy)

-- RTL variant via `lexLt_rtl_wf`
theorem valid_with_rec_total_rtl (k : Nat) (P : List Tree → Prop) (Q : List Tree → Tree → Prop)
    (f : List Tree → Tree → Prop)
    (hstep : ∀ xs, xs.length = k → P xs →
      (∀ ys, LexRelRtlK k ys xs → P ys → ∃ v, f ys v ∧ Q ys v) →
      ∃ v, f xs v ∧ Q xs v) :
    ∀ xs, xs.length = k → P xs → ∃ v, f xs v ∧ Q xs v := by
  intro xs
  refine WellFounded.induction (C := fun xs => xs.length = k → P xs → ∃ v, f xs v ∧ Q xs v) (lexLt_rtl_wf k) xs ?_
  intro xs ih hlen hP
  exact hstep xs hlen hP (fun ys hlt hPy => ih ys hlt hlt.1 hPy)

-- Partial recursive validity (`PartialPi`): step-indexed safety (if `f x` terminates in `n` steps, result satisfies `B`)
theorem valid_with_rec_partial (A B : Tree → Prop) (f : Tree)
    (hstep : ∀ n, (∀ k < n, ∀ x v, A x → mAdvance k (mStart f x) = Machine.done v → B v) →
                  ∀ x v, A x → mAdvance n (mStart f x) = Machine.done v → B v) :
    ∀ x v, A x → EvalsTo f x v → B v := by
  intro x v hA ⟨n, hn⟩
  have hall : ∀ n, ∀ x v, A x → mAdvance n (mStart f x) = Machine.done v → B v := by
    intro n
    refine Nat.strongRecOn n ?_
    intro m ih
    exact hstep m ih
  exact hall n x v hA hn

-- Cut combinator (`asComb`) semantic soundness:
-- If `f` semantically inhabits `A → B`, then `asComb T f` semantically inhabits `A → B`!
theorem valid_as_cut (T f : Tree) (A B : Tree → Prop)
    (hf : ∀ x, A x → ∃ y, EvalsTo f x y ∧ B y) :
    ∀ x, A x → ∃ y, EvalsTo (asComb T f) x y ∧ B y := by
  intro x hx
  obtain ⟨y, hev, hB⟩ := hf x hx
  exact ⟨y, (asComb_evals_iff T f x y).mpr hev, hB⟩

-- Core type language & Global Soundness (`checkTy = yes → ¬ Refuted`)
inductive Ty : Type where
  | anyT    : Ty
  | treeT   : Ty
  | dataT   : (Tree → Prop) → List CaseBranch → Ty
  | piT     : Ty → Ty → Ty
  | partialPiT : Ty → Ty → Ty
  | sigmaT  : Ty → Ty → Ty
  | refineT : Ty → (Tree → Prop) → Ty
  | eqT     : Tree → Tree → Ty

def SemInhab : Tree → Ty → Prop
  | _, Ty.anyT            => True
  | _, Ty.treeT           => True
  | v, Ty.dataT P _       => P v
  | f, Ty.piT A B         => ∀ x, SemInhab x A → ∃ y, EvalsTo f x y ∧ SemInhab y B
  | f, Ty.partialPiT A B  => ∀ x y, SemInhab x A → EvalsTo f x y → SemInhab y B
  | p, Ty.sigmaT A B      => ∃ a b, p = Tree.fork a b ∧ SemInhab a A ∧ SemInhab b B
  | v, Ty.refineT A P     => SemInhab v A ∧ P v
  | v, Ty.eqT a b         => v = Tree.leaf ∧ a = b

def Refuted : Tree → Ty → Prop
  | _, Ty.anyT            => False
  | _, Ty.treeT           => False
  | v, Ty.dataT P _       => ¬ P v
  | f, Ty.piT A B         => ∃ x, SemInhab x A ∧ (¬ ∃ y, EvalsTo f x y ∧ SemInhab y B)
  | f, Ty.partialPiT A B  => ∃ x y, SemInhab x A ∧ EvalsTo f x y ∧ ¬ SemInhab y B
  | p, Ty.sigmaT A B      => ¬ (∃ a b, p = Tree.fork a b ∧ SemInhab a A ∧ SemInhab b B)
  | v, Ty.refineT A P     => ¬ (SemInhab v A ∧ P v)
  | v, Ty.eqT a b         => ¬ (v = Tree.leaf ∧ a = b)

theorem sem_inhab_not_refuted (v : Tree) (T : Ty) (h : SemInhab v T) : ¬ Refuted v T := by
  cases T with
  | anyT => exact id
  | treeT => exact id
  | dataT P cs => intro hr; exact hr h
  | piT A B =>
    intro ⟨x, hA, hbad⟩
    exact hbad (h x hA)
  | partialPiT A B =>
    intro ⟨x, y, hA, hev, hbad⟩
    exact hbad (h x y hA hev)
  | sigmaT A B => intro hr; exact hr h
  | refineT A P => intro hr; exact hr h
  | eqT a b => intro hr; exact hr h

-- Global soundness corollary for checking a total function `f : A → B` with `runEv` over `E_base`
theorem global_soundness_pi (fuel : Nat) (f : Tree) (A B : Ty) (cs : List CaseBranch)
    (hcov : Covers (fun x => SemInhab x A) cs)
    (kB : Eval → Nat → Nat → Val → Res)
    (hkB : ∀ E' fl' next' v_s ρ' v_c, EnvSat ρ' E' → Grounds ρ' v_s v_c → kB E' fl' next' v_s = Res.yes → SemInhab v_c B)
    (hchk : runEv (withData (fun x => SemInhab x A) cs 0 E_base) fuel 1
              (VMachine.run (Val.conc f) (Val.sym 0) []) kB = Res.yes) :
    SemInhab f (Ty.piT A B) ∧ ¬ Refuted f (Ty.piT A B) := by
  have hsem : SemInhab f (Ty.piT A B) := by
    intro x hx
    let ρ : Nat → Tree := fun _ => x
    have hsat : EnvSat ρ (withData (fun y => SemInhab y A) cs 0 E_base) :=
      envSat_cons ⟨hx, hcov⟩ (envSat_base ρ)
    have hElt : evalLt 1 (withData (fun y => SemInhab y A) cs 0 E_base) := by
      intro l hl; simp [withData, E_base] at hl; subst hl; exact Nat.zero_lt_one
    have hmlt : machineLt 1 (VMachine.run (Val.conc f) (Val.sym 0) []) :=
      ⟨trivial, Nat.zero_lt_one, fun _ hz => by simp at hz⟩
    have hgm : GroundsMachine ρ (VMachine.run (Val.conc f) (Val.sym 0) []) (mStart f x) :=
      GroundsMachine.run (Grounds.conc f) (Grounds.sym 0) GroundsStack.nil
    have hcs : ContSound (fun y => SemInhab y B) 1 ρ kB :=
      fun E' fl' next' v_s ρ' v_c _ hE' hg hy => hkB E' fl' next' v_s ρ' v_c hE' hg hy
    exact sound_eval_all fuel _ fuel 1 _ _ _ _ ρ (Nat.le_refl _) hElt hmlt hsat hgm hcs hchk
  exact ⟨hsem, sem_inhab_not_refuted f (Ty.piT A B) hsem⟩

-- ================================================================
-- 8. Extensible `meta.ext` Layers: Usage, Effects, Sensitivity & Step Bounds
-- ================================================================

-- 8a. Substructural Usage Ledger (`usage_pi`: `AffineFn`, `LinearFn`, `GradedFn`)
structure UsageState where
  used : Nat
  live : Nat
  deriving DecidableEq, Repr

def usageTotal (st : UsageState) : Nat := st.used + st.live

def usageStep (maxU : Nat) (st : UsageState) (extraLive : Nat) : Option UsageState :=
  let nextUsed := st.used + 1 + extraLive
  if nextUsed ≤ maxU then some { used := nextUsed, live := 0 } else none

theorem usageStep_preserves_bound (maxU : Nat) (st st' : UsageState) (extra : Nat)
    (h : usageStep maxU st extra = some st') :
    st'.used ≤ maxU ∧ st.used < st'.used := by
  unfold usageStep at h
  dsimp only at h
  split at h
  · injection h with hs
    subst hs
    dsimp only
    constructor <;> omega
  · simp at h

def usageCheckFinal (minU maxU : Nat) (used live : Nat) : Bool :=
  (minU ≤ used + live) && (used + live ≤ maxU)

theorem valid_usage_bounds (minU maxU used live : Nat)
    (h : usageCheckFinal minU maxU used live = true) :
    minU ≤ used + live ∧ used + live ≤ maxU := by
  unfold usageCheckFinal at h
  simp only [Bool.and_eq_true, decide_eq_true_eq] at h
  exact h

-- Higher-order usage composition: if `g` uses its argument in `[min1, max1]` and caller uses `g`
-- in `[min2, max2]`, the composed usage count lies in `[min1 * min2, max1 * max2]`.
theorem valid_usage_ho_comp (min1 max1 min2 max2 u1 u2 : Nat)
    (h1 : min1 ≤ u1 ∧ u1 ≤ max1) (h2 : min2 ≤ u2 ∧ u2 ≤ max2) :
    min1 * min2 ≤ u1 * u2 ∧ u1 * u2 ≤ max1 * max2 := by
  exact ⟨Nat.mul_le_mul h1.1 h2.1, Nat.mul_le_mul h1.2 h2.2⟩

-- 8b. Stateful Capability / Effect Protocol (`effect_pi` / `effect_fn`)
inductive EffOutcome (S : Type) where
  | ok  : S → EffOutcome S
  | err : EffOutcome S

inductive EffTrace {S A : Type} (step : S → A → EffOutcome S) : S → List A → S → Prop where
  | nil  (s : S) : EffTrace step s [] s
  | cons {s s1 s2 : S} {a : A} {rest : List A} :
      step s a = EffOutcome.ok s1 →
      EffTrace step s1 rest s2 →
      EffTrace step s (a :: rest) s2

def checkEffTrace {S A : Type} (step : S → A → EffOutcome S) (post : S → Bool) : S → List A → Bool
  | s, [] => post s
  | s, a :: rest =>
    match step s a with
    | EffOutcome.ok s1 => checkEffTrace step post s1 rest
    | EffOutcome.err   => false

theorem valid_effect_protocol {S A : Type} (step : S → A → EffOutcome S) (post : S → Bool)
    (init : S) (calls : List A)
    (h : checkEffTrace step post init calls = true) :
    ∃ fin, EffTrace step init calls fin ∧ post fin = true := by
  induction calls generalizing init with
  | nil => exact ⟨init, EffTrace.nil init, h⟩
  | cons a rest ih =>
    simp only [checkEffTrace] at h
    cases hs : step init a with
    | err => rw [hs] at h; simp at h
    | ok s1 =>
      rw [hs] at h
      obtain ⟨fin, htr, hpost⟩ := ih s1 h
      exact ⟨fin, EffTrace.cons hs htr, hpost⟩

-- 8c. Graded Lipschitz Sensitivity (`sensitive_nat`: Reed & Pierce's Fuzz)
def natDist (a b : Nat) : Nat := if a ≤ b then b - a else a - b

def Lipschitz (r : Nat) (f : Nat → Nat) : Prop :=
  ∀ x y, natDist (f x) (f y) ≤ r * natDist x y

theorem natDist_symm (a b : Nat) : natDist a b = natDist b a := by
  unfold natDist; split <;> split <;> omega

theorem natDist_tri (a b c : Nat) : natDist a c ≤ natDist a b + natDist b c := by
  unfold natDist; split <;> split <;> split <;> omega

theorem natDist_add_le (a1 a2 b1 b2 : Nat) :
    natDist (a1 + b1) (a2 + b2) ≤ natDist a1 a2 + natDist b1 b2 := by
  unfold natDist; split <;> split <;> split <;> omega

theorem lipschitz_const (c : Nat) : Lipschitz 0 (fun _ => c) := by
  intro x y; simp [natDist]

theorem lipschitz_id : Lipschitz 1 (fun x => x) := by
  intro x y; simp

theorem lipschitz_succ {r : Nat} {f : Nat → Nat} (hf : Lipschitz r f) :
    Lipschitz r (fun x => f x + 1) := by
  intro x y
  have h1 : natDist (f x + 1) (f y + 1) = natDist (f x) (f y) := by
    unfold natDist; split <;> split <;> omega
  rw [h1]; exact hf x y

theorem lipschitz_pred {r : Nat} {f : Nat → Nat} (hf : Lipschitz r f) :
    Lipschitz r (fun x => f x - 1) := by
  intro x y
  have h1 : natDist (f x - 1) (f y - 1) ≤ natDist (f x) (f y) := by
    unfold natDist; split <;> split <;> omega
  exact Nat.le_trans h1 (hf x y)

theorem lipschitz_add {r1 r2 : Nat} {f g : Nat → Nat}
    (hf : Lipschitz r1 f) (hg : Lipschitz r2 g) :
    Lipschitz (r1 + r2) (fun x => f x + g x) := by
  intro x y
  have h1 := natDist_add_le (f x) (f y) (g x) (g y)
  have h2 := Nat.add_le_add (hf x y) (hg x y)
  rw [Nat.add_mul]
  exact Nat.le_trans h1 h2

-- Higher-order sensitivity composition (justifying `sens_asm` preserving grade `r`):
theorem lipschitz_comp {r1 r2 : Nat} {f g : Nat → Nat}
    (hf : Lipschitz r1 f) (hg : Lipschitz r2 g) :
    Lipschitz (r1 * r2) (fun x => f (g x)) := by
  intro x y
  have h1 := hf (g x) (g y)
  have h2 := Nat.mul_le_mul_left r1 (hg x y)
  rw [← Nat.mul_assoc] at h2
  exact Nat.le_trans h1 h2

theorem lipschitz_weaken {r1 r2 : Nat} {f : Nat → Nat}
    (hle : r1 ≤ r2) (hf : Lipschitz r1 f) : Lipschitz r2 f := by
  intro x y
  exact Nat.le_trans (hf x y) (Nat.mul_le_mul_right _ hle)

-- 8d. Step-Bounded Totality (`bounded_pi` / `cost_t`)
def BoundedInhab (A B : Tree → Prop) (bound : Tree → Nat) (f : Tree) : Prop :=
  ∀ x, A x → ∃ v, mAdvance (bound x) (mStart f x) = Machine.done v ∧ B v

theorem valid_bounded_implies_sem (A B : Tree → Prop) (bound : Tree → Nat) (f : Tree)
    (hb : BoundedInhab A B bound f) :
    ∀ x, A x → ∃ v, EvalsTo f x v ∧ B v := by
  intro x hx
  obtain ⟨v, hm, hB⟩ := hb x hx
  exact ⟨v, ⟨bound x, hm⟩, hB⟩

-- Higher-order bounded composition (justifying `bounded_pi_asm` preserving step budget):
theorem valid_bounded_comp (A B C : Tree → Prop) (bf bg : Tree → Nat) (f g : Tree)
    (hf : BoundedInhab A B bf f) (hg : BoundedInhab B C bg g) :
    ∀ x, A x → ∃ y z, mAdvance (bf x) (mStart f x) = Machine.done y ∧
      mAdvance (bg y) (mStart g y) = Machine.done z ∧ C z := by
  intro x hx
  obtain ⟨y, hfy, hBy⟩ := hf x hx
  obtain ⟨z, hgz, hCz⟩ := hg y hBy
  exact ⟨y, z, hfy, hgz, hCz⟩

-- ================================================================
-- 9. Stratified Cumulative Universes (`Type_0 : Type_1 : ...`)
-- ================================================================

structure UnivType where
  level : Nat
  sem   : Tree → Prop

def InUniv (lvl : Nat) (U : UnivType) : Prop := U.level ≤ lvl

def universeTy (lvl : Nat) : UnivType :=
  { level := lvl + 1, sem := fun _ => True }

def forallAtLevel (lvl : Nat) (bodySem : Tree → Prop) : UnivType :=
  { level := lvl + 1, sem := bodySem }

-- Cumulativity: `Type_i ⊆ Type_j` whenever `i ≤ j`
theorem univ_cumulative {i j : Nat} {U : UnivType} (hij : i ≤ j) (h : InUniv i U) :
    InUniv j U := Nat.le_trans h hij

-- Stratified hierarchy: `Type_i : Type_{i+1}`
theorem univ_in_succ (i : Nat) : InUniv (i + 1) (universeTy i) := Nat.le_refl _

-- Girard's paradox prevention: `¬ (Type_i : Type_i)`
theorem no_self_universe (i : Nat) : ¬ InUniv i (universeTy i) := by
  simp only [InUniv, universeTy]
  omega

-- Polymorphic quantification over `Type_i` lives strictly in `Type_{i+1}` (not `Type_i`)
theorem forall_at_in_succ (i : Nat) (sem : Tree → Prop) :
    InUniv (i + 1) (forallAtLevel i sem) := Nat.le_refl _

theorem forall_at_not_below (i : Nat) (sem : Tree → Prop) :
    ¬ InUniv i (forallAtLevel i sem) := by
  simp only [InUniv, forallAtLevel]
  omega

-- ================================================================
-- 10. Callable-Type Equivalence (`drive_type`) & Refuter Soundness (`refute_kit`)
-- ================================================================

def isYesBool : Res → Bool
  | Res.yes => true
  | _       => false

def driveType (chk : Tree → Res) (v : Tree) : Bool := isYesBool (chk v)

-- Goal 4 callable-type equivalence: `T(v) = true ↔ chk(v) = yes`
theorem drive_type_iff (chk : Tree → Res) (v : Tree) :
    driveType chk v = true ↔ chk v = Res.yes := by
  unfold driveType isYesBool
  cases chk v <;> simp

-- Refuter sweep over any finite candidate list `tried`
def refuteSweep (testCand : Tree → Option Tree) : List Tree → Option Tree
  | []        => none
  | c :: rest =>
    match testCand c with
    | some witness => some witness
    | none         => refuteSweep testCand rest

-- Soundness against `refute_kit`: if every concrete candidate is accepted (never faults),
-- then `refuteSweep` returns `none` for EVERY candidate list `tried`!
theorem refute_kit_never_faults (testCand : Tree → Option Tree)
    (hno : ∀ c, testCand c = none) (tried : List Tree) :
    refuteSweep testCand tried = none := by
  induction tried with
  | nil => rfl
  | cons c rest ih => simp [refuteSweep, hno c, ih]

theorem check_implies_refute_sweep_none (fuel : Nat) (f : Tree) (A B : Ty) (cs : List CaseBranch)
    (hcov : Covers (fun x => SemInhab x A) cs)
    (kB : Eval → Nat → Nat → Val → Res)
    (hkB : ∀ E' fl' next' v_s ρ' v_c, EnvSat ρ' E' → Grounds ρ' v_s v_c → kB E' fl' next' v_s = Res.yes → SemInhab v_c B)
    (hchk : runEv (withData (fun x => SemInhab x A) cs 0 E_base) fuel 1
              (VMachine.run (Val.conc f) (Val.sym 0) []) kB = Res.yes)
    (testCand : Tree → Option Tree)
    (hsound_ref : ∀ c w, testCand c = some w → SemInhab c A ∧ ¬ (∃ y, EvalsTo f c y ∧ SemInhab y B))
    (tried : List Tree) :
    refuteSweep testCand tried = none := by
  have ⟨hsem, _⟩ := global_soundness_pi fuel f A B cs hcov kB hkB hchk
  apply refute_kit_never_faults
  intro c
  cases ht : testCand c with
  | none => rfl
  | some w =>
    obtain ⟨hcA, hbad⟩ := hsound_ref c w ht
    exact absurd (hsem c hcA) hbad

end DispSound

-- Verify zero custom axioms / zero sorry!
#print axioms DispSound.asComb_evals_iff
#print axioms DispSound.strictSubterm_wf
#print axioms DispSound.lexLt_wf
#print axioms DispSound.lexLt_rtl_wf
#print axioms DispSound.split_branch_covers
#print axioms DispSound.sound_eval_all
#print axioms DispSound.valid_with_rec_total
#print axioms DispSound.valid_as_cut
#print axioms DispSound.global_soundness_pi
#print axioms DispSound.valid_usage_ho_comp
#print axioms DispSound.valid_effect_protocol
#print axioms DispSound.lipschitz_comp
#print axioms DispSound.valid_bounded_comp
#print axioms DispSound.no_self_universe
#print axioms DispSound.drive_type_iff
#print axioms DispSound.check_implies_refute_sweep_none
