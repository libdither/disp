/-
  Disp Verified Seed (`T_0`): Concrete Tree Calculus & Abstract Machine (Lean 4)
  ==============================================================================
  Self-contained (Init-only, zero Mathlib, zero sorry, zero axioms).

  Defines the exact operational semantics of Disp's tree calculus (`Tree`,
  `Frame`, `Machine`, `mDeliver`, `mSettle`, `mRule`, `mStep`, `mAdvance`,
  `Reaches`, `EvalsTo`) together with determinism (`mAdvance_det`),
  stack-composition (`reaches_append_iff`), and the big-step reduction rules
  used by reverse-HOAS lifting in `Proofs.lean`.
-/

namespace DispCore

inductive Tree : Type where
  | leaf : Tree
  | stem : Tree → Tree
  | fork : Tree → Tree → Tree
  deriving DecidableEq, Repr

def tTrue  : Tree := Tree.leaf
def tFalse : Tree := Tree.stem Tree.leaf

def natToTree : Nat → Tree
  | 0     => Tree.leaf
  | n + 1 => Tree.fork Tree.leaf (natToTree n)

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
  | leaf => cases b <;> simp [treeEq]
  | stem c ih => cases b <;> simp [treeEq, ih]
  | fork l r ihl ihr => cases b <;> simp [treeEq, ihl, ihr]

-- ================================================================
-- Abstract Machine (`mDeliver`, `mSettle`, `mRule`, `mStep`)
-- ================================================================

inductive Frame : Type where
  | to  : Tree → Frame
  | res : Tree → Frame
  | s   : Tree → Tree → Frame
  | fam : Tree → Tree → Frame
  deriving DecidableEq, Repr

inductive Machine : Type where
  | done : Tree → Machine
  | run  : Tree → Tree → List Frame → Machine
  deriving DecidableEq, Repr

def mStart (f x : Tree) : Machine := Machine.run f x []

def frameWeight : Frame → Nat
  | Frame.to _  => 1
  | Frame.res _ => 1
  | Frame.s _ _ | Frame.fam _ _ => 2

def stackWeight : List Frame → Nat
  | []      => 0
  | f :: fs => frameWeight f + stackWeight fs

def mDeliver (v : Tree) : List Frame → Machine
  | []                 => Machine.done v
  | Frame.to arg :: fs => Machine.run v arg fs
  | Frame.res fn :: fs => Machine.run fn v fs
  | Frame.fam f x :: fs => Machine.run f x (.to v :: fs)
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
    | res fn | fam _ fn =>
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

def EvalsTo2 (f x1 x2 v : Tree) : Prop :=
  ∃ r1, EvalsTo f x1 r1 ∧ EvalsTo r1 x2 v

def EvalsTo3 (f x1 x2 x3 v : Tree) : Prop :=
  ∃ r2, EvalsTo2 f x1 x2 r2 ∧ EvalsTo r2 x3 v

def EvalsTo4 (f x1 x2 x3 x4 v : Tree) : Prop :=
  ∃ r3, EvalsTo3 f x1 x2 x3 r3 ∧ EvalsTo r3 x4 v

def EvalsTo5 (f x1 x2 x3 x4 x5 v : Tree) : Prop :=
  ∃ r4, EvalsTo4 f x1 x2 x3 x4 r4 ∧ EvalsTo r4 x5 v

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

theorem evalsTo_det {f x v1 v2 : Tree}
    (h1 : EvalsTo f x v1) (h2 : EvalsTo f x v2) : v1 = v2 :=
  mAdvance_det h1 h2

-- ================================================================
-- Stack Composition (`appendStack`, `reaches_append_iff`)
-- ================================================================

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
    | res fn | fam _ fn => simp [mDeliver, appendStack]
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

theorem reaches_of_evalsTo (f x a : Tree) (cs : List Frame) (r : Tree)
    (he : EvalsTo f x a) (hd : Reaches (mDeliver a cs) r) :
    Reaches (Machine.run f x cs) r :=
  (reaches_append_iff (mStart f x) cs r).mpr ⟨a, he, hd⟩

-- ================================================================
-- Big-Step Tree-Calculus Rules (Foundation for Reverse-HOAS Lifting)
-- ================================================================

theorem evals_leaf (x : Tree) : EvalsTo Tree.leaf x (Tree.stem x) := by
  unfold EvalsTo mStart
  rw [← reaches_of_settle, mSettle_leaf]
  exact reaches_done (Tree.stem x)

theorem evals_stem (c x : Tree) : EvalsTo (Tree.stem c) x (Tree.fork c x) := by
  unfold EvalsTo mStart
  rw [← reaches_of_settle, mSettle_stem]
  exact reaches_done (Tree.fork c x)

theorem evals_K (b x : Tree) : EvalsTo (Tree.fork Tree.leaf b) x b := by
  unfold EvalsTo mStart
  rw [reaches_iff_step]
  simpa [mStep, mSettle_fork, mRule, mDeliver] using reaches_done b

theorem evals_S_K {c b x w : Tree}
    (hc : EvalsTo c x (Tree.fork Tree.leaf w)) :
    EvalsTo (Tree.fork (Tree.stem c) b) x w := by
  unfold EvalsTo mStart
  rw [reaches_iff_step]
  simp only [mStep, mSettle_fork, mRule]
  cases c with
  | fork ca cv =>
    cases ca with
    | leaf =>
      have hv : cv = Tree.fork Tree.leaf w := evalsTo_det (evals_K cv x) hc
      subst hv
      simpa [mDeliver] using reaches_done w
    | _ =>
      exact reaches_of_evalsTo _ x (Tree.fork Tree.leaf w) [Frame.s b x] w hc
        (by simpa [mDeliver] using reaches_done w)
  | _ =>
    exact reaches_of_evalsTo _ x (Tree.fork Tree.leaf w) [Frame.s b x] w hc
      (by simpa [mDeliver] using reaches_done w)

private theorem deliver_S_step {b x v1 v2 r : Tree}
    (hb : EvalsTo b x v2) (ha : EvalsTo v1 v2 r) :
    Reaches (mDeliver v1 [Frame.s b x]) r := by
  cases v1 with
  | fork va vw =>
    cases va with
    | leaf =>
      have hr : r = vw := evalsTo_det ha (evals_K vw v2)
      subst hr
      simpa [mDeliver] using reaches_done r
    | _ =>
      cases b with
      | fork ba bu =>
        cases ba with
        | leaf =>
          have hv2 : v2 = bu := evalsTo_det hb (evals_K bu x)
          subst hv2
          simpa [mDeliver, EvalsTo, mStart] using ha
        | _ => exact reaches_of_evalsTo _ x v2 [Frame.res _] r hb (by simpa [mDeliver, EvalsTo, mStart] using ha)
      | _ => exact reaches_of_evalsTo _ x v2 [Frame.res _] r hb (by simpa [mDeliver, EvalsTo, mStart] using ha)
  | _ =>
    cases b with
    | fork ba bu =>
      cases ba with
      | leaf =>
        have hv2 : v2 = bu := evalsTo_det hb (evals_K bu x)
        subst hv2
        simpa [mDeliver, EvalsTo, mStart] using ha
      | _ => exact reaches_of_evalsTo _ x v2 [Frame.res _] r hb (by simpa [mDeliver, EvalsTo, mStart] using ha)
    | _ => exact reaches_of_evalsTo _ x v2 [Frame.res _] r hb (by simpa [mDeliver, EvalsTo, mStart] using ha)

theorem evals_S {c b x v1 v2 r : Tree}
    (hc : EvalsTo c x v1) (hb : EvalsTo b x v2) (ha : EvalsTo v1 v2 r) :
    EvalsTo (Tree.fork (Tree.stem c) b) x r := by
  unfold EvalsTo mStart
  rw [reaches_iff_step]
  simp only [mStep, mSettle_fork, mRule]
  cases c with
  | fork ca cv =>
    cases ca with
    | leaf =>
      have hv1 : v1 = cv := evalsTo_det hc (evals_K cv x)
      subst hv1
      have hd := deliver_S_step hb ha
      cases v1 with
      | fork va vw =>
        cases va <;> simpa [mDeliver] using hd
      | _ => simpa [mDeliver] using hd
    | _ =>
      exact reaches_of_evalsTo _ x v1 [Frame.s b x] r hc (deliver_S_step hb ha)
  | _ =>
    exact reaches_of_evalsTo _ x v1 [Frame.s b x] r hc (deliver_S_step hb ha)

theorem evals_triage_leaf (l s b : Tree) :
    EvalsTo (Tree.fork (Tree.fork l s) b) Tree.leaf l := by
  unfold EvalsTo mStart
  rw [reaches_iff_step]
  simpa [mStep, mSettle_fork, mRule, mDeliver] using reaches_done l

theorem evals_triage_stem {l s b c r : Tree}
    (h : EvalsTo s c r) :
    EvalsTo (Tree.fork (Tree.fork l s) b) (Tree.stem c) r := by
  unfold EvalsTo mStart
  rw [reaches_iff_step]
  exact h

theorem evals_triage_fork {l s b u v w r : Tree}
    (h1 : EvalsTo b u w) (h2 : EvalsTo w v r) :
    EvalsTo (Tree.fork (Tree.fork l s) b) (Tree.fork u v) r := by
  unfold EvalsTo mStart
  rw [reaches_iff_step]
  exact reaches_of_evalsTo b u w [Frame.to v] r h1 (by simpa [mDeliver, EvalsTo, mStart] using h2)

end DispCore
