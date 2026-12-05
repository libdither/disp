/-
  Disp Verified Seed (`T_0`): what the checker's helper functions mean (Lean 4)
  ============================================================================
  Works on the host functions of `SeedLift.lean` (the `*_m` models), never on trees.

  A symbolic value (`Val`) stands for a concrete tree once every symbol is given one:
  `Den ρ v t` says value `v` denotes tree `t` under the grounding `ρ` (symbol `i` is the
  `i`-th entry of `ρ`). `EnvSat ρ n env` says `ρ` makes every assumption recorded in `env`
  true, with the function assumptions read at level `n` (see `Sem.lean`).
-/
import Tree
import SeedTree
import Lift
import SeedLift
import Spec
import Sem

set_option maxRecDepth 10000

namespace DispSeed
open SeedTree SeedLift

local notation "N1" => Tree.fork Tree.leaf Tree.leaf
local notation "N2" => Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)
local notation "N3" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))
local notation "N4" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))
local notation "N5" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))
local notation "N6" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))
local notation "N7" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))
local notation "N8" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))
local notation "N9" => natToTree 9
local notation "N10" => natToTree 10
local notation "N11" => natToTree 11
local notation "N12" => natToTree 12
local notation "N13" => natToTree 13
local notation "N14" => natToTree 14

-- ================================================================
-- Booleans and selection
-- ================================================================

theorem selT_cases {c a b r : Tree} (h : selT c a b = r) :
    (c = Tree.leaf ∧ a = r) ∨ (c ≠ Tree.leaf ∧ b = r) := by
  cases c with
  | leaf => exact Or.inl ⟨rfl, h⟩
  | stem _ => exact Or.inr ⟨fun e => Tree.noConfusion e, h⟩
  | fork _ _ => exact Or.inr ⟨fun e => Tree.noConfusion e, h⟩

theorem selT_pos {c a b : Tree} (h : c = Tree.leaf) : selT c a b = a := by
  subst h; rfl

theorem selT_neg {c a b : Tree} (h : c ≠ Tree.leaf) : selT c a b = b := by
  cases c with
  | leaf => exact absurd rfl h
  | stem _ => rfl
  | fork _ _ => rfl

theorem selT_ind {P : Tree → Prop} {c a b : Tree}
    (h1 : c = Tree.leaf → P a) (h2 : c ≠ Tree.leaf → P b) : P (selT c a b) := by
  cases c with
  | leaf => exact h1 rfl
  | stem _ => exact h2 (fun e => Tree.noConfusion e)
  | fork _ _ => exact h2 (fun e => Tree.noConfusion e)

theorem and_inv {c x : Tree} (h : selT c x (Tree.stem Tree.leaf) = Tree.leaf) :
    c = Tree.leaf ∧ x = Tree.leaf := by
  cases c with
  | leaf => exact ⟨rfl, h⟩
  | stem _ => exact Tree.noConfusion h
  | fork _ _ => exact Tree.noConfusion h

theorem or_inv {c x : Tree} (h : selT c Tree.leaf x = Tree.leaf) :
    c = Tree.leaf ∨ x = Tree.leaf := by
  cases c with
  | leaf => exact Or.inl rfl
  | stem _ => exact Or.inr h
  | fork _ _ => exact Or.inr h

theorem not_inv {c : Tree} (h : selT c (Tree.stem Tree.leaf) Tree.leaf = Tree.leaf) :
    c ≠ Tree.leaf := by
  cases c with
  | leaf => exact Tree.noConfusion h
  | stem _ => exact fun e => Tree.noConfusion e
  | fork _ _ => exact fun e => Tree.noConfusion e

/-- `not(c)` is false, so `c` holds. -/
theorem not_false_inv {c : Tree} (h : selT c (Tree.stem Tree.leaf) Tree.leaf ≠ Tree.leaf) :
    c = Tree.leaf := by
  cases c with
  | leaf => rfl
  | stem _ => exact absurd rfl h
  | fork _ _ => exact absurd rfl h

theorem is_leaf_inv {v : Tree} (h : is_leaf_m v = Tree.leaf) : v = Tree.leaf := by
  cases v with
  | leaf => rfl
  | stem _ => exact Tree.noConfusion h
  | fork _ _ => exact Tree.noConfusion h

theorem is_stem_inv {v : Tree} (h : is_stem_m v = Tree.leaf) : ∃ c, v = Tree.stem c := by
  cases v with
  | leaf => exact Tree.noConfusion h
  | stem c => exact ⟨c, rfl⟩
  | fork _ _ => exact Tree.noConfusion h

theorem is_fork_inv {v : Tree} (h : is_fork_m v = Tree.leaf) : ∃ a b, v = Tree.fork a b := by
  cases v with
  | leaf => exact Tree.noConfusion h
  | stem _ => exact Tree.noConfusion h
  | fork a b => exact ⟨a, b, rfl⟩

theorem tree_eq_refl : ∀ a, tree_eq_m a a = Tree.leaf := by
  intro a
  induction a with
  | leaf => rfl
  | stem xs ih => exact ih
  | fork xl xr ihl ihr =>
    show selT (tree_eq_m xl xl) (tree_eq_m xr xr) (Tree.stem Tree.leaf) = Tree.leaf
    rw [ihl, ihr]; rfl

theorem tree_eq_inv : ∀ a b, tree_eq_m a b = Tree.leaf → a = b := by
  intro a
  induction a with
  | leaf =>
    intro b h
    exact (is_leaf_inv h).symm
  | stem xs ih =>
    intro b h
    cases b with
    | leaf => exact Tree.noConfusion h
    | stem c => rw [ih c h]
    | fork _ _ => exact Tree.noConfusion h
  | fork xl xr ihl ihr =>
    intro b h
    cases b with
    | leaf => exact Tree.noConfusion h
    | stem _ => exact Tree.noConfusion h
    | fork u w =>
      obtain ⟨h1, h2⟩ := and_inv (c := tree_eq_m xl u) (x := tree_eq_m xr w) h
      rw [ihl u h1, ihr w h2]

theorem tree_eq_bool : ∀ a b, tree_eq_m a b = Tree.leaf ∨ tree_eq_m a b = Tree.stem Tree.leaf := by
  intro a
  induction a with
  | leaf =>
    intro b
    cases b with
    | leaf => exact Or.inl rfl
    | stem _ => exact Or.inr rfl
    | fork _ _ => exact Or.inr rfl
  | stem xs ih =>
    intro b
    cases b with
    | leaf => exact Or.inr rfl
    | stem c => exact ih c
    | fork _ _ => exact Or.inr rfl
  | fork xl xr ihl ihr =>
    intro b
    cases b with
    | leaf => exact Or.inr rfl
    | stem _ => exact Or.inr rfl
    | fork u w =>
      show selT (tree_eq_m xl u) (tree_eq_m xr w) (Tree.stem Tree.leaf) = Tree.leaf ∨
        selT (tree_eq_m xl u) (tree_eq_m xr w) (Tree.stem Tree.leaf) = Tree.stem Tree.leaf
      rcases ihl u with h | h
      · rw [h]; exact ihr w
      · rw [h]; exact Or.inr rfl

theorem tree_eq_ne {a b : Tree} (h : a ≠ b) : tree_eq_m a b = Tree.stem Tree.leaf := by
  rcases tree_eq_bool a b with h1 | h1
  · exact absurd (tree_eq_inv a b h1) h
  · exact h1

-- ================================================================
-- Groundings and denotation of symbolic values
-- ================================================================

/-- Symbol `u` (a numeral) is the `u`-th entry of the grounding. -/
def symAt : List Tree → Tree → Option Tree
  | [], _ => none
  | a :: r, u =>
    match u with
    | Tree.leaf => some a
    | Tree.fork Tree.leaf u' => symAt r u'
    | _ => none

/-- The next unused symbol. -/
def lenT : List Tree → Tree
  | [] => Tree.leaf
  | _ :: r => Tree.fork Tree.leaf (lenT r)

theorem symAt_append : ∀ (ρ : List Tree) (u : Tree) (e : List Tree) (t : Tree),
    symAt ρ u = some t → symAt (ρ ++ e) u = some t := by
  intro ρ
  induction ρ with
  | nil => intro u e t h; cases h
  | cons a r ih =>
    intro u e t h
    cases u with
    | leaf => exact h
    | stem _ => cases h
    | fork x u' =>
      cases x with
      | leaf => exact ih u' e t h
      | stem _ => cases h
      | fork _ _ => cases h

theorem symAt_len : ∀ (ρ : List Tree) (a : Tree) (e : List Tree),
    symAt (ρ ++ a :: e) (lenT ρ) = some a := by
  intro ρ
  induction ρ with
  | nil => intro a e; rfl
  | cons _ r ih => intro a e; exact ih a e

theorem symAt_len1 : ∀ (ρ : List Tree) (a b : Tree) (e : List Tree),
    symAt (ρ ++ a :: b :: e) (Tree.fork Tree.leaf (lenT ρ)) = some b := by
  intro ρ
  induction ρ with
  | nil => intro a b e; rfl
  | cons _ r ih => intro a b e; exact ih a b e

theorem lenT_snoc : ∀ (ρ : List Tree) (a : Tree),
    lenT (ρ ++ [a]) = Tree.fork Tree.leaf (lenT ρ) := by
  intro ρ
  induction ρ with
  | nil => intro a; rfl
  | cons _ r ih => intro a; show Tree.fork Tree.leaf (lenT (r ++ [a])) = _; rw [ih]; rfl

theorem lenT_snoc2 : ∀ (ρ : List Tree) (a b : Tree),
    lenT (ρ ++ [a, b]) = Tree.fork Tree.leaf (Tree.fork Tree.leaf (lenT ρ)) := by
  intro ρ
  induction ρ with
  | nil => intro a b; rfl
  | cons _ r ih => intro a b; show Tree.fork Tree.leaf (lenT (r ++ [a, b])) = _; rw [ih]; rfl

def Ext (ρ ρ' : List Tree) : Prop := ∃ e, ρ' = ρ ++ e

theorem ext_refl (ρ : List Tree) : Ext ρ ρ := ⟨[], (List.append_nil ρ).symm⟩

theorem ext_app (ρ e : List Tree) : Ext ρ (ρ ++ e) := ⟨e, rfl⟩

theorem ext_trans {ρ1 ρ2 ρ3 : List Tree} (h1 : Ext ρ1 ρ2) (h2 : Ext ρ2 ρ3) : Ext ρ1 ρ3 := by
  obtain ⟨e1, rfl⟩ := h1
  obtain ⟨e2, rfl⟩ := h2
  exact ⟨e1 ++ e2, List.append_assoc _ _ _⟩

/-- `Den ρ v t`: the symbolic value `v` denotes the tree `t` under grounding `ρ`. -/
inductive Den (ρ : List Tree) : Tree → Tree → Prop where
  | conc (t : Tree) : Den ρ (Tree.stem t) t
  | stemv {c t : Tree} : Den ρ c t → Den ρ (Tree.fork Tree.leaf c) (Tree.stem t)
  | forkv {l r a b : Tree} : Den ρ l a → Den ρ r b →
      Den ρ (Tree.fork N1 (Tree.fork l r)) (Tree.fork a b)
  | sym {u t : Tree} : symAt ρ u = some t → Den ρ (Tree.fork N2 u) t
  | call {f x tf tx t : Tree} : Den ρ f tf → Den ρ x tx → EvalsTo tf tx t →
      Den ρ (Tree.fork N3 (Tree.fork f x)) t

theorem den_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {v t : Tree} (h : Den ρ v t) : Den ρ' v t := by
  obtain ⟨e, rfl⟩ := he
  induction h with
  | conc t => exact Den.conc t
  | stemv _ ih => exact Den.stemv ih
  | forkv _ _ ih1 ih2 => exact Den.forkv ih1 ih2
  | sym h => exact Den.sym (symAt_append _ _ _ _ h)
  | call _ _ he ih1 ih2 => exact Den.call ih1 ih2 he

theorem den_det {ρ : List Tree} {v t1 : Tree} (h1 : Den ρ v t1) :
    ∀ {t2 : Tree}, Den ρ v t2 → t1 = t2 := by
  induction h1 with
  | conc t => intro t2 h2; cases h2; rfl
  | stemv _ ih =>
    intro t2 h2
    cases h2 with
    | stemv h2' => rw [ih h2']
  | forkv _ _ ih1 ih2 =>
    intro t2 h2
    cases h2 with
    | forkv ha hb => rw [ih1 ha, ih2 hb]
  | sym h =>
    intro t2 h2
    cases h2 with
    | sym h' => exact Option.some.inj (h.symm.trans h')
  | call _ _ he ih1 ih2 =>
    intro t2 h2
    cases h2 with
    | call hf hx he' =>
      have e1 := ih1 hf
      have e2 := ih2 hx
      subst e1; subst e2
      exact evalsTo_det he he'

theorem den_conc_inv {ρ : List Tree} {c t : Tree} (h : Den ρ (Tree.stem c) t) : t = c := by
  cases h; rfl

theorem den_stemv_inv {ρ : List Tree} {c t : Tree} (h : Den ρ (Tree.fork Tree.leaf c) t) :
    ∃ t', t = Tree.stem t' ∧ Den ρ c t' := by
  cases h with
  | stemv h' => exact ⟨_, rfl, h'⟩

theorem den_forkv_inv {ρ : List Tree} {p t : Tree} (h : Den ρ (Tree.fork N1 p) t) :
    ∃ l r a b, p = Tree.fork l r ∧ t = Tree.fork a b ∧ Den ρ l a ∧ Den ρ r b := by
  cases h with
  | forkv h1 h2 => exact ⟨_, _, _, _, rfl, rfl, h1, h2⟩

theorem den_sym_inv {ρ : List Tree} {u t : Tree} (h : Den ρ (Tree.fork N2 u) t) :
    symAt ρ u = some t := by
  cases h with
  | sym h' => exact h'

theorem den_call_inv {ρ : List Tree} {p t : Tree} (h : Den ρ (Tree.fork N3 p) t) :
    ∃ f x tf tx, p = Tree.fork f x ∧ Den ρ f tf ∧ Den ρ x tx ∧ EvalsTo tf tx t := by
  cases h with
  | call h1 h2 h3 => exact ⟨_, _, _, _, rfl, h1, h2, h3⟩

-- ================================================================
-- Shape tests on symbolic values
-- ================================================================

theorem v_is_stem_v_inv {v : Tree} (h : v_is_stem_v_m v = Tree.leaf) :
    ∃ c, v = Tree.fork Tree.leaf c := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl⟩ := is_fork_inv h1
  have e : a = Tree.leaf := tree_eq_inv _ _ h2
  subst e
  exact ⟨b, rfl⟩

theorem v_is_fork_v_inv {v : Tree} (h : v_is_fork_v_m v = Tree.leaf) :
    ∃ p, v = Tree.fork N1 p := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl⟩ := is_fork_inv h1
  have e : a = N1 := tree_eq_inv _ _ h2
  subst e
  exact ⟨b, rfl⟩

theorem v_is_sym_inv {v : Tree} (h : v_is_sym_m v = Tree.leaf) :
    ∃ u, v = Tree.fork N2 u := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl⟩ := is_fork_inv h1
  have e : a = N2 := tree_eq_inv _ _ h2
  subst e
  exact ⟨b, rfl⟩

theorem v_is_call_inv {v : Tree} (h : v_is_call_m v = Tree.leaf) :
    ∃ p, v = Tree.fork N3 p := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl⟩ := is_fork_inv h1
  have e : a = N3 := tree_eq_inv _ _ h2
  subst e
  exact ⟨b, rfl⟩

theorem v_is_leaf_sound {ρ : List Tree} {v t : Tree}
    (h : v_is_leaf_m v = Tree.leaf) (hd : Den ρ v t) : t = Tree.leaf := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨c, rfl⟩ := is_stem_inv h1
  have e : c = Tree.leaf := is_leaf_inv h2
  subst e
  exact den_conc_inv hd

theorem v_is_stem_sound {ρ : List Tree} {v t : Tree}
    (h : v_is_stem_m v = Tree.leaf) (hd : Den ρ v t) :
    ∃ c, t = Tree.stem c ∧ Den ρ (v_child_m v) c := by
  rcases or_inv h with h1 | h2
  · obtain ⟨c, rfl⟩ := v_is_stem_v_inv h1
    obtain ⟨t', rfl, hc⟩ := den_stemv_inv hd
    exact ⟨t', rfl, hc⟩
  · obtain ⟨h3, h4⟩ := and_inv h2
    obtain ⟨c, rfl⟩ := is_stem_inv h3
    obtain ⟨c', hc'⟩ := is_stem_inv h4
    have e : c = Tree.stem c' := hc'
    subst e
    have e2 := den_conc_inv hd
    subst e2
    exact ⟨c', rfl, Den.conc c'⟩

theorem v_is_fork_sound {ρ : List Tree} {v t : Tree}
    (h : v_is_fork_m v = Tree.leaf) (hd : Den ρ v t) :
    ∃ a b, t = Tree.fork a b ∧ Den ρ (v_left_m v) a ∧ Den ρ (v_right_m v) b := by
  rcases or_inv h with h1 | h2
  · obtain ⟨p, rfl⟩ := v_is_fork_v_inv h1
    obtain ⟨l, r, a, b, rfl, rfl, hl, hr⟩ := den_forkv_inv hd
    exact ⟨a, b, rfl, hl, hr⟩
  · obtain ⟨h3, h4⟩ := and_inv h2
    obtain ⟨c, rfl⟩ := is_stem_inv h3
    obtain ⟨a, b, hc'⟩ := is_fork_inv h4
    have e : c = Tree.fork a b := hc'
    subst e
    have e2 := den_conc_inv hd
    subst e2
    exact ⟨a, b, rfl, Den.conc a, Den.conc b⟩

theorem v_k_shaped_sound {ρ : List Tree} {v t : Tree}
    (h : v_k_shaped_m v = Tree.leaf) (hd : Den ρ v t) :
    ∃ w, t = Tree.fork Tree.leaf w ∧ Den ρ (v_right_m v) w := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl, hl, hr⟩ := v_is_fork_sound h1 hd
  have e := v_is_leaf_sound h2 hl
  subst e
  exact ⟨b, rfl, hr⟩

theorem den_v_stem {ρ : List Tree} {c t : Tree} (h : Den ρ c t) :
    Den ρ (v_stem_m c) (Tree.stem t) := by
  cases c with
  | leaf => cases h
  | stem c0 =>
    have e := den_conc_inv h
    subst e
    exact Den.conc _
  | fork a b => exact Den.stemv h

theorem den_v_fork {ρ : List Tree} {l r a b : Tree} (hl : Den ρ l a) (hr : Den ρ r b) :
    Den ρ (v_fork_m l r) (Tree.fork a b) := by
  cases l with
  | leaf => cases hl
  | stem l0 =>
    cases r with
    | leaf => cases hr
    | stem r0 =>
      have e1 := den_conc_inv hl
      have e2 := den_conc_inv hr
      subst e1; subst e2
      exact Den.conc _
    | fork _ _ => exact Den.forkv hl hr
  | fork _ _ => exact Den.forkv hl hr

-- ================================================================
-- Symbolic machine states and the concrete machine
-- ================================================================

inductive DenStack (ρ : List Tree) : Tree → List Frame → Prop where
  | nil : DenStack ρ Tree.leaf []
  | to {a ta st : Tree} {fs : List Frame} : Den ρ a ta → DenStack ρ st fs →
      DenStack ρ (Tree.fork (Tree.fork Tree.leaf a) st) (Frame.to ta :: fs)
  | res {fn tfn st : Tree} {fs : List Frame} : Den ρ fn tfn → DenStack ρ st fs →
      DenStack ρ (Tree.fork (Tree.fork N1 fn) st) (Frame.res tfn :: fs)
  | s {b x tb tx st : Tree} {fs : List Frame} : Den ρ b tb → Den ρ x tx → DenStack ρ st fs →
      DenStack ρ (Tree.fork (Tree.fork N2 (Tree.fork b x)) st) (Frame.s tb tx :: fs)

inductive DenMach (ρ : List Tree) : Tree → Machine → Prop where
  | done {v t : Tree} : Den ρ v t → DenMach ρ (Tree.fork Tree.leaf v) (Machine.done t)
  | run {f x st tf tx : Tree} {fs : List Frame} : Den ρ f tf → Den ρ x tx → DenStack ρ st fs →
      DenMach ρ (Tree.fork N1 (Tree.fork f (Tree.fork x st))) (Machine.run tf tx fs)

/-- The symbolic machine `mach` stands for a concrete machine that ends where `M` ends. -/
def Sim (ρ : List Tree) (mach : Tree) (M : Machine) : Prop :=
  ∃ M', DenMach ρ mach M' ∧ ∀ r, Reaches M' r → Reaches M r

theorem denStack_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {st : Tree} {fs : List Frame}
    (h : DenStack ρ st fs) : DenStack ρ' st fs := by
  induction h with
  | nil => exact DenStack.nil
  | to ha _ ih => exact DenStack.to (den_ext he ha) ih
  | res ha _ ih => exact DenStack.res (den_ext he ha) ih
  | s hb hx _ ih => exact DenStack.s (den_ext he hb) (den_ext he hx) ih

theorem denMach_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {m : Tree} {M : Machine}
    (h : DenMach ρ m M) : DenMach ρ' m M := by
  cases h with
  | done hv => exact DenMach.done (den_ext he hv)
  | run hf hx hst => exact DenMach.run (den_ext he hf) (den_ext he hx) (denStack_ext he hst)

theorem sim_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {m : Tree} {M : Machine}
    (h : Sim ρ m M) : Sim ρ' m M := by
  obtain ⟨M', hd, hr⟩ := h
  exact ⟨M', denMach_ext he hd, hr⟩

theorem sim_den {ρ : List Tree} {m : Tree} {M : Machine} (h : DenMach ρ m M) : Sim ρ m M :=
  ⟨M, h, fun _ hr => hr⟩

theorem sim_trans {ρ : List Tree} {m : Tree} {M M2 : Machine} (h : Sim ρ m M)
    (h2 : ∀ r, Reaches M r → Reaches M2 r) : Sim ρ m M2 := by
  obtain ⟨M', hd, hr⟩ := h
  exact ⟨M', hd, fun r x => h2 r (hr r x)⟩

theorem reaches_run_leaf {x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (mDeliver (Tree.stem x) fs) r) : Reaches (Machine.run Tree.leaf x fs) r := by
  rw [← reaches_of_settle, mSettle_leaf, reaches_of_settle]
  exact h

theorem reaches_run_stem {c x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (mDeliver (Tree.fork c x) fs) r) : Reaches (Machine.run (Tree.stem c) x fs) r := by
  rw [← reaches_of_settle, mSettle_stem, reaches_of_settle]
  exact h

theorem reaches_run_fork {a b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (mRule (Tree.fork a b) x fs) r) : Reaches (Machine.run (Tree.fork a b) x fs) r :=
  reaches_of_step h

theorem reaches_run_fork_inv {a b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run (Tree.fork a b) x fs) r) : Reaches (mRule (Tree.fork a b) x fs) r :=
  (reaches_iff_step _ _).mp h

theorem mDeliver_nil (v : Tree) : mDeliver v [] = Machine.done v := by
  simp [mDeliver]

theorem mDeliver_to (v a : Tree) (fs : List Frame) :
    mDeliver v (Frame.to a :: fs) = Machine.run v a fs := by
  simp [mDeliver]

theorem mDeliver_res (v fn : Tree) (fs : List Frame) :
    mDeliver v (Frame.res fn :: fs) = Machine.run fn v fs := by
  simp [mDeliver]

theorem mRule_SK (v b x : Tree) (fs : List Frame) :
    mRule (Tree.fork (Tree.stem (Tree.fork Tree.leaf v)) b) x fs = mDeliver v (Frame.s b x :: fs) := by
  rcases v with _ | _ | ⟨(_ | _ | _), _⟩ <;> rcases b with _ | _ | ⟨(_ | _ | _), _⟩ <;> rfl

theorem reaches_S {c b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run c x (Frame.s b x :: fs)) r) :
    Reaches (Machine.run (Tree.fork (Tree.stem c) b) x fs) r := by
  apply reaches_run_fork
  rcases c with _ | _ | ⟨(_ | _ | _), cv⟩
  · exact h
  · exact h
  · rw [mRule_SK]
    exact reaches_run_fork_inv h
  · exact h
  · exact h

theorem deliver_S_K {t u x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run t u fs) r) :
    Reaches (mDeliver t (Frame.s (Tree.fork Tree.leaf u) x :: fs)) r := by
  rcases t with _ | _ | ⟨(_ | _ | _), tw⟩
  · exact h
  · exact h
  · exact reaches_run_fork_inv h
  · exact h
  · exact h

theorem deliver_S_lazy {t b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run b x (Frame.res t :: fs)) r) :
    Reaches (mDeliver t (Frame.s b x :: fs)) r := by
  obtain ⟨v2, _, hd'⟩ := (reaches_append_iff (mStart b x) (Frame.res t :: fs) r).mp h
  rw [mDeliver_res] at hd'
  rcases t with _ | _ | ⟨(_ | _ | _), tw⟩ <;> rcases b with _ | _ | ⟨(_ | _ | _), bu⟩ <;>
    first
      | exact h
      | exact reaches_run_fork_inv hd'
      | (have h2 : Reaches (mDeliver bu (Frame.res _ :: fs)) r := reaches_run_fork_inv h
         rw [mDeliver_res] at h2
         exact h2)

theorem sim_deliver {ρ : List Tree} {st : Tree} {fs : List Frame} (hst : DenStack ρ st fs) :
    ∀ {v t : Tree}, Den ρ v t → Sim ρ (v_deliver_m st v) (mDeliver t fs) := by
  induction hst with
  | nil => intro v t hv; rw [mDeliver_nil]; exact sim_den (DenMach.done hv)
  | to ha hst _ => intro v t hv; rw [mDeliver_to]; exact sim_den (DenMach.run hv ha hst)
  | res hfn hst _ => intro v t hv; rw [mDeliver_res]; exact sim_den (DenMach.run hfn hv hst)
  | @s b x tb tx st fs hb hx hst ih =>
    intro v t hv
    have e : v_deliver_m (Tree.fork (Tree.fork N2 (Tree.fork b x)) st) v =
        selT (v_k_shaped_m v) (v_deliver_m st (v_right_m v))
          (selT (v_k_shaped_m b)
            (Tree.fork N1 (Tree.fork v (Tree.fork (v_right_m b) st)))
            (Tree.fork N1 (Tree.fork b (Tree.fork x (Tree.fork (Tree.fork N1 v) st))))) := rfl
    rw [e]
    refine selT_ind (P := fun m => Sim ρ m (mDeliver t (Frame.s tb tx :: fs))) (fun hk => ?_) (fun _ => ?_)
    · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hv
      exact ih hw
    · refine selT_ind (P := fun m => Sim ρ m (mDeliver t (Frame.s tb tx :: fs))) (fun hk => ?_) (fun _ => ?_)
      · obtain ⟨u, rfl, hu⟩ := v_k_shaped_sound hk hb
        exact ⟨_, DenMach.run hv hu hst, fun r h => deliver_S_K h⟩
      · exact ⟨_, DenMach.run hb hx (DenStack.res hv hst), fun r h => deliver_S_lazy h⟩

theorem sim_s_mach {ρ : List Tree} {c b x st tc tb tx : Tree} {fs : List Frame}
    (hc : Den ρ c tc) (hb : Den ρ b tb) (hx : Den ρ x tx) (hst : DenStack ρ st fs) :
    Sim ρ (s_mach_m c b x st) (Machine.run (Tree.fork (Tree.stem tc) tb) tx fs) := by
  unfold s_mach_m
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork (Tree.stem tc) tb) tx fs))
    (fun hk => ?_) (fun _ => ?_)
  · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hc
    refine sim_trans (sim_deliver (DenStack.s hb hx hst) hw) (fun r h => ?_)
    apply reaches_run_fork
    rw [mRule_SK]
    exact h
  · exact ⟨_, DenMach.run hc hx (DenStack.s hb hx hst), fun r h => reaches_S h⟩

-- ================================================================
-- Environments
-- ================================================================

/-- `Sub a b`: `a` occurs in `b` (possibly `a = b`). -/
inductive Sub : Tree → Tree → Prop where
  | refl (a : Tree) : Sub a a
  | stem {a c : Tree} : Sub a c → Sub a (Tree.stem c)
  | forkl {a l r : Tree} : Sub a l → Sub a (Tree.fork l r)
  | forkr {a l r : Tree} : Sub a r → Sub a (Tree.fork l r)

def StrictSub (a b : Tree) : Prop :=
  (∃ c, b = Tree.stem c ∧ Sub a c) ∨ (∃ l r, b = Tree.fork l r ∧ (Sub a l ∨ Sub a r))

theorem strictSub_ind {P : Tree → Prop} (h : ∀ a, (∀ a', StrictSub a' a → P a') → P a) :
    ∀ a, P a := by
  have key : ∀ b a, Sub a b → P a := by
    intro b
    induction b with
    | leaf =>
      intro a hs
      cases hs
      refine h _ (fun a' hs' => ?_)
      rcases hs' with ⟨c, e, _⟩ | ⟨l, r, e, _⟩ <;> exact Tree.noConfusion e
    | stem c ih =>
      intro a hs
      cases hs with
      | refl =>
        refine h _ (fun a' hs' => ?_)
        rcases hs' with ⟨c', e, hc⟩ | ⟨l, r, e, _⟩
        · cases e; exact ih a' hc
        · exact Tree.noConfusion e
      | stem hc => exact ih a hc
    | fork l r ihl ihr =>
      intro a hs
      cases hs with
      | refl =>
        refine h _ (fun a' hs' => ?_)
        rcases hs' with ⟨c', e, _⟩ | ⟨l', r', e, hc⟩
        · exact Tree.noConfusion e
        · cases e
          rcases hc with hc | hc
          · exact ihl a' hc
          · exact ihr a' hc
      | forkl hc => exact ihl a hc
      | forkr hc => exact ihr a hc
  exact fun a => key a a (Sub.refl a)

/-- One recorded assumption holds under the grounding `ρ`, function types read at level `n`. -/
inductive LayerSat (ρ : List Tree) (n : Nat) : Tree → Prop where
  | subst {u v t : Tree} : symAt ρ u = some t → Den ρ v t →
      LayerSat ρ n (Tree.fork N1 (Tree.fork u v))
  | eq {a b t : Tree} : Den ρ a t → Den ρ b t →
      LayerSat ρ n (Tree.fork N2 (Tree.fork a b))
  | bool {u t : Tree} : symAt ρ u = some t → (t = Tree.leaf ∨ t = Tree.stem Tree.leaf) →
      LayerSat ρ n (Tree.fork N3 u)
  | nat {u : Tree} {m : Nat} : symAt ρ u = some (natToTree m) →
      LayerSat ρ n (Tree.fork N4 u)
  | tree {u t : Tree} : symAt ρ u = some t →
      LayerSat ρ n (Tree.fork N5 u)
  | sigma {u A F t TA TF : Tree} : symAt ρ u = some t → Den ρ A TA → Den ρ F TF →
      (∃ v1 v2, t = Tree.fork v1 v2 ∧ BUp n TA v1 ∧ ∀ B, EvalsTo TF v1 B → BUp n B v2) →
      LayerSat ρ n (Tree.fork N6 (Tree.fork u (Tree.fork A F)))
  | pi {u A F t TA TF : Tree} : symAt ρ u = some t → Den ρ A TA → Den ρ F TF →
      (∀ a, BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo t a y ∧ BUp n B y) →
      LayerSat ρ n (Tree.fork N7 (Tree.fork u (Tree.fork A F)))
  | recur {f A F orig tf TA TF to : Tree} : Den ρ f tf → Den ρ A TA → Den ρ F TF → Den ρ orig to →
      (∀ a, StrictSub a to → BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) →
      LayerSat ρ n (Tree.fork N8 (Tree.fork f (Tree.fork (Tree.fork A F) orig)))
  | call {f x u tf tx y : Tree} : Den ρ f tf → Den ρ x tx → symAt ρ u = some y →
      EvalsTo tf tx y →
      LayerSat ρ n (Tree.fork N9 (Tree.fork (Tree.fork f x) u))
  | total {f A F tf TA TF : Tree} : Den ρ f tf → Den ρ A TA → Den ρ F TF →
      (∀ a, BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) →
      LayerSat ρ n (Tree.fork N10 (Tree.fork f (Tree.fork A F)))
  | cert {tv vv T v : Tree} : Den ρ tv T → Den ρ vv v → BUp (n + 1) T v →
      LayerSat ρ n (Tree.fork N11 (Tree.fork (Tree.fork tv vv) Tree.leaf))
  | type0 {u t : Tree} : symAt ρ u = some t → (∃ P, TySemE t P) →
      LayerSat ρ n (Tree.fork N12 u)
  | has {u tv t T : Tree} {P : Tree → Prop} : symAt ρ u = some t → Den ρ tv T →
      TySemE T P → P t →
      LayerSat ρ n (Tree.fork N13 (Tree.fork u tv))
  | neq {a b ta tb : Tree} : Den ρ a ta → Den ρ b tb → ta ≠ tb →
      LayerSat ρ n (Tree.fork N14 (Tree.fork a b))

inductive EnvSat (ρ : List Tree) (n : Nat) : Tree → Prop where
  | nil : EnvSat ρ n Tree.leaf
  | cons {l e : Tree} : LayerSat ρ n l → EnvSat ρ n e → EnvSat ρ n (Tree.fork l e)

theorem layerSat_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {n : Nat} {l : Tree}
    (h : LayerSat ρ n l) : LayerSat ρ' n l := by
  have hs : ∀ {u t}, symAt ρ u = some t → symAt ρ' u = some t := by
    intro u t hu
    obtain ⟨e, rfl⟩ := he
    exact symAt_append _ _ _ _ hu
  cases h with
  | subst hu hv => exact LayerSat.subst (hs hu) (den_ext he hv)
  | eq ha hb => exact LayerSat.eq (den_ext he ha) (den_ext he hb)
  | bool hu hb => exact LayerSat.bool (hs hu) hb
  | nat hu => exact LayerSat.nat (hs hu)
  | tree hu => exact LayerSat.tree (hs hu)
  | sigma hu hA hF hp => exact LayerSat.sigma (hs hu) (den_ext he hA) (den_ext he hF) hp
  | pi hu hA hF hp => exact LayerSat.pi (hs hu) (den_ext he hA) (den_ext he hF) hp
  | recur hf hA hF ho hp =>
    exact LayerSat.recur (den_ext he hf) (den_ext he hA) (den_ext he hF) (den_ext he ho) hp
  | call hf hx hu hev => exact LayerSat.call (den_ext he hf) (den_ext he hx) (hs hu) hev
  | total hf hA hF hp => exact LayerSat.total (den_ext he hf) (den_ext he hA) (den_ext he hF) hp
  | cert hT hv hup => exact LayerSat.cert (den_ext he hT) (den_ext he hv) hup
  | type0 hu hty => exact LayerSat.type0 (hs hu) hty
  | has hu htv hty hp => exact LayerSat.has (hs hu) (den_ext he htv) hty hp
  | neq ha hb hne => exact LayerSat.neq (den_ext he ha) (den_ext he hb) hne

theorem envSat_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {n : Nat} {env : Tree}
    (h : EnvSat ρ n env) : EnvSat ρ' n env := by
  induction h with
  | nil => exact EnvSat.nil
  | cons hl _ ih => exact EnvSat.cons (layerSat_ext he hl) ih

theorem layerSat_le {ρ : List Tree} {m n : Nat} (hmn : m ≤ n) {l : Tree}
    (h : LayerSat ρ n l) : LayerSat ρ m l := by
  cases h with
  | subst hu hv => exact LayerSat.subst hu hv
  | eq ha hb => exact LayerSat.eq ha hb
  | bool hu hb => exact LayerSat.bool hu hb
  | nat hu => exact LayerSat.nat hu
  | tree hu => exact LayerSat.tree hu
  | sigma hu hA hF hp =>
    obtain ⟨v1, v2, e, h1, h2⟩ := hp
    exact LayerSat.sigma hu hA hF
      ⟨v1, v2, e, BUp_le hmn _ _ h1, fun B hB => BUp_le hmn _ _ (h2 B hB)⟩
  | pi hu hA hF hp =>
    refine LayerSat.pi hu hA hF (fun a ha B hB => ?_)
    obtain ⟨y, h1, h2⟩ := hp a (BLo_le hmn _ _ ha) B hB
    exact ⟨y, h1, BUp_le hmn _ _ h2⟩
  | recur hf hA hF ho hp =>
    refine LayerSat.recur hf hA hF ho (fun a hs ha B hB => ?_)
    obtain ⟨y, h1, h2⟩ := hp a hs (BLo_le hmn _ _ ha) B hB
    exact ⟨y, h1, BUp_le hmn _ _ h2⟩
  | call hf hx hu hev => exact LayerSat.call hf hx hu hev
  | total hf hA hF hp =>
    refine LayerSat.total hf hA hF (fun a ha B hB => ?_)
    obtain ⟨y, h1, h2⟩ := hp a (BLo_le hmn _ _ ha) B hB
    exact ⟨y, h1, BUp_le hmn _ _ h2⟩
  | cert hT hv hup => exact LayerSat.cert hT hv (BUp_le (Nat.succ_le_succ hmn) _ _ hup)
  | type0 hu hty => exact LayerSat.type0 hu hty
  | has hu htv hty hp => exact LayerSat.has hu htv hty hp
  | neq ha hb hne => exact LayerSat.neq ha hb hne

theorem envSat_le {ρ : List Tree} {m n : Nat} (hmn : m ≤ n) {env : Tree}
    (h : EnvSat ρ n env) : EnvSat ρ m env := by
  induction h with
  | nil => exact EnvSat.nil
  | cons hl _ ih => exact EnvSat.cons (layerSat_le hmn hl) ih

theorem layer_tag {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l) :
    pair_fst_m l ≠ Tree.leaf := by
  cases h <;> exact fun e => Tree.noConfusion e

theorem layer_inv1 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N1) :
    ∃ u v t, l = Tree.fork N1 (Tree.fork u v) ∧ symAt ρ u = some t ∧ Den ρ v t := by
  cases h with
  | subst hu hv => exact ⟨_, _, _, rfl, hu, hv⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv2 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N2) :
    ∃ a b t, l = Tree.fork N2 (Tree.fork a b) ∧ Den ρ a t ∧ Den ρ b t := by
  cases h with
  | eq ha hb => exact ⟨_, _, _, rfl, ha, hb⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv3 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N3) :
    ∃ u t, l = Tree.fork N3 u ∧ symAt ρ u = some t ∧ (t = Tree.leaf ∨ t = Tree.stem Tree.leaf) := by
  cases h with
  | bool hu hb => exact ⟨_, _, rfl, hu, hb⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv4 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N4) :
    ∃ u m, l = Tree.fork N4 u ∧ symAt ρ u = some (natToTree m) := by
  cases h with
  | nat hu => exact ⟨_, _, rfl, hu⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv5 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N5) :
    ∃ u t, l = Tree.fork N5 u ∧ symAt ρ u = some t := by
  cases h with
  | tree hu => exact ⟨_, _, rfl, hu⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv6 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N6) :
    ∃ u A F t TA TF, l = Tree.fork N6 (Tree.fork u (Tree.fork A F)) ∧ symAt ρ u = some t ∧
      Den ρ A TA ∧ Den ρ F TF ∧
      (∃ v1 v2, t = Tree.fork v1 v2 ∧ BUp n TA v1 ∧ ∀ B, EvalsTo TF v1 B → BUp n B v2) := by
  cases h with
  | sigma hu hA hF hp => exact ⟨_, _, _, _, _, _, rfl, hu, hA, hF, hp⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv7 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N7) :
    ∃ u A F t TA TF, l = Tree.fork N7 (Tree.fork u (Tree.fork A F)) ∧ symAt ρ u = some t ∧
      Den ρ A TA ∧ Den ρ F TF ∧
      (∀ a, BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo t a y ∧ BUp n B y) := by
  cases h with
  | pi hu hA hF hp => exact ⟨_, _, _, _, _, _, rfl, hu, hA, hF, hp⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv8 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N8) :
    ∃ f A F orig tf TA TF to, l = Tree.fork N8 (Tree.fork f (Tree.fork (Tree.fork A F) orig)) ∧
      Den ρ f tf ∧ Den ρ A TA ∧ Den ρ F TF ∧ Den ρ orig to ∧
      (∀ a, StrictSub a to → BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) := by
  cases h with
  | recur hf hA hF ho hp => exact ⟨_, _, _, _, _, _, _, _, rfl, hf, hA, hF, ho, hp⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv9 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N9) :
    ∃ f x u tf tx y, l = Tree.fork N9 (Tree.fork (Tree.fork f x) u) ∧
      Den ρ f tf ∧ Den ρ x tx ∧ symAt ρ u = some y ∧ EvalsTo tf tx y := by
  cases h with
  | call hf hx hu hev => exact ⟨_, _, _, _, _, _, rfl, hf, hx, hu, hev⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv10 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N10) :
    ∃ f A F tf TA TF, l = Tree.fork N10 (Tree.fork f (Tree.fork A F)) ∧
      Den ρ f tf ∧ Den ρ A TA ∧ Den ρ F TF ∧
      (∀ a, BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) := by
  cases h with
  | total hf hA hF hp => exact ⟨_, _, _, _, _, _, rfl, hf, hA, hF, hp⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv11 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N11) :
    ∃ tv vv T v, l = Tree.fork N11 (Tree.fork (Tree.fork tv vv) Tree.leaf) ∧
      Den ρ tv T ∧ Den ρ vv v ∧ BUp (n + 1) T v := by
  cases h with
  | cert hT hv hup => exact ⟨_, _, _, _, rfl, hT, hv, hup⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv12 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N12) :
    ∃ u t, l = Tree.fork N12 u ∧ symAt ρ u = some t ∧ (∃ P, TySemE t P) := by
  cases h with
  | type0 hu hty => exact ⟨_, _, rfl, hu, hty⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv13 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N13) :
    ∃ u tv t T P, l = Tree.fork N13 (Tree.fork u tv) ∧
      symAt ρ u = some t ∧ Den ρ tv T ∧ TySemE T P ∧ P t := by
  cases h with
  | has hu htv hty hp => exact ⟨_, _, _, _, _, rfl, hu, htv, hty, hp⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem layer_inv14 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N14) :
    ∃ a b ta tb, l = Tree.fork N14 (Tree.fork a b) ∧ Den ρ a ta ∧ Den ρ b tb ∧ ta ≠ tb := by
  cases h with
  | neq ha hb hne => exact ⟨_, _, _, _, rfl, ha, hb, hne⟩
  | _ => simp [pair_fst_m, triT, natToTree] at e

theorem env_not_pruned {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    env_pruned_m env ≠ Tree.leaf := by
  induction h with
  | nil => exact fun e => Tree.noConfusion e
  | @cons l e hl _ ih =>
    have e1 : env_pruned_m (Tree.fork l e) =
        selT (tree_eq_m (pair_fst_m l) Tree.leaf) Tree.leaf (env_pruned_m e) := rfl
    rw [e1, selT_neg (fun h1 => layer_tag hl (tree_eq_inv _ _ h1))]
    exact ih

theorem lookup_subst_sat {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    ∀ {u v' : Tree}, env_lookup_subst_m env u = Tree.stem v' →
      ∃ t, symAt ρ u = some t ∧ Den ρ v' t := by
  induction h with
  | nil => intro u v' e; exact Tree.noConfusion e
  | @cons l e0 hl _ ih =>
    intro u v' e
    have e' : selT (selT (tree_eq_m (pair_fst_m l) N1) (tree_eq_m (pair_fst_m (pair_snd_m l)) u)
          (Tree.stem Tree.leaf)) (Tree.stem (pair_snd_m (pair_snd_m l)))
          (env_lookup_subst_m e0 u) = Tree.stem v' := e
    rcases selT_cases e' with ⟨hc, hr⟩ | ⟨_, hr⟩
    · obtain ⟨h1, h2⟩ := and_inv hc
      obtain ⟨u0, v0, t, rfl, hu, hv⟩ := layer_inv1 hl (tree_eq_inv _ _ h1)
      have e2 : u0 = u := tree_eq_inv _ _ h2
      have e3 : v0 = v' := Tree.stem.inj hr
      subst e2; subst e3
      exact ⟨t, hu, hv⟩
    · exact ih hr

theorem lookup_tagged_sat {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    ∀ {tag key p : Tree}, env_lookup_tagged_m env tag key = Tree.stem p →
      ∃ l, LayerSat ρ n l ∧ pair_fst_m l = tag ∧ pair_fst_m (pair_snd_m l) = key ∧
        pair_snd_m (pair_snd_m l) = p := by
  induction h with
  | nil => intro tag key p e; exact Tree.noConfusion e
  | @cons l e0 hl _ ih =>
    intro tag key p e
    have e' : selT (selT (tree_eq_m (pair_fst_m l) tag) (tree_eq_m (pair_fst_m (pair_snd_m l)) key)
          (Tree.stem Tree.leaf)) (Tree.stem (pair_snd_m (pair_snd_m l)))
          (env_lookup_tagged_m e0 tag key) = Tree.stem p := e
    rcases selT_cases e' with ⟨hc, hr⟩ | ⟨_, hr⟩
    · obtain ⟨h1, h2⟩ := and_inv hc
      exact ⟨l, hl, tree_eq_inv _ _ h1, tree_eq_inv _ _ h2, Tree.stem.inj hr⟩
    · exact ih hr

theorem has_tag_sat {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    ∀ {tag u : Tree}, env_has_tag_m env tag u = Tree.leaf →
      ∃ l, LayerSat ρ n l ∧ pair_fst_m l = tag ∧ pair_snd_m l = u := by
  induction h with
  | nil => intro tag u e; exact Tree.noConfusion e
  | @cons l e0 hl _ ih =>
    intro tag u e
    have e' : selT (selT (tree_eq_m (pair_fst_m l) tag) (tree_eq_m (pair_snd_m l) u)
          (Tree.stem Tree.leaf)) Tree.leaf (env_has_tag_m e0 tag u) = Tree.leaf := e
    rcases or_inv e' with hc | hr
    · obtain ⟨h1, h2⟩ := and_inv hc
      exact ⟨l, hl, tree_eq_inv _ _ h1, tree_eq_inv _ _ h2⟩
    · exact ih hr

theorem has_pair_tag_sat {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    ∀ {tag a b : Tree}, env_has_pair_tag_m env tag a b = Tree.leaf →
      ∃ l, LayerSat ρ n l ∧ pair_fst_m l = tag ∧
        ((pair_fst_m (pair_snd_m l) = a ∧ pair_snd_m (pair_snd_m l) = b) ∨
         (pair_fst_m (pair_snd_m l) = b ∧ pair_snd_m (pair_snd_m l) = a)) := by
  induction h with
  | nil => intro tag a b e; exact Tree.noConfusion e
  | @cons l e0 hl _ ih =>
    intro tag a b e
    have e' : selT (tree_eq_m (pair_fst_m l) tag)
          (selT (selT (selT (tree_eq_m (pair_fst_m (pair_snd_m l)) a) (tree_eq_m (pair_snd_m (pair_snd_m l)) b)
              (Tree.stem Tree.leaf)) Tree.leaf
            (selT (tree_eq_m (pair_fst_m (pair_snd_m l)) b) (tree_eq_m (pair_snd_m (pair_snd_m l)) a)
              (Tree.stem Tree.leaf))) Tree.leaf (env_has_pair_tag_m e0 tag a b))
          (env_has_pair_tag_m e0 tag a b) = Tree.leaf := e
    rcases selT_cases e' with ⟨hc, hr⟩ | ⟨_, hr⟩
    · rcases or_inv hr with h1 | h2
      · rcases or_inv h1 with h3 | h3
        · obtain ⟨h4, h5⟩ := and_inv h3
          exact ⟨l, hl, tree_eq_inv _ _ hc, Or.inl ⟨tree_eq_inv _ _ h4, tree_eq_inv _ _ h5⟩⟩
        · obtain ⟨h4, h5⟩ := and_inv h3
          exact ⟨l, hl, tree_eq_inv _ _ hc, Or.inr ⟨tree_eq_inv _ _ h4, tree_eq_inv _ _ h5⟩⟩
      · exact ih h2
    · exact ih hr

theorem has_eq_sat {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    ∀ {a b : Tree}, env_has_eq_m env a b = Tree.leaf → ∃ t, Den ρ a t ∧ Den ρ b t := by
  intro a b e
  obtain ⟨l, hl, ht, hp⟩ := has_pair_tag_sat h e
  obtain ⟨a0, b0, t, rfl, ha, hb⟩ := layer_inv2 hl ht
  rcases hp with ⟨e1, e2⟩ | ⟨e1, e2⟩
  · have e1' : a0 = a := e1; have e2' : b0 = b := e2
    subst e1'; subst e2'; exact ⟨t, ha, hb⟩
  · have e1' : a0 = b := e1; have e2' : b0 = a := e2
    subst e1'; subst e2'; exact ⟨t, hb, ha⟩

theorem has_neq_sat {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    ∀ {a b : Tree}, env_has_neq_m env a b = Tree.leaf →
      ∃ ta tb, Den ρ a ta ∧ Den ρ b tb ∧ ta ≠ tb := by
  intro a b e
  obtain ⟨l, hl, ht, hp⟩ := has_pair_tag_sat h e
  obtain ⟨a0, b0, ta, tb, rfl, ha, hb, hne⟩ := layer_inv14 hl ht
  rcases hp with ⟨e1, e2⟩ | ⟨e1, e2⟩
  · have e1' : a0 = a := e1; have e2' : b0 = b := e2
    subst e1'; subst e2'; exact ⟨ta, tb, ha, hb, hne⟩
  · have e1' : a0 = b := e1; have e2' : b0 = a := e2
    subst e1'; subst e2'; exact ⟨tb, ta, hb, ha, fun he => hne he.symm⟩

-- ================================================================
-- Resolution, equality and sub-term tests
-- ================================================================

theorem resolve_body {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env)
    (R : Tree → Tree) (hR : ∀ {v t : Tree}, Den ρ v t → Den ρ (R v) t)
    {v t : Tree} (h : Den ρ v t) :
    Den ρ (selT (v_is_sym_m v)
      (selT (is_stem_m (env_lookup_subst_m env (pair_snd_m v)))
        (R (pair_fst_m (env_lookup_subst_m env (pair_snd_m v)))) v) v) t := by
  refine selT_ind (P := fun r => Den ρ r t) (fun hs => ?_) (fun _ => h)
  refine selT_ind (P := fun r => Den ρ r t) (fun hl => ?_) (fun _ => h)
  obtain ⟨u, rfl⟩ := v_is_sym_inv hs
  obtain ⟨v', hv'⟩ := is_stem_inv hl
  obtain ⟨t', hu, hd⟩ := lookup_subst_sat hE hv'
  have e : t' = t := Option.some.inj (hu.symm.trans (den_sym_inv h))
  subst e
  rw [hv']
  exact hR hd

theorem resolve_sound {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env) :
    ∀ (fuel : Tree) {v t : Tree}, Den ρ v t → Den ρ (resolve_head_m fuel env v) t := by
  intro fuel
  induction fuel with
  | leaf => intro v t h; exact h
  | stem xs ih =>
    intro v t h
    exact resolve_body hE (resolve_head_m xs env) ih h
  | fork xl xr _ ih =>
    intro v t h
    exact resolve_body hE (resolve_head_m xr env) ih h

theorem deep_body {ρ : List Tree} (RH D : Tree → Tree)
    (hRH : ∀ {v t : Tree}, Den ρ v t → Den ρ (RH v) t)
    (hD : ∀ {v t : Tree}, Den ρ v t → Den ρ (D v) t)
    {v t : Tree} (h : Den ρ v t) :
    Den ρ (selT (is_stem_m (RH v)) (RH v)
      (selT (v_is_stem_v_m (RH v)) (v_stem_m (D (pair_snd_m (RH v))))
        (selT (v_is_fork_v_m (RH v))
          (v_fork_m (D (pair_fst_m (pair_snd_m (RH v)))) (D (pair_snd_m (pair_snd_m (RH v)))))
          (selT (v_is_call_m (RH v))
            (Tree.fork N3 (Tree.fork (D (pair_fst_m (pair_snd_m (RH v)))) (D (pair_snd_m (pair_snd_m (RH v))))))
            (RH v))))) t := by
  have hr := hRH h
  generalize RH v = r at hr ⊢
  refine selT_ind (P := fun x => Den ρ x t) (fun _ => hr) (fun _ => ?_)
  refine selT_ind (P := fun x => Den ρ x t) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl⟩ := v_is_stem_v_inv h1
    obtain ⟨t', rfl, hc⟩ := den_stemv_inv hr
    exact den_v_stem (hD hc)
  refine selT_ind (P := fun x => Den ρ x t) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨p, rfl⟩ := v_is_fork_v_inv h1
    obtain ⟨l, r', a, b, rfl, rfl, hl, hr'⟩ := den_forkv_inv hr
    exact den_v_fork (hD hl) (hD hr')
  refine selT_ind (P := fun x => Den ρ x t) (fun h1 => ?_) (fun _ => hr)
  obtain ⟨p, rfl⟩ := v_is_call_inv h1
  obtain ⟨f, x, tf, tx, rfl, hf, hx, he⟩ := den_call_inv hr
  exact Den.call (hD hf) (hD hx) he

theorem deep_sound {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env) :
    ∀ (fuel : Tree) {v t : Tree}, Den ρ v t → Den ρ (deep_resolve_m fuel env v) t := by
  intro fuel
  induction fuel with
  | leaf => intro v t h; exact h
  | stem xs ih =>
    intro v t h
    exact deep_body (resolve_head_m (Tree.stem xs) env) (deep_resolve_m xs env)
      (resolve_sound hE _) ih h
  | fork xl xr _ ih =>
    intro v t h
    exact deep_body (resolve_head_m (Tree.fork xl xr) env) (deep_resolve_m xr env)
      (resolve_sound hE _) ih h

theorem subterm_body {ρ : List Tree} (S : Tree → Tree → Tree)
    (hS : ∀ {a b ta tb : Tree}, Den ρ a ta → Den ρ b tb → S a b = Tree.leaf → Sub ta tb)
    {a b ta tb : Tree} (ha : Den ρ a ta) (hb : Den ρ b tb)
    (h : selT (tree_eq_m a b) Tree.leaf
      (selT (v_is_stem_m b) (S a (v_child_m b))
        (selT (v_is_fork_m b) (selT (S a (v_left_m b)) Tree.leaf (S a (v_right_m b)))
          (Tree.stem Tree.leaf))) = Tree.leaf) : Sub ta tb := by
  rcases selT_cases h with ⟨hc, _⟩ | ⟨_, h⟩
  · have e := tree_eq_inv _ _ hc
    subst e
    rw [den_det ha hb]
    exact Sub.refl _
  rcases selT_cases h with ⟨hc, h⟩ | ⟨_, h⟩
  · obtain ⟨c, rfl, hc'⟩ := v_is_stem_sound hc hb
    exact Sub.stem (hS ha hc' h)
  rcases selT_cases h with ⟨hc, h⟩ | ⟨_, h⟩
  · obtain ⟨x, y, rfl, hx, hy⟩ := v_is_fork_sound hc hb
    rcases or_inv h with h1 | h2
    · exact Sub.forkl (hS ha hx h1)
    · exact Sub.forkr (hS ha hy h2)
  · exact Tree.noConfusion h

theorem subterm_sound {ρ : List Tree} :
    ∀ (fuel : Tree) {a b ta tb : Tree}, Den ρ a ta → Den ρ b tb →
      v_subterm_eq_m fuel a b = Tree.leaf → Sub ta tb := by
  intro fuel
  induction fuel with
  | leaf => intro a b ta tb _ _ h; exact Tree.noConfusion h
  | stem xs ih =>
    intro a b ta tb ha hb h
    exact subterm_body (v_subterm_eq_m xs) ih ha hb h
  | fork xl xr _ ih =>
    intro a b ta tb ha hb h
    exact subterm_body (v_subterm_eq_m xr) ih ha hb h

theorem strict_subterm_sound {ρ : List Tree} {fuel a b ta tb : Tree}
    (ha : Den ρ a ta) (hb : Den ρ b tb)
    (h : v_strict_subterm_m fuel a b = Tree.leaf) : StrictSub ta tb := by
  unfold v_strict_subterm_m at h
  rcases selT_cases h with ⟨hc, h⟩ | ⟨_, h⟩
  · obtain ⟨c, rfl, hc'⟩ := v_is_stem_sound hc hb
    exact Or.inl ⟨c, rfl, subterm_sound fuel ha hc' h⟩
  rcases selT_cases h with ⟨hc, h⟩ | ⟨_, h⟩
  · obtain ⟨x, y, rfl, hx, hy⟩ := v_is_fork_sound hc hb
    rcases or_inv h with h1 | h2
    · exact Or.inr ⟨x, y, rfl, Or.inl (subterm_sound fuel ha hx h1)⟩
    · exact Or.inr ⟨x, y, rfl, Or.inr (subterm_sound fuel ha hy h2)⟩
  · exact Tree.noConfusion h

/-- One round of the three-valued equality test (0 equal, 1 different, 2 unknown). -/
def checkBody (env : Tree) (C : Tree → Tree → Tree) (a b : Tree) : Tree :=
  selT (tree_eq_m a b) Tree.leaf
  (selT (env_has_eq_m env a b) Tree.leaf
  (selT (env_has_neq_m env a b) N1
  (selT (selT (is_stem_m a) (is_stem_m b) (Tree.stem Tree.leaf)) N1
  (selT (selT (v_is_leaf_m a) (selT (v_is_stem_m b) Tree.leaf (v_is_fork_m b)) (Tree.stem Tree.leaf)) N1
  (selT (selT (v_is_leaf_m b) (selT (v_is_stem_m a) Tree.leaf (v_is_fork_m a)) (Tree.stem Tree.leaf)) N1
  (selT (selT (v_is_stem_m a) (v_is_fork_m b) (Tree.stem Tree.leaf)) N1
  (selT (selT (v_is_fork_m a) (v_is_stem_m b) (Tree.stem Tree.leaf)) N1
  (selT (selT (v_is_stem_m a) (v_is_stem_m b) (Tree.stem Tree.leaf)) (C (v_child_m a) (v_child_m b))
  (selT (selT (v_is_fork_m a) (v_is_fork_m b) (Tree.stem Tree.leaf))
    (selT (tree_eq_m (C (v_left_m a) (v_left_m b)) N1) N1
    (selT (tree_eq_m (C (v_right_m a) (v_right_m b)) N1) N1
    (selT (selT (tree_eq_m (C (v_left_m a) (v_left_m b)) Tree.leaf)
        (tree_eq_m (C (v_right_m a) (v_right_m b)) Tree.leaf) (Tree.stem Tree.leaf)) Tree.leaf N2)))
    N2)))))))))

theorem check_unfold_stem (xs env a b : Tree) :
    check_eq_go_m (Tree.stem xs) env a b =
      checkBody env (check_eq_go_m xs env) (resolve_head_m (Tree.stem xs) env a)
        (resolve_head_m (Tree.stem xs) env b) := rfl

theorem check_unfold_fork (xl xr env a b : Tree) :
    check_eq_go_m (Tree.fork xl xr) env a b =
      checkBody env (check_eq_go_m xr env) (resolve_head_m (Tree.fork xl xr) env a)
        (resolve_head_m (Tree.fork xl xr) env b) := rfl

theorem check_body {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env)
    (C : Tree → Tree → Tree)
    (hC : ∀ {a b ta tb : Tree}, Den ρ a ta → Den ρ b tb →
      (C a b = Tree.leaf → ta = tb) ∧ (C a b = N1 → ta ≠ tb))
    {a b ta tb : Tree} (ha : Den ρ a ta) (hb : Den ρ b tb) :
    (checkBody env C a b = Tree.leaf → ta = tb) ∧ (checkBody env C a b = N1 → ta ≠ tb) := by
  have yes : ta = tb → ((Tree.leaf : Tree) = Tree.leaf → ta = tb) ∧ (Tree.leaf = N1 → ta ≠ tb) :=
    fun e => ⟨fun _ => e, fun h => Tree.noConfusion h⟩
  have no : ta ≠ tb → (N1 = Tree.leaf → ta = tb) ∧ (N1 = N1 → ta ≠ tb) :=
    fun e => ⟨fun h => Tree.noConfusion h, fun _ => e⟩
  have unk : (N2 = Tree.leaf → ta = tb) ∧ (N2 = N1 → ta ≠ tb) :=
    ⟨fun h => Tree.noConfusion h, fun h => by cases h⟩
  unfold checkBody
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun n1 => ?_)
  · have e := tree_eq_inv _ _ h1
    subst e
    exact yes (den_det ha hb)
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨t, h2, h3⟩ := has_eq_sat hE h1
    exact yes ((den_det ha h2).trans (den_det h3 hb))
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨ta', tb', h2, h3, hne⟩ := has_neq_sat hE h1
    have e1 := den_det ha h2
    have e2 := den_det hb h3
    subst e1; subst e2
    exact no hne
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    obtain ⟨x, rfl⟩ := is_stem_inv h2
    obtain ⟨y, rfl⟩ := is_stem_inv h3
    have e1 := den_conc_inv ha
    have e2 := den_conc_inv hb
    subst e1; subst e2
    refine no (fun e => n1 ?_)
    subst e
    exact tree_eq_refl _
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    have e1 := v_is_leaf_sound h2 ha
    subst e1
    rcases or_inv h3 with h4 | h4
    · obtain ⟨c, rfl, _⟩ := v_is_stem_sound h4 hb
      exact no (fun e => Tree.noConfusion e)
    · obtain ⟨x, y, rfl, _, _⟩ := v_is_fork_sound h4 hb
      exact no (fun e => Tree.noConfusion e)
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    have e1 := v_is_leaf_sound h2 hb
    subst e1
    rcases or_inv h3 with h4 | h4
    · obtain ⟨c, rfl, _⟩ := v_is_stem_sound h4 ha
      exact no (fun e => Tree.noConfusion e)
    · obtain ⟨x, y, rfl, _, _⟩ := v_is_fork_sound h4 ha
      exact no (fun e => Tree.noConfusion e)
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    obtain ⟨c, rfl, _⟩ := v_is_stem_sound h2 ha
    obtain ⟨x, y, rfl, _, _⟩ := v_is_fork_sound h3 hb
    exact no (fun e => Tree.noConfusion e)
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    obtain ⟨x, y, rfl, _, _⟩ := v_is_fork_sound h2 ha
    obtain ⟨c, rfl, _⟩ := v_is_stem_sound h3 hb
    exact no (fun e => Tree.noConfusion e)
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    obtain ⟨ca, rfl, hca⟩ := v_is_stem_sound h2 ha
    obtain ⟨cb, rfl, hcb⟩ := v_is_stem_sound h3 hb
    have hc := hC hca hcb
    exact ⟨fun h => congrArg Tree.stem (hc.1 h), fun h e => hc.2 h (Tree.stem.inj e)⟩
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => unk)
  obtain ⟨h2, h3⟩ := and_inv h1
  obtain ⟨la, ra, rfl, hla, hra⟩ := v_is_fork_sound h2 ha
  obtain ⟨lb, rb, rfl, hlb, hrb⟩ := v_is_fork_sound h3 hb
  have hl := hC hla hlb
  have hr := hC hra hrb
  refine selT_ind (P := fun r => (r = Tree.leaf → Tree.fork la ra = Tree.fork lb rb) ∧
    (r = N1 → Tree.fork la ra ≠ Tree.fork lb rb)) (fun h4 => ?_) (fun _ => ?_)
  · exact no (fun e => hl.2 (tree_eq_inv _ _ h4) (Tree.fork.inj e).1)
  refine selT_ind (P := fun r => (r = Tree.leaf → Tree.fork la ra = Tree.fork lb rb) ∧
    (r = N1 → Tree.fork la ra ≠ Tree.fork lb rb)) (fun h4 => ?_) (fun _ => ?_)
  · exact no (fun e => hr.2 (tree_eq_inv _ _ h4) (Tree.fork.inj e).2)
  refine selT_ind (P := fun r => (r = Tree.leaf → Tree.fork la ra = Tree.fork lb rb) ∧
    (r = N1 → Tree.fork la ra ≠ Tree.fork lb rb)) (fun h4 => ?_) (fun _ => unk)
  obtain ⟨h5, h6⟩ := and_inv h4
  have e1 := hl.1 (tree_eq_inv _ _ h5)
  have e2 := hr.1 (tree_eq_inv _ _ h6)
  subst e1; subst e2
  exact yes rfl

theorem check_eq_sound {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env) :
    ∀ (fuel : Tree) {a b ta tb : Tree}, Den ρ a ta → Den ρ b tb →
      (check_eq_go_m fuel env a b = Tree.leaf → ta = tb) ∧
      (check_eq_go_m fuel env a b = N1 → ta ≠ tb) := by
  intro fuel
  induction fuel with
  | leaf =>
    intro a b ta tb _ _
    exact ⟨fun h => Tree.noConfusion h, fun h => by cases h⟩
  | stem xs ih =>
    intro a b ta tb ha hb
    rw [check_unfold_stem]
    exact check_body hE _ ih (resolve_sound hE _ ha) (resolve_sound hE _ hb)
  | fork xl xr _ ih =>
    intro a b ta tb ha hb
    rw [check_unfold_fork]
    exact check_body hE _ ih (resolve_sound hE _ ha) (resolve_sound hE _ hb)

theorem lookup_call_sat {ρ : List Tree} {n : Nat} {env0 env : Tree}
    (hE0 : EnvSat ρ n env0) (hE : EnvSat ρ n env) :
    ∀ {f x u tf tx : Tree}, Den ρ f tf → Den ρ x tx →
      env_lookup_call_m env0 env f x = Tree.stem u →
      ∃ y, symAt ρ u = some y ∧ EvalsTo tf tx y := by
  induction hE with
  | nil => intro f x u tf tx _ _ e; exact Tree.noConfusion e
  | @cons l e0 hl _ ih =>
    intro f x u tf tx df dx e
    have e' : selT (selT (tree_eq_m (pair_fst_m l) N9)
        (selT (selT (tree_eq_m (pair_fst_m (pair_fst_m (pair_snd_m l))) f)
            (tree_eq_m (pair_snd_m (pair_fst_m (pair_snd_m l))) x) (Tree.stem Tree.leaf)) Tree.leaf
          (selT (tree_eq_m (check_eq_go_m (natToTree 16) env0 (pair_fst_m (pair_fst_m (pair_snd_m l))) f) Tree.leaf)
            (tree_eq_m (check_eq_go_m (natToTree 16) env0 (pair_snd_m (pair_fst_m (pair_snd_m l))) x) Tree.leaf)
            (Tree.stem Tree.leaf))) (Tree.stem Tree.leaf))
        (Tree.stem (pair_snd_m (pair_snd_m l))) (env_lookup_call_m env0 e0 f x) = Tree.stem u := e
    rcases selT_cases e' with ⟨hc, hr⟩ | ⟨_, hr⟩
    · obtain ⟨h1, h2⟩ := and_inv hc
      obtain ⟨f0, x0, u0, tf0, tx0, y, rfl, df0, dx0, hu0, hev⟩ := layer_inv9 hl (tree_eq_inv _ _ h1)
      have eu : u0 = u := Tree.stem.inj hr
      subst eu
      rcases or_inv h2 with h3 | h3
      · obtain ⟨hf, hx⟩ := and_inv h3
        have ef : f0 = f := tree_eq_inv _ _ hf
        have ex : x0 = x := tree_eq_inv _ _ hx
        subst ef; subst ex
        rw [den_det df df0, den_det dx dx0]
        exact ⟨y, hu0, hev⟩
      · obtain ⟨hf, hx⟩ := and_inv h3
        have ef : tf0 = tf := (check_eq_sound hE0 _ df0 df).1 (tree_eq_inv _ _ hf)
        have ex : tx0 = tx := (check_eq_sound hE0 _ dx0 dx).1 (tree_eq_inv _ _ hx)
        subst ef; subst ex
        exact ⟨y, hu0, hev⟩
    · exact ih df dx hr

-- ================================================================
-- Assumptions
-- ================================================================

theorem symAt_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {u t : Tree}
    (h : symAt ρ u = some t) : symAt ρ' u = some t := by
  obtain ⟨e, rfl⟩ := he
  exact symAt_append _ _ _ _ h

theorem tyKind_0 (d : Tree) : tyKind (Tree.fork Tree.leaf d) = TyK.any := rfl
theorem tyKind_1 (d : Tree) : tyKind (Tree.fork N1 d) = TyK.empty := rfl
theorem tyKind_2 (d : Tree) : tyKind (Tree.fork N2 d) = TyK.unit := rfl
theorem tyKind_3 (d : Tree) : tyKind (Tree.fork N3 d) = TyK.bool := rfl
theorem tyKind_4 (d : Tree) : tyKind (Tree.fork N4 d) = TyK.nat := rfl
theorem tyKind_5 (d : Tree) : tyKind (Tree.fork N5 d) = TyK.tree := rfl
theorem tyKind_6 (a b : Tree) : tyKind (Tree.fork N6 (Tree.fork a b)) = TyK.eq a b := rfl
theorem tyKind_7 (a b : Tree) : tyKind (Tree.fork N7 (Tree.fork a b)) = TyK.sigma a b := rfl
theorem tyKind_8 (a b : Tree) : tyKind (Tree.fork N8 (Tree.fork a b)) = TyK.pi a b := rfl
theorem tyKind_9 (d : Tree) : tyKind (Tree.fork N9 d) = TyK.type0 := rfl

theorem assume_eq_body {ρ : List Tree} {M : Nat}
    (AE : Tree → Tree → Tree → Tree)
    (hAE : ∀ {env a b t : Tree}, EnvSat ρ M env → Den ρ a t → Den ρ b t → EnvSat ρ M (AE env a b))
    {env a0 b0 t : Tree} (hE : EnvSat ρ M env) (ha0 : Den ρ a0 t) (hb0 : Den ρ b0 t) :
    EnvSat ρ M (selT (env_pruned_m env) env
      (selT (tree_eq_m (resolve_head_m (natToTree 16) env a0) (resolve_head_m (natToTree 16) env b0)) env
      (selT (tree_eq_m (check_eq_go_m (natToTree 32) env (resolve_head_m (natToTree 16) env a0) (resolve_head_m (natToTree 16) env b0)) N1) (Tree.fork (Tree.fork Tree.leaf Tree.leaf) env)
      (selT (selT (v_is_sym_m (resolve_head_m (natToTree 16) env a0)) (selT (v_occurs_m (natToTree 16) (pair_snd_m (resolve_head_m (natToTree 16) env a0)) (resolve_head_m (natToTree 16) env b0)) (Tree.stem Tree.leaf) Tree.leaf) (Tree.stem Tree.leaf))
        (Tree.fork (Tree.fork N1 (Tree.fork (pair_snd_m (resolve_head_m (natToTree 16) env a0)) (resolve_head_m (natToTree 16) env b0))) env)
      (selT (selT (v_is_sym_m (resolve_head_m (natToTree 16) env b0)) (selT (v_occurs_m (natToTree 16) (pair_snd_m (resolve_head_m (natToTree 16) env b0)) (resolve_head_m (natToTree 16) env a0)) (Tree.stem Tree.leaf) Tree.leaf) (Tree.stem Tree.leaf))
        (Tree.fork (Tree.fork N1 (Tree.fork (pair_snd_m (resolve_head_m (natToTree 16) env b0)) (resolve_head_m (natToTree 16) env a0))) env)
      (selT (selT (v_is_stem_m (resolve_head_m (natToTree 16) env a0)) (v_is_stem_m (resolve_head_m (natToTree 16) env b0)) (Tree.stem Tree.leaf))
        (AE env (v_child_m (resolve_head_m (natToTree 16) env a0)) (v_child_m (resolve_head_m (natToTree 16) env b0)))
      (selT (selT (v_is_fork_m (resolve_head_m (natToTree 16) env a0)) (v_is_fork_m (resolve_head_m (natToTree 16) env b0)) (Tree.stem Tree.leaf))
        (AE (AE env (v_left_m (resolve_head_m (natToTree 16) env a0)) (v_left_m (resolve_head_m (natToTree 16) env b0)))
          (v_right_m (resolve_head_m (natToTree 16) env a0)) (v_right_m (resolve_head_m (natToTree 16) env b0)))
      (Tree.fork (Tree.fork N2 (Tree.fork (resolve_head_m (natToTree 16) env a0) (resolve_head_m (natToTree 16) env b0))) env)))))))) := by
  have ha := resolve_sound hE (natToTree 16) ha0
  have hb := resolve_sound hE (natToTree 16) hb0
  generalize resolve_head_m (natToTree 16) env a0 = a at ha ⊢
  generalize resolve_head_m (natToTree 16) env b0 = b at hb ⊢
  refine selT_ind (P := EnvSat ρ M) (fun _ => hE) (fun _ => ?_)
  refine selT_ind (P := EnvSat ρ M) (fun _ => hE) (fun _ => ?_)
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · exact absurd rfl ((check_eq_sound hE _ ha hb).2 (tree_eq_inv _ _ h1))
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, _⟩ := and_inv h1
    obtain ⟨u, rfl⟩ := v_is_sym_inv h2
    exact EnvSat.cons (LayerSat.subst (den_sym_inv ha) hb) hE
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, _⟩ := and_inv h1
    obtain ⟨u, rfl⟩ := v_is_sym_inv h2
    exact EnvSat.cons (LayerSat.subst (den_sym_inv hb) ha) hE
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    obtain ⟨ca, rfl, hca⟩ := v_is_stem_sound h2 ha
    obtain ⟨cb, e, hcb⟩ := v_is_stem_sound h3 hb
    have ec : ca = cb := Tree.stem.inj e
    subst ec
    exact hAE hE hca hcb
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => EnvSat.cons (LayerSat.eq ha hb) hE)
  obtain ⟨h2, h3⟩ := and_inv h1
  obtain ⟨la, ra, rfl, hla, hra⟩ := v_is_fork_sound h2 ha
  obtain ⟨lb, rb, e, hlb, hrb⟩ := v_is_fork_sound h3 hb
  have el : la = lb := (Tree.fork.inj e).1
  have er : ra = rb := (Tree.fork.inj e).2
  subst el; subst er
  exact hAE (hAE hE hla hlb) hra hrb

theorem assume_eq_go_sound {ρ : List Tree} {M : Nat} :
    ∀ (fuel : Tree) {env a0 b0 t : Tree}, EnvSat ρ M env → Den ρ a0 t → Den ρ b0 t →
      EnvSat ρ M (assume_eq_go_m fuel env a0 b0) := by
  intro fuel
  induction fuel with
  | leaf => intro env a0 b0 t hE ha hb; exact EnvSat.cons (LayerSat.eq ha hb) hE
  | stem xs ih =>
    intro env a0 b0 t hE ha hb
    exact assume_eq_body (assume_eq_go_m xs) ih hE ha hb
  | fork xl xr _ ih =>
    intro env a0 b0 t hE ha hb
    exact assume_eq_body (assume_eq_go_m xr) ih hE ha hb

/-- Recording `u : T` keeps the environment true, given the value of `u` is assumed at `T`. -/
theorem assume_sound {ρ : List Tree} {M : Nat} {env tv u a T : Tree}
    (hE : EnvSat ρ M env) (hu : symAt ρ u = some a) (hT : Den ρ tv T)
    (hB : BUp (M + 1) T a) : EnvSat ρ M (seed_assume_m env tv u) := by
  unfold seed_assume_m assume_ty_m
  have hT' := resolve_sound hE (natToTree 16) hT
  generalize resolve_head_m (natToTree 16) env tv = tv' at hT' ⊢
  refine selT_ind (P := EnvSat ρ M) (fun _ => hE) (fun _ => ?_)
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    obtain ⟨w, rfl⟩ := v_is_sym_inv h2
    obtain ⟨l, hl, e1, e2⟩ := has_tag_sat hE h3
    obtain ⟨w0, T0, rfl, hw0, P, hTP⟩ := layer_inv12 hl e1
    have ew : w0 = w := e2
    subst ew
    have eT : T0 = T := Option.some.inj (hw0.symm.trans (den_sym_inv hT'))
    subst eT
    exact EnvSat.cons (LayerSat.has hu hT' hTP (BUp_exact hTP hB)) hE
  refine selT_ind (P := EnvSat ρ M) (fun _ => hE) (fun hnf => ?_)
  obtain ⟨tg, td, rfl, htg, htd⟩ := v_is_fork_sound (not_false_inv hnf) hT'
  have hd' := resolve_sound hE (natToTree 16) htd
  generalize resolve_head_m (natToTree 16) env (v_right_m tv') = dat at hd' ⊢
  generalize v_left_m tv' = tag at htg ⊢
  unfold assume_tag_m
  have hBK := BUp_to_UpK hB
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · have e := tree_eq_inv _ _ h1
    subst e
    have e2 := den_conc_inv htg
    subst e2
    rw [tyKind_1] at hBK
    exact hBK.elim
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · have e := tree_eq_inv _ _ h1
    subst e
    have e2 := den_conc_inv htg
    subst e2
    rw [tyKind_2] at hBK
    have e3 : a = Tree.leaf := hBK
    subst e3
    exact EnvSat.cons (LayerSat.subst hu (Den.conc _)) hE
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · have e := tree_eq_inv _ _ h1
    subst e
    have e2 := den_conc_inv htg
    subst e2
    rw [tyKind_3] at hBK
    exact EnvSat.cons (LayerSat.bool hu hBK) hE
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · have e := tree_eq_inv _ _ h1
    subst e
    have e2 := den_conc_inv htg
    subst e2
    rw [tyKind_4] at hBK
    obtain ⟨m, e3⟩ : ∃ m, a = natToTree m := hBK
    subst e3
    exact EnvSat.cons (LayerSat.nat hu) hE
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · exact EnvSat.cons (LayerSat.tree hu) hE
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · have e := tree_eq_inv _ _ h1
    subst e
    have e2 := den_conc_inv htg
    subst e2
    rw [tyKind_9] at hBK
    exact EnvSat.cons (LayerSat.type0 hu hBK) hE
  refine selT_ind (P := EnvSat ρ M) (fun _ => hE) (fun hnf2 => ?_)
  obtain ⟨ta, tb, rfl, hda, hdb⟩ := v_is_fork_sound (not_false_inv hnf2) hd'
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · have e := tree_eq_inv _ _ h1
    subst e
    have e2 := den_conc_inv htg
    subst e2
    rw [tyKind_6] at hBK
    obtain ⟨e3, e4⟩ : a = Tree.leaf ∧ ta = tb := hBK
    subst e3
    subst e4
    unfold assume_eq_m
    exact EnvSat.cons (LayerSat.subst hu (Den.conc _)) (assume_eq_go_sound (natToTree 16) hE hda hdb)
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · have e := tree_eq_inv _ _ h1
    subst e
    have e2 := den_conc_inv htg
    subst e2
    rw [tyKind_7] at hBK
    exact EnvSat.cons (LayerSat.sigma hu hda hdb hBK) hE
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => hE)
  have e := tree_eq_inv _ _ h1
  subst e
  have e2 := den_conc_inv htg
  subst e2
  rw [tyKind_8] at hBK
  exact EnvSat.cons (LayerSat.pi hu hda hdb hBK) hE

-- ================================================================
-- Machine facts used by the engine
-- ================================================================

theorem reaches_evals_inv {f x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run f x fs) r) : ∃ y, EvalsTo f x y ∧ Reaches (mDeliver y fs) r :=
  (reaches_append_iff (mStart f x) fs r).mp h

/-- `seed_as(T, f)` applied to `x` runs `f(x)`. -/
theorem cut_apply {p x y : Tree} (h : EvalsTo (pair_snd_m p) x y) :
    EvalsTo (Tree.fork (Tree.stem t_seed_as_apply) (Tree.fork Tree.leaf p)) x y :=
  evals_S (evals_S (evals_K _ _) (evals_stem _ _) (evals_stem _ _)) (evals_K _ _)
    (evals_S (pair_snd_l1 p) (evals_K _ _) h)

theorem cut_reaches {p x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run (pair_snd_m p) x fs) r) :
    Reaches (Machine.run (Tree.fork (Tree.stem t_seed_as_apply) (Tree.fork Tree.leaf p)) x fs) r := by
  obtain ⟨y, hy, hd⟩ := reaches_evals_inv h
  exact reaches_of_evalsTo _ _ _ _ _ (cut_apply hy) hd

theorem fix_sig_stem : ∃ c0, t_fix_sig = Tree.stem c0 := ⟨_, rfl⟩

end DispSeed
