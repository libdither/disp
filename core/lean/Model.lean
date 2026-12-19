/-
  Disp Blessed Core (`B`): what the checker's helper functions mean (Lean 4)
  =========================================================================
  Works on the host functions of `KernelLift.lean` (the `*_m` models), never on trees.
-/
import Tree
import KernelTree
import Lift
import KernelLift
import Spec
import Sem
import Store

namespace DispCore
open KernelTree KernelLift Effects

set_option maxRecDepth 100000

local notation "N1" => Tree.fork Tree.leaf Tree.leaf
local notation "N2" => Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)
local notation "N3" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))
local notation "N4" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))
local notation "N5" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))
local notation "N6" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))
local notation "N7" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))
local notation "N8" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))
local notation "N9" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))))
local notation "N10" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))))
local notation "N11" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))))))
local notation "N12" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))))))
local notation "N13" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf))))))))))))
local notation "N14" => Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf (Tree.fork Tree.leaf Tree.leaf)))))))))))))

-- ================================================================
-- Booleans, selection, `Nat`, `nat_lt`, `tree_eq`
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

theorem Nat_inv : ∀ {v : Tree}, Nat_m v = Tree.leaf → ∃ n : Nat, v = natToTree n := by
  intro v
  induction v with
  | leaf => intro _; exact ⟨0, rfl⟩
  | stem _ => intro h; exact Tree.noConfusion h
  | fork l r _ ihr =>
    intro h
    obtain ⟨hl, hr⟩ := and_inv (c := is_leaf_m l) (x := Nat_m r) h
    have el := is_leaf_inv hl
    subst el
    obtain ⟨n, rfl⟩ := ihr hr
    exact ⟨n + 1, rfl⟩

theorem nat_lt_sound : ∀ {a b : Nat},
    nat_lt_m (natToTree a) (natToTree b) = Tree.leaf → a < b := by
  intro a
  induction a with
  | zero =>
    intro b h
    cases b with
    | zero => exact Tree.noConfusion h
    | succ b => exact Nat.zero_lt_succ b
  | succ a ih =>
    intro b h
    cases b with
    | zero => exact Tree.noConfusion h
    | succ b => exact Nat.succ_lt_succ (ih h)

theorem nat_not_lt_le : ∀ {a b : Nat},
    nat_lt_m (natToTree a) (natToTree b) ≠ Tree.leaf → b ≤ a := by
  intro a
  induction a with
  | zero =>
    intro b h
    cases b with
    | zero => exact Nat.le_refl 0
    | succ b => exact absurd rfl h
  | succ a ih =>
    intro b h
    cases b with
    | zero => exact Nat.zero_le _
    | succ b => exact Nat.succ_le_succ (ih h)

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
  | leaf => intro b h; exact (is_leaf_inv h).symm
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
    intro b; cases b <;> first | exact Or.inl rfl | exact Or.inr rfl
  | stem xs ih =>
    intro b
    cases b with
    | stem c => exact ih c
    | _ => exact Or.inr rfl
  | fork xl xr ihl ihr =>
    intro b
    cases b with
    | fork u w =>
      show selT (tree_eq_m xl u) (tree_eq_m xr w) (Tree.stem Tree.leaf) = Tree.leaf ∨
        selT (tree_eq_m xl u) (tree_eq_m xr w) (Tree.stem Tree.leaf) = Tree.stem Tree.leaf
      rcases ihl u with h | h
      · rw [h]; exact ihr w
      · rw [h]; exact Or.inr rfl
    | _ => exact Or.inr rfl

theorem tree_eq_ne {a b : Tree} (h : a ≠ b) : tree_eq_m a b = Tree.stem Tree.leaf := by
  rcases tree_eq_bool a b with h1 | h1
  · exact absurd (tree_eq_inv a b h1) h
  · exact h1

-- ================================================================
-- Groundings and denotation of symbolic values
-- ================================================================

def symAt : List Tree → Tree → Option Tree
  | [], _ => none
  | a :: r, u =>
    match u with
    | Tree.leaf => some a
    | Tree.fork Tree.leaf u' => symAt r u'
    | _ => none

def lenT : List Tree → Tree
  | [] => Tree.leaf
  | _ :: r => Tree.fork Tree.leaf (lenT r)

theorem symAt_not_stem : ∀ (ρ : List Tree) (c t : Tree), symAt ρ (Tree.stem c) ≠ some t := by
  intro ρ c t h
  cases ρ with
  | nil => cases h
  | cons _ _ => cases h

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

theorem symAt_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {u t : Tree}
    (h : symAt ρ u = some t) : symAt ρ' u = some t := by
  obtain ⟨e, rfl⟩ := he
  exact symAt_append _ _ _ _ h

inductive Den (ρ : List Tree) : Tree → Tree → Prop where
  | conc (t : Tree) : Den ρ (Tree.stem t) t
  | stemv {c t : Tree} : Den ρ c t → Den ρ (Tree.fork Tree.leaf c) (Tree.stem t)
  | forkv {l r a b : Tree} : Den ρ l a → Den ρ r b →
      Den ρ (Tree.fork N1 (Tree.fork l r)) (Tree.fork a b)
  | sym {u t : Tree} : symAt ρ u = some t → Den ρ (Tree.fork N2 u) t
  | eq1 {x tx : Tree} : Den ρ x tx → Den ρ (Tree.fork N3 x) (tree_eq_c1 tx)

theorem den_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {v t : Tree} (h : Den ρ v t) : Den ρ' v t := by
  obtain ⟨e, rfl⟩ := he
  induction h with
  | conc t => exact Den.conc t
  | stemv _ ih => exact Den.stemv ih
  | forkv _ _ ih1 ih2 => exact Den.forkv ih1 ih2
  | sym h => exact Den.sym (symAt_append _ _ _ _ h)
  | eq1 _ ih => exact Den.eq1 ih

theorem den_det {ρ : List Tree} {v t1 : Tree} (h1 : Den ρ v t1) :
    ∀ {t2 : Tree}, Den ρ v t2 → t1 = t2 := by
  induction h1 with
  | conc t => intro t2 h2; cases h2; rfl
  | stemv _ ih => intro t2 h2; cases h2 with | stemv h2' => rw [ih h2']
  | forkv _ _ ih1 ih2 => intro t2 h2; cases h2 with | forkv ha hb => rw [ih1 ha, ih2 hb]
  | sym h => intro t2 h2; cases h2 with | sym h' => exact Option.some.inj (h.symm.trans h')
  | eq1 _ ih => intro t2 h2; cases h2 with | eq1 h => rw [ih h]

theorem den_conc_inv {ρ : List Tree} {c t : Tree} (h : Den ρ (Tree.stem c) t) : t = c := by
  cases h; rfl

theorem den_stemv_inv {ρ : List Tree} {c t : Tree} (h : Den ρ (Tree.fork Tree.leaf c) t) :
    ∃ t', t = Tree.stem t' ∧ Den ρ c t' := by
  cases h with | stemv h' => exact ⟨_, rfl, h'⟩

theorem den_forkv_inv {ρ : List Tree} {p t : Tree} (h : Den ρ (Tree.fork N1 p) t) :
    ∃ l r a b, p = Tree.fork l r ∧ t = Tree.fork a b ∧ Den ρ l a ∧ Den ρ r b := by
  cases h with | forkv h1 h2 => exact ⟨_, _, _, _, rfl, rfl, h1, h2⟩

theorem den_sym_inv {ρ : List Tree} {u t : Tree} (h : Den ρ (Tree.fork N2 u) t) :
    symAt ρ u = some t := by
  cases h with | sym h' => exact h'

theorem den_eq1_inv {ρ : List Tree} {x t : Tree} (h : Den ρ (Tree.fork N3 x) t) :
    ∃ tx, Den ρ x tx ∧ t = tree_eq_c1 tx := by
  cases h with | eq1 hx => exact ⟨_, hx, rfl⟩

-- ================================================================
-- Shape tests on symbolic values
-- ================================================================

theorem tagged_inv {v tag : Tree}
    (h : selT (is_fork_m v) (tree_eq_m (pair_fst_m v) tag) tFalse = Tree.leaf) :
    ∃ p, v = Tree.fork tag p := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl⟩ := is_fork_inv h1
  exact ⟨b, congrArg (fun a => Tree.fork a b) (tree_eq_inv _ _ h2)⟩

theorem v_is_sym_inv {v : Tree} (h : v_is_sym_m v = Tree.leaf) :
    ∃ u, v = Tree.fork N2 u := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl⟩ := is_fork_inv h1
  have e : a = N2 := tree_eq_inv _ _ h2
  subst e; exact ⟨b, rfl⟩

theorem v_is_eq1_inv {v : Tree} (h : v_is_eq1_m v = Tree.leaf) :
    ∃ p, v = Tree.fork N3 p := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨a, b, rfl⟩ := is_fork_inv h1
  have e : a = N3 := tree_eq_inv _ _ h2
  subst e; exact ⟨b, rfl⟩

theorem v_is_leaf_sound {ρ : List Tree} {v t : Tree}
    (h : v_is_leaf_m v = Tree.leaf) (hd : Den ρ v t) : t = Tree.leaf := by
  obtain ⟨h1, h2⟩ := and_inv h
  obtain ⟨c, rfl⟩ := is_stem_inv h1
  have e : c = Tree.leaf := is_leaf_inv h2
  subst e; exact den_conc_inv hd

theorem v_is_stem_sound {ρ : List Tree} {v t : Tree}
    (h : v_is_stem_m v = Tree.leaf) (hd : Den ρ v t) :
    ∃ c, t = Tree.stem c ∧ Den ρ (v_child_m v) c := by
  rcases or_inv h with h1 | h2
  · obtain ⟨c, rfl⟩ := tagged_inv h1
    obtain ⟨t', rfl, hc⟩ := den_stemv_inv hd
    exact ⟨t', rfl, hc⟩
  · obtain ⟨h3, h4⟩ := and_inv h2
    obtain ⟨c, rfl⟩ := is_stem_inv h3
    obtain ⟨c', rfl⟩ := is_stem_inv h4
    have e2 := den_conc_inv hd
    subst e2
    exact ⟨c', rfl, Den.conc c'⟩

theorem v_is_fork_sound {ρ : List Tree} {v t : Tree}
    (h : v_is_fork_m v = Tree.leaf) (hd : Den ρ v t) :
    ∃ a b, t = Tree.fork a b ∧ Den ρ (v_left_m v) a ∧ Den ρ (v_right_m v) b := by
  rcases or_inv h with h1 | h2
  · obtain ⟨p, rfl⟩ := tagged_inv h1
    obtain ⟨l, r, a, b, rfl, rfl, hl, hr⟩ := den_forkv_inv hd
    exact ⟨a, b, rfl, hl, hr⟩
  · obtain ⟨h3, h4⟩ := and_inv h2
    obtain ⟨c, rfl⟩ := is_stem_inv h3
    obtain ⟨a, b, rfl⟩ := is_fork_inv h4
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

theorem v_not_k_sound {ρ : List Tree} {v t : Tree}
    (h : v_not_k_m v = Tree.leaf) (hd : Den ρ v t) :
    ∀ w, t ≠ Tree.fork Tree.leaf w := by
  intro w e
  rcases or_inv h with h1 | h1
  · have e1 := v_is_leaf_sound h1 hd
    rw [e1] at e; exact Tree.noConfusion e
  rcases or_inv h1 with h2 | h2
  · obtain ⟨c, hc, _⟩ := v_is_stem_sound h2 hd
    rw [hc] at e; exact Tree.noConfusion e
  obtain ⟨h3, h4⟩ := and_inv h2
  obtain ⟨a, b, hab, ha, _⟩ := v_is_fork_sound h3 hd
  rw [hab] at e
  have ea : a = Tree.leaf := (Tree.fork.inj e).1
  rcases or_inv h4 with h5 | h5
  · obtain ⟨c, hc, _⟩ := v_is_stem_sound h5 ha
    rw [hc] at ea; exact Tree.noConfusion ea
  · obtain ⟨x, y, hxy, _, _⟩ := v_is_fork_sound h5 ha
    rw [hxy] at ea; exact Tree.noConfusion ea

theorem den_v_stem {ρ : List Tree} {c t : Tree} (h : Den ρ c t) :
    Den ρ (v_stem_m c) (Tree.stem t) := by
  cases c with
  | leaf => cases h
  | stem c0 => have e := den_conc_inv h; subst e; exact Den.conc _
  | fork _ _ => exact Den.stemv h

theorem den_v_fork {ρ : List Tree} {l r a b : Tree} (hl : Den ρ l a) (hr : Den ρ r b) :
    Den ρ (v_fork_m l r) (Tree.fork a b) := by
  cases l with
  | leaf => cases hl
  | stem l0 =>
    cases r with
    | leaf => cases hr
    | stem r0 =>
      have e1 := den_conc_inv hl; have e2 := den_conc_inv hr; subst e1; subst e2
      exact Den.conc _
    | fork _ _ => exact Den.forkv hl hr
  | fork _ _ => exact Den.forkv hl hr

-- ================================================================
-- Symbolic machine states & forward/backward simulation
-- ================================================================

inductive DenStack (ρ : List Tree) : Tree → List Frame → Prop where
  | nil : DenStack ρ Tree.leaf []
  | to {a ta st : Tree} {fs : List Frame} : Den ρ a ta → DenStack ρ st fs →
      DenStack ρ (Tree.fork (Tree.fork Tree.leaf a) st) (Frame.to ta :: fs)
  | res {fn tfn st : Tree} {fs : List Frame} : Den ρ fn tfn → DenStack ρ st fs →
      DenStack ρ (Tree.fork (Tree.fork N1 fn) st) (Frame.res tfn :: fs)
  | s {b x tb tx st : Tree} {fs : List Frame} : Den ρ b tb → Den ρ x tx → DenStack ρ st fs →
      DenStack ρ (Tree.fork (Tree.fork N2 (Tree.fork b x)) st) (Frame.s tb tx :: fs)
  | fam {f x F X st : Tree} {fs : List Frame} : Den ρ f F → Den ρ x X → DenStack ρ st fs →
      DenStack ρ (.fork (.fork N3 (.fork f x)) st) (.fam F X :: fs)

inductive DenMach (ρ : List Tree) : Tree → Machine → Prop where
  | done {v t : Tree} : Den ρ v t → DenMach ρ (Tree.fork Tree.leaf v) (Machine.done t)
  | run {f x st tf tx : Tree} {fs : List Frame} : Den ρ f tf → Den ρ x tx → DenStack ρ st fs →
      DenMach ρ (Tree.fork N1 (Tree.fork f (Tree.fork x st))) (Machine.run tf tx fs)
  | stuck {f x st tf tx : Tree} {fs : List Frame} : Den ρ f tf → Den ρ x tx → DenStack ρ st fs →
      DenMach ρ (Tree.fork N2 (Tree.fork f (Tree.fork x st))) (Machine.run tf tx fs)

def Sim (ρ : List Tree) (mach : Tree) (M : Machine) : Prop :=
  ∃ M', DenMach ρ mach M' ∧ ∀ r, Reaches M' r → Reaches M r

def invHalt : Tree := .fork N2 (.fork tFalse (.fork tFalse (.fork (.fork .leaf tFalse) .leaf)))

/-- Backward simulation for `StepHyp`: either `mach` halted conservatively (`invHalt`)
    or its denotation reaches the original result, including requests with a continuation. -/
def InvSim (result : Tree) (ρ : List Tree) (mach : Tree) : Prop :=
  mach = invHalt ∨ ∃ M', DenMach ρ mach M' ∧ Reaches M' result

theorem denStack_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {st : Tree} {fs : List Frame}
    (h : DenStack ρ st fs) : DenStack ρ' st fs := by
  induction h with
  | nil => exact DenStack.nil
  | to ha _ ih => exact DenStack.to (den_ext he ha) ih
  | res ha _ ih => exact DenStack.res (den_ext he ha) ih
  | fam hf hx _ ih => exact .fam (den_ext he hf) (den_ext he hx) ih
  | s hb hx _ ih => exact DenStack.s (den_ext he hb) (den_ext he hx) ih

theorem denMach_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {m : Tree} {M : Machine}
    (h : DenMach ρ m M) : DenMach ρ' m M := by
  cases h with
  | done hv => exact DenMach.done (den_ext he hv)
  | run hf hx hst => exact DenMach.run (den_ext he hf) (den_ext he hx) (denStack_ext he hst)
  | stuck hf hx hst => exact DenMach.stuck (den_ext he hf) (den_ext he hx) (denStack_ext he hst)

theorem sim_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {m : Tree} {M : Machine}
    (h : Sim ρ m M) : Sim ρ' m M := by
  obtain ⟨M', hd, hr⟩ := h
  exact ⟨M', denMach_ext he hd, hr⟩

theorem invSim_ext {result : Tree} {ρ ρ' : List Tree} (he : Ext ρ ρ') {m : Tree}
    (h : InvSim result ρ m) : InvSim result ρ' m := by
  rcases h with rfl | ⟨M', hd, hr⟩
  · exact Or.inl rfl
  · exact Or.inr ⟨M', denMach_ext he hd, hr⟩

theorem denMach_resume {ρ : List Tree} {m : Tree} {M : Machine}
    (h : DenMach ρ m M) : DenMach ρ (m_resume_m m) M := by
  cases h with
  | done hv => exact DenMach.done hv
  | run hf hx hst => exact DenMach.run hf hx hst
  | stuck hf hx hst => exact DenMach.run hf hx hst

theorem sim_resume {ρ : List Tree} {m : Tree} {M : Machine}
    (h : Sim ρ m M) : Sim ρ (m_resume_m m) M := by
  obtain ⟨M', hd, hr⟩ := h
  exact ⟨M', denMach_resume hd, hr⟩

theorem sim_den {ρ : List Tree} {m : Tree} {M : Machine} (h : DenMach ρ m M) : Sim ρ m M :=
  ⟨M, h, fun _ hr => hr⟩

theorem sim_trans {ρ : List Tree} {m : Tree} {M M2 : Machine} (h : Sim ρ m M)
    (h2 : ∀ r, Reaches M r → Reaches M2 r) : Sim ρ m M2 := by
  obtain ⟨M', hd, hr⟩ := h
  exact ⟨M', hd, fun r x => h2 r (hr r x)⟩

theorem reaches_run_leaf {x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (mDeliver (Tree.stem x) fs) r) : Reaches (Machine.run Tree.leaf x fs) r := by
  rw [← reaches_of_settle, mSettle_leaf, reaches_of_settle]; exact h

theorem reaches_run_leaf_inv {x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run Tree.leaf x fs) r) : Reaches (mDeliver (Tree.stem x) fs) r := by
  rw [← reaches_of_settle, mSettle_leaf, reaches_of_settle] at h; exact h

theorem reaches_run_stem {c x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (mDeliver (Tree.fork c x) fs) r) : Reaches (Machine.run (Tree.stem c) x fs) r := by
  rw [← reaches_of_settle, mSettle_stem, reaches_of_settle]; exact h

theorem reaches_run_stem_inv {c x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run (Tree.stem c) x fs) r) : Reaches (mDeliver (Tree.fork c x) fs) r := by
  rw [← reaches_of_settle, mSettle_stem, reaches_of_settle] at h; exact h

theorem reaches_run_fork {a b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (mRule (Tree.fork a b) x fs) r) : Reaches (Machine.run (Tree.fork a b) x fs) r :=
  reaches_of_step h

theorem reaches_run_fork_inv {a b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run (Tree.fork a b) x fs) r) : Reaches (mRule (Tree.fork a b) x fs) r :=
  (reaches_iff_step _ _).mp h

theorem mDeliver_nil (v : Tree) : mDeliver v [] = Machine.done v := by simp [mDeliver]
theorem mDeliver_to (v a : Tree) (fs : List Frame) :
    mDeliver v (Frame.to a :: fs) = Machine.run v a fs := by simp [mDeliver]
theorem mDeliver_res (v fn : Tree) (fs : List Frame) :
    mDeliver v (Frame.res fn :: fs) = Machine.run fn v fs := by simp [mDeliver]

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
  · rw [mRule_SK]; exact reaches_run_fork_inv h
  · exact h
  · exact h

theorem reaches_S_inv {c b x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run (Tree.fork (Tree.stem c) b) x fs) r) :
    Reaches (Machine.run c x (Frame.s b x :: fs)) r := by
  have h1 := reaches_run_fork_inv h
  rcases c with _ | _ | ⟨(_ | _ | _), cv⟩
  · exact h1
  · exact h1
  · rw [mRule_SK] at h1; exact reaches_run_fork h1
  · exact h1
  · exact h1

theorem deliver_S_K_inv {t u x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (mDeliver t (Frame.s (Tree.fork Tree.leaf u) x :: fs)) r) :
    Reaches (Machine.run t u fs) r := by
  rcases t with _ | _ | ⟨(_ | _ | _), tw⟩
  · exact h
  · exact h
  · exact reaches_run_fork h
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
         rw [mDeliver_res] at h2; exact h2)

theorem deliver_S_notK_inv {t b x : Tree} {fs : List Frame} {r : Tree}
    (hnk : ∀ w, t ≠ Tree.fork Tree.leaf w)
    (h : Reaches (mDeliver t (Frame.s b x :: fs)) r) :
    Reaches (Machine.run b x (Frame.res t :: fs)) r := by
  rcases t with _ | _ | ⟨(_ | _ | _), tw⟩
  · rcases b with _ | _ | ⟨(_ | _ | _), bu⟩ <;> first | exact h | exact reaches_run_fork (by simpa [mRule, mDeliver] using h)
  · rcases b with _ | _ | ⟨(_ | _ | _), bu⟩ <;> first | exact h | exact reaches_run_fork (by simpa [mRule, mDeliver] using h)
  · exact absurd rfl (hnk tw)
  · rcases b with _ | _ | ⟨(_ | _ | _), bu⟩ <;> first | exact h | exact reaches_run_fork (by simpa [mRule, mDeliver] using h)
  · rcases b with _ | _ | ⟨(_ | _ | _), bu⟩ <;> first | exact h | exact reaches_run_fork (by simpa [mRule, mDeliver] using h)

theorem deliver_S_eval {t b x u r : Tree} {fs : List Frame}
    (e : EvalsTo b x u) (h : Reaches (.run t u fs) r) :
    Reaches (mDeliver t (.s b x :: fs)) r :=
  deliver_S_lazy (reaches_of_evalsTo b x u (.res t :: fs) r e (by rwa [mDeliver_res]))

theorem deliver_S_I_inv {t x r : Tree} {fs : List Frame}
    (h : Reaches (mDeliver t (.s t_id_comb x :: fs)) r) :
    Reaches (.run t x fs) r := by
  have finish : Reaches (.run t_id_comb x (.res t :: fs)) r → Reaches (.run t x fs) r := by
    intro call
    obtain ⟨_, e, rest⟩ := (reaches_append_iff (mStart t_id_comb x) (.res t :: fs) r).mp call
    rwa [evalsTo_det e (evals_I x), mDeliver_res] at rest
  rcases t with _ | _ | ⟨(_ | _ | _), w⟩ <;> first | exact finish h | exact reaches_run_fork h

theorem sim_deliver {ρ : List Tree} {st : Tree} {fs : List Frame} (hst : DenStack ρ st fs) :
    ∀ {v t : Tree}, Den ρ v t → Sim ρ (m_deliver_go_m st (Tree.stem Tree.leaf) v) (mDeliver t fs) := by
  induction hst with
  | nil => intro v t hv; rw [mDeliver_nil]; exact sim_den (DenMach.done hv)
  | to ha hst _ => intro v t hv; rw [mDeliver_to]; exact sim_den (DenMach.run hv ha hst)
  | res hfn hst _ => intro v t hv; rw [mDeliver_res]; exact sim_den (DenMach.run hfn hv hst)
  | fam hf hx hs _ => intro v t hv; rw [mDeliver]; exact sim_den (.run hf hx (.to hv hs))
  | @s b x tb tx st fs hb hx hst ih =>
    intro v t hv
    have e : m_deliver_go_m (Tree.fork (Tree.fork N2 (Tree.fork b x)) st) (Tree.stem Tree.leaf) v =
        selT (v_k_shaped_m v) (m_deliver_go_m st (Tree.stem Tree.leaf) (v_right_m v))
          (selT (selT (v_k_shaped_m b) (selT (v_not_k_m v) (.stem .leaf) .leaf) (.stem .leaf))
            (Tree.fork N1 (Tree.fork v (Tree.fork (v_right_m b) st)))
            (selT (selT (tree_eq_m b (.stem t_id_comb)) (selT (v_not_k_m v) (.stem .leaf) .leaf) (.stem .leaf))
              (Tree.fork N1 (Tree.fork v (Tree.fork x st)))
              (Tree.fork N1 (Tree.fork b (Tree.fork x (Tree.fork (Tree.fork N1 v) st)))))) := rfl
    rw [e]
    refine selT_ind (P := fun m => Sim ρ m (mDeliver t (Frame.s tb tx :: fs))) (fun hk => ?_) (fun _ => ?_)
    · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hv; exact ih hw
    · refine selT_ind (P := fun m => Sim ρ m (mDeliver t (Frame.s tb tx :: fs))) (fun hk => ?_) (fun _ => ?_)
      · obtain ⟨u, rfl, hu⟩ := v_k_shaped_sound (and_inv hk).1 hb
        exact ⟨_, DenMach.run hv hu hst, fun _ => deliver_S_eval (evals_K u tx)⟩
      · refine selT_ind (P := fun m => Sim ρ m (mDeliver t (Frame.s tb tx :: fs))) (fun hid => ?_) (fun _ => ?_)
        · rw [tree_eq_inv _ _ (and_inv hid).1] at hb
          rw [den_conc_inv hb]
          exact ⟨_, DenMach.run hv hx hst, fun _ => deliver_S_eval (evals_I tx)⟩
        · exact ⟨_, DenMach.run hb hx (DenStack.res hv hst), fun _ => deliver_S_lazy⟩

theorem inv_deliver {result : Tree} {ρ : List Tree} {st : Tree} {fs : List Frame} (hst : DenStack ρ st fs) :
    ∀ {v t : Tree}, Den ρ v t → Reaches (mDeliver t fs) result → InvSim result ρ (m_deliver_go_m st Tree.leaf v) := by
  induction hst with
  | nil =>
    intro v t hv hr; rw [mDeliver_nil] at hr
    exact Or.inr ⟨_, DenMach.done hv, hr⟩
  | to ha hst _ =>
    intro v t hv hr; rw [mDeliver_to] at hr
    exact Or.inr ⟨_, DenMach.run hv ha hst, hr⟩
  | res hfn hst _ =>
    intro v t hv hr; rw [mDeliver_res] at hr
    exact Or.inr ⟨_, DenMach.run hfn hv hst, hr⟩
  | fam hf hx hs _ => intro v t hv hr; rw [mDeliver] at hr; exact .inr ⟨_, .run hf hx (.to hv hs), hr⟩
  | @s b x tb tx st fs hb hx hst ih =>
    intro v t hv hr
    have e : m_deliver_go_m (Tree.fork (Tree.fork N2 (Tree.fork b x)) st) Tree.leaf v =
        selT (v_k_shaped_m v) (m_deliver_go_m st Tree.leaf (v_right_m v))
          (selT (selT (v_k_shaped_m b) (selT (v_not_k_m v) (.stem .leaf) .leaf) (.stem .leaf))
            (Tree.fork N1 (Tree.fork v (Tree.fork (v_right_m b) st)))
            (selT (selT (tree_eq_m b (.stem t_id_comb)) (selT (v_not_k_m v) (.stem .leaf) .leaf) (.stem .leaf))
              (Tree.fork N1 (Tree.fork v (Tree.fork x st)))
              (selT (selT (selT (v_is_eq1_m v) tFalse tTrue)
                  (selT (v_not_k_m v) tFalse tTrue) tFalse)
                invHalt
                (Tree.fork N1 (Tree.fork b (Tree.fork x (Tree.fork (Tree.fork N1 v) st))))))) := rfl
    rw [e]
    refine selT_ind (P := fun m => InvSim result ρ m) (fun hk => ?_) (fun _ => ?_)
    · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hv
      exact ih hw hr
    · refine selT_ind (P := fun m => InvSim result ρ m) (fun hk => ?_) (fun _ => ?_)
      · obtain ⟨u, rfl, hu⟩ := v_k_shaped_sound (and_inv hk).1 hb
        exact Or.inr ⟨_, DenMach.run hv hu hst, deliver_S_K_inv hr⟩
      · refine selT_ind (P := InvSim result ρ) (fun hid => ?_) (fun _ => ?_)
        · rw [tree_eq_inv _ _ (and_inv hid).1] at hb
          rw [den_conc_inv hb] at hr
          exact Or.inr ⟨_, DenMach.run hv hx hst, deliver_S_I_inv hr⟩
        · refine selT_ind (P := InvSim result ρ) (fun _ => Or.inl rfl) (fun hnk => ?_)
          refine Or.inr ⟨_, DenMach.run hb hx (DenStack.res hv hst), deliver_S_notK_inv ?_ hr⟩
          by_cases eq : v_is_eq1_m v = .leaf
          · obtain ⟨_, rfl⟩ := v_is_eq1_inv eq
            obtain ⟨arg, _, rfl⟩ := den_eq1_inv hv
            intro w e
            cases arg <;> cases e
          rw [selT_neg eq] at hnk
          exact v_not_k_sound (not_false_inv hnk) hv

-- ================================================================
-- `decode_branch_fn` evaluation lemma (for `RInv`, handles `cond` natively)
-- ================================================================

theorem decode_branch_fn_sound {ρ : List Tree} {sf tsf tv_br fv_br : Tree}
    (h : decode_branch_fn_m sf = Tree.stem (Tree.fork tv_br fv_br)) (hsf : Den ρ sf tsf) :
    ∃ tth tel,
      Den ρ tv_br tth ∧ Den ρ fv_br tel ∧
      EvalsTo tsf Tree.leaf tth ∧ (∀ r, r ≠ Tree.leaf → EvalsTo tsf r tel) := by
  unfold decode_branch_fn_m at h
  rcases selT_cases h with ⟨hff, h1⟩ | ⟨_, hf⟩
  · obtain ⟨hf, hfl⟩ := and_inv hff
    rcases selT_cases h1 with ⟨hkall, h2⟩ | ⟨_, hf⟩
    · injection h2 with h2; injection h2 with etv efv; subst etv; subst efv
      obtain ⟨hk1, hk23⟩ := and_inv hkall
      obtain ⟨hk2, heq⟩ := and_inv hk23
      obtain ⟨fl, fr, rfl, hdl, hdr⟩ := v_is_fork_sound hf hsf
      obtain ⟨fll, flr, rfl, hdll, hdlr⟩ := v_is_fork_sound hfl hdl
      obtain ⟨el1, rfl, hel1⟩ := v_k_shaped_sound hk1 hdlr
      obtain ⟨frr, rfl, hfrr⟩ := v_k_shaped_sound hk2 hdr
      rw [tree_eq_inv _ _ heq] at hfrr
      cases den_det hfrr hdlr
      refine ⟨fll, el1, hdll, hel1, evals_triage_leaf _ _ _, fun r hr => ?_⟩
      cases r with
      | leaf => exact absurd rfl hr
      | stem c => exact evals_triage_stem (evals_K el1 c)
      | fork a b => exact evals_triage_fork (evals_K _ a) (evals_K el1 b)
    · exact Tree.noConfusion hf
  · exact Tree.noConfusion hf

theorem v_eq1_sound {ρ : List Tree} {v tv : Tree}
    (h : v_is_eq1_m v = Tree.leaf) (hv : Den ρ v tv) :
    ∃ tx, Den ρ (pair_snd_m v) tx ∧ tv = tree_eq_c1 tx := by
  obtain ⟨x, rfl⟩ := v_is_eq1_inv h
  exact den_eq1_inv hv

theorem K_eval_true (v : Tree) : EvalsTo (Tree.fork Tree.leaf Tree.leaf) v tTrue :=
  evals_K Tree.leaf v

theorem K_eval_false_absurd {v : Tree} (h : EvalsTo (Tree.fork Tree.leaf (Tree.stem Tree.leaf)) v tTrue) :
    False :=
  Tree.noConfusion (evalsTo_det h (evals_K (Tree.stem Tree.leaf) v))

-- ================================================================
-- Environments (9 layers: 1..9)
-- ================================================================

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
      intro a hs; cases hs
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
        · cases e; rcases hc with hc | hc
          · exact ihl a' hc
          · exact ihr a' hc
      | forkl hc => exact ihl a hc
      | forkr hc => exact ihr a hc
  exact fun a => key a a (Sub.refl a)

inductive LayerSat (ρ : List Tree) (n : Nat) : Tree → Prop where
  | subst {u v t : Tree} : symAt ρ u = some t → Den ρ v t →
      LayerSat ρ n (Tree.fork N1 (Tree.fork u v))
  | eq {a b t : Tree} : Den ρ a t → Den ρ b t →
      LayerSat ρ n (Tree.fork N2 (Tree.fork a b))
  | pred {v P t tP : Tree} : Den ρ v t → Den ρ P tP → EvalsTo tP t tTrue →
      LayerSat ρ n (Tree.fork N3 (Tree.fork v P))
  | valid {f v tf x : Tree} {j : Nat} : Den ρ f tf → Den ρ v x →
      (∀ y, StrictSub y x → ∀ r, EvalsTo tf y r → ValidEff j r) →
      LayerSat ρ n (.fork N4 (.fork (.fork f (natToTree j)) v))
  | pi {f A F tf TA TF : Tree} : Den ρ f tf → Den ρ A TA → Den ρ F TF →
      (∀ a, BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) →
      LayerSat ρ n (Tree.fork N5 (Tree.fork f (Tree.fork A F)))
  | recur {f A F orig tf TA TF to : Tree} : Den ρ f tf → Den ρ A TA → Den ρ F TF → Den ρ orig to →
      (∀ a, StrictSub a to → BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) →
      LayerSat ρ n (Tree.fork N6 (Tree.fork f (Tree.fork (Tree.fork A F) orig)))
  | univ {v T : Tree} {k : Nat} : Den ρ v T → (∃ P, TySem k T P) →
      LayerSat ρ n (Tree.fork N7 (Tree.fork v (natToTree k)))
  | typed {u X a T : Tree} : Den ρ u a → Den ρ X T → BUp n T a →
      LayerSat ρ n (Tree.fork N8 (Tree.fork u X))
  | memo {f x u tf tx tu : Tree} : Den ρ f tf → Den ρ x tx → symAt ρ u = some tu →
      EvalsTo tf tx tu →
      LayerSat ρ n (Tree.fork N9 (Tree.fork (Tree.fork f x) u))
  | neq {a b ta tb : Tree} : Den ρ a ta → Den ρ b tb → ta ≠ tb →
      LayerSat ρ n (Tree.fork N10 (Tree.fork a b))
  | w {v A B t TA TB : Tree} : Den ρ v t → Den ρ A TA → Den ρ B TB →
      WUp (BLo n) (BUp n) TA TB t →
      LayerSat ρ n (Tree.fork N11 (Tree.fork v (Tree.fork A B)))
  -- A stem tag cannot match a core operation. Its payload is opaque to the core.
  | foreign (tag data : Tree) : LayerSat ρ n (Tree.fork (Tree.stem tag) data)

inductive ListSat (ρ : List Tree) : Nat → Tree → Prop where
  | nil {n : Nat} : ListSat ρ n Tree.leaf
  | cons {n : Nat} {l e : Tree} : LayerSat ρ n l → ListSat ρ n e → ListSat ρ n (Tree.fork l e)

structure StoreSat (s : SoundStore) (ρ : List Tree) (n : Nat) (env : Tree) : Prop where
  clear : pair_fst_m env = tFalse
  lists : ∀ i, ListSat ρ n (s.read i env)

theorem StoreSat.empty {s : SoundStore} {ρ : List Tree} {n : Nat} : StoreSat s ρ n s.empty :=
  ⟨s.clear, fun i => by rw [s.start]; exact .nil⟩

-- Lowering the index at a W descent affects every view, including aliased logs.
theorem StoreSat.push {s : SoundStore} {ρ : List Tree} {n m : Nat} {env l : Tree}
    (h : StoreSat s ρ n env) (i : Bucket)
    (keep : ∀ {xs}, ListSat ρ n xs → ListSat ρ m xs)
    (add : ∀ {xs}, ListSat ρ n xs → ListSat ρ m (.fork l xs)) :
    StoreSat s ρ m (s.push i env l) := by
  refine ⟨(s.flag ..).trans h.clear, fun j => ?_⟩
  rw [s.update]
  split
  · exact add (h.lists j)
  · exact keep (h.lists j)

theorem StoreSat.insert {s : SoundStore} {ρ : List Tree} {n : Nat} {env l : Tree}
    (h : StoreSat s ρ n env) (i : Bucket) (hl : LayerSat ρ n l) :
    StoreSat s ρ n (s.push i env l) :=
  h.push i (fun h => h) (fun h => .cons hl h)

abbrev EnvSat := StoreSat activeStore

theorem EnvSat.empty {ρ : List Tree} {n : Nat} : EnvSat ρ n t_empty_env :=
  StoreSat.empty (s := activeStore)

abbrev pushSubst := activeStore.push .subst
theorem envSat_subst {ρ n env} (h : EnvSat ρ n env) : ListSat ρ n (activeStore.read .subst env) := h.lists .subst
theorem envSat_push_subst {ρ n env l} (h : EnvSat ρ n env) (hl : LayerSat ρ n l) :
    EnvSat ρ n (pushSubst env l) := h.insert .subst hl

abbrev pushMemo := activeStore.push .memo
theorem envSat_memo {ρ n env} (h : EnvSat ρ n env) : ListSat ρ n (activeStore.read .memo env) := h.lists .memo
theorem envSat_push_memo {ρ n env l} (h : EnvSat ρ n env) (hl : LayerSat ρ n l) :
    EnvSat ρ n (pushMemo env l) := h.insert .memo hl

abbrev pushPred := activeStore.push .pred
theorem envSat_pred {ρ n env} (h : EnvSat ρ n env) : ListSat ρ n (activeStore.read .pred env) := h.lists .pred
theorem envSat_push_pred {ρ n env l} (h : EnvSat ρ n env) (hl : LayerSat ρ n l) :
    EnvSat ρ n (pushPred env l) := h.insert .pred hl

abbrev pushEqs := activeStore.push .eqs
theorem envSat_eqs {ρ n env} (h : EnvSat ρ n env) : ListSat ρ n (activeStore.read .eqs env) := h.lists .eqs
theorem envSat_push_eqs {ρ n env l} (h : EnvSat ρ n env) (hl : LayerSat ρ n l) :
    EnvSat ρ n (pushEqs env l) := h.insert .eqs hl

abbrev pushFact := activeStore.push .facts
theorem envSat_facts {ρ n env} (h : EnvSat ρ n env) : ListSat ρ n (activeStore.read .facts env) := h.lists .facts
theorem envSat_push_facts {ρ n env l} (h : EnvSat ρ n env) (hl : LayerSat ρ n l) :
    EnvSat ρ n (pushFact env l) := h.insert .facts hl

theorem layerSat_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {n : Nat} {l : Tree}
    (h : LayerSat ρ n l) : LayerSat ρ' n l := by
  cases h with
  | subst hu hv => exact LayerSat.subst (symAt_ext he hu) (den_ext he hv)
  | eq ha hb => exact LayerSat.eq (den_ext he ha) (den_ext he hb)
  | pred hv hP hev => exact LayerSat.pred (den_ext he hv) (den_ext he hP) hev
  | valid hf hv ih => exact .valid (den_ext he hf) (den_ext he hv) ih
  | pi hf hA hF hp => exact LayerSat.pi (den_ext he hf) (den_ext he hA) (den_ext he hF) hp
  | recur hf hA hF ho hp =>
    exact LayerSat.recur (den_ext he hf) (den_ext he hA) (den_ext he hF) (den_ext he ho) hp
  | univ hv hT => exact LayerSat.univ (den_ext he hv) hT
  | typed hu hX hb => exact LayerSat.typed (den_ext he hu) (den_ext he hX) hb
  | memo hf hx hu hev => exact LayerSat.memo (den_ext he hf) (den_ext he hx) (symAt_ext he hu) hev
  | neq ha hb hne => exact LayerSat.neq (den_ext he ha) (den_ext he hb) hne
  | w hv hA hB hw => exact LayerSat.w (den_ext he hv) (den_ext he hA) (den_ext he hB) hw
  | foreign tag data => exact .foreign tag data

theorem listSat_ext {ρ ρ' : List Tree} (he : Ext ρ ρ') {n : Nat} {xs : Tree}
    (h : ListSat ρ n xs) : ListSat ρ' n xs := by
  induction h with
  | nil => exact ListSat.nil
  | cons hl _ ih => exact ListSat.cons (layerSat_ext he hl) ih


theorem envSat_ext {s : SoundStore} {ρ ρ' : List Tree} (he : Ext ρ ρ') {n : Nat} {env : Tree}
    (h : StoreSat s ρ n env) : StoreSat s ρ' n env :=
  ⟨h.clear, fun i => listSat_ext he (h.lists i)⟩

theorem layerSat_le {ρ : List Tree} {m n : Nat} (hmn : m ≤ n) {l : Tree}
    (h : LayerSat ρ n l) : LayerSat ρ m l := by
  cases h with
  | subst hu hv => exact LayerSat.subst hu hv
  | eq ha hb => exact LayerSat.eq ha hb
  | pred hv hP hev => exact LayerSat.pred hv hP hev
  | valid hf hv ih => exact .valid hf hv ih
  | pi hf hA hF hp =>
    refine LayerSat.pi hf hA hF (fun a ha B hB => ?_)
    obtain ⟨y, h1, h2⟩ := hp a (BLo_le hmn _ _ ha) B hB
    exact ⟨y, h1, BUp_le hmn _ _ h2⟩
  | recur hf hA hF ho hp =>
    refine LayerSat.recur hf hA hF ho (fun a hs ha B hB => ?_)
    obtain ⟨y, h1, h2⟩ := hp a hs (BLo_le hmn _ _ ha) B hB
    exact ⟨y, h1, BUp_le hmn _ _ h2⟩
  | univ hv hT => exact LayerSat.univ hv hT
  | typed hu hX hb => exact LayerSat.typed hu hX (BUp_le hmn _ _ hb)
  | memo hf hx hu hev => exact LayerSat.memo hf hx hu hev
  | neq ha hb hne => exact LayerSat.neq ha hb hne
  | w hv hA hB hw =>
    exact LayerSat.w hv hA hB (WUp_mono (BLo_le hmn) (BUp_le hmn) hw)
  | foreign tag data => exact .foreign tag data

theorem listSat_le {ρ : List Tree} {m n : Nat} (hmn : m ≤ n) {xs : Tree}
    (h : ListSat ρ n xs) : ListSat ρ m xs := by
  induction h generalizing m with
  | nil => exact ListSat.nil
  | cons hl _ ih => exact ListSat.cons (layerSat_le hmn hl) (ih hmn)


section
open SoundStore

theorem ListSat.project {ρ n xs} (h : ListSat ρ n xs) (p : Tree → Bool) :
    ListSat ρ n (log p xs) := by
  induction h with
  | nil => exact .nil
  | cons hl _ ih => rw [log]; split; exact .cons hl ih; exact ih

theorem ListSat.join {ρ n xs} {a b : Tree → Bool} (cover : ∀ tag, a tag || b tag)
    (ha : ListSat ρ n (log a xs)) (hb : ListSat ρ n (log b xs)) : ListSat ρ n xs := by
  induction xs with
  | leaf => exact .nil
  | stem => cases ha
  | fork l xs _ ih =>
    specialize cover (pair_fst_m l)
    rw [log] at ha hb
    split at ha <;> split at hb
    · cases ha; cases hb; exact .cons (by assumption) (ih (by assumption) (by assumption))
    · cases ha; exact .cons (by assumption) (ih (by assumption) hb)
    · cases hb; exact .cons (by assumption) (ih ha (by assumption))
    · simp_all

def SliceSat (s : SoundStore) (ρ : List Tree) (n : Nat) (env : Tree) (tags : Tree → Bool) :=
  ∀ i, ListSat ρ n (log tags (s.read i env))

theorem store_partition {s ρ n env} {a b : Tree → Bool}
    (cover : ∀ tag, a tag || b tag) :
    StoreSat s ρ n env ↔ pair_fst_m env = tFalse ∧ SliceSat s ρ n env a ∧ SliceSat s ρ n env b :=
  ⟨fun h => ⟨h.clear, fun i => (h.lists i).project a, fun i => (h.lists i).project b⟩,
   fun ⟨f, ha, hb⟩ => ⟨f, fun i => ListSat.join cover (ha i) (hb i)⟩⟩

end

theorem envSat_le {s : SoundStore} {ρ : List Tree} {m n : Nat} (hmn : m ≤ n) {env : Tree}
    (h : StoreSat s ρ n env) : StoreSat s ρ m env :=
  ⟨h.clear, fun i => listSat_le hmn (h.lists i)⟩

theorem layer_inv1 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N1) :
    ∃ u v t, l = Tree.fork N1 (Tree.fork u v) ∧ symAt ρ u = some t ∧ Den ρ v t := by
  cases h <;> first | exact ⟨_, _, _, rfl, by assumption, by assumption⟩ | (simp [pair_fst_m, triT] at e)

theorem layer_inv2 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N2) :
    ∃ a b t, l = Tree.fork N2 (Tree.fork a b) ∧ Den ρ a t ∧ Den ρ b t := by
  cases h <;> first | exact ⟨_, _, _, rfl, by assumption, by assumption⟩ | (simp [pair_fst_m, triT] at e)

theorem layer_inv3 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N3) :
    ∃ v P t tP, l = Tree.fork N3 (Tree.fork v P) ∧ Den ρ v t ∧ Den ρ P tP ∧ EvalsTo tP t tTrue := by
  cases h <;> first | exact ⟨_, _, _, _, rfl, by assumption, by assumption, by assumption⟩ | (simp [pair_fst_m, triT] at e)

theorem layer_inv4 {ρ n l} (h : LayerSat ρ n l) (e : pair_fst_m l = N4) :
    ∃ f v tf x j, l = .fork N4 (.fork (.fork f (natToTree j)) v) ∧ Den ρ f tf ∧ Den ρ v x ∧
      (∀ y, StrictSub y x → ∀ r, EvalsTo tf y r → ValidEff j r) := by
  cases h with
  | valid hf hv ih => exact ⟨_, _, _, _, _, rfl, hf, hv, ih⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv5 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N5) :
    ∃ f A F tf TA TF, l = Tree.fork N5 (Tree.fork f (Tree.fork A F)) ∧
      Den ρ f tf ∧ Den ρ A TA ∧ Den ρ F TF ∧
      (∀ a, BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) := by
  cases h with
  | pi hf hA hF hp => exact ⟨_, _, _, _, _, _, rfl, hf, hA, hF, hp⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv6 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N6) :
    ∃ f A F orig tf TA TF to, l = Tree.fork N6 (Tree.fork f (Tree.fork (Tree.fork A F) orig)) ∧
      Den ρ f tf ∧ Den ρ A TA ∧ Den ρ F TF ∧ Den ρ orig to ∧
      (∀ a, StrictSub a to → BLo n TA a → ∀ B, EvalsTo TF a B → ∃ y, EvalsTo tf a y ∧ BUp n B y) := by
  cases h with
  | recur hf hA hF ho hp => exact ⟨_, _, _, _, _, _, _, _, rfl, hf, hA, hF, ho, hp⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv7 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N7) :
    ∃ v T k, l = Tree.fork N7 (Tree.fork v (natToTree k)) ∧ Den ρ v T ∧ (∃ P, TySem k T P) := by
  cases h with
  | univ hv hT => exact ⟨_, _, _, rfl, hv, hT⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv8 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N8) :
    ∃ u X a T, l = Tree.fork N8 (Tree.fork u X) ∧ Den ρ u a ∧ Den ρ X T ∧ BUp n T a := by
  cases h with
  | typed hu hX hb => exact ⟨_, _, _, _, rfl, hu, hX, hb⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv9 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N9) :
    ∃ f x u tf tx tu, l = Tree.fork N9 (Tree.fork (Tree.fork f x) u) ∧
      Den ρ f tf ∧ Den ρ x tx ∧ symAt ρ u = some tu ∧ EvalsTo tf tx tu := by
  cases h with
  | memo hf hx hu hev => exact ⟨_, _, _, _, _, _, rfl, hf, hx, hu, hev⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv10 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N10) :
    ∃ a b ta tb, l = Tree.fork N10 (Tree.fork a b) ∧ Den ρ a ta ∧ Den ρ b tb ∧ ta ≠ tb := by
  cases h with
  | neq ha hb hne => exact ⟨_, _, _, _, rfl, ha, hb, hne⟩
  | _ => simp [pair_fst_m, triT] at e

theorem layer_inv11 {ρ : List Tree} {n : Nat} {l : Tree} (h : LayerSat ρ n l)
    (e : pair_fst_m l = N11) :
    ∃ v A B t TA TB, l = Tree.fork N11 (Tree.fork v (Tree.fork A B)) ∧ Den ρ v t ∧
      Den ρ A TA ∧ Den ρ B TB ∧ WUp (BLo n) (BUp n) TA TB t := by
  cases h with
  | w hv hA hB hw => exact ⟨_, _, _, _, _, _, rfl, hv, hA, hB, hw⟩
  | _ => simp [pair_fst_m, triT] at e

theorem env_not_pruned {ρ : List Tree} {n : Nat} {env : Tree} (h : EnvSat ρ n env) :
    pair_fst_m env ≠ Tree.leaf := by
  rw [h.clear]
  exact fun e => Tree.noConfusion e

theorem lookup_tagged_sat {ρ : List Tree} {n : Nat} {xs : Tree} (h : ListSat ρ n xs) :
    ∀ {tag key p : Tree}, env_lookup_tagged_m xs tag key = Tree.stem p →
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


theorem has_pair_sat {ρ : List Tree} {n : Nat} {xs : Tree} (h : ListSat ρ n xs) :
    ∀ {tag k1 k2 : Tree}, env_has_pair_m xs tag k1 k2 = Tree.leaf →
      ∃ l, LayerSat ρ n l ∧ pair_fst_m l = tag ∧ pair_fst_m (pair_snd_m l) = k1 ∧
        pair_snd_m (pair_snd_m l) = k2 := by
  induction h with
  | nil => intro tag k1 k2 e; exact Tree.noConfusion e
  | @cons l e0 hl _ ih =>
    intro tag k1 k2 e
    have e' : selT (selT (tree_eq_m (pair_fst_m l) tag)
          (selT (tree_eq_m (pair_fst_m (pair_snd_m l)) k1)
            (tree_eq_m (pair_snd_m (pair_snd_m l)) k2) (Tree.stem Tree.leaf))
          (Tree.stem Tree.leaf)) Tree.leaf (env_has_pair_m e0 tag k1 k2) = Tree.leaf := e
    rcases or_inv e' with hc | hr
    · obtain ⟨h1, h23⟩ := and_inv hc
      obtain ⟨h2, h3⟩ := and_inv h23
      exact ⟨l, hl, tree_eq_inv _ _ h1, tree_eq_inv _ _ h2, tree_eq_inv _ _ h3⟩
    · exact ih hr


theorem has_eq_sat {ρ : List Tree} {n : Nat} {xs : Tree} (h : ListSat ρ n xs) :
    ∀ {a b : Tree}, env_has_sym_m xs N2 a b = Tree.leaf → ∃ t, Den ρ a t ∧ Den ρ b t := by
  intro a b e
  rcases or_inv e with h1 | h1
  · obtain ⟨l, hl, ht, h1, h2⟩ := has_pair_sat h h1
    obtain ⟨x, y, t, rfl, hx, hy⟩ := layer_inv2 hl ht
    exact ⟨t, (show x = a from h1) ▸ hx, (show y = b from h2) ▸ hy⟩
  · obtain ⟨l, hl, ht, h1, h2⟩ := has_pair_sat h h1
    obtain ⟨x, y, t, rfl, hx, hy⟩ := layer_inv2 hl ht
    exact ⟨t, (show y = a from h2) ▸ hy, (show x = b from h1) ▸ hx⟩

theorem has_neq_sat {ρ : List Tree} {n : Nat} {xs : Tree} (h : ListSat ρ n xs) :
    ∀ {a b : Tree}, env_has_sym_m xs N10 a b = Tree.leaf → ∃ ta tb, Den ρ a ta ∧ Den ρ b tb ∧ ta ≠ tb := by
  intro a b e
  rcases or_inv e with h1 | h1
  · obtain ⟨l, hl, ht, h1, h2⟩ := has_pair_sat h h1
    obtain ⟨x, y, ta, tb, rfl, hx, hy, ne⟩ := layer_inv10 hl ht
    exact ⟨ta, tb, (show x = a from h1) ▸ hx, (show y = b from h2) ▸ hy, ne⟩
  · obtain ⟨l, hl, ht, h1, h2⟩ := has_pair_sat h h1
    obtain ⟨x, y, ta, tb, rfl, hx, hy, ne⟩ := layer_inv10 hl ht
    exact ⟨tb, ta, (show y = a from h2) ▸ hy, (show x = b from h1) ▸ hx, Ne.symm ne⟩

-- Resolution, equality and sub-term tests
-- ================================================================

theorem resolve_sound {ρ : List Tree} {n : Nat} {env : Tree} (hS : ListSat ρ n env) :
    ∀ {v t : Tree}, Den ρ v t → Den ρ (resolve_head_m env v) t := by
  induction hS with
  | nil => intro v t h; exact h
  | cons hl ht ih =>
    intro v t h
    refine selT_ind (P := fun w => Den ρ w t) (fun _ => ?_) (fun _ => h)
    refine selT_ind (P := fun w => Den ρ w t) (fun he => ?_) (fun _ => ih h)
    obtain ⟨htag, hk⟩ := and_inv he
    obtain ⟨u, w, a, rfl, hu, hw⟩ := layer_inv1 hl (tree_eq_inv _ _ htag)
    have hw' := ih h
    rw [tree_eq_inv _ _ hk] at hw'
    have et := Option.some.inj (hu.symm.trans (den_sym_inv hw'))
    subst a
    exact ih hw


theorem resolve_env_sound {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env) :
    ∀ {v t : Tree}, Den ρ v t → Den ρ (resolve_head_m (activeStore.read .subst env) v) t :=
  resolve_sound (envSat_subst hE)

theorem subst_val_sound {ρ : List Tree} {u a rhs v t : Tree}
    (hu : symAt ρ u = some a) (hr : Den ρ rhs a) (h : Den ρ v t) :
    Den ρ (subst_val_m v u rhs) t := by
  induction h with
  | conc x => exact .conc x
  | stemv _ ih => rw [subst_val_m]; exact den_v_stem ih
  | forkv _ _ il ir => exact den_v_fork il ir
  | eq1 _ ih => rw [subst_val_m]; exact .eq1 ih
  | @sym x y hx =>
    rw [subst_val_m]
    change Den ρ (selT (tree_eq_m x u) rhs (.fork N2 x)) y
    refine selT_ind (P := fun w => Den ρ w y) (fun he => ?_) (fun _ => .sym hx)
    rw [tree_eq_inv _ _ he] at hx
    exact Option.some.inj (hu.symm.trans hx) ▸ hr

theorem deep_sound {ρ : List Tree} {n : Nat} {env : Tree} (hS : ListSat ρ n env) :
    ∀ {v t : Tree}, Den ρ v t → Den ρ (deep_resolve_m env v) t := by
  induction hS with
  | nil => intro v t h; exact selT_ind (P := fun w => Den ρ w t) (fun _ => h) (fun _ => h)
  | cons hl _ ih =>
    intro v t h
    refine selT_ind (P := fun w => Den ρ w t) (fun _ => h) (fun _ => ?_)
    refine selT_ind (P := fun w => Den ρ w t) (fun he => ?_) (fun _ => ih h)
    obtain ⟨u, w, a, rfl, hu, hw⟩ := layer_inv1 hl (tree_eq_inv _ _ he)
    exact subst_val_sound hu hw (ih h)


private theorem tree_subterm_sound {ρ a ta} (ha : Den ρ a ta) (b) :
    subterm_m b .leaf a = Tree.leaf → Sub ta b := by
  have hit : ∀ {t}, tree_eq_m a (.stem t) = Tree.leaf → Sub ta t := by
    intro t eq
    rw [tree_eq_inv _ _ eq] at ha
    exact den_conc_inv ha ▸ Sub.refl _
  induction b with
  | leaf => intro h; exact hit (and_inv h).1
  | stem _ ih => intro h; exact (or_inv h).elim hit (fun e => .stem (ih e))
  | fork _ _ il ir =>
    intro h
    rw [subterm_m] at h
    rcases or_inv h with he | h
    · exact hit he
    exact (or_inv h).elim (fun e => .forkl (il e)) (fun e => .forkr (ir e))

theorem subterm_sound {ρ a b ta tb} (ha : Den ρ a ta) (hb : Den ρ b tb) :
    v_subterm_eq_m a b = Tree.leaf → Sub ta tb := by
  have hit : ∀ {v t}, Den ρ v t → tree_eq_m a v = Tree.leaf → Sub ta t := by
    intro v t hv e
    rw [tree_eq_inv _ _ e] at ha
    rw [den_det ha hv]; exact .refl _
  induction hb with
  | conc t => exact tree_subterm_sound ha t
  | stemv hd ih => intro h; unfold v_subterm_eq_m at h; rw [subterm_m] at h; exact (or_inv h).elim (hit (.stemv hd)) (fun e => .stem (ih e))
  | forkv hl hr il ir =>
    intro h
    rcases or_inv h with e | h
    · exact hit (.forkv hl hr) e
    exact (or_inv h).elim (fun e => .forkl (il e)) (fun e => .forkr (ir e))
  | sym hs => intro h; unfold v_subterm_eq_m at h; rw [subterm_m] at h; exact hit (.sym hs) ((or_inv h).elim id (fun e => Tree.noConfusion e))
  | eq1 he => intro h; unfold v_subterm_eq_m at h; rw [subterm_m] at h; exact hit (.eq1 he) ((or_inv h).elim id (fun e => Tree.noConfusion e))

theorem strict_subterm_sound {ρ : List Tree} {a b ta tb : Tree}
    (ha : Den ρ a ta) (hb : Den ρ b tb)
    (h : v_strict_subterm_m a b = Tree.leaf) : StrictSub ta tb := by
  unfold v_strict_subterm_m at h
  rcases selT_cases h with ⟨hc, h⟩ | ⟨_, h⟩
  · obtain ⟨c, rfl, hc'⟩ := v_is_stem_sound hc hb
    exact Or.inl ⟨c, rfl, subterm_sound ha hc' h⟩
  rcases selT_cases h with ⟨hc, h⟩ | ⟨_, h⟩
  · obtain ⟨x, y, rfl, hx, hy⟩ := v_is_fork_sound hc hb
    rcases or_inv h with h1 | h2
    · exact Or.inr ⟨x, y, rfl, Or.inl (subterm_sound ha hx h1)⟩
    · exact Or.inr ⟨x, y, rfl, Or.inr (subterm_sound ha hy h2)⟩
  · exact Tree.noConfusion h

abbrev Verdict (a b result : Tree) :=
  (result = Tree.leaf → a = b) ∧ (result = N1 → a ≠ b)

private def shape : Tree → Tree
  | .leaf => .stem .leaf
  | .stem _ => .stem N1
  | .fork _ _ => .stem N2

private theorem shape_sound {ρ v t} (h : Den ρ v t) (known : is_stem_m (v_shape_m v) = Tree.leaf) :
    v_shape_m v = shape t := by
  cases h with
  | conc t => cases t <;> rfl
  | stemv | forkv => rfl
  | sym | eq1 => cases known

theorem compare_head_sound {ρ n env a b ta tb} (hE : ListSat ρ n env)
    (ha : Den ρ a ta) (hb : Den ρ b tb) : Verdict ta tb (compare_head_m env a b) := by
  have yes : ta = tb → ((Tree.leaf : Tree) = Tree.leaf → ta = tb) ∧ (Tree.leaf = N1 → ta ≠ tb) :=
    fun e => ⟨fun _ => e, fun h => Tree.noConfusion h⟩
  have no : ta ≠ tb → (N1 = Tree.leaf → ta = tb) ∧ (N1 = N1 → ta ≠ tb) :=
    fun e => ⟨fun h => Tree.noConfusion h, fun _ => e⟩
  have unk : (N2 = Tree.leaf → ta = tb) ∧ (N2 = N1 → ta ≠ tb) :=
    ⟨fun h => Tree.noConfusion h, fun h => by cases h⟩
  unfold compare_head_m
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun n1 => ?_)
  · have e := tree_eq_inv _ _ h1; subst e; exact yes (den_det ha hb)
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨h2, h3⟩ := and_inv h1
    obtain ⟨x, rfl⟩ := is_stem_inv h2; obtain ⟨y, rfl⟩ := is_stem_inv h3
    have e1 := den_conc_inv ha; have e2 := den_conc_inv hb; subst e1; subst e2
    refine no (fun e => n1 ?_); subst e; exact tree_eq_refl _
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨t, h2, h3⟩ := has_eq_sat hE h1; exact yes ((den_det ha h2).trans (den_det h3 hb))
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨ta', tb', h2, h3, hne⟩ := has_neq_sat hE h1
    exact no (fun eq => hne ((den_det h2 ha).trans (eq.trans (den_det hb h3))))
  refine selT_ind (P := Verdict ta tb) (fun mismatch => ?_) (fun _ => unk)
  obtain ⟨ka, rest⟩ := and_inv mismatch
  obtain ⟨kb, diff⟩ := and_inv rest
  apply no
  intro eq
  have same := (shape_sound ha ka).trans (eq ▸ (shape_sound hb kb).symm)
  exact not_inv diff (same ▸ tree_eq_refl _)

private theorem unknown (a b : Tree) : Verdict a b N2 := ⟨(by intro h; cases h), by intro h; cases h⟩

private theorem refine_verdict {a b r s} (h : Verdict a b r) (hs : Verdict a b s) :
    Verdict a b (selT (selT (tree_eq_m r N2) tFalse tTrue) r s) :=
  selT_ind (P := Verdict a b) (fun _ => h) (fun _ => hs)

private theorem compare_stem {ρ a b tb} (hb : Den ρ b tb) {f : Tree → Tree}
    (ih : ∀ {v t}, Den ρ v t → Verdict a t (f v)) :
    Verdict (.stem a) tb (selT (v_is_stem_m b) (f (v_child_m b)) N2) := by
  refine selT_ind (P := Verdict (.stem a) tb) (fun h => ?_) (fun _ => unknown _ _)
  obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h hb
  exact ⟨fun h => congrArg Tree.stem ((ih hc).1 h), fun h e => (ih hc).2 h (Tree.stem.inj e)⟩

private theorem compare_fork {ρ l r b tb} (hb : Den ρ b tb) {f g : Tree → Tree}
    (il : ∀ {v t}, Den ρ v t → Verdict l t (f v)) (ir : ∀ {v t}, Den ρ v t → Verdict r t (g v)) :
    Verdict (.fork l r) tb (selT (v_is_fork_m b)
      (selT (tree_eq_m (f (v_left_m b)) N1) N1 (compare_both_m (f (v_left_m b)) (g (v_right_m b)))) N2) := by
  refine selT_ind (P := Verdict (.fork l r) tb) (fun h => ?_) (fun _ => unknown _ _)
  obtain ⟨x, y, rfl, hx, hy⟩ := v_is_fork_sound h hb
  refine selT_ind (P := Verdict (.fork l r) (.fork x y)) (fun h => ?_) (fun _ => ?_)
  · exact ⟨(by intro h; cases h), fun _ e => (il hx).2 (tree_eq_inv _ _ h) (Tree.fork.inj e).1⟩
  unfold compare_both_m
  refine selT_ind (P := Verdict (.fork l r) (.fork x y)) (fun h => ?_) (fun _ => ?_)
  · refine ⟨(by intro h; cases h), fun _ e => ?_⟩
    rcases or_inv h with h | h
    · exact (il hx).2 (tree_eq_inv _ _ h) (Tree.fork.inj e).1
    · exact (ir hy).2 (tree_eq_inv _ _ h) (Tree.fork.inj e).2
  refine selT_ind (P := Verdict (.fork l r) (.fork x y)) (fun h => ?_) (fun _ => unknown _ _)
  obtain ⟨hl, hr⟩ := and_inv h
  exact ⟨fun _ => by rw [(il hx).1 (tree_eq_inv _ _ hl), (ir hy).1 (tree_eq_inv _ _ hr)],
    by intro h; cases h⟩

theorem compare_conc_sound {ρ n env} (he : ListSat ρ n env) (a : Tree) :
    ∀ {b tb}, Den ρ b tb → Verdict a tb (compare_val_m a .leaf env b) := by
  induction a with
  | leaf => intro b tb h; exact refine_verdict (compare_head_sound he (.conc _) h) (unknown _ _)
  | stem _ ih => intro b tb h; exact refine_verdict (compare_head_sound he (.conc _) h) (compare_stem h ih)
  | fork _ _ il ir => intro b tb h; rw [compare_val_m]; exact refine_verdict (compare_head_sound he (.conc _) h) (compare_fork h il ir)

theorem compare_sound {ρ n env a ta} (he : ListSat ρ n env) (ha : Den ρ a ta) :
    ∀ {b tb}, Den ρ b tb → Verdict ta tb (compare_val_m a tFalse env b) := by
  induction ha with
  | conc t => intro b tb hb; exact refine_verdict (compare_head_sound he (.conc _) hb) (compare_conc_sound he t hb)
  | stemv h ih => intro b tb hb; rw [compare_val_m]; exact refine_verdict (compare_head_sound he (.stemv h) hb) (compare_stem hb ih)
  | forkv hl hr il ir => intro b tb hb; rw [compare_val_m]; exact refine_verdict (compare_head_sound he (.forkv hl hr) hb) (compare_fork hb il ir)
  | sym h => intro b tb hb; rw [compare_val_m]; exact refine_verdict (compare_head_sound he (.sym h) hb) (unknown _ _)
  | eq1 h => intro b tb hb; rw [compare_val_m]; exact refine_verdict (compare_head_sound he (.eq1 h) hb) (unknown _ _)

theorem check_eq_sound {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env)
    {a b ta tb : Tree} (ha : Den ρ a ta) (hb : Den ρ b tb) :
    (check_eq_go_m env a b = Tree.leaf → ta = tb) ∧ (check_eq_go_m env a b = N1 → ta ≠ tb) := by
  unfold check_eq_go_m
  refine selT_ind (P := fun r => (r = Tree.leaf → ta = tb) ∧ (r = N1 → ta ≠ tb)) (fun he => ?_)
    (fun _ => compare_sound (envSat_eqs hE) (deep_sound (envSat_subst hE) ha) (deep_sound (envSat_subst hE) hb))
  have e := tree_eq_inv _ _ he
  subst b
  exact ⟨fun _ => den_det ha hb, fun h => by cases h⟩

theorem env_lookup_memo_sound {ρ : List Tree} {n0 n : Nat} {full_env : Tree}
    (hFull : EnvSat ρ n0 full_env) {cur : Tree} (hCur : ListSat ρ n cur) :
    ∀ {f x tf tx u : Tree}, Den ρ f tf → Den ρ x tx →
      env_lookup_memo_m cur full_env f x = Tree.stem u →
      ∃ tu, symAt ρ u = some tu ∧ EvalsTo tf tx tu := by
  induction hCur with
  | nil => intro _ _ _ _ _ _ _ h; exact Tree.noConfusion h
  | @cons l e0 hl _ ih =>
    intro f x tf tx u hf hx h
    rcases selT_cases h with ⟨hit, ret⟩ | ⟨_, more⟩
    · obtain ⟨tag, matchKey⟩ := and_inv hit
      obtain ⟨_, _, _, _, _, result, rfl, hf0, hx0, hu, ev⟩ := layer_inv9 hl (tree_eq_inv _ _ tag)
      obtain ⟨ef, ex⟩ := and_inv matchKey
      cases Tree.stem.inj ret
      rw [(check_eq_sound hFull hf0 hf).1 (tree_eq_inv _ _ ef),
          (check_eq_sound hFull hx0 hx).1 (tree_eq_inv _ _ ex)] at ev
      exact ⟨result, hu, ev⟩
    · exact ih hf hx more

-- ================================================================
-- Assumptions (`assume_ty`) & Wait-Closures
-- ================================================================

private theorem try_subst_sound {ρ n env a b t} (he : EnvSat ρ n env)
    (ha : Den ρ a t) (hb : Den ρ b t) : EnvSat ρ n (try_subst_m env a b) := by
  unfold try_subst_m
  refine selT_ind (P := EnvSat ρ n) (fun sym => ?_) (fun _ => he)
  refine selT_ind (P := EnvSat ρ n) (fun _ => he) (fun _ => ?_)
  obtain ⟨_, rfl⟩ := v_is_sym_inv sym
  exact envSat_push_subst he (.subst (den_sym_inv ha) hb)

theorem assume_eq_sound {ρ : List Tree} {M : Nat} {env a0 b0 t : Tree}
    (hE : EnvSat ρ M env) (hda : Den ρ a0 t) (hdb : Den ρ b0 t) :
    EnvSat ρ M (assume_eq_m env a0 b0) := by
  unfold assume_eq_m
  have hda' := deep_sound (envSat_subst hE) hda
  have hdb' := deep_sound (envSat_subst hE) hdb
  fold_subst env
  generalize deep_resolve_m (activeStore.read .subst env) a0 = ra at hda' ⊢
  generalize deep_resolve_m (activeStore.read .subst env) b0 = rb at hdb' ⊢
  refine selT_ind (P := EnvSat ρ M) (fun h2 => ?_) (fun _ => ?_)
  · exact absurd rfl ((check_eq_sound hE hda' hdb').2 (tree_eq_inv _ _ h2))
  · refine selT_ind (P := EnvSat ρ M) (fun _ => hE) (fun _ => ?_)
    have hbaseEq := envSat_push_eqs hE (LayerSat.eq hda' hdb')
    refine selT_ind (P := EnvSat ρ M) (fun _ => ?_) (fun _ => ?_)
    · exact try_subst_sound hbaseEq hda' hdb'
    · exact try_subst_sound hbaseEq hdb' hda'

theorem assume_eq_pair_sound {ρ n env a b t} (he : EnvSat ρ n env)
    (ha : Den ρ a t) (hb : Den ρ b t) : EnvSat ρ n (assume_eq_pair_m env a b) := by
  unfold assume_eq_pair_m
  refine selT_ind (P := EnvSat ρ n) (fun test => ?_) (fun _ => assume_eq_sound he ha hb)
  obtain ⟨left, right⟩ := and_inv test
  obtain ⟨_, _, rfl, hl, hr⟩ := v_is_fork_sound left ha
  obtain ⟨_, _, same, hl', hr'⟩ := v_is_fork_sound right hb
  cases same
  exact assume_eq_sound (assume_eq_sound he hl hl') hr hr'

theorem is_wait_of_sound {ρ : List Tree} {h tv T : Tree}
    (hw : is_wait_of_m h tv = Tree.leaf) (hT : Den ρ tv T) :
    ∃ p, T = Tree.fork (Tree.stem h) (Tree.fork Tree.leaf p) ∧ Den ρ (v_right_m (v_right_m tv)) p := by
  unfold is_wait_of_m at hw
  obtain ⟨hfk, h1⟩ := and_inv hw
  obtain ⟨hst, h2⟩ := and_inv h1
  obtain ⟨heq, hk⟩ := and_inv h2
  obtain ⟨tl, tr, rfl, htl, htr⟩ := v_is_fork_sound hfk hT
  obtain ⟨c, rfl, hc⟩ := v_is_stem_sound hst htl
  have e1 := tree_eq_inv _ _ heq
  rw [e1] at hc
  have e2 := den_conc_inv hc; subst e2
  obtain ⟨p, rfl, hp⟩ := v_k_shaped_sound hk htr
  exact ⟨p, rfl, hp⟩

theorem reaches_evals_inv {f x : Tree} {fs : List Frame} {r : Tree}
    (h : Reaches (Machine.run f x fs) r) : ∃ y, EvalsTo f x y ∧ Reaches (mDeliver y fs) r :=
  (reaches_append_iff (mStart f x) fs r).mp h

theorem tEq_eval_true_inv {a b v : Tree} (h : EvalsTo (tEq a b) v tTrue) :
    v = Tree.leaf ∧ a = b := by
  exact Tree.fork.inj (tree_eq_inv (.fork v a) (.fork .leaf b) (evalsTo_det (Eq_l3 a b v) h))

theorem m_step_core_sim {ρ : List Tree} {f x st tf tx : Tree} {fs : List Frame}
    (hf : Den ρ f tf) (hx : Den ρ x tx) (hst : DenStack ρ st fs) :
    Sim ρ (m_step_core_go_m (Tree.stem Tree.leaf) f x st) (Machine.run tf tx fs) := by
  unfold m_step_core_go_m
  refine selT_ind (P := fun m => Sim ρ m (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h1 hf]
    exact sim_trans (sim_deliver hst (den_v_stem hx)) (fun _ hr => reaches_run_leaf hr)
  refine selT_ind (P := fun m => Sim ρ m (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h1 hf
    exact sim_trans (sim_deliver hst (den_v_fork hc hx)) (fun _ hr => reaches_run_stem hr)
  refine selT_ind (P := fun m => Sim ρ m (Machine.run tf tx fs)) (fun h1 => ?_)
    (fun _ => sim_den (DenMach.stuck hf hx hst))
  obtain ⟨a, b, rfl, ha, hb⟩ := v_is_fork_sound h1 hf
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork a b) tx fs)) (fun h2 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h2 ha]
    exact sim_trans (sim_deliver hst hb) (fun _ hr => reaches_run_fork hr)
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork a b) tx fs)) (fun h2 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h2 ha
    refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork (Tree.stem c) b) tx fs))
      (fun hk => ?_) (fun _ => ?_)
    · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hc
      refine sim_trans (sim_deliver (DenStack.s hb hx hst) hw) (fun r h => ?_)
      apply reaches_run_fork; rw [mRule_SK]; exact h
    · exact ⟨_, DenMach.run hc hx (DenStack.s hb hx hst), fun r h => reaches_S h⟩
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork a b) tx fs)) (fun h2 => ?_)
    (fun _ => sim_den (DenMach.stuck hf hx hst))
  obtain ⟨l, s, rfl, hl, hs⟩ := v_is_fork_sound h2 ha
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork (Tree.fork l s) b) tx fs)) (fun h3 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h3 hx]
    exact sim_trans (sim_deliver hst hl) (fun _ hr => reaches_run_fork hr)
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork (Tree.fork l s) b) tx fs)) (fun h3 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h3 hx
    exact ⟨_, DenMach.run hs hc hst, fun _ hr => reaches_run_fork hr⟩
  refine selT_ind (P := fun m => Sim ρ m (Machine.run (Tree.fork (Tree.fork l s) b) tx fs)) (fun h3 => ?_)
    (fun _ => sim_den (DenMach.stuck hf hx hst))
  obtain ⟨u, v, rfl, hu, hv⟩ := v_is_fork_sound h3 hx
  exact ⟨_, DenMach.run hb hu (DenStack.to hv hst), fun _ hr => reaches_run_fork hr⟩

theorem m_step_core_inv {result : Tree} {ρ : List Tree} {f x st tf tx : Tree} {fs : List Frame}
    (hf : Den ρ f tf) (hx : Den ρ x tx) (hst : DenStack ρ st fs)
    (hr : Reaches (Machine.run tf tx fs) result) :
    InvSim result ρ (m_step_core_go_m Tree.leaf f x st) := by
  unfold m_step_core_go_m
  refine selT_ind (P := InvSim result ρ) (fun h1 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h1 hf] at hr
    exact inv_deliver hst (den_v_stem hx) (reaches_run_leaf_inv hr)
  refine selT_ind (P := InvSim result ρ) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h1 hf
    exact inv_deliver hst (den_v_fork hc hx) (reaches_run_stem_inv hr)
  refine selT_ind (P := InvSim result ρ) (fun h1 => ?_) (fun _ => Or.inr ⟨_, DenMach.stuck hf hx hst, hr⟩)
  obtain ⟨a, b, rfl, ha, hb⟩ := v_is_fork_sound h1 hf
  refine selT_ind (P := InvSim result ρ) (fun h2 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h2 ha] at hr
    exact inv_deliver hst hb (reaches_run_fork_inv hr)
  refine selT_ind (P := InvSim result ρ) (fun h2 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h2 ha
    refine selT_ind (P := fun m => InvSim result ρ m) (fun hk => ?_) (fun _ => ?_)
    · obtain ⟨w, rfl, hw⟩ := v_k_shaped_sound hk hc
      have h1 := reaches_run_fork_inv hr
      rw [mRule_SK] at h1
      exact inv_deliver (DenStack.s hb hx hst) hw h1
    · exact Or.inr ⟨_, DenMach.run hc hx (DenStack.s hb hx hst), reaches_S_inv hr⟩
  refine selT_ind (P := InvSim result ρ) (fun h2 => ?_) (fun _ => Or.inr ⟨_, DenMach.stuck hf hx hst, hr⟩)
  obtain ⟨l, s, rfl, hl, hs⟩ := v_is_fork_sound h2 ha
  refine selT_ind (P := InvSim result ρ) (fun h3 => ?_) (fun _ => ?_)
  · rw [v_is_leaf_sound h3 hx] at hr
    exact inv_deliver hst hl (reaches_run_fork_inv hr)
  refine selT_ind (P := InvSim result ρ) (fun h3 => ?_) (fun _ => ?_)
  · obtain ⟨c, rfl, hc⟩ := v_is_stem_sound h3 hx
    exact Or.inr ⟨_, DenMach.run hs hc hst, reaches_run_fork_inv hr⟩
  refine selT_ind (P := InvSim result ρ) (fun h3 => ?_) (fun _ => Or.inr ⟨_, DenMach.stuck hf hx hst, hr⟩)
  obtain ⟨u, v, rfl, hu, hv⟩ := v_is_fork_sound h3 hx
  exact Or.inr ⟨_, DenMach.run hb hu (DenStack.to hv hst), reaches_run_fork_inv hr⟩

-- A closed comparison with the leaf and a symbolic partial application
-- have the same representation once the machine suspends.
theorem comparison_sound {ρ f F} (hd : Den ρ f F) (test : returns_bool_m .leaf f = .leaf) :
    ∃ a, Den ρ (selT (v_is_eq1_m f) (pair_snd_m f) (.stem .leaf)) a ∧ F = tree_eq_c1 a := by
  rcases or_inv test with he | he
  · rw [selT_pos he]
    exact v_eq1_sound he hd
  · rw [tree_eq_inv _ _ he] at hd ⊢
    exact ⟨tTrue, Den.conc _, den_conc_inv hd⟩

-- Unfold the compiled fixed point once, then recurse on the children of the triage.
theorem tree_total (x : Tree) : EvalsTo t_Tree x tTrue := by
  induction x
  all_goals
    refine (evals_S (evals_S (evals_K _ _) (evals_stem _ _) (evals_stem _ _)) (evals_K _ _) (evals_S (evals_S
      (evals_I _) (evals_I _) (evals_S (evals_K _ _) (evals_S (evals_K _ _) (evals_stem _ _) (evals_stem
      _ _)) (evals_S (evals_S (evals_K _ _) (evals_stem _ _) (evals_leaf _)) (evals_S (evals_S (evals_K _
      _) (evals_S (evals_K _ _) (evals_S (evals_K _ _) (evals_S (evals_S (evals_K _ _) (evals_S (evals_K
      _ _) (evals_S (evals_S (evals_K _ _) (evals_S (evals_K _ _) (evals_S (evals_K _ _) (evals_stem _ _)
      (evals_S (evals_K _ _) (evals_leaf _) (evals_leaf _))) (evals_stem _ _)) (evals_S (evals_K _ _)
      (evals_leaf _) (evals_leaf _))) (evals_K _ _) (evals_stem _ _)) (evals_stem _ _)) (evals_S (evals_K
      _ _) (evals_leaf _) (evals_leaf _))) (delayed_l1 _) (evals_stem _ _)) (evals_S (evals_K _ _)
      (evals_leaf _) (evals_leaf _))) (evals_stem _ _)) (evals_S (evals_K _ _) (evals_leaf _) (evals_leaf
      _))) (evals_K _ _) (evals_stem _ _)) (evals_stem _ _)))) (evals_K _ _) ?_))
  case leaf => exact evals_triage_leaf _ _ _
  case stem l ihl => exact evals_triage_stem ihl
  case fork l r ihl ihr =>
    exact evals_triage_fork (evals_S (evals_K _ _) (evals_stem _ _) (evals_stem _ _))
      (evals_S (evals_S (evals_K _ _) (delayed_l2 _ _)
        (evals_S (evals_K _ _) (evals_stem _ _) (evals_stem _ _))) (evals_K _ _)
        (evals_S (evals_S (evals_K _ _) ihl (and_then_l1 _)) (evals_K _ _)
          (evals_S (and_next_l3 t_and_then tTrue _) (evals_K _ _)
            (evals_S (evals_K _ _) (evals_K _ _) ihr))))

theorem m_step_env_sim {ρ : List Tree} {n : Nat} {env m : Tree} {M : Machine}
    (hE : EnvSat ρ n env) (hS : Sim ρ m M) :
    Sim ρ (m_step_env_m env (Tree.stem Tree.leaf) m) M := by
  obtain ⟨M', hd, hreach⟩ := hS
  cases hd with
  | done hv => exact ⟨_, DenMach.done hv, hreach⟩
  | stuck hf hx hst => exact ⟨_, DenMach.stuck hf hx hst, hreach⟩
  | @run f0 x0 st tf tx fs hf0 hx0 hst =>
    refine sim_trans (M := Machine.run tf tx fs) ?_ hreach
    unfold m_step_env_m
    have hrun_tag : selT (is_fork_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))))
        (tree_eq_m (pair_fst_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st)))) N1) (Tree.stem Tree.leaf) = Tree.leaf := rfl
    rw [hrun_tag]
    have hpf1 : pair_fst_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st)))) = f0 := rfl
    have hpf2 : pair_fst_m (pair_snd_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))))) = x0 := rfl
    have hpf3 : pair_snd_m (pair_snd_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))))) = st := rfl
    rw [hpf1, hpf2, hpf3]; simp only [selT]
    have hf := resolve_env_sound hE hf0
    have hx := resolve_env_sound hE hx0
    fold_subst env
    generalize resolve_head_m (activeStore.read .subst env) f0 = f at hf ⊢
    generalize resolve_head_m (activeStore.read .subst env) x0 = x at hx ⊢
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨u, hu⟩ := is_stem_inv h1
      obtain ⟨tu, hsu, hev⟩ := env_lookup_memo_sound hE (envSat_memo hE) hf hx hu
      rw [hu]
      exact sim_trans (sim_deliver hst (Den.sym hsu)) (fun _ hr => reaches_of_evalsTo _ _ _ _ _ hev hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨l, hlay, ht, hk1, hk2⟩ := has_pair_sat (envSat_pred hE) h1
      obtain ⟨k0, P0, t0, tP0, rfl, hk0, hP0, hev⟩ := layer_inv3 hlay ht
      have e1 : k0 = x := hk1; have e2 : P0 = f := hk2; subst e1; subst e2
      rw [den_det hx hk0, den_det hf hP0]
      exact sim_trans (sim_deliver hst (Den.conc _)) (fun _ hr => reaches_of_evalsTo _ _ _ _ _ hev hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · have e := tree_eq_inv _ _ h1; rw [e] at hf; have e2 := den_conc_inv hf; subst e2
      exact sim_trans (sim_deliver hst hx) (fun _ hr => reaches_of_evalsTo _ _ _ _ _ (evals_I tx) hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · have e := tree_eq_inv _ _ (and_inv h1).1; rw [e] at hf; have e2 := den_conc_inv hf; subst e2
      exact sim_trans (sim_deliver hst (Den.conc _)) (fun _ hr =>
        reaches_of_evalsTo _ _ _ _ _ (tree_total tx) hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · have e := tree_eq_inv _ _ h1; rw [e] at hf; have e2 := den_conc_inv hf; subst e2
      exact sim_trans (sim_deliver hst (Den.eq1 hx))
        (fun _ hr => reaches_of_evalsTo _ _ _ _ _ (tree_eq_l1 tx) hr)
    refine selT_ind (P := fun m' => Sim ρ m' (Machine.run tf tx fs)) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨txc, hxc, e3⟩ := comparison_sound hf h1; subst e3
      refine selT_ind (P := fun m' => Sim ρ m' (Machine.run (tree_eq_c1 txc) tx fs)) (fun h2 => ?_) (fun _ => ?_)
      · have e4 := (check_eq_sound hE hxc hx).1 (tree_eq_inv _ _ h2); subst e4
        exact sim_trans (sim_deliver hst (Den.conc _)) (fun _ hr =>
          reaches_of_evalsTo _ _ _ _ _ (by rw [← tree_eq_refl txc]; exact tree_eq_l2 txc txc) hr)
      refine selT_ind (P := fun m' => Sim ρ m' (Machine.run (tree_eq_c1 txc) tx fs)) (fun h2 => ?_)
        (fun _ => sim_den (DenMach.stuck (Den.eq1 hxc) hx hst))
      have hne := (check_eq_sound hE hxc hx).2 (tree_eq_inv _ _ h2)
      exact sim_trans (sim_deliver hst (Den.conc _)) (fun _ hr =>
        reaches_of_evalsTo _ _ _ _ _ (by rw [← tree_eq_ne hne]; exact tree_eq_l2 txc tx) hr)
    exact m_step_core_sim hf hx hst

theorem m_step_env_inv {result : Tree} {ρ : List Tree} {n : Nat} {env m : Tree}
    (hE : EnvSat ρ n env) (hI : InvSim result ρ m) :
    InvSim result ρ (m_step_env_m env Tree.leaf m) := by
  rcases hI with rfl | ⟨M', hd, hr⟩
  · exact Or.inl rfl
  cases hd with
  | done hv => exact Or.inr ⟨_, DenMach.done hv, hr⟩
  | stuck hf hx hst => exact Or.inr ⟨_, DenMach.stuck hf hx hst, hr⟩
  | @run f0 x0 st tf tx fs hf0 hx0 hst =>
    unfold m_step_env_m
    have hrun_tag : selT (is_fork_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))))
        (tree_eq_m (pair_fst_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st)))) N1) (Tree.stem Tree.leaf) = Tree.leaf := rfl
    rw [hrun_tag]
    have hpf1 : pair_fst_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st)))) = f0 := rfl
    have hpf2 : pair_fst_m (pair_snd_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))))) = x0 := rfl
    have hpf3 : pair_snd_m (pair_snd_m (pair_snd_m (Tree.fork N1 (Tree.fork f0 (Tree.fork x0 st))))) = st := rfl
    rw [hpf1, hpf2, hpf3]; simp only [selT]
    have hf := resolve_env_sound hE hf0
    have hx := resolve_env_sound hE hx0
    fold_subst env
    generalize resolve_head_m (activeStore.read .subst env) f0 = f at hf ⊢
    generalize resolve_head_m (activeStore.read .subst env) x0 = x at hx ⊢
    refine selT_ind (P := InvSim result ρ) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨u, hu⟩ := is_stem_inv h1
      obtain ⟨tu, hsu, hev⟩ := env_lookup_memo_sound hE (envSat_memo hE) hf hx hu
      rw [hu]
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
      rw [evalsTo_det hy hev] at hd
      exact inv_deliver hst (Den.sym hsu) hd
    refine selT_ind (P := InvSim result ρ) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨l, hlay, ht, hk1, hk2⟩ := has_pair_sat (envSat_pred hE) h1
      obtain ⟨k0, P0, t0, tP0, rfl, hk0, hP0, hev⟩ := layer_inv3 hlay ht
      have e1 : k0 = x := hk1; have e2 : P0 = f := hk2; subst e1; subst e2
      rw [den_det hx hk0, den_det hf hP0] at hr
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
      rw [evalsTo_det hy hev] at hd
      exact inv_deliver hst (Den.conc _) hd
    refine selT_ind (P := InvSim result ρ) (fun h1 => ?_) (fun _ => ?_)
    · have e := tree_eq_inv _ _ h1; rw [e] at hf; have e2 := den_conc_inv hf; subst e2
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
      rw [evalsTo_det hy (evals_I tx)] at hd
      exact inv_deliver hst hx hd
    refine selT_ind (P := InvSim result ρ) (fun h1 => ?_) (fun _ => ?_)
    · have e := tree_eq_inv _ _ (and_inv h1).1; rw [e] at hf; have e2 := den_conc_inv hf; subst e2
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
      rw [evalsTo_det hy (tree_total tx)] at hd
      exact inv_deliver hst (Den.conc _) hd
    refine selT_ind (P := InvSim result ρ) (fun h1 => ?_) (fun _ => ?_)
    · have e := tree_eq_inv _ _ h1; rw [e] at hf; have e2 := den_conc_inv hf; subst e2
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
      rw [evalsTo_det hy (tree_eq_l1 tx)] at hd
      exact inv_deliver hst (Den.eq1 hx) hd
    refine selT_ind (P := InvSim result ρ) (fun h1 => ?_) (fun _ => ?_)
    · obtain ⟨txc, hxc, e3⟩ := comparison_sound hf h1; subst e3
      refine selT_ind (P := InvSim result ρ) (fun h2 => ?_) (fun _ => ?_)
      · have e4 := (check_eq_sound hE hxc hx).1 (tree_eq_inv _ _ h2); subst e4
        obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
        have ey := evalsTo_det hy (tree_eq_l2 txc txc); rw [tree_eq_refl] at ey; subst ey
        exact inv_deliver hst (Den.conc _) hd
      refine selT_ind (P := InvSim result ρ) (fun h2 => ?_) (fun _ => Or.inr ⟨_, DenMach.stuck (Den.eq1 hxc) hx hst, hr⟩)
      have hne := (check_eq_sound hE hxc hx).2 (tree_eq_inv _ _ h2)
      obtain ⟨y, hy, hd⟩ := reaches_evals_inv hr
      have ey := evalsTo_det hy (tree_eq_l2 txc tx); rw [tree_eq_ne hne] at ey; subst ey
      exact inv_deliver hst (Den.conc _) hd
    refine selT_ind (P := InvSim result ρ) (fun _ => Or.inr ⟨_, DenMach.stuck hf hx hst, hr⟩) (fun _ => ?_)
    exact m_step_core_inv hf hx hst hr

theorem m_steps_env_sim {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env) :
    ∀ (steps : Tree) {m : Tree} {M : Machine}, Sim ρ m M →
      Sim ρ (m_steps_env_go_m steps env (Tree.stem Tree.leaf) m) M := by
  intro steps
  induction steps with
  | leaf => intro m M hS; exact hS
  | stem xs ih =>
    intro m M hS
    show Sim ρ (selT (tree_eq_m (pair_fst_m m) N1) (m_steps_env_go_m xs env (Tree.stem Tree.leaf)
      (m_step_env_m env (Tree.stem Tree.leaf) m)) m) M
    refine selT_ind (P := fun r => Sim ρ r M) (fun _ => ih (m_step_env_sim hE hS)) (fun _ => hS)
  | fork xl xr _ ih =>
    intro m M hS
    show Sim ρ (selT (tree_eq_m (pair_fst_m m) N1) (m_steps_env_go_m xr env (Tree.stem Tree.leaf)
      (m_step_env_m env (Tree.stem Tree.leaf) m)) m) M
    refine selT_ind (P := fun r => Sim ρ r M) (fun _ => ih (m_step_env_sim hE hS)) (fun _ => hS)

theorem m_steps_env_inv {result : Tree} {ρ : List Tree} {n : Nat} {env : Tree} (hE : EnvSat ρ n env) :
    ∀ (steps : Tree) {m : Tree}, InvSim result ρ m →
      InvSim result ρ (m_steps_env_go_m steps env Tree.leaf m) := by
  intro steps
  induction steps with
  | leaf => intro m hI; exact hI
  | stem xs ih =>
    intro m hI
    show InvSim result ρ (selT (tree_eq_m (pair_fst_m m) N1) (m_steps_env_go_m xs env Tree.leaf
      (m_step_env_m env Tree.leaf m)) m)
    refine selT_ind (P := InvSim result ρ) (fun _ => ih (m_step_env_inv hE hI)) (fun _ => hI)
  | fork xl xr _ ih =>
    intro m hI
    show InvSim result ρ (selT (tree_eq_m (pair_fst_m m) N1) (m_steps_env_go_m xr env Tree.leaf
      (m_step_env_m env Tree.leaf m)) m)
    refine selT_ind (P := InvSim result ρ) (fun _ => ih (m_step_env_inv hE hI)) (fun _ => hI)

theorem eval_mach_sim {ρ : List Tree} {n : Nat} {env steps m0 v : Tree} {M : Machine}
    (hE : EnvSat ρ n env) (hS : Sim ρ m0 M)
    (he : eval_mach_m env steps m0 = Tree.stem v) :
    ∃ t, Reaches M t ∧ Den ρ v t := by
  unfold eval_mach_m at he
  have hS1 := m_steps_env_sim hE steps (sim_resume hS)
  generalize m_steps_env_go_m steps env (Tree.stem Tree.leaf) (m_resume_m m0) = m1 at hS1 he
  rcases selT_cases he with ⟨hd, hst⟩ | ⟨_, hf⟩
  · obtain ⟨v1, rfl⟩ := tagged_inv hd
    have ev : resolve_head_m (activeStore.read .subst env) v1 = v := Tree.stem.inj hst
    obtain ⟨M', hdm, hreach⟩ := hS1
    cases hdm with
    | done hv1 =>
      subst ev
      exact ⟨_, hreach _ (reaches_done _), resolve_env_sound hE hv1⟩
  · exact Tree.noConfusion hf

theorem to_call_sim {ρ n env m M} (he : EnvSat ρ n env) (steps : Tree) (sm : Sim ρ m M) :
    Sim ρ (to_call_m steps env m) M := by
  induction steps generalizing m with
  | leaf => exact sim_resume sm
  | stem _ ih | fork _ _ _ ih =>
    rw [to_call_m]
    exact selT_ind (P := fun cur => Sim ρ cur M) (fun _ => ih (m_step_env_sim he sm)) (fun _ => sim_resume sm)

theorem learn_stuck_sound {ρ : List Tree} {M : Nat} {env q w tq tw : Tree}
    (hE : EnvSat ρ M env) (hq : Den ρ q tq) (hw : Den ρ w tw) (hev : EvalsTo tq tw tTrue) :
    EnvSat ρ M (learn_stuck_m env q w) := by
  unfold learn_stuck_m
  refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => ?_)
  · obtain ⟨txc, hxc, e3⟩ := v_eq1_sound h1 hq; subst e3
    have e4 : tree_eq_m txc tw = Tree.leaf := evalsTo_det (tree_eq_l2 txc tw) hev
    have e5 : txc = tw := tree_eq_inv txc tw e4; subst e5
    exact assume_eq_pair_sound hE hxc hw
  · refine selT_ind (P := EnvSat ρ M) (fun h1 => ?_) (fun _ => hE)
    obtain ⟨u, rfl⟩ := v_is_sym_inv h1
    exact envSat_push_pred hE (LayerSat.pred hw hq hev)

theorem learn_negative_sound {ρ : List Tree} {M : Nat} {env q w tq tw r : Tree}
    (hE : EnvSat ρ M env) (hq : Den ρ q tq) (hw : Den ρ w tw)
    (hev : EvalsTo tq tw r) (hne : r ≠ Tree.leaf) :
    EnvSat ρ M (learn_negative_m env q w) := by
  unfold learn_negative_m
  refine selT_ind (P := EnvSat ρ M) (fun h => ?_) (fun _ => hE)
  obtain ⟨tx, hx, rfl⟩ := v_eq1_sound h hq
  refine envSat_push_eqs hE (LayerSat.neq hx hw ?_)
  intro e
  subst tw
  exact hne ((evalsTo_det hev (tree_eq_l2 tx tx)).trans (tree_eq_refl tx))

theorem Nat_natToTree : ∀ n : Nat, Nat_m (natToTree n) = Tree.leaf := by
  intro n
  induction n with
  | zero => rfl
  | succ k ih => exact ih

theorem symAt_nat_lt : ∀ (ρ : List Tree) {u : Tree},
    Nat_m u = Tree.leaf → nat_lt_m u (lenT ρ) = Tree.leaf → ∃ t, symAt ρ u = some t := by
  intro ρ
  induction ρ with
  | nil =>
    intro u hu hlt
    obtain ⟨n, rfl⟩ := Nat_inv hu
    cases n with
    | zero => exact Tree.noConfusion hlt
    | succ _ => exact Tree.noConfusion hlt
  | cons a r ih =>
    intro u hu hlt
    obtain ⟨n, rfl⟩ := Nat_inv hu
    cases n with
    | zero => exact ⟨a, rfl⟩
    | succ m => exact ih (Nat_natToTree m) hlt

theorem v_wf_den {ρ : List Tree} {v : Tree} (h : v_wf_m (lenT ρ) v = Tree.leaf) :
    ∃ t, Den ρ v t := by
  induction v using payloadInd with
  | leaf => cases h
  | stem c _ => exact ⟨_, .conc c⟩
  | fork tag data _ ih il ir =>
    rw [v_wf_m] at h
    rcases selT_cases h with ⟨hs, hw⟩ | ⟨_, h⟩
    · cases tree_eq_inv _ _ hs
      obtain ⟨_, hd⟩ := ih hw
      exact ⟨_, .stemv hd⟩
    rcases selT_cases h with ⟨hf, hw⟩ | ⟨_, h⟩
    · cases tree_eq_inv _ _ hf
      obtain ⟨hpair, hc⟩ := and_inv hw
      obtain ⟨l, r, rfl⟩ := is_fork_inv hpair
      obtain ⟨hl, hr⟩ := and_inv hc
      obtain ⟨_, dl⟩ := il hl
      obtain ⟨_, dr⟩ := ir hr
      exact ⟨_, .forkv dl dr⟩
    rcases selT_cases h with ⟨hs, hw⟩ | ⟨_, h⟩
    · obtain ⟨_, e⟩ := v_is_sym_inv hs
      obtain ⟨rfl, rfl⟩ := Tree.fork.inj e
      obtain ⟨hn, ht⟩ := and_inv hw
      obtain ⟨_, hd⟩ := symAt_nat_lt ρ hn ht
      exact ⟨_, .sym hd⟩
    obtain ⟨hs, hw⟩ := and_inv h
    obtain ⟨_, e⟩ := v_is_eq1_inv hs
    obtain ⟨rfl, rfl⟩ := Tree.fork.inj e
    obtain ⟨_, hd⟩ := ih hw
    exact ⟨_, .eq1 hd⟩

abbrev sealedFn (head data : Tree) := Tree.fork (Tree.stem head) (Tree.fork Tree.leaf data)

theorem deliver_sealed_inv {hd data B a T}
    (hr : Reaches (mDeliver (sealedFn hd data) [Frame.s B a]) T) :
    ∃ pos, EvalsTo B a pos ∧ EvalsTo (sealedFn hd data) pos T := by
  cases B with
  | fork l r =>
    cases l with
    | leaf => exact ⟨r, evals_K r a, hr⟩
    | _ => obtain ⟨p, hp, ht⟩ := (reaches_append_iff (Machine.run _ a []) [Frame.res (sealedFn hd data)] T).mp hr; exact ⟨p, hp, by simpa [mDeliver, EvalsTo, mStart] using ht⟩
  | _ => obtain ⟨p, hp, ht⟩ := (reaches_append_iff (Machine.run _ a []) [Frame.res (sealedFn hd data)] T).mp hr; exact ⟨p, hp, by simpa [mDeliver, EvalsTo, mStart] using ht⟩

namespace Effects

theorem eff_pure_eval (x : Tree) : EvalsTo t_eff_pure x (tEffPure x) := eff_pure_l1 x

abbrev Seq (m thunk r : Tree) := EvalsTo2 t_and_then m thunk r
abbrev resumeWith (k thunk : Tree) := compose_m (sealedFn t_and_then thunk) k

theorem sealed_eval {f x a r y} (e : EvalsTo f x y) :
    EvalsTo (sealedFn f a) x r ↔ EvalsTo y a r := by
  constructor
  · intro h
    obtain ⟨y', e', rest⟩ := reaches_evals_inv (reaches_S_inv h)
    cases evalsTo_det e e'
    exact deliver_S_K_inv rest
  · exact fun h => evals_S e (evals_K a x) h

-- The suffix here is the entire outer stack. A frame outside and_then
-- could observe the operation before its continuation has run.
theorem and_then_to (m : Machine) (t r : Tree) :
    Reaches (appendStack [.res t_and_then, .to t] m) r ↔
    ∃ a, Reaches m a ∧ Seq a t r := by
  rw [reaches_append_iff]
  refine exists_congr fun a => and_congr_right fun _ => ?_
  rw [mDeliver_res]
  have split := reaches_append_iff (mStart t_and_then a) [.to t] r
  simp only [mDeliver_to] at split
  exact split

theorem and_then_s (m : Machine) (b x r : Tree) :
    Reaches (appendStack [.res t_and_then, .s b x] m) r ↔
    ∃ a t, Reaches m a ∧ EvalsTo b x t ∧ Seq a t r := by
  rw [reaches_append_iff]
  constructor
  · rintro ⟨a, ha, e⟩
    rw [mDeliver_res] at e
    obtain ⟨f, hf, rest⟩ := reaches_evals_inv e
    rw [evalsTo_det hf (and_then_l1 a)] at rest
    obtain ⟨t, et, es⟩ := deliver_sealed_inv rest
    exact ⟨a, t, ha, et, _, and_then_l1 a, es⟩
  · rintro ⟨a, t, ha, et, f, hf, es⟩
    refine ⟨a, ha, ?_⟩
    rw [mDeliver_res]
    exact reaches_of_evalsTo _ _ _ _ _ hf (deliver_S_lazy
      (reaches_of_evalsTo b x t [.res f] r et (by rw [mDeliver_res]; exact es)))

theorem seq_eval {m t r} : Seq m t r ↔ EvalsTo (and_next_m t_and_then m t) tTrue r := by
  have e := and_then_l1 m
  have step := sealed_eval (a := tTrue) (r := r) (and_next_l3 t_and_then m t)
  constructor
  · rintro ⟨f, hf, h⟩
    cases evalsTo_det e hf
    exact step.mp h
  · exact fun h => ⟨_, e, step.mpr h⟩

theorem resume_eval {k t r} :
    EvalsTo (resumeWith k t) tTrue r ↔ ∃ u, EvalsTo k tTrue u ∧ Seq u t r := by
  constructor
  · intro h
    obtain ⟨f, hf, rest⟩ := reaches_evals_inv (reaches_S_inv h)
    have eq := evalsTo_det hf (evals_K _ _)
    subst f
    obtain ⟨u, hu, h'⟩ := deliver_sealed_inv rest
    exact ⟨u, hu, _, and_then_l1 u, (sealed_eval (and_then_l1 u)).mp h'⟩
  · rintro ⟨u, hu, f, hf, h⟩
    exact evals_S (evals_K _ _) hu ((sealed_eval hf).mpr h)

theorem seq_op {op k t} : Seq (tEffOp op k) t (tEffOp op (resumeWith k t)) :=
  seq_eval.mpr (evals_K _ _)

theorem seq_det {m t r s} (a : Seq m t r) (b : Seq m t s) : r = s :=
  evalsTo_det (seq_eval.mp a) (seq_eval.mp b)

private theorem classify (m : Tree) :
    m = tTrue ∨ m = tEffPure tTrue ∨ IsEffOp m ∨
    (m ≠ tTrue ∧ m ≠ tEffPure tTrue ∧ ¬ IsEffOp m) := by
  by_cases ht : m = tTrue
  · exact .inl ht
  by_cases he : m = tEffPure tTrue
  · exact .inr (.inl he)
  right; right
  rcases m with _ | _ | ⟨(_ | _ | ⟨(_ | _ | _), _⟩), _⟩ <;>
    first | exact Or.inl ⟨_, _, rfl⟩ | exact Or.inr ⟨ht, he, by rintro ⟨_, _, e⟩; cases e⟩

theorem seq_false {m t} (ht : m ≠ tTrue) (he : m ≠ tEffPure tTrue) (ho : ¬ IsEffOp m) :
    Seq m t tFalse := by
  have hop : is_eff_op_m m ≠ .leaf := by
    intro h
    apply ho
    rcases m with _ | _ | ⟨(_ | _ | ⟨(_ | _ | _), _⟩), _⟩ <;> first | exact ⟨_, _, rfl⟩ | cases h
  apply seq_eval.mpr
  unfold and_next_m
  unfold tEffPure tFalse tTrue at he
  rw [selT_neg hop, selT_neg (fun e => ht (is_leaf_inv e)), tree_eq_ne he]
  exact evals_K _ _

theorem EffK_and_then {pi w m t} :
    (∃ r, Seq m t r ∧ EffK pi w r) ↔ EffK pi w m ∧ ∃ y, EvalsTo t tTrue y ∧ EffK pi w y := by
  constructor
  · rintro ⟨r, e, ok⟩
    induction ok generalizing m <;>
      rcases classify m with rfl | rfl | ⟨op, k, rfl⟩ | ⟨a, b, c⟩
    all_goals
      first
      | exact ⟨.pure_t, _, seq_eval.mp e, by constructor <;> assumption⟩
      | exact ⟨.eff_t, _, seq_eval.mp e, by constructor <;> assumption⟩
      | cases seq_det e (seq_false a b c)
      | cases seq_det e seq_op
    all_goals
      rename_i premise tail ih ev
      obtain ⟨u, eu, es⟩ := resume_eval.mp ev
      obtain ⟨left, right⟩ := ih es
      refine ⟨?_, right⟩
      first
      | exact .forall_ premise eu left
      | exact .in_univ premise eu left
      | exact .in_w premise eu left
  · rintro ⟨ok, y, ey, hy⟩
    induction ok with
    | pure_t | eff_t => exact ⟨y, seq_eval.mpr ey, hy⟩
    | forall_ p e _ ih | in_univ p e _ ih | in_w p e _ ih =>
      obtain ⟨r, er, h⟩ := ih
      have hr := resume_eval.mpr ⟨_, e, er⟩
      exact ⟨_, seq_op, by first | exact .forall_ p hr h | exact .in_univ p hr h | exact .in_w p hr h⟩

theorem EffUpK_and_then_iff {lo up m t} :
    (∃ r, Seq m t r ∧ EffUpK lo up r) ↔ EffUpK lo up m ∧ ∃ y, EvalsTo t tTrue y ∧ EffUpK lo up y :=
  EffK_and_then

theorem EffSem_iff {lower lvl r P} (h : EffSem lower lvl r P) :
    ∀ {Q}, (P ↔ Q) → EffSem lower lvl r Q := by
  induction h using EffSem.rec (motive_1 := fun _ _ _ => True) (motive_3 := fun _ _ _ => True) with
  | pure_t p => exact fun e => .pure_t (e.mp p)
  | eff_t p => exact fun e => .eff_t (e.mp p)
  | other ht he ho hp => exact fun e => .other ht he ho (fun q => hp (e.mpr q))
  | op head hh ht _ _ ih =>
    exact fun e => .op head (fun q => hh (e.mpr q)) (fun q => ht (e.mpr q))
      (fun h r ev => ih h r ev e)
  | _ => trivial

-- Only force the second computation under the meaning of the first.
theorem EffSem_and_then {lower lvl m P t Q} (h : EffSem lower lvl m P)
    (term : P → Q → ∃ y, EvalsTo t tTrue y)
    (valid : P → ∀ y, EvalsTo t tTrue y → EffSem lower lvl y Q) :
    (P ∧ Q → ∃ r, Seq m t r) ∧ (∀ r, Seq m t r → EffSem lower lvl r (P ∧ Q)) := by
  induction h using EffSem.rec (motive_1 := fun _ _ _ => True) (motive_3 := fun _ _ _ => True) with
  | pure_t p | eff_t p =>
    constructor
    · intro hp
      obtain ⟨r, e⟩ := term p hp.2
      exact ⟨r, seq_eval.mpr e⟩
    · intro r e
      exact EffSem_iff (valid p r (seq_eval.mp e)) ⟨fun q => ⟨p, q⟩, And.right⟩
  | other ht he ho hp =>
    refine ⟨fun h => absurd h.1 hp, ?_⟩
    intro r e
    cases seq_det (seq_false ht he ho) e
    exact .other (by intro e; cases e) (by intro e; cases e)
      (by rintro ⟨_, _, e⟩; cases e) (fun h => hp h.1)
  | op head hh ht _ _ ih =>
    refine ⟨fun _ => ⟨_, seq_op⟩, ?_⟩
    intro r e
    cases seq_det seq_op e
    refine .op head (fun h => hh h.1) ?_ ?_
    · intro h
      obtain ⟨u, eu⟩ := ht h.1
      obtain ⟨y, ey⟩ := (ih (hh h.1) u eu term valid).1 h
      exact ⟨y, resume_eval.mpr ⟨u, eu, ey⟩⟩
    · intro g y ey
      obtain ⟨u, eu, h⟩ := resume_eval.mp ey
      exact (ih g u eu term valid).2 y h
  | _ => trivial

theorem tySemEff_data (P : Tree) :
    EffTy 0 (Data_m P) (fun v => EvalsTo (Data_m P) v tTrue) := by
  apply tySemEff_bool
  intro v r h
  change EvalsTo (compose_m (tree_eq_c1 tTrue) P) v r at h
  obtain ⟨g, hg, rest⟩ := reaches_evals_inv (reaches_S_inv h)
  have eq := evalsTo_det hg (evals_K _ _)
  subst g
  have hk : ∀ y, tree_eq_c1 tTrue ≠ Tree.fork Tree.leaf y := by intro y e; cases e
  obtain ⟨u, _, hu⟩ := reaches_evals_inv (deliver_S_notK_inv hk rest)
  rw [mDeliver_res] at hu
  rw [evalsTo_det (show EvalsTo (tree_eq_c1 tTrue) u r from hu) (tree_eq_l2 tTrue u)]
  exact tree_eq_bool _ _

theorem final_eq {ρ f F x y} (hd : Den ρ f F) (e : EvalsTo F x y)
    (test : returns_bool_m .leaf f = .leaf) : y = tTrue ∨ y = tFalse := by
  obtain ⟨a, _, rfl⟩ := comparison_sound hd test
  rw [evalsTo_det e (tree_eq_l2 a x)]
  exact tree_eq_bool _ _

theorem final_stack {ρ st fs} (hs : DenStack ρ st fs) :
    ∀ {f y r}, returns_bool_m st f = .leaf →
      (returns_bool_m .leaf f = .leaf → y = tTrue ∨ y = tFalse) →
      Reaches (mDeliver y fs) r → r = tTrue ∨ r = tFalse := by
  induction hs with
  | nil =>
    intro f y r test curr e
    rw [mDeliver_nil] at e
    rw [mAdvance_det e (reaches_done _)]
    exact curr test
  | to ha _ ih =>
    intro f y r test _ e
    rw [mDeliver_to] at e
    obtain ⟨z, _, ez⟩ := reaches_evals_inv e
    exact ih (f := .stem .leaf) test (by intro h; cases h) ez
  | @res fn _ _ _ hf _ ih =>
    intro f y r test _ e
    rw [mDeliver_res] at e
    obtain ⟨z, hz, ez⟩ := reaches_evals_inv e
    exact ih (f := fn) test (final_eq hf hz) ez
  | @fam _ _ F X _ fs _ _ _ ih =>
    intro f y r test _ e
    rw [mDeliver] at e
    obtain ⟨z, _, ez⟩ := reaches_evals_inv e
    rw [mDeliver_to] at ez
    obtain ⟨_, _, last⟩ := reaches_evals_inv ez
    exact ih (f := .stem .leaf) test (by intro h; cases h) last
  | @s _ _ b x _ fs _ _ _ ih =>
    intro f y r test _ e
    change Reaches (mDeliver y ([.s b x] ++ fs)) r at e
    rw [mDeliver_append y [.s b x] fs] at e
    obtain ⟨z, _, ez⟩ := (reaches_append_iff _ _ _).mp e
    exact ih (f := .stem .leaf) test (by intro h; cases h) ez

private theorem nat_bool (v) : Nat_m v = tTrue ∨ Nat_m v = tFalse := by
  induction v with
  | leaf => exact .inl rfl
  | stem => exact .inr rfl
  | fork l r _ ih => cases l <;> first | exact ih | exact .inr rfl

theorem decides_sound {ρ n env v T steps} (he : EnvSat ρ n env) (hd : Den ρ v T)
    (test : decides_m (.fork env (lenT ρ)) v steps = .leaf) :
    EffTy 0 T (fun x => EvalsTo T x tTrue) := by
  apply tySemEff_bool
  intro x r e
  have ex := ext_app ρ [x]
  have inv : InvSim r (ρ ++ [x]) (.fork N1 (.fork v (.fork (.fork N2 (lenT ρ)) .leaf))) :=
    .inr ⟨_, .run (den_ext ex hd) (.sym (symAt_len ρ x [])) .nil, e⟩
  have hi := m_steps_env_inv (envSat_ext ex he) steps inv
  unfold decides_m at test
  simp only [pair_fst_m, pair_snd_m, triT] at test
  rcases or_inv test with h | test
  · rw [tree_eq_inv _ _ h] at hd
    rw [den_conc_inv hd] at e
    rw [evalsTo_det e (Nat_l1 x)]
    exact nat_bool x
  rcases or_inv test with h | test
  · rw [tree_eq_inv _ _ h] at hd
    rw [den_conc_inv hd] at e
    rw [evalsTo_det e (Bool_l1 x)]
    cases x with
    | stem c => cases c <;> first | exact .inl rfl | exact .inr rfl
    | _ => first | exact .inl rfl | exact .inr rfl
  rcases or_inv test with h | test
  · rw [tree_eq_inv _ _ h] at hd
    rw [den_conc_inv hd] at e
    rw [evalsTo_det e (is_leaf_l1 x)]
    cases x <;> first | exact .inl rfl | exact .inr rfl
  rcases or_inv test with h | test
  · rw [tree_eq_inv _ _ h] at hd
    rw [den_conc_inv hd] at e
    exact .inl (evalsTo_det e (evals_K tTrue x))
  rcases or_inv test with h | test
  · rw [tree_eq_inv _ _ h] at hd
    rw [den_conc_inv hd] at e
    exact .inl (evalsTo_det e (tree_total x))
  generalize m_steps_env_go_m steps env .leaf _ = m at hi test
  rcases hi with rfl | ⟨_, hm, hr⟩
  · cases test
  cases hm with
  | @done w _ hv =>
    change selT (tree_eq_m w (.stem .leaf)) .leaf (tree_eq_m w (.stem (.stem .leaf))) = .leaf at test
    rw [mAdvance_det hr (reaches_done _)]
    rcases or_inv test with h | h
    · rw [tree_eq_inv _ _ h] at hv
      exact .inl (den_conc_inv hv)
    · rw [tree_eq_inv _ _ h] at hv
      exact .inr (den_conc_inv hv)
  | @run f _ _ _ _ _ hf _ hs | @stuck f _ _ _ _ _ hf _ hs =>
    obtain ⟨_, hy, ey⟩ := reaches_evals_inv hr
    exact final_stack hs (f := f) test (final_eq hf hy) ey

theorem sem_constant {lower lvl r P} (h : EffSem lower lvl r P) :
    TySemEff lower lvl (.fork .leaf r) (fun _ => P) := by
  refine .intro (fun v _ => ⟨_, evals_K r v⟩) ?_
  intro v s e
  rw [evalsTo_det e (evals_K r v)]
  exact h

theorem tySemEff_valid {lower lvl T} :
    (∃ P, TySemEff lower lvl T P) ↔
    (∀ v r, EvalsTo T v r → ∃ Q, EffSem lower lvl r Q) := by
  constructor
  · rintro ⟨P, ht, hs⟩ v r e
    exact ⟨P v, hs v r e⟩
  · intro valid
    refine ⟨fun v => ∃ r Q, EvalsTo T v r ∧ EffSem lower lvl r Q ∧ Q, .intro ?_ ?_⟩
    · rintro v ⟨r, _, e, _⟩
      exact ⟨r, e⟩
    · intro v r e
      obtain ⟨Q, hQ⟩ := valid v r e
      refine EffSem_iff hQ ⟨fun q => ⟨r, Q, e, hQ, q⟩, ?_⟩
      rintro ⟨s, R, es, hR, p⟩
      cases evalsTo_det e es
      exact (tySemEff_det (sem_constant hR) (sem_constant hQ) v).mp p

theorem tySemEff_perform {lower lvl T} {op : Tree → Tree} {P : Tree → Prop}
    (he : ∀ v, EvalsTo T v (tEffOp (op v) t_eff_pure))
    (hs : ∀ v, OpSem lower lvl (op v) (P v)) : TySemEff lower lvl T P := by
  refine .intro (fun v _ => ⟨_, he v⟩) ?_
  intro v r e
  rw [evalsTo_det e (he v)]
  refine .op (hs v) id (fun _ => ⟨_, eff_pure_eval _⟩) ?_
  intro p y ey
  rw [evalsTo_det ey (eff_pure_eval _)]
  exact .eff_t p

theorem pi_eval (A F f : Tree) : EvalsTo (tPi A F) f (tEffOp (tTyForall A F f) t_eff_pure) :=
  Pi_l3 A F f

theorem w_eval (A B w : Tree) : EvalsTo (tW A B) w (tEffOp (tTyInW A B w) t_eff_pure) :=
  W_l3 A B w

theorem tySemEff_pi {lower lvl A F PA Q} (ha : TySemEff lower lvl A PA)
    (tot : ∀ a, PA a → ∃ B, EvalsTo F a B)
    (hb : ∀ a B, PA a → EvalsTo F a B → TySemEff lower lvl B (Q a)) :
    TySemEff lower lvl (tPi A F) (ForallSem PA Q) :=
  tySemEff_perform (op := tTyForall A F)
    (pi_eval A F)
    (fun _ => .op_forall ha tot hb)

theorem tySemEff_w {lower lvl A F PA Q} (ha : TySemEff lower lvl A PA)
    (tot : ∀ a, PA a → ∃ B, EvalsTo F a B)
    (hb : ∀ a B, PA a → EvalsTo F a B → TySemEff lower lvl B (Q a)) :
    TySemEff lower lvl (tW A F) (WSem PA Q) :=
  tySemEff_perform (op := tTyInW A F)
    (w_eval A F)
    (fun _ => .op_w ha tot hb)

theorem tySemEff_univ {lower lvl j} (lt : j < lvl) :
    TySemEff lower lvl (tUniv j) (lower j) :=
  tySemEff_perform (op := tTyInUniv j)
    (fun X => Universe_l2 (natToTree j) X)
    (fun _ => .op_univ lt)

theorem tySemEff_request_lt {lower lvl T P v j X k} (h : TySemEff lower lvl T P)
    (e : EvalsTo T v (tEffOp (tTyInUniv j X) k)) : j < lvl := by
  obtain ⟨_, sem⟩ := h
  cases sem v _ e with
  | other _ _ no => exact absurd ⟨_, _, rfl⟩ no
  | op head =>
    generalize eq : tTyInUniv j X = op at head
    cases head with
    | op_univ lt =>
      have ej := natToTree_inj (Tree.fork.inj (Tree.fork.inj eq).2).1
      cases ej
      exact lt
    | _ => cases eq

theorem tySemEff_no_curry {lower lvl T P} (h : TySemEff lower lvl T P) :
    ∀ F f k, ¬ EvalsTo T f (tEffOp (tTyForall T F f) k) := by
  induction h using TySemEff.rec
      (motive_2 := fun r _ _ => ∀ T F f k, r = tEffOp (tTyForall T F f) k →
        ¬ EvalsTo T f r)
      (motive_3 := fun op _ _ => ∀ T F f k, op = tTyForall T F f →
        ¬ EvalsTo T f (tEffOp op k)) with
  | intro _ _ ih => exact fun F f k e => ih f _ e _ F f k rfl e
  | pure_t | eff_t => rename_i eq; cases eq
  | other _ _ no => rename_i eq; exact absurd ⟨_, _, eq⟩ no
  | op _ _ _ _ ih _ => rename_i eq; cases eq; exact ih _ _ _ _ rfl
  | op_forall _ _ _ ih _ => rename_i eq; cases eq; exact ih _ _ _
  | op_univ | op_w => rename_i eq; cases eq

theorem valid_eff_ty {lvl T} (valid : ∀ v r, EvalsTo T v r → ValidEff lvl r) :
    ∃ P, EffTy lvl T P := tySemEff_valid.mpr valid

-- Pick a meaning for a thunk without deciding whether it terminates or
-- whether its guard holds. The guard is needed only when observing a result.
private theorem guarded {lvl t} {H : Prop}
    (valid : H → ∀ y, EvalsTo t tTrue y → ValidEff lvl y) :
    ∃ Q : Prop, (Q → ∃ y, EvalsTo t tTrue y) ∧
      (H → ∀ y, EvalsTo t tTrue y → EffSem (EffTyUpto lvl) lvl y Q) := by
  refine ⟨∃ y R, EvalsTo t tTrue y ∧ EffSem (EffTyUpto lvl) lvl y R ∧ R, ?_, ?_⟩
  · rintro ⟨y, _, e, _⟩
    exact ⟨y, e⟩
  intro h y e
  obtain ⟨R, hr⟩ := valid h y e
  refine EffSem_iff hr ⟨fun p => ⟨_, _, e, hr, p⟩, ?_⟩
  rintro ⟨z, S, ez, hs, p⟩
  cases evalsTo_det e ez
  exact (tySemEff_det (sem_constant hs) (sem_constant hr) tTrue).mp p

theorem ValidEff_op {lvl op k H} (head : OpSem (EffTyUpto lvl) lvl op H)
    (tail : H → ∀ y, EvalsTo k tTrue y → ValidEff lvl y) :
    ValidEff lvl (tEffOp op k) := by
  obtain ⟨Q, term, sem⟩ := guarded tail
  exact ⟨H ∧ Q, .op head And.left (fun p => term p.2)
    (fun h y e => EffSem_iff (sem h y e) ⟨fun q => ⟨h, q⟩, And.right⟩)⟩

theorem ValidEff_and_then {lvl m P t r} (sem : EffSem (EffTyUpto lvl) lvl m P)
    (tail : P → ∀ y, EvalsTo t tTrue y → ValidEff lvl y) (e : Seq m t r) :
    ValidEff lvl r := by
  obtain ⟨Q, term, valid⟩ := guarded tail
  exact ⟨_, (EffSem_and_then sem (fun _ => term) valid).2 r e⟩

theorem EffLoK_and_then {lo up m t y} (first : EffLoK lo up m)
    (e : EvalsTo t tTrue y) (second : EffLoK lo up y) :
    ∃ r, Seq m t r ∧ EffLoK lo up r :=
  EffK_and_then.mpr ⟨first, y, e, second⟩

theorem EffUpK_and_then_inv {lo up m t r} (e : Seq m t r) (ok : EffUpK lo up r) :
    EffUpK lo up m ∧ ∃ y, EvalsTo t tTrue y ∧ EffUpK lo up y :=
  EffUpK_and_then_iff.mp ⟨_, e, ok⟩

-- Replay both subcomputations at the same depth. The resulting facts
-- are typings. Neither justifies rewriting an application to literal true.
theorem BUp_and_then_inv {n T v A a t} (h : BUp (n+1) T v)
    (split : ∀ r, EvalsTo T v r → ∃ m, EvalsTo A a m ∧ Seq m t r) :
    BUp (n+1) A a ∧ BUp (n+1) t tTrue := by
  obtain ⟨⟨r, e, ok⟩, _⟩ := h
  obtain ⟨m, first, seq⟩ := split r e
  obtain ⟨left, y, second, right⟩ := EffUpK_and_then_inv seq ok
  exact ⟨BUp_of_effUpK first left, BUp_of_effUpK second right⟩

theorem BLo_and_then {n T v A a t} (first : BLo (n+1) A a)
    (second : BUp (n+1) A a → BLo (n+1) t tTrue)
    (join : ∀ m r, EvalsTo A a m → Seq m t r → EvalsTo T v r) : BLo (n+1) T v := by
  obtain ⟨m, e, left⟩ := BLo_effLoK first
  obtain ⟨y, ey, right⟩ := BLo_effLoK (second (BLo_BUp _ _ _ first))
  obtain ⟨r, seq, ok⟩ := EffLoK_and_then left ey right
  exact .inl ⟨r, join m r e seq, ok⟩

theorem ValidEff_and_then_typed {n lvl A a m t r} (first : EvalsTo A a m)
    (valid : ValidEff lvl m) (second : BUp n A a → ∀ y, EvalsTo t tTrue y → ValidEff lvl y)
    (seq : Seq m t r) : ValidEff lvl r := by
  obtain ⟨P, sem⟩ := valid
  exact ValidEff_and_then sem (fun p => second (BUp_of_success first sem p n)) seq

theorem BLo_univ_inv {T n lvl} (h : BLo n (tUniv lvl) T) : ∃ P, EffTy lvl T P := by
  obtain ⟨r, er, ok⟩ := BLo_effLoK (BLo_le (Nat.le_succ n) _ _ h)
  have uni : EvalsTo (tUniv lvl) T (tEffOp (tTyInUniv lvl T) t_eff_pure) :=
    Universe_l2 (natToTree lvl) T
  rw [evalsTo_det er uni] at ok
  exact (univ_inv ok).1

-- A request for Type j cannot be hidden under a predicate at level j.
theorem no_rogue_univ {T v X k n lvl j} (bound : lvl ≤ j)
    (e : EvalsTo T v (tEffOp (tTyInUniv j X) k)) :
    ¬ BLo n (tUniv lvl) T := by
  intro h
  obtain ⟨_, ht⟩ := BLo_univ_inv h
  exact Nat.not_lt_of_ge bound (tySemEff_request_lt ht e)

theorem no_curry_type {T f F k n lvl} (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) :
    ¬ BLo n (tUniv lvl) T := by
  intro h
  obtain ⟨_, ht⟩ := BLo_univ_inv h
  exact tySemEff_no_curry ht F f k e

-- Even when T has no exact interpretation, a lower-bound proof would let
-- the proposed inhabitant apply to itself and produce an inhabitant of Empty.
theorem no_curry_inhabitant {T f F k n}
    (e : EvalsTo T f (tEffOp (tTyForall T F f) k)) (empty : EvalsTo F f tEmpty) :
    ¬ BLo n T f := by
  intro h
  obtain ⟨r, er, ok⟩ := BLo_effLoK (BLo_le (Nat.le_succ n) _ _ h)
  rw [evalsTo_det er e] at ok
  cases ok with
  | forall_ app =>
    obtain ⟨_, y, ht, _, hy⟩ := app f (BLo_BUp n T f h)
    rw [evalsTo_det ht empty] at hy
    obtain ⟨_, ey, good⟩ := BLo_effLoK (BLo_le (Nat.le_succ n) _ _ hy)
    rw [evalsTo_det ey (evals_K tFalse y)] at good
    cases good

end Effects
end DispCore
