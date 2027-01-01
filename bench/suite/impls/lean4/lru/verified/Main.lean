def CAP : Nat := 256
def KEY_SPACE : Nat := 512
def NONE_IDX : UInt32 := 256

theorem cap_pos : 0 < CAP := by decide
theorem none_idx_toNat : NONE_IDX.toNat = CAP := by decide
theorem none_idx_le : NONE_IDX.toNat ≤ CAP := by decide

theorem lt_of_eq_r {i m n : Nat} (heq : m = n) (h : i < n) : i < m :=
  heq.symm ▸ h

theorem toUInt32_toNat_of_lt_cap {n : Nat} (h : n < CAP) : n.toUInt32.toNat = n := by
  have h32 : n < UInt32.size := Nat.lt_trans h (by decide)
  simp [Nat.mod_eq_of_lt h32]

theorem toUInt32_toNat_of_lt_keySpace {n : Nat} (h : n < KEY_SPACE) : n.toUInt32.toNat = n := by
  have h32 : n < UInt32.size := Nat.lt_trans h (by decide)
  simp [Nat.mod_eq_of_lt h32]

theorem array_set_bound_le {n : Nat} {a : Array UInt32} (ha : a.size = n)
    (hinv : ∀ i : Fin n, (a[i.val]'(lt_of_eq_r ha i.isLt)).toNat ≤ CAP)
    (j : Nat) (hj : j < n) (v : UInt32) (hv : v.toNat ≤ CAP) :
    ∀ i : Fin n, ((a.set j v (lt_of_eq_r ha hj))[i.val]'(lt_of_eq_r ((Array.size_set ..).trans ha) i.isLt)).toNat ≤ CAP := by
  intro i
  rw [Array.getElem_set]
  split
  · exact hv
  · exact hinv i

theorem array_set_bound_lt {n : Nat} {a : Array UInt32} (ha : a.size = n)
    (hinv : ∀ i : Fin n, (a[i.val]'(lt_of_eq_r ha i.isLt)).toNat < KEY_SPACE)
    (j : Nat) (hj : j < n) (v : UInt32) (hv : v.toNat < KEY_SPACE) :
    ∀ i : Fin n, ((a.set j v (lt_of_eq_r ha hj))[i.val]'(lt_of_eq_r ((Array.size_set ..).trans ha) i.isLt)).toNat < KEY_SPACE := by
  intro i
  rw [Array.getElem_set]
  split
  · exact hv
  · exact hinv i

/-- O(1) array-backed direct-indexed lookup table + doubly-linked recency list
    with statically checked capacity and bounds invariants (zero panicking indexing). -/
structure LruCache where
  pos      : Array UInt32
  nodeKey  : Array UInt32
  nodeVal  : Array UInt32
  nodePrev : Array UInt32
  nodeNext : Array UInt32
  head     : UInt32
  tail     : UInt32
  size     : Nat
  hPos     : pos.size = KEY_SPACE
  hKey     : nodeKey.size = CAP
  hVal     : nodeVal.size = CAP
  hPrev    : nodePrev.size = CAP
  hNext    : nodeNext.size = CAP
  hSize    : size ≤ CAP
  hHead    : head.toNat ≤ CAP
  hTail    : tail.toNat ≤ CAP
  hNonEmptyHead : 0 < size → head.toNat < CAP
  hNonEmptyTail : 0 < size → tail.toNat < CAP
  hPosBound  : ∀ i : Fin KEY_SPACE, (pos[i.val]'(lt_of_eq_r hPos i.isLt)).toNat ≤ CAP
  hKeyBound  : ∀ i : Fin CAP, (nodeKey[i.val]'(lt_of_eq_r hKey i.isLt)).toNat < KEY_SPACE
  hPrevBound : ∀ i : Fin CAP, (nodePrev[i.val]'(lt_of_eq_r hPrev i.isLt)).toNat ≤ CAP
  hNextBound : ∀ i : Fin CAP, (nodeNext[i.val]'(lt_of_eq_r hNext i.isLt)).toNat ≤ CAP

def LruCache.empty : LruCache :=
  { pos := Array.replicate KEY_SPACE NONE_IDX
    nodeKey := Array.replicate CAP 0
    nodeVal := Array.replicate CAP 0
    nodePrev := Array.replicate CAP NONE_IDX
    nodeNext := Array.replicate CAP NONE_IDX
    head := NONE_IDX
    tail := NONE_IDX
    size := 0
    hPos := Array.size_replicate
    hKey := Array.size_replicate
    hVal := Array.size_replicate
    hPrev := Array.size_replicate
    hNext := Array.size_replicate
    hSize := Nat.zero_le CAP
    hHead := none_idx_le
    hTail := none_idx_le
    hNonEmptyHead := fun h => False.elim (Nat.not_lt_zero 0 h)
    hNonEmptyTail := fun h => False.elim (Nat.not_lt_zero 0 h)
    hPosBound := fun i => by simp [none_idx_toNat]
    hKeyBound := fun i => by simp [KEY_SPACE]
    hPrevBound := fun i => by simp [none_idx_toNat]
    hNextBound := fun i => by simp [none_idx_toNat] }

@[inline] def LruCache.lookup (c : LruCache) (k : Fin KEY_SPACE) : Option UInt32 :=
  let idx := c.pos[k.val]'(lt_of_eq_r c.hPos k.isLt)
  if h : idx.toNat < CAP then
    some (c.nodeVal[idx.toNat]'(lt_of_eq_r c.hVal h))
  else
    none

/-- Move an existing valid slot `idx` (`idx.toNat < CAP`) to the MRU head in O(1). -/
@[inline] def LruCache.moveToFront (c : LruCache) (idx : UInt32) (hIdx : idx.toNat < CAP) : LruCache :=
  let ⟨pos, nk, nv, np, nn, head, tail, size,
       hPos, hKey, hVal, hPrev, hNext, hSize, hHead, hTail,
       hNEH, hNET, hPosB, hKeyB, hPrevB, hNextB⟩ := c
  if idx == head then
    ⟨pos, nk, nv, np, nn, head, tail, size,
     hPos, hKey, hVal, hPrev, hNext, hSize, hHead, hTail,
     hNEH, hNET, hPosB, hKeyB, hPrevB, hNextB⟩
  else
    let iNat := idx.toNat
    let p := np[iNat]'(lt_of_eq_r hPrev hIdx)
    let nx := nn[iNat]'(lt_of_eq_r hNext hIdx)
    have hpBound : p.toNat ≤ CAP := hPrevB ⟨iNat, hIdx⟩
    have hnxBound : nx.toNat ≤ CAP := hNextB ⟨iNat, hIdx⟩
    let nn1 := if hp : p.toNat < CAP then nn.set p.toNat nx (lt_of_eq_r hNext hp) else nn
    let head1 := if p.toNat < CAP then head else nx
    have hNext1 : nn1.size = CAP := by
      dsimp only [nn1]; split
      · exact (Array.size_set ..).trans hNext
      · exact hNext
    have hNextB1 : ∀ i : Fin CAP, (nn1[i.val]'(lt_of_eq_r hNext1 i.isLt)).toNat ≤ CAP := by
      intro i; dsimp only [nn1]; split
      · next hp => exact array_set_bound_le hNext hNextB p.toNat hp nx hnxBound i
      · exact hNextB i
    have hHead1 : head1.toNat ≤ CAP := by
      dsimp only [head1]; split
      · exact hHead
      · exact hnxBound
    let np1 := if hnx : nx.toNat < CAP then np.set nx.toNat p (lt_of_eq_r hPrev hnx) else np
    let tail1 := if nx.toNat < CAP then tail else if p.toNat < CAP then p else idx
    have hPrev1 : np1.size = CAP := by
      dsimp only [np1]; split
      · exact (Array.size_set ..).trans hPrev
      · exact hPrev
    have hPrevB1 : ∀ i : Fin CAP, (np1[i.val]'(lt_of_eq_r hPrev1 i.isLt)).toNat ≤ CAP := by
      intro i; dsimp only [np1]; split
      · next hnx => exact array_set_bound_le hPrev hPrevB nx.toNat hnx p hpBound i
      · exact hPrevB i
    have hTail1 : tail1.toNat ≤ CAP := by
      dsimp only [tail1]; split
      · exact hTail
      · split
        · next hp => exact Nat.le_of_lt hp
        · exact Nat.le_of_lt hIdx
    have hNET1 : 0 < size → tail1.toNat < CAP := by
      intro hs
      dsimp only [tail1]; split
      · exact hNET hs
      · split
        · next hp => exact hp
        · exact hIdx
    let np2 := np1.set iNat NONE_IDX (lt_of_eq_r hPrev1 hIdx)
    have hPrev2 : np2.size = CAP := (Array.size_set ..).trans hPrev1
    have hPrevB2 := array_set_bound_le hPrev1 hPrevB1 iNat hIdx NONE_IDX none_idx_le
    let nn2 := nn1.set iNat head1 (lt_of_eq_r hNext1 hIdx)
    have hNext2 : nn2.size = CAP := (Array.size_set ..).trans hNext1
    have hNextB2 := array_set_bound_le hNext1 hNextB1 iNat hIdx head1 hHead1
    if hh : head1.toNat < CAP then
      let np3 := np2.set head1.toNat idx (lt_of_eq_r hPrev2 hh)
      have hPrev3 : np3.size = CAP := (Array.size_set ..).trans hPrev2
      have hPrevB3 := array_set_bound_le hPrev2 hPrevB2 head1.toNat hh idx (Nat.le_of_lt hIdx)
      ⟨pos, nk, nv, np3, nn2, idx, tail1, size,
       hPos, hKey, hVal, hPrev3, hNext2, hSize,
       Nat.le_of_lt hIdx, hTail1, fun _ => hIdx, hNET1,
       hPosB, hKeyB, hPrevB3, hNextB2⟩
    else
      ⟨pos, nk, nv, np2, nn2, idx, idx, size,
       hPos, hKey, hVal, hPrev2, hNext2, hSize,
       Nat.le_of_lt hIdx, Nat.le_of_lt hIdx, fun _ => hIdx, fun _ => hIdx,
       hPosB, hKeyB, hPrevB2, hNextB2⟩

theorem LruCache.moveToFront_pos (c : LruCache) (idx : UInt32) (hIdx : idx.toNat < CAP) :
    (c.moveToFront idx hIdx).pos = c.pos := by
  cases c
  unfold LruCache.moveToFront
  dsimp only
  split
  · rfl
  · split <;> split <;> rfl

theorem LruCache.moveToFront_nodeVal (c : LruCache) (idx : UInt32) (hIdx : idx.toNat < CAP) :
    (c.moveToFront idx hIdx).nodeVal = c.nodeVal := by
  cases c
  unfold LruCache.moveToFront
  dsimp only
  split
  · rfl
  · split <;> split <;> rfl

theorem LruCache.moveToFront_size (c : LruCache) (idx : UInt32) (hIdx : idx.toNat < CAP) :
    (c.moveToFront idx hIdx).size = c.size := by
  cases c
  unfold LruCache.moveToFront
  dsimp only
  split
  · rfl
  · split <;> split <;> rfl

theorem LruCache.moveToFront_head (c : LruCache) (idx : UInt32) (hIdx : idx.toNat < CAP) :
    (c.moveToFront idx hIdx).head = idx := by
  cases c
  unfold LruCache.moveToFront
  dsimp only
  split
  · next heq => exact (beq_iff_eq.mp heq).symm
  · split <;> split <;> rfl

/-- O(1) cache lookup promoting hits to MRU head. -/
@[inline] def LruCache.get (c : LruCache) (k : Fin KEY_SPACE) : Option UInt32 × LruCache :=
  let idx := c.pos[k.val]'(lt_of_eq_r c.hPos k.isLt)
  if h : idx.toNat < CAP then
    let v := c.nodeVal[idx.toNat]'(lt_of_eq_r c.hVal h)
    (some v, c.moveToFront idx h)
  else
    (none, c)

@[inline] def LruCache.putInsert (c : LruCache) (k : Fin KEY_SPACE) (v : UInt32)
    (hLt : c.size < CAP) : LruCache :=
  let ⟨pos, nk, nv, np, nn, head, tail, size,
       hPos, hKey, hVal, hPrev, hNext, _hSize, hHead, _hTail,
       _hNEH, _hNET, hPosB, hKeyB, hPrevB, hNextB⟩ := c
  let ni : UInt32 := size.toUInt32
  have hNiNat : ni.toNat = size := toUInt32_toNat_of_lt_cap hLt
  have hNiLt : ni.toNat < CAP := hNiNat.symm ▸ hLt
  let k32 : UInt32 := k.val.toUInt32
  have hk32 : k32.toNat < KEY_SPACE := (toUInt32_toNat_of_lt_keySpace k.isLt).symm ▸ k.isLt
  let nk1 := nk.set size k32 (lt_of_eq_r hKey hLt)
  let nv1 := nv.set size v (lt_of_eq_r hVal hLt)
  let pos1 := pos.set k.val ni (lt_of_eq_r hPos k.isLt)
  let np1 := np.set size NONE_IDX (lt_of_eq_r hPrev hLt)
  let nn1 := nn.set size head (lt_of_eq_r hNext hLt)
  have hPos1 : pos1.size = KEY_SPACE := (Array.size_set ..).trans hPos
  have hKey1 : nk1.size = CAP := (Array.size_set ..).trans hKey
  have hVal1 : nv1.size = CAP := (Array.size_set ..).trans hVal
  have hPrev1 : np1.size = CAP := (Array.size_set ..).trans hPrev
  have hNext1 : nn1.size = CAP := (Array.size_set ..).trans hNext
  have hPosB1 := array_set_bound_le hPos hPosB k.val k.isLt ni (Nat.le_of_lt hNiLt)
  have hKeyB1 := array_set_bound_lt hKey hKeyB size hLt k32 hk32
  have hPrevB1 := array_set_bound_le hPrev hPrevB size hLt NONE_IDX none_idx_le
  have hNextB1 := array_set_bound_le hNext hNextB size hLt head hHead
  if hh : head.toNat < CAP then
    let np2 := np1.set head.toNat ni (lt_of_eq_r hPrev1 hh)
    have hPrev2 : np2.size = CAP := (Array.size_set ..).trans hPrev1
    have hPrevB2 := array_set_bound_le hPrev1 hPrevB1 head.toNat hh ni (Nat.le_of_lt hNiLt)
    let tail1 := if tail.toNat < CAP then tail else ni
    have hTail1 : tail1.toNat ≤ CAP := by
      dsimp only [tail1]; split
      · next ht => exact Nat.le_of_lt ht
      · exact Nat.le_of_lt hNiLt
    have hNET1 : 0 < size + 1 → tail1.toNat < CAP := by
      intro _
      dsimp only [tail1]; split
      · next ht => exact ht
      · exact hNiLt
    ⟨pos1, nk1, nv1, np2, nn1, ni, tail1, size + 1,
     hPos1, hKey1, hVal1, hPrev2, hNext1, Nat.succ_le_of_lt hLt,
     Nat.le_of_lt hNiLt, hTail1, fun _ => hNiLt, hNET1,
     hPosB1, hKeyB1, hPrevB2, hNextB1⟩
  else
    ⟨pos1, nk1, nv1, np1, nn1, ni, ni, size + 1,
     hPos1, hKey1, hVal1, hPrev1, hNext1, Nat.succ_le_of_lt hLt,
     Nat.le_of_lt hNiLt, Nat.le_of_lt hNiLt, fun _ => hNiLt, fun _ => hNiLt,
     hPosB1, hKeyB1, hPrevB1, hNextB1⟩

@[inline] def LruCache.putEvict (c : LruCache) (k : Fin KEY_SPACE) (v : UInt32)
    (hFull : ¬ c.size < CAP) : LruCache :=
  let ⟨pos, nk, nv, np, nn, head, tail, size,
       hPos, hKey, hVal, hPrev, hNext, hSize, hHead, _hTail,
       hNEH, hNET, hPosB, hKeyB, hPrevB, hNextB⟩ := c
  have hSizePos : 0 < size := Nat.lt_of_lt_of_le cap_pos (Nat.le_of_not_lt hFull)
  let ev := tail
  have hEvLt : ev.toNat < CAP := hNET hSizePos
  let evNat := ev.toNat
  let oldKey := nk[evNat]'(lt_of_eq_r hKey hEvLt)
  have hOldKeyLt : oldKey.toNat < KEY_SPACE := hKeyB ⟨evNat, hEvLt⟩
  let pos1 := pos.set oldKey.toNat NONE_IDX (lt_of_eq_r hPos hOldKeyLt)
  have hPos1 : pos1.size = KEY_SPACE := (Array.size_set ..).trans hPos
  have hPosB1 := array_set_bound_le hPos hPosB oldKey.toNat hOldKeyLt NONE_IDX none_idx_le
  let pos2 := pos1.set k.val ev (lt_of_eq_r hPos1 k.isLt)
  have hPos2 : pos2.size = KEY_SPACE := (Array.size_set ..).trans hPos1
  have hPosB2 := array_set_bound_le hPos1 hPosB1 k.val k.isLt ev (Nat.le_of_lt hEvLt)
  let k32 : UInt32 := k.val.toUInt32
  have hk32 : k32.toNat < KEY_SPACE := (toUInt32_toNat_of_lt_keySpace k.isLt).symm ▸ k.isLt
  let nk1 := nk.set evNat k32 (lt_of_eq_r hKey hEvLt)
  let nv1 := nv.set evNat v (lt_of_eq_r hVal hEvLt)
  have hKey1 : nk1.size = CAP := (Array.size_set ..).trans hKey
  have hVal1 : nv1.size = CAP := (Array.size_set ..).trans hVal
  have hKeyB1 := array_set_bound_lt hKey hKeyB evNat hEvLt k32 hk32
  let p := np[evNat]'(lt_of_eq_r hPrev hEvLt)
  if hp : p.toNat < CAP then
    let nn1 := nn.set p.toNat NONE_IDX (lt_of_eq_r hNext hp)
    have hNext1 : nn1.size = CAP := (Array.size_set ..).trans hNext
    have hNextB1 := array_set_bound_le hNext hNextB p.toNat hp NONE_IDX none_idx_le
    let np1 := np.set evNat NONE_IDX (lt_of_eq_r hPrev hEvLt)
    have hPrev1 : np1.size = CAP := (Array.size_set ..).trans hPrev
    have hPrevB1 := array_set_bound_le hPrev hPrevB evNat hEvLt NONE_IDX none_idx_le
    let nn2 := nn1.set evNat head (lt_of_eq_r hNext1 hEvLt)
    have hNext2 : nn2.size = CAP := (Array.size_set ..).trans hNext1
    have hNextB2 := array_set_bound_le hNext1 hNextB1 evNat hEvLt head hHead
    have hHeadLt : head.toNat < CAP := hNEH hSizePos
    let np2 := np1.set head.toNat ev (lt_of_eq_r hPrev1 hHeadLt)
    have hPrev2 : np2.size = CAP := (Array.size_set ..).trans hPrev1
    have hPrevB2 := array_set_bound_le hPrev1 hPrevB1 head.toNat hHeadLt ev (Nat.le_of_lt hEvLt)
    ⟨pos2, nk1, nv1, np2, nn2, ev, p, size,
     hPos2, hKey1, hVal1, hPrev2, hNext2, hSize,
     Nat.le_of_lt hEvLt, Nat.le_of_lt hp, fun _ => hEvLt, fun _ => hp,
     hPosB2, hKeyB1, hPrevB2, hNextB2⟩
  else
    let np1 := np.set evNat NONE_IDX (lt_of_eq_r hPrev hEvLt)
    have hPrev1 : np1.size = CAP := (Array.size_set ..).trans hPrev
    have hPrevB1 := array_set_bound_le hPrev hPrevB evNat hEvLt NONE_IDX none_idx_le
    let nn1 := nn.set evNat NONE_IDX (lt_of_eq_r hNext hEvLt)
    have hNext1 : nn1.size = CAP := (Array.size_set ..).trans hNext
    have hNextB1 := array_set_bound_le hNext hNextB evNat hEvLt NONE_IDX none_idx_le
    ⟨pos2, nk1, nv1, np1, nn1, ev, ev, size,
     hPos2, hKey1, hVal1, hPrev1, hNext1, hSize,
     Nat.le_of_lt hEvLt, Nat.le_of_lt hEvLt, fun _ => hEvLt, fun _ => hEvLt,
     hPosB2, hKeyB1, hPrevB1, hNextB1⟩

/-- O(1) cache insertion/update evicting the LRU tail when full (`size = CAP`). -/
@[inline] def LruCache.put (c : LruCache) (k : Fin KEY_SPACE) (v : UInt32) : Bool × LruCache :=
  let idx := c.pos[k.val]'(lt_of_eq_r c.hPos k.isLt)
  if hIdx : idx.toNat < CAP then
    let ⟨pos, nk, nv, np, nn, head, tail, size,
         hPos, hKey, hVal, hPrev, hNext, hSize, hHead, hTail,
         hNEH, hNET, hPosB, hKeyB, hPrevB, hNextB⟩ := c
    let nv1 := nv.set idx.toNat v (lt_of_eq_r hVal hIdx)
    let c1 : LruCache :=
      ⟨pos, nk, nv1, np, nn, head, tail, size,
       hPos, hKey, (Array.size_set ..).trans hVal, hPrev, hNext, hSize, hHead, hTail,
       hNEH, hNET, hPosB, hKeyB, hPrevB, hNextB⟩
    (false, c1.moveToFront idx hIdx)
  else if hLt : c.size < CAP then
    (false, c.putInsert k v hLt)
  else
    (true, c.putEvict k v hLt)

-- ---- Kernel-checked formal theorems ----

theorem LruCache.empty_size : LruCache.empty.size = 0 := rfl

theorem LruCache.empty_lookup (k : Fin KEY_SPACE) : LruCache.empty.lookup k = none := by
  unfold LruCache.lookup LruCache.empty
  simp [none_idx_toNat]

theorem LruCache.get_hit_iff_lookup (c : LruCache) (k : Fin KEY_SPACE) :
    (c.get k).1 = c.lookup k := by
  unfold LruCache.get LruCache.lookup
  dsimp only
  split <;> rfl

theorem LruCache.hit_miss_disjoint (c : LruCache) (k : Fin KEY_SPACE) :
    ¬ ((c.get k).1.isSome = true ∧ (c.get k).1.isNone = true) := by
  cases (c.get k).1 <;> simp

theorem LruCache.get_miss_unchanged (c : LruCache) (k : Fin KEY_SPACE)
    (h : c.lookup k = none) :
    (c.get k).2 = c := by
  unfold LruCache.lookup at h
  unfold LruCache.get
  dsimp only at h ⊢
  split at h
  · contradiction
  · next hge =>
    simp [hge]

theorem LruCache.get_hit_mru (c : LruCache) (k : Fin KEY_SPACE) (v : UInt32)
    (h : c.lookup k = some v) :
    (c.get k).2.head = c.pos[k.val]'(lt_of_eq_r c.hPos k.isLt) := by
  unfold LruCache.lookup at h
  unfold LruCache.get
  dsimp only at h ⊢
  split at h
  · next hlt =>
    simp only [hlt, ↓reduceDIte]
    exact LruCache.moveToFront_head c _ hlt
  · contradiction

theorem LruCache.get_size_eq (c : LruCache) (k : Fin KEY_SPACE) :
    (c.get k).2.size = c.size := by
  unfold LruCache.get
  dsimp only
  split
  · next hlt => exact LruCache.moveToFront_size c _ hlt
  · rfl

theorem LruCache.get_size_le (c : LruCache) (k : Fin KEY_SPACE) :
    (c.get k).2.size ≤ CAP :=
  (c.get k).2.hSize

theorem LruCache.put_size_le (c : LruCache) (k : Fin KEY_SPACE) (v : UInt32) :
    (c.put k v).2.size ≤ CAP :=
  (c.put k v).2.hSize

theorem LruCache.putInsert_lookup_hit (c : LruCache) (k : Fin KEY_SPACE) (v : UInt32)
    (hLt : c.size < CAP) :
    (c.putInsert k v hLt).lookup k = some v := by
  cases c with
  | mk pos nk nv np nn head tail size hPos hKey hVal hPrev hNext hSize hHead hTail
       hNEH hNET hPosB hKeyB hPrevB hNextB =>
    unfold LruCache.putInsert LruCache.lookup
    dsimp only
    have hNiNat : size.toUInt32.toNat = size := toUInt32_toNat_of_lt_cap hLt
    split <;> (
      dsimp only
      simp only [Array.getElem_set_self, hNiNat, hLt, ↓reduceDIte]
    )

theorem LruCache.putEvict_lookup_hit (c : LruCache) (k : Fin KEY_SPACE) (v : UInt32)
    (hFull : ¬ c.size < CAP) :
    (c.putEvict k v hFull).lookup k = some v := by
  cases c with
  | mk pos nk nv np nn head tail size hPos hKey hVal hPrev hNext hSize hHead hTail
       hNEH hNET hPosB hKeyB hPrevB hNextB =>
    unfold LruCache.putEvict LruCache.lookup
    dsimp only
    have hSizePos : 0 < size := Nat.lt_of_lt_of_le cap_pos (Nat.le_of_not_lt hFull)
    have hEvLt : tail.toNat < CAP := hNET hSizePos
    split <;> (
      dsimp only
      simp only [Array.getElem_set_self, hEvLt, ↓reduceDIte]
    )

theorem LruCache.put_lookup_hit (c : LruCache) (k : Fin KEY_SPACE) (v : UInt32) :
    (c.put k v).2.lookup k = some v := by
  unfold LruCache.put
  dsimp only
  split
  · next hIdx =>
    cases c with
    | mk pos nk nv np nn head tail size hPos hKey hVal hPrev hNext hSize hHead hTail
         hNEH hNET hPosB hKeyB hPrevB hNextB =>
      unfold LruCache.lookup
      dsimp only at hIdx ⊢
      simp only [LruCache.moveToFront_pos, LruCache.moveToFront_nodeVal]
      simp only [hIdx, ↓reduceDIte, Array.getElem_set_self]
  · split
    · next hLt => exact LruCache.putInsert_lookup_hit c k v hLt
    · next hFull => exact LruCache.putEvict_lookup_hit c k v hFull

theorem LruCache.putInsert_mru (c : LruCache) (k : Fin KEY_SPACE) (v : UInt32)
    (hLt : c.size < CAP) :
    (c.putInsert k v hLt).head =
      (c.putInsert k v hLt).pos[k.val]'(lt_of_eq_r (c.putInsert k v hLt).hPos k.isLt) := by
  cases c
  unfold LruCache.putInsert
  dsimp only
  split <;> simp only [Array.getElem_set_self]

theorem LruCache.putEvict_mru (c : LruCache) (k : Fin KEY_SPACE) (v : UInt32)
    (hFull : ¬ c.size < CAP) :
    (c.putEvict k v hFull).head =
      (c.putEvict k v hFull).pos[k.val]'(lt_of_eq_r (c.putEvict k v hFull).hPos k.isLt) := by
  cases c
  unfold LruCache.putEvict
  dsimp only
  split <;> simp only [Array.getElem_set_self]

theorem LruCache.put_mru (c : LruCache) (k : Fin KEY_SPACE) (v : UInt32) :
    (c.put k v).2.head = (c.put k v).2.pos[k.val]'(lt_of_eq_r (c.put k v).2.hPos k.isLt) := by
  unfold LruCache.put
  dsimp only
  split
  · next hIdx =>
    cases c
    dsimp only at hIdx ⊢
    simp only [LruCache.moveToFront_head, LruCache.moveToFront_pos]
  · split
    · next hLt => exact LruCache.putInsert_mru c k v hLt
    · next hFull => exact LruCache.putEvict_mru c k v hFull

-- ---- Benchmark driver directly executing the verified O(1) LruCache ----

def FNV_OFFSET : UInt64 := 0xCBF29CE484222325
def FNV_PRIME : UInt64 := 1099511628211
def INIT_STATE : UInt64 := 0x123456789ABCDEF0
def LCG_A : UInt64 := 6364136223846793005
def LCG_C : UInt64 := 1442695040888963407

theorem key64_and_511_lt (x : UInt64) : (x &&& 511).toNat < KEY_SPACE := by
  rw [UInt64.toNat_and]
  have h511 : (511 : UInt64).toNat = 511 := by decide
  rw [h511]
  have hle : x.toNat &&& 511 ≤ 511 := Nat.and_le_right
  exact Nat.lt_of_le_of_lt hle (by decide)

def runSteps : Nat → Nat → UInt64 → UInt64 → UInt64 → UInt64 → UInt64 → LruCache →
    UInt64 × UInt64 × UInt64 × LruCache × UInt64
  | 0, _, _, checksum, hits, misses, evictions, cache =>
    (hits, misses, evictions, cache, checksum)
  | rem + 1, step, state, checksum, hits, misses, evictions, cache =>
    let st1 := state * LCG_A + LCG_C
    let op := (st1 >>> 32) % 10
    let key64 := (st1 >>> 16) &&& 511
    let keyFin : Fin KEY_SPACE := ⟨key64.toNat, key64_and_511_lt (st1 >>> 16)⟩
    if op < 6 then
      let (res, cache1) := cache.get keyFin
      match res with
      | some v =>
        let chk1 := (checksum ^^^ v.toUInt64) * FNV_PRIME
        runSteps rem (step + 1) st1 chk1 (hits + 1) misses evictions cache1
      | none =>
        let chk1 := (checksum ^^^ (key64 + 1)) * FNV_PRIME
        runSteps rem (step + 1) st1 chk1 hits (misses + 1) evictions cache1
    else
      let val32 := (((st1 >>> 8) ^^^ step.toUInt64) &&& 0xFFFFFFFF).toUInt32
      let (ev, cache1) := cache.put keyFin val32
      let evictions1 := if ev then evictions + 1 else evictions
      runSteps rem (step + 1) st1 checksum hits misses evictions1 cache1

theorem runSteps_size_le (rem step : Nat) (state checksum hits misses evictions : UInt64)
    (cache : LruCache) :
    (runSteps rem step state checksum hits misses evictions cache).2.2.2.1.size ≤ CAP :=
  (runSteps rem step state checksum hits misses evictions cache).2.2.2.1.hSize

def finalHashGo (c : LruCache) : Nat → UInt32 → UInt64 → UInt64
  | 0, _, checksum => checksum
  | rem + 1, cur, checksum =>
    if hcur : cur.toNat < CAP then
      let k := c.nodeKey[cur.toNat]'(lt_of_eq_r c.hKey hcur)
      let v := c.nodeVal[cur.toNat]'(lt_of_eq_r c.hVal hcur)
      let mixed := (k.toUInt64 <<< 32) ||| v.toUInt64
      let chk1 := (checksum ^^^ mixed) * FNV_PRIME
      let nxt := c.nodeNext[cur.toNat]'(lt_of_eq_r c.hNext hcur)
      finalHashGo c rem nxt chk1
    else
      checksum

def runLru (n : Nat) : UInt64 × UInt64 × UInt64 × Nat × UInt64 :=
  let (hits, misses, evictions, cache, chk0) :=
    runSteps n 0 INIT_STATE FNV_OFFSET 0 0 0 LruCache.empty
  let chk := finalHashGo cache cache.size cache.head chk0
  (hits, misses, evictions, cache.size, chk)

theorem runLru_size_le (n : Nat) : (runLru n).2.2.2.1 ≤ CAP := by
  unfold runLru
  exact runSteps_size_le n 0 INIT_STATE FNV_OFFSET 0 0 0 LruCache.empty

def hexDigit (n : Nat) : UInt8 :=
  if n < 10 then (48 + n).toUInt8 else (87 + n).toUInt8

def toHex16 (v : UInt64) : String :=
  let bytes := ByteArray.mk <| Array.ofFn (n := 16) fun i =>
    let shift : UInt64 := (60 - i.val * 4).toUInt64
    let nib := ((v >>> shift) &&& 0xF).toNat
    hexDigit nib
  String.fromUTF8! bytes

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 2000
  let (hits, misses, evictions, size, checksum) := runLru n
  IO.println s!"{hits} {misses} {evictions} {size} {toHex16 checksum}"
