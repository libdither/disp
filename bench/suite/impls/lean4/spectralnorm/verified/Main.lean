def tri (k : Nat) : Nat :=
  (k * (k + 1)) / 2

def denomA (i j : Nat) : Nat :=
  tri (i + j) + i + 1

theorem denomA_pos (i j : Nat) : 1 ≤ denomA i j := by
  unfold denomA
  omega

theorem denomA_ne_zero (i j : Nat) : denomA i j ≠ 0 := by
  have h := denomA_pos i j
  omega

theorem tri_symm (i j : Nat) : tri (i + j) = tri (j + i) := by
  rw [Nat.add_comm]

theorem denomA_diag_symm (i j : Nat) :
    denomA i j - i = denomA j i - j := by
  unfold denomA
  rw [tri_symm]
  omega

theorem tri_succ (k : Nat) : tri (k + 1) = tri k + (k + 1) := by
  unfold tri
  have hmul : (k + 1) * (k + 1 + 1) = k * (k + 1) + 2 * (k + 1) := by
    rw [Nat.mul_add, Nat.add_mul, Nat.add_mul]
    omega
  rw [hmul, Nat.add_mul_div_left _ _ (by decide)]

theorem denomA_step_col (i j : Nat) :
    denomA i (j + 1) = denomA i j + (i + j + 1) := by
  unfold denomA
  rw [show i + (j + 1) = (i + j) + 1 by omega, tri_succ]
  omega

theorem denomA_step_row (i j : Nat) :
    denomA (i + 1) j = denomA i j + (i + j + 2) := by
  unfold denomA
  rw [show (i + 1) + j = (i + j) + 1 by omega, tri_succ]
  omega

@[inline] def evalA (i j : Nat) : Float :=
  1.0 / (denomA i j).toFloat

def innerAvGo (i : Nat) (v : FloatArray) (j : Nat) (acc : Float) : Float :=
  if h : j < v.size then
    innerAvGo i v (j + 1) (acc + evalA i j * v.get j h)
  else
    acc
termination_by v.size - j

def innerAtvGo (i : Nat) (v : FloatArray) (j : Nat) (acc : Float) : Float :=
  if h : j < v.size then
    innerAtvGo i v (j + 1) (acc + evalA j i * v.get j h)
  else
    acc
termination_by v.size - j

def outerAvGo (v : FloatArray) (i : Nat) (out : FloatArray) : FloatArray :=
  if i < v.size then
    let s := innerAvGo i v 0 0.0
    outerAvGo v (i + 1) (out.push s)
  else
    out
termination_by v.size - i

def outerAtvGo (v : FloatArray) (i : Nat) (out : FloatArray) : FloatArray :=
  if i < v.size then
    let s := innerAtvGo i v 0 0.0
    outerAtvGo v (i + 1) (out.push s)
  else
    out
termination_by v.size - i

theorem outerAvGo_size (v out : FloatArray) (i : Nat) (hi : i ≤ v.size) :
    (outerAvGo v i out).size = out.size + (v.size - i) := by
  induction hrem : v.size - i generalizing out i with
  | zero =>
    unfold outerAvGo
    have hge : ¬ i < v.size := by omega
    simp [hge]
  | succ rem ih =>
    unfold outerAvGo
    have hlt : i < v.size := by omega
    simp only [hlt, ↓reduceIte]
    have hrec := ih (out.push (innerAvGo i v 0 0.0)) (i + 1) (by omega) (by omega)
    rw [hrec]
    simp [FloatArray.push, FloatArray.size]
    omega

theorem outerAtvGo_size (v out : FloatArray) (i : Nat) (hi : i ≤ v.size) :
    (outerAtvGo v i out).size = out.size + (v.size - i) := by
  induction hrem : v.size - i generalizing out i with
  | zero =>
    unfold outerAtvGo
    have hge : ¬ i < v.size := by omega
    simp [hge]
  | succ rem ih =>
    unfold outerAtvGo
    have hlt : i < v.size := by omega
    simp only [hlt, ↓reduceIte]
    have hrec := ih (out.push (innerAtvGo i v 0 0.0)) (i + 1) (by omega) (by omega)
    rw [hrec]
    simp [FloatArray.push, FloatArray.size]
    omega

def mulAv (v : FloatArray) : FloatArray :=
  outerAvGo v 0 (FloatArray.emptyWithCapacity v.size)

def mulAtv (v : FloatArray) : FloatArray :=
  outerAtvGo v 0 (FloatArray.emptyWithCapacity v.size)

def mulAtAv (v : FloatArray) : FloatArray :=
  mulAtv (mulAv v)

theorem mulAv_size (v : FloatArray) : (mulAv v).size = v.size := by
  unfold mulAv
  rw [outerAvGo_size v _ 0 (Nat.zero_le _)]
  simp [FloatArray.emptyWithCapacity, FloatArray.size]

theorem mulAtv_size (v : FloatArray) : (mulAtv v).size = v.size := by
  unfold mulAtv
  rw [outerAtvGo_size v _ 0 (Nat.zero_le _)]
  simp [FloatArray.emptyWithCapacity, FloatArray.size]

theorem mulAtAv_size (v : FloatArray) : (mulAtAv v).size = v.size := by
  unfold mulAtAv
  rw [mulAtv_size, mulAv_size]

def powIter : Nat → FloatArray → FloatArray → FloatArray × FloatArray
  | 0, u, v => (u, v)
  | k + 1, u, _ =>
    let v1 := mulAtAv u
    let u1 := mulAtAv v1
    powIter k u1 v1

def initOnes : Nat → FloatArray → FloatArray
  | 0, acc => acc
  | k + 1, acc => initOnes k (acc.push 1.0)

def dotProdGo (u v : FloatArray) (i : Nat) (acc : Float) : Float :=
  if h : i < u.size ∧ i < v.size then
    dotProdGo u v (i + 1) (acc + u.get i h.1 * v.get i h.2)
  else
    acc
termination_by u.size - i

def spectralNorm (n : Nat) : Float :=
  let u0 := initOnes n (FloatArray.emptyWithCapacity n)
  let (u, v) := powIter 10 u0 u0
  let vBv := dotProdGo u v 0 0.0
  let vv := dotProdGo v v 0 0.0
  Float.sqrt (vBv / vv)

def formatFixed9 (x : Float) : String :=
  let bits : UInt64 := x.toBits
  let neg : Bool := (bits >>> 63) != 0
  let expBits : Nat := ((bits >>> 52) &&& 0x7FF).toNat
  let fracBits : Nat := (bits &&& 0xFFFFFFFFFFFFF).toNat
  let pfx := if neg then "-" else ""
  if expBits == 0 && fracBits == 0 then
    pfx ++ "0.000000000"
  else
    let (mant, e2) : Nat × Int :=
      if expBits == 0 then (fracBits, -1074)
      else ((1 <<< 52) + fracBits, (expBits : Int) - 1075)
    let scale : Nat := 1000000000
    let scaled : Nat :=
      if e2 >= 0 then
        mant * scale * (1 <<< e2.toNat)
      else
        let shift : Nat := (-e2).toNat
        let num : Nat := mant * scale
        let den : Nat := 1 <<< shift
        let q : Nat := num / den
        let r : Nat := num % den
        let half : Nat := 1 <<< (shift - 1)
        if r > half then q + 1
        else if r < half then q
        else if q % 2 == 1 then q + 1
        else q
    let intPart := scaled / scale
    let fracPart := scaled % scale
    let fracStr := toString fracPart
    let pad := String.ofList (List.replicate (9 - fracStr.length) '0')
    s!"{pfx}{intPart}.{pad}{fracStr}"

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 100
  IO.println (formatFixed9 (spectralNorm n))
