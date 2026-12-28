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

def piConst : Float := 3.141592653589793
def solarMass : Float := 4.0 * piConst * piConst
def daysPerYear : Float := 365.24

structure System where
  xs : FloatArray
  ys : FloatArray
  zs : FloatArray
  vxs : FloatArray
  vys : FloatArray
  vzs : FloatArray
  ms : FloatArray

def initSystem : System :=
  let xs := FloatArray.mk #[
    0.0,
    4.84143144246472090e+00,
    8.34336671824457987e+00,
    1.28943695621391310e+01,
    1.53796971148509165e+01
  ]
  let ys := FloatArray.mk #[
    0.0,
    -1.16032004402742839e+00,
    4.12479856412430479e+00,
    -1.51111514016986312e+01,
    -2.59193146099879641e+01
  ]
  let zs := FloatArray.mk #[
    0.0,
    -1.03622044471123109e-01,
    -4.03523417114321381e-01,
    -2.23307578892655734e-01,
    1.79258772950371181e-01
  ]
  let vxs := FloatArray.mk #[
    0.0,
    1.66007664274403694e-03 * daysPerYear,
    -2.76742510726862411e-03 * daysPerYear,
    2.96460137564761618e-03 * daysPerYear,
    2.68067772490389322e-03 * daysPerYear
  ]
  let vys := FloatArray.mk #[
    0.0,
    7.69901118419740425e-03 * daysPerYear,
    4.99852801234917238e-03 * daysPerYear,
    2.37847173959480950e-03 * daysPerYear,
    1.62824170038242295e-03 * daysPerYear
  ]
  let vzs := FloatArray.mk #[
    0.0,
    -6.90460016972063023e-05 * daysPerYear,
    2.30417297573763929e-05 * daysPerYear,
    -2.96589568540237556e-05 * daysPerYear,
    -9.51592254519715870e-05 * daysPerYear
  ]
  let ms := FloatArray.mk #[
    solarMass,
    9.54791938424326609e-04 * solarMass,
    2.85885980666130812e-04 * solarMass,
    4.36624404335156298e-05 * solarMass,
    5.15138902046611451e-05 * solarMass
  ]
  Id.run do
    let mut px : Float := 0.0
    let mut py : Float := 0.0
    let mut pz : Float := 0.0
    for i in [0:5] do
      let m := ms.get! i
      px := px + vxs.get! i * m
      py := py + vys.get! i * m
      pz := pz + vzs.get! i * m
    let vxs := vxs.set! 0 (-px / solarMass)
    let vys := vys.set! 0 (-py / solarMass)
    let vzs := vzs.set! 0 (-pz / solarMass)
    return { xs, ys, zs, vxs, vys, vzs, ms }

def energy (s : System) : Float := Id.run do
  let mut e : Float := 0.0
  for i in [0:5] do
    let vx := s.vxs.get! i
    let vy := s.vys.get! i
    let vz := s.vzs.get! i
    let mi := s.ms.get! i
    e := e + 0.5 * mi * (vx * vx + vy * vy + vz * vz)
    let xi := s.xs.get! i
    let yi := s.ys.get! i
    let zi := s.zs.get! i
    for j in [i + 1:5] do
      let dx := xi - s.xs.get! j
      let dy := yi - s.ys.get! j
      let dz := zi - s.zs.get! j
      let dist := Float.sqrt (dx * dx + dy * dy + dz * dz)
      e := e - (mi * s.ms.get! j) / dist
  return e

def runSim (s : System) (n : Nat) : System := Id.run do
  let mut xs := s.xs
  let mut ys := s.ys
  let mut zs := s.zs
  let mut vxs := s.vxs
  let mut vys := s.vys
  let mut vzs := s.vzs
  let ms := s.ms
  let dt : Float := 0.01
  for _ in [0:n] do
    for i in [0:5] do
      let xi := xs.get! i
      let yi := ys.get! i
      let zi := zs.get! i
      let mi := ms.get! i
      let mut vxi := vxs.get! i
      let mut vyi := vys.get! i
      let mut vzi := vzs.get! i
      for j in [i + 1:5] do
        let dx := xi - xs.get! j
        let dy := yi - ys.get! j
        let dz := zi - zs.get! j
        let dsq := dx * dx + dy * dy + dz * dz
        let dist := Float.sqrt dsq
        let mag := dt / (dsq * dist)
        let mj := ms.get! j
        vxi := vxi - dx * mj * mag
        vyi := vyi - dy * mj * mag
        vzi := vzi - dz * mj * mag
        vxs := vxs.set! j (vxs.get! j + dx * mi * mag)
        vys := vys.set! j (vys.get! j + dy * mi * mag)
        vzs := vzs.set! j (vzs.get! j + dz * mi * mag)
      vxs := vxs.set! i vxi
      vys := vys.set! i vyi
      vzs := vzs.set! i vzi
    for i in [0:5] do
      xs := xs.set! i (xs.get! i + dt * vxs.get! i)
      ys := ys.set! i (ys.get! i + dt * vys.get! i)
      zs := zs.set! i (zs.get! i + dt * vzs.get! i)
  return { xs, ys, zs, vxs, vys, vzs, ms }

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 1000
  let sys0 := initSystem
  let e0 := energy sys0
  let sys1 := runSim sys0 n
  let e1 := energy sys1
  IO.println (formatFixed9 e0)
  IO.println (formatFixed9 e1)
