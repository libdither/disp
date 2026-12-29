def formatFixed9 (x : Float) : String :=
  let bits : UInt64 := x.toBits
  let neg : Bool := (bits >>> 63) != 0
  let expBits : Nat := ((bits >>> 52) &&& 0x7FF).toNat
  let fracBits : Nat := (bits &&& 0xFFFFFFFFFFFFF).toNat
  let pfx := if neg then "-" else ""
  if expBits == 0 && fracBits == 0 then pfx ++ "0.000000000"
  else
    let (mant, e2) : Nat × Int :=
      if expBits == 0 then (fracBits, -1074)
      else ((1 <<< 52) + fracBits, (expBits : Int) - 1075)
    let scale : Nat := 1000000000
    let scaled : Nat :=
      if e2 >= 0 then mant * scale * (1 <<< e2.toNat)
      else
        let shift : Nat := (-e2).toNat
        let num : Nat := mant * scale
        let den : Nat := 1 <<< shift
        let q : Nat := num / den
        let r : Nat := num % den
        let half : Nat := 1 <<< (shift - 1)
        if r > half then q + 1 else if r < half then q else if q % 2 == 1 then q + 1 else q
    let fracStr := toString (scaled % scale)
    let pad := String.ofList (List.replicate (9 - fracStr.length) '0')
    s!"{pfx}{scaled / scale}.{pad}{fracStr}"

private def piConst : Float := 3.141592653589793
private def m0 : Float := 4.0 * piConst * piConst
private def dpy : Float := 365.24
private def m1 : Float := 9.54791938424326609e-04 * m0
private def m2 : Float := 2.85885980666130812e-04 * m0
private def m3 : Float := 4.36624404335156298e-05 * m0
private def m4 : Float := 5.15138902046611451e-05 * m0
private def dt : Float := 0.01

@[inline] private def pairMag (ax ay az bx by_ bz : Float) : Float × Float × Float × Float :=
  let dx := ax - bx
  let dy := ay - by_
  let dz := az - bz
  let d2 := dx * dx + dy * dy + dz * dz
  (dx, dy, dz, dt / (d2 * Float.sqrt d2))

structure State where
  x0 : Float
  y0 : Float
  z0 : Float
  vx0 : Float
  vy0 : Float
  vz0 : Float
  x1 : Float
  y1 : Float
  z1 : Float
  vx1 : Float
  vy1 : Float
  vz1 : Float
  x2 : Float
  y2 : Float
  z2 : Float
  vx2 : Float
  vy2 : Float
  vz2 : Float
  x3 : Float
  y3 : Float
  z3 : Float
  vx3 : Float
  vy3 : Float
  vz3 : Float
  x4 : Float
  y4 : Float
  z4 : Float
  vx4 : Float
  vy4 : Float
  vz4 : Float
  deriving Inhabited

-- Unrolled scalar-register simulation loop: all 30 coordinates stay unboxed in C double locals.
partial def simLoop (k : UInt64)
    (x0 y0 z0 vx0 vy0 vz0 : Float)
    (x1 y1 z1 vx1 vy1 vz1 : Float)
    (x2 y2 z2 vx2 vy2 vz2 : Float)
    (x3 y3 z3 vx3 vy3 vz3 : Float)
    (x4 y4 z4 vx4 vy4 vz4 : Float) : State :=
  if k == 0 then
    { x0, y0, z0, vx0, vy0, vz0, x1, y1, z1, vx1, vy1, vz1,
      x2, y2, z2, vx2, vy2, vz2, x3, y3, z3, vx3, vy3, vz3,
      x4, y4, z4, vx4, vy4, vz4 }
  else
    -- Pair (0, 1)
    let dx := x0 - x1; let dy := y0 - y1; let dz := z0 - z1
    let d2 := dx * dx + dy * dy + dz * dz
    let mag := dt / (d2 * Float.sqrt d2)
    let vx0 := vx0 - dx * m1 * mag; let vy0 := vy0 - dy * m1 * mag; let vz0 := vz0 - dz * m1 * mag
    let vx1 := vx1 + dx * m0 * mag; let vy1 := vy1 + dy * m0 * mag; let vz1 := vz1 + dz * m0 * mag
    -- Pair (0, 2)
    let dx := x0 - x2; let dy := y0 - y2; let dz := z0 - z2
    let d2 := dx * dx + dy * dy + dz * dz
    let mag := dt / (d2 * Float.sqrt d2)
    let vx0 := vx0 - dx * m2 * mag; let vy0 := vy0 - dy * m2 * mag; let vz0 := vz0 - dz * m2 * mag
    let vx2 := vx2 + dx * m0 * mag; let vy2 := vy2 + dy * m0 * mag; let vz2 := vz2 + dz * m0 * mag
    -- Pair (0, 3)
    let dx := x0 - x3; let dy := y0 - y3; let dz := z0 - z3
    let d2 := dx * dx + dy * dy + dz * dz
    let mag := dt / (d2 * Float.sqrt d2)
    let vx0 := vx0 - dx * m3 * mag; let vy0 := vy0 - dy * m3 * mag; let vz0 := vz0 - dz * m3 * mag
    let vx3 := vx3 + dx * m0 * mag; let vy3 := vy3 + dy * m0 * mag; let vz3 := vz3 + dz * m0 * mag
    -- Pair (0, 4)
    let dx := x0 - x4; let dy := y0 - y4; let dz := z0 - z4
    let d2 := dx * dx + dy * dy + dz * dz
    let mag := dt / (d2 * Float.sqrt d2)
    let vx0 := vx0 - dx * m4 * mag; let vy0 := vy0 - dy * m4 * mag; let vz0 := vz0 - dz * m4 * mag
    let vx4 := vx4 + dx * m0 * mag; let vy4 := vy4 + dy * m0 * mag; let vz4 := vz4 + dz * m0 * mag
    -- Pair (1, 2)
    let dx := x1 - x2; let dy := y1 - y2; let dz := z1 - z2
    let d2 := dx * dx + dy * dy + dz * dz
    let mag := dt / (d2 * Float.sqrt d2)
    let vx1 := vx1 - dx * m2 * mag; let vy1 := vy1 - dy * m2 * mag; let vz1 := vz1 - dz * m2 * mag
    let vx2 := vx2 + dx * m1 * mag; let vy2 := vy2 + dy * m1 * mag; let vz2 := vz2 + dz * m1 * mag
    -- Pair (1, 3)
    let dx := x1 - x3; let dy := y1 - y3; let dz := z1 - z3
    let d2 := dx * dx + dy * dy + dz * dz
    let mag := dt / (d2 * Float.sqrt d2)
    let vx1 := vx1 - dx * m3 * mag; let vy1 := vy1 - dy * m3 * mag; let vz1 := vz1 - dz * m3 * mag
    let vx3 := vx3 + dx * m1 * mag; let vy3 := vy3 + dy * m1 * mag; let vz3 := vz3 + dz * m1 * mag
    -- Pair (1, 4)
    let dx := x1 - x4; let dy := y1 - y4; let dz := z1 - z4
    let d2 := dx * dx + dy * dy + dz * dz
    let mag := dt / (d2 * Float.sqrt d2)
    let vx1 := vx1 - dx * m4 * mag; let vy1 := vy1 - dy * m4 * mag; let vz1 := vz1 - dz * m4 * mag
    let vx4 := vx4 + dx * m1 * mag; let vy4 := vy4 + dy * m1 * mag; let vz4 := vz4 + dz * m1 * mag
    -- Pair (2, 3)
    let dx := x2 - x3; let dy := y2 - y3; let dz := z2 - z3
    let d2 := dx * dx + dy * dy + dz * dz
    let mag := dt / (d2 * Float.sqrt d2)
    let vx2 := vx2 - dx * m3 * mag; let vy2 := vy2 - dy * m3 * mag; let vz2 := vz2 - dz * m3 * mag
    let vx3 := vx3 + dx * m2 * mag; let vy3 := vy3 + dy * m2 * mag; let vz3 := vz3 + dz * m2 * mag
    -- Pair (2, 4)
    let dx := x2 - x4; let dy := y2 - y4; let dz := z2 - z4
    let d2 := dx * dx + dy * dy + dz * dz
    let mag := dt / (d2 * Float.sqrt d2)
    let vx2 := vx2 - dx * m4 * mag; let vy2 := vy2 - dy * m4 * mag; let vz2 := vz2 - dz * m4 * mag
    let vx4 := vx4 + dx * m2 * mag; let vy4 := vy4 + dy * m2 * mag; let vz4 := vz4 + dz * m2 * mag
    -- Pair (3, 4)
    let dx := x3 - x4; let dy := y3 - y4; let dz := z3 - z4
    let d2 := dx * dx + dy * dy + dz * dz
    let mag := dt / (d2 * Float.sqrt d2)
    let vx3 := vx3 - dx * m4 * mag; let vy3 := vy3 - dy * m4 * mag; let vz3 := vz3 - dz * m4 * mag
    let vx4 := vx4 + dx * m3 * mag; let vy4 := vy4 + dy * m3 * mag; let vz4 := vz4 + dz * m3 * mag
    -- Advance positions
    simLoop (k - 1)
      (x0 + dt * vx0) (y0 + dt * vy0) (z0 + dt * vz0) vx0 vy0 vz0
      (x1 + dt * vx1) (y1 + dt * vy1) (z1 + dt * vz1) vx1 vy1 vz1
      (x2 + dt * vx2) (y2 + dt * vy2) (z2 + dt * vz2) vx2 vy2 vz2
      (x3 + dt * vx3) (y3 + dt * vy3) (z3 + dt * vz3) vx3 vy3 vz3
      (x4 + dt * vx4) (y4 + dt * vy4) (z4 + dt * vz4) vx4 vy4 vz4

def energyState (s : State) : Float :=
  let xs := #[s.x0, s.x1, s.x2, s.x3, s.x4]
  let ys := #[s.y0, s.y1, s.y2, s.y3, s.y4]
  let zs := #[s.z0, s.z1, s.z2, s.z3, s.z4]
  let vxs := #[s.vx0, s.vx1, s.vx2, s.vx3, s.vx4]
  let vys := #[s.vy0, s.vy1, s.vy2, s.vy3, s.vy4]
  let vzs := #[s.vz0, s.vz1, s.vz2, s.vz3, s.vz4]
  let ms := #[m0, m1, m2, m3, m4]
  Id.run do
    let mut e := 0.0
    for i in [0:5] do
      let vx := vxs[i]!; let vy := vys[i]!; let vz := vzs[i]!; let mi := ms[i]!
      e := e + 0.5 * mi * (vx * vx + vy * vy + vz * vz)
      for j in [i + 1:5] do
        let dx := xs[i]! - xs[j]!; let dy := ys[i]! - ys[j]!; let dz := zs[i]! - zs[j]!
        e := e - (mi * ms[j]!) / Float.sqrt (dx * dx + dy * dy + dz * dz)
    return e

def main (args : List String) : IO Unit := do
  let n : UInt64 := ((args.head? >>= String.toNat?).getD 1000).toUInt64
  let x1 := 4.84143144246472090e+00; let y1 := -1.16032004402742839e+00; let z1 := -1.03622044471123109e-01
  let vx1 := 1.66007664274403694e-03 * dpy; let vy1 := 7.69901118419740425e-03 * dpy; let vz1 := -6.90460016972063023e-05 * dpy
  let x2 := 8.34336671824457987e+00; let y2 := 4.12479856412430479e+00; let z2 := -4.03523417114321381e-01
  let vx2 := -2.76742510726862411e-03 * dpy; let vy2 := 4.99852801234917238e-03 * dpy; let vz2 := 2.30417297573763929e-05 * dpy
  let x3 := 1.28943695621391310e+01; let y3 := -1.51111514016986312e+01; let z3 := -2.23307578892655734e-01
  let vx3 := 2.96460137564761618e-03 * dpy; let vy3 := 2.37847173959480950e-03 * dpy; let vz3 := -2.96589568540237556e-05 * dpy
  let x4 := 1.53796971148509165e+01; let y4 := -2.59193146099879641e+01; let z4 := 1.79258772950371181e-01
  let vx4 := 2.68067772490389322e-03 * dpy; let vy4 := 1.62824170038242295e-03 * dpy; let vz4 := -9.51592254519715870e-05 * dpy
  let px := vx1 * m1 + vx2 * m2 + vx3 * m3 + vx4 * m4
  let py := vy1 * m1 + vy2 * m2 + vy3 * m3 + vy4 * m4
  let pz := vz1 * m1 + vz2 * m2 + vz3 * m3 + vz4 * m4
  let vx0 := -px / m0; let vy0 := -py / m0; let vz0 := -pz / m0
  let s0 : State := {
    x0 := 0.0, y0 := 0.0, z0 := 0.0, vx0, vy0, vz0,
    x1, y1, z1, vx1, vy1, vz1, x2, y2, z2, vx2, vy2, vz2,
    x3, y3, z3, vx3, vy3, vz3, x4, y4, z4, vx4, vy4, vz4
  }
  IO.println (formatFixed9 (energyState s0))
  let s1 := simLoop n 0.0 0.0 0.0 vx0 vy0 vz0 x1 y1 z1 vx1 vy1 vz1 x2 y2 z2 vx2 vy2 vz2 x3 y3 z3 vx3 vy3 vz3 x4 y4 z4 vx4 vy4 vz4
  IO.println (formatFixed9 (energyState s1))
