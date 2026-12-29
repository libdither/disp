def fmt9 (x : Float) : String :=
  let s := if x < 0.0 then "-" else ""
  let n := (x.abs * 1e9 + 0.5).toUInt64
  let f := toString (n % 1000000000)
  s!"{s}{n / 1000000000}.{String.ofList (List.replicate (9 - f.length) '0')}{f}"

def sm : Float := 4.0 * 3.141592653589793 * 3.141592653589793
def dy : Float := 365.24

structure Body where
  x : Float
  y : Float
  z : Float
  vx : Float
  vy : Float
  vz : Float
  m : Float
  deriving Inhabited

def initBodies : Array Body := Id.run do
  let mut bs : Array Body := #[
    ⟨0, 0, 0, 0, 0, 0, sm⟩,
    ⟨4.84143144246472090e+00, -1.16032004402742839e+00, -1.03622044471123109e-01,
     1.66007664274403694e-03 * dy, 7.69901118419740425e-03 * dy, -6.90460016972063023e-05 * dy,
     9.54791938424326609e-04 * sm⟩,
    ⟨8.34336671824457987e+00, 4.12479856412430479e+00, -4.03523417114321381e-01,
     -2.76742510726862411e-03 * dy, 4.99852801234917238e-03 * dy, 2.30417297573763929e-05 * dy,
     2.85885980666130812e-04 * sm⟩,
    ⟨1.28943695621391310e+01, -1.51111514016986312e+01, -2.23307578892655734e-01,
     2.96460137564761618e-03 * dy, 2.37847173959480950e-03 * dy, -2.96589568540237556e-05 * dy,
     4.36624404335156298e-05 * sm⟩,
    ⟨1.53796971148509165e+01, -2.59193146099879641e+01, 1.79258772950371181e-01,
     2.68067772490389322e-03 * dy, 1.62824170038242295e-03 * dy, -9.51592254519715870e-05 * dy,
     5.15138902046611451e-05 * sm⟩
  ]
  let mut px := 0.0; let mut py := 0.0; let mut pz := 0.0
  for b in bs do
    px := px + b.vx * b.m; py := py + b.vy * b.m; pz := pz + b.vz * b.m
  bs.set! 0 { bs[0]! with vx := -px / sm, vy := -py / sm, vz := -pz / sm }

def energy (bs : Array Body) : Float := Id.run do
  let mut e := 0.0
  for i in [0:5] do
    let a := bs[i]!
    e := e + 0.5 * a.m * (a.vx * a.vx + a.vy * a.vy + a.vz * a.vz)
    for j in [i + 1:5] do
      let b := bs[j]!
      let dx := a.x - b.x; let dy := a.y - b.y; let dz := a.z - b.z
      e := e - (a.m * b.m) / Float.sqrt (dx * dx + dy * dy + dz * dz)
  return e

def advance (bs0 : Array Body) (n : Nat) : Array Body := Id.run do
  let mut bs := bs0
  for _ in [0:n] do
    for i in [0:5] do
      for j in [i + 1:5] do
        let a := bs[i]!; let b := bs[j]!
        let dx := a.x - b.x; let dy := a.y - b.y; let dz := a.z - b.z
        let d2 := dx * dx + dy * dy + dz * dz
        let mag := 0.01 / (d2 * Float.sqrt d2)
        bs := bs.set! i { a with vx := a.vx - dx * b.m * mag, vy := a.vy - dy * b.m * mag, vz := a.vz - dz * b.m * mag }
        bs := bs.set! j { b with vx := b.vx + dx * a.m * mag, vy := b.vy + dy * a.m * mag, vz := b.vz + dz * a.m * mag }
    for i in [0:5] do
      let a := bs[i]!
      bs := bs.set! i { a with x := a.x + 0.01 * a.vx, y := a.y + 0.01 * a.vy, z := a.z + 0.01 * a.vz }
  return bs

def main (args : List String) : IO Unit := do
  let n := (args.head? >>= String.toNat?).getD 1000
  let bs := initBodies
  IO.println (fmt9 (energy bs))
  IO.println (fmt9 (energy (advance bs n)))
