@external(erlang, "erlang", "binary_to_integer")
fn to_int(s: String) -> Int

@external(erlang, "math", "sqrt")
fn sqrt(x: Float) -> Float

type Atom

@external(erlang, "erlang", "binary_to_atom")
fn atom(s: String) -> Atom

@external(erlang, "erlang", "float_to_binary")
fn f2b(v: Float, opts: List(#(Atom, Int))) -> String

@external(erlang, "io", "put_chars")
fn put(s: String) -> Nil

const pi = 3.141592653589793
const dy = 365.24

fn step(
  n: Int,
  m0: Float, m1: Float, m2: Float, m3: Float, m4: Float,
  x0: Float, y0: Float, z0: Float, vx0: Float, vy0: Float, vz0: Float,
  x1: Float, y1: Float, z1: Float, vx1: Float, vy1: Float, vz1: Float,
  x2: Float, y2: Float, z2: Float, vx2: Float, vy2: Float, vz2: Float,
  x3: Float, y3: Float, z3: Float, vx3: Float, vy3: Float, vz3: Float,
  x4: Float, y4: Float, z4: Float, vx4: Float, vy4: Float, vz4: Float,
) -> Float {
  case n {
    0 ->
      energy(
        m0, m1, m2, m3, m4,
        x0, y0, z0, vx0, vy0, vz0,
        x1, y1, z1, vx1, vy1, vz1,
        x2, y2, z2, vx2, vy2, vz2,
        x3, y3, z3, vx3, vy3, vz3,
        x4, y4, z4, vx4, vy4, vz4,
      )
    _ -> {
      let dx = x0 -. x1
      let dy0 = y0 -. y1
      let dz = z0 -. z1
      let d2 = dx *. dx +. dy0 *. dy0 +. dz *. dz
      let g = 0.01 /. { d2 *. sqrt(d2) }
      let vx0 = vx0 -. { dx *. m1 } *. g
      let vy0 = vy0 -. { dy0 *. m1 } *. g
      let vz0 = vz0 -. { dz *. m1 } *. g
      let vx1 = vx1 +. { dx *. m0 } *. g
      let vy1 = vy1 +. { dy0 *. m0 } *. g
      let vz1 = vz1 +. { dz *. m0 } *. g

      let dx = x0 -. x2
      let dy0 = y0 -. y2
      let dz = z0 -. z2
      let d2 = dx *. dx +. dy0 *. dy0 +. dz *. dz
      let g = 0.01 /. { d2 *. sqrt(d2) }
      let vx0 = vx0 -. { dx *. m2 } *. g
      let vy0 = vy0 -. { dy0 *. m2 } *. g
      let vz0 = vz0 -. { dz *. m2 } *. g
      let vx2 = vx2 +. { dx *. m0 } *. g
      let vy2 = vy2 +. { dy0 *. m0 } *. g
      let vz2 = vz2 +. { dz *. m0 } *. g

      let dx = x0 -. x3
      let dy0 = y0 -. y3
      let dz = z0 -. z3
      let d2 = dx *. dx +. dy0 *. dy0 +. dz *. dz
      let g = 0.01 /. { d2 *. sqrt(d2) }
      let vx0 = vx0 -. { dx *. m3 } *. g
      let vy0 = vy0 -. { dy0 *. m3 } *. g
      let vz0 = vz0 -. { dz *. m3 } *. g
      let vx3 = vx3 +. { dx *. m0 } *. g
      let vy3 = vy3 +. { dy0 *. m0 } *. g
      let vz3 = vz3 +. { dz *. m0 } *. g

      let dx = x0 -. x4
      let dy0 = y0 -. y4
      let dz = z0 -. z4
      let d2 = dx *. dx +. dy0 *. dy0 +. dz *. dz
      let g = 0.01 /. { d2 *. sqrt(d2) }
      let vx0 = vx0 -. { dx *. m4 } *. g
      let vy0 = vy0 -. { dy0 *. m4 } *. g
      let vz0 = vz0 -. { dz *. m4 } *. g
      let vx4 = vx4 +. { dx *. m0 } *. g
      let vy4 = vy4 +. { dy0 *. m0 } *. g
      let vz4 = vz4 +. { dz *. m0 } *. g

      let dx = x1 -. x2
      let dy0 = y1 -. y2
      let dz = z1 -. z2
      let d2 = dx *. dx +. dy0 *. dy0 +. dz *. dz
      let g = 0.01 /. { d2 *. sqrt(d2) }
      let vx1 = vx1 -. { dx *. m2 } *. g
      let vy1 = vy1 -. { dy0 *. m2 } *. g
      let vz1 = vz1 -. { dz *. m2 } *. g
      let vx2 = vx2 +. { dx *. m1 } *. g
      let vy2 = vy2 +. { dy0 *. m1 } *. g
      let vz2 = vz2 +. { dz *. m1 } *. g

      let dx = x1 -. x3
      let dy0 = y1 -. y3
      let dz = z1 -. z3
      let d2 = dx *. dx +. dy0 *. dy0 +. dz *. dz
      let g = 0.01 /. { d2 *. sqrt(d2) }
      let vx1 = vx1 -. { dx *. m3 } *. g
      let vy1 = vy1 -. { dy0 *. m3 } *. g
      let vz1 = vz1 -. { dz *. m3 } *. g
      let vx3 = vx3 +. { dx *. m1 } *. g
      let vy3 = vy3 +. { dy0 *. m1 } *. g
      let vz3 = vz3 +. { dz *. m1 } *. g

      let dx = x1 -. x4
      let dy0 = y1 -. y4
      let dz = z1 -. z4
      let d2 = dx *. dx +. dy0 *. dy0 +. dz *. dz
      let g = 0.01 /. { d2 *. sqrt(d2) }
      let vx1 = vx1 -. { dx *. m4 } *. g
      let vy1 = vy1 -. { dy0 *. m4 } *. g
      let vz1 = vz1 -. { dz *. m4 } *. g
      let vx4 = vx4 +. { dx *. m1 } *. g
      let vy4 = vy4 +. { dy0 *. m1 } *. g
      let vz4 = vz4 +. { dz *. m1 } *. g

      let dx = x2 -. x3
      let dy0 = y2 -. y3
      let dz = z2 -. z3
      let d2 = dx *. dx +. dy0 *. dy0 +. dz *. dz
      let g = 0.01 /. { d2 *. sqrt(d2) }
      let vx2 = vx2 -. { dx *. m3 } *. g
      let vy2 = vy2 -. { dy0 *. m3 } *. g
      let vz2 = vz2 -. { dz *. m3 } *. g
      let vx3 = vx3 +. { dx *. m2 } *. g
      let vy3 = vy3 +. { dy0 *. m2 } *. g
      let vz3 = vz3 +. { dz *. m2 } *. g

      let dx = x2 -. x4
      let dy0 = y2 -. y4
      let dz = z2 -. z4
      let d2 = dx *. dx +. dy0 *. dy0 +. dz *. dz
      let g = 0.01 /. { d2 *. sqrt(d2) }
      let vx2 = vx2 -. { dx *. m4 } *. g
      let vy2 = vy2 -. { dy0 *. m4 } *. g
      let vz2 = vz2 -. { dz *. m4 } *. g
      let vx4 = vx4 +. { dx *. m2 } *. g
      let vy4 = vy4 +. { dy0 *. m2 } *. g
      let vz4 = vz4 +. { dz *. m2 } *. g

      let dx = x3 -. x4
      let dy0 = y3 -. y4
      let dz = z3 -. z4
      let d2 = dx *. dx +. dy0 *. dy0 +. dz *. dz
      let g = 0.01 /. { d2 *. sqrt(d2) }
      let vx3 = vx3 -. { dx *. m4 } *. g
      let vy3 = vy3 -. { dy0 *. m4 } *. g
      let vz3 = vz3 -. { dz *. m4 } *. g
      let vx4 = vx4 +. { dx *. m3 } *. g
      let vy4 = vy4 +. { dy0 *. m3 } *. g
      let vz4 = vz4 +. { dz *. m3 } *. g

      step(
        n - 1,
        m0, m1, m2, m3, m4,
        x0 +. 0.01 *. vx0, y0 +. 0.01 *. vy0, z0 +. 0.01 *. vz0, vx0, vy0, vz0,
        x1 +. 0.01 *. vx1, y1 +. 0.01 *. vy1, z1 +. 0.01 *. vz1, vx1, vy1, vz1,
        x2 +. 0.01 *. vx2, y2 +. 0.01 *. vy2, z2 +. 0.01 *. vz2, vx2, vy2, vz2,
        x3 +. 0.01 *. vx3, y3 +. 0.01 *. vy3, z3 +. 0.01 *. vz3, vx3, vy3, vz3,
        x4 +. 0.01 *. vx4, y4 +. 0.01 *. vy4, z4 +. 0.01 *. vz4, vx4, vy4, vz4,
      )
    }
  }
}

fn pot(ax: Float, ay: Float, az: Float, am: Float, bx: Float, by: Float, bz: Float, bm: Float) -> Float {
  let dx = ax -. bx
  let dy0 = ay -. by
  let dz = az -. bz
  { am *. bm } /. sqrt(dx *. dx +. dy0 *. dy0 +. dz *. dz)
}

fn energy(
  m0: Float, m1: Float, m2: Float, m3: Float, m4: Float,
  x0: Float, y0: Float, z0: Float, vx0: Float, vy0: Float, vz0: Float,
  x1: Float, y1: Float, z1: Float, vx1: Float, vy1: Float, vz1: Float,
  x2: Float, y2: Float, z2: Float, vx2: Float, vy2: Float, vz2: Float,
  x3: Float, y3: Float, z3: Float, vx3: Float, vy3: Float, vz3: Float,
  x4: Float, y4: Float, z4: Float, vx4: Float, vy4: Float, vz4: Float,
) -> Float {
  0.5 *. m0 *. { vx0 *. vx0 +. vy0 *. vy0 +. vz0 *. vz0 }
  -. pot(x0, y0, z0, m0, x1, y1, z1, m1)
  -. pot(x0, y0, z0, m0, x2, y2, z2, m2)
  -. pot(x0, y0, z0, m0, x3, y3, z3, m3)
  -. pot(x0, y0, z0, m0, x4, y4, z4, m4)
  +. 0.5 *. m1 *. { vx1 *. vx1 +. vy1 *. vy1 +. vz1 *. vz1 }
  -. pot(x1, y1, z1, m1, x2, y2, z2, m2)
  -. pot(x1, y1, z1, m1, x3, y3, z3, m3)
  -. pot(x1, y1, z1, m1, x4, y4, z4, m4)
  +. 0.5 *. m2 *. { vx2 *. vx2 +. vy2 *. vy2 +. vz2 *. vz2 }
  -. pot(x2, y2, z2, m2, x3, y3, z3, m3)
  -. pot(x2, y2, z2, m2, x4, y4, z4, m4)
  +. 0.5 *. m3 *. { vx3 *. vx3 +. vy3 *. vy3 +. vz3 *. vz3 }
  -. pot(x3, y3, z3, m3, x4, y4, z4, m4)
  +. 0.5 *. m4 *. { vx4 *. vx4 +. vy4 *. vy4 +. vz4 *. vz4 }
}

pub fn main(args: List(String)) -> Nil {
  let n = case args { [a, ..] -> to_int(a) [] -> 1000 }
  let m0 = 4.0 *. pi *. pi
  let m1 = 9.54791938424326609e-04 *. m0
  let m2 = 2.85885980666130812e-04 *. m0
  let m3 = 4.36624404335156298e-05 *. m0
  let m4 = 5.15138902046611451e-05 *. m0
  let x1 = 4.84143144246472090e00
  let y1 = -1.16032004402742839e00
  let z1 = -1.03622044471123109e-01
  let vx1 = 1.66007664274403694e-03 *. dy
  let vy1 = 7.69901118419740425e-03 *. dy
  let vz1 = -6.90460016972063023e-05 *. dy
  let x2 = 8.34336671824457987e00
  let y2 = 4.12479856412430479e00
  let z2 = -4.03523417114321381e-01
  let vx2 = -2.76742510726862411e-03 *. dy
  let vy2 = 4.99852801234917238e-03 *. dy
  let vz2 = 2.30417297573763929e-05 *. dy
  let x3 = 1.28943695621391310e01
  let y3 = -1.51111514016986312e01
  let z3 = -2.23307578892655734e-01
  let vx3 = 2.96460137564761618e-03 *. dy
  let vy3 = 2.37847173959480950e-03 *. dy
  let vz3 = -2.96589568540237556e-05 *. dy
  let x4 = 1.53796971148509165e01
  let y4 = -2.59193146099879641e01
  let z4 = 1.79258772950371181e-01
  let vx4 = 2.68067772490389322e-03 *. dy
  let vy4 = 1.62824170038242295e-03 *. dy
  let vz4 = -9.51592254519715870e-05 *. dy
  let vx0 = 0.0 -. { vx1 *. m1 +. vx2 *. m2 +. vx3 *. m3 +. vx4 *. m4 } /. m0
  let vy0 = 0.0 -. { vy1 *. m1 +. vy2 *. m2 +. vy3 *. m3 +. vy4 *. m4 } /. m0
  let vz0 = 0.0 -. { vz1 *. m1 +. vz2 *. m2 +. vz3 *. m3 +. vz4 *. m4 } /. m0
  let e0 = energy(
    m0, m1, m2, m3, m4,
    0.0, 0.0, 0.0, vx0, vy0, vz0,
    x1, y1, z1, vx1, vy1, vz1,
    x2, y2, z2, vx2, vy2, vz2,
    x3, y3, z3, vx3, vy3, vz3,
    x4, y4, z4, vx4, vy4, vz4,
  )
  let e1 = step(
    n, m0, m1, m2, m3, m4,
    0.0, 0.0, 0.0, vx0, vy0, vz0,
    x1, y1, z1, vx1, vy1, vz1,
    x2, y2, z2, vx2, vy2, vz2,
    x3, y3, z3, vx3, vy3, vz3,
    x4, y4, z4, vx4, vy4, vz4,
  )
  let opt = [#(atom("decimals"), 9)]
  put(f2b(e0, opt) <> "\n" <> f2b(e1, opt) <> "\n")
}
