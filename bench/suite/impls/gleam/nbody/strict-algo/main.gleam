import benchmark

const pi = 3.141592653589793
const days_per_year = 365.24

type Body {
  Body(x: Float, y: Float, z: Float, vx: Float, vy: Float, vz: Float, m: Float)
}

fn pair_vel(a: Body, b: Body, dt: Float) -> #(Body, Body) {
  let dx = a.x -. b.x
  let dy = a.y -. b.y
  let dz = a.z -. b.z
  let d2 = dx *. dx +. dy *. dy +. dz *. dz
  let mag = dt /. { d2 *. benchmark.sqrt(d2) }
  let a2 =
    Body(
      ..a,
      vx: a.vx -. { dx *. b.m } *. mag,
      vy: a.vy -. { dy *. b.m } *. mag,
      vz: a.vz -. { dz *. b.m } *. mag,
    )
  let b2 =
    Body(
      ..b,
      vx: b.vx +. { dx *. a.m } *. mag,
      vy: b.vy +. { dy *. a.m } *. mag,
      vz: b.vz +. { dz *. a.m } *. mag,
    )
  #(a2, b2)
}

fn move(b: Body, dt: Float) -> Body {
  Body(..b, x: b.x +. dt *. b.vx, y: b.y +. dt *. b.vy, z: b.z +. dt *. b.vz)
}

fn advance(
  b0: Body,
  b1: Body,
  b2: Body,
  b3: Body,
  b4: Body,
  dt: Float,
) -> #(Body, Body, Body, Body, Body) {
  let #(b0, b1) = pair_vel(b0, b1, dt)
  let #(b0, b2) = pair_vel(b0, b2, dt)
  let #(b0, b3) = pair_vel(b0, b3, dt)
  let #(b0, b4) = pair_vel(b0, b4, dt)
  let #(b1, b2) = pair_vel(b1, b2, dt)
  let #(b1, b3) = pair_vel(b1, b3, dt)
  let #(b1, b4) = pair_vel(b1, b4, dt)
  let #(b2, b3) = pair_vel(b2, b3, dt)
  let #(b2, b4) = pair_vel(b2, b4, dt)
  let #(b3, b4) = pair_vel(b3, b4, dt)
  #(move(b0, dt), move(b1, dt), move(b2, dt), move(b3, dt), move(b4, dt))
}

fn kinetic(b: Body) -> Float {
  0.5 *. b.m *. { b.vx *. b.vx +. b.vy *. b.vy +. b.vz *. b.vz }
}

fn potential(a: Body, b: Body) -> Float {
  let dx = a.x -. b.x
  let dy = a.y -. b.y
  let dz = a.z -. b.z
  { a.m *. b.m } /. benchmark.sqrt(dx *. dx +. dy *. dy +. dz *. dz)
}

fn energy(b0: Body, b1: Body, b2: Body, b3: Body, b4: Body) -> Float {
  let e = kinetic(b0)
  let e = e -. potential(b0, b1) -. potential(b0, b2) -. potential(b0, b3) -. potential(b0, b4)
  let e = e +. kinetic(b1) -. potential(b1, b2) -. potential(b1, b3) -. potential(b1, b4)
  let e = e +. kinetic(b2) -. potential(b2, b3) -. potential(b2, b4)
  let e = e +. kinetic(b3) -. potential(b3, b4)
  e +. kinetic(b4)
}

fn step_loop(
  rem: Int,
  b0: Body,
  b1: Body,
  b2: Body,
  b3: Body,
  b4: Body,
) -> #(Body, Body, Body, Body, Body) {
  case rem <= 0 {
    True -> #(b0, b1, b2, b3, b4)
    False -> {
      let #(n0, n1, n2, n3, n4) = advance(b0, b1, b2, b3, b4, 0.01)
      step_loop(rem - 1, n0, n1, n2, n3, n4)
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let steps = benchmark.arg_int(args, 1000)
  benchmark.run(fn() {
    let solar_mass = 4.0 *. pi *. pi
    let jup =
      Body(
        4.84143144246472090e00,
        -1.16032004402742839e00,
        -1.03622044471123109e-01,
        1.66007664274403694e-03 *. days_per_year,
        7.69901118419740425e-03 *. days_per_year,
        -6.90460016972063023e-05 *. days_per_year,
        9.54791938424326609e-04 *. solar_mass,
      )
    let sat =
      Body(
        8.34336671824457987e00,
        4.12479856412430479e00,
        -4.03523417114321381e-01,
        -2.76742510726862411e-03 *. days_per_year,
        4.99852801234917238e-03 *. days_per_year,
        2.30417297573763929e-05 *. days_per_year,
        2.85885980666130812e-04 *. solar_mass,
      )
    let ura =
      Body(
        1.28943695621391310e01,
        -1.51111514016986312e01,
        -2.23307578892655734e-01,
        2.96460137564761618e-03 *. days_per_year,
        2.37847173959480950e-03 *. days_per_year,
        -2.96589568540237556e-05 *. days_per_year,
        4.36624404335156298e-05 *. solar_mass,
      )
    let nep =
      Body(
        1.53796971148509165e01,
        -2.59193146099879641e01,
        1.79258772950371181e-01,
        2.68067772490389322e-03 *. days_per_year,
        1.62824170038242295e-03 *. days_per_year,
        -9.51592254519715870e-05 *. days_per_year,
        5.15138902046611451e-05 *. solar_mass,
      )
    let px =
      jup.vx *. jup.m +. sat.vx *. sat.m +. ura.vx *. ura.m +. nep.vx *. nep.m
    let py =
      jup.vy *. jup.m +. sat.vy *. sat.m +. ura.vy *. ura.m +. nep.vy *. nep.m
    let pz =
      jup.vz *. jup.m +. sat.vz *. sat.m +. ura.vz *. ura.m +. nep.vz *. nep.m
    let sun =
      Body(
        0.0,
        0.0,
        0.0,
        0.0 -. px /. solar_mass,
        0.0 -. py /. solar_mass,
        0.0 -. pz /. solar_mass,
        solar_mass,
      )
    let e0 = energy(sun, jup, sat, ura, nep)
    let #(f0, f1, f2, f3, f4) = step_loop(steps, sun, jup, sat, ura, nep)
    let e1 = energy(f0, f1, f2, f3, f4)
    benchmark.str_to_bits(
      benchmark.fmt_fixed9(e0) <> "\n" <> benchmark.fmt_fixed9(e1) <> "\n",
    )
  })
}
