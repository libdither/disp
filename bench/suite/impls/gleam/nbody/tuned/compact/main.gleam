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

type Body {
  B(x: Float, y: Float, z: Float, u: Float, v: Float, w: Float, m: Float)
}

fn kick_one(a: Body, bs: List(Body), acc: List(Body)) -> #(Body, List(Body)) {
  case bs {
    [] -> #(a, acc)
    [b, ..rest] -> {
      let dx = a.x -. b.x
      let dy = a.y -. b.y
      let dz = a.z -. b.z
      let d2 = dx *. dx +. dy *. dy +. dz *. dz
      let g = 0.01 /. { d2 *. sqrt(d2) }
      let a2 = B(..a, u: a.u -. { dx *. b.m } *. g, v: a.v -. { dy *. b.m } *. g, w: a.w -. { dz *. b.m } *. g)
      let b2 = B(..b, u: b.u +. { dx *. a.m } *. g, v: b.v +. { dy *. a.m } *. g, w: b.w +. { dz *. a.m } *. g)
      kick_one(a2, rest, [b2, ..acc])
    }
  }
}

fn rev(xs: List(a), acc: List(a)) -> List(a) {
  case xs {
    [] -> acc
    [h, ..t] -> rev(t, [h, ..acc])
  }
}

fn kick(bs: List(Body)) -> List(Body) {
  case bs {
    [] -> []
    [a, ..rest] -> {
      let #(a2, r2) = kick_one(a, rest, [])
      [B(..a2, x: a2.x +. 0.01 *. a2.u, y: a2.y +. 0.01 *. a2.v, z: a2.z +. 0.01 *. a2.w), ..kick(rev(r2, []))]
    }
  }
}

fn steps(n: Int, bs: List(Body)) -> List(Body) {
  case n {
    0 -> bs
    _ -> steps(n - 1, kick(bs))
  }
}

fn pot(a: Body, bs: List(Body), e: Float) -> Float {
  case bs {
    [] -> e
    [b, ..t] -> {
      let dx = a.x -. b.x
      let dy = a.y -. b.y
      let dz = a.z -. b.z
      pot(a, t, e -. { a.m *. b.m } /. sqrt(dx *. dx +. dy *. dy +. dz *. dz))
    }
  }
}

fn energy(bs: List(Body), e: Float) -> Float {
  case bs {
    [] -> e
    [a, ..t] -> energy(t, pot(a, t, e +. 0.5 *. a.m *. { a.u *. a.u +. a.v *. a.v +. a.w *. a.w }))
  }
}

fn mom(bs: List(Body), px: Float, py: Float, pz: Float) -> #(Float, Float, Float) {
  case bs {
    [] -> #(px, py, pz)
    [b, ..t] -> mom(t, px +. b.u *. b.m, py +. b.v *. b.m, pz +. b.w *. b.m)
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = case args { [a, ..] -> to_int(a) [] -> 1000 }
  let sm = 4.0 *. 3.141592653589793 *. 3.141592653589793
  let dy = 365.24
  let ps = [
    B(4.841431442464721, -1.1603200440274284, -0.10362204447112311, 0.001660076642744037 *. dy, 0.007699011184197404 *. dy, -6.90460016972063e-5 *. dy, 0.0009547919384243266 *. sm),
    B(8.34336671824458, 4.124798564124305, -0.4035234171143214, -0.002767425107268624 *. dy, 0.004998528012349172 *. dy, 2.3041729757376393e-5 *. dy, 0.0002858859806661308 *. sm),
    B(12.894369562139131, -15.111151401698631, -0.22330757889265573, 0.002964601375647616 *. dy, 0.0023784717395948095 *. dy, -2.9658956854023756e-5 *. dy, 4.366244043351563e-5 *. sm),
    B(15.379697114850917, -25.919314609987964, 0.17925877295037118, 0.0026806777249038932 *. dy, 0.001628241700382423 *. dy, -9.515922545197159e-5 *. dy, 5.1513890204661145e-5 *. sm),
  ]
  let #(px, py, pz) = mom(ps, 0.0, 0.0, 0.0)
  let s0 = [B(0.0, 0.0, 0.0, 0.0 -. px /. sm, 0.0 -. py /. sm, 0.0 -. pz /. sm, sm), ..ps]
  let opt = [#(atom("decimals"), 9)]
  put(f2b(energy(s0, 0.0), opt) <> "\n" <> f2b(energy(steps(n, s0), 0.0), opt) <> "\n")
}
