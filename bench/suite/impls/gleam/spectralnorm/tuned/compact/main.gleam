@external(erlang, "erlang", "binary_to_integer")
fn to_int(s: String) -> Int

@external(erlang, "erlang", "float")
fn flt(x: Int) -> Float

@external(erlang, "math", "sqrt")
fn sqrt(x: Float) -> Float

@external(erlang, "lists", "duplicate")
fn dup(n: Int, v: Float) -> List(Float)

@external(erlang, "lists", "reverse")
fn rev(xs: List(a)) -> List(a)

type Atom

@external(erlang, "erlang", "binary_to_atom")
fn atom(s: String) -> Atom

@external(erlang, "erlang", "float_to_binary")
fn f2b(v: Float, opts: List(#(Atom, Int))) -> String

@external(erlang, "io", "put_chars")
fn put(s: String) -> Nil

fn dot(xs: List(Float), d: Int, s: Int, acc: Float) -> Float {
  case xs {
    [] -> acc
    [u, ..t] -> dot(t, d + s, s + 1, acc +. u /. flt(d))
  }
}

fn mul(i: Int, n: Int, u: List(Float), tr: Bool, acc: List(Float)) -> List(Float) {
  case i == n {
    True -> rev(acc)
    False -> {
      let base = { i * { i + 1 } } / 2
      let v = case tr {
        False -> dot(u, base + i + 1, i + 1, 0.0)
        True -> dot(u, base + 1, i + 2, 0.0)
      }
      mul(i + 1, n, u, tr, [v, ..acc])
    }
  }
}

fn ata(n: Int, u: List(Float)) -> List(Float) {
  mul(0, n, mul(0, n, u, False, []), True, [])
}

fn power(k: Int, n: Int, u: List(Float), v: List(Float)) -> #(List(Float), List(Float)) {
  case k {
    0 -> #(u, v)
    _ -> {
      let v2 = ata(n, u)
      power(k - 1, n, ata(n, v2), v2)
    }
  }
}

fn sum_uv(us: List(Float), vs: List(Float), vbv: Float, vv: Float) -> Float {
  case us, vs {
    [u, ..ut], [v, ..vt] -> sum_uv(ut, vt, vbv +. u *. v, vv +. v *. v)
    _, _ -> sqrt(vbv /. vv)
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = case args { [a, ..] -> to_int(a) [] -> 100 }
  let u0 = dup(n, 1.0)
  let #(u, v) = power(10, n, u0, u0)
  put(f2b(sum_uv(u, v, 0.0, 0.0), [#(atom("decimals"), 9)]) <> "\n")
}
