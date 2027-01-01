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

fn dot(xs: List(Float), d0: Int, s0: Int, acc: Float) -> Float {
  case xs {
    [u0, u1, u2, u3, ..rest] -> {
      let d1 = d0 + s0
      let d2 = d1 + s0 + 1
      let d3 = d2 + s0 + 2
      let a = acc +. u0 /. flt(d0) +. u1 /. flt(d1) +. u2 /. flt(d2) +. u3 /. flt(d3)
      dot(rest, d3 + s0 + 3, s0 + 4, a)
    }
    [u0, ..rest] -> dot(rest, d0 + s0, s0 + 1, acc +. u0 /. flt(d0))
    [] -> acc
  }
}

fn mul_av(i: Int, n: Int, u: List(Float), acc: List(Float)) -> List(Float) {
  case i == n {
    True -> rev(acc)
    False -> mul_av(i + 1, n, u, [dot(u, { i * { i + 1 } } / 2 + i + 1, i + 1, 0.0), ..acc])
  }
}

fn mul_atv(i: Int, n: Int, u: List(Float), acc: List(Float)) -> List(Float) {
  case i == n {
    True -> rev(acc)
    False -> mul_atv(i + 1, n, u, [dot(u, { i * { i + 1 } } / 2 + 1, i + 2, 0.0), ..acc])
  }
}

fn power(k: Int, n: Int, u: List(Float), v: List(Float)) -> #(List(Float), List(Float)) {
  case k {
    0 -> #(u, v)
    _ -> {
      let v2 = mul_atv(0, n, mul_av(0, n, u, []), [])
      let u2 = mul_atv(0, n, mul_av(0, n, v2, []), [])
      power(k - 1, n, u2, v2)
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
