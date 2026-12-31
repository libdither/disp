import benchmark

type FloatTuple

@external(erlang, "erlang", "make_tuple")
fn make_tuple(size: Int, val: Float) -> FloatTuple

@external(erlang, "erlang", "list_to_tuple")
fn list_to_tuple(xs: List(Float)) -> FloatTuple

@external(erlang, "erlang", "element")
fn elem(idx1: Int, t: FloatTuple) -> Float

fn eval_a(i: Int, j: Int) -> Float {
  let s = i + j
  let denom = { s * { s + 1 } } / 2 + i + 1
  1.0 /. benchmark.int_to_float(denom)
}

fn dot_av(i: Int, j: Int, n: Int, u: FloatTuple, acc: Float) -> Float {
  case j >= n {
    True -> acc
    False -> dot_av(i, j + 1, n, u, acc +. eval_a(i, j) *. elem(j + 1, u))
  }
}

fn mul_av_loop(i: Int, n: Int, u: FloatTuple, acc: List(Float)) -> FloatTuple {
  case i >= n {
    True -> list_to_tuple(benchmark.reverse(acc))
    False -> mul_av_loop(i + 1, n, u, [dot_av(i, 0, n, u, 0.0), ..acc])
  }
}

fn dot_atv(i: Int, j: Int, n: Int, u: FloatTuple, acc: Float) -> Float {
  case j >= n {
    True -> acc
    False -> dot_atv(i, j + 1, n, u, acc +. eval_a(j, i) *. elem(j + 1, u))
  }
}

fn mul_atv_loop(i: Int, n: Int, u: FloatTuple, acc: List(Float)) -> FloatTuple {
  case i >= n {
    True -> list_to_tuple(benchmark.reverse(acc))
    False -> mul_atv_loop(i + 1, n, u, [dot_atv(i, 0, n, u, 0.0), ..acc])
  }
}

fn mul_atav(n: Int, u: FloatTuple) -> FloatTuple {
  mul_atv_loop(0, n, mul_av_loop(0, n, u, []), [])
}

fn power_loop(iter: Int, n: Int, u: FloatTuple, v: FloatTuple) -> #(FloatTuple, FloatTuple) {
  case iter >= 10 {
    True -> #(u, v)
    False -> {
      let v2 = mul_atav(n, u)
      let u2 = mul_atav(n, v2)
      power_loop(iter + 1, n, u2, v2)
    }
  }
}

fn final_dots(i: Int, n: Int, u: FloatTuple, v: FloatTuple, vbv: Float, vv: Float) -> #(Float, Float) {
  case i > n {
    True -> #(vbv, vv)
    False -> {
      let ui = elem(i, u)
      let vi = elem(i, v)
      final_dots(i + 1, n, u, v, vbv +. ui *. vi, vv +. vi *. vi)
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = benchmark.arg_int(args, 100)
  benchmark.run(fn() {
    let u0 = make_tuple(n, 1.0)
    let v0 = make_tuple(n, 0.0)
    let #(u, v) = power_loop(0, n, u0, v0)
    let #(vbv, vv) = final_dots(1, n, u, v, 0.0, 0.0)
    benchmark.str_to_bits(benchmark.fmt_fixed9(benchmark.sqrt(vbv /. vv)) <> "\n")
  })
}
