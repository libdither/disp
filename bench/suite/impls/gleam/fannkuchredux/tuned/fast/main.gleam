@external(erlang, "erlang", "binary_to_integer")
fn to_int(s: String) -> Int

@external(erlang, "erlang", "integer_to_binary")
fn str(x: Int) -> String

@external(erlang, "io", "put_chars")
fn put(s: String) -> Nil

@external(erlang, "lists", "seq")
fn seq(a: Int, b: Int) -> List(Int)

@external(erlang, "lists", "append")
fn list_append(a: List(Int), b: List(Int)) -> List(Int)

type Tuple

@external(erlang, "erlang", "make_tuple")
fn mk(n: Int, v: Int) -> Tuple

@external(erlang, "erlang", "element")
fn get(i: Int, t: Tuple) -> Int

@external(erlang, "erlang", "setelement")
fn set(i: Int, t: Tuple, v: Int) -> Tuple

fn rev_take(xs: List(Int), k: Int, acc: List(Int)) -> #(List(Int), List(Int)) {
  case k, xs {
    0, _ -> #(acc, xs)
    _, [h, ..t] -> rev_take(t, k - 1, [h, ..acc])
    _, [] -> #(acc, [])
  }
}

fn flips(p: List(Int), n: Int) -> Int {
  case p {
    [0, ..] -> n
    [1, a, ..t] -> flips([a, 1, ..t], n + 1)
    [2, a, b, ..t] -> flips([b, a, 2, ..t], n + 1)
    [3, a, b, c, ..t] -> flips([c, b, a, 3, ..t], n + 1)
    [4, a, b, c, d, ..t] -> flips([d, c, b, a, 4, ..t], n + 1)
    [5, a, b, c, d, e, ..t] -> flips([e, d, c, b, a, 5, ..t], n + 1)
    [6, a, b, c, d, e, f, ..t] -> flips([f, e, d, c, b, a, 6, ..t], n + 1)
    [7, a, b, c, d, e, f, g, ..t] -> flips([g, f, e, d, c, b, a, 7, ..t], n + 1)
    [8, a, b, c, d, e, f, g, h, ..t] -> flips([h, g, f, e, d, c, b, a, 8, ..t], n + 1)
    [9, a, b, c, d, e, f, g, h, i, ..t] -> flips([i, h, g, f, e, d, c, b, a, 9, ..t], n + 1)
    [10, a, b, c, d, e, f, g, h, i, j, ..t] -> flips([j, i, h, g, f, e, d, c, b, a, 10, ..t], n + 1)
    [11, a, b, c, d, e, f, g, h, i, j, k, ..t] -> flips([k, j, i, h, g, f, e, d, c, b, a, 11, ..t], n + 1)
    [k, ..] -> {
      let #(h, t) = rev_take(p, k + 1, [])
      flips(list_append(h, t), n + 1)
    }
    [] -> n
  }
}

fn rot_gen(xs: List(Int), r: Int, a: Int) -> List(Int) {
  case r, xs {
    0, _ -> [a, ..xs]
    _, [h, ..t] -> [h, ..rot_gen(t, r - 1, a)]
    _, [] -> [a]
  }
}

fn rot_r(p: List(Int), r: Int) -> List(Int) {
  case r, p {
    2, [a, b, c, ..t] -> [b, c, a, ..t]
    3, [a, b, c, d, ..t] -> [b, c, d, a, ..t]
    4, [a, b, c, d, e, ..t] -> [b, c, d, e, a, ..t]
    5, [a, b, c, d, e, f, ..t] -> [b, c, d, e, f, a, ..t]
    6, [a, b, c, d, e, f, g, ..t] -> [b, c, d, e, f, g, a, ..t]
    7, [a, b, c, d, e, f, g, h, ..t] -> [b, c, d, e, f, g, h, a, ..t]
    8, [a, b, c, d, e, f, g, h, i, ..t] -> [b, c, d, e, f, g, h, i, a, ..t]
    9, [a, b, c, d, e, f, g, h, i, j, ..t] -> [b, c, d, e, f, g, h, i, j, a, ..t]
    10, [a, b, c, d, e, f, g, h, i, j, k, ..t] -> [b, c, d, e, f, g, h, i, j, k, a, ..t]
    11, [a, b, c, d, e, f, g, h, i, j, k, l, ..t] -> [b, c, d, e, f, g, h, i, j, k, l, a, ..t]
    _, [a, ..t] -> rot_gen(t, r, a)
    _, [] -> []
  }
}

fn advance(p: List(Int), c: Tuple, r: Int, n: Int) -> #(Bool, List(Int), Tuple) {
  case r == n {
    True -> #(True, p, c)
    False -> {
      let p2 = rot_r(p, r)
      let k = get(r + 1, c) + 1
      case k <= r {
        True -> #(False, p2, set(r + 1, c, k))
        False -> advance(p2, set(r + 1, c, 0), r + 1, n)
      }
    }
  }
}

fn loop(p: List(Int), c: Tuple, n: Int, sum: Int, best: Int) -> #(Int, Int) {
  let f0 = flips(p, 0)
  let sum1 = sum + f0
  let best1 = case f0 > best { True -> f0 False -> best }
  case p {
    [a, b, ..t] -> {
      let p1 = [b, a, ..t]
      let f1 = flips(p1, 0)
      let sum2 = sum1 - f1
      let best2 = case f1 > best1 { True -> f1 False -> best1 }
      case advance(p, c, 2, n) {
        #(True, _, _) -> #(sum2, best2)
        #(False, p2, c2) -> loop(p2, c2, n, sum2, best2)
      }
    }
    _ -> #(sum1, best1)
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = case args { [a, ..] -> to_int(a) [] -> 7 }
  let #(sum, best) = case n <= 1 {
    True -> #(0, 0)
    False -> loop(seq(0, n - 1), mk(n, 0), n, 0, 0)
  }
  put(str(sum) <> "\nPfannkuchen(" <> str(n) <> ") = " <> str(best) <> "\n")
}
