@external(erlang, "erlang", "binary_to_integer")
fn to_int(s: String) -> Int

@external(erlang, "erlang", "integer_to_binary")
fn str(x: Int) -> String

@external(erlang, "io", "put_chars")
fn put(s: String) -> Nil

@external(erlang, "lists", "seq")
fn seq(a: Int, b: Int) -> List(Int)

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

fn append(a: List(Int), b: List(Int)) -> List(Int) {
  case a {
    [] -> b
    [h, ..t] -> [h, ..append(t, b)]
  }
}

fn flips(p: List(Int), n: Int) -> Int {
  case p {
    [0, ..] | [] -> n
    [k, ..] -> {
      let #(h, t) = rev_take(p, k + 1, [])
      flips(append(h, t), n + 1)
    }
  }
}

fn rot_k(xs: List(Int), r: Int, a: Int) -> List(Int) {
  case r, xs {
    0, _ -> [a, ..xs]
    _, [h, ..t] -> [h, ..rot_k(t, r - 1, a)]
    _, [] -> [a]
  }
}

fn advance(p: List(Int), c: Tuple, r: Int, n: Int) -> #(Bool, List(Int), Tuple) {
  case r == n, p {
    True, _ | _, [] -> #(True, p, c)
    False, [a, ..t] -> {
      let p2 = rot_k(t, r, a)
      let k = get(r + 1, c) + 1
      case k <= r {
        True -> #(False, p2, set(r + 1, c, k))
        False -> advance(p2, set(r + 1, c, 0), r + 1, n)
      }
    }
  }
}

fn run(p: List(Int), c: Tuple, n: Int, s: Int, sum: Int, best: Int) -> #(Int, Int) {
  let f = flips(p, 0)
  let sum = sum + s * f
  let best = case f > best { True -> f False -> best }
  case advance(p, c, 1, n) {
    #(True, _, _) -> #(sum, best)
    #(False, p2, c2) -> run(p2, c2, n, -s, sum, best)
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = case args { [a, ..] -> to_int(a) [] -> 7 }
  let #(sum, best) = case n <= 1 {
    True -> #(0, 0)
    False -> run(seq(0, n - 1), mk(n, 0), n, 1, 0, 0)
  }
  put(str(sum) <> "\nPfannkuchen(" <> str(n) <> ") = " <> str(best) <> "\n")
}
