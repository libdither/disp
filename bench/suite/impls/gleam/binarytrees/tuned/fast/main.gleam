@external(erlang, "erlang", "binary_to_integer")
fn to_int(s: String) -> Int

@external(erlang, "erlang", "integer_to_binary")
fn str(x: Int) -> String

@external(erlang, "erlang", "bsl")
fn bsl(a: Int, b: Int) -> Int

@external(erlang, "io", "put_chars")
fn put(xs: List(String)) -> Nil

@external(erlang, "lists", "reverse")
fn rev(xs: List(a)) -> List(a)

type Tree {
  Leaf
  Node(Tree, Tree)
}

fn build(d: Int) -> Tree {
  case d {
    0 -> Leaf
    _ -> {
      let d1 = d - 1
      Node(build(d1), build(d1))
    }
  }
}

fn check(t: Tree) -> Int {
  case t {
    Leaf -> 1
    Node(Node(ll, lr), Node(rl, rr)) -> 3 + check(ll) + check(lr) + check(rl) + check(rr)
    Node(l, r) -> 1 + check(l) + check(r)
  }
}

fn sum_trees(k: Int, d: Int, acc: Int) -> Int {
  case k >= 4 {
    True -> {
      let s = check(build(d)) + check(build(d)) + check(build(d)) + check(build(d))
      sum_trees(k - 4, d, acc + s)
    }
    False ->
      case k {
        0 -> acc
        _ -> sum_trees(k - 1, d, acc + check(build(d)))
      }
  }
}

fn depths(d: Int, m: Int, acc: List(String)) -> List(String) {
  case d > m {
    True -> acc
    False -> {
      let n = bsl(1, m - d + 4)
      let s = sum_trees(n, d, 0)
      let line = str(n) <> "\t trees of depth " <> str(d) <> "\t check: " <> str(s) <> "\n"
      depths(d + 2, m, [line, ..acc])
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = case args { [a, ..] -> to_int(a) [] -> 10 }
  let m = case n > 6 { True -> n False -> 6 }
  let stretch = "stretch tree of depth " <> str(m + 1) <> "\t check: " <> str(check(build(m + 1))) <> "\n"
  let long = build(m)
  let lines = depths(4, m, [stretch])
  let tail = "long lived tree of depth " <> str(m) <> "\t check: " <> str(check(long)) <> "\n"
  put(rev([tail, ..lines]))
}
