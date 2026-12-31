@external(erlang, "erlang", "binary_to_integer")
fn to_int(s: String) -> Int

@external(erlang, "erlang", "integer_to_binary")
fn str(x: Int) -> String

@external(erlang, "erlang", "bsl")
fn bsl(a: Int, b: Int) -> Int

@external(erlang, "io", "put_chars")
fn put(s: String) -> Nil

type Tree {
  Leaf
  Node(Tree, Tree)
}

fn tree(d: Int) -> Tree {
  case d {
    0 -> Leaf
    _ -> Node(tree(d - 1), tree(d - 1))
  }
}

fn check(t: Tree) -> Int {
  case t {
    Leaf -> 1
    Node(l, r) -> 1 + check(l) + check(r)
  }
}

fn sum(k: Int, d: Int, acc: Int) -> Int {
  case k {
    0 -> acc
    _ -> sum(k - 1, d, acc + check(tree(d)))
  }
}

fn loop(d: Int, m: Int) -> Nil {
  case d <= m {
    False -> Nil
    True -> {
      let n = bsl(1, m - d + 4)
      put(str(n) <> "\t trees of depth " <> str(d) <> "\t check: " <> str(sum(n, d, 0)) <> "\n")
      loop(d + 2, m)
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = case args { [a, ..] -> to_int(a) [] -> 10 }
  let m = case n > 6 { True -> n False -> 6 }
  put("stretch tree of depth " <> str(m + 1) <> "\t check: " <> str(check(tree(m + 1))) <> "\n")
  let long = tree(m)
  loop(4, m)
  put("long lived tree of depth " <> str(m) <> "\t check: " <> str(check(long)) <> "\n")
}
