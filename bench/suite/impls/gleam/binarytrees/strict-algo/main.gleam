import benchmark

type Tree {
  Leaf
  Node(left: Tree, right: Tree)
}

fn build(depth: Int) -> Tree {
  case depth <= 0 {
    True -> Leaf
    False -> Node(build(depth - 1), build(depth - 1))
  }
}

fn check(tree: Tree) -> Int {
  case tree {
    Leaf -> 1
    Node(l, r) -> 1 + check(l) + check(r)
  }
}

fn sum_trees(rem: Int, depth: Int, acc: Int) -> Int {
  case rem <= 0 {
    True -> acc
    False -> sum_trees(rem - 1, depth, acc + check(build(depth)))
  }
}

fn depth_loop(depth: Int, max_depth: Int, min_depth: Int, acc: List(BitArray)) -> List(BitArray) {
  case depth > max_depth {
    True -> acc
    False -> {
      let iters = benchmark.bsl(1, max_depth - depth + min_depth)
      let total = sum_trees(iters, depth, 0)
      let line =
        benchmark.int_to_str(iters)
        <> "\t trees of depth "
        <> benchmark.int_to_str(depth)
        <> "\t check: "
        <> benchmark.int_to_str(total)
        <> "\n"
      depth_loop(depth + 2, max_depth, min_depth, [benchmark.str_to_bits(line), ..acc])
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = benchmark.arg_int(args, 10)
  benchmark.run(fn() {
    let min_depth = 4
    let max_depth = case n > min_depth + 2 {
      True -> n
      False -> min_depth + 2
    }
    let stretch_depth = max_depth + 1
    let stretch_line =
      "stretch tree of depth "
      <> benchmark.int_to_str(stretch_depth)
      <> "\t check: "
      <> benchmark.int_to_str(check(build(stretch_depth)))
      <> "\n"
    let long_lived = build(max_depth)
    let lines = depth_loop(min_depth, max_depth, min_depth, [benchmark.str_to_bits(stretch_line)])
    let long_line =
      "long lived tree of depth "
      <> benchmark.int_to_str(max_depth)
      <> "\t check: "
      <> benchmark.int_to_str(check(long_lived))
      <> "\n"
    benchmark.iolist_to_bits(benchmark.reverse([benchmark.str_to_bits(long_line), ..lines]))
  })
}
