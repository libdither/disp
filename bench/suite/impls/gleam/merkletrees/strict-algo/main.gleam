import benchmark

const m64 = 0xffffffffffffffff
const leaf_salt = 0x9e3779b97f4a7c15
const node_salt = 0xd1b54a32d192ed03

type MerkleNode {
  Leaf(hash: Int)
  Branch(hash: Int, left: MerkleNode, right: MerkleNode)
}

fn mix64(x: Int) -> Int {
  let a = benchmark.band(benchmark.bxor(x, benchmark.bsr(x, 30)) * 0xbf58476d1ce4e5b9, m64)
  let b = benchmark.band(benchmark.bxor(a, benchmark.bsr(a, 27)) * 0x94d049bb133111eb, m64)
  benchmark.bxor(b, benchmark.bsr(b, 31))
}

fn node_hash(lh: Int, rh: Int) -> Int {
  let rot = benchmark.bor(benchmark.band(benchmark.bsl(rh, 17), m64), benchmark.bsr(rh, 47))
  mix64(benchmark.bxor(benchmark.bxor(lh, rot), node_salt))
}

fn hash_of(node: MerkleNode) -> Int {
  case node {
    Leaf(h) -> h
    Branch(h, _, _) -> h
  }
}

fn build(depth: Int, idx: Int) -> MerkleNode {
  case depth <= 0 {
    True -> Leaf(mix64(benchmark.bxor(idx, leaf_salt)))
    False -> {
      let i2 = benchmark.band(benchmark.bsl(idx, 1), m64)
      let l = build(depth - 1, i2)
      let r = build(depth - 1, benchmark.bor(i2, 1))
      Branch(node_hash(hash_of(l), hash_of(r)), l, r)
    }
  }
}

fn verify(node: MerkleNode) -> Int {
  case node {
    Leaf(_) -> 1
    Branch(h, l, r) -> {
      let lc = verify(l)
      let rc = verify(r)
      case lc == 0 || rc == 0 || h != node_hash(hash_of(l), hash_of(r)) {
        True -> 0
        False -> 1 + lc + rc
      }
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let depth = benchmark.arg_int(args, 10)
  benchmark.run(fn() {
    let root = build(depth, 0)
    let verified = verify(root)
    benchmark.str_to_bits(
      benchmark.hex16(hash_of(root)) <> " " <> benchmark.int_to_str(verified) <> "\n",
    )
  })
}
