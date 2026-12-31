import benchmark

type IntTuple

@external(erlang, "erlang", "make_tuple")
fn make_tuple(size: Int, val: Int) -> IntTuple

@external(erlang, "erlang", "element")
fn elem(idx1: Int, t: IntTuple) -> Int

@external(erlang, "erlang", "setelement")
fn set_elem(idx1: Int, t: IntTuple, val: Int) -> IntTuple

fn init_perm(i: Int, n: Int, t: IntTuple) -> IntTuple {
  case i > n {
    True -> t
    False -> init_perm(i + 1, n, set_elem(i, t, i - 1))
  }
}

fn fill_cnt(r: Int, cnt: IntTuple) -> #(Int, IntTuple) {
  case r > 1 {
    True -> fill_cnt(r - 1, set_elem(r, cnt, r))
    False -> #(r, cnt)
  }
}

fn reverse_prefix(lo: Int, hi: Int, p: IntTuple) -> IntTuple {
  case lo < hi {
    True -> {
      let a = elem(lo, p)
      let b = elem(hi, p)
      reverse_prefix(lo + 1, hi - 1, set_elem(hi, set_elem(lo, p, b), a))
    }
    False -> p
  }
}

fn count_flips(p: IntTuple, flips: Int) -> Int {
  let k = elem(1, p)
  case k == 0 {
    True -> flips
    False -> count_flips(reverse_prefix(1, k + 1, p), flips + 1)
  }
}

fn rotate_left(i: Int, r: Int, p: IntTuple, p0: Int) -> IntTuple {
  case i > r {
    True -> set_elem(r + 1, p, p0)
    False -> rotate_left(i + 1, r, set_elem(i, p, elem(i + 1, p)), p0)
  }
}

fn advance_perm(r: Int, n: Int, perm1: IntTuple, cnt: IntTuple) -> #(Bool, Int, IntTuple, IntTuple) {
  case r == n {
    True -> #(True, r, perm1, cnt)
    False -> {
      let p0 = elem(1, perm1)
      let perm1b = rotate_left(1, r, perm1, p0)
      let c = elem(r + 1, cnt) - 1
      let cntb = set_elem(r + 1, cnt, c)
      case c > 0 {
        True -> #(False, r, perm1b, cntb)
        False -> advance_perm(r + 1, n, perm1b, cntb)
      }
    }
  }
}

fn loop_perms(
  n: Int,
  r: Int,
  perm1: IntTuple,
  cnt: IntTuple,
  max_flips: Int,
  checksum: Int,
  perm_count: Int,
) -> #(Int, Int) {
  let #(r2, cnt2) = fill_cnt(r, cnt)
  let flips = count_flips(perm1, 0)
  let max2 = case flips > max_flips {
    True -> flips
    False -> max_flips
  }
  let csum2 = case perm_count % 2 == 0 {
    True -> checksum + flips
    False -> checksum - flips
  }
  let #(done, r3, perm1_next, cnt3) = advance_perm(r2, n, perm1, cnt2)
  case done {
    True -> #(csum2, max2)
    False -> loop_perms(n, r3, perm1_next, cnt3, max2, csum2, perm_count + 1)
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = benchmark.arg_int(args, 7)
  benchmark.run(fn() {
    let perm1 = init_perm(1, n, make_tuple(n, 0))
    let cnt = make_tuple(n, 0)
    let #(csum, mf) = loop_perms(n, n, perm1, cnt, 0, 0, 0)
    benchmark.str_to_bits(
      benchmark.int_to_str(csum)
      <> "\nPfannkuchen("
      <> benchmark.int_to_str(n)
      <> ") = "
      <> benchmark.int_to_str(mf)
      <> "\n",
    )
  })
}
