import benchmark

type Stage {
  Source(next: Int)
  Filter(prime: Int, upstream: Stage)
}

fn pull(stage: Stage) -> #(Int, Stage) {
  case stage {
    Source(n) -> #(n, Source(n + 1))
    Filter(p, up) -> pull_filter(p, up)
  }
}

fn pull_filter(p: Int, up: Stage) -> #(Int, Stage) {
  let #(x, up2) = pull(up)
  case x % p == 0 {
    True -> pull_filter(p, up2)
    False -> #(x, Filter(p, up2))
  }
}

fn sieve(rem: Int, stage: Stage, acc: List(BitArray)) -> List(BitArray) {
  case rem <= 0 {
    True -> acc
    False -> {
      let #(p, next_stage) = pull(stage)
      let line = benchmark.str_to_bits(benchmark.int_to_str(p) <> "\n")
      sieve(rem - 1, Filter(p, next_stage), [line, ..acc])
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = benchmark.arg_int(args, 100)
  benchmark.run(fn() {
    benchmark.iolist_to_bits(benchmark.reverse(sieve(n, Source(2), [])))
  })
}
