import benchmark

const m64 = 0xffffffffffffffff
const fnv_offset = 0xcbf29ce484222325
const fnv_prime = 1099511628211
const lcg_a = 6364136223846793005
const lcg_c = 1442695040888963407
const cap = 256

type IntMap

@external(erlang, "maps", "new")
fn map_new() -> IntMap

@external(erlang, "maps", "get")
fn map_get(k: Int, m: IntMap, default: Int) -> Int

@external(erlang, "maps", "put")
fn map_put(k: Int, v: Int, m: IntMap) -> IntMap

@external(erlang, "maps", "remove")
fn map_remove(k: Int, m: IntMap) -> IntMap

@external(erlang, "maps", "is_key")
fn map_has(k: Int, m: IntMap) -> Bool

type LruState {
  LruState(
    vals: IntMap,
    prev: IntMap,
    next: IntMap,
    head: Int,
    tail: Int,
    size: Int,
  )
}

fn detach(s: LruState, k: Int) -> LruState {
  let p = map_get(k, s.prev, -1)
  let nx = map_get(k, s.next, -1)
  let #(next1, head1) = case p >= 0 {
    True -> #(map_put(p, nx, s.next), s.head)
    False -> #(s.next, nx)
  }
  let #(prev1, tail1) = case nx >= 0 {
    True -> #(map_put(nx, p, s.prev), s.tail)
    False -> #(s.prev, p)
  }
  LruState(
    vals: s.vals,
    prev: map_put(k, -1, prev1),
    next: map_put(k, -1, next1),
    head: head1,
    tail: tail1,
    size: s.size,
  )
}

fn push_front(s: LruState, k: Int) -> LruState {
  let prev1 = map_put(k, -1, s.prev)
  let next1 = map_put(k, s.head, s.next)
  let #(prev2, tail1) = case s.head >= 0 {
    True -> #(map_put(s.head, k, prev1), s.tail)
    False -> #(prev1, k)
  }
  LruState(vals: s.vals, prev: prev2, next: next1, head: k, tail: tail1, size: s.size)
}

fn move_to_front(s: LruState, k: Int) -> LruState {
  case k == s.head {
    True -> s
    False -> push_front(detach(s, k), k)
  }
}

fn step_loop_ev(
  step: Int,
  n: Int,
  rng: Int,
  checksum: Int,
  hits: Int,
  misses: Int,
  evictions: Int,
  lru: LruState,
) -> #(Int, Int, Int, Int, LruState) {
  case step >= n {
    True -> #(checksum, hits, misses, evictions, lru)
    False -> {
      let nrng = benchmark.band(benchmark.band(rng * lcg_a, m64) + lcg_c, m64)
      let op = benchmark.bsr(nrng, 32) % 10
      let key = benchmark.band(benchmark.bsr(nrng, 16), 511)
      case op < 6 {
        True ->
          case map_has(key, lru.vals) {
            True -> {
              let val = map_get(key, lru.vals, 0)
              let lru2 = move_to_front(lru, key)
              let cs2 = benchmark.band(benchmark.bxor(checksum, val) * fnv_prime, m64)
              step_loop_ev(step + 1, n, nrng, cs2, hits + 1, misses, evictions, lru2)
            }
            False -> {
              let cs2 = benchmark.band(benchmark.bxor(checksum, key + 1) * fnv_prime, m64)
              step_loop_ev(step + 1, n, nrng, cs2, hits, misses + 1, evictions, lru)
            }
          }
        False -> {
          let val = benchmark.band(benchmark.bxor(benchmark.bsr(nrng, 8), step), 0xffffffff)
          case map_has(key, lru.vals) {
            True -> {
              let lru1 = LruState(..lru, vals: map_put(key, val, lru.vals))
              let lru2 = move_to_front(lru1, key)
              step_loop_ev(step + 1, n, nrng, checksum, hits, misses, evictions, lru2)
            }
            False -> {
              let #(lru1, ev2) = case lru.size >= cap {
                True -> {
                  let ev = lru.tail
                  let d = detach(lru, ev)
                  let d2 =
                    LruState(
                      ..d,
                      vals: map_remove(ev, d.vals),
                      prev: map_remove(ev, d.prev),
                      next: map_remove(ev, d.next),
                      size: d.size - 1,
                    )
                  #(d2, evictions + 1)
                }
                False -> #(lru, evictions)
              }
              let lru2 =
                push_front(
                  LruState(..lru1, vals: map_put(key, val, lru1.vals), size: lru1.size + 1),
                  key,
                )
              step_loop_ev(step + 1, n, nrng, checksum, hits, misses, ev2, lru2)
            }
          }
        }
      }
    }
  }
}

fn finish_checksum(cur: Int, lru: LruState, checksum: Int) -> Int {
  case cur < 0 {
    True -> checksum
    False -> {
      let mixed = benchmark.bor(benchmark.bsl(cur, 32), map_get(cur, lru.vals, 0))
      let cs2 = benchmark.band(benchmark.bxor(checksum, mixed) * fnv_prime, m64)
      finish_checksum(map_get(cur, lru.next, -1), lru, cs2)
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = benchmark.arg_int(args, 2000)
  benchmark.run(fn() {
    let init = LruState(map_new(), map_new(), map_new(), -1, -1, 0)
    let #(cs, hits, misses, evictions, lru) =
      step_loop_ev(0, n, 0x123456789abcdef0, fnv_offset, 0, 0, 0, init)
    let final_cs = finish_checksum(lru.head, lru, cs)
    benchmark.str_to_bits(
      benchmark.int_to_str(hits)
      <> " "
      <> benchmark.int_to_str(misses)
      <> " "
      <> benchmark.int_to_str(evictions)
      <> " "
      <> benchmark.int_to_str(lru.size)
      <> " "
      <> benchmark.hex16(final_cs)
      <> "\n",
    )
  })
}
