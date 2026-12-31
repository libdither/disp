import benchmark

type IntTuple

type IntMap

@external(erlang, "erlang", "make_tuple")
fn make_tuple(size: Int, val: Int) -> IntTuple

@external(erlang, "erlang", "element")
fn elem(idx1: Int, t: IntTuple) -> Int

@external(erlang, "erlang", "setelement")
fn set_elem(idx1: Int, t: IntTuple, val: Int) -> IntTuple

@external(erlang, "maps", "new")
fn map_new() -> IntMap

@external(erlang, "maps", "get")
fn map_get(k: Int, m: IntMap, default: Int) -> Int

@external(erlang, "maps", "put")
fn map_put(k: Int, v: Int, m: IntMap) -> IntMap

fn find_byte(buf: BitArray, len: Int, pos: Int, target: Int) -> Int {
  case pos >= len {
    True -> -1
    False ->
      case benchmark.byte_at(buf, pos) == target {
        True -> pos
        False -> find_byte(buf, len, pos + 1, target)
      }
  }
}

fn strip_loop(data: BitArray, len: Int, pos: Int, seg_start: Int, acc: List(BitArray)) -> BitArray {
  case pos >= len {
    True -> {
      let acc2 = case pos > seg_start {
        True -> [benchmark.bit_part(data, seg_start, pos - seg_start), ..acc]
        False -> acc
      }
      benchmark.iolist_to_bits(benchmark.reverse(acc2))
    }
    False ->
      case benchmark.byte_at(data, pos) {
        62 -> {
          let nl = find_byte(data, len, pos, 10)
          case nl >= 0 {
            True -> {
              let acc2 = case pos > seg_start {
                True -> [benchmark.bit_part(data, seg_start, pos - seg_start), ..acc]
                False -> acc
              }
              strip_loop(data, len, nl + 1, nl + 1, acc2)
            }
            False -> strip_loop(data, len, pos + 1, seg_start, acc)
          }
        }
        10 -> {
          let acc2 = case pos > seg_start {
            True -> [benchmark.bit_part(data, seg_start, pos - seg_start), ..acc]
            False -> acc
          }
          strip_loop(data, len, pos + 1, pos + 1, acc2)
        }
        _ -> strip_loop(data, len, pos + 1, seg_start, acc)
      }
  }
}

fn base_code(b: Int) -> Int {
  case b {
    65 | 97 -> 0
    67 | 99 -> 1
    71 | 103 -> 2
    84 | 116 -> 3
    _ -> -1
  }
}

fn add_mutations(key: Int, p: Int, d: Int, fwd: Bool, m: IntMap) -> IntMap {
  case p >= 8 {
    True -> m
    False ->
      case d > 3 {
        True -> add_mutations(key, p + 1, 1, fwd, m)
        False -> {
          let shift = 2 * { 7 - p }
          let pat = case fwd {
            True -> p + 1
            False -> 8 - p
          }
          let nm = map_put(benchmark.bxor(key, benchmark.bsl(d, shift)), pat, m)
          add_mutations(key, p, d + 1, fwd, nm)
        }
      }
  }
}

fn word_key(word: BitArray, i: Int, acc: Int) -> Int {
  case i >= 8 {
    True -> acc
    False -> word_key(word, i + 1, benchmark.bor(benchmark.bsl(acc, 2), base_code(benchmark.byte_at(word, i))))
  }
}

fn build_variant_table() -> IntMap {
  let k1 = word_key(<<"AGGGTAAA">>, 0, 0)
  let k2 = word_key(<<"TTTACCCT">>, 0, 0)
  let m0 = map_put(k1, 0, map_new())
  let m1 = add_mutations(k1, 0, 1, True, m0)
  let m2 = map_put(k2, 0, m1)
  add_mutations(k2, 0, 1, False, m2)
}

fn count_variants_loop(
  seq: BitArray,
  i: Int,
  n: Int,
  win: Int,
  valid: Int,
  table: IntMap,
  counts: IntTuple,
  stops: IntTuple,
) -> IntTuple {
  case i >= n {
    True -> counts
    False -> {
      let c = base_code(benchmark.byte_at(seq, i))
      case c < 0 {
        True -> count_variants_loop(seq, i + 1, n, 0, 0, table, counts, stops)
        False -> {
          let nw = benchmark.band(benchmark.bor(benchmark.bsl(win, 2), c), 65535)
          let nv = valid + 1
          case nv >= 8 {
            False -> count_variants_loop(seq, i + 1, n, nw, nv, table, counts, stops)
            True -> {
              let p = map_get(nw, table, -1)
              case p >= 0 && i - 7 >= elem(p + 1, stops) {
                True -> {
                  let c2 = set_elem(p + 1, counts, elem(p + 1, counts) + 1)
                  let s2 = set_elem(p + 1, stops, i + 1)
                  count_variants_loop(seq, i + 1, n, nw, nv, table, c2, s2)
                }
                False -> count_variants_loop(seq, i + 1, n, nw, nv, table, counts, stops)
              }
            }
          }
        }
      }
    }
  }
}

fn sub1(src: BitArray, i: Int, len: Int, out: BitArray) -> BitArray {
  case i >= len {
    True -> out
    False -> {
      let b0 = benchmark.byte_at(src, i)
      case b0 == 116 && i + 4 <= len && benchmark.byte_at(src, i + 1) == 72 && benchmark.byte_at(src, i + 2) == 97 {
        True ->
          case benchmark.byte_at(src, i + 3) {
            78 | 116 -> sub1(src, i + 4, len, <<out:bits, "<4>">>)
            _ -> sub1(src, i + 1, len, <<out:bits, b0:8>>)
          }
        False -> sub1(src, i + 1, len, <<out:bits, b0:8>>)
      }
    }
  }
}

fn sub2(src: BitArray, i: Int, len: Int, out: BitArray) -> BitArray {
  case i >= len {
    True -> out
    False -> {
      let b0 = benchmark.byte_at(src, i)
      let hit = case i + 3 <= len {
        False -> False
        True ->
          case b0 {
            97 -> benchmark.byte_at(src, i + 1) == 78 && benchmark.byte_at(src, i + 2) == 68
            99 -> benchmark.byte_at(src, i + 1) == 97 && benchmark.byte_at(src, i + 2) == 78
            72 -> {
              let b2 = benchmark.byte_at(src, i + 2)
              benchmark.byte_at(src, i + 1) == 97 && { b2 == 68 || b2 == 83 }
            }
            87 -> benchmark.byte_at(src, i + 1) == 97 && benchmark.byte_at(src, i + 2) == 83
            _ -> False
          }
      }
      case hit {
        True -> sub2(src, i + 3, len, <<out:bits, "<3>">>)
        False -> sub2(src, i + 1, len, <<out:bits, b0:8>>)
      }
    }
  }
}

fn sub3(src: BitArray, i: Int, len: Int, out: BitArray) -> BitArray {
  case i >= len {
    True -> out
    False -> {
      let b0 = benchmark.byte_at(src, i)
      let hit = case i + 2 <= len {
        False -> False
        True ->
          case b0 {
            97 -> {
              let b1 = benchmark.byte_at(src, i + 1)
              b1 == 78 || b1 == 83 || b1 == 116
            }
            66 -> benchmark.byte_at(src, i + 1) == 89
            _ -> False
          }
      }
      case hit {
        True -> sub3(src, i + 2, len, <<out:bits, "<2>">>)
        False -> sub3(src, i + 1, len, <<out:bits, b0:8>>)
      }
    }
  }
}

fn sub4(src: BitArray, i: Int, len: Int, out: BitArray) -> BitArray {
  case i >= len {
    True -> out
    False -> {
      let b0 = benchmark.byte_at(src, i)
      case b0 == 60 {
        True -> {
          let j = find_byte(src, len, i + 1, 62)
          case j >= 0 {
            True -> sub4(src, j + 1, len, <<out:bits, 124:8>>)
            False -> {
              let rem = benchmark.bit_part(src, i, len - i)
              <<out:bits, rem:bits>>
            }
          }
        }
        False -> sub4(src, i + 1, len, <<out:bits, b0:8>>)
      }
    }
  }
}

fn sub5(src: BitArray, i: Int, len: Int, out: BitArray) -> BitArray {
  case i >= len {
    True -> out
    False -> {
      let b0 = benchmark.byte_at(src, i)
      case b0 == 124 && i + 1 < len && benchmark.byte_at(src, i + 1) != 124 {
        True -> {
          let j = find_byte(src, len, i + 2, 124)
          case j >= 0 {
            True -> sub5(src, j + 1, len, <<out:bits, 45:8>>)
            False -> {
              let rem = benchmark.bit_part(src, i, len - i)
              <<out:bits, rem:bits>>
            }
          }
        }
        False -> sub5(src, i + 1, len, <<out:bits, b0:8>>)
      }
    }
  }
}

fn format_counts(pats: List(String), idx: Int, counts: IntTuple, acc: List(BitArray)) -> List(BitArray) {
  case pats {
    [] -> acc
    [p, ..rest] -> {
      let line = benchmark.str_to_bits(p <> " " <> benchmark.int_to_str(elem(idx, counts)) <> "\n")
      format_counts(rest, idx + 1, counts, [line, ..acc])
    }
  }
}

pub fn main(_args: List(String)) -> Nil {
  let data = benchmark.read_stdin()
  let ilen = benchmark.bit_size_bytes(data)
  let table = build_variant_table()
  let patterns = [
    "agggtaaa|tttaccct",
    "[cgt]gggtaaa|tttaccc[acg]",
    "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct",
    "agg[act]taaa|ttta[agt]cct",
    "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct",
    "agggta[cgt]a|t[acg]taccct",
    "agggtaa[cgt]|[acg]ttaccct",
  ]
  benchmark.run(fn() {
    let seq = strip_loop(data, ilen, 0, 0, [])
    let clen = benchmark.bit_size_bytes(seq)
    let counts =
      count_variants_loop(seq, 0, clen, 0, 0, table, make_tuple(9, 0), make_tuple(9, 0))
    let b1 = sub1(seq, 0, clen, <<>>)
    let b2 = sub2(b1, 0, benchmark.bit_size_bytes(b1), <<>>)
    let b3 = sub3(b2, 0, benchmark.bit_size_bytes(b2), <<>>)
    let b4 = sub4(b3, 0, benchmark.bit_size_bytes(b3), <<>>)
    let b5 = sub5(b4, 0, benchmark.bit_size_bytes(b4), <<>>)
    let flen = benchmark.bit_size_bytes(b5)
    let acc = format_counts(patterns, 1, counts, [])
    let tail =
      benchmark.str_to_bits(
        "\n"
        <> benchmark.int_to_str(ilen)
        <> "\n"
        <> benchmark.int_to_str(clen)
        <> "\n"
        <> benchmark.int_to_str(flen)
        <> "\n",
      )
    benchmark.iolist_to_bits(benchmark.reverse([tail, ..acc]))
  })
}
