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

fn scan_line_end(data: BitArray, len: Int, pos: Int) -> Int {
  case pos >= len {
    True -> pos
    False ->
      case benchmark.byte_at(data, pos) {
        10 | 13 -> pos
        _ -> scan_line_end(data, len, pos + 1)
      }
  }
}

fn next_line_start(data: BitArray, len: Int, pos: Int) -> Int {
  case pos >= len {
    True -> pos
    False ->
      case benchmark.byte_at(data, pos) == 13 && pos + 1 < len && benchmark.byte_at(data, pos + 1) == 10 {
        True -> pos + 2
        False -> pos + 1
      }
  }
}

fn is_three_header(data: BitArray, lstart: Int, lend: Int) -> Bool {
  lend - lstart >= 6
  && benchmark.byte_at(data, lstart + 1) == 84
  && benchmark.byte_at(data, lstart + 2) == 72
  && benchmark.byte_at(data, lstart + 3) == 82
  && benchmark.byte_at(data, lstart + 4) == 69
  && benchmark.byte_at(data, lstart + 5) == 69
}

fn encode_line(data: BitArray, i: Int, lend: Int, acc: BitArray) -> BitArray {
  case i >= lend {
    True -> acc
    False ->
      case benchmark.byte_at(data, i) {
        65 | 97 -> encode_line(data, i + 1, lend, <<acc:bits, 0:8>>)
        67 | 99 -> encode_line(data, i + 1, lend, <<acc:bits, 1:8>>)
        71 | 103 -> encode_line(data, i + 1, lend, <<acc:bits, 2:8>>)
        84 | 116 -> encode_line(data, i + 1, lend, <<acc:bits, 3:8>>)
        _ -> encode_line(data, i + 1, lend, acc)
      }
  }
}

fn extract_three_loop(
  data: BitArray,
  len: Int,
  pos: Int,
  collecting: Bool,
  acc: List(BitArray),
) -> BitArray {
  case pos >= len {
    True -> benchmark.iolist_to_bits(benchmark.reverse(acc))
    False -> {
      let lend = scan_line_end(data, len, pos)
      let npos = next_line_start(data, len, lend)
      case pos < lend && benchmark.byte_at(data, pos) == 62 {
        True ->
          case collecting {
            True -> benchmark.iolist_to_bits(benchmark.reverse(acc))
            False -> extract_three_loop(data, len, npos, is_three_header(data, pos, lend), acc)
          }
        False ->
          case collecting {
            True ->
              extract_three_loop(data, len, npos, True, [encode_line(data, pos, lend, <<>>), ..acc])
            False -> extract_three_loop(data, len, npos, False, acc)
          }
      }
    }
  }
}

fn count_12(
  seq: BitArray,
  i: Int,
  n: Int,
  prev: Int,
  c1: IntTuple,
  c2: IntTuple,
) -> #(IntTuple, IntTuple) {
  case i >= n {
    True -> #(c1, c2)
    False -> {
      let b = benchmark.byte_at(seq, i)
      let c1b = set_elem(b + 1, c1, elem(b + 1, c1) + 1)
      let c2b = case i > 0 {
        True -> {
          let k = benchmark.bor(benchmark.bsl(prev, 2), b) + 1
          set_elem(k, c2, elem(k, c2) + 1)
        }
        False -> c2
      }
      count_12(seq, i + 1, n, b, c1b, c2b)
    }
  }
}

fn fmt_pct_half_up(cnt: Int, total: Int) -> String {
  let den = case total > 0 {
    True -> total
    False -> 1
  }
  let val = { 200000 * cnt + den } / { 2 * den }
  benchmark.int_to_str(val / 1000) <> "." <> benchmark.pad_zero(benchmark.int_to_str(val % 1000), 3)
}

@external(erlang, "erlang", "<")
fn str_lt(a: String, b: String) -> Bool

fn insert_sorted(item: #(String, Int), xs: List(#(String, Int))) -> List(#(String, Int)) {
  case xs {
    [] -> [item]
    [h, ..t] -> {
      let #(ka, va) = item
      let #(kb, vb) = h
      let before = case va != vb {
        True -> va > vb
        False -> str_lt(ka, kb)
      }
      case before {
        True -> [item, h, ..t]
        False -> [h, ..insert_sorted(item, t)]
      }
    }
  }
}

fn sort_entries(xs: List(#(String, Int)), acc: List(#(String, Int))) -> List(#(String, Int)) {
  case xs {
    [] -> acc
    [h, ..t] -> sort_entries(t, insert_sorted(h, acc))
  }
}

fn base_str(i: Int) -> String {
  case i {
    0 -> "A"
    1 -> "C"
    2 -> "G"
    _ -> "T"
  }
}

fn build_e2(a: Int, b: Int, c2: IntTuple, acc: List(#(String, Int))) -> List(#(String, Int)) {
  case a >= 4 {
    True -> acc
    False ->
      case b >= 4 {
        True -> build_e2(a + 1, 0, c2, acc)
        False -> {
          let k = base_str(a) <> base_str(b)
          let cnt = elem(a * 4 + b + 1, c2)
          build_e2(a, b + 1, c2, [#(k, cnt), ..acc])
        }
      }
  }
}

fn format_entries(xs: List(#(String, Int)), total: Int, acc: List(BitArray)) -> List(BitArray) {
  case xs {
    [] -> acc
    [#(k, cnt), ..t] -> {
      let line = benchmark.str_to_bits(k <> " " <> fmt_pct_half_up(cnt, total) <> "\n")
      format_entries(t, total, [line, ..acc])
    }
  }
}

fn init_win(seq: BitArray, i: Int, limit: Int, win: Int) -> Int {
  case i >= limit {
    True -> win
    False -> init_win(seq, i + 1, limit, benchmark.bor(benchmark.bsl(win, 2), benchmark.byte_at(seq, i)))
  }
}

fn fill_kmer_map(
  seq: BitArray,
  i: Int,
  n: Int,
  mask: Int,
  win: Int,
  m: IntMap,
) -> IntMap {
  case i >= n {
    True -> m
    False -> {
      let nw = benchmark.band(benchmark.bor(benchmark.bsl(win, 2), benchmark.byte_at(seq, i)), mask)
      let nm = map_put(nw, map_get(nw, m, 0) + 1, m)
      fill_kmer_map(seq, i + 1, n, mask, nw, nm)
    }
  }
}

fn encode_query(q: BitArray, i: Int, len: Int, acc: Int) -> Int {
  case i >= len {
    True -> acc
    False -> {
      let code = case benchmark.byte_at(q, i) {
        65 -> 0
        67 -> 1
        71 -> 2
        _ -> 3
      }
      encode_query(q, i + 1, len, benchmark.bor(benchmark.bsl(acc, 2), code))
    }
  }
}

fn count_kmer(seq: BitArray, n: Int, q: String) -> Int {
  let qb = benchmark.str_to_bits(q)
  let k = benchmark.bit_size_bytes(qb)
  case n < k {
    True -> 0
    False -> {
      let mask = benchmark.bsl(1, 2 * k) - 1
      let w0 = init_win(seq, 0, k - 1, 0)
      let m = fill_kmer_map(seq, k - 1, n, mask, w0, map_new())
      let qkey = encode_query(qb, 0, k, 0)
      map_get(qkey, m, 0)
    }
  }
}

fn format_queries(qs: List(String), seq: BitArray, n: Int, acc: List(BitArray)) -> List(BitArray) {
  case qs {
    [] -> acc
    [q, ..rest] -> {
      let c = count_kmer(seq, n, q)
      let line = benchmark.str_to_bits(benchmark.int_to_str(c) <> "\t" <> q <> "\n")
      format_queries(rest, seq, n, [line, ..acc])
    }
  }
}

pub fn main(_args: List(String)) -> Nil {
  let data = benchmark.read_stdin()
  let dlen = benchmark.bit_size_bytes(data)
  benchmark.run(fn() {
    let seq = extract_three_loop(data, dlen, 0, False, [])
    let n = benchmark.bit_size_bytes(seq)
    let #(c1, c2) = count_12(seq, 0, n, 0, make_tuple(4, 0), make_tuple(16, 0))
    let e1 =
      sort_entries(
        [
          #("A", elem(1, c1)),
          #("C", elem(2, c1)),
          #("G", elem(3, c1)),
          #("T", elem(4, c1)),
        ],
        [],
      )
    let e2 = sort_entries(build_e2(0, 0, c2, []), [])
    let den2 = case n > 1 {
      True -> n - 1
      False -> 1
    }
    let acc1 = format_entries(e1, n, [])
    let acc2 = [<<"\n">>, ..acc1]
    let acc3 = format_entries(e2, den2, acc2)
    let acc4 = [<<"\n">>, ..acc3]
    let acc5 =
      format_queries(["GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT"], seq, n, acc4)
    benchmark.iolist_to_bits(benchmark.reverse(acc5))
  })
}
