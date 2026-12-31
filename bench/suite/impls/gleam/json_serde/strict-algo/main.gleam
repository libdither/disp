import benchmark

const m64 = 0xffffffffffffffff
const fnv_offset = 0xcbf29ce484222325
const fnv_prime = 1099511628211

type JsonVal {
  JNull
  JBool(Bool)
  JInt(Int)
  JStr(BitArray)
  JArr(List(JsonVal))
  JObj(List(#(BitArray, JsonVal)))
}

fn build_items(i: Int, n: Int, acc: List(BitArray)) -> List(BitArray) {
  case i >= n {
    True -> acc
    False -> {
      let sep = case i > 0 {
        True -> ","
        False -> ""
      }
      let active = case i % 2 == 0 {
        True -> "true"
        False -> "false"
      }
      let score = { i * 37 + 11 } % 10000
      let opt = case i % 5 == 0 {
        True -> "null"
        False -> benchmark.int_to_str({ i * 17 + 3 } % 1000)
      }
      let is = benchmark.int_to_str(i)
      let item =
        sep
        <> "{\"id\":"
        <> is
        <> ",\"active\":"
        <> active
        <> ",\"name\":\"item_"
        <> is
        <> "\",\"tags\":["
        <> benchmark.int_to_str(i % 7)
        <> ","
        <> benchmark.int_to_str({ i + 1 } % 7)
        <> ","
        <> benchmark.int_to_str({ i + 2 } % 7)
        <> "],\"meta\":{\"score\":"
        <> benchmark.int_to_str(score)
        <> ",\"opt\":"
        <> opt
        <> "}}"
      build_items(i + 1, n, [benchmark.str_to_bits(item), ..acc])
    }
  }
}

fn build_json(n: Int) -> BitArray {
  let acc = build_items(0, n, [benchmark.str_to_bits("{\"items\":[")])
  let tail = benchmark.str_to_bits("],\"count\":" <> benchmark.int_to_str(n) <> "}")
  benchmark.iolist_to_bits(benchmark.reverse([tail, ..acc]))
}

fn skip_ws(buf: BitArray, len: Int, pos: Int) -> Int {
  case pos >= len {
    True -> pos
    False ->
      case benchmark.byte_at(buf, pos) {
        32 | 9 | 10 | 13 -> skip_ws(buf, len, pos + 1)
        _ -> pos
      }
  }
}

fn scan_string(buf: BitArray, len: Int, pos: Int) -> Int {
  case pos >= len {
    True -> panic as "unterminated string"
    False ->
      case benchmark.byte_at(buf, pos) {
        34 -> pos
        92 -> scan_string(buf, len, pos + 2)
        _ -> scan_string(buf, len, pos + 1)
      }
  }
}

fn parse_string(buf: BitArray, len: Int, pos: Int) -> #(BitArray, Int) {
  case benchmark.byte_at(buf, pos) == 34 {
    False -> panic as "expected quote"
    True -> {
      let start = pos + 1
      let end = scan_string(buf, len, start)
      #(benchmark.bit_part(buf, start, end - start), end + 1)
    }
  }
}

fn parse_digits(buf: BitArray, len: Int, pos: Int, acc: Int) -> #(Int, Int) {
  case pos >= len {
    True -> #(acc, pos)
    False -> {
      let b = benchmark.byte_at(buf, pos)
      case b >= 48 && b <= 57 {
        True -> parse_digits(buf, len, pos + 1, acc * 10 + b - 48)
        False -> #(acc, pos)
      }
    }
  }
}

fn parse_int(buf: BitArray, len: Int, pos: Int) -> #(Int, Int) {
  case benchmark.byte_at(buf, pos) == 45 {
    True -> {
      let #(v, np) = parse_digits(buf, len, pos + 1, 0)
      #(0 - v, np)
    }
    False -> parse_digits(buf, len, pos, 0)
  }
}

fn parse_arr_elems(
  buf: BitArray,
  len: Int,
  pos: Int,
  acc: List(JsonVal),
) -> #(List(JsonVal), Int) {
  let #(v, p1) = parse_val(buf, len, pos)
  let p2 = skip_ws(buf, len, p1)
  let acc2 = [v, ..acc]
  case benchmark.byte_at(buf, p2) {
    44 -> parse_arr_elems(buf, len, p2 + 1, acc2)
    93 -> #(benchmark.reverse(acc2), p2 + 1)
    _ -> panic as "expected , or ]"
  }
}

fn parse_obj_pairs(
  buf: BitArray,
  len: Int,
  pos: Int,
  acc: List(#(BitArray, JsonVal)),
) -> #(List(#(BitArray, JsonVal)), Int) {
  let p0 = skip_ws(buf, len, pos)
  let #(k, p1) = parse_string(buf, len, p0)
  let p2 = skip_ws(buf, len, p1)
  case benchmark.byte_at(buf, p2) == 58 {
    False -> panic as "expected :"
    True -> {
      let #(v, p3) = parse_val(buf, len, p2 + 1)
      let p4 = skip_ws(buf, len, p3)
      let acc2 = [#(k, v), ..acc]
      case benchmark.byte_at(buf, p4) {
        44 -> parse_obj_pairs(buf, len, p4 + 1, acc2)
        125 -> #(benchmark.reverse(acc2), p4 + 1)
        _ -> panic as "expected , or }"
      }
    }
  }
}

fn parse_val(buf: BitArray, len: Int, pos: Int) -> #(JsonVal, Int) {
  let p = skip_ws(buf, len, pos)
  case benchmark.byte_at(buf, p) {
    123 -> {
      let p1 = skip_ws(buf, len, p + 1)
      case benchmark.byte_at(buf, p1) == 125 {
        True -> #(JObj([]), p1 + 1)
        False -> {
          let #(pairs, p2) = parse_obj_pairs(buf, len, p1, [])
          #(JObj(pairs), p2)
        }
      }
    }
    91 -> {
      let p1 = skip_ws(buf, len, p + 1)
      case benchmark.byte_at(buf, p1) == 93 {
        True -> #(JArr([]), p1 + 1)
        False -> {
          let #(elems, p2) = parse_arr_elems(buf, len, p1, [])
          #(JArr(elems), p2)
        }
      }
    }
    34 -> {
      let #(s, p1) = parse_string(buf, len, p)
      #(JStr(s), p1)
    }
    116 -> #(JBool(True), p + 4)
    102 -> #(JBool(False), p + 5)
    110 -> #(JNull, p + 4)
    _ -> {
      let #(v, p1) = parse_int(buf, len, p)
      #(JInt(v), p1)
    }
  }
}

fn walk_list(xs: List(JsonVal), cnt: Int, isum: Int) -> #(Int, Int) {
  case xs {
    [] -> #(cnt, isum)
    [x, ..rest] -> {
      let #(c, s) = walk(x)
      walk_list(rest, cnt + c, benchmark.band(isum + s, m64))
    }
  }
}

fn walk_obj(xs: List(#(BitArray, JsonVal)), cnt: Int, isum: Int) -> #(Int, Int) {
  case xs {
    [] -> #(cnt, isum)
    [#(_, v), ..rest] -> {
      let #(c, s) = walk(v)
      walk_obj(rest, cnt + c, benchmark.band(isum + s, m64))
    }
  }
}

fn walk(node: JsonVal) -> #(Int, Int) {
  case node {
    JNull -> #(1, 0)
    JBool(_) -> #(1, 0)
    JStr(_) -> #(1, 0)
    JInt(v) -> #(1, benchmark.band(v, m64))
    JArr(xs) -> walk_list(xs, 1, 0)
    JObj(xs) -> walk_obj(xs, 1, 0)
  }
}

fn ser_arr(xs: List(JsonVal), first: Bool, acc: List(BitArray)) -> List(BitArray) {
  case xs {
    [] -> [<<"]">>, ..acc]
    [x, ..rest] -> {
      let acc1 = case first {
        True -> acc
        False -> [<<",">>, ..acc]
      }
      ser_arr(rest, False, serialize(x, acc1))
    }
  }
}

fn ser_obj(xs: List(#(BitArray, JsonVal)), first: Bool, acc: List(BitArray)) -> List(BitArray) {
  case xs {
    [] -> [<<"}">>, ..acc]
    [#(k, v), ..rest] -> {
      let acc1 = case first {
        True -> acc
        False -> [<<",">>, ..acc]
      }
      let acc2 = [<<"\":">>, k, <<"\"">>, ..acc1]
      ser_obj(rest, False, serialize(v, acc2))
    }
  }
}

fn serialize(node: JsonVal, acc: List(BitArray)) -> List(BitArray) {
  case node {
    JNull -> [<<"null">>, ..acc]
    JBool(True) -> [<<"true">>, ..acc]
    JBool(False) -> [<<"false">>, ..acc]
    JInt(v) -> [benchmark.str_to_bits(benchmark.int_to_str(v)), ..acc]
    JStr(s) -> [<<"\"">>, s, <<"\"">>, ..acc]
    JArr(xs) -> ser_arr(xs, True, [<<"[">>, ..acc])
    JObj(xs) -> ser_obj(xs, True, [<<"{">>, ..acc])
  }
}

fn fnv1a_loop(buf: BitArray, i: Int, len: Int, h: Int) -> Int {
  case i >= len {
    True -> h
    False -> {
      let b = benchmark.byte_at(buf, i)
      let nh = benchmark.band(benchmark.bxor(h, b) * fnv_prime, m64)
      fnv1a_loop(buf, i + 1, len, nh)
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = benchmark.arg_int(args, 50)
  benchmark.run(fn() {
    let s1 = build_json(n)
    let len1 = benchmark.bit_size_bytes(s1)
    let #(ast, _) = parse_val(s1, len1, 0)
    let #(node_count, int_sum) = walk(ast)
    let s2 = benchmark.iolist_to_bits(benchmark.reverse(serialize(ast, [])))
    case s1 == s2 {
      False -> panic as "roundtrip mismatch"
      True -> {
        let len2 = benchmark.bit_size_bytes(s2)
        let h = fnv1a_loop(s2, 0, len2, fnv_offset)
        benchmark.str_to_bits(
          benchmark.int_to_str(len2)
          <> " "
          <> benchmark.int_to_str(node_count)
          <> " "
          <> benchmark.int_to_str(int_sum)
          <> " "
          <> benchmark.hex16(h)
          <> "\n",
        )
      }
    }
  })
}
