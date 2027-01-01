type IoChunk
type Pattern
type Atom

@external(erlang, "io", "get_chars")
fn get_chars(p: String, n: Int) -> IoChunk

@external(erlang, "erlang", "is_binary")
fn is_bin(x: IoChunk) -> Bool

@external(erlang, "erlang", "iolist_to_binary")
fn chunks_to_bits(xs: List(IoChunk)) -> BitArray

@external(erlang, "erlang", "iolist_to_binary")
fn join(xs: List(BitArray)) -> BitArray

@external(erlang, "lists", "reverse")
fn rev(xs: List(a)) -> List(a)

@external(erlang, "erlang", "byte_size")
fn bsize(b: BitArray) -> Int

@external(erlang, "binary", "at")
fn bat(b: BitArray, i: Int) -> Int

@external(erlang, "binary", "part")
fn bpart(b: BitArray, p: Int, l: Int) -> BitArray

@external(erlang, "binary", "compile_pattern")
fn compile_pat(ps: List(BitArray)) -> Pattern

@external(erlang, "binary", "matches")
fn bmatches(b: BitArray, p: Pattern) -> List(#(Int, Int))

@external(erlang, "erlang", "binary_to_atom")
fn atom(s: String) -> Atom

@external(erlang, "file", "write")
fn write(dev: Atom, xs: List(BitArray)) -> Atom

fn read_all(acc: List(IoChunk)) -> BitArray {
  let c = get_chars("", 65536)
  case is_bin(c) {
    True -> read_all([c, ..acc])
    False -> chunks_to_bits(rev(acc))
  }
}

fn comp(b: Int) -> Int {
  case b {
    65 | 97 -> 84
    66 | 98 -> 86
    67 | 99 -> 71
    68 | 100 -> 72
    71 | 103 -> 67
    72 | 104 -> 68
    75 | 107 -> 77
    77 | 109 -> 75
    78 | 110 -> 78
    82 | 114 -> 89
    83 | 115 -> 83
    84 | 116 | 85 | 117 -> 65
    86 | 118 -> 66
    87 | 119 -> 87
    89 | 121 -> 82
    _ -> b
  }
}

fn line(seq: BitArray, pos: Int, m: Int, acc: BitArray) -> BitArray {
  case m {
    0 -> <<acc:bits, 10:8>>
    _ -> {
      let c = comp(bat(seq, pos))
      line(seq, pos - 1, m - 1, <<acc:bits, c:8>>)
    }
  }
}

fn emit(seq: BitArray, pos: Int, out: List(BitArray)) -> List(BitArray) {
  case pos <= 0 {
    True -> out
    False -> {
      let m = case pos >= 60 { True -> 60 False -> pos }
      emit(seq, pos - m, [line(seq, pos - 1, m, <<>>), ..out])
    }
  }
}

fn flush(parts: List(BitArray), out: List(BitArray)) -> List(BitArray) {
  case parts {
    [] -> out
    _ -> {
      let seq = join(rev(parts))
      emit(seq, bsize(seq), out)
    }
  }
}

fn walk(data: BitArray, len: Int, pos: Int, ms: List(#(Int, Int)), parts: List(BitArray), out: List(BitArray)) -> List(BitArray) {
  case pos >= len {
    True -> rev(flush(parts, out))
    False -> {
      let #(ep, el, rest) = case ms {
        [#(p, l), ..t] -> #(p, l, t)
        [] -> #(len, 0, [])
      }
      let ll = ep - pos
      case ll > 0 && bat(data, pos) == 62 {
        True -> walk(data, len, ep + el, rest, [], [bpart(data, pos, ll + el), ..flush(parts, out)])
        False -> {
          let parts2 = case ll > 0 { True -> [bpart(data, pos, ll), ..parts] False -> parts }
          walk(data, len, ep + el, rest, parts2, out)
        }
      }
    }
  }
}

pub fn main(_args: List(String)) -> Nil {
  let data = read_all([])
  let cp = compile_pat([<<"\r\n">>, <<"\r">>, <<"\n">>])
  let _ = write(atom("standard_io"), walk(data, bsize(data), 0, bmatches(data, cp), [], []))
  Nil
}
