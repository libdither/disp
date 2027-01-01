@external(erlang, "erlang", "binary_to_integer")
fn to_int(s: String) -> Int

@external(erlang, "erlang", "float")
fn to_float(x: Int) -> Float

@external(erlang, "erlang", "byte_size")
fn bsize(b: BitArray) -> Int

@external(erlang, "binary", "part")
fn bpart(b: BitArray, pos: Int, len: Int) -> BitArray

@external(erlang, "lists", "reverse")
fn rev(xs: List(a)) -> List(a)

@external(erlang, "io", "put_chars")
fn put(xs: List(BitArray)) -> Nil

const alu = <<"GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA":utf8>>

fn pick(tbl: List(#(Int, Float)), r: Float) -> Int {
  case tbl {
    [#(c, p), ..rest] ->
      case r <. p {
        True -> c
        False -> pick(rest, r)
      }
    [] -> 0
  }
}

fn cum(tbl: List(#(Int, Float)), s: Float) -> List(#(Int, Float)) {
  case tbl {
    [] -> []
    [#(c, p), ..rest] -> [#(c, s +. p), ..cum(rest, s +. p)]
  }
}

fn repeat(ext: BitArray, k: Int, pos: Int, rem: Int, acc: List(BitArray)) -> List(BitArray) {
  case rem <= 0 {
    True -> acc
    False -> {
      let m = case rem >= 60 { True -> 60 False -> rem }
      repeat(ext, k, { pos + m } % k, rem - m, [<<"\n">>, bpart(ext, pos, m), ..acc])
    }
  }
}

fn rnd_line(tbl: List(#(Int, Float)), m: Int, s: Int, acc: BitArray) -> #(BitArray, Int) {
  case m <= 0 {
    True -> #(<<acc:bits, 10:8>>, s)
    False -> {
      let ns = { s * 3877 + 29573 } % 139968
      let c = pick(tbl, to_float(ns) /. 139968.0)
      rnd_line(tbl, m - 1, ns, <<acc:bits, c:8>>)
    }
  }
}

fn rnd(tbl: List(#(Int, Float)), rem: Int, s: Int, acc: List(BitArray)) -> #(List(BitArray), Int) {
  case rem <= 0 {
    True -> #(acc, s)
    False -> {
      let m = case rem >= 60 { True -> 60 False -> rem }
      let #(line, ns) = rnd_line(tbl, m, s, <<>>)
      rnd(tbl, rem - m, ns, [line, ..acc])
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = case args { [a, ..] -> to_int(a) [] -> 1000 }
  let iub = cum([
    #(97, 0.27), #(99, 0.12), #(103, 0.12), #(116, 0.27), #(66, 0.02),
    #(68, 0.02), #(72, 0.02), #(75, 0.02), #(77, 0.02), #(78, 0.02),
    #(82, 0.02), #(83, 0.02), #(86, 0.02), #(87, 0.02), #(89, 0.02),
  ], 0.0)
  let hs = cum([#(97, 0.302954942668), #(99, 0.1979883004921), #(103, 0.1975473066391), #(116, 0.3015094502008)], 0.0)
  let ext = <<alu:bits, alu:bits>>
  let a1 = repeat(ext, bsize(alu), 0, 2 * n, [<<">ONE Homo sapiens alu\n":utf8>>])
  let #(a2, s) = rnd(iub, 3 * n, 42, [<<">TWO IUB ambiguity codes\n":utf8>>, ..a1])
  let #(a3, _) = rnd(hs, 5 * n, s, [<<">THREE Homo sapiens frequency\n":utf8>>, ..a2])
  put(rev(a3))
}
