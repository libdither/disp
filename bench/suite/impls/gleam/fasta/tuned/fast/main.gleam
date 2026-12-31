const im = 139968
const ia = 3877
const ic = 29573

const alu = <<"GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA":utf8>>

@external(erlang, "erlang", "binary_to_integer")
fn to_int(s: String) -> Int

@external(erlang, "erlang", "float")
fn to_float(x: Int) -> Float

@external(erlang, "erlang", "trunc")
fn ftrunc(x: Float) -> Int

@external(erlang, "erlang", "byte_size")
fn bsize(b: BitArray) -> Int

@external(erlang, "binary", "at")
fn bat(b: BitArray, i: Int) -> Int

@external(erlang, "binary", "part")
fn bpart(b: BitArray, pos: Int, len: Int) -> BitArray

@external(erlang, "binary", "copy")
fn bcopy(b: BitArray, n: Int) -> BitArray

@external(erlang, "erlang", "iolist_to_binary")
fn iolist_to_bits(xs: List(BitArray)) -> BitArray

@external(erlang, "lists", "reverse")
fn rev(xs: List(a)) -> List(a)

type Atom

@external(erlang, "erlang", "binary_to_atom")
fn atom(s: String) -> Atom

@external(erlang, "file", "write")
fn file_write(dev: Atom, xs: List(BitArray)) -> Atom

fn adjust_up(lim: Int, cum: Float, im_f: Float) -> Int {
  case lim < im && to_float(lim) /. im_f <. cum {
    True -> adjust_up(lim + 1, cum, im_f)
    False -> lim
  }
}

fn adjust_dn(lim: Int, cum: Float, im_f: Float) -> Int {
  case lim > 0 && to_float(lim - 1) /. im_f >=. cum {
    True -> adjust_dn(lim - 1, cum, im_f)
    False -> lim
  }
}

fn build_lut(tbl: List(#(Int, Float)), cum: Float, prev: Int, im_f: Float, acc: List(BitArray)) -> BitArray {
  case tbl {
    [] -> iolist_to_bits(rev(acc))
    [#(ch, p), ..rest] -> {
      let ncum = cum +. p
      let end = case rest {
        [] -> im
        _ -> {
          let l = adjust_dn(adjust_up(ftrunc(ncum *. im_f), ncum, im_f), ncum, im_f)
          case l > im { True -> im False -> l }
        }
      }
      case end > prev {
        True -> build_lut(rest, ncum, end, im_f, [bcopy(<<ch:8>>, end - prev), ..acc])
        False -> build_lut(rest, ncum, prev, im_f, acc)
      }
    }
  }
}

fn repeat(ext: BitArray, k: Int, pos: Int, rem: Int, acc: List(BitArray)) -> List(BitArray) {
  case rem >= 60 {
    True -> {
      let npos = pos + 60
      let npos = case npos >= k { True -> npos - k False -> npos }
      repeat(ext, k, npos, rem - 60, [<<"\n">>, bpart(ext, pos, 60), ..acc])
    }
    False ->
      case rem > 0 {
        True -> [<<"\n">>, bpart(ext, pos, rem), ..acc]
        False -> acc
      }
  }
}

fn line60(lut: BitArray, s0: Int, k: Int, acc: BitArray) -> #(BitArray, Int) {
  case k {
    0 -> #(<<acc:bits, 10:8>>, s0)
    _ -> {
      let s1 = { s0 * ia + ic } % im
      let s2 = { s1 * ia + ic } % im
      let s3 = { s2 * ia + ic } % im
      let s4 = { s3 * ia + ic } % im
      let s5 = { s4 * ia + ic } % im
      let s6 = { s5 * ia + ic } % im
      let b1 = bat(lut, s1)
      let b2 = bat(lut, s2)
      let b3 = bat(lut, s3)
      let b4 = bat(lut, s4)
      let b5 = bat(lut, s5)
      let b6 = bat(lut, s6)
      line60(lut, s6, k - 1, <<acc:bits, b1:8, b2:8, b3:8, b4:8, b5:8, b6:8>>)
    }
  }
}

fn line_rem(lut: BitArray, s0: Int, m: Int, acc: BitArray) -> #(BitArray, Int) {
  case m {
    0 -> #(<<acc:bits, 10:8>>, s0)
    _ -> {
      let s1 = { s0 * ia + ic } % im
      let b = bat(lut, s1)
      line_rem(lut, s1, m - 1, <<acc:bits, b:8>>)
    }
  }
}

fn rnd(lut: BitArray, rem: Int, s: Int, acc: List(BitArray)) -> #(List(BitArray), Int) {
  case rem >= 60 {
    True -> {
      let #(line, ns) = line60(lut, s, 10, <<>>)
      rnd(lut, rem - 60, ns, [line, ..acc])
    }
    False ->
      case rem > 0 {
        True -> {
          let #(line, ns) = line_rem(lut, s, rem, <<>>)
          #([line, ..acc], ns)
        }
        False -> #(acc, s)
      }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = case args { [a, ..] -> to_int(a) [] -> 1000 }
  let im_f = to_float(im)
  let iub = build_lut([
    #(97, 0.27), #(99, 0.12), #(103, 0.12), #(116, 0.27), #(66, 0.02),
    #(68, 0.02), #(72, 0.02), #(75, 0.02), #(77, 0.02), #(78, 0.02),
    #(82, 0.02), #(83, 0.02), #(86, 0.02), #(87, 0.02), #(89, 0.02),
  ], 0.0, 0, im_f, [])
  let hs = build_lut([
    #(97, 0.3029549426680), #(99, 0.1979883004921),
    #(103, 0.1975473066391), #(116, 0.3015094502008),
  ], 0.0, 0, im_f, [])
  let k = bsize(alu)
  let head = bpart(alu, 0, 60)
  let ext = <<alu:bits, head:bits>>
  let a1 = repeat(ext, k, 0, 2 * n, [<<">ONE Homo sapiens alu\n":utf8>>])
  let #(a2, s) = rnd(iub, 3 * n, 42, [<<">TWO IUB ambiguity codes\n":utf8>>, ..a1])
  let #(a3, _) = rnd(hs, 5 * n, s, [<<">THREE Homo sapiens frequency\n":utf8>>, ..a2])
  let _ = file_write(atom("standard_io"), rev(a3))
  Nil
}
