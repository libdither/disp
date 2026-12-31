import benchmark

const im = 139968
const ia = 3877
const ic = 29573

const alu = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

@external(erlang, "binary", "copy")
fn bin_copy(b: BitArray, n: Int) -> BitArray

fn adjust_up(lim: Int, cum: Float, im_f: Float) -> Int {
  case lim < im && benchmark.int_to_float(lim) /. im_f <. cum {
    True -> adjust_up(lim + 1, cum, im_f)
    False -> lim
  }
}

fn adjust_dn(lim: Int, cum: Float, im_f: Float) -> Int {
  case lim > 0 && benchmark.int_to_float(lim - 1) /. im_f >=. cum {
    True -> adjust_dn(lim - 1, cum, im_f)
    False -> lim
  }
}

fn build_lut_loop(
  table: List(#(Int, Float)),
  cum: Float,
  prev: Int,
  im_f: Float,
  acc: List(BitArray),
) -> BitArray {
  case table {
    [] -> benchmark.iolist_to_bits(benchmark.reverse(acc))
    [#(ch, p), ..rest] -> {
      let ncum = cum +. p
      let end = case rest {
        [] -> im
        _ -> {
          let l0 = benchmark.float_trunc(ncum *. im_f)
          let l1 = adjust_up(l0, ncum, im_f)
          let l2 = adjust_dn(l1, ncum, im_f)
          case l2 > im {
            True -> im
            False -> l2
          }
        }
      }
      case end > prev {
        True -> build_lut_loop(rest, ncum, end, im_f, [bin_copy(<<ch:8>>, end - prev), ..acc])
        False -> build_lut_loop(rest, ncum, prev, im_f, acc)
      }
    }
  }
}

fn build_lut(table: List(#(Int, Float))) -> BitArray {
  build_lut_loop(table, 0.0, 0, benchmark.int_to_float(im), [])
}

fn repeat_fasta(ext: BitArray, k: Int, pos: Int, rem: Int, acc: List(BitArray)) -> List(BitArray) {
  case rem <= 0 {
    True -> acc
    False -> {
      let m = case rem >= 60 {
        True -> 60
        False -> rem
      }
      let chunk = benchmark.bit_part(ext, pos, m)
      repeat_fasta(ext, k, { pos + m } % k, rem - m, [<<"\n">>, chunk, ..acc])
    }
  }
}

fn random_line(lut: BitArray, m: Int, seed: Int, acc: BitArray) -> #(BitArray, Int) {
  case m <= 0 {
    True -> #(<<acc:bits, 10:8>>, seed)
    False -> {
      let ns = { seed * ia + ic } % im
      let b = benchmark.byte_at(lut, ns)
      random_line(lut, m - 1, ns, <<acc:bits, b:8>>)
    }
  }
}

fn random_fasta(
  lut: BitArray,
  rem: Int,
  seed: Int,
  acc: List(BitArray),
) -> #(List(BitArray), Int) {
  case rem <= 0 {
    True -> #(acc, seed)
    False -> {
      let m = case rem >= 60 {
        True -> 60
        False -> rem
      }
      let #(line, ns) = random_line(lut, m, seed, <<>>)
      random_fasta(lut, rem - m, ns, [line, ..acc])
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = benchmark.arg_int(args, 1000)
  let iub_lut =
    build_lut([
      #(97, 0.27), #(99, 0.12), #(103, 0.12), #(116, 0.27),
      #(66, 0.02), #(68, 0.02), #(72, 0.02), #(75, 0.02),
      #(77, 0.02), #(78, 0.02), #(82, 0.02), #(83, 0.02),
      #(86, 0.02), #(87, 0.02), #(89, 0.02),
    ])
  let hs_lut =
    build_lut([
      #(97, 0.3029549426680),
      #(99, 0.1979883004921),
      #(103, 0.1975473066391),
      #(116, 0.3015094502008),
    ])
  let alu_bits = benchmark.str_to_bits(alu)
  let k = benchmark.bit_size_bytes(alu_bits)
  let alu_head = benchmark.bit_part(alu_bits, 0, 60)
  let ext = <<alu_bits:bits, alu_head:bits>>

  benchmark.run(fn() {
    let acc1 = [benchmark.str_to_bits(">ONE Homo sapiens alu\n")]
    let acc2 = repeat_fasta(ext, k, 0, 2 * n, acc1)
    let acc3 = [benchmark.str_to_bits(">TWO IUB ambiguity codes\n"), ..acc2]
    let #(acc4, seed) = random_fasta(iub_lut, 3 * n, 42, acc3)
    let acc5 = [benchmark.str_to_bits(">THREE Homo sapiens frequency\n"), ..acc4]
    let #(acc6, _) = random_fasta(hs_lut, 5 * n, seed, acc5)
    benchmark.iolist_to_bits(benchmark.reverse(acc6))
  })
}
