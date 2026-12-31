import benchmark

fn pad_spaces(line: BitArray, count: Int) -> BitArray {
  case count <= 0 {
    True -> line
    False -> pad_spaces(<<line:bits, 32:8>>, count - 1)
  }
}

fn spigot(
  n: Int,
  k: Int,
  i: Int,
  col: Int,
  acc: Int,
  den: Int,
  num: Int,
  line: BitArray,
  out: List(BitArray),
) -> List(BitArray) {
  case i >= n {
    True ->
      case col > 0 {
        True -> {
          let padded = pad_spaces(line, 10 - col)
          let suffix = benchmark.str_to_bits("\t:" <> benchmark.int_to_str(n) <> "\n")
          [<<padded:bits, suffix:bits>>, ..out]
        }
        False -> out
      }
    False -> {
      let nk = k + 1
      let k2 = 2 * nk + 1
      let nacc = { acc + benchmark.bsl(num, 1) } * k2
      let nden = den * k2
      let nnum = num * nk
      case nacc < nnum {
        True -> spigot(n, nk, i, col, nacc, nden, nnum, line, out)
        False -> {
          let t3 = 3 * nnum + nacc
          let d3 = t3 / nden
          let d4 = { t3 + nnum } / nden
          case d3 != d4 {
            True -> spigot(n, nk, i, col, nacc, nden, nnum, line, out)
            False -> {
              let ni = i + 1
              let ncol = col + 1
              let ch = 48 + d3
              let nline = <<line:bits, ch:8>>
              let nacc2 = { nacc - nden * d3 } * 10
              let nnum2 = nnum * 10
              case ncol == 10 {
                True -> {
                  let suffix = benchmark.str_to_bits("\t:" <> benchmark.int_to_str(ni) <> "\n")
                  spigot(n, nk, ni, 0, nacc2, nden, nnum2, <<>>, [<<nline:bits, suffix:bits>>, ..out])
                }
                False -> spigot(n, nk, ni, ncol, nacc2, nden, nnum2, nline, out)
              }
            }
          }
        }
      }
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = benchmark.arg_int(args, 30)
  benchmark.run(fn() {
    benchmark.iolist_to_bits(benchmark.reverse(spigot(n, 0, 0, 0, 0, 1, 1, <<>>, [])))
  })
}
