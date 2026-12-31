import benchmark

fn pixel(iter: Int, cr: Float, ci: Float, zr: Float, zi: Float) -> Int {
  case iter >= 50 {
    True -> 1
    False -> {
      let tr = zr *. zr
      let ti = zi *. zi
      case tr +. ti >. 4.0 {
        True -> 0
        False -> pixel(iter + 1, cr, ci, tr -. ti +. cr, { zr +. zr } *. zi +. ci)
      }
    }
  }
}

fn row_loop(
  x: Int,
  n: Int,
  inv_n: Float,
  ci: Float,
  bit_acc: Int,
  bit_num: Int,
  row: BitArray,
) -> BitArray {
  case x >= n {
    True ->
      case bit_num > 0 {
        True -> {
          let padded = benchmark.bsl(bit_acc, 8 - bit_num)
          <<row:bits, padded:8>>
        }
        False -> row
      }
    False -> {
      let cr = benchmark.int_to_float(x) *. inv_n -. 1.5
      let bit = pixel(0, cr, ci, cr, ci)
      let acc2 = benchmark.bor(benchmark.bsl(bit_acc, 1), bit)
      let num2 = bit_num + 1
      case num2 == 8 {
        True -> row_loop(x + 1, n, inv_n, ci, 0, 0, <<row:bits, acc2:8>>)
        False -> row_loop(x + 1, n, inv_n, ci, acc2, num2, row)
      }
    }
  }
}

fn rows_loop(y: Int, n: Int, inv_n: Float, acc: List(BitArray)) -> List(BitArray) {
  case y >= n {
    True -> acc
    False -> {
      let ci = benchmark.int_to_float(y) *. inv_n -. 1.0
      let r = row_loop(0, n, inv_n, ci, 0, 0, <<>>)
      rows_loop(y + 1, n, inv_n, [r, ..acc])
    }
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = benchmark.arg_int(args, 200)
  benchmark.run(fn() {
    let inv_n = 2.0 /. benchmark.int_to_float(n)
    let hdr =
      benchmark.str_to_bits(
        "P4\n" <> benchmark.int_to_str(n) <> " " <> benchmark.int_to_str(n) <> "\n",
      )
    let rows = rows_loop(0, n, inv_n, [hdr])
    benchmark.iolist_to_bits(benchmark.reverse(rows))
  })
}
