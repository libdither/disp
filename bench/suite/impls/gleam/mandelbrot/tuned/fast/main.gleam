@external(erlang, "erlang", "binary_to_integer")
fn to_int(s: String) -> Int

@external(erlang, "erlang", "integer_to_binary")
fn str(x: Int) -> String

@external(erlang, "erlang", "float")
fn flt(x: Int) -> Float

@external(erlang, "erlang", "bsl")
fn bsl(a: Int, b: Int) -> Int

@external(erlang, "lists", "reverse")
fn rev(xs: List(a)) -> List(a)

@external(erlang, "erlang", "list_to_binary")
fn list_to_bin(xs: List(Int)) -> BitArray

type Atom

@external(erlang, "erlang", "binary_to_atom")
fn atom(s: String) -> Atom

@external(erlang, "file", "write")
fn write(dev: Atom, xs: List(BitArray)) -> Atom

@external(erlang, "erlang", "iolist_to_binary")
fn bits(s: String) -> BitArray

fn px(k: Int, cr: Float, ci: Float, zr: Float, zi: Float) -> Int {
  case k {
    0 -> 1
    _ -> {
      let rr = zr *. zr
      let ii = zi *. zi
      case rr +. ii >. 4.0 {
        True -> 0
        False -> {
          let zr1 = rr -. ii +. cr
          let zi1 = { zr +. zr } *. zi +. ci
          let rr1 = zr1 *. zr1
          let ii1 = zi1 *. zi1
          case rr1 +. ii1 >. 4.0 {
            True -> 0
            False -> px(k - 2, cr, ci, rr1 -. ii1 +. cr, { zr1 +. zr1 } *. zi1 +. ci)
          }
        }
      }
    }
  }
}

fn row_tail(crs: List(Float), ci: Float, acc: Int, shift: Int) -> Int {
  case crs {
    [] -> acc
    [cr, ..rest] -> row_tail(rest, ci, acc + bsl(px(50, cr, ci, cr, ci), shift), shift - 1)
  }
}

fn row(crs: List(Float), ci: Float, acc: List(Int)) -> BitArray {
  case crs {
    [c0, c1, c2, c3, c4, c5, c6, c7, ..rest] -> {
      let b =
        px(50, c0, ci, c0, ci) * 128
        + px(50, c1, ci, c1, ci) * 64
        + px(50, c2, ci, c2, ci) * 32
        + px(50, c3, ci, c3, ci) * 16
        + px(50, c4, ci, c4, ci) * 8
        + px(50, c5, ci, c5, ci) * 4
        + px(50, c6, ci, c6, ci) * 2
        + px(50, c7, ci, c7, ci)
      row(rest, ci, [b, ..acc])
    }
    [] -> list_to_bin(rev(acc))
    _ -> list_to_bin(rev([row_tail(crs, ci, 0, 7), ..acc]))
  }
}

fn make_crs(x: Int, n: Int, s: Float, acc: List(Float)) -> List(Float) {
  case x == n {
    True -> rev(acc)
    False -> make_crs(x + 1, n, s, [flt(x) *. s -. 1.5, ..acc])
  }
}

fn rows(y: Int, n: Int, s: Float, crs: List(Float), acc: List(BitArray)) -> List(BitArray) {
  case y == n {
    True -> acc
    False -> rows(y + 1, n, s, crs, [row(crs, flt(y) *. s -. 1.0, []), ..acc])
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = case args { [a, ..] -> to_int(a) [] -> 200 }
  let s = 2.0 /. flt(n)
  let crs = make_crs(0, n, s, [])
  let hdr = bits("P4\n" <> str(n) <> " " <> str(n) <> "\n")
  let _ = write(atom("standard_io"), rev(rows(0, n, s, crs, [hdr])))
  Nil
}
