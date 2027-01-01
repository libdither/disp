@external(erlang, "erlang", "binary_to_integer")
fn to_int(s: String) -> Int

@external(erlang, "erlang", "integer_to_binary")
fn str(x: Int) -> String

@external(erlang, "erlang", "float")
fn flt(x: Int) -> Float

@external(erlang, "erlang", "bsl")
fn bsl(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bor")
fn bor(a: Int, b: Int) -> Int

@external(erlang, "lists", "reverse")
fn rev(xs: List(a)) -> List(a)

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
        False -> px(k - 1, cr, ci, rr -. ii +. cr, { zr +. zr } *. zi +. ci)
      }
    }
  }
}

fn row(x: Int, n: Int, s: Float, ci: Float, b: Int, c: Int, out: BitArray) -> BitArray {
  case x == n {
    True -> case c > 0 { True -> { let p = bsl(b, 8 - c) <<out:bits, p:8>> } False -> out }
    False -> {
      let cr = flt(x) *. s -. 1.5
      let b2 = bor(bsl(b, 1), px(50, cr, ci, cr, ci))
      case c + 1 {
        8 -> row(x + 1, n, s, ci, 0, 0, <<out:bits, b2:8>>)
        c2 -> row(x + 1, n, s, ci, b2, c2, out)
      }
    }
  }
}

fn rows(y: Int, n: Int, s: Float, acc: List(BitArray)) -> List(BitArray) {
  case y == n {
    True -> acc
    False -> rows(y + 1, n, s, [row(0, n, s, flt(y) *. s -. 1.0, 0, 0, <<>>), ..acc])
  }
}

pub fn main(args: List(String)) -> Nil {
  let n = case args { [a, ..] -> to_int(a) [] -> 200 }
  let hdr = bits("P4\n" <> str(n) <> " " <> str(n) <> "\n")
  let _ = write(atom("standard_io"), rev(rows(0, n, 2.0 /. flt(n), [hdr])))
  Nil
}
