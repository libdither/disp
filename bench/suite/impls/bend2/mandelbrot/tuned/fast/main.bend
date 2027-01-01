import Base
import ./Real.bend as F

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 200)
    case _:
      200


def orbit(n: Nat, +cr: F.Real, +ci: F.Real, +x: F.Real, +y: F.Real, +xx: F.Real, +yy: F.Real, outside: Bool) -> U32:
  match n outside:
    case _ True{}:
      0
    case 0n False{}:
      1
    case 1n+p False{}:
      +u = F.add(F.sub(xx, yy), cr)
      +v = F.add(F.mul(F.scale(x), y), ci)
      +a = F.mul(u, u)
      +b = F.mul(v, v)
      orbit(p, cr, ci, u, v, a, b, F.less(F.integer(4), F.add(a, b)))

# Points well inside the period-2 bulb or the main cardioid never escape.
def interior(+x: F.Real, +y: F.Real) -> Bool:
  +a = F.add(x, F.one())
  +b = F.sub(x, F.R{False{}, 1022, 33554432, 0})
  +yy = F.mul(y, y)
  +q = F.add(F.mul(b, b), yy)
  bulb = F.less(F.add(F.mul(a, a), yy), F.R{False{}, 1020, 33554432, 0})
  card = F.less(F.mul(q, F.add(q, b)), F.mul(yy, F.R{False{}, 1022, 33554432, 0}))
  bulb || card

def escape(+x: F.Real, +y: F.Real) -> U32:
  +a = F.mul(x, x)
  +b = F.mul(y, y)
  orbit(49n, x, y, x, y, a, b, F.less(F.integer(4), F.add(a, b)))

def select(x: F.Real, y: F.Real, inside: Bool) -> U32:
  match inside:
    case True{}:
      1
    case False{}:
      escape(x, y)

def pixel(+x: F.Real, +y: F.Real) -> U32:
  select(x, y, interior(x, y))

def row(n: Nat, +i: U32, +step: F.Real, +y: F.Real, byte: U32, bits: Nat, out: +List<U32>) -> +List<U32>:
  match n bits:
    case 0n 7n:
      out
    case 0n k:
      U32.shln(byte, 1n+k) <> out
    case 1n+p 0n:
      x = F.sub(F.mul(F.integer(i), step), F.R{False{}, 1024, 50331648, 0})
      b = U32.or(U32.shl(byte), pixel(x, y))
      row(p, U32.inc(i), step, y, 0, 7n, b <> out)
    case 1n+p 1n+k:
      x = F.sub(F.mul(F.integer(i), step), F.R{False{}, 1024, 50331648, 0})
      b = U32.or(U32.shl(byte), pixel(x, y))
      row(p, U32.inc(i), step, y, b, k, out)

def rows(n: Nat, +width: Nat, +step: F.Real, +i: U32, out: +List<U32>) -> +List<U32>:
  match n:
    case 0n:
      List.reverse(&2, U32, out)
    case 1n+p:
      y = F.sub(F.mul(F.integer(i), step), F.one())
      rows(p, width, step, U32.inc(i), row(width, 0, step, y, 0, 7n, out))

def close(pair: File & Result<&1, &1, U32 & String, Unit>) -> IO(Unit):
  (f, r) = pair
  do IO<Unit>:
    File.close(f)
    IO.pass(Unit, r)

def solve(+n: U32) -> IO(Unit):
  +width = U32.to_nat(n)
  step = F.div(F.integer(2), F.integer(n))
  do IO<Unit>:
    IO.print("P4\n" ++ U32.show(n) ++ " " ++ U32.show(n))
    f : File <- IO.try(File, File.open("/dev/stdout", "a"))
    res : File & Result<&1, &1, U32 & String, Unit> <- File.write_bytes(f, rows(width, width, step, 0, []))
    close(res)

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
