import Base
import ./Real.bend as F

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 200)
    case _:
      200


def e(n: Nat, +cr: F.Real, +ci: F.Real, +x: F.Real, +y: F.Real, +xx: F.Real, +yy: F.Real, g: Bool) -> U32:
  match n g:
    case _ True{}:
      0
    case 0n False{}:
      1
    case 1n+p False{}:
      +u = F.add(F.sub(xx, yy), cr)
      +v = F.add(F.mul(F.add(x, x), y), ci)
      +a = F.mul(u, u)
      +b = F.mul(v, v)
      e(p, cr, ci, u, v, a, b, F.less(F.integer(4), F.add(a, b)))

def j(+x: F.Real, +y: F.Real) -> U32:
  +a = F.mul(x, x)
  +b = F.mul(y, y)
  e(49n, x, y, x, y, a, b, F.less(F.integer(4), F.add(a, b)))

def row(n: Nat, +i: U32, +o: F.Real, +y: F.Real, d: U32, c: Nat, out: +List<U32>) -> +List<U32>:
  match n c:
    case 0n 7n:
      out
    case 0n k:
      U32.shln(d, 1n+k) <> out
    case 1n+p 0n:
      x = F.sub(F.mul(F.integer(i), o), F.R{False{}, 1024, 50331648, 0})
      b = U32.or(U32.shl(d), j(x, y))
      row(p, U32.inc(i), o, y, 0, 7n, b <> out)
    case 1n+p 1n+k:
      x = F.sub(F.mul(F.integer(i), o), F.R{False{}, 1024, 50331648, 0})
      b = U32.or(U32.shl(d), j(x, y))
      row(p, U32.inc(i), o, y, b, k, out)

def l(n: Nat, +q: Nat, +o: F.Real, +i: U32, out: +List<U32>) -> +List<U32>:
  match n:
    case 0n:
      List.reverse(&2, U32, out)
    case 1n+p:
      y = F.sub(F.mul(F.integer(i), o), F.one())
      l(p, q, o, U32.inc(i), row(q, 0, o, y, 0, 7n, out))

def close(h: File & Result<&1, &1, U32 & String, Unit>) -> IO(Unit):
  (f, r) = h
  do IO<Unit>:
    File.close(f)
    IO.pass(Unit, r)

def m(+n: U32) -> IO(Unit):
  +q = U32.to_nat(n)
  o = F.div(F.integer(2), F.integer(n))
  do IO<Unit>:
    IO.print("P4\n" ++ U32.show(n) ++ " " ++ U32.show(n))
    f : File <- IO.try(File, File.open("/dev/stdout", "a"))
    res : File & Result<&1, &1, U32 & String, Unit> <- File.write_bytes(f, l(q, q, o, 0, []))
    close(res)

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    m(argument(args))
