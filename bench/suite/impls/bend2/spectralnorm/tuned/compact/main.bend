import Base
import ./Real.bend as F

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 100)
    case _:
      100


def c(+i: U32, +j: U32, q: Bool) -> F.Real:
  +sum = U32.add(i, j)
  +r = U32.inc(sum)
  b = Bool.pick(U32, U32.is_zero(U32.and(sum, 1)), U32.mul(U32.shr(sum), r), U32.mul(sum, U32.shr(r)))
  den = U32.inc(U32.add(b, Bool.pick(U32, q, j, i)))
  F.div(F.one(), F.integer(den))

def d(xs: +List<F.Real>, +i: U32, +j: U32, +q: Bool, sum: F.Real) -> F.Real:
  match xs:
    case Nil{}:
      sum
    case Con{x, h}:
      r = F.mul(c(i, j, q), x)
      d(h, i, U32.inc(j), q, F.add(sum, r))

def e(+n: Nat, +xs: +List<F.Real>, +q: Bool, out: +List<F.Real>) -> +List<F.Real>:
  match n:
    case 0n:
      out
    case 1n+p:
      r = d(xs, U32.from_nat(p), 0, q, F.zero())
      e(p, xs, q, r <> out)

def a(+n: Nat, xs: +List<F.Real>) -> +List<F.Real>:
  o = e(n, xs, False{}, [])
  e(n, o, True{}, [])

def dot(xs: +List<F.Real>, ys: +List<F.Real>, acc: F.Real) -> F.Real:
  match xs ys:
    case Con{x, xt} Con{y, yt}:
      dot(xt, yt, F.add(acc, F.mul(x, y)))
    case _ _:
      acc

def g(k: Nat, +n: Nat, u: +List<F.Real>, +v: +List<F.Real>) -> F.Real:
  match k:
    case 0n:
      F.sqrt(F.div(dot(u, v, F.zero()), dot(v, v, F.zero())))
    case 1n+p:
      +f = a(n, u)
      g(p, n, a(n, f), f)

def m(n: U32) -> IO(Unit):
  +l = U32.to_nat(n)
  u = List.replicate(F.Real, l, F.one())
  IO.print(F.show(g(10n, l, u, [])))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    m(argument(args))
