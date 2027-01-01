import Base
import ./Real.bend as F

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 100)
    case _:
      100


def entry(+i: U32, +j: U32, transpose: Bool) -> F.Real:
  +sum = U32.add(i, j)
  +next = U32.inc(sum)
  base = Bool.pick(U32, U32.is_zero(U32.and(sum, 1)), U32.mul(U32.shr(sum), next), U32.mul(sum, U32.shr(next)))
  den = U32.inc(U32.add(base, Bool.pick(U32, transpose, j, i)))
  F.div(F.one(), F.integer(den))

def inner(xs: +List<F.Real>, +i: U32, +j: U32, +transpose: Bool, sum: F.Real) -> F.Real:
  match xs:
    case Nil{}:
      sum
    case Con{x, rest}:
      value = F.mul(entry(i, j, transpose), x)
      inner(rest, i, U32.inc(j), transpose, F.add(sum, value))

def matrix(+n: Nat, +xs: +List<F.Real>, +transpose: Bool, out: +List<F.Real>) -> +List<F.Real>:
  match n:
    case 0n:
      out
    case 1n+p:
      value = inner(xs, U32.from_nat(p), 0, transpose, F.zero())
      matrix(p, xs, transpose, value <> out)

def apply(+n: Nat, xs: +List<F.Real>) -> +List<F.Real>:
  temp = matrix(n, xs, False{}, [])
  matrix(n, temp, True{}, [])

def dot(xs: +List<F.Real>, ys: +List<F.Real>, acc: F.Real) -> F.Real:
  match xs ys:
    case Con{x, xt} Con{y, yt}:
      dot(xt, yt, F.add(acc, F.mul(x, y)))
    case _ _:
      acc

def power(k: Nat, +n: Nat, u: +List<F.Real>, +v: +List<F.Real>) -> F.Real:
  match k:
    case 0n:
      F.sqrt(F.div(dot(u, v, F.zero()), dot(v, v, F.zero())))
    case 1n+p:
      +next = apply(n, u)
      power(p, n, apply(n, next), next)

def solve(n: U32) -> IO(Unit):
  +size = U32.to_nat(n)
  u = List.replicate(F.Real, size, F.one())
  IO.print(F.show(power(10n, size, u, [])))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
