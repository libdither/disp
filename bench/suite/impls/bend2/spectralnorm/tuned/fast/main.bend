import Base
import ./Real.bend as F

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 100)
    case _:
      100


# Divide in two 15-bit chunks after extracting the high limb.
def reciprocal(+den: U32) -> F.Real:
  +k = U32.log2(den)
  +d = U32.to_nat(den)
  +start = Nat.mul(67108864n, U32.to_nat(U32.shln(1, k)))
  hi = U32.from_nat(Nat.div(start, d))
  +a = Nat.mul(Nat.mod(start, d), 32768n)
  +b = Nat.mul(Nat.mod(a, d), 32768n)
  tail = U32.or(U32.from_nat(Nat.div(b, d)), Bool.to_u32(Nat.is_ne(Nat.mod(b, d), 0n)))
  low = U32.or(U32.shln(U32.from_nat(Nat.div(a, d)), 15n), tail)
  F.rounded(False{}, U32.sub(1023, U32.from_nat(k)), hi, low)

def entry(+i: U32, +j: U32, transpose: Bool) -> F.Real:
  +sum = U32.add(i, j)
  base = U32.shr(U32.mul(sum, U32.inc(sum)))
  den = U32.inc(U32.add(base, Bool.pick(U32, transpose, j, i)))
  reciprocal(den)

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
