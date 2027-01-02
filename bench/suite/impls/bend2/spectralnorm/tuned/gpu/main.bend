import Base
import ./Real.bend as F

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 100)
    case _:
      100

# Divide in 11+15+15+15-bit chunks so every Nat intermediate stays below 2^47.
def reciprocal(+den: U32) -> F.Real:
  +k = U32.log2(den)
  +d = U32.to_nat(den)
  +a0 = Nat.mul(2048n, U32.to_nat(U32.shln(1, k)))
  +q0 = U32.from_nat(Nat.div(a0, d))
  +a1 = Nat.mul(Nat.mod(a0, d), 32768n)
  hi = U32.or(U32.shln(q0, 15n), U32.from_nat(Nat.div(a1, d)))
  +a2 = Nat.mul(Nat.mod(a1, d), 32768n)
  +a3 = Nat.mul(Nat.mod(a2, d), 32768n)
  tail = U32.or(U32.from_nat(Nat.div(a3, d)), Bool.to_u32(Nat.is_ne(Nat.mod(a3, d), 0n)))
  low = U32.or(U32.shln(U32.from_nat(Nat.div(a2, d)), 15n), tail)
  F.rounded(False{}, U32.sub(1023, U32.from_nat(k)), hi, low)

def entry(+i: U32, +j: U32, transpose: Bool) -> F.Real:
  +sum = U32.add(i, j)
  +next = U32.inc(sum)
  base = Bool.pick(U32, U32.is_zero(U32.and(sum, 1)), U32.mul(U32.shr(sum), next), U32.mul(sum, U32.shr(next)))
  den = U32.inc(U32.add(base, Bool.pick(U32, transpose, j, i)))
  reciprocal(den)

def inner(xs: +List<F.Real>, +i: U32, +j: U32, +transpose: Bool, sum: F.Real) -> F.Real:
  match xs:
    case Nil{}:
      sum
    case Con{x, rest}:
      value = F.mul(entry(i, j, transpose), x)
      inner(rest, i, U32.inc(j), transpose, F.add(sum, value))

def row_range(cnt: Nat, +last_i: U32, +xs: +List<F.Real>, +transpose: Bool, acc: +List<F.Real>) -> +List<F.Real>:
  match cnt:
    case 0n:
      acc
    case 1n+p:
      v = inner(xs, last_i, 0, transpose, F.zero())
      row_range(p, U32.sub(last_i, 1), xs, transpose, v <> acc)

type RChunk is Data:
  REmpty{}
  RLeaf{xs: +List<F.Real>}
  RNode{a: RChunk, b: RChunk, c: RChunk, d: RChunk}

def leaf_rows(+start: U32, +len: U32, +xs: +List<F.Real>, +transpose: Bool, empty: Bool) -> RChunk:
  match empty:
    case True{}:
      REmpty{}
    case False{}:
      RLeaf{row_range(U32.to_nat(len), U32.sub(U32.add(start, len), 1), xs, transpose, [])}

def fork_rows(+k: Nat, +start: U32, +len: U32, +xs: +List<F.Real>, +transpose: Bool) -> RChunk:
  match k:
    case 0n:
      leaf_rows(start, len, xs, transpose, U32.is_zero(len))
    case 1n+p:
      +q1 = (len / 4 : U32)
      +q2 = ((len - q1) / 3 : U32)
      +q3 = ((len - q1 - q2) / 2 : U32)
      +q4 = (len - q1 - q2 - q3 : U32)
      +s1 = (start + q1 : U32)
      +s2 = (s1 + q2 : U32)
      +s3 = (s2 + q3 : U32)
      a b c d = fork_rows(p, start, q1, xs, transpose)
        fork_rows(p, s1, q2, xs, transpose)
        fork_rows(p, s2, q3, xs, transpose)
        fork_rows(p, s3, q4, xs, transpose)
      RNode{a, b, c, d}

def rev_reals(xs: +List<F.Real>, acc: +List<F.Real>) -> +List<F.Real>:
  match xs:
    case Nil{}:
      acc
    case Con{x, t}:
      rev_reals(t, x <> acc)

def append_reals(xs: +List<F.Real>, tail: +List<F.Real>) -> +List<F.Real>:
  rev_reals(List.reverse(&2, F.Real, xs), tail)

def flatten_rows(c: RChunk, tail: +List<F.Real>) -> +List<F.Real>:
  match c:
    case REmpty{}:
      tail
    case RLeaf{xs}:
      append_reals(xs, tail)
    case RNode{a, b, c, d}:
      flatten_rows(a, flatten_rows(b, flatten_rows(c, flatten_rows(d, tail))))

def gpu_matrix(+n: U32, +xs: +List<F.Real>, +transpose: Bool) -> +List<F.Real>:
  flatten_rows(fork_rows(5n, 0, n, xs, transpose), [])

def apply(+n: U32, xs: +List<F.Real>) -> +List<F.Real>:
  temp = gpu_matrix(n, xs, False{})
  gpu_matrix(n, temp, True{})

def dot(xs: +List<F.Real>, ys: +List<F.Real>, acc: F.Real) -> F.Real:
  match xs ys:
    case Con{x, xt} Con{y, yt}:
      dot(xt, yt, F.add(acc, F.mul(x, y)))
    case _ _:
      acc

def power(k: Nat, +n: U32, u: +List<F.Real>, +v: +List<F.Real>) -> F.Real:
  match k:
    case 0n:
      F.sqrt(F.div(dot(u, v, F.zero()), dot(v, v, F.zero())))
    case 1n+p:
      +next = apply(n, u)
      power(p, n, apply(n, next), next)

def solve(+n: U32) -> IO(Unit):
  u = List.replicate(F.Real, U32.to_nat(n), F.one())
  IO.print(F.show(power!(10n, n, u, [])))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
