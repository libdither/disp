import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 30)
    case _:
      30

# High half of a 32-by-32 product. Each partial sum fits in U32.
def high(+a: U32, +b: U32) -> U32:
  +x = U32.and(a, 65535)
  +y = U32.shrn(a, 16n)
  +u = U32.and(b, 65535)
  +v = U32.shrn(b, 16n)
  +mid = (y * u + U32.shrn(U32.mul(x, u), 16n) : U32)
  carry = U32.shrn((x * v + U32.and(mid, 65535) : U32), 16n)
  (y * v + U32.shrn(mid, 16n) + carry : U32)


# Little-endian 32-bit limbs, allowing leading zeroes.
def multiply(xs: +List<U32>, +m: U32, +carry: U32) -> +List<U32>:
  match xs:
    case Nil{}:
      Bool.pick(+List<U32>, U32.is_zero(carry), [], [carry])
    case Con{+x, tail}:
      +lo = U32.mul(x, m)
      +v = U32.add(lo, carry)
      v <> multiply(tail, m, U32.add(high(x, m), Bool.to_u32((v < lo : U32))))

def mul(xs: +List<U32>, factor: U32) -> +List<U32>:
  multiply(xs, factor, 0)

def add(xs: +List<U32>, ys: +List<U32>, carry: U32) -> +List<U32>:
  match xs ys:
    case Nil{} rest:
      multiply(rest, 1, carry)
    case rest Nil{}:
      multiply(rest, 1, carry)
    case Con{+x, xt} Con{y, yt}:
      +u = U32.add(x, y)
      +v = U32.add(u, carry)
      v <> add(xt, yt, Bool.to_u32((u < x : U32) || (v < u : U32)))

def sub(xs: +List<U32>, ys: +List<U32>, +borrow: U32) -> +List<U32>:
  match xs ys:
    case Nil{} _:
      []
    case Con{+x, xt} Nil{}:
      U32.sub(x, borrow) <> sub(xt, [], Bool.to_u32((x < borrow : U32)))
    case Con{+x, xt} Con{+y, yt}:
      +u = U32.sub(x, y)
      U32.sub(u, borrow) <> sub(xt, yt, Bool.to_u32((x < y : U32) || (u < borrow : U32)))

def nonzero(xs: +List<U32>, acc: Bool) -> Bool:
  match xs:
    case Nil{}:
      acc
    case Con{x, tail}:
      nonzero(tail, (x > 0 : U32) || acc)

def lt(xs: +List<U32>, ys: +List<U32>, less: Bool) -> Bool:
  match xs ys:
    case Nil{} Nil{}:
      less
    case Nil{} Con{y, yt}:
      nonzero(yt, (y > 0 : U32) || less)
    case Con{x, xt} Nil{}:
      lt(xt, [], U32.is_zero(x) && less)
    case Con{+x, xt} Con{+y, yt}:
      lt(xt, yt, (x < y : U32) || (U32.is_eq(x, y) && less))

type Digit is Data:
  Digit{value: U32, remainder: +List<U32>}

def extract(fuel: Nat, +r: +List<U32>, +den: +List<U32>, d: U32, small: Bool) -> Digit:
  match fuel small:
    case 1n+p False{}:
      +next = sub(r, den, 0)
      extract(p, next, den, U32.inc(d), lt(next, den, False{}))
    case _ _:
      Digit{d, r}

type State is Data:
  State{r: +List<U32>, den: +List<U32>, num: +List<U32>, left: Nat, used: U32, line: String, out: String}

def put(r: +List<U32>, den: +List<U32>, num: +List<U32>, n: Nat, +i: U32, +line: String, out: String, full: Bool) -> State:
  match full:
    case True{}:
      State{r, den, num, n, i, "", out ++ line ++ "\t:" ++ U32.show(i) ++ "\n"}
    case False{}:
      State{r, den, num, n, i, line, out}

# r = acc + 3*num. The two extracted quotients agree iff
# (r mod den) + num < den. This also avoids negative limbs.
def choose(digit: Digit, +r: +List<U32>, +den: +List<U32>, +num: +List<U32>, +n: Nat, +i: U32, +line: String, +out: String) -> State:
  Digit{d, +rem} = digit
  safe = lt(add(rem, num, 0), den, False{}) && Bool.not(lt(r, mul(num, 4), False{}))
  +j = U32.inc(i)
  Bool.pick(State, safe,
    put(mul(rem, 10), den, mul(num, 10), n, j, line ++ U32.show(d), out, U32.is_zero(U32.mod(j, 10))),
    State{r, den, num, 1n+n, i, line, out})

def finish(i: U32, +line: String, out: String) -> IO(Unit):
  suffix = line ++ String.repeat(" ", Nat.sub(10n, String.length(line))) ++ "\t:" ++ U32.show(i) ++ "\n"
  IO.write(out ++ Bool.pick(String, String.is_empty(line), "", suffix))

def loop(fuel: Nat, +k: U32, state: State) -> IO(Unit):
  match fuel state:
    case _ State{_, _, _, 0n, i, line, out}:
      finish(i, line, out)
    case 1n+p State{r, den, +num, 1n+n, i, line, out}:
      +odd = U32.inc(U32.shl(k))
      +a = add(mul(r, odd), mul(num, U32.sub(k, 1)), 0)
      +b = mul(den, odd)
      c = mul(num, k)
      digit = extract(10n, a, b, 0, lt(a, b, False{}))
      loop(p, U32.inc(k), choose(digit, a, b, c, n, i, line, out))
    case _ _:
      IO.die(Unit, 1, "spigot exhausted its term budget")

def solve(n: U32) -> IO(Unit):
  loop(4294967295n, 1, State{[3], [1], [1], U32.to_nat(n), 0, "", ""})

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
