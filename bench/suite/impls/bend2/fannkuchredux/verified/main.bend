import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 7)
    case _:
      7


type State is Data:
  State{perm: +List<Nat>, counts: +List<Nat>}

def rotate(+xs: +List<Nat>, +r: Nat) -> +List<Nat>:
  match xs:
    case Nil{}:
      []
    case Con{x, tail}:
      prefix = List.take(&2, Nat, tail, r)
      List.append(&2, Nat, prefix, x <> List.drop(&2, Nat, tail, r))

def advance(n: Nat, +xs: +List<Nat>, +counts: +List<Nat>, +r: Nat, carry: Bool) -> State:
  match n carry:
    case 1n+p True{}:
      +left = Maybe.default(&2, Nat, List.get(&2, Nat, counts, r), 0n)
      +again = Nat.is_eq(left, 0n)
      next = Bool.pick(Nat, again, r, Nat.sub(left, 1n))
      advance(p, rotate(xs, r), List.set(&2, Nat, counts, r, next), 1n+r, again)
    case _ _:
      State{xs, counts}

def flip(+xs: +List<Nat>, +k: Nat) -> +List<Nat>:
  prefix = List.take(&2, Nat, xs, k)
  List.reverse.go(&2, Nat, prefix, List.drop(&2, Nat, xs, k))

def flips(fuel: Nat, +xs: +List<Nat>, done: U32) -> U32:
  match fuel xs:
    case 1n+p Con{1n+r, tail}:
      flips(p, flip(Con{1n+r, tail}, 2n+r), U32.inc(done))
    case _ _:
      done

def signed(+x: U32) -> String:
  Bool.pick(String, (x > 2147483647 : U32), "-" ++ U32.show(U32.sub(0, x)), U32.show(x))

def score(even: Bool, sum: U32, n: U32) -> U32:
  match even:
    case True{}:
      U32.add(sum, n)
    case False{}:
      U32.sub(sum, n)

def loop(remaining: Nat, +n: Nat, state: State, +even: Bool, sum: U32, best: U32) -> IO(Unit):
  match remaining state:
    case 0n _:
      IO.print(signed(sum) ++ "\nPfannkuchen(" ++ Nat.show(n) ++ ") = " ++ U32.show(best))
    case 1n+p State{+perm, counts}:
      +f = flips(U32.to_nat(U32.shln(1, n)), perm, 0)
      next = advance(Nat.sub(n, 1n), perm, counts, 1n, True{})
      loop(p, n, next, Bool.not(even), score(even, sum, f), U32.max(best, f))

def factorial(+n: Nat) -> Nat:
  match n:
    case 0n:
      1n
    case 1n+p:
      Nat.mul(n, factorial(p))

def solve(n: U32) -> IO(Unit):
  +size = U32.to_nat(n)
  loop(factorial(size), size, State{List.range(size), List.range(size)}, True{}, 0, 0)

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))

def swap_first(x: Nat, y: Nat, t: +List<Nat>) ->
    {flip(Con{x, Con{y, t}}, 2n) == Con{y, Con{x, t}} : +List<Nat>}:
  match t:
    case Nil{}:
      {==}
    case Con{h, rest}:
      {==}
