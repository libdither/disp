import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 7)
    case _:
      7


type State is Data:
  State{t: +List<Nat>, e: +List<Nat>}

def w(+xs: +List<Nat>, +r: Nat) -> +List<Nat>:
  match xs:
    case Nil{}:
      []
    case Con{x, z3}:
      u = List.take(&2, Nat, z3, r)
      List.append(&2, Nat, u, x <> List.drop(&2, Nat, z3, r))

def a(n: Nat, +xs: +List<Nat>, +e: +List<Nat>, +r: Nat, d: Bool) -> State:
  match n d:
    case 1n+p True{}:
      +o = Maybe.default(&2, Nat, List.get(&2, Nat, e, r), 0n)
      +b = Nat.is_eq(o, 0n)
      s = Bool.pick(Nat, b, r, Nat.sub(o, 1n))
      a(p, w(xs, r), List.set(&2, Nat, e, r, s), 1n+r, b)
    case _ _:
      State{xs, e}

def j(+xs: +List<Nat>, +k: Nat) -> +List<Nat>:
  u = List.take(&2, Nat, xs, k)
  List.reverse.go(&2, Nat, u, List.drop(&2, Nat, xs, k))

def l(m: Nat, +xs: +List<Nat>, g: U32) -> U32:
  match m xs:
    case 1n+p Con{1n+r, z3}:
      l(p, j(Con{1n+r, z3}, 2n+r), U32.inc(g))
    case _ _:
      g

def z(+x: U32) -> String:
  Bool.pick(String, (x > 2147483647 : U32), "-" ++ U32.show(U32.sub(0, x)), U32.show(x))

def y(h: Bool, sum: U32, n: U32) -> U32:
  match h:
    case True{}:
      U32.add(sum, n)
    case False{}:
      U32.sub(sum, n)

def q(v: Nat, +n: Nat, z2: State, +h: Bool, sum: U32, c: U32) -> IO(Unit):
  match v z2:
    case 0n _:
      IO.print(z(sum) ++ "\nPfannkuchen(" ++ Nat.show(n) ++ ") = " ++ U32.show(c))
    case 1n+p State{+t, e}:
      +f = l(U32.to_nat(U32.shln(1, n)), t, 0)
      s = a(Nat.sub(n, 1n), t, e, 1n, True{})
      q(p, n, s, Bool.not(h), y(h, sum, f), U32.max(c, f))

def i(+n: Nat) -> Nat:
  match n:
    case 0n:
      1n
    case 1n+p:
      Nat.mul(n, i(p))

def z1(n: U32) -> IO(Unit):
  +z0 = U32.to_nat(n)
  q(i(z0), z0, State{List.range(z0), List.range(z0)}, True{}, 0, 0)

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    z1(argument(args))
