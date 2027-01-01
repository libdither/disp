import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 10)
    case _:
      10


type Tree is Type:
  Leaf{}
  Fork{f: Tree, h: Tree}

def b(+d: Nat) -> Tree:
  match d:
    case 0n:
      Leaf{}
    case 1n+p:
      Fork{b(p), b(p)}

def c(o: Tree) -> Nat:
  match o:
    case Leaf{}:
      1n
    case Fork{l, r}:
      1n+Nat.add(c(l), c(r))

def a(n: Nat, +d: Nat, m: Nat) -> Nat:
  match n:
    case 0n:
      m
    case 1n+k:
      a(k, d, Nat.add(m, c(b(d))))

def i(+g: Nat, +d: Nat) -> IO(Unit):
  match g:
    case 0n:
      IO.pure(Unit, Unit{})
    case 1n:
      IO.print("16\t trees of depth " ++ Nat.show(d) ++ "\t check: " ++ Nat.show(a(16n, d, 0n)))
    case 2n+r:
      +e = U32.to_nat(U32.shln(16, 1n+r))
      m = a(e, d, 0n)
      do IO<Unit>:
        IO.print(Nat.show(e) ++ "\t trees of depth " ++ Nat.show(d) ++ "\t check: " ++ Nat.show(m))
        i(r, 2n+d)

def run(+d: Nat, o: Tree) -> IO(Unit):
  do IO<Unit>:
    i(Nat.sub(d, 3n), 4n)
    IO.print("long lived tree of depth " ++ Nat.show(d) ++ "\t check: " ++ Nat.show(c(o)))

def j(n: U32) -> IO(Unit):
  +d = U32.to_nat(U32.max(n, 6))
  do IO<Unit>:
    IO.print("stretch tree of depth " ++ Nat.show(1n+d) ++ "\t check: " ++ Nat.show(c(b(1n+d))))
    run(d, b(d))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    j(argument(args))
