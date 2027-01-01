import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 10)
    case _:
      10


type Tree is Type:
  Leaf{}
  Fork{left: Tree, right: Tree}

def build(+depth: Nat) -> Tree:
  match depth:
    case 0n:
      Leaf{}
    case 1n+p:
      Fork{build(p), build(p)}

def count(tree: Tree) -> Nat:
  match tree:
    case Leaf{}:
      1n
    case Fork{l, r}:
      1n+Nat.add(count(l), count(r))

def batch(n: Nat, +depth: Nat, total: Nat) -> Nat:
  match n:
    case 0n:
      total
    case 1n+k:
      batch(k, depth, Nat.add(total, count(build(depth))))

def rows(+remaining: Nat, +depth: Nat) -> IO(Unit):
  match remaining:
    case 0n:
      IO.pure(Unit, Unit{})
    case 1n:
      IO.print("16\t trees of depth " ++ Nat.show(depth) ++ "\t check: " ++ Nat.show(batch(16n, depth, 0n)))
    case 2n+r:
      +iters = U32.to_nat(U32.shln(16, 1n+r))
      total = batch(iters, depth, 0n)
      do IO<Unit>:
        IO.print(Nat.show(iters) ++ "\t trees of depth " ++ Nat.show(depth) ++ "\t check: " ++ Nat.show(total))
        rows(r, 2n+depth)

def run(+depth: Nat, tree: Tree) -> IO(Unit):
  do IO<Unit>:
    rows(Nat.sub(depth, 3n), 4n)
    IO.print("long lived tree of depth " ++ Nat.show(depth) ++ "\t check: " ++ Nat.show(count(tree)))

def solve(n: U32) -> IO(Unit):
  +depth = U32.to_nat(U32.max(n, 6))
  do IO<Unit>:
    IO.print("stretch tree of depth " ++ Nat.show(1n+depth) ++ "\t check: " ++ Nat.show(count(build(1n+depth))))
    run(depth, build(depth))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))

def size(+d: Nat) -> Nat:
  match d:
    case 0n:
      1n
    case 1n+p:
      1n+Nat.add(size(p), size(p))

def all_nodes(+d: Nat) -> {count(build(d)) == size(d) : Nat}:
  match d:
    case 0n:
      {==}
    case 1n+p:
      %all_nodes(p) : {count(build(1n+p)) == 1n+Nat.add(_, _) : Nat}
      {==}
