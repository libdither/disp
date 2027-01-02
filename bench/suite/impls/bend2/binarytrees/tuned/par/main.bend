import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 10)
    case _:
      10

type Tree is Data:
  Leaf{}
  PairOfLeaves{}
  Fork{left: Tree, right: Tree}

def build(+depth: Nat) -> Tree:
  match depth:
    case 0n:
      Leaf{}
    case 1n:
      PairOfLeaves{}
    case 2n+p:
      Fork{build(1n+p), build(1n+p)}

def par_build(+fk: Nat, +depth: Nat) -> Tree:
  match fk depth:
    case 0n d:
      build(d)
    case 1n+fp 2n+d:
      a b c e = par_build(fp, d) par_build(fp, d) par_build(fp, d) par_build(fp, d)
      Fork{Fork{a, b}, Fork{c, e}}
    case _ d:
      build(d)

def count(tree: Tree) -> Nat:
  match tree:
    case Leaf{}:
      1n
    case PairOfLeaves{}:
      3n
    case Fork{l, r}:
      1n+Nat.add(count(l), count(r))

def par_count(+fk: Nat, tree: Tree) -> Nat:
  match fk tree:
    case 0n t:
      count(t)
    case 1n+fp Fork{Fork{a, b}, Fork{c, d}}:
      ca cb cc cd = par_count(fp, a) par_count(fp, b) par_count(fp, c) par_count(fp, d)
      3n+Nat.add(Nat.add(ca, cb), Nat.add(cc, cd))
    case _ t:
      count(t)

def batch_seq(n: Nat, +depth: Nat, acc: Nat) -> Nat:
  match n:
    case 0n:
      acc
    case 1n+k:
      batch_seq(k, depth, Nat.add(acc, count(build(depth))))

def par_batch(+fk: Nat, +n: U32, +depth: Nat) -> Nat:
  match fk:
    case 0n:
      batch_seq(U32.to_nat(n), depth, 0n)
    case 1n+fp:
      +q1 = (n / 4 : U32)
      +q2 = ((n - q1) / 3 : U32)
      +q3 = ((n - q1 - q2) / 2 : U32)
      +q4 = (n - q1 - q2 - q3 : U32)
      a b c d = par_batch(fp, q1, depth) par_batch(fp, q2, depth)
        par_batch(fp, q3, depth) par_batch(fp, q4, depth)
      Nat.add(Nat.add(a, b), Nat.add(c, d))

def rows(+remaining: Nat, +depth: Nat) -> IO(Unit):
  match remaining:
    case 0n:
      IO.pure(Unit, Unit{})
    case 1n:
      total = par_batch(2n, 16, depth)
      IO.print("16\t trees of depth " ++ Nat.show(depth) ++ "\t check: " ++ Nat.show(total))
    case 2n+r:
      +iters = U32.shln(16, 1n+r)
      total = par_batch(3n, iters, depth)
      do IO<Unit>:
        IO.print(U32.show(iters) ++ "\t trees of depth " ++ Nat.show(depth) ++ "\t check: " ++ Nat.show(total))
        rows(r, 2n+depth)

def run(+depth: Nat, tree: Tree) -> IO(Unit):
  do IO<Unit>:
    rows(Nat.sub(depth, 3n), 4n)
    IO.print("long lived tree of depth " ++ Nat.show(depth) ++ "\t check: " ++ Nat.show(par_count(3n, tree)))

def solve(n: U32) -> IO(Unit):
  +depth = U32.to_nat(U32.max(n, 6))
  do IO<Unit>:
    IO.print("stretch tree of depth " ++ Nat.show(1n+depth) ++ "\t check: " ++ Nat.show(par_count(3n, par_build(3n, 1n+depth))))
    run(depth, par_build(3n, depth))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
