import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 100)
    case _:
      100


# The linked filter stages are ordered by increasing prime.
def passes(stages: +List<U32>, blocked: Bool, +x: U32) -> Bool:
  match stages blocked:
    case _ True{}:
      False{}
    case Nil{} False{}:
      True{}
    case Con{p, rest} False{}:
      passes(rest, U32.is_zero((x % p : U32)), x)

def pull(fuel: Nat, +stages: +List<U32>, +x: U32, found: Bool) -> U32:
  match fuel found:
    case 1n+k False{}:
      +next = U32.inc(x)
      pull(k, stages, next, passes(stages, False{}, next))
    case _ _:
      x

def sieve(n: Nat, +stages: +List<U32>, +start: U32) -> IO(Unit):
  match n:
    case 0n:
      IO.pure(Unit, Unit{})
    case 1n+k:
      # Bertrand's postulate bounds the search for the next prime.
      +p = pull(U32.to_nat(start), stages, start, passes(stages, False{}, start))
      do IO<Unit>:
        IO.print(U32.show(p))
        sieve(k, List.append(&2, U32, stages, [p]), U32.inc(p))

def solve(n: U32) -> IO(Unit):
  sieve(U32.to_nat(n), [], 2)

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
