import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 1000)
    case _:
      1000


def alu() -> String:
  "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

def next(+s: U32) -> U32:
  ((s * 3877 + 29573) % 139968 : U32)

def put(c: Char, line: Nat, out: String) -> String:
  match line:
    case 0n:
      SCon{'\n', SCon{c, out}}
    case 1n+p:
      SCon{c, out}

def reset(line: Nat) -> Nat:
  match line:
    case 0n:
      59n
    case 1n+p:
      p

def finish(line: Nat, out: String) -> IO(Unit):
  match line:
    case 59n:
      IO.write(String.reverse(out))
    case _:
      IO.print(String.reverse(out))

def repeat(n: Nat, s: String, +line: Nat, out: String) -> IO(Unit):
  match n s:
    case 0n _:
      finish(line, out)
    case 1n+p SCon{c, rest}:
      repeat(p, rest, reset(line), put(c, line, out))
    case 1n+p SNil{}:
      repeat(p, String.drop(alu(), 1n), reset(line), put('G', line, out))

# Integer upper endpoints of the cumulative probability intervals, scaled by 139968.
type Cut is Data:
  Cut{limit: U32, base: Char}

def pick(table: +List<Cut>, +s: U32, result: Char, found: Bool) -> Char:
  match table found:
    case Con{Cut{limit, c}, tail} False{}:
      pick(tail, s, c, (s < limit : U32))
    case _ _:
      result

def random(n: Nat, +table: +List<Cut>, seed: U32, +line: Nat, out: String) -> IO(U32):
  match n:
    case 0n:
      do IO<U32>:
        finish(line, out)
        return seed
    case 1n+p:
      +s = next(seed)
      c = pick(table, s, 't', False{})
      random(p, table, s, reset(line), put(c, line, out))

def solve(n: U32) -> IO(Unit):
  +size = U32.to_nat(n)
  do IO<Unit>:
    IO.print(">ONE Homo sapiens alu")
    repeat(Nat.mul(2n, size), alu(), 59n, "")
    IO.print(">TWO IUB ambiguity codes")
    s : U32 <- random(Nat.mul(3n, size), [Cut{37792, 'a'}, Cut{54588, 'c'}, Cut{71384, 'g'}, Cut{109176, 't'}, Cut{111975, 'B'}, Cut{114774, 'D'}, Cut{117574, 'H'}, Cut{120373, 'K'}, Cut{123172, 'M'}, Cut{125972, 'N'}, Cut{128771, 'R'}, Cut{131570, 'S'}, Cut{134370, 'V'}, Cut{137169, 'W'}, Cut{139968, 'Y'}], 42, 59n, "")
    IO.print(">THREE Homo sapiens frequency")
    end : U32 <- random(Nat.mul(5n, size), [Cut{42404, 'a'}, Cut{70117, 'c'}, Cut{97767, 'g'}, Cut{139968, 't'}], s, 59n, "")
    return Unit{}

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))

def line_boundary(c: Char, tail: String) ->
    {put(c, 0n, tail) == SCon{'\n', SCon{c, tail}} : String}:
  {==}
