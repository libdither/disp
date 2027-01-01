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

def pick(iub: Bool, +s: U32) -> Char:
  match iub:
    case True{}:
      Bool.pick(Char, (s < 37792 : U32), 'a', Bool.pick(Char, (s < 54588 : U32), 'c', Bool.pick(Char, (s < 71384 : U32), 'g', Bool.pick(Char, (s < 109176 : U32), 't', Bool.pick(Char, (s < 111975 : U32), 'B', Bool.pick(Char, (s < 114774 : U32), 'D', Bool.pick(Char, (s < 117574 : U32), 'H', Bool.pick(Char, (s < 120373 : U32), 'K', Bool.pick(Char, (s < 123172 : U32), 'M', Bool.pick(Char, (s < 125972 : U32), 'N', Bool.pick(Char, (s < 128771 : U32), 'R', Bool.pick(Char, (s < 131570 : U32), 'S', Bool.pick(Char, (s < 134370 : U32), 'V', Bool.pick(Char, (s < 137169 : U32), 'W', 'Y'))))))))))))))
    case False{}:
      Bool.pick(Char, (s < 42404 : U32), 'a', Bool.pick(Char, (s < 70117 : U32), 'c', Bool.pick(Char, (s < 97767 : U32), 'g', 't')))

def random(n: Nat, +table: Bool, seed: U32, +line: Nat, out: String) -> IO(U32):
  match n:
    case 0n:
      do IO<U32>:
        finish(line, out)
        return seed
    case 1n+p:
      +s = next(seed)
      c = pick(table, s)
      random(p, table, s, reset(line), put(c, line, out))

def solve(n: U32) -> IO(Unit):
  +size = U32.to_nat(n)
  do IO<Unit>:
    IO.print(">ONE Homo sapiens alu")
    repeat(Nat.mul(2n, size), alu(), 59n, "")
    IO.print(">TWO IUB ambiguity codes")
    s : U32 <- random(Nat.mul(3n, size), True{}, 42, 59n, "")
    IO.print(">THREE Homo sapiens frequency")
    end : U32 <- random(Nat.mul(5n, size), False{}, s, 59n, "")
    return Unit{}

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
