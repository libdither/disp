import Base

def complement(c: Char) -> Char:
  match c:
    case 'A':
      'T'
    case 'B':
      'V'
    case 'C':
      'G'
    case 'D':
      'H'
    case 'G':
      'C'
    case 'H':
      'D'
    case 'K':
      'M'
    case 'M':
      'K'
    case 'N':
      'N'
    case 'R':
      'Y'
    case 'S':
      'S'
    case 'T':
      'A'
    case 'U':
      'A'
    case 'V':
      'B'
    case 'W':
      'W'
    case 'Y':
      'R'
    case 'a':
      'T'
    case 'b':
      'V'
    case 'c':
      'G'
    case 'd':
      'H'
    case 'g':
      'C'
    case 'h':
      'D'
    case 'k':
      'M'
    case 'm':
      'K'
    case 'n':
      'N'
    case 'r':
      'Y'
    case 's':
      'S'
    case 't':
      'A'
    case 'u':
      'A'
    case 'v':
      'B'
    case 'w':
      'W'
    case 'y':
      'R'
    case other:
      other

def wrap(seq: String, col: Nat, out: String) -> String:
  match seq col:
    case SNil{} 0n:
      out
    case SNil{} _:
      SCon{'\n', out}
    case SCon{c, tail} 59n:
      wrap(tail, 0n, SCon{'\n', SCon{c, out}})
    case SCon{c, tail} n:
      wrap(tail, 1n+n, SCon{c, out})

type Mode is Data:
  Start{}
  Header{}
  AfterCR{}
  Bases{}

# Build the sequence in reverse, but preserve each header's original terminator.
def scan(s: String, mode: Mode, seq: String, out: String) -> String:
  match s mode:
    case SNil{} _:
      String.reverse(wrap(seq, 0n, out))
    case SCon{'\r', t} Header{}:
      scan(t, AfterCR{}, seq, SCon{'\r', out})
    case SCon{'\n', t} Header{}:
      scan(t, Start{}, seq, SCon{'\n', out})
    case SCon{c, t} Header{}:
      scan(t, Header{}, seq, SCon{c, out})
    case SCon{'\n', t} AfterCR{}:
      scan(t, Start{}, seq, SCon{'\n', out})
    case SCon{'\n', t} _:
      scan(t, Start{}, seq, out)
    case SCon{'\r', t} _:
      scan(t, Start{}, seq, out)
    case SCon{'>', t} Bases{}:
      scan(t, Bases{}, SCon{'>', seq}, out)
    case SCon{'>', t} _:
      scan(t, Header{}, "", SCon{'>', wrap(seq, 0n, out)})
    case SCon{c, t} _:
      scan(t, Bases{}, SCon{complement(c), seq}, out)

def input(pair: File & Result<&1, &1, U32 & String, String>) -> IO(String):
  (f, r) = pair
  do IO<String>:
    File.close(f)
    IO.pass(String, r)

def main() -> IO(Unit):
  do IO<Unit>:
    f : File <- IO.try(File, File.open("/dev/stdin", "r"))
    p : File & Result<&1, &1, U32 & String, String> <- File.read(f, 16777216)
    s : String <- input(p)
    IO.write(scan(s, Start{}, "", ""))
