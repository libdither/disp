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

def join_rev(xs: List<String>, acc: String) -> String:
  match xs:
    case Nil{}:
      acc
    case Con{s, t}:
      join_rev(t, s ++ acc)

type Chunk is Type:
  End{file: File}
  More{file: File, text: String}

def mk_chunk(f: File, s: String) -> Chunk:
  match s:
    case SNil{}:
      End{f}
    case SCon{c, t}:
      More{f, SCon{c, t}}

def read_got(pair: File & Result<&1, &1, U32 & String, String>) -> IO(Chunk):
  (f, r) = pair
  do IO<Chunk>:
    s : String <- IO.pass(String, r)
    IO.pure(Chunk, mk_chunk(f, s))

def read_loop(fuel: Nat, st: Chunk, acc: List<String>) -> IO(String):
  match fuel st:
    case _ End{f}:
      do IO<String>:
        File.close(f)
        IO.pure(String, join_rev(acc, ""))
    case 0n More{f, _}:
      do IO<String>:
        File.close(f)
        IO.pure(String, join_rev(acc, ""))
    case 1n+p More{f, text}:
      do IO<String>:
        pair : File & Result<&1, &1, U32 & String, String> <- File.read(f, 4194304)
        next : Chunk <- read_got(pair)
        read_loop(p, next, text <> acc)

def main() -> IO(Unit):
  do IO<Unit>:
    f : File <- IO.try(File, File.open("/dev/stdin", "r"))
    pair : File & Result<&1, &1, U32 & String, String> <- File.read(f, 4194304)
    first : Chunk <- read_got(pair)
    s : String <- read_loop(1048576n, first, [])
    IO.write(scan(s, Start{}, "", ""))
