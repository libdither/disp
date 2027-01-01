import Base

def e(d: String, m: String, +c: Char, hit: Bool, i: Char) -> Char:
  match d m hit:
    case SCon{k, ks} SCon{v, vs} False{}:
      e(ks, vs, c, Char.is_eq(c, k), v)
    case _ _ False{}:
      c
    case _ _ _:
      i

def a(+c: Char) -> Char:
  e("ABCDGHKMNRSTUVWYabcdghkmnrstuvwy", "TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR", c, False{}, c)

def o(seq: String, col: Nat, out: String) -> String:
  match seq col:
    case SNil{} 0n:
      out
    case SNil{} _:
      SCon{'\n', out}
    case SCon{c, l} 59n:
      o(l, 0n, SCon{'\n', SCon{c, out}})
    case SCon{c, l} n:
      o(l, 1n+n, SCon{c, out})

type Mode is Data:
  Start{}
  Header{}
  AfterCR{}
  Bases{}


def j(s: String, g: Mode, seq: String, out: String) -> String:
  match s g:
    case SNil{} _:
      String.reverse(o(seq, 0n, out))
    case SCon{'\r', t} Header{}:
      j(t, AfterCR{}, seq, SCon{'\r', out})
    case SCon{'\n', t} Header{}:
      j(t, Start{}, seq, SCon{'\n', out})
    case SCon{c, t} Header{}:
      j(t, Header{}, seq, SCon{c, out})
    case SCon{'\n', t} AfterCR{}:
      j(t, Start{}, seq, SCon{'\n', out})
    case SCon{'\n', t} _:
      j(t, Start{}, seq, out)
    case SCon{'\r', t} _:
      j(t, Start{}, seq, out)
    case SCon{'>', t} Bases{}:
      j(t, Bases{}, SCon{'>', seq}, out)
    case SCon{'>', t} _:
      j(t, Header{}, "", SCon{'>', o(seq, 0n, out)})
    case SCon{c, t} _:
      j(t, Bases{}, SCon{a(c), seq}, out)

def b(h: File & Result<&1, &1, U32 & String, String>) -> IO(String):
  (f, r) = h
  do IO<String>:
    File.close(f)
    IO.pass(String, r)

def main() -> IO(Unit):
  do IO<Unit>:
    f : File <- IO.try(File, File.open("/dev/stdin", "r"))
    p : File & Result<&1, &1, U32 & String, String> <- File.read(f, 16777216)
    s : String <- b(p)
    IO.write(j(s, Start{}, "", ""))
