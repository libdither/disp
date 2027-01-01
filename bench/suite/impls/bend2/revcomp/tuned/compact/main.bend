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

def r(xs: List<String>, q: String) -> String:
  match xs:
    case Nil{}:
      q
    case Con{s, t}:
      r(t, s ++ q)

type C is Type:
  E{f: File}
  M{f: File, s: String}

def k(f: File, s: String) -> C:
  match s:
    case SNil{}:
      E{f}
    case SCon{c, t}:
      M{f, SCon{c, t}}

def m(h: File & Result<&1, &1, U32 & String, String>) -> IO(C):
  (f, w) = h
  do IO<C>:
    s : String <- IO.pass(String, w)
    IO.pure(C, k(f, s))

def b(n: Nat, st: C, q: List<String>) -> IO(String):
  match n st:
    case _ E{f}:
      do IO<String>:
        File.close(f)
        IO.pure(String, r(q, ""))
    case 0n M{f, _}:
      do IO<String>:
        File.close(f)
        IO.pure(String, r(q, ""))
    case 1n+p M{f, s}:
      do IO<String>:
        h : File & Result<&1, &1, U32 & String, String> <- File.read(f, 4194304)
        nx : C <- m(h)
        b(p, nx, s <> q)

def main() -> IO(Unit):
  do IO<Unit>:
    f : File <- IO.try(File, File.open("/dev/stdin", "r"))
    h : File & Result<&1, &1, U32 & String, String> <- File.read(f, 4194304)
    st : C <- m(h)
    s : String <- b(1048576n, st, [])
    IO.write(j(s, Start{}, "", ""))
