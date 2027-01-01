import Base

def base(c: Char) -> U32:
  match c:
    case 'a':
      0
    case 'c':
      1
    case 'g':
      2
    case 't':
      3
    case _:
      4

# Collapse the three XOR bits of each position into one mismatch bit.
def classify(+d: U32, reverse: Bool) -> U32:
  +mask = U32.and(U32.or(d, U32.or(U32.shr(d), U32.shrn(d, 2n))), 2396745)
  +pos = U32.div(U32.from_nat(U32.ctz(mask)), 3)
  id = Bool.pick(U32, reverse, U32.inc(pos), U32.sub(8, pos))
  many = U32.is_ne(U32.and(mask, U32.sub(mask, 1)), 0)
  Bool.pick(U32, many, 9, Bool.pick(U32, U32.is_zero(d), 0, id))

def index(+window: U32) -> U32:
  a = classify(U32.xor(window, 599552), False{})
  b = classify(U32.xor(window, 7176779), True{})
  Bool.pick(U32, U32.is_zero(U32.and(window, 9586980)), U32.min(a, b), 9)

def increment(+id: U32, at: U32, read: Array<U32> & U32) -> Array<U32>:
  (a, old) = read
  a[id] <- U32.inc(old)
  a[U32.add(16, id)] <- U32.add(at, 8)
  a

def update(ok: Bool, id: U32, +at: U32, read: Array<U32> & U32) -> Array<U32>:
  match ok:
    case False{}:
      Pair.fst(Array<U32>, U32, read)
    case True{}:
      increment(id, at, read)

def test(+id: U32, +at: U32, read: Array<U32> & U32) -> Array<U32>:
  (a, first) = read
  update((at >= first : U32), id, at, a[id])

def count(+id: U32, at: U32, a: Array<U32>, hit: Bool) -> Array<U32>:
  match hit:
    case True{}:
      test(id, at, a[U32.add(16, id)])
    case False{}:
      a

type Scan is Type:
  Scan{data: Array<U32>, n: U32, counts: Array<U32>}

def has_nl(s: String) -> Bool:
  match s:
    case SNil{}:
      False{}
    case SCon{'\n', _}:
      True{}
    case SCon{_, t}:
      has_nl(t)

def strip(s: String, header: Bool, +i: U32, +w: U32, data: Array<U32>, counts: Array<U32>) -> Scan:
  match s header:
    case SNil{} _:
      Scan{data, i, counts}
    case SCon{'\n', tail} _:
      strip(tail, False{}, i, w, data, counts)
    case SCon{'>', +tail} False{}:
      +h = has_nl(tail)
      +keep = Bool.not(h)
      +w2 = Bool.pick(U32, h, w, U32.and(U32.or(U32.shln(w, 3n), 4), 16777215))
      +id = index(w2)
      data[i] <- 62
      strip(tail, h, U32.add(i, Bool.to_u32(keep)), w2, data, count(id, i, counts, keep && (id < 9 : U32)))
    case SCon{_, tail} True{}:
      strip(tail, True{}, i, w, data, counts)
    case SCon{+c, tail} False{}:
      +window = U32.and(U32.or(U32.shln(w, 3n), base(Char.to_lower(c))), 16777215)
      +id = index(window)
      data[i] <- Char.to_u32(c)
      strip(tail, False{}, U32.inc(i), window, data, count(id, i, counts, (id < 9 : U32)))

# Fixed patterns are recognized at their last byte. Undo the prefix
# already copied, then replace it and reset the rolling window.
type Buffer is Type:
  Buf{data: Array<U32>, len: U32, window: U32, start: U32}

def put(a: Array<U32>, +i: U32, w: U32, mark: U32, c: U32) -> Buffer:
  a[i] <- c
  Buf{a, U32.inc(i), w, mark}

def replace(hit: Bool, a: Array<U32>, +i: U32, +w: U32, c: U32, back: U32, digit: U32) -> Buffer:
  match hit:
    case False{}:
      put(a, i, w, 0, c)
    case True{}:
      +j = U32.sub(i, back)
      a[j] <- 60
      a[U32.inc(j)] <- digit
      put(a, U32.add(j, 2), 0, 0, 62)

def delimited(tag: Bool, +c: U32, a: Array<U32>, +i: U32, +mark: U32, close: Bool, open: Bool) -> Buffer:
  match tag close open:
    case True{} True{} _:
      put(a, U32.sub(mark, 1), 0, 0, 124)
    case False{} True{} _:
      put(a, U32.sub(mark, 1), 0, 0, 45)
    case _ _ True{}:
      put(a, i, 0, U32.inc(i), c)
    case _ _ _:
      put(a, i, 0, mark, c)

def feed(pass: Nat, +c: U32, state: Buffer) -> Buffer:
  match pass state:
    case 0n Buf{a, i, last, _}:
      +w = U32.or(U32.shln(last, 8n), c)
      replace(U32.is_eq(w, 1950900558) || U32.is_eq(w, 1950900596), a, i, w, c, 3, 52)
    case 1n Buf{a, i, last, _}:
      +w = U32.and(U32.or(U32.shln(last, 8n), c), 16777215)
      replace(U32.is_eq(w, 6377028) || U32.is_eq(w, 6512974) || U32.is_eq(w, 4743492) || U32.is_eq(w, 4743507) || U32.is_eq(w, 5726547), a, i, w, c, 2, 51)
    case 2n Buf{a, i, last, _}:
      +w = U32.and(U32.or(U32.shln(last, 8n), c), 65535)
      replace(U32.is_eq(w, 24910) || U32.is_eq(w, 24915) || U32.is_eq(w, 24948) || U32.is_eq(w, 16985), a, i, w, c, 1, 50)
    case 3n Buf{a, i, _, +mark}:
      close = U32.is_eq(c, 62) && U32.is_ne(mark, 0)
      open = U32.is_eq(c, 60) && U32.is_zero(mark)
      delimited(True{}, c, a, i, mark, close, open)
    case _ Buf{a, +i, _, +mark}:
      +bar = U32.is_eq(c, 124)
      close = bar && U32.is_ne(mark, 0) && (i > mark : U32)
      delimited(False{}, c, a, i, mark, close, bar)

type Buffers is Type:
  Buffers{src: Array<U32>, dst: Array<U32>, n: U32}

type Byte is Type:
  Byte{src: Array<U32>, code: U32}

def read(pair: Array<U32> & U32) -> Byte:
  (a, c) = pair
  Byte{a, c}

def swap(src: Array<U32>, state: Buffer) -> Buffers:
  Buf{dst, n, _, _} = state
  Buffers{dst, src, n}

def run(n: Nat, +pass: Nat, +i: U32, byte: Byte, state: Buffer) -> Buffers:
  match n byte:
    case 0n Byte{src, _}:
      swap(src, state)
    case 1n+p Byte{src, c}:
      run(p, pass, U32.inc(i), read(src[i]), feed(pass, c, state))

def transform(pass: Nat, buffers: Buffers) -> Buffers:
  Buffers{src, dst, n} = buffers
  run(U32.to_nat(n), pass, 1, read(src[0]), Buf{dst, 0, 0, 0})

def length(buffers: Buffers) -> U32:
  Buffers{_, _, n} = buffers
  n

def lines(patterns: List<String>, +i: U32, byte: Byte) -> String:
  match patterns byte:
    case Nil{} _:
      ""
    case Con{pattern, tail} Byte{a, count}:
      pattern ++ " " ++ U32.show(count) ++ "\n" ++ lines(tail, U32.inc(i), read(a[i]))

def solve(result: Scan, size: U32, depth: Nat) -> IO(Unit):
  Scan{data, +n, counts} = result
  start = {Buffers{data, Array.new(U32, depth, 0), n} : Buffers}
  end = length(transform(4n, transform(3n, transform(2n, transform(1n, transform(0n, start))))))
  IO.print(lines(["agggtaaa|tttaccct", "[cgt]gggtaaa|tttaccc[acg]", "a[act]ggtaaa|tttacc[agt]t", "ag[act]gtaaa|tttac[agt]ct", "agg[act]taaa|ttta[agt]cct", "aggg[acg]aaa|ttt[cgt]ccct", "agggt[cgt]aa|tt[acg]accct", "agggta[cgt]a|t[acg]taccct", "agggtaa[cgt]|[acg]ttaccct"], 1, read(counts[0])) ++ "\n" ++ U32.show(size) ++ "\n" ++ U32.show(n) ++ "\n" ++ U32.show(end))

def solve_input(+s: String) -> IO(Unit):
  +size = U32.from_nat(String.ends_with.len(s, 0n))
  # The third pass can expand two bytes into three. Leave room in both arrays.
  +depth = Nat.add(2n, U32.log2(size))
  solve(strip(s, False{}, 0, 16777215, Array.new(U32, depth, 0), [0 : U32*32n]), size, depth)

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
    solve_input(s)
