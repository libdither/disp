import Base

type DNA is Type:
  DNA{bases: Array<U32>, length: U32}

def base(c: Char) -> U32:
  match c:
    case 'A':
      0
    case 'C':
      1
    case 'G':
      2
    case 'T':
      3
    case _:
      4

type Mode is Data:
  Search{}
  Skip{}
  Header{}
  Start{}
  Bases{}

def extract(+s: String, mode: Mode, +i: U32, a: Array<U32>) -> DNA:
  match s mode:
    case SNil{} _:
      DNA{a, i}
    case SCon{'>', t} Search{}:
      extract(t, Bool.pick(Mode, String.starts_with(t, "THREE"), Header{}, Skip{}), i, a)
    case SCon{'\n', t} Skip{}:
      extract(t, Search{}, i, a)
    case SCon{'\r', t} Skip{}:
      extract(t, Search{}, i, a)
    case SCon{_, t} Skip{}:
      extract(t, Skip{}, i, a)
    case SCon{'\n', t} Search{}:
      extract(t, Search{}, i, a)
    case SCon{_, t} Search{}:
      extract(t, Skip{}, i, a)
    case SCon{'\n', t} _:
      extract(t, Start{}, i, a)
    case SCon{'\r', t} _:
      extract(t, Start{}, i, a)
    case SCon{_, t} Header{}:
      extract(t, Header{}, i, a)
    case SCon{'>', _} Start{}:
      DNA{a, i}
    case SCon{c, t} _:
      +code = base(Char.to_upper(c))
      a[i] <- code
      extract(t, Bases{}, U32.add(i, Bool.to_u32((code < 4 : U32))), a)

type Count is Data:
  Count{hi: U32, lo: U32}

def increment(c: Count) -> Count:
  Count{hi, lo} = c
  +next = U32.inc(lo)
  Count{U32.add(hi, Bool.to_u32(U32.is_zero(next))), next}

def value(c: Count) -> Nat:
  Count{hi, lo} = c
  Nat.add(Nat.mul(U32.to_nat(hi), Nat.mul(65536n, 65536n)), U32.to_nat(lo))

type Bucket is Data:
  Vacant{}
  Used{key: Nat, count: Count}

type Slot is Type:
  Slot{a: Array<Bucket>, index: U32, count: Count, found: Bool}

def compare(key: Nat, i: U32, a: Array<Bucket>, bucket: Bucket) -> Slot:
  match bucket:
    case Vacant{}:
      Slot{a, i, Count{0, 0}, True{}}
    case Used{k, count}:
      Slot{a, i, count, Nat.is_eq(key, k)}

def inspect(key: Nat, i: U32, pair: Array<Bucket> & Bucket) -> Slot:
  (a, bucket) = pair
  compare(key, i, a, bucket)

def at(+i: U32, a: Array<Bucket>, key: Nat) -> Slot:
  inspect(key, i, Array.get(Bucket, a, i))

# Array indices wrap. Linear probing ends at an empty slot or equal key.
def probe(fuel: Nat, +key: Nat, slot: Slot) -> Slot:
  match fuel slot:
    case 1n+p Slot{a, i, _, False{}}:
      probe(p, key, at(U32.inc(i), a, key))
    case _ found:
      found

def lookup(+key: Nat, a: Array<Bucket>, direct: Bool) -> Slot:
  +low = U32.from_nat(key)
  hi = U32.from_nat(Nat.div(key, 65536n))
  hash = U32.mul(U32.xor(low, hi), 2654435761)
  i = Bool.pick(U32, direct, low, hash)
  probe(4294967295n, key, at(i, a, key))

def bump(key: Nat, slot: Slot) -> Array<Bucket>:
  Slot{a, i, c, _} = slot
  Array.set(Bucket, a, i, Used{key, increment(c)})

def visit(ready: Bool, +key: Nat, a: Array<Bucket>, direct: Bool) -> Array<Bucket>:
  match ready:
    case True{}:
      bump(key, lookup(key, a, direct))
    case False{}:
      a

type Read is Type:
  Read{a: Array<U32>, code: U32}

def read(pair: Array<U32> & U32) -> Read:
  (a, c) = pair
  Read{a, c}

# k <= 18, so a 36-bit rolling window fits in native Nat.
def scan(n: Nat, +i: U32, +k: U32, +limit: Nat, window: Nat, byte: Read, table: Array<Bucket>) -> Array<Bucket>:
  match n byte:
    case 0n _:
      table
    case 1n+p Read{a, c}:
      +key = ((window * 4n + U32.to_nat(c)) % limit : Nat)
      next = visit((i >= k : U32), key, table, (k <= 2 : U32))
      scan(p, U32.inc(i), k, limit, key, read(a[i]), next)

def build(dna: DNA, +k: U32, depth: Nat) -> Array<Bucket>:
  DNA{a, n} = dna
  limit = Nat.pow(4n, U32.to_nat(k))
  scan(U32.to_nat(n), 1, k, limit, 0n, read(a[0]), Array.new(Bucket, depth, Vacant{}))

def percentage(count: Nat, +total: Nat) -> String:
  +scaled = ((200000n * count + total) / (2n * total) : Nat)
  +fraction = Nat.show(Nat.mod(scaled, 1000n))
  Nat.show(Nat.div(scaled, 1000n)) ++ "." ++ String.repeat("0", Nat.sub(3n, String.length(fraction))) ++ fraction

type Row is Data:
  Row{key: String, count: Nat}

def before(x: Row, y: Row) -> Bool:
  Row{a, +i} = x
  Row{b, +j} = y
  (i > j : Nat) || (Nat.is_eq(i, j) && String.is_le(a, b))

def format(rows: +List<Row>, +total: Nat) -> String:
  match rows:
    case Nil{}:
      "\n"
    case Con{Row{key, count}, tail}:
      key ++ " " ++ percentage(count, total) ++ "\n" ++ format(tail, total)

def rows(names: List<String>, +i: U32, slot: Slot, acc: +List<Row>) -> +List<Row>:
  match names slot:
    case Nil{} _:
      acc
    case Con{name, Nil{}} Slot{_, _, count, _}:
      Row{name, value(count)} <> acc
    case Con{name, tail} Slot{a, _, count, _}:
      rows(tail, U32.inc(i), lookup(U32.to_nat(i), a, True{}), Row{name, value(count)} <> acc)

def freq(names: List<String>, table: Array<Bucket>, n: Nat) -> String:
  entries = rows(names, 1, lookup(0n, table, True{}), [])
  format(List.sort(~Row, ~before, entries), Nat.max(1n, n))

def answer(slot: Slot, pattern: String) -> String:
  Slot{_, _, count, _} = slot
  Nat.show(value(count)) ++ "\t" ++ pattern ++ "\n"

def query(dna: DNA, depth: Nat, k: U32, key: Nat, pattern: String) -> String:
  answer(lookup(key, build(dna, k, depth), False{}), pattern)

def size(dna: DNA) -> Nat:
  DNA{_, n} = dna
  U32.to_nat(n)

def code(s: String, n: Nat) -> Nat:
  match s:
    case SNil{}:
      n
    case SCon{c, t}:
      code(t, Nat.add(Nat.mul(n, 4n), U32.to_nat(base(c))))

def solve(+s: String) -> IO(Unit):
  +depth = Nat.add(1n, U32.log2(U32.from_nat(String.ends_with.len(s, 0n))))
  +n = size(extract(s, Search{}, 0, Array.new(U32, depth, 0)))
  +bits = Nat.add(2n, U32.log2(U32.from_nat(n)))
  one = freq(["A", "C", "G", "T"], build(extract(s, Search{}, 0, Array.new(U32, depth, 0)), 1, 2n), n)
  two = freq(["AA", "AC", "AG", "AT", "CA", "CC", "CG", "CT", "GA", "GC", "GG", "GT", "TA", "TC", "TG", "TT"], build(extract(s, Search{}, 0, Array.new(U32, depth, 0)), 2, 4n), Nat.sub(n, 1n))
  IO.write(one ++ two ++
    query(extract(s, Search{}, 0, Array.new(U32, depth, 0)), bits, 3, code("GGT", 0n), "GGT") ++
    query(extract(s, Search{}, 0, Array.new(U32, depth, 0)), bits, 4, code("GGTA", 0n), "GGTA") ++
    query(extract(s, Search{}, 0, Array.new(U32, depth, 0)), bits, 6, code("GGTATT", 0n), "GGTATT") ++
    query(extract(s, Search{}, 0, Array.new(U32, depth, 0)), bits, 12, code("GGTATTTTAATT", 0n), "GGTATTTTAATT") ++
    query(extract(s, Search{}, 0, Array.new(U32, depth, 0)), bits, 18, code("GGTATTTTAATTTATAGT", 0n), "GGTATTTTAATTTATAGT"))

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
    solve(s)
