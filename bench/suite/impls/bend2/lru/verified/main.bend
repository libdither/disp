import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 2000)
    case _:
      2000


type Wide is Data:
  W{hi: U32, lo: U32}

def small(x: U32) -> Wide:
  W{0, x}

def plus(a: Wide, b: Wide) -> Wide:
  W{ah, +al} = a
  W{bh, bl} = b
  +lo = (al + bl : U32)
  W{(ah + bh + Bool.to_u32((lo < al : U32)) : U32), lo}

def xor(a: Wide, b: Wide) -> Wide:
  W{ah, al} = a
  W{bh, bl} = b
  W{U32.xor(ah, bh), U32.xor(al, bl)}

# High half of a 32-by-32 product. Each partial sum fits in U32.
def high(+a: U32, +b: U32) -> U32:
  +x = U32.and(a, 65535)
  +y = U32.shrn(a, 16n)
  +u = U32.and(b, 65535)
  +v = U32.shrn(b, 16n)
  +mid = (y * u + U32.shrn(U32.mul(x, u), 16n) : U32)
  carry = U32.shrn((x * v + U32.and(mid, 65535) : U32), 16n)
  (y * v + U32.shrn(mid, 16n) + carry : U32)

def times(a: Wide, b: Wide) -> Wide:
  W{ah, +al} = a
  W{bh, +bl} = b
  W{(high(al, bl) + ah * bl + bh * al : U32), U32.mul(al, bl)}

def hex8(x: U32) -> String:
  +s = U32.hex(x)
  String.repeat("0", Nat.sub(8n, String.length(s))) ++ s

def hex(a: Wide) -> String:
  W{hi, lo} = a
  hex8(hi) ++ hex8(lo)


def hash(h: Wide, word: Wide) -> Wide:
  times(xor(h, word), W{256, 435})

# A circular doubly linked list. 512 is the sentinel. Banks at offsets
# 0, 1024, 2048 and 3072 hold prev, next, value and membership.
def link(a: Array<U32>, +x: U32, +y: U32) -> Array<U32>:
  a[U32.add(1024, x)] <- y
  a[y] <- x

def bypass(prev: U32, read: Array<U32> & U32) -> Array<U32>:
  (a, next) = read
  link(a, prev, next)

def unlink_next(+k: U32, read: Array<U32> & U32) -> Array<U32>:
  (a, prev) = read
  a[U32.add(3072, k)] <- 0
  bypass(prev, a[U32.add(1024, k)])

def unlink(+k: U32, a: Array<U32>) -> Array<U32>:
  unlink_next(k, a[k])

def evict(read: Array<U32> & U32) -> Array<U32>:
  (a, tail) = read
  unlink(tail, a)

def prepare(present: Bool, full: Bool, key: U32, a: Array<U32>) -> Array<U32>:
  match present full:
    case True{} _:
      unlink(key, a)
    case False{} True{}:
      evict(a[512])
    case False{} False{}:
      a

def front(+key: U32, val: U32, read: Array<U32> & U32) -> Array<U32>:
  (a, first) = read
  a[U32.add(2048, key)] <- val
  a[U32.add(3072, key)] <- 1
  link(link(a, 512, key), key, first)

type Cache is Type:
  Cache{data: Array<U32>, size: U32, hits: U32, misses: U32, drops: U32, sum: Wide}

type Entry is Type:
  Entry{a: Array<U32>, value: U32}

def entry(read: Array<U32> & U32) -> Entry:
  (a, x) = read
  Entry{a, x}

def access(get: Bool, present: Bool, +key: U32, value: U32, +size: U32, hits: U32, misses: U32, drops: U32, sum: Wide, read: Entry) -> Cache:
  match get present read:
    case True{} False{} Entry{a, _}:
      Cache{a, size, hits, U32.inc(misses), drops, hash(sum, small(U32.inc(key)))}
    case True{} True{} Entry{a, prior}:
      +old = prior
      a = unlink(key, a)
      Cache{front(key, old, a[1536]), size, U32.inc(hits), misses, drops, hash(sum, small(old))}
    case False{} +exists Entry{a, _}:
      +full = U32.is_eq(size, 256)
      a = prepare(exists, full, key, a)
      used = U32.add(size, Bool.to_u32(Bool.not(exists || full)))
      lost = U32.add(drops, Bool.to_u32(Bool.not(exists) && full))
      Cache{front(key, value, a[1536]), used, hits, misses, lost, sum}

def probe(get: Bool, +key: U32, val: U32, size: U32, hits: U32, misses: U32, drops: U32, sum: Wide, read: Array<U32> & U32) -> Cache:
  (a, present) = read
  access(get, U32.is_eq(present, 1), key, val, size, hits, misses, drops, sum, entry(a[U32.add(2048, key)]))

def step(s: Wide, index: U32, cache: Cache) -> Cache:
  W{+hi, +lo} = s
  Cache{a, size, hits, misses, drops, sum} = cache
  +key = U32.and(U32.shrn(lo, 16n), 511)
  value = U32.xor(U32.or(U32.shrn(lo, 8n), U32.shln(hi, 24n)), index)
  probe(((hi % 10) < 6 : U32), key, value, size, hits, misses, drops, sum, a[U32.add(3072, key)])

type Cursor is Type:
  Cursor{next: Entry, word: Wide}

def next_key(+key: U32, read: Array<U32> & U32) -> Cursor:
  (a, value) = read
  Cursor{entry(a[U32.add(1024, key)]), W{key, value}}

def walk(n: Nat, sum: Wide, pair: Cursor) -> Wide:
  match n pair:
    case 0n Cursor{_, word}:
      hash(sum, word)
    case 1n+p Cursor{Entry{a, id}, word}:
      +key = id
      walk(p, hash(sum, word), next_key(key, a[U32.add(2048, key)]))

def finish(n: Nat, sum: Wide, read: Entry) -> Wide:
  match n read:
    case 0n _:
      sum
    case 1n+p Entry{a, id}:
      +key = id
      walk(p, sum, next_key(key, a[U32.add(2048, key)]))

def report(cache: Cache) -> IO(Unit):
  Cache{a, +size, hits, misses, drops, sum} = cache
  h = finish(U32.to_nat(size), sum, entry(a[1536]))
  IO.print(U32.show(hits) ++ " " ++ U32.show(misses) ++ " " ++ U32.show(drops) ++ " " ++ U32.show(size) ++ " " ++ hex(h))

def loop(n: Nat, +i: U32, s: Wide, cache: Cache) -> IO(Unit):
  match n:
    case 0n:
      report(cache)
    case 1n+p:
      +next = plus(times(s, W{1481765933, 1284865837}), W{335903614, 4150755663})
      loop(p, U32.inc(i), next, step(next, i, cache))

def solve(n: U32) -> IO(Unit):
  a = link([0 : U32*4096n], 512, 512)
  loop(U32.to_nat(n), 0, W{305419896, 2596069104}, Cache{a, 0, 0, 0, 0, W{3421674724, 2216829733}})

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))

def miss(a: Array<U32>, k: U32, v: U32, n: U32, h: U32, m: U32, d: U32, s: Wide, old: U32) ->
    {access(True{}, False{}, k, v, n, h, m, d, s, Entry{a, old}) ==
     Cache{a, n, h, U32.inc(m), d, hash(s, small(U32.inc(k)))} : Cache}:
  {==}
