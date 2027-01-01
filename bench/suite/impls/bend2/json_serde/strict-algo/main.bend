import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 50)
    case _:
      50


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

def item(+i: U32) -> String:
  +id = U32.show(i)
  active = Bool.pick(String, U32.is_even(i), "true", "false")
  opt = Bool.pick(String, U32.is_zero(U32.mod(i, 5)), "null", U32.show(((i * 17 + 3) % 1000 : U32)))
  score = U32.show(((i * 37 + 11) % 10000 : U32))
  tags = U32.show(U32.mod(i, 7)) ++ "," ++ U32.show(U32.mod(U32.inc(i), 7)) ++ "," ++ U32.show(U32.mod(U32.add(i, 2), 7))
  "{\"id\":" ++ id ++ ",\"active\":" ++ active ++ ",\"name\":\"item_" ++ id ++ "\",\"tags\":[" ++ tags ++ "],\"meta\":{\"score\":" ++ score ++ ",\"opt\":" ++ opt ++ "}}"

def generate(+n: Nat, suffix: String) -> String:
  match n:
    case 0n:
      "{\"items\":[" ++ suffix
    case 1n+p:
      sep = Bool.pick(String, Nat.is_eq(p, 0n), "", ",")
      generate(p, sep ++ item(U32.from_nat(p)) ++ suffix)

type Json is Data:
  Null{}
  Flag{value: Bool}
  Number{value: U32}
  JText{s: String}
  Object{fields: Json}
  ArrayOf{items: Json}
  Cell{key: String, value: Json, tail: Json}
  End{}

type Parsed is Type:
  Parsed{node: Json, rest: String}

def quoted(s: String, acc: String) -> Parsed:
  match s:
    case SCon{'"', tail}:
      Parsed{JText{String.reverse(acc)}, tail}
    case SCon{c, tail}:
      quoted(tail, SCon{c, acc})
    case _:
      Parsed{End{}, ""}

def number(s: String, +acc: U32, digit: Bool) -> Parsed:
  match s digit:
    case SCon{Chr{c}, SCon{+d, rest}} True{}:
      number(SCon{d, rest}, (acc * 10 + c - 48 : U32), Char.is_digit(d))
    case SCon{Chr{c}, SNil{}} True{}:
      Parsed{Number{(acc * 10 + c - 48 : U32)}, ""}
    case rest _:
      Parsed{Number{acc}, rest}

# Recursive descent for the generated ASCII grammar. Members and elements
# share the same list parser. A Cell retains the original key order.
type Request is Type:
  Value{s: String}
  Children{s: String}
  Field{key: Parsed}
  More{key: String, head: Parsed}

def container(obj: Bool, result: Parsed) -> Parsed:
  Parsed{+nodes, rest} = result
  Parsed{Bool.pick(Json, obj, Object{nodes}, ArrayOf{nodes}), rest}

def cons(key: String, value: Json, result: Parsed) -> Parsed:
  Parsed{tail, rest} = result
  Parsed{Cell{key, value, tail}, rest}

def parse(+fuel: Nat, req: Request) -> Parsed:
  match fuel req:
    case 0n _:
      Parsed{End{}, ""}
    case 1n+p Value{SCon{'{', t}}:
      container(True{}, parse(p, Children{t}))
    case 1n+p Value{SCon{'[', t}}:
      container(False{}, parse(p, Children{t}))
    case 1n+p Value{SCon{'"', t}}:
      quoted(t, "")
    case 1n+p Value{SCon{'n', t}}:
      Parsed{Null{}, String.drop(t, 3n)}
    case 1n+p Value{SCon{'t', t}}:
      Parsed{Flag{True{}}, String.drop(t, 3n)}
    case 1n+p Value{SCon{'f', t}}:
      Parsed{Flag{False{}}, String.drop(t, 4n)}
    case 1n+p Value{s}:
      number(s, 0, True{})
    case 1n+p Children{SCon{']', t}}:
      Parsed{End{}, t}
    case 1n+p Children{SCon{'}', t}}:
      Parsed{End{}, t}
    case 1n+p Children{SCon{',', t}}:
      parse(p, Children{t})
    case 1n+p Children{SCon{'"', t}}:
      parse(p, Field{quoted(t, "")})
    case 1n+p Children{s}:
      parse(p, More{"", parse(p, Value{s})})
    case 1n+p Field{Parsed{JText{key}, SCon{':', t}}}:
      parse(p, More{key, parse(p, Value{t})})
    case 1n+p More{key, Parsed{v, t}}:
      cons(key, v, parse(p, Children{t}))
    case _ _:
      Parsed{End{}, ""}

type Stats is Data:
  Stats{count: Nat, sum: Wide}

def combine(a: Stats, b: Stats) -> Stats:
  Stats{i, x} = a
  Stats{j, y} = b
  Stats{Nat.add(i, j), plus(x, y)}

def walk(node: Json) -> Stats:
  match node:
    case End{}:
      Stats{0n, small(0)}
    case Cell{_, v, t}:
      combine(walk(v), walk(t))
    case Number{n}:
      Stats{1n, small(n)}
    case ArrayOf{items}:
      combine(Stats{1n, small(0)}, walk(items))
    case Object{fields}:
      combine(Stats{1n, small(0)}, walk(fields))
    case _:
      Stats{1n, small(0)}

def serialize(node: Json, rest: String, comma: Bool) -> String:
  match node:
    case End{}:
      rest
    case Cell{+key, v, t}:
      sep = Bool.pick(String, comma, ",", "")
      prefix = Bool.pick(String, String.is_empty(key), "", "\"" ++ key ++ "\":")
      sep ++ prefix ++ serialize(v, serialize(t, rest, True{}), False{})
    case Number{n}:
      U32.show(n) ++ rest
    case Null{}:
      "null" ++ rest
    case Flag{b}:
      Bool.pick(String, b, "true", "false") ++ rest
    case JText{s}:
      "\"" ++ s ++ "\"" ++ rest
    case Object{fields}:
      "{" ++ serialize(fields, "}" ++ rest, False{})
    case ArrayOf{items}:
      "[" ++ serialize(items, "]" ++ rest, False{})


def report(n: Nat, h: Wide, stats: Stats) -> IO(Unit):
  Stats{count, W{hi, lo}} = stats
  sum = Nat.add(Nat.mul(U32.to_nat(hi), Nat.mul(65536n, 65536n)), U32.to_nat(lo))
  IO.print(Nat.show(n) ++ " " ++ Nat.show(count) ++ " " ++ Nat.show(sum) ++ " " ++ hex(h))

def digest(s: String, n: Nat, h: Wide, stats: Stats) -> IO(Unit):
  match s:
    case SNil{}:
      report(n, h, stats)
    case SCon{Chr{c}, t}:
      digest(t, 1n+n, hash(h, small(c)), stats)

def check(equal: Bool, text: String, stats: Stats) -> IO(Unit):
  match equal:
    case True{}:
      digest(text, 0n, W{3421674724, 2216829733}, stats)
    case False{}:
      IO.die(Unit, 1, "roundtrip mismatch")

def roundtrip(s: String, result: Parsed) -> IO(Unit):
  Parsed{+tree, rest} = result
  stats = walk(tree)
  +text = serialize(tree, "", False{})
  check(String.is_empty(rest) && String.eq(s, text), text, stats)

def solve(+n: U32) -> IO(Unit):
  +s = generate(U32.to_nat(n), "],\"count\":" ++ U32.show(n) ++ "}")
  roundtrip(s, parse(4294967295n, Value{s}))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
