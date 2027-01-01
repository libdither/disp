import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 10)
    case _:
      10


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

# Shifts by 1..31 bits.
def right(a: Wide, +n: Nat) -> Wide:
  W{+hi, lo} = a
  W{U32.shrn(hi, n), U32.or(U32.shrn(lo, n), U32.shln(hi, Nat.sub(32n, n)))}

def rotate(a: Wide, +n: Nat) -> Wide:
  W{+hi, +lo} = a
  +m = Nat.sub(32n, n)
  W{U32.or(U32.shln(hi, n), U32.shrn(lo, m)), U32.or(U32.shln(lo, n), U32.shrn(hi, m))}

def hex8(x: U32) -> String:
  +s = U32.hex(x)
  String.repeat("0", Nat.sub(8n, String.length(s))) ++ s

def hex(a: Wide) -> String:
  W{hi, lo} = a
  hex8(hi) ++ hex8(lo)


def mix(+x: Wide) -> Wide:
  +y = times(xor(x, right(x, 30n)), W{3210233709, 484763065})
  +z = times(xor(y, right(y, 27n)), W{2496678331, 321982955})
  xor(z, right(z, 31n))

def digest(l: Wide, r: Wide) -> Wide:
  mix(xor(xor(l, rotate(r, 17n)), W{3518319154, 3516067075}))

type Tree is Data:
  Leaf{value: Wide}
  Fork{value: Wide, l: Tree, r: Tree}

def root(t: Tree) -> Wide:
  match t:
    case Leaf{h}:
      h
    case Fork{h, _, _}:
      h

def join(+l: Tree, +r: Tree) -> Tree:
  Fork{digest(root(l), root(r)), l, r}

def build(+depth: Nat, +i: U32) -> Tree:
  match depth:
    case 0n:
      Leaf{mix(xor(small(i), W{2654435769, 2135587861}))}
    case 1n+n:
      join(build(n, U32.shl(i)), build(n, U32.inc(U32.shl(i))))

def same(x: Wide, y: Wide) -> Bool:
  W{a, b} = x
  W{c, d} = y
  U32.is_eq(a, c) && U32.is_eq(b, d)

def verify(t: Tree) -> U32:
  match t:
    case Leaf{_}:
      1
    case Fork{h, +l, +r}:
      +a = verify(l)
      +b = verify(r)
      ok = same(h, digest(root(l), root(r))) && (a > 0 : U32) && (b > 0 : U32)
      Bool.pick(U32, ok, (1 + a + b : U32), 0)

def solve(n: U32) -> IO(Unit):
  +t = build(U32.to_nat(n), 0)
  IO.print(hex(root(t)) ++ " " ++ U32.show(verify(t)))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))

def stored_hash(l: Tree, r: Tree) ->
    {root(join(l, r)) == digest(root(l), root(r)) : Wide}:
  {==}
