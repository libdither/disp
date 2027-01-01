import Base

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

def odd(a: Wide) -> Wide:
  W{hi, lo} = a
  W{hi, U32.or(lo, 1)}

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
def left(a: Wide, +n: Nat) -> Wide:
  W{hi, +lo} = a
  W{U32.or(U32.shln(hi, n), U32.shrn(lo, Nat.sub(32n, n))), U32.shln(lo, n)}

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

def decimal(s: String, acc: Wide) -> Wide:
  match s:
    case SNil{}:
      acc
    case SCon{Chr{c}, rest}:
      decimal(rest, plus(times(acc, small(10)), small(U32.sub(c, 48))))

def seed(args: List<String>) -> Wide:
  match args:
    case Con{_, Con{s, _}}:
      decimal(s, small(0))
    case _:
      small(1)

def low(a: Wide) -> U32:
  W{_, lo} = a
  lo
