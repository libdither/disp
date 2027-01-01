import Base

# Finite binary64 arithmetic for the normal range used by these workloads.
# Value = (-1)^neg * (hi * 2^27 + lo) * 2^(exp - 1024 - 52).
type Real is Data:
  R{neg: Bool, exp: U32, hi: U32, lo: U32}

def zero() -> Real:
  R{False{}, 0, 0, 0}

def one() -> Real:
  R{False{}, 1024, 33554432, 0}

def neg(a: Real) -> Real:
  R{s, e, h, l} = a
  R{Bool.not(s), e, h, l}

def scale(a: Real) -> Real:
  R{s, e, h, l} = a
  R{s, U32.inc(e), h, l}

def pack(s: Bool, e: U32, hi: U32, +lo: U32) -> Real:
  +h = U32.add(hi, U32.shrn(lo, 27n))
  +carry = U32.shrn(h, 26n)
  R{s, U32.add(e, carry), U32.shrn(h, U32.to_nat(carry)), U32.and(lo, 134217727)}

# Round the low limb, including three guard/round/sticky bits, ties to even.
def rounded(s: Bool, e: U32, h: U32, +l: U32) -> Real:
  +bits = U32.and(l, 15)
  up = (U32.and(bits, 7) > 4 : U32) || U32.is_eq(bits, 12)
  pack(s, e, h, U32.add(U32.shrn(l, 3n), Bool.to_u32(up)))

def normalize(fuel: Nat, s: Bool, +e: U32, +h: U32, +l: U32, small: Bool) -> Real:
  match fuel small:
    case 0n _:
      zero()
    case 1n+p True{}:
      +next = U32.or(U32.shl(h), U32.shrn(l, 29n))
      normalize(p, s, U32.sub(e, 1), next, U32.and(U32.shl(l), 1073741823), (next < 33554432 : U32))
    case 1n+p False{}:
      +n = U32.shrn(h, 26n)
      +shift = U32.to_nat(n)
      +tail = U32.or(U32.and(l, n), U32.shrn(l, shift))
      extra = U32.shln(U32.and(h, n), 29n)
      rounded(s, U32.add(e, n), U32.shrn(h, shift), U32.or(tail, extra))

def merge(s: Bool, e: U32, +h: U32, +l: U32, +x: U32, +y: U32, same: Bool) -> Real:
  match same:
    case True{}:
      +low = U32.add(l, y)
      top = (h + x + U32.shrn(low, 30n) : U32)
      normalize(1n, s, e, top, U32.and(low, 1073741823), False{})
    case False{}:
      +top = (h - x - Bool.to_u32((l < y : U32)) : U32)
      low = U32.and(U32.sub(l, y), 1073741823)
      normalize(57n, s, e, top, low, (top < 33554432 : U32))

def align(s: Bool, e: U32, h: U32, l: U32, +x: U32, +y: U32, same: Bool, +d: U32, wide: Bool) -> Real:
  match wide:
    case False{}:
      +k = U32.to_nat(d)
      mask = U32.sub(U32.shln(1, k), 1)
      sticky = Bool.to_u32(U32.is_ne(U32.and(y, mask), 0))
      moved = U32.and(U32.shln(x, Nat.sub(30n, k)), 1073741823)
      merge(s, e, h, l, U32.shrn(x, k), U32.or(moved, U32.or(U32.shrn(y, k), sticky)), same)
    case True{}:
      +k = U32.to_nat(U32.min(U32.sub(d, 30), 31))
      mask = U32.sub(U32.shln(1, k), 1)
      sticky = Bool.to_u32(U32.is_ne(U32.or(y, U32.and(x, mask)), 0))
      merge(s, e, h, l, 0, U32.or(U32.shrn(x, k), sticky), same)

def ordered(a: Real, b: Real) -> Real:
  R{+s, +e, h, l} = a
  R{t, f, x, y} = b
  +d = U32.sub(e, f)
  align(s, e, h, U32.shln(l, 3n), x, U32.shln(y, 3n), Bool.not(Bool.xor(s, t)), d, (d >= 30 : U32))

def less_mag(a: Real, b: Real) -> Bool:
  R{_, +e, +h, l} = a
  R{_, +f, +x, y} = b
  (e < f : U32) || (U32.is_eq(e, f) && ((h < x : U32) || (U32.is_eq(h, x) && (l < y : U32))))

def less_sign(s: Bool, t: Bool, ha: U32, hb: U32, a: Real, b: Real) -> Bool:
  match s t:
    case True{} False{}:
      Bool.not(U32.is_zero(ha) && U32.is_zero(hb))
    case False{} True{}:
      False{}
    case False{} False{}:
      less_mag(a, b)
    case True{} True{}:
      less_mag(b, a)

def less(+a: Real, +b: Real) -> Bool:
  R{s, _, ha, _} = a
  R{t, _, hb, _} = b
  less_sign(s, t, ha, hb, a, b)

def combine(a: Real, b: Real, swap: Bool) -> Real:
  match swap:
    case True{}:
      ordered(b, a)
    case False{}:
      ordered(a, b)

def add(+a: Real, +b: Real) -> Real:
  combine(a, b, less_mag(a, b))

def sub(a: Real, b: Real) -> Real:
  add(a, neg(b))

# Three base-2^18 digits keep every partial product below the 48-bit Nat limit.
def product(s: Bool, e: U32, +top: Nat, +mid: Nat, rest: Bool, upper: Bool) -> Real:
  match upper:
    case True{}:
      hi = U32.from_nat(Nat.div(top, 256n))
      low = U32.shln(U32.and(U32.from_nat(top), 255), 22n)
      sticky = Bool.to_u32(rest || U32.is_ne(U32.and(U32.from_nat(mid), 16383), 0))
      rounded(s, U32.inc(e), hi, U32.or(low, U32.or(U32.from_nat(Nat.div(mid, 16384n)), sticky)))
    case False{}:
      hi = U32.from_nat(Nat.div(top, 128n))
      low = U32.shln(U32.and(U32.from_nat(top), 127), 23n)
      sticky = Bool.to_u32(rest || U32.is_ne(U32.and(U32.from_nat(mid), 8191), 0))
      rounded(s, e, hi, U32.or(low, U32.or(U32.from_nat(Nat.div(mid, 8192n)), sticky)))

def multiply(a: Real, b: Real, z: Bool) -> Real:
  match a b z:
    case _ _ True{}:
      zero()
    case R{s, e, +h, +l} R{t, f, +x, +y} False{}:
      +a0 = U32.to_nat(U32.and(l, 262143))
      +a1 = U32.to_nat(U32.and(U32.or(U32.shln(h, 9n), U32.shrn(l, 18n)), 262143))
      +a2 = U32.to_nat(U32.shrn(h, 9n))
      +b0 = U32.to_nat(U32.and(y, 262143))
      +b1 = U32.to_nat(U32.and(U32.or(U32.shln(x, 9n), U32.shrn(y, 18n)), 262143))
      +b2 = U32.to_nat(U32.shrn(x, 9n))
      +p0 = (a0 * b0 : Nat)
      +p1 = (a1 * b0 + a0 * b1 + p0 / 262144n : Nat)
      +p2 = (a2 * b0 + a1 * b1 + a0 * b2 + p1 / 262144n : Nat)
      +p3 = (a2 * b1 + a1 * b2 + p2 / 262144n : Nat)
      +top = (a2 * b2 + p3 / 262144n : Nat)
      mid = (p3 % 262144n * 262144n + p2 % 262144n : Nat)
      tail = U32.or(U32.from_nat(p0), U32.from_nat(p1))
      product(Bool.xor(s, t), (e + f - 1024 : U32), top, mid, U32.is_ne(U32.and(tail, 262143), 0), (top >= Nat.mul(4n, 2147483648n) : Nat))

def empty(a: Real) -> Bool:
  R{_, _, h, _} = a
  U32.is_zero(h)

def mul(+a: Real, +b: Real) -> Real:
  multiply(a, b, empty(a) || empty(b))

def integer(n: U32) -> Real:
  +k = n
  +h = U32.shrn(k, 6n)
  normalize(33n, False{}, 1055, h, U32.shln(U32.and(k, 63), 24n), (h < 33554432 : U32))

# Restoring division and square root. The remainder has base 2^27 and
# the quotient has base 2^30, so its low three bits feed rounded directly.
def ge(+a: U32, b: U32, +x: U32, y: U32) -> Bool:
  (a > x : U32) || (U32.is_eq(a, x) && (b >= y : U32))

def quotient(n: Nat, s: Bool, e: U32, +a: U32, +b: U32, +x: U32, +y: U32, h: U32, +l: U32) -> Real:
  match n:
    case 0n:
      rounded(s, e, h, U32.or(l, Bool.to_u32(U32.is_ne(U32.or(a, b), 0))))
    case 1n+p:
      +bit = Bool.to_u32(ge(a, b, x, y))
      +v = (b - y * bit : U32)
      u = (a - x * bit - U32.shrn(v, 31n) : U32)
      next = U32.or(U32.shl(u), U32.and(U32.shrn(v, 26n), 1))
      q = U32.or(U32.shl(h), U32.shrn(l, 29n))
      quotient(p, s, e, next, U32.and(U32.shl(v), 134217727), x, y, q, U32.or(U32.and(U32.shl(l), 1073741823), bit))

def div(a: Real, b: Real) -> Real:
  R{s, e, +h, +l} = a
  R{t, f, +x, +y} = b
  +step = Bool.to_u32(Bool.not(ge(h, l, x, y)))
  +low = U32.shln(l, U32.to_nat(step))
  hi = U32.or(U32.shln(h, U32.to_nat(step)), U32.shrn(low, 27n))
  quotient(56n, Bool.xor(s, t), (e + 1024 - f - step : U32), hi, U32.and(low, 134217727), x, y, 0, 0)

def root(n: Nat, e: U32, +a: U32, +b: U32, +x: U32, +y: U32, +h: U32, +l: U32) -> Real:
  match n:
    case 0n:
      rounded(False{}, e, h, U32.or(l, Bool.to_u32(U32.is_ne(U32.or(a, b), 0))))
    case 1n+p:
      +u = U32.or(U32.shln(a, 2n), U32.shrn(b, 25n))
      +v = U32.or(U32.and(U32.shln(b, 2n), 134217727), U32.shrn(x, 25n))
      +test = U32.or(U32.shln(h, 5n), U32.shrn(l, 25n))
      +tail = U32.inc(U32.and(U32.shln(l, 2n), 134217727))
      +bit = Bool.to_u32(ge(u, v, test, tail))
      +rem = (v - tail * bit : U32)
      top = (u - test * bit - U32.shrn(rem, 31n) : U32)
      hi = U32.or(U32.and(U32.shln(x, 2n), 134217727), U32.shrn(y, 25n))
      q = U32.or(U32.shl(h), U32.shrn(l, 29n))
      root(p, e, top, U32.and(rem, 134217727), hi, U32.and(U32.shln(y, 2n), 134217727), q, U32.or(U32.and(U32.shl(l), 1073741823), bit))

def sqrt(a: Real) -> Real:
  R{_, +e, h, l} = a
  +odd = U32.to_nat(U32.and(e, 1))
  +lo = U32.shln(l, odd)
  hi = U32.or(U32.shln(h, odd), U32.shrn(lo, 27n))
  root(56n, U32.add(512, U32.shr(e)), 0, 0, hi, U32.and(lo, 134217727), 0, 0)

def floor_hi(ge27: Bool, +k: Nat, +h: U32, l: U32) -> Nat:
  match ge27:
    case True{}:
      U32.to_nat(U32.shrn(h, Nat.sub(k, 27n)))
    case False{}:
      hi_part = Nat.mul(U32.to_nat(h), U32.to_nat(U32.shln(1, Nat.sub(27n, k))))
      Nat.add(hi_part, U32.to_nat(U32.shrn(l, k)))

def floor_small(is_zero: Bool, e: U32, +h: U32, l: U32) -> Nat:
  match is_zero:
    case True{}:
      0n
    case False{}:
      +k = U32.to_nat(U32.sub(1076, e))
      floor_hi((k >= 27n : Nat), k, h, l)

def floor_nat(+e: U32, +h: U32, l: U32) -> Nat:
  floor_small((e < 1024 : U32) || U32.is_zero(h), e, h, l)

def fixed(a: Real) -> String:
  R{s, e, h, l} = a
  +n = floor_nat(e, h, l)
  +frac = Nat.show(Nat.mod(n, 1000000000n))
  Bool.pick(String, s, "-", "") ++ Nat.show(Nat.div(n, 1000000000n)) ++ "." ++ String.repeat("0", Nat.sub(9n, String.length(frac))) ++ frac

def show(a: Real) -> String:
  R{s, e, h, l} = a
  Bool.pick(String, s, "-", "") ++ fixed(add(mul(R{False{}, e, h, l}, integer(1000000000)), R{False{}, 1023, 33554432, 0}))
