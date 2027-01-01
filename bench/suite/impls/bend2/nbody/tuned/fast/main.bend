import Base
import ./Real.bend as F

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 1000)
    case _:
      1000

type Vec is Data:
  V{x: F.Real, y: F.Real, z: F.Real}

type Body is Data:
  Body{pos: Vec, vel: Vec, mass: F.Real}

def plus(a: Vec, b: Vec) -> Vec:
  V{x, y, z} = a
  V{u, v, w} = b
  V{F.add(x, u), F.add(y, v), F.add(z, w)}

def minus(a: Vec, b: Vec) -> Vec:
  V{x, y, z} = a
  V{u, v, w} = b
  V{F.sub(x, u), F.sub(y, v), F.sub(z, w)}

def times(a: Vec, +m: F.Real) -> Vec:
  V{x, y, z} = a
  V{F.mul(x, m), F.mul(y, m), F.mul(z, m)}

def total(a: Vec) -> F.Real:
  V{+x, +y, +z} = a
  F.add(F.add(F.mul(x, x), F.mul(y, y)), F.mul(z, z))

def momentum(xs: +List<Body>, sum: Vec) -> Vec:
  match xs:
    case Nil{}:
      sum
    case Con{Body{_, vel, mass}, tail}:
      momentum(tail, plus(sum, times(vel, mass)))

def offset_sun(pos: Vec, +mass: F.Real, sum: Vec, tail: +List<Body>) -> +List<Body>:
  V{x, y, z} = sum
  vel = {V{F.div(F.neg(x), mass), F.div(F.neg(y), mass), F.div(F.neg(z), mass)} : Vec}
  Body{pos, vel, mass} <> tail

def offset(xs: +List<Body>) -> +List<Body>:
  match xs:
    case Nil{}:
      []
    case Con{Body{pos, vel, +mass}, +tail}:
      offset_sun(pos, mass, momentum(tail, vel), tail)

def potential(xs: +List<Body>, +p: Vec, +m: F.Real, sum: F.Real) -> F.Real:
  match xs:
    case Nil{}:
      sum
    case Con{Body{q, _, k}, rest}:
      dist = F.sqrt(total(minus(p, q)))
      potential(rest, p, m, F.sub(sum, F.div(F.mul(m, k), dist)))

def energy(xs: +List<Body>, e: F.Real) -> F.Real:
  match xs:
    case Nil{}:
      e
    case Con{Body{p, v, +m}, +rest}:
      kinetic = F.mul(F.mul(F.R{False{}, 1023, 33554432, 0}, m), total(v))
      energy(rest, potential(rest, p, m, F.add(e, kinetic)))

def dt() -> F.Real:
  F.R{False{}, 1017, 42949672, 128849019}

type Sweep is Type:
  Sweep{velocity: Vec, tail: +List<Body>}

def prepend(b: Body, pair: Sweep) -> Sweep:
  Sweep{v, tail} = pair
  Sweep{v, b <> tail}


# Divide 14 bits at a time. Estimate from the high divisor limb and
# correct a possible one-unit overshoot by comparing the full product.
def digits(fuel: Nat, e: U32, +x: Nat, +y: Nat, +high: Nat, +low: Nat, q: U32, +r: U32) -> F.Real:
  match fuel:
    case 0n:
      sticky = Bool.to_u32(Nat.is_ne(high, 0n) || Nat.is_ne(low, 0n))
      F.rounded(False{}, e, q, U32.or(r, sticky))
    case 1n+p:
      +u = (high * 16384n + low / 8192n : Nat)
      +v = (low % 8192n * 16384n : Nat)
      +guess = Nat.div(u, x)
      +a = (x * guess + y * guess / 134217728n : Nat)
      b = (y * guess % 134217728n : Nat)
      over = (a > u : Nat) || (Nat.is_eq(a, u) && (b > v : Nat))
      +d = Nat.sub(guess, U32.to_nat(Bool.to_u32(over)))
      +product = Nat.mul(y, d)
      +bottom = Nat.mod(product, 134217728n)
      borrow = U32.to_nat(Bool.to_u32((v < bottom : Nat)))
      h = (u - x * d - product / 134217728n - borrow : Nat)
      l = ((134217728n + v - bottom) % 134217728n : Nat)
      next = U32.or(U32.shln(q, 14n), U32.shrn(r, 16n))
      tail = U32.or(U32.and(U32.shln(r, 14n), 1073741823), U32.from_nat(d))
      digits(p, e, x, y, h, l, next, tail)

def magnitude(numerator: F.Real, denominator: F.Real) -> F.Real:
  F.R{_, e, +h, +l} = numerator
  F.R{_, f, +x, +y} = denominator
  +half = Bool.to_u32(F.ge(h, l, x, y))
  +k = U32.to_nat(half)
  +tail = U32.shln(y, k)
  a = U32.or(U32.shln(x, k), U32.shrn(tail, 27n))
  b = U32.and(tail, 134217727)
  digits(4n, (e + 1023 + half - f : U32), U32.to_nat(a), U32.to_nat(b), U32.to_nat(h), U32.to_nat(l), 0, 0)

def interact(xs: +List<Body>, +p: Vec, v: Vec, +m: F.Real) -> Sweep:
  match xs:
    case Nil{}:
      Sweep{v, []}
    case Con{Body{+q, w, +k}, rest}:
      +d = minus(p, q)
      +r = total(d)
      +mag = magnitude(dt(), F.mul(r, F.sqrt(r)))
      a = minus(v, times(times(d, k), mag))
      b = plus(w, times(times(d, m), mag))
      prepend(Body{q, b, k}, interact(rest, p, a, m))


type Step is Type:
  Step{pending: +List<Body>, done: +List<Body>}

def drift(p: Vec, m: F.Real, pair: Sweep, done: +List<Body>) -> Step:
  Sweep{+v, tail} = pair
  Step{tail, Body{plus(p, times(v, dt())), v, m} <> done}

def advance(n: Nat, state: Step) -> +List<Body>:
  match n state:
    case 1n+t Step{Con{Body{+p, v, +m}, rest}, done}:
      advance(t, drift(p, m, interact(rest, p, v, m), done))
    case _ Step{_, done}:
      List.reverse(&2, Body, done)

def iterate(n: Nat, xs: +List<Body>) -> +List<Body>:
  match n:
    case 0n:
      xs
    case 1n+p:
      iterate(p, advance(5n, Step{xs, []}))

def solve(n: U32) -> IO(Unit):
  # Binary64 constants, with velocities in years and masses in solar units.
  +system = offset([
    Body{V{F.zero(), F.zero(), F.zero()},
      V{F.zero(), F.zero(), F.zero()}, F.R{False{}, 1029, 41396121, 29246942}},
    Body{V{F.R{False{}, 1026, 40612870, 71096620}, F.R{True{}, 1024, 38933880, 2087804}, F.R{True{}, 1020, 55631661, 69594096}},
      V{F.R{False{}, 1023, 40689875, 60017852}, F.R{False{}, 1025, 47177310, 92116123}, F.R{True{}, 1018, 54156019, 39454485}}, F.R{False{}, 1019, 40473275, 27997144}},
    Body{V{F.R{False{}, 1027, 34994616, 53660263}, F.R{False{}, 1026, 34601318, 31326640}, F.R{True{}, 1022, 54159996, 32196220}},
      V{F.R{True{}, 1024, 33915959, 8885314}, F.R{False{}, 1024, 61259063, 119508755}, F.R{False{}, 1017, 36145419, 118563764}}, F.R{False{}, 1017, 48474401, 84395575}},
    Body{V{F.R{False{}, 1027, 54082905, 111663567}, F.R{True{}, 1027, 63380762, 103179902}, F.R{True{}, 1021, 59943671, 103120288}},
      V{F.R{False{}, 1024, 36332437, 26287087}, F.R{False{}, 1023, 58298343, 106216389}, F.R{True{}, 1017, 46525823, 49430140}}, F.R{False{}, 1014, 59226707, 83107507}},
    Body{V{F.R{False{}, 1027, 64507125, 17127210}, F.R{True{}, 1028, 54356742, 63480352}, F.R{False{}, 1021, 48119410, 61596992}},
      V{F.R{False{}, 1023, 65705666, 106544202}, F.R{False{}, 1023, 39909574, 29686691}, F.R{True{}, 1019, 37318923, 7759350}}, F.R{False{}, 1015, 34938474, 51878316}}])
  do IO<Unit>:
    IO.print(F.show(energy(system, F.zero())))
    IO.print(F.show(energy(iterate(U32.to_nat(n), system), F.zero())))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
