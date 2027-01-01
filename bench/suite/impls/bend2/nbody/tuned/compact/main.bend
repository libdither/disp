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
  Body{pos: Vec, vel: Vec, s: F.Real}

def z6(a: Vec, b: Vec) -> Vec:
  V{x, y, z} = a
  V{u, v, w} = b
  V{F.add(x, u), F.add(y, v), F.add(z, w)}

def z0(a: Vec, b: Vec) -> Vec:
  V{x, y, z} = a
  V{u, v, w} = b
  V{F.sub(x, u), F.sub(y, v), F.sub(z, w)}

def z14(a: Vec, +m: F.Real) -> Vec:
  V{x, y, z} = a
  V{F.mul(x, m), F.mul(y, m), F.mul(z, m)}

def z15(a: Vec) -> F.Real:
  V{+x, +y, +z} = a
  F.add(F.add(F.mul(x, x), F.mul(y, y)), F.mul(z, z))

def z1(xs: +List<Body>, sum: Vec) -> Vec:
  match xs:
    case Nil{}:
      sum
    case Con{Body{_, vel, s}, z13}:
      z1(z13, z6(sum, z14(vel, s)))

def z3(pos: Vec, +s: F.Real, sum: Vec, z13: +List<Body>) -> +List<Body>:
  V{x, y, z} = sum
  vel = {V{F.div(F.neg(x), s), F.div(F.neg(y), s), F.div(F.neg(z), s)} : Vec}
  Body{pos, vel, s} <> z13

def z2(xs: +List<Body>) -> +List<Body>:
  match xs:
    case Nil{}:
      []
    case Con{Body{pos, vel, +s}, +z13}:
      z3(pos, s, z1(z13, vel), z13)

def z7(xs: +List<Body>, +p: Vec, +m: F.Real, sum: F.Real) -> F.Real:
  match xs:
    case Nil{}:
      sum
    case Con{Body{q, _, k}, z9}:
      f = F.sqrt(z15(z0(p, q)))
      z7(z9, p, m, F.sub(sum, F.div(F.mul(m, k), f)))

def i(xs: +List<Body>, e: F.Real) -> F.Real:
  match xs:
    case Nil{}:
      e
    case Con{Body{p, v, +m}, +z9}:
      o = F.mul(F.mul(F.R{False{}, 1023, 33554432, 0}, m), z15(v))
      i(z9, z7(z9, p, m, F.add(e, o)))

def dt() -> F.Real:
  F.R{False{}, 1017, 42949672, 128849019}

type Sweep is Type:
  Sweep{z16: Vec, z13: +List<Body>}

def z8(b: Body, z4: Sweep) -> Sweep:
  Sweep{v, z13} = z4
  Sweep{v, b <> z13}

def j(xs: +List<Body>, +p: Vec, v: Vec, +m: F.Real) -> Sweep:
  match xs:
    case Nil{}:
      Sweep{v, []}
    case Con{Body{+q, w, +k}, z9}:
      +d = z0(p, q)
      +r = z15(d)
      +mag = F.div(dt(), F.mul(r, F.sqrt(r)))
      a = z0(v, z14(z14(d, k), mag))
      b = z6(w, z14(z14(d, m), mag))
      z8(Body{q, b, k}, j(z9, p, a, m))


type Step is Type:
  Step{z5: +List<Body>, g: +List<Body>}

def h(p: Vec, m: F.Real, z4: Sweep, g: +List<Body>) -> Step:
  Sweep{+v, z13} = z4
  Step{z13, Body{z6(p, z14(v, dt())), v, m} <> g}

def c(n: Nat, z11: Step) -> +List<Body>:
  match n z11:
    case 1n+t Step{Con{Body{+p, v, +m}, z9}, g}:
      c(t, h(p, m, j(z9, p, v, m), g))
    case _ Step{_, g}:
      List.reverse(&2, Body, g)

def l(n: Nat, xs: +List<Body>) -> +List<Body>:
  match n:
    case 0n:
      xs
    case 1n+p:
      l(p, c(5n, Step{xs, []}))

def z10(n: U32) -> IO(Unit):

  +z12 = z2([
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
    IO.print(F.show(i(z12, F.zero())))
    IO.print(F.show(i(l(U32.to_nat(n), z12), F.zero())))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    z10(argument(args))
