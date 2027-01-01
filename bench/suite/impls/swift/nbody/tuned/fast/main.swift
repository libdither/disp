import Glibc

typealias Vector = SIMD4<Double>

struct Body {
    var p, v: Vector
    let mass: Double
}

func squared(_ v: Vector) -> Double {
    let squares = v * v
    return squares[0] + squares[1] + squares[2]
}

func energy(_ bodies: [Body]) {
    var total = 0.0
    for (i, a) in bodies.enumerated() {
        total += 0.5 * a.mass * squared(a.v)
        for b in bodies[(i + 1)...] {
            total -= a.mass * b.mass / squared(a.p - b.p).squareRoot()
        }
    }
    _ = withVaList([total]) { vprintf("%.9f\n", $0) }
}

@inline(__always)
func interact(_ a: inout Body, _ b: inout Body) {
    let delta = a.p - b.p
    let d2 = squared(delta)
    let mag = 0.01 / (d2 * d2.squareRoot())
    a.v -= (delta * b.mass) * mag
    b.v += (delta * a.mass) * mag
}

func advance(_ bodies: [Body], _ steps: Int) -> [Body] {
    var a = bodies[0], b = bodies[1], c = bodies[2], d = bodies[3], e = bodies[4]
    for _ in 0..<steps {
        interact(&a, &b)
        interact(&a, &c)
        interact(&a, &d)
        interact(&a, &e)
        interact(&b, &c)
        interact(&b, &d)
        interact(&b, &e)
        interact(&c, &d)
        interact(&c, &e)
        interact(&d, &e)
        a.p += 0.01 * a.v
        b.p += 0.01 * b.v
        c.p += 0.01 * c.v
        d.p += 0.01 * d.v
        e.p += 0.01 * e.v
    }
    return [a, b, c, d, e]
}

let sun = 4 * Double.pi * Double.pi
let year = 365.24
var bodies = [
    Body(p: .zero, v: .zero, mass: sun),
    Body(p: Vector(4.841431442464721, -1.1603200440274284, -0.10362204447112311, 0),
         v: Vector(0.001660076642744037, 0.007699011184197404, -0.0000690460016972063, 0) * year,
         mass: 0.0009547919384243266 * sun),
    Body(p: Vector(8.34336671824458, 4.124798564124305, -0.4035234171143214, 0),
         v: Vector(-0.002767425107268624, 0.004998528012349172, 0.000023041729757376393, 0) * year,
         mass: 0.0002858859806661308 * sun),
    Body(p: Vector(12.894369562139131, -15.111151401698631, -0.22330757889265573, 0),
         v: Vector(0.002964601375647616, 0.0023784717395948095, -0.000029658956854023756, 0) * year,
         mass: 0.00004366244043351563 * sun),
    Body(p: Vector(15.379697114850917, -25.919314609987964, 0.17925877295037118, 0),
         v: Vector(0.0026806777249038932, 0.001628241700382423, -0.00009515922545197159, 0) * year,
         mass: 0.000051513890204661145 * sun)
]
let momentum = bodies.reduce(Vector.zero) { $0 + $1.v * $1.mass }
bodies[0].v = -momentum / sun
energy(bodies)
energy(advance(bodies, Int(CommandLine.arguments.dropFirst().first ?? "") ?? 1000))
