import Glibc

let sun = 4 * Double.pi * Double.pi
let year = 365.24
var bodies: [[Double]] = [
  [0, 0, 0, 0, 0, 0, sun],
  [4.841431442464721, -1.1603200440274284, -0.10362204447112311,
    0.001660076642744037 * year, 0.007699011184197404 * year, -0.0000690460016972063 * year,
    0.0009547919384243266 * sun],
  [8.34336671824458, 4.124798564124305, -0.4035234171143214,
    -0.002767425107268624 * year, 0.004998528012349172 * year, 0.000023041729757376393 * year,
    0.0002858859806661308 * sun],
  [12.894369562139131, -15.111151401698631, -0.22330757889265573,
    0.002964601375647616 * year, 0.0023784717395948095 * year, -0.000029658956854023756 * year,
    0.00004366244043351563 * sun],
  [15.379697114850917, -25.919314609987964, 0.17925877295037118,
    0.0026806777249038932 * year, 0.001628241700382423 * year, -0.00009515922545197159 * year,
    0.000051513890204661145 * sun]
]
for k in 3...5 {
    bodies[0][k] = -bodies.reduce(0) { $0 + $1[k] * $1[6] } / sun
}

@MainActor func step(report: Bool = false) {
    var energy = 0.0
    for i in bodies.indices {
        let a = bodies[i]
        if report {
            let speed = a[3...5].reduce(0) { $0 + $1 * $1 }
            energy += 0.5 * a[6] * speed
        }
        for j in (i + 1)..<5 {
            let b = bodies[j]
            let delta = (0..<3).map { a[$0] - b[$0] }
            let d = delta.reduce(0) { $0 + $1 * $1 }
            if report {
                energy -= a[6] * b[6] / d.squareRoot()
            } else {
                let mag = 0.01 / (d * d.squareRoot())
                for k in 0..<3 {
                    bodies[i][k + 3] -= delta[k] * b[6] * mag
                    bodies[j][k + 3] += delta[k] * a[6] * mag
                }
            }
        }
        if !report {
            for k in 0..<3 { bodies[i][k] += 0.01 * bodies[i][k + 3] }
        }
    }
    if report { _ = withVaList([energy]) { vprintf("%.9f\n", $0) } }
}

step(report: true)
for _ in 0..<(Int(CommandLine.arguments.dropFirst().first ?? "") ?? 1000) { step() }
step(report: true)
