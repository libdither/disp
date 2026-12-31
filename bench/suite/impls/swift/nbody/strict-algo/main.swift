import Glibc

func printFixed(_ value: Double) {
    var buffer = [CChar](repeating: 0, count: 64)
    let length = withVaList([value]) { vsnprintf(&buffer, 64, "%.9f", $0) }
    precondition(length > 0 && length < buffer.count)
    print(String(decoding: buffer.prefix(Int(length)).map { UInt8(bitPattern: $0) }, as: UTF8.self))
}

struct Body {
    var x, y, z, vx, vy, vz: Double
    let mass: Double
}

func initialBodies() -> [Body] {
    let solar = 4.0 * Double.pi * Double.pi
    let year = 365.24
    var bodies = [
        Body(x: 0, y: 0, z: 0, vx: 0, vy: 0, vz: 0, mass: solar),
        Body(x: 4.84143144246472090, y: -1.16032004402742839, z: -1.03622044471123109e-1,
             vx: 1.66007664274403694e-3 * year, vy: 7.69901118419740425e-3 * year,
             vz: -6.90460016972063023e-5 * year, mass: 9.54791938424326609e-4 * solar),
        Body(x: 8.34336671824457987, y: 4.12479856412430479, z: -4.03523417114321381e-1,
             vx: -2.76742510726862411e-3 * year, vy: 4.99852801234917238e-3 * year,
             vz: 2.30417297573763929e-5 * year, mass: 2.85885980666130812e-4 * solar),
        Body(x: 1.28943695621391310e1, y: -1.51111514016986312e1, z: -2.23307578892655734e-1,
             vx: 2.96460137564761618e-3 * year, vy: 2.37847173959480950e-3 * year,
             vz: -2.96589568540237556e-5 * year, mass: 4.36624404335156298e-5 * solar),
        Body(x: 1.53796971148509165e1, y: -2.59193146099879641e1, z: 1.79258772950371181e-1,
             vx: 2.68067772490389322e-3 * year, vy: 1.62824170038242295e-3 * year,
             vz: -9.51592254519715870e-5 * year, mass: 5.15138902046611451e-5 * solar),
    ]
    var px = 0.0, py = 0.0, pz = 0.0
    for b in bodies {
        px += b.vx * b.mass
        py += b.vy * b.mass
        pz += b.vz * b.mass
    }
    bodies[0].vx = -px / solar
    bodies[0].vy = -py / solar
    bodies[0].vz = -pz / solar
    return bodies
}

func energy(_ bodies: [Body]) -> Double {
    var e = 0.0
    for i in bodies.indices {
        let a = bodies[i]
        e += 0.5 * a.mass * (a.vx * a.vx + a.vy * a.vy + a.vz * a.vz)
        for b in bodies[(i + 1)...] {
            let dx = a.x - b.x, dy = a.y - b.y, dz = a.z - b.z
            e -= (a.mass * b.mass) / (dx * dx + dy * dy + dz * dz).squareRoot()
        }
    }
    return e
}

func advance(_ bodies: inout [Body], dt: Double) {
    for i in bodies.indices {
        var a = bodies[i]
        for j in (i + 1)..<bodies.count {
            var b = bodies[j]
            let dx = a.x - b.x, dy = a.y - b.y, dz = a.z - b.z
            let d2 = dx * dx + dy * dy + dz * dz
            let mag = dt / (d2 * d2.squareRoot())
            a.vx -= (dx * b.mass) * mag
            a.vy -= (dy * b.mass) * mag
            a.vz -= (dz * b.mass) * mag
            b.vx += (dx * a.mass) * mag
            b.vy += (dy * a.mass) * mag
            b.vz += (dz * a.mass) * mag
            bodies[j] = b
        }
        bodies[i] = a
    }
    for i in bodies.indices {
        bodies[i].x += dt * bodies[i].vx
        bodies[i].y += dt * bodies[i].vy
        bodies[i].z += dt * bodies[i].vz
    }
}

let n = CommandLine.arguments.dropFirst().first.flatMap(Int.init) ?? 1000
var bodies = initialBodies()
printFixed(energy(bodies))
for _ in 0..<n { advance(&bodies, dt: 0.01) }
printFixed(energy(bodies))
