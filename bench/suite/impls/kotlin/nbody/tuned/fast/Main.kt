import kotlin.math.sqrt
import java.util.Locale

private const val mass = 4.0 * Math.PI * Math.PI
private const val year = 365.24

private class Body(
    var x: Double, var y: Double, var z: Double,
    var vx: Double, var vy: Double, var vz: Double, val m: Double
) {
    fun interact(b: Body) {
        val dx = x - b.x
        val dy = y - b.y
        val dz = z - b.z
        val d = dx*dx + dy*dy + dz*dz
        val mag = 0.01 / (d * sqrt(d))
        vx -= dx * b.m * mag
        vy -= dy * b.m * mag
        vz -= dz * b.m * mag
        b.vx += dx * m * mag
        b.vy += dy * m * mag
        b.vz += dz * m * mag
    }

    fun move() {
        x += vx * 0.01
        y += vy * 0.01
        z += vz * 0.01
    }
}

private fun bodies() = arrayOf(
    Body(0.0, 0.0, 0.0,
        0.0, 0.0, 0.0, mass),
    Body(4.841431442464721, -1.1603200440274284, -0.10362204447112311,
        0.001660076642744037 * year, 0.007699011184197404 * year, -6.90460016972063e-05 * year, 0.0009547919384243266 * mass),
    Body(8.34336671824458, 4.124798564124305, -0.4035234171143214,
        -0.002767425107268624 * year, 0.004998528012349172 * year, 2.3041729757376393e-05 * year, 0.0002858859806661308 * mass),
    Body(12.894369562139131, -15.111151401698631, -0.22330757889265573,
        0.002964601375647616 * year, 0.0023784717395948095 * year, -2.9658956854023756e-05 * year, 4.366244043351563e-05 * mass),
    Body(15.379697114850917, -25.919314609987964, 0.17925877295037118,
        0.0026806777249038932 * year, 0.001628241700382423 * year, -9.515922545197159e-05 * year, 5.1513890204661145e-05 * mass)
)

private fun energy(planets: Array<Body>): Double {
    var e = 0.0
    for ((i, a) in planets.withIndex()) {
        e += 0.5 * a.m * (a.vx*a.vx + a.vy*a.vy + a.vz*a.vz)
        for (j in i + 1 until planets.size) {
            val b = planets[j]
            val x = a.x - b.x
            val y = a.y - b.y
            val z = a.z - b.z
            e -= a.m * b.m / sqrt(x*x + y*y + z*z)
        }
    }
    return e
}

private fun advance(planets: Array<Body>, steps: Int) {
    val (sun, jupiter, saturn, uranus, neptune) = planets
    repeat(steps) {
        sun.interact(jupiter)
        sun.interact(saturn)
        sun.interact(uranus)
        sun.interact(neptune)
        jupiter.interact(saturn)
        jupiter.interact(uranus)
        jupiter.interact(neptune)
        saturn.interact(uranus)
        saturn.interact(neptune)
        uranus.interact(neptune)
        sun.move()
        jupiter.move()
        saturn.move()
        uranus.move()
        neptune.move()
    }
}

fun main(args: Array<String>) = benchmark {
    val planets = bodies()
    val sun = planets[0]
    sun.vx = -planets.sumOf { it.vx * it.m } / mass
    sun.vy = -planets.sumOf { it.vy * it.m } / mass
    sun.vz = -planets.sumOf { it.vz * it.m } / mass
    val before = energy(planets)
    advance(planets, args.firstOrNull()?.toInt() ?: 1000)
    "%.9f\n%.9f\n".format(Locale.ROOT, before, energy(planets))
}
