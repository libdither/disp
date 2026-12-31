import kotlin.math.sqrt
import java.util.Locale

private const val mass = 4.0 * Math.PI * Math.PI
private const val year = 365.24

private fun bodies() = arrayOf(
    doubleArrayOf(0.0, 0.0, 0.0,
        0.0, 0.0, 0.0, mass),
    doubleArrayOf(4.841431442464721, -1.1603200440274284, -0.10362204447112311,
        0.001660076642744037 * year, 0.007699011184197404 * year, -6.90460016972063e-05 * year, 0.0009547919384243266 * mass),
    doubleArrayOf(8.34336671824458, 4.124798564124305, -0.4035234171143214,
        -0.002767425107268624 * year, 0.004998528012349172 * year, 2.3041729757376393e-05 * year, 0.0002858859806661308 * mass),
    doubleArrayOf(12.894369562139131, -15.111151401698631, -0.22330757889265573,
        0.002964601375647616 * year, 0.0023784717395948095 * year, -2.9658956854023756e-05 * year, 4.366244043351563e-05 * mass),
    doubleArrayOf(15.379697114850917, -25.919314609987964, 0.17925877295037118,
        0.0026806777249038932 * year, 0.001628241700382423 * year, -9.515922545197159e-05 * year, 5.1513890204661145e-05 * mass)
)

private fun energy(bodies: Array<DoubleArray>): Double {
    var e = 0.0
    for ((i, a) in bodies.withIndex()) {
        e += 0.5 * a[6] * (a[3] * a[3] + a[4] * a[4] + a[5] * a[5])
        for (j in i + 1 until bodies.size) {
            val b = bodies[j]
            val x = a[0] - b[0]
            val y = a[1] - b[1]
            val z = a[2] - b[2]
            e -= a[6] * b[6] / sqrt(x*x + y*y + z*z)
        }
    }
    return e
}

fun main(args: Array<String>) = benchmark {
    val bodies = bodies()
    for (k in 3..5) bodies[0][k] = -bodies.sumOf { it[k] * it[6] } / mass
    val before = energy(bodies)
    repeat(args.firstOrNull()?.toInt() ?: 1000) {
        for ((i, a) in bodies.withIndex()) {
            for (j in i + 1 until bodies.size) {
                val b = bodies[j]
                val x = a[0] - b[0]
                val y = a[1] - b[1]
                val z = a[2] - b[2]
                val d2 = x*x + y*y + z*z
                val mag = 0.01 / (d2 * sqrt(d2))
                for (k in 0..2) {
                    val d = a[k] - b[k]
                    a[k + 3] -= d * b[6] * mag
                    b[k + 3] += d * a[6] * mag
                }
            }
        }
        for (a in bodies) for (k in 0..2) a[k] += 0.01 * a[k + 3]
    }
    "%.9f\n%.9f\n".format(Locale.ROOT, before, energy(bodies))
}
