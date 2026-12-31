import kotlin.math.sqrt
import java.util.Locale

private fun multiply(x: DoubleArray, transpose: Boolean) = DoubleArray(x.size) { i ->
    var sum = 0.0
    for (j in x.indices) {
        val k = i.toLong() + j.toLong()
        val den = k * (k + 1L) / 2L + (if (transpose) j else i) + 1
        sum += (1.0 / den) * x[j]
    }
    sum
}

private fun ata(x: DoubleArray) = multiply(multiply(x, false), true)

fun main(args: Array<String>) = benchmark {
    var u = DoubleArray(args.firstOrNull()?.toInt() ?: 100) { 1.0 }
    var v = DoubleArray(u.size)
    repeat(10) {
        v = ata(u)
        u = ata(v)
    }
    val uv = u.indices.sumOf { u[it] * v[it] }
    val vv = v.sumOf { it * it }
    "%.9f\n".format(Locale.ROOT, sqrt(uv / vv))
}
