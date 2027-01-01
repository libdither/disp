private fun row(i: Int, a: DoubleArray): DoubleArray {
    var den = i.toLong() * (i + 1L) / 2 + i + 1
    for (j in a.indices) {
        a[j] = 1.0 / den
        den += i + j + 1L
    }
    return a
}

fun main(args: Array<String>) = benchmark {
    val n = args.firstOrNull()?.toInt() ?: 100
    // Fuse A and its transpose, retaining rows only for matrices up to 128 MiB.
    val matrix = if (n <= 4096) Array(n) { row(it, DoubleArray(n)) } else null
    val scratch = DoubleArray(n)
    fun step(x: DoubleArray, out: DoubleArray) {
        out.fill(0.0)
        for (i in x.indices) {
            val a = matrix?.get(i) ?: row(i, scratch)
            var dot = 0.0
            for (j in x.indices) dot += a[j] * x[j]
            for (j in out.indices) out[j] += a[j] * dot
        }
    }
    val u = DoubleArray(n) { 1.0 }
    val v = DoubleArray(n)
    repeat(10) {
        step(u, v)
        step(v, u)
    }
    val uv = u.indices.sumOf { u[it] * v[it] }
    "%.9f\n".format(java.util.Locale.ROOT, Math.sqrt(uv / v.sumOf { it * it }))
}
