fun main(args: Array<String>) {
    val n = args.firstOrNull()?.toInt() ?: 100
    fun mul(x: DoubleArray, transpose: Boolean) = DoubleArray(n) { i ->
        x.indices.sumOf { j ->
            val k = i.toLong() + j
            1.0 / (k * (k + 1) / 2 + (if (transpose) j else i) + 1) * x[j]
        }
    }
    fun step(x: DoubleArray) = mul(mul(x, false), true)
    var u = DoubleArray(n) { 1.0 }
    var v = u
    repeat(10) {
        v = step(u)
        u = step(v)
    }
    val uv = u.indices.sumOf { u[it] * v[it] }
    System.out.printf(java.util.Locale.ROOT, "%.9f\n", Math.sqrt(uv / v.sumOf { it * it }))
}
