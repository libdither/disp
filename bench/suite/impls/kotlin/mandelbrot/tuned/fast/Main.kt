private fun inside(x: Double, y: Double): Boolean {
    val y2 = y * y
    val q = (x - 0.25) * (x - 0.25) + y2
    if (q * (q + x - 0.25) < 0.25 * y2 || (x + 1) * (x + 1) + y2 < 0.0625) return true
    var a = x
    var b = y
    repeat(50) {
        val aa = a * a
        val bb = b * b
        if (aa + bb > 4.0) return false
        b = (a + a) * b + y
        a = aa - bb + x
    }
    return true
}

fun main(args: Array<String>) = benchmark {
    val n = args.firstOrNull()?.toInt() ?: 200
    val scale = 2.0 / n
    val real = DoubleArray(n) { it * scale - 1.5 }
    val stride = (n + 7) / 8
    val header = "P4\n$n $n\n".toByteArray()
    val bytes = header.copyOf(header.size + n * stride)
    for (y in 0 until n) {
        val ci = y * scale - 1.0
        val offset = header.size + y * stride
        val mirror = n - y
        // Only copy conjugate rows when their rounded coordinates match exactly.
        if (mirror < y && mirror * scale - 1.0 == -ci) {
            val start = header.size + mirror * stride
            bytes.copyInto(bytes, offset, start, start + stride)
        } else {
            for (x in real.indices) {
                if (inside(real[x], ci)) {
                    val i = offset + (x shr 3)
                    bytes[i] = (bytes[i].toInt() or (128 shr (x and 7))).toByte()
                }
            }
        }
    }
    bytes
}
