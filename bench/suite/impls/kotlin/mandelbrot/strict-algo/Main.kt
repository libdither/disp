fun main(args: Array<String>) = benchmark({ rows: List<ByteArray> -> rows.forEach { System.out.write(it) } }) {
    val n = args.firstOrNull()?.toInt() ?: 200
    val scale = 2.0 / n
    val header = "P4\n$n $n\n".toByteArray()
    val stride = ((n.toLong() + 7L) / 8L).toInt()
    val rows = mutableListOf(header)
    for (y in 0 until n) {
        val bytes = ByteArray(stride)
        val ci = y * scale - 1.0
        for (x in 0 until n) {
            val cr = x * scale - 1.5
            var zr = cr
            var zi = ci
            var left = 50
            while (left > 0) {
                val rr = zr * zr
                val ii = zi * zi
                if (rr + ii > 4.0) break
                zi = (zr + zr) * zi + ci
                zr = rr - ii + cr
                left--
            }
            if (left == 0) {
                val offset = x / 8
                bytes[offset] = (bytes[offset].toInt() or (128 shr (x % 8))).toByte()
            }
        }
        rows.add(bytes)
    }
    rows
}
