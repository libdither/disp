fun inside(x: Double, y: Double): Boolean {
    var a = x
    var b = y
    repeat(50) {
        if (a*a + b*b > 4) return false
        val next = a*a - b*b + x
        b = 2*a*b + y
        a = next
    }
    return true
}

fun main(args: Array<String>) {
    val n = args.firstOrNull()?.toInt() ?: 200
    val scale = 2.0 / n
    print("P4\n$n $n\n")
    for (y in 0 until n) {
        val row = ByteArray((n + 7) / 8)
        for (x in 0 until n) {
            if (inside(x * scale - 1.5, y * scale - 1))
                row[x / 8] = (row[x / 8] + (128 shr (x % 8))).toByte()
        }
        System.out.write(row)
    }
    System.out.flush()
}
