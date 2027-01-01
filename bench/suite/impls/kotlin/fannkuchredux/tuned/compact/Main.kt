fun main(args: Array<String>) {
    val n = args.firstOrNull()?.toInt() ?: 7
    val p = (0 until n).toMutableList()
    var sum = 0L
    var sign = 1
    var best = 0
    fun visit(size: Int) {
        if (size > 1) {
            repeat(size) {
                visit(size - 1)
                p.add(size - 1, p.removeAt(0))
            }
        } else {
            val work = p.toIntArray()
            var flips = 0
            while (work.isNotEmpty() && work[0] != 0) {
                work.reverse(0, work[0] + 1)
                flips++
            }
            best = maxOf(best, flips)
            sum += sign * flips
            sign = -sign
        }
    }
    visit(n)
    println("$sum\nPfannkuchen($n) = $best")
}
