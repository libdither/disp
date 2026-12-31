fun main(args: Array<String>) = benchmark {
    val n = args.firstOrNull()?.toInt() ?: 7
    val perm = IntArray(n) { it }
    val work = IntArray(n)
    val count = IntArray(n)
    var sum = 0
    var sign = 1
    var max = 0
    while (true) {
        perm.copyInto(work)
        var flips = 0
        while (work[0] != 0) {
            work.reverse(0, work[0] + 1)
            flips++
        }
        sum += sign * flips
        sign = -sign
        max = maxOf(max, flips)
        var r = 1
        while (r < n) {
            val first = perm[0]
            perm.copyInto(perm, 0, 1, r + 1)
            perm[r] = first
            if (++count[r] <= r) break
            count[r++] = 0
        }
        if (r == n) break
    }
    "$sum\nPfannkuchen($n) = $max\n"
}
