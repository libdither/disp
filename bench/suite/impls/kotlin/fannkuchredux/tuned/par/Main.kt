import java.util.concurrent.Callable
import java.util.concurrent.Executors

private fun block(n: Int, offset: Int): Pair<Long, Int> {
    val p = IntArray(n) { (it + offset) % n }
    val count = IntArray(n)
    val work = IntArray(n)
    var sum = 0L
    var best = 0
    // Each rotation covers (n-1)! permutations, even except when n = 2.
    var sign = if (n == 2 && offset == 1) -1 else 1
    while (true) {
        var k = p[0]
        if (k != 0) {
            var flips = 1
            if (p[k] != 0) {
                p.copyInto(work)
                while (work[k] != 0) {
                    val next = work[k]
                    work[k] = k
                    work.reverse(1, k)
                    k = next
                    flips++
                }
            }
            sum += sign * flips
            best = maxOf(best, flips)
        }
        sign = -sign
        var r = 1
        while (r < n - 1) {
            val first = p[0]
            for (i in 0 until r) p[i] = p[i + 1]
            p[r] = first
            if (++count[r] <= r) break
            count[r++] = 0
        }
        if (r >= n - 1) return sum to best
    }
}

fun main(args: Array<String>) {
    val n = args.firstOrNull()?.toInt() ?: 7
    val pool = Executors.newFixedThreadPool(minOf(maxOf(1, n), Runtime.getRuntime().availableProcessors()))
    try {
        benchmark {
            val jobs = (0 until n).map { Callable { block(n, it) } }
            val results = pool.invokeAll(jobs).map { it.get() }
            val sum = results.sumOf { it.first }
            val best = results.maxOfOrNull { it.second } ?: 0
            "$sum\nPfannkuchen($n) = $best\n"
        }
    } finally {
        pool.shutdown()
    }
}
