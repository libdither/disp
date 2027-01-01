private class Arena(depth: Int) {
    // A node stores the start of its adjacent child pair, or zero for a leaf.
    private val child = IntArray(Math.toIntExact((2L shl depth) - 1))
    private var next = 1

    private fun build(i: Int, depth: Int) {
        if (depth == 0) {
            child[i] = 0
            return
        }
        val left = next
        next += 2
        child[i] = left
        build(left, depth - 1)
        build(left + 1, depth - 1)
    }

    fun reset(depth: Int): Arena {
        next = 1
        build(0, depth)
        return this
    }

    fun check(i: Int = 0): Long {
        val left = child[i]
        return if (left == 0) 1L else 1L + check(left) + check(left + 1)
    }
}

fun main(args: Array<String>) = benchmark {
    val n = maxOf(6, args.firstOrNull()?.toInt() ?: 10)
    buildString {
        val stretch = Arena(n + 1).reset(n + 1).check()
        appendLine("stretch tree of depth ${n + 1}\t check: $stretch")
        val tree = Arena(n).reset(n)
        val scratch = Arena(n)
        for (d in 4..n step 2) {
            val count = 1L shl (n - d + 4)
            var sum = 0L
            for (i in 1L..count) sum += scratch.reset(d).check()
            appendLine("$count\t trees of depth $d\t check: $sum")
        }
        appendLine("long lived tree of depth $n\t check: ${tree.check()}")
    }
}
