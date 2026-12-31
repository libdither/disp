private class Node(val left: Node? = null, val right: Node? = null) {
    fun check(): Int = if (left == null) 1 else 1 + left.check() + right!!.check()
}

private fun tree(d: Int): Node = if (d == 0) Node() else Node(tree(d - 1), tree(d - 1))

fun main(args: Array<String>) = benchmark {
    val max = maxOf(6, args.firstOrNull()?.toInt() ?: 10)
    buildString {
        appendLine("stretch tree of depth ${max + 1}\t check: ${tree(max + 1).check()}")
        val longLived = tree(max)
        for (d in 4..max step 2) {
            val iters = 1 shl (max - d + 4)
            var sum = 0L
            repeat(iters) { sum += tree(d).check() }
            appendLine("$iters\t trees of depth $d\t check: $sum")
        }
        appendLine("long lived tree of depth $max\t check: ${longLived.check()}")
    }
}
