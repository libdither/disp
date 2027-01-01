class Tree(depth: Int) {
    val children = if (depth == 0) emptyList() else List(2) { Tree(depth - 1) }
    fun check(): Long = 1L + children.sumOf { it.check() }
}

fun main(args: Array<String>) {
    val n = maxOf(6, args.firstOrNull()?.toInt() ?: 10)
    println("stretch tree of depth ${n + 1}\t check: ${Tree(n + 1).check()}")
    val tree = Tree(n)
    for (d in 4..n step 2) {
        val count = 1L shl (n - d + 4)
        val sum = (1L..count).sumOf { Tree(d).check() }
        println("$count\t trees of depth $d\t check: $sum")
    }
    println("long lived tree of depth $n\t check: ${tree.check()}")
}
