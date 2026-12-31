private fun mix(x: ULong): ULong {
    val a = (x xor (x shr 30)) * 0xbf58476d1ce4e5b9uL
    val b = (a xor (a shr 27)) * 0x94d049bb133111ebuL
    return b xor (b shr 31)
}

private fun hash(l: ULong, r: ULong) = mix(l xor r.rotateLeft(17) xor 0xd1b54a32d192ed03uL)

private class Node(val value: ULong, val left: Node? = null, val right: Node? = null) {
    fun verify(): Long {
        if (left == null || right == null) return 1L
        val l = left.verify()
        val r = right.verify()
        return if (l > 0 && r > 0 && value == hash(left.value, right.value)) 1L + l + r else 0L
    }
}

private fun build(d: Int, i: ULong): Node {
    if (d == 0) return Node(mix(i xor 0x9e3779b97f4a7c15uL))
    val l = build(d - 1, i shl 1)
    val r = build(d - 1, (i shl 1) or 1uL)
    return Node(hash(l.value, r.value), l, r)
}

fun main(args: Array<String>) = benchmark {
    val root = build(args.firstOrNull()?.toInt() ?: 10, 0uL)
    "${root.value.toString(16).padStart(16, '0')} ${root.verify()}\n"
}
