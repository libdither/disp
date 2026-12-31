fun main(args: Array<String>) = benchmark {
    var source = generateSequence(2) { it + 1 }.iterator()
    buildString {
        repeat(args.firstOrNull()?.toInt() ?: 100) {
            val prime = source.next()
            appendLine(prime)
            source = source.asSequence().filter { it % prime != 0 }.iterator()
        }
    }
}
