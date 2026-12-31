private const val alu = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

fun main(args: Array<String>) {
    val n = args.firstOrNull()?.toLong() ?: 1000L
    val out = System.out.bufferedWriter()
    var seed = 42
    fun emit(count: Long, base: (Long) -> Char) {
        for (i in 0L until count) {
            out.append(base(i))
            if (i % 60 == 59L || i + 1 == count) out.newLine()
        }
    }
    fun random(count: Long, letters: String, p: List<Double>) {
        val limits = p.runningReduce(Double::plus)
        emit(count) {
            seed = (seed * 3877 + 29573) % 139968
            letters[limits.indexOfFirst { it > seed / 139968.0 }]
        }
    }
    out.appendLine(">ONE Homo sapiens alu")
    emit(2 * n) { alu[(it % alu.length).toInt()] }
    out.appendLine(">TWO IUB ambiguity codes")
    random(3 * n, "acgtBDHKMNRSVWY", listOf(.27, .12, .12, .27) + List(11) { .02 })
    out.appendLine(">THREE Homo sapiens frequency")
    random(5 * n, "acgt", listOf(.302954942668, .1979883004921, .1975473066391, .3015094502008))
    out.flush()
}
