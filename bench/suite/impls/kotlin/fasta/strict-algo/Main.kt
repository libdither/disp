private const val alu = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

fun main(args: Array<String>) = benchmark({ chunks: List<String> -> chunks.forEach { print(it) } }) {
    val n = args.firstOrNull()?.toLong() ?: 1000L
    var seed = 42
    buildList {
        val chunk = StringBuilder()
        fun emit(count: Long, base: (Long) -> Char) {
            for (i in 0L until count) {
                chunk.append(base(i))
                if (i % 60 == 59L || i + 1 == count) chunk.append('\n')
                if (chunk.length >= 65536 || i + 1 == count) {
                    add(chunk.toString())
                    chunk.setLength(0)
                }
            }
        }
        fun random(count: Long, letters: String, prob: DoubleArray) {
            for (i in 1 until prob.size) prob[i] += prob[i - 1]
            emit(count) {
                seed = (seed * 3877 + 29573) % 139968
                val r = seed / 139968.0
                letters[prob.indexOfFirst { it > r }]
            }
        }
        add(">ONE Homo sapiens alu\n")
        emit(2 * n) { alu[(it % alu.length).toInt()] }
        add(">TWO IUB ambiguity codes\n")
        random(3 * n, "acgtBDHKMNRSVWY", doubleArrayOf(.27, .12, .12, .27) + DoubleArray(11) { .02 })
        add(">THREE Homo sapiens frequency\n")
        random(5 * n, "acgt", doubleArrayOf(.3029549426680, .1979883004921, .1975473066391, .3015094502008))
    }
}
