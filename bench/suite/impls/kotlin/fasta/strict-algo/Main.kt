private const val alu = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

fun main(args: Array<String>) = benchmark {
    val n = args.firstOrNull()?.toInt() ?: 1000
    var seed = 42
    buildString {
        fun emit(count: Int, base: (Int) -> Char) {
            for (i in 0 until count) {
                append(base(i))
                if (i % 60 == 59 || i + 1 == count) append('\n')
            }
        }
        fun random(count: Int, letters: String, prob: DoubleArray) {
            for (i in 1 until prob.size) prob[i] += prob[i - 1]
            emit(count) {
                seed = (seed * 3877 + 29573) % 139968
                val r = seed / 139968.0
                letters[prob.indexOfFirst { it > r }]
            }
        }
        appendLine(">ONE Homo sapiens alu")
        emit(2 * n) { alu[it % alu.length] }
        appendLine(">TWO IUB ambiguity codes")
        random(3 * n, "acgtBDHKMNRSVWY", doubleArrayOf(.27, .12, .12, .27) + DoubleArray(11) { .02 })
        appendLine(">THREE Homo sapiens frequency")
        random(5 * n, "acgt", doubleArrayOf(.3029549426680, .1979883004921, .1975473066391, .3015094502008))
    }
}
