private const val bases = "ACGT"

fun main() {
    val input = System.`in`.readBytes().decodeToString()
    benchmark {
        val dna = input.lineSequence().dropWhile { !it.startsWith(">THREE") }.drop(1)
            .takeWhile { !it.startsWith('>') }.joinToString("")
        val seq = ByteArray(dna.length) { bases.indexOf(dna[it].uppercaseChar()).toByte() }
        buildString {
            for (k in 1..2) {
                val counts = IntArray(1 shl (2 * k))
                var code = 0
                for (i in seq.indices) {
                    code = ((code shl 2) or seq[i].toInt()) and counts.lastIndex
                    if (i + 1 >= k) counts[code]++
                }
                val total = maxOf(1, seq.size - k + 1)
                for (key in counts.indices.sortedByDescending { counts[it] }) {
                    val pct = (200000L * counts[key] + total) / (2L * total)
                    if (k == 2) append(bases[key shr 2])
                    appendLine("${bases[key and 3]} ${pct / 1000}.${(pct % 1000).toString().padStart(3, '0')}")
                }
                appendLine()
            }
            for (q in listOf("GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT")) {
                val mask = (1L shl (2 * q.length)) - 1
                val map = HashMap<Long, Int>()
                var code = 0L
                for (i in seq.indices) {
                    code = ((code shl 2) or seq[i].toLong()) and mask
                    if (i + 1 >= q.length) map[code] = (map[code] ?: 0) + 1
                }
                val key = q.fold(0L) { acc, c -> acc * 4 + bases.indexOf(c) }
                appendLine("${map[key] ?: 0}\t$q")
            }
        }
    }
}
