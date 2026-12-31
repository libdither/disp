private val patterns = listOf(
    "agggtaaa|tttaccct", "[cgt]gggtaaa|tttaccc[acg]", "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct", "agg[act]taaa|ttta[agt]cct", "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct", "agggta[cgt]a|t[acg]taccct", "agggtaa[cgt]|[acg]ttaccct"
)

private fun variants(seq: String): IntArray {
    val table = IntArray(65536) { -1 }
    for (word in listOf("AGGGTAAA", "TTTACCCT")) {
        val key = word.fold(0) { acc, c -> acc * 4 + "ACGT".indexOf(c) }
        table[key] = 0
        for (i in 0..7) for (d in 1..3) {
            table[key xor (d shl (2 * i))] = if (word[0] == 'A') 8 - i else i + 1
        }
    }
    val counts = IntArray(9)
    val end = IntArray(9)
    var win = 0
    var valid = 0
    for ((i, c) in seq.withIndex()) {
        val base = "ACGT".indexOf(c.uppercaseChar())
        if (base < 0) {
            valid = 0
            continue
        }
        win = ((win shl 2) or base) and 65535
        val p = table[win]
        if (++valid >= 8 && p >= 0 && i - 7 >= end[p]) {
            counts[p]++
            end[p] = i + 1
        }
    }
    return counts
}

fun main() {
    val input = System.`in`.readBytes().decodeToString()
    benchmark {
        val seq = input.lineSequence().filterNot { it.startsWith('>') }.joinToString("")
        val counts = variants(seq)
        val result = seq.replace(Regex("tHa[Nt]"), "<4>")
            .replace(Regex("aND|caN|Ha[DS]|WaS"), "<3>")
            .replace(Regex("a[NSt]|BY"), "<2>")
            .replace(Regex("<[^>]*>"), "|")
            .replace(Regex("\\|[^|]+\\|"), "-")
        buildString {
            patterns.forEachIndexed { i, p -> appendLine("$p ${counts[i]}") }
            appendLine("\n${input.length}\n${seq.length}\n${result.length}")
        }
    }
}
