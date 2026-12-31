fun main() {
    val input = System.`in`.readBytes().decodeToString()
    benchmark {
        val table = CharArray(128)
        for ((c, v) in "ABCDGHKMNRSTUVWY".zip("TVGHCDMKNYSAABWR")) table[c.code] = v
        buildString {
            val seq = StringBuilder()
            fun flushSection() {
                for (i in seq.indices) {
                    append(table[seq[seq.lastIndex - i].uppercaseChar().code])
                    if (i % 60 == 59 || i == seq.lastIndex) append('\n')
                }
                seq.clear()
            }
            for (line in input.lineSequence()) {
                if (line.startsWith('>')) {
                    flushSection()
                    appendLine(line)
                } else seq.append(line)
            }
            flushSection()
        }
    }
}
