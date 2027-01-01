fun main() {
    val latin = Charsets.ISO_8859_1
    val input = System.`in`.readBytes().toString(latin)
    val table = "ABCDGHKMNRSTUVWY".zip("TVGHCDMKNYSAABWR").toMap()
    val seq = StringBuilder()
    fun flush() {
        for (line in seq.reverse().chunked(60)) System.out.write((line + "\n").toByteArray(latin))
        seq.clear()
    }
    for (match in Regex("[^\r\n]*(?:\r\n?|\n|$)").findAll(input)) {
        val line = match.value
        if (line.startsWith('>')) {
            flush()
            System.out.write(line.toByteArray(latin))
        } else {
            for (c in line.trimEnd('\r', '\n')) seq.append(table[c.uppercaseChar()] ?: c)
        }
    }
    flush()
    System.out.flush()
}
