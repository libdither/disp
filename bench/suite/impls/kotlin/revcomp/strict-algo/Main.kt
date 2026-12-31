import java.io.ByteArrayOutputStream

fun main() {
    val input = System.`in`.readBytes()
    benchmark {
        val table = ByteArray(256) { it.toByte() }
        for ((c, v) in "ABCDGHKMNRSTUVWY".zip("TVGHCDMKNYSAABWR")) {
            table[c.code] = v.code.toByte()
            table[c.lowercaseChar().code] = v.code.toByte()
        }
        val output = ByteArrayOutputStream(input.size)
        val seq = ByteArray(input.size)
        var size = 0
        fun flushSection() {
            for (i in 0 until size) {
                output.write(seq[size - 1 - i].toInt())
                if (i % 60 == 59 || i + 1 == size) output.write(10)
            }
            size = 0
        }
        var pos = 0
        while (pos < input.size) {
            val start = pos
            while (pos < input.size && input[pos].toInt() != 10 && input[pos].toInt() != 13) pos++
            val end = pos
            if (pos < input.size && input[pos].toInt() == 13) pos++
            if (pos < input.size && input[pos].toInt() == 10) pos++
            if (input[start].toInt() == '>'.code) {
                flushSection()
                output.write(input, start, pos - start)
            } else {
                for (i in start until end) seq[size++] = table[input[i].toInt() and 255]
            }
        }
        flushSection()
        output.toByteArray()
    }
}
