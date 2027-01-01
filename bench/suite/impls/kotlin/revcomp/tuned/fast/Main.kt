import java.nio.ByteBuffer

// SIMD within a register: test eight byte lanes for a possible '>' at once.
private fun nextHeader(input: ByteArray, bytes: ByteBuffer, start: Int): Int {
    var i = start
    while (i <= input.size - 8) {
        val x = bytes.getLong(i) xor 0x3e3e3e3e3e3e3e3eL
        if (((x - 0x0101010101010101L) and x.inv() and 0x8080808080808080UL.toLong()) == 0L) {
            i += 8
        } else {
            if (input[i].toInt() == 62 && (i == 0 || newline(input[i - 1]))) return i
            i++
        }
    }
    while (i < input.size) {
        if (input[i].toInt() == 62 && (i == 0 || newline(input[i - 1]))) break
        i++
    }
    return i
}

private fun newline(b: Byte) = b.toInt() == 10 || b.toInt() == 13

fun main() {
    val input = System.`in`.readBytes()
    val bytes = ByteBuffer.wrap(input)
    val table = ByteArray(256) { it.toByte() }
    for ((c, v) in "ABCDGHKMNRSTUVWY".zip("TVGHCDMKNYSAABWR")) {
        table[c.code] = v.code.toByte()
        table[c.lowercaseChar().code] = v.code.toByte()
    }
    benchmark({ result: Pair<ByteArray, Int> -> System.out.write(result.first, 0, result.second) }) {
        val out = ByteArray(input.size + input.size / 60 + 1)
        var pos = 0
        var start = 0
        while (start < input.size) {
            val end = nextHeader(input, bytes, start)
            var col = 0
            for (i in end - 1 downTo start) {
                if (newline(input[i])) continue
                out[pos++] = table[input[i].toInt() and 255]
                if (++col == 60) {
                    out[pos++] = 10
                    col = 0
                }
            }
            if (col != 0) out[pos++] = 10
            start = end
            while (start < input.size && !newline(input[start])) start++
            if (start < input.size && input[start].toInt() == 13) start++
            if (start < input.size && input[start].toInt() == 10) start++
            input.copyInto(out, pos, end, start)
            pos += start - end
        }
        out to pos
    }
}
