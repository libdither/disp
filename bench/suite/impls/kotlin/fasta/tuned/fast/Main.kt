private const val alu = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

private const val modulus = 139968

private fun table(letters: String, probabilities: DoubleArray): ByteArray {
    val lut = ByteArray(modulus)
    var start = 0
    var limit = 0.0
    for (i in letters.indices) {
        limit += probabilities[i]
        val end = Math.ceil(limit * modulus).toInt().coerceAtMost(modulus)
        lut.fill(letters[i].code.toByte(), start, end)
        start = end
    }
    return lut
}

private val iub = table("acgtBDHKMNRSVWY", doubleArrayOf(.27, .12, .12, .27) + DoubleArray(11) { .02 })
private val human = table("acgt", doubleArrayOf(.302954942668, .1979883004921, .1975473066391, .3015094502008))

fun main(args: Array<String>) = benchmark({ chunks: List<ByteArray> ->
    chunks.forEach { System.out.write(it) }
}) {
    val n = args.firstOrNull()?.toLong() ?: 1000L
    val chunks = mutableListOf<ByteArray>()
    // The generator visits every residue once before returning to the initial seed.
    val period = minOf(8 * n, modulus.toLong()).toInt()
    var seed = 42
    val states = IntArray(period) {
        seed = (seed * 3877 + 29573) % modulus
        seed
    }
    fun emit(header: String, count: Long, bases: ByteArray) {
        chunks.add(header.toByteArray())
        val padded = bases + bases.take(60).toByteArray()
        var offset = 0
        var left = count
        while (left > 0) {
            val length = minOf(left, 60L * 4096).toInt()
            val chunk = ByteArray(length + (length + 59) / 60)
            var pos = 0
            while (pos < chunk.size) {
                val width = minOf(60, chunk.size - pos - 1)
                padded.copyInto(chunk, pos, offset, offset + width)
                offset = (offset + width) % bases.size
                pos += width
                chunk[pos++] = 10
            }
            chunks.add(chunk)
            left -= length
        }
    }
    fun random(count: Long, start: Long, lut: ByteArray) =
        ByteArray(minOf(count, period.toLong()).toInt()) { lut[states[((start + it) % period).toInt()]] }

    emit(">ONE Homo sapiens alu\n", 2 * n, alu.toByteArray())
    emit(">TWO IUB ambiguity codes\n", 3 * n, random(3 * n, 0, iub))
    emit(">THREE Homo sapiens frequency\n", 5 * n, random(5 * n, 3 * n, human))
    chunks
}
