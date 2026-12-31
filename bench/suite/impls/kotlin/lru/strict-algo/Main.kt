fun main(args: Array<String>) = benchmark {
    val cache = LinkedHashMap<Int, Long>(512, 0.75f, true)
    var state = 0x123456789abcdef0L
    var checksum = 0xcbf29ce484222325uL.toLong()
    var hits = 0
    var misses = 0
    var evictions = 0
    fun mix(value: Long) { checksum = (checksum xor value) * 1099511628211L }

    repeat(args.firstOrNull()?.toInt() ?: 2000) { step ->
        state = state * 6364136223846793005L + 1442695040888963407L
        val key = (state ushr 16).toInt() and 511
        if ((state ushr 32) % 10 < 6) {
            val value = cache[key]
            if (value == null) misses++ else hits++
            mix(value ?: (key + 1L))
        } else {
            cache[key] = ((state ushr 8) xor step.toLong()) and 0xffffffffL
            if (cache.size > 256) {
                cache.remove(cache.keys.first())
                evictions++
            }
        }
    }
    for ((key, value) in cache.entries.toList().asReversed()) mix((key.toLong() shl 32) or value)
    "$hits $misses $evictions ${cache.size} ${checksum.toULong().toString(16).padStart(16, '0')}\n"
}
