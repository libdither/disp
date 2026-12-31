private fun generate(n: Int) = buildString {
    append("""{"items":[""")
    for (i in 0 until n) {
        if (i > 0) append(',')
        val opt = if (i % 5 == 0) "null" else ((i * 17 + 3) % 1000).toString()
        append("""{"id":$i,"active":${i % 2 == 0},"name":"item_$i","tags":[""")
        append("""${i%7},${(i+1)%7},${(i+2)%7}],"meta":{"score":${(i*37+11)%10000},"opt":$opt}}""")
    }
    append("""],"count":$n}""")
}

// The generated strings are ASCII and contain no escapes.
private class Parser(val s: String) {
    var pos = 0
    fun string(): String {
        check(s[pos++] == '"')
        val end = s.indexOf('"', pos)
        val value = s.substring(pos, end)
        pos = end + 1
        return value
    }

    fun value(): Any? = when (s[pos]) {
        '{' -> {
            pos++
            val obj = linkedMapOf<String, Any?>()
            while (s[pos] != '}') {
                if (obj.isNotEmpty()) check(s[pos++] == ',')
                val key = string()
                check(s[pos++] == ':')
                obj[key] = value()
            }
            pos++
            obj
        }
        '[' -> {
            pos++
            val list = mutableListOf<Any?>()
            while (s[pos] != ']') {
                if (list.isNotEmpty()) check(s[pos++] == ',')
                list.add(value())
            }
            pos++
            list
        }
        '"' -> string()
        'n' -> { pos += 4; null }
        't' -> { pos += 4; true }
        'f' -> { pos += 5; false }
        else -> {
            val start = pos
            while (s[pos].isDigit()) pos++
            s.substring(start, pos).toLong()
        }
    }
}

private fun serialize(v: Any?): String = when (v) {
    is String -> "\"$v\""
    is Map<*, *> -> v.entries.joinToString(",", "{", "}") { (k, x) -> "\"$k\":" + serialize(x) }
    is List<*> -> v.joinToString(",", "[", "]") { serialize(it) }
    else -> v.toString()
}

fun main(args: Array<String>) = benchmark {
    val source = generate(args.firstOrNull()?.toInt() ?: 50)
    val tree = Parser(source).value()
    var nodes = 0
    var sum = 0L
    fun walk(v: Any?) {
        nodes++
        when (v) {
            is Map<*, *> -> v.values.forEach { walk(it) }
            is List<*> -> v.forEach { walk(it) }
            is Long -> sum += v
        }
    }
    walk(tree)
    val text = serialize(tree)
    check(text == source)
    val hash = text.fold(0xcbf29ce484222325uL) { h, c -> (h xor c.code.toULong()) * 1099511628211uL }
    "${text.length} $nodes $sum ${hash.toString(16).padStart(16, '0')}\n"
}
