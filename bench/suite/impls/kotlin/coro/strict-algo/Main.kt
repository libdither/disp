fun main(args: Array<String>) = benchmark {
    val filters = IntArray(args.firstOrNull()?.toInt() ?: 100)
    var stages = 0
    var candidate = 2
    buildString {
        while (stages < filters.size) {
            var stage = 0
            while (stage < stages && candidate % filters[stage] != 0) stage++
            if (stage == stages) {
                appendLine(candidate)
                filters[stages++] = candidate
            }
            candidate++
        }
    }
}
