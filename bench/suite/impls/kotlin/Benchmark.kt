fun benchmark(solve: () -> Any) = benchmark({ result ->
    if (result is ByteArray) System.out.write(result) else print(result)
}, solve)

fun <T> benchmark(write: (T) -> Unit, solve: () -> T) {
    val iters = System.getenv("BENCH_ITERS")?.toIntOrNull() ?: 0
    repeat(maxOf(1, iters)) { i ->
        val start = System.nanoTime()
        val result = solve()
        if (iters > 0) System.err.println("ITER_NS ${System.nanoTime() - start}")
        if (i + 1 >= iters) {
            write(result)
            System.out.flush()
        }
    }
}
