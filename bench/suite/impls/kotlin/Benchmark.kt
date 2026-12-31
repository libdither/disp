fun benchmark(solve: () -> Any) {
    val iters = System.getenv("BENCH_ITERS")?.toIntOrNull() ?: 0
    repeat(maxOf(1, iters)) { i ->
        val start = System.nanoTime()
        val result = solve()
        if (iters > 0) System.err.println("ITER_NS ${System.nanoTime() - start}")
        if (i + 1 >= iters) {
            if (result is ByteArray) System.out.write(result) else print(result)
            System.out.flush()
        }
    }
}
