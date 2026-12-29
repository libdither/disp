function solve()::String
    return "Hello world!\n"
end

function run_main()
    raw_iters = get(ENV, "BENCH_ITERS", "")
    iters = something(tryparse(Int, raw_iters), 0)
    if iters > 0
        out = ""
        for _ in 1:iters
            t0 = time_ns()
            out = solve()
            dt = time_ns() - t0
            println(stderr, "ITER_NS ", dt)
        end
        write(stdout, out)
    else
        write(stdout, solve())
    end
end

run_main()
