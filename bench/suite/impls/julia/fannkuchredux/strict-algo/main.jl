function solve(n::Int)::String
    if n <= 1
        return "0\nPfannkuchen($(n)) = 0\n"
    end
    perm = Vector{Int32}(undef, n)
    perm1 = Vector{Int32}(undef, n)
    count = Vector{Int32}(undef, n)
    for i in 1:n
        perm1[i] = Int32(i - 1)
    end

    max_flips = 0
    checksum = 0
    perm_count = 0
    r = n

    while true
        while r != 1
            count[r] = Int32(r)
            r -= 1
        end
        for i in 1:n
            perm[i] = perm1[i]
        end

        flips = 0
        k = Int(perm[1])
        while k != 0
            k2 = (k + 1) >> 1
            for i in 1:k2
                j = k + 2 - i
                tmp = perm[i]
                perm[i] = perm[j]
                perm[j] = tmp
            end
            flips += 1
            k = Int(perm[1])
        end

        if flips > max_flips
            max_flips = flips
        end
        checksum += (perm_count & 1) == 0 ? flips : -flips
        perm_count += 1

        while true
            if r == n
                return "$(checksum)\nPfannkuchen($(n)) = $(max_flips)\n"
            end
            perm0 = perm1[1]
            for i in 1:r
                perm1[i] = perm1[i + 1]
            end
            perm1[r + 1] = perm0
            c = count[r + 1] - Int32(1)
            count[r + 1] = c
            if c > Int32(0)
                break
            end
            r += 1
        end
    end
end

function run_main()
    n = (length(ARGS) >= 1 && !isempty(ARGS[1])) ? parse(Int, ARGS[1]) : 7
    raw_iters = get(ENV, "BENCH_ITERS", "")
    iters = something(tryparse(Int, raw_iters), 0)
    if iters > 0
        out = ""
        for _ in 1:iters
            t0 = time_ns()
            out = solve(n)
            dt = time_ns() - t0
            println(stderr, "ITER_NS ", dt)
        end
        write(stdout, out)
    else
        write(stdout, solve(n))
    end
end

run_main()
