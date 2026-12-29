mutable struct FilterNode
    prime::Int
    next::Union{FilterNode, Nothing}
end

function solve(n::Int)::String
    if n <= 0
        return ""
    end
    head::Union{FilterNode, Nothing} = nothing
    tail::Union{FilterNode, Nothing} = nothing
    io = IOBuffer()
    found = 0
    cand = 2
    while found < n
        passed = true
        cur = head
        while cur !== nothing
            if cand % cur.prime == 0
                passed = false
                break
            end
            cur = cur.next
        end
        if passed
            println(io, cand)
            node = FilterNode(cand, nothing)
            if tail !== nothing
                tail.next = node
            else
                head = node
            end
            tail = node
            found += 1
        end
        cand += 1
    end
    return String(take!(io))
end

function run_main()
    n = (length(ARGS) >= 1 && !isempty(ARGS[1])) ? parse(Int, ARGS[1]) : 100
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
