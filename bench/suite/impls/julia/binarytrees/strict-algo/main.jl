struct TreeNode
    left::Union{TreeNode, Nothing}
    right::Union{TreeNode, Nothing}
end

function make_tree(depth::Int)::TreeNode
    if depth == 0
        return TreeNode(nothing, nothing)
    end
    next_d = depth - 1
    return TreeNode(make_tree(next_d), make_tree(next_d))
end

function check_tree(node::TreeNode)::Int
    l = node.left
    r = node.right
    if l === nothing || r === nothing
        return 1
    end
    return 1 + check_tree(l) + check_tree(r)
end

function solve(n::Int)::String
    min_depth = 4
    max_depth = max(min_depth + 2, n)
    stretch_depth = max_depth + 1

    io = IOBuffer()
    stretch_check = check_tree(make_tree(stretch_depth))
    println(io, "stretch tree of depth ", stretch_depth, "\t check: ", stretch_check)

    long_lived = make_tree(max_depth)

    for depth in min_depth:2:max_depth
        iterations = 1 << (max_depth - depth + min_depth)
        chk = 0
        for _ in 1:iterations
            chk += check_tree(make_tree(depth))
        end
        println(io, iterations, "\t trees of depth ", depth, "\t check: ", chk)
    end

    println(io, "long lived tree of depth ", max_depth, "\t check: ", check_tree(long_lived))
    return String(take!(io))
end

function run_main()
    n = (length(ARGS) >= 1 && !isempty(ARGS[1])) ? parse(Int, ARGS[1]) : 10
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
