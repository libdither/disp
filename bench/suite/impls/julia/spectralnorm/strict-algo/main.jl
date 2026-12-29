function mul_av!(u::Vector{Float64}, out::Vector{Float64}, n::Int)
    for i in 0:(n - 1)
        s = 0.0
        for j in 0:(n - 1)
            ij = i + j
            s += (1.0 / (Float64(ij * (ij + 1)) * 0.5 + Float64(i + 1))) * u[j + 1]
        end
        out[i + 1] = s
    end
end

function mul_atv!(u::Vector{Float64}, out::Vector{Float64}, n::Int)
    for i in 0:(n - 1)
        s = 0.0
        for j in 0:(n - 1)
            ij = i + j
            s += (1.0 / (Float64(ij * (ij + 1)) * 0.5 + Float64(j + 1))) * u[j + 1]
        end
        out[i + 1] = s
    end
end

function mul_atav!(u::Vector{Float64}, out::Vector{Float64}, tmp::Vector{Float64}, n::Int)
    mul_av!(u, tmp, n)
    mul_atv!(tmp, out, n)
end

function solve(n::Int)::String
    u = fill(1.0, n)
    v = zeros(Float64, n)
    tmp = zeros(Float64, n)
    for _ in 1:10
        mul_atav!(u, v, tmp, n)
        mul_atav!(v, u, tmp, n)
    end
    vBv = 0.0
    vv = 0.0
    for i in 1:n
        vi = v[i]
        vBv += u[i] * vi
        vv += vi * vi
    end
    return Base.Ryu.writefixed(sqrt(vBv / vv), 9) * "\n"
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
