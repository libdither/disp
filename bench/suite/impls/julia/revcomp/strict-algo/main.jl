function make_comp_table()::Vector{UInt8}
    t = UInt8[UInt8(i) for i in 0:255]
    src = codeunits("ABCDGHKMNRSTUVWYabcdghkmnrstuvwy")
    dst = codeunits("TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR")
    for i in 1:length(src)
        t[Int(src[i]) + 1] = dst[i]
    end
    return t
end

const COMP = make_comp_table()

function flush_revcomp!(input::Vector{UInt8}, start_idx::Int, end_idx::Int, out::Vector{UInt8}, out_pos::Int)::Int
    col = 0
    for j in end_idx:-1:start_idx
        b = input[j]
        if b == UInt8('\n') || b == UInt8('\r')
            continue
        end
        out[out_pos] = COMP[Int(b) + 1]
        out_pos += 1
        col += 1
        if col == 60
            out[out_pos] = UInt8('\n')
            out_pos += 1
            col = 0
        end
    end
    if col > 0
        out[out_pos] = UInt8('\n')
        out_pos += 1
    end
    return out_pos
end

function solve(input::Vector{UInt8})::Vector{UInt8}
    len = length(input)
    if len == 0
        return UInt8[]
    end
    out = Vector{UInt8}(undef, len + fld(len, 60) + 16)
    out_pos = 1
    body_start = 1
    search_pos = 1

    while search_pos <= len
        idx = findnext(==(UInt8('>')), input, search_pos)
        if idx === nothing
            break
        end
        if idx > 1 && input[idx - 1] != UInt8('\n') && input[idx - 1] != UInt8('\r')
            search_pos = idx + 1
            continue
        end
        if idx > body_start
            out_pos = flush_revcomp!(input, body_start, idx - 1, out, out_pos)
        end
        nl = findnext(==(UInt8('\n')), input, idx + 1)
        if nl === nothing
            cr = findnext(==(UInt8('\r')), input, idx + 1)
            h_end = cr === nothing ? len : cr
        else
            h_end = nl
        end
        for k in idx:h_end
            out[out_pos] = input[k]
            out_pos += 1
        end
        body_start = h_end + 1
        search_pos = h_end + 1
    end

    if body_start <= len
        out_pos = flush_revcomp!(input, body_start, len, out, out_pos)
    end
    resize!(out, out_pos - 1)
    return out
end

function run_main()
    input = read(stdin)
    raw_iters = get(ENV, "BENCH_ITERS", "")
    iters = something(tryparse(Int, raw_iters), 0)
    if iters > 0
        out = UInt8[]
        for _ in 1:iters
            t0 = time_ns()
            out = solve(input)
            dt = time_ns() - t0
            println(stderr, "ITER_NS ", dt)
        end
        write(stdout, out)
    else
        write(stdout, solve(input))
    end
end

run_main()
