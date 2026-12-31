function solve(n::Int)::Vector{UInt8}
    header = Vector{UInt8}("P4\n$(n) $(n)\n")
    row_bytes = (n + 7) >> 3
    hlen = length(header)
    out = Vector{UInt8}(undef, hlen + n * row_bytes)
    for i in 1:hlen
        out[i] = header[i]
    end

    inv_n = 2.0 / Float64(n)
    cr_table = Vector{Float64}(undef, n)
    for x in 0:(n - 1)
        cr_table[x + 1] = Float64(x) * inv_n - 1.5
    end

    pos = hlen + 1
    for y in 0:(n - 1)
        ci = Float64(y) * inv_n - 1.0
        byte_acc = UInt8(0)
        bit_num = 0
        for x in 1:n
            cr = cr_table[x]
            zr = cr
            zi = ci
            bit = UInt8(1)
            for _ in 1:49
                tr = zr * zr
                ti = zi * zi
                if tr + ti > 4.0
                    bit = UInt8(0)
                    break
                end
                zi = (zr + zr) * zi + ci
                zr = tr - ti + cr
            end
            if bit == UInt8(1) && (zr * zr + zi * zi > 4.0)
                bit = UInt8(0)
            end
            byte_acc = (byte_acc << 1) | bit
            bit_num += 1
            if bit_num == 8
                out[pos] = byte_acc
                pos += 1
                byte_acc = UInt8(0)
                bit_num = 0
            end
        end
        if bit_num > 0
            out[pos] = byte_acc << (8 - bit_num)
            pos += 1
        end
    end
    return out
end

function run_main()
    n = (length(ARGS) >= 1 && !isempty(ARGS[1])) ? parse(Int, ARGS[1]) : 200
    raw_iters = get(ENV, "BENCH_ITERS", "")
    iters = something(tryparse(Int, raw_iters), 0)
    if iters > 0
        out = UInt8[]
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
