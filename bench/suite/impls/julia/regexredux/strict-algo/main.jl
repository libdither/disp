const VARIANTS = (
    "agggtaaa|tttaccct",
    "[cgt]gggtaaa|tttaccc[acg]",
    "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct",
    "agg[act]taaa|ttta[agt]cct",
    "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct",
    "agggta[cgt]a|t[acg]taccct",
    "agggtaa[cgt]|[acg]ttaccct",
)

function make_base_id()::Vector{UInt8}
    t = zeros(UInt8, 256)
    t[Int('A') + 1] = UInt8(1)
    t[Int('a') + 1] = UInt8(1)
    t[Int('C') + 1] = UInt8(2)
    t[Int('c') + 1] = UInt8(2)
    t[Int('G') + 1] = UInt8(3)
    t[Int('g') + 1] = UInt8(3)
    t[Int('T') + 1] = UInt8(4)
    t[Int('t') + 1] = UInt8(4)
    return t
end

const BASE_ID = make_base_id()

function pack3(arr::Tuple{Vararg{Int}})::UInt32
    acc = UInt32(0)
    for v in arr
        acc = (acc << 3) | UInt32(v)
    end
    return acc
end

const WIN_MASK = UInt32((1 << 24) - 1)
const LO12_MASK = UInt32((1 << 12) - 1)
const FWD_STEM = pack3((1, 3, 3, 3, 4, 1, 1, 1))
const REV_STEM = pack3((4, 4, 4, 1, 2, 2, 2, 4))

const M_P0 = WIN_MASK & ~(UInt32(7) << 21)
const M_P1 = WIN_MASK & ~(UInt32(7) << 18)
const M_P2 = WIN_MASK & ~(UInt32(7) << 15)
const M_P3 = WIN_MASK & ~(UInt32(7) << 12)
const M_P4 = WIN_MASK & ~(UInt32(7) << 9)
const M_P5 = WIN_MASK & ~(UInt32(7) << 6)
const M_P6 = WIN_MASK & ~(UInt32(7) << 3)
const M_P7 = WIN_MASK & ~UInt32(7)

@inline function record_match!(counts::Vector{Int}, next_allowed::Vector{Int}, variant::Int, end_idx::Int)
    if end_idx - 7 >= next_allowed[variant]
        counts[variant] += 1
        next_allowed[variant] = end_idx + 1
    end
end

function count_variants(seq::Vector{UInt8}, len::Int)::Vector{Int}
    counts = zeros(Int, 9)
    next_allowed = ones(Int, 9)
    win = UInt32(0)
    ok = 0

    for i in 1:len
        bid = BASE_ID[Int(seq[i]) + 1]
        if bid == UInt8(0)
            win = UInt32(0)
            ok = 0
            continue
        end
        win = ((win << 3) | UInt32(bid)) & WIN_MASK
        ok += 1
        if ok < 8
            continue
        end

        df = xor(win, FWD_STEM)
        if (df & LO12_MASK) == UInt32(0) || (df >>> 12) == UInt32(0)
            if df == UInt32(0); record_match!(counts, next_allowed, 1, i)
            elseif (df & M_P0) == UInt32(0); record_match!(counts, next_allowed, 2, i)
            elseif (df & M_P1) == UInt32(0); record_match!(counts, next_allowed, 3, i)
            elseif (df & M_P2) == UInt32(0); record_match!(counts, next_allowed, 4, i)
            elseif (df & M_P3) == UInt32(0); record_match!(counts, next_allowed, 5, i)
            elseif (df & M_P4) == UInt32(0); record_match!(counts, next_allowed, 6, i)
            elseif (df & M_P5) == UInt32(0); record_match!(counts, next_allowed, 7, i)
            elseif (df & M_P6) == UInt32(0); record_match!(counts, next_allowed, 8, i)
            elseif (df & M_P7) == UInt32(0); record_match!(counts, next_allowed, 9, i)
            end
        end

        dr = xor(win, REV_STEM)
        if (dr & LO12_MASK) == UInt32(0) || (dr >>> 12) == UInt32(0)
            if dr == UInt32(0); record_match!(counts, next_allowed, 1, i)
            elseif (dr & M_P7) == UInt32(0); record_match!(counts, next_allowed, 2, i)
            elseif (dr & M_P6) == UInt32(0); record_match!(counts, next_allowed, 3, i)
            elseif (dr & M_P5) == UInt32(0); record_match!(counts, next_allowed, 4, i)
            elseif (dr & M_P4) == UInt32(0); record_match!(counts, next_allowed, 5, i)
            elseif (dr & M_P3) == UInt32(0); record_match!(counts, next_allowed, 6, i)
            elseif (dr & M_P2) == UInt32(0); record_match!(counts, next_allowed, 7, i)
            elseif (dr & M_P1) == UInt32(0); record_match!(counts, next_allowed, 8, i)
            elseif (dr & M_P0) == UInt32(0); record_match!(counts, next_allowed, 9, i)
            end
        end
    end
    return counts
end

function sub1(src::Vector{UInt8}, len::Int, dst::Vector{UInt8})::Int
    i = 1
    o = 0
    while i <= len
        c0 = src[i]
        if c0 == UInt8('t') && i + 3 <= len && src[i + 1] == UInt8('H') && src[i + 2] == UInt8('a') &&
           (src[i + 3] == UInt8('N') || src[i + 3] == UInt8('t'))
            dst[o + 1] = UInt8('<')
            dst[o + 2] = UInt8('4')
            dst[o + 3] = UInt8('>')
            o += 3
            i += 4
        else
            o += 1
            dst[o] = c0
            i += 1
        end
    end
    return o
end

function sub2(src::Vector{UInt8}, len::Int, dst::Vector{UInt8})::Int
    i = 1
    o = 0
    while i <= len
        c0 = src[i]
        if i + 2 <= len && (
            (c0 == UInt8('a') && src[i + 1] == UInt8('N') && src[i + 2] == UInt8('D')) ||
            (c0 == UInt8('c') && src[i + 1] == UInt8('a') && src[i + 2] == UInt8('N')) ||
            (c0 == UInt8('H') && src[i + 1] == UInt8('a') && (src[i + 2] == UInt8('D') || src[i + 2] == UInt8('S'))) ||
            (c0 == UInt8('W') && src[i + 1] == UInt8('a') && src[i + 2] == UInt8('S'))
        )
            dst[o + 1] = UInt8('<')
            dst[o + 2] = UInt8('3')
            dst[o + 3] = UInt8('>')
            o += 3
            i += 3
        else
            o += 1
            dst[o] = c0
            i += 1
        end
    end
    return o
end

function sub3(src::Vector{UInt8}, len::Int, dst::Vector{UInt8})::Int
    i = 1
    o = 0
    while i <= len
        c0 = src[i]
        if i + 1 <= len && (
            (c0 == UInt8('a') && (src[i + 1] == UInt8('N') || src[i + 1] == UInt8('S') || src[i + 1] == UInt8('t'))) ||
            (c0 == UInt8('B') && src[i + 1] == UInt8('Y'))
        )
            dst[o + 1] = UInt8('<')
            dst[o + 2] = UInt8('2')
            dst[o + 3] = UInt8('>')
            o += 3
            i += 2
        else
            o += 1
            dst[o] = c0
            i += 1
        end
    end
    return o
end

function sub4(src::Vector{UInt8}, len::Int, dst::Vector{UInt8})::Int
    i = 1
    o = 0
    while i <= len
        c0 = src[i]
        if c0 == UInt8('<')
            j = i + 1
            while j <= len && src[j] != UInt8('>')
                j += 1
            end
            if j <= len
                o += 1
                dst[o] = UInt8('|')
                i = j + 1
            else
                o += 1
                dst[o] = c0
                i += 1
            end
        else
            o += 1
            dst[o] = c0
            i += 1
        end
    end
    return o
end

function sub5(src::Vector{UInt8}, len::Int, dst::Vector{UInt8})::Int
    i = 1
    o = 0
    while i <= len
        c0 = src[i]
        if c0 == UInt8('|') && i + 1 <= len && src[i + 1] != UInt8('|')
            j = i + 2
            while j <= len && src[j] != UInt8('|')
                j += 1
            end
            if j <= len
                o += 1
                dst[o] = UInt8('-')
                i = j + 1
            else
                o += 1
                dst[o] = c0
                i += 1
            end
        else
            o += 1
            dst[o] = c0
            i += 1
        end
    end
    return o
end

function solve(input::Vector{UInt8})::String
    ilen = length(input)
    max_buf = ilen + (ilen >> 1) + 4
    buf_a = Vector{UInt8}(undef, max_buf)
    buf_b = Vector{UInt8}(undef, max_buf)

    clen = 0
    i = 1
    while i <= ilen
        b = input[i]
        if b == UInt8('>')
            nl = findnext(==(UInt8('\n')), input, i + 1)
            if nl === nothing
                clen += 1
                buf_a[clen] = b
                i += 1
            else
                i = nl + 1
            end
        elseif b == UInt8('\n')
            i += 1
        else
            clen += 1
            buf_a[clen] = b
            i += 1
        end
    end

    counts = count_variants(buf_a, clen)
    l1 = sub1(buf_a, clen, buf_b)
    l2 = sub2(buf_b, l1, buf_a)
    l3 = sub3(buf_a, l2, buf_b)
    l4 = sub4(buf_b, l3, buf_a)
    flen = sub5(buf_a, l4, buf_b)

    io = IOBuffer()
    for v in 1:9
        println(io, VARIANTS[v], " ", counts[v])
    end
    println(io, "\n", ilen, "\n", clen, "\n", flen)
    return String(take!(io))
end

function run_main()
    input = read(stdin)
    raw_iters = get(ENV, "BENCH_ITERS", "")
    iters = something(tryparse(Int, raw_iters), 0)
    if iters > 0
        out = ""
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
