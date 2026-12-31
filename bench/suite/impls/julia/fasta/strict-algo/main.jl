const IM = 139968
const IA = 3877
const IC = 29573
const LINE_LEN = 60

const ALU = Vector{UInt8}(
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" *
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" *
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" *
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
)
const ALU_EXT = vcat(ALU, ALU[1:LINE_LEN])

const HDR_ONE = Vector{UInt8}(">ONE Homo sapiens alu\n")
const HDR_TWO = Vector{UInt8}(">TWO IUB ambiguity codes\n")
const HDR_THREE = Vector{UInt8}(">THREE Homo sapiens frequency\n")

function make_cumulative(entries::Vector{Tuple{Char, Float64}})
    n = length(entries)
    chars = Vector{UInt8}(undef, n)
    probs = Vector{Float64}(undef, n)
    cum = 0.0
    for i in 1:n
        chars[i] = UInt8(entries[i][1])
        cum += entries[i][2]
        probs[i] = (i == n) ? 2.0 : cum
    end
    return chars, probs
end

const IUB_CHARS, IUB_PROBS = make_cumulative([
    ('a', 0.27), ('c', 0.12), ('g', 0.12), ('t', 0.27),
    ('B', 0.02), ('D', 0.02), ('H', 0.02), ('K', 0.02),
    ('M', 0.02), ('N', 0.02), ('R', 0.02), ('S', 0.02),
    ('V', 0.02), ('W', 0.02), ('Y', 0.02),
])

const HOMO_CHARS, HOMO_PROBS = make_cumulative([
    ('a', 0.3029549426680),
    ('c', 0.1979883004921),
    ('g', 0.1975473066391),
    ('t', 0.3015094502008),
])

section_bytes(count::Int)::Int = count == 0 ? 0 : count + fld(count + LINE_LEN - 1, LINE_LEN)

function write_bytes!(out::Vector{UInt8}, pos::Int, src::Vector{UInt8})::Int
    n = length(src)
    for i in 1:n
        out[pos + i - 1] = src[i]
    end
    return pos + n
end

function write_repeat!(out::Vector{UInt8}, pos::Int, count::Int)::Int
    alu_len = length(ALU)
    a_pos = 1
    rem = count
    while rem > 0
        m = rem >= LINE_LEN ? LINE_LEN : rem
        for i in 0:(m - 1)
            out[pos + i] = ALU_EXT[a_pos + i]
        end
        pos += m
        out[pos] = UInt8('\n')
        pos += 1
        a_pos += m
        if a_pos > alu_len
            a_pos -= alu_len
        end
        rem -= m
    end
    return pos
end

function write_random!(
    out::Vector{UInt8},
    pos::Int,
    chars::Vector{UInt8},
    probs::Vector{Float64},
    count::Int,
    seed::Int,
)::Tuple{Int, Int}
    inv_im = 1.0 / Float64(IM)
    rem = count
    while rem > 0
        m = rem >= LINE_LEN ? LINE_LEN : rem
        for _ in 1:m
            seed = mod(seed * IA + IC, IM)
            r = Float64(seed) / Float64(IM)
            j = 1
            while r >= probs[j]
                j += 1
            end
            out[pos] = chars[j]
            pos += 1
        end
        out[pos] = UInt8('\n')
        pos += 1
        rem -= m
    end
    return pos, seed
end

function solve(n::Int)::Vector{UInt8}
    c1 = 2 * n
    c2 = 3 * n
    c3 = 5 * n
    total = length(HDR_ONE) + section_bytes(c1) +
            length(HDR_TWO) + section_bytes(c2) +
            length(HDR_THREE) + section_bytes(c3)
    out = Vector{UInt8}(undef, total)
    pos = 1

    pos = write_bytes!(out, pos, HDR_ONE)
    pos = write_repeat!(out, pos, c1)

    pos = write_bytes!(out, pos, HDR_TWO)
    seed = 42
    pos, seed = write_random!(out, pos, IUB_CHARS, IUB_PROBS, c2, seed)

    pos = write_bytes!(out, pos, HDR_THREE)
    pos, _ = write_random!(out, pos, HOMO_CHARS, HOMO_PROBS, c3, seed)
    return out
end

function run_main()
    n = (length(ARGS) >= 1 && !isempty(ARGS[1])) ? parse(Int, ARGS[1]) : 1000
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
