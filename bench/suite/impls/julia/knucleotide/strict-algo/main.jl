function make_base_map()::Vector{UInt8}
    m = fill(UInt8(255), 256)
    m[Int('A') + 1] = UInt8(0)
    m[Int('a') + 1] = UInt8(0)
    m[Int('C') + 1] = UInt8(1)
    m[Int('c') + 1] = UInt8(1)
    m[Int('G') + 1] = UInt8(2)
    m[Int('g') + 1] = UInt8(2)
    m[Int('T') + 1] = UInt8(3)
    m[Int('t') + 1] = UInt8(3)
    return m
end

const BASE_MAP = make_base_map()
const BASES = ("A", "C", "G", "T")
const QUERIES = ("GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT")

function pack_pattern(pat::String)::UInt64
    acc = UInt64(0)
    for b in codeunits(pat)
        acc = (acc << 2) | UInt64(BASE_MAP[Int(b) + 1])
    end
    return acc
end

const QUERY_CODES = Tuple(pack_pattern(q) for q in QUERIES)
const QUERY_LENS = Tuple(length(q) for q in QUERIES)

function extract_three(input::Vector{UInt8})::Vector{UInt8}
    len = length(input)
    pos = 1
    start_idx = 0

    while pos <= len
        idx = findnext(==(UInt8('>')), input, pos)
        if idx === nothing
            break
        end
        if idx > 1 && input[idx - 1] != UInt8('\n') && input[idx - 1] != UInt8('\r')
            pos = idx + 1
            continue
        end
        if idx + 5 <= len &&
           input[idx + 1] == UInt8('T') &&
           input[idx + 2] == UInt8('H') &&
           input[idx + 3] == UInt8('R') &&
           input[idx + 4] == UInt8('E') &&
           input[idx + 5] == UInt8('E')
            nl = findnext(==(UInt8('\n')), input, idx + 6)
            start_idx = nl === nothing ? (len + 1) : (nl + 1)
            break
        end
        pos = idx + 1
    end

    if start_idx == 0 || start_idx > len
        return UInt8[]
    end

    end_idx = len + 1
    scan = start_idx
    while scan <= len
        idx = findnext(==(UInt8('>')), input, scan)
        if idx === nothing
            break
        end
        if idx == start_idx || input[idx - 1] == UInt8('\n') || input[idx - 1] == UInt8('\r')
            end_idx = idx
            break
        end
        scan = idx + 1
    end

    seq = Vector{UInt8}(undef, end_idx - start_idx)
    seq_len = 0
    for i in start_idx:(end_idx - 1)
        code = BASE_MAP[Int(input[i]) + 1]
        if code != UInt8(255)
            seq_len += 1
            seq[seq_len] = code
        end
    end
    resize!(seq, seq_len)
    return seq
end

function next_pow2(v::Int)::Int
    p = 64
    while p < v
        p <<= 1
    end
    return p
end

@inline function hash_u64(x::UInt64)::UInt64
    h = xor(x, x >>> 30) * 0xbf58476d1ce4e5b9
    h = xor(h, h >>> 27) * 0x94d049bb133111eb
    return xor(h, h >>> 31)
end

function count_kmer_query(seq::Vector{UInt8}, k::Int, pat::UInt64)::Int
    n = length(seq)
    if n < k
        return 0
    end
    max_distinct = k <= 10 ? (1 << (2 * k)) : min(n - k + 1, 1 << 22)
    cap = next_pow2(min(max_distinct * 2, 1 << 23))
    mask = UInt64(cap - 1)
    limit = (cap * 7) >> 3
    keys = zeros(UInt64, cap)
    counts = zeros(Int32, cap)
    used = 0

    k_mask = (UInt64(1) << (2 * k)) - UInt64(1)
    code = UInt64(0)
    for i in 1:(k - 1)
        code = ((code << 2) | UInt64(seq[i])) & k_mask
    end

    for i in k:n
        code = ((code << 2) | UInt64(seq[i])) & k_mask
        slot = Int(hash_u64(code) & mask) + 1
        while true
            c = counts[slot]
            if c == Int32(0)
                keys[slot] = code
                counts[slot] = Int32(1)
                used += 1
                if used >= limit
                    old_cap = cap
                    old_keys = keys
                    old_counts = counts
                    cap <<= 1
                    mask = UInt64(cap - 1)
                    limit = (cap * 7) >> 3
                    keys = zeros(UInt64, cap)
                    counts = zeros(Int32, cap)
                    for j in 1:old_cap
                        oc = old_counts[j]
                        if oc != Int32(0)
                            ok = old_keys[j]
                            ns = Int(hash_u64(ok) & mask) + 1
                            while counts[ns] != Int32(0)
                                ns = (ns & (cap - 1)) + 1
                            end
                            keys[ns] = ok
                            counts[ns] = oc
                        end
                    end
                end
                break
            elseif keys[slot] == code
                counts[slot] = c + Int32(1)
                break
            end
            slot = (slot & (cap - 1)) + 1
        end
    end

    slot = Int(hash_u64(pat) & mask) + 1
    while true
        c = counts[slot]
        if c == Int32(0)
            return 0
        elseif keys[slot] == pat
            return Int(c)
        end
        slot = (slot & (cap - 1)) + 1
    end
end

function fmt_pct_half_up(cnt::Int, total::Int)::String
    val = (200000 * Int64(cnt) + Int64(total)) ÷ (2 * Int64(total))
    ip = val ÷ 1000
    fp = val % 1000
    return string(ip, ".", lpad(string(fp), 3, '0'))
end

function solve(input::Vector{UInt8})::String
    seq = extract_three(input)
    n = length(seq)

    c1 = zeros(Int, 4)
    for i in 1:n
        c1[Int(seq[i]) + 1] += 1
    end
    e1 = [(BASES[i], c1[i]) for i in 1:4]
    sort!(e1, by = x -> (-x[2], x[1]))

    c2 = zeros(Int, 16)
    if n >= 2
        prev = Int(seq[1])
        for i in 2:n
            cur = Int(seq[i])
            c2[(prev << 2) + cur + 1] += 1
            prev = cur
        end
    end
    e2 = Vector{Tuple{String, Int}}(undef, 16)
    idx = 1
    for a in 0:3
        for b in 0:3
            e2[idx] = (BASES[a + 1] * BASES[b + 1], c2[(a << 2) + b + 1])
            idx += 1
        end
    end
    sort!(e2, by = x -> (-x[2], x[1]))

    io = IOBuffer()
    denom1 = n > 0 ? n : 1
    for (k, cnt) in e1
        println(io, k, " ", fmt_pct_half_up(cnt, denom1))
    end
    println(io)

    denom2 = n > 1 ? (n - 1) : 1
    for (k, cnt) in e2
        println(io, k, " ", fmt_pct_half_up(cnt, denom2))
    end
    println(io)

    for i in 1:length(QUERIES)
        cnt = count_kmer_query(seq, QUERY_LENS[i], QUERY_CODES[i])
        println(io, cnt, "\t", QUERIES[i])
    end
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
