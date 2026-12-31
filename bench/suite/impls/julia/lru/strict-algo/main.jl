const CAP = 256
const KEY_SPACE = 512
const LCG_A = UInt64(6364136223846793005)
const LCG_C = UInt64(1442695040888963407)
const FNV_OFFSET = 0xcbf29ce484222325
const FNV_PRIME = UInt64(1099511628211)

function solve(n::Int)::String
    prev = zeros(Int32, KEY_SPACE)
    next = zeros(Int32, KEY_SPACE)
    vals = zeros(UInt32, KEY_SPACE)
    present = zeros(UInt8, KEY_SPACE)

    head = Int32(0)
    tail = Int32(0)
    size = 0

    state = 0x123456789abcdef0
    checksum = FNV_OFFSET
    hits = 0
    misses = 0
    evictions = 0

    for step in 0:(n - 1)
        state = state * LCG_A + LCG_C
        op = (state >>> 32) % UInt64(10)
        key0 = Int((state >>> 16) & UInt64(511))
        idx = Int32(key0 + 1)

        if op < UInt64(6)
            if present[idx] != UInt8(0)
                if idx != head
                    p = prev[idx]
                    nx = next[idx]
                    if p != Int32(0)
                        next[p] = nx
                    end
                    if nx != Int32(0)
                        prev[nx] = p
                    else
                        tail = p
                    end
                    prev[idx] = Int32(0)
                    next[idx] = head
                    if head != Int32(0)
                        prev[head] = idx
                    end
                    head = idx
                end
                hits += 1
                checksum = xor(checksum, UInt64(vals[idx])) * FNV_PRIME
            else
                misses += 1
                checksum = xor(checksum, UInt64(key0 + 1)) * FNV_PRIME
            end
        else
            val = UInt32(xor(state >>> 8, UInt64(step)) & 0xffffffff)
            if present[idx] != UInt8(0)
                vals[idx] = val
                if idx != head
                    p = prev[idx]
                    nx = next[idx]
                    if p != Int32(0)
                        next[p] = nx
                    end
                    if nx != Int32(0)
                        prev[nx] = p
                    else
                        tail = p
                    end
                    prev[idx] = Int32(0)
                    next[idx] = head
                    if head != Int32(0)
                        prev[head] = idx
                    end
                    head = idx
                end
            else
                if size == CAP
                    old = tail
                    present[old] = UInt8(0)
                    p = prev[old]
                    tail = p
                    if p != Int32(0)
                        next[p] = Int32(0)
                    else
                        head = Int32(0)
                    end
                    prev[old] = Int32(0)
                    next[old] = Int32(0)
                    size -= 1
                    evictions += 1
                end
                present[idx] = UInt8(1)
                vals[idx] = val
                prev[idx] = Int32(0)
                next[idx] = head
                if head != Int32(0)
                    prev[head] = idx
                else
                    tail = idx
                end
                head = idx
                size += 1
            end
        end
    end

    cur = head
    while cur != Int32(0)
        k_val = (UInt64(cur - Int32(1)) << 32) | UInt64(vals[cur])
        checksum = xor(checksum, k_val) * FNV_PRIME
        cur = next[cur]
    end

    hex = lpad(string(checksum, base=16), 16, '0')
    return "$(hits) $(misses) $(evictions) $(size) $(hex)\n"
end

function run_main()
    n = (length(ARGS) >= 1 && !isempty(ARGS[1])) ? parse(Int, ARGS[1]) : 2000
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
