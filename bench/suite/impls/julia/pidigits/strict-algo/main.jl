function trim!(a::Vector{UInt32})
    n = length(a)
    while n > 0 && a[n] == UInt32(0)
        n -= 1
    end
    resize!(a, n)
    return a
end

function cmp_mag(a::Vector{UInt32}, b::Vector{UInt32})::Int
    la = length(a)
    lb = length(b)
    if la != lb
        return la < lb ? -1 : 1
    end
    for i in la:-1:1
        ai = a[i]
        bi = b[i]
        if ai != bi
            return ai < bi ? -1 : 1
        end
    end
    return 0
end

function mul_u32!(a::Vector{UInt32}, m::UInt32)
    if m == UInt32(0) || isempty(a)
        empty!(a)
        return a
    end
    m64 = UInt64(m)
    carry = UInt64(0)
    for i in 1:length(a)
        prod = UInt64(a[i]) * m64 + carry
        a[i] = UInt32(prod & 0xffffffff)
        carry = prod >>> 32
    end
    if carry != UInt64(0)
        push!(a, UInt32(carry))
    end
    return a
end

function mul_u32_into!(dst::Vector{UInt32}, src::Vector{UInt32}, m::UInt32)
    empty!(dst)
    if m == UInt32(0) || isempty(src)
        return dst
    end
    n = length(src)
    resize!(dst, n)
    m64 = UInt64(m)
    carry = UInt64(0)
    for i in 1:n
        prod = UInt64(src[i]) * m64 + carry
        dst[i] = UInt32(prod & 0xffffffff)
        carry = prod >>> 32
    end
    if carry != UInt64(0)
        push!(dst, UInt32(carry))
    end
    return dst
end

function add_mag!(a::Vector{UInt32}, b::Vector{UInt32})
    la = length(a)
    lb = length(b)
    if lb > la
        resize!(a, lb)
        for i in (la + 1):lb
            a[i] = UInt32(0)
        end
        la = lb
    end
    carry = UInt64(0)
    for i in 1:lb
        s = UInt64(a[i]) + UInt64(b[i]) + carry
        a[i] = UInt32(s & 0xffffffff)
        carry = s >>> 32
    end
    i = lb + 1
    while carry != UInt64(0) && i <= la
        s = UInt64(a[i]) + carry
        a[i] = UInt32(s & 0xffffffff)
        carry = s >>> 32
        i += 1
    end
    if carry != UInt64(0)
        push!(a, UInt32(carry))
    end
    return a
end

function sub_mag!(a::Vector{UInt32}, b::Vector{UInt32})
    lb = length(b)
    borrow = Int64(0)
    for i in 1:lb
        d = Int64(a[i]) - Int64(b[i]) - borrow
        if d < 0
            d += Int64(1) << 32
            borrow = Int64(1)
        else
            borrow = Int64(0)
        end
        a[i] = UInt32(d)
    end
    i = lb + 1
    la = length(a)
    while borrow != 0 && i <= la
        d = Int64(a[i]) - borrow
        if d < 0
            d += Int64(1) << 32
            borrow = Int64(1)
        else
            borrow = Int64(0)
        end
        a[i] = UInt32(d)
        i += 1
    end
    return trim!(a)
end

function signed_add_pos!(acc_neg::Bool, acc::Vector{UInt32}, pos::Vector{UInt32})::Bool
    if !acc_neg
        add_mag!(acc, pos)
        return false
    end
    c = cmp_mag(acc, pos)
    if c > 0
        sub_mag!(acc, pos)
        return true
    elseif c == 0
        empty!(acc)
        return false
    else
        # acc = pos - acc
        lp = length(pos)
        la = length(acc)
        if lp > la
            resize!(acc, lp)
            for i in (la + 1):lp
                acc[i] = UInt32(0)
            end
        end
        borrow = Int64(0)
        for i in 1:lp
            d = Int64(pos[i]) - Int64(acc[i]) - borrow
            if d < 0
                d += Int64(1) << 32
                borrow = Int64(1)
            else
                borrow = Int64(0)
            end
            acc[i] = UInt32(d)
        end
        trim!(acc)
        return false
    end
end

function solve(n::Int)::String
    acc = UInt32[]
    acc_neg = false
    den = UInt32[UInt32(1)]
    num = UInt32[UInt32(1)]

    tmp = UInt32[]
    qd = UInt32[]
    rem = UInt32[]
    aux = UInt32[]

    k = UInt32(0)
    emitted = 0
    col = 0
    line = Vector{UInt8}(undef, 10)
    io = IOBuffer()

    while emitted < n
        k += UInt32(1)
        k2 = UInt32(2) * k + UInt32(1)

        mul_u32_into!(aux, num, UInt32(2))
        acc_neg = signed_add_pos!(acc_neg, acc, aux)
        mul_u32!(acc, k2)
        if isempty(acc)
            acc_neg = false
        end
        mul_u32!(den, k2)
        mul_u32!(num, k)

        if acc_neg || cmp_mag(acc, num) < 0
            continue
        end

        # tmp = 3*num + acc
        mul_u32_into!(tmp, num, UInt32(3))
        add_mag!(tmp, acc)

        lt = length(tmp)
        ld = length(den)
        q::UInt64 = UInt64(0)
        if lt == ld
            if ld == 1
                q = UInt64(tmp[1]) ÷ UInt64(den[1])
            else
                nt = (UInt64(tmp[lt]) << 32) | UInt64(tmp[lt - 1])
                dt = (UInt64(den[ld]) << 32) | UInt64(den[ld - 1])
                q = nt ÷ dt
            end
        elseif lt > ld
            nt = (UInt64(tmp[lt]) << 32) | UInt64(tmp[lt - 1])
            q = nt ÷ UInt64(den[ld])
        end
        if q > UInt64(0xffffffff)
            q = UInt64(0xffffffff)
        end

        mul_u32_into!(qd, den, UInt32(q))
        while cmp_mag(tmp, qd) < 0
            q -= UInt64(1)
            sub_mag!(qd, den)
        end
        resize!(rem, length(tmp))
        copyto!(rem, tmp)
        sub_mag!(rem, qd)
        while cmp_mag(rem, den) >= 0
            q += UInt64(1)
            sub_mag!(rem, den)
        end

        # d4 == d3 iff rem + num < den
        resize!(aux, length(rem))
        copyto!(aux, rem)
        add_mag!(aux, num)
        if cmp_mag(aux, den) >= 0
            continue
        end

        emitted += 1
        col += 1
        line[col] = UInt8('0') + UInt8(q)
        if col == 10
            write(io, line)
            println(io, "\t:", emitted)
            col = 0
        end

        # acc = 10 * (acc - den * d3) = 10 * (rem - 3*num)
        mul_u32_into!(aux, num, UInt32(3))
        c = cmp_mag(rem, aux)
        if c >= 0
            sub_mag!(rem, aux)
            resize!(acc, length(rem))
            copyto!(acc, rem)
            acc_neg = false
        else
            sub_mag!(aux, rem)
            resize!(acc, length(aux))
            copyto!(acc, aux)
            acc_neg = true
        end
        mul_u32!(acc, UInt32(10))
        if isempty(acc)
            acc_neg = false
        end
        mul_u32!(num, UInt32(10))
    end

    if col > 0
        for j in (col + 1):10
            line[j] = UInt8(' ')
        end
        write(io, line)
        println(io, "\t:", emitted)
    end
    return String(take!(io))
end

function run_main()
    n = (length(ARGS) >= 1 && !isempty(ARGS[1])) ? parse(Int, ARGS[1]) : 30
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
