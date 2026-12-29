const TAG_NULL = UInt8(0)
const TAG_BOOL = UInt8(1)
const TAG_INT  = UInt8(2)
const TAG_STR  = UInt8(3)
const TAG_ARR  = UInt8(4)
const TAG_OBJ  = UInt8(5)

const EMPTY_KEYS = String[]

struct JsonNode
    tag::UInt8
    ival::Int64
    sval::String
    keys::Vector{String}
    children::Vector{JsonNode}
end

const NO_CHILDREN = JsonNode[]
const NULL_NODE = JsonNode(TAG_NULL, Int64(0), "", EMPTY_KEYS, NO_CHILDREN)
const TRUE_NODE = JsonNode(TAG_BOOL, Int64(1), "", EMPTY_KEYS, NO_CHILDREN)
const FALSE_NODE = JsonNode(TAG_BOOL, Int64(0), "", EMPTY_KEYS, NO_CHILDREN)

mutable struct ByteWriter
    buf::Vector{UInt8}
    len::Int
    digits::Vector{UInt8}
end

ByteWriter(cap::Int) = ByteWriter(Vector{UInt8}(undef, max(64, cap)), 0, Vector{UInt8}(undef, 24))

@inline function ensure!(w::ByteWriter, extra::Int)
    need = w.len + extra
    cap = length(w.buf)
    if need <= cap
        return
    end
    while cap < need
        cap <<= 1
    end
    resize!(w.buf, cap)
end

@inline function write_byte!(w::ByteWriter, b::UInt8)
    ensure!(w, 1)
    w.len += 1
    w.buf[w.len] = b
end

function write_ascii!(w::ByteWriter, s::String)
    cu = codeunits(s)
    n = length(cu)
    ensure!(w, n)
    pos = w.len
    for i in 1:n
        pos += 1
        w.buf[pos] = cu[i]
    end
    w.len = pos
end

function write_int!(w::ByteWriter, v::Int64)
    if v == 0
        write_byte!(w, UInt8('0'))
        return
    end
    n = v
    if n < 0
        write_byte!(w, UInt8('-'))
        n = -n
    end
    d = 0
    while n > 0
        q = n ÷ 10
        d += 1
        w.digits[d] = UInt8('0') + UInt8(n - q * 10)
        n = q
    end
    ensure!(w, d)
    pos = w.len
    for i in d:-1:1
        pos += 1
        w.buf[pos] = w.digits[i]
    end
    w.len = pos
end

function write_json_string!(w::ByteWriter, s::String)
    cu = codeunits(s)
    n = length(cu)
    ensure!(w, n + 2)
    write_byte!(w, UInt8('"'))
    for i in 1:n
        ch = cu[i]
        if ch == UInt8('"')
            write_ascii!(w, "\\\"")
        elseif ch == UInt8('\\')
            write_ascii!(w, "\\\\")
        elseif ch == UInt8('\b')
            write_ascii!(w, "\\b")
        elseif ch == UInt8('\f')
            write_ascii!(w, "\\f")
        elseif ch == UInt8('\n')
            write_ascii!(w, "\\n")
        elseif ch == UInt8('\r')
            write_ascii!(w, "\\r")
        elseif ch == UInt8('\t')
            write_ascii!(w, "\\t")
        elseif ch < UInt8(32)
            write_ascii!(w, "\\u" * lpad(string(Int(ch), base=16), 4, '0'))
        else
            write_byte!(w, ch)
        end
    end
    write_byte!(w, UInt8('"'))
end

function generate_json(n::Int)::Vector{UInt8}
    w = ByteWriter(n * 128 + 32)
    write_ascii!(w, "{\"items\":[")
    for i in 0:(n - 1)
        if i > 0
            write_byte!(w, UInt8(','))
        end
        write_ascii!(w, "{\"id\":")
        write_int!(w, Int64(i))
        write_ascii!(w, ",\"active\":")
        write_ascii!(w, (i & 1) == 0 ? "true" : "false")
        write_ascii!(w, ",\"name\":\"item_")
        write_int!(w, Int64(i))
        write_ascii!(w, "\",\"tags\":[")
        write_int!(w, Int64(i % 7))
        write_byte!(w, UInt8(','))
        write_int!(w, Int64((i + 1) % 7))
        write_byte!(w, UInt8(','))
        write_int!(w, Int64((i + 2) % 7))
        write_ascii!(w, "],\"meta\":{\"score\":")
        write_int!(w, Int64((i * 37 + 11) % 10000))
        write_ascii!(w, ",\"opt\":")
        if i % 5 == 0
            write_ascii!(w, "null")
        else
            write_int!(w, Int64((i * 17 + 3) % 1000))
        end
        write_ascii!(w, "}}")
    end
    write_ascii!(w, "],\"count\":")
    write_int!(w, Int64(n))
    write_byte!(w, UInt8('}'))
    resize!(w.buf, w.len)
    return w.buf
end

mutable struct JsonParser
    bytes::Vector{UInt8}
    len::Int
    pos::Int
end

function skip_ws!(p::JsonParser)
    b = p.bytes
    len = p.len
    i = p.pos
    while i <= len
        c = b[i]
        if c == UInt8(' ') || c == UInt8('\t') || c == UInt8('\n') || c == UInt8('\r')
            i += 1
        else
            break
        end
    end
    p.pos = i
end

function parse_string!(p::JsonParser)::String
    b = p.bytes
    len = p.len
    if p.pos > len || b[p.pos] != UInt8('"')
        error("expected '\"' at $(p.pos)")
    end
    start = p.pos + 1
    i = start
    while i <= len
        c = b[i]
        if c == UInt8('"')
            p.pos = i + 1
            return String(b[start:(i - 1)])
        elseif c == UInt8('\\')
            return parse_escaped_string!(p, start)
        end
        i += 1
    end
    error("unterminated string")
end

function parse_escaped_string!(p::JsonParser, start::Int)::String
    b = p.bytes
    len = p.len
    i = start
    io = IOBuffer()
    while i <= len
        c = b[i]
        i += 1
        if c == UInt8('"')
            p.pos = i
            return String(take!(io))
        elseif c == UInt8('\\')
            if i > len
                error("unterminated escape")
            end
            esc = b[i]
            i += 1
            if esc == UInt8('"'); write(io, UInt8('"'))
            elseif esc == UInt8('\\'); write(io, UInt8('\\'))
            elseif esc == UInt8('/'); write(io, UInt8('/'))
            elseif esc == UInt8('b'); write(io, UInt8('\b'))
            elseif esc == UInt8('f'); write(io, UInt8('\f'))
            elseif esc == UInt8('n'); write(io, UInt8('\n'))
            elseif esc == UInt8('r'); write(io, UInt8('\r'))
            elseif esc == UInt8('t'); write(io, UInt8('\t'))
            elseif esc == UInt8('u')
                if i + 3 > len
                    error("invalid unicode escape")
                end
                code = parse(Int, String(b[i:(i + 3)]), base=16)
                write(io, Char(code))
                i += 4
            else
                error("invalid escape")
            end
        else
            write(io, c)
        end
    end
    error("unterminated string")
end

function parse_int!(p::JsonParser)::JsonNode
    b = p.bytes
    len = p.len
    i = p.pos
    neg = false
    if b[i] == UInt8('-')
        neg = true
        i += 1
    end
    if i > len || b[i] < UInt8('0') || b[i] > UInt8('9')
        error("invalid number at $i")
    end
    val = Int64(0)
    while i <= len
        c = b[i]
        if c < UInt8('0') || c > UInt8('9')
            break
        end
        val = val * Int64(10) + Int64(c - UInt8('0'))
        i += 1
    end
    p.pos = i
    return JsonNode(TAG_INT, neg ? -val : val, "", EMPTY_KEYS, NO_CHILDREN)
end

function parse_array!(p::JsonParser)::JsonNode
    p.pos += 1
    skip_ws!(p)
    items = JsonNode[]
    if p.pos <= p.len && p.bytes[p.pos] == UInt8(']')
        p.pos += 1
        return JsonNode(TAG_ARR, Int64(0), "", EMPTY_KEYS, items)
    end
    while true
        push!(items, parse_value!(p))
        skip_ws!(p)
        if p.pos > p.len
            error("unterminated array")
        end
        c = p.bytes[p.pos]
        if c == UInt8(',')
            p.pos += 1
        elseif c == UInt8(']')
            p.pos += 1
            return JsonNode(TAG_ARR, Int64(0), "", EMPTY_KEYS, items)
        else
            error("expected ',' or ']'")
        end
    end
end

function parse_object!(p::JsonParser)::JsonNode
    p.pos += 1
    skip_ws!(p)
    keys = String[]
    vals = JsonNode[]
    if p.pos <= p.len && p.bytes[p.pos] == UInt8('}')
        p.pos += 1
        return JsonNode(TAG_OBJ, Int64(0), "", keys, vals)
    end
    while true
        skip_ws!(p)
        k = parse_string!(p)
        skip_ws!(p)
        if p.pos > p.len || p.bytes[p.pos] != UInt8(':')
            error("expected ':'")
        end
        p.pos += 1
        v = parse_value!(p)
        push!(keys, k)
        push!(vals, v)
        skip_ws!(p)
        if p.pos > p.len
            error("unterminated object")
        end
        c = p.bytes[p.pos]
        if c == UInt8(',')
            p.pos += 1
        elseif c == UInt8('}')
            p.pos += 1
            return JsonNode(TAG_OBJ, Int64(0), "", keys, vals)
        else
            error("expected ',' or '}'")
        end
    end
end

function parse_value!(p::JsonParser)::JsonNode
    skip_ws!(p)
    if p.pos > p.len
        error("unexpected EOF")
    end
    b = p.bytes
    i = p.pos
    c = b[i]
    if c == UInt8('{')
        return parse_object!(p)
    elseif c == UInt8('[')
        return parse_array!(p)
    elseif c == UInt8('"')
        return JsonNode(TAG_STR, Int64(0), parse_string!(p), EMPTY_KEYS, NO_CHILDREN)
    elseif c == UInt8('t')
        if i + 3 <= p.len && b[i + 1] == UInt8('r') && b[i + 2] == UInt8('u') && b[i + 3] == UInt8('e')
            p.pos = i + 4
            return TRUE_NODE
        end
        error("invalid literal")
    elseif c == UInt8('f')
        if i + 4 <= p.len && b[i + 1] == UInt8('a') && b[i + 2] == UInt8('l') && b[i + 3] == UInt8('s') && b[i + 4] == UInt8('e')
            p.pos = i + 5
            return FALSE_NODE
        end
        error("invalid literal")
    elseif c == UInt8('n')
        if i + 3 <= p.len && b[i + 1] == UInt8('u') && b[i + 2] == UInt8('l') && b[i + 3] == UInt8('l')
            p.pos = i + 4
            return NULL_NODE
        end
        error("invalid literal")
    elseif c == UInt8('-') || (c >= UInt8('0') && c <= UInt8('9'))
        return parse_int!(p)
    end
    error("unexpected byte")
end

function parse_json(raw::Vector{UInt8})::JsonNode
    p = JsonParser(raw, length(raw), 1)
    root = parse_value!(p)
    skip_ws!(p)
    if p.pos != p.len + 1
        error("trailing bytes")
    end
    return root
end

function walk_ast(node::JsonNode)::Tuple{Int, UInt64}
    nodes = 1
    isum = UInt64(0)
    tag = node.tag
    if tag == TAG_INT
        isum += reinterpret(UInt64, node.ival)
    elseif tag == TAG_ARR || tag == TAG_OBJ
        for child in node.children
            cn, cs = walk_ast(child)
            nodes += cn
            isum += cs
        end
    end
    return nodes, isum
end

function serialize_ast!(node::JsonNode, w::ByteWriter)
    tag = node.tag
    if tag == TAG_NULL
        write_ascii!(w, "null")
    elseif tag == TAG_BOOL
        write_ascii!(w, node.ival != 0 ? "true" : "false")
    elseif tag == TAG_INT
        write_int!(w, node.ival)
    elseif tag == TAG_STR
        write_json_string!(w, node.sval)
    elseif tag == TAG_ARR
        write_byte!(w, UInt8('['))
        ch = node.children
        for i in 1:length(ch)
            if i > 1
                write_byte!(w, UInt8(','))
            end
            serialize_ast!(ch[i], w)
        end
        write_byte!(w, UInt8(']'))
    else
        write_byte!(w, UInt8('{'))
        ks = node.keys
        vs = node.children
        for i in 1:length(ks)
            if i > 1
                write_byte!(w, UInt8(','))
            end
            write_json_string!(w, ks[i])
            write_byte!(w, UInt8(':'))
            serialize_ast!(vs[i], w)
        end
        write_byte!(w, UInt8('}'))
    end
end

function fnv1a64_hex(buf::Vector{UInt8}, len::Int)::String
    h = 0xcbf29ce484222325
    prime = UInt64(1099511628211)
    for i in 1:len
        h = xor(h, UInt64(buf[i])) * prime
    end
    return lpad(string(h, base=16), 16, '0')
end

function solve(n::Int)::String
    raw = generate_json(n)
    ast = parse_json(raw)
    node_count, int_sum = walk_ast(ast)

    w = ByteWriter(length(raw))
    serialize_ast!(ast, w)
    if w.len != length(raw)
        error("roundtrip length mismatch")
    end
    for i in 1:w.len
        if w.buf[i] != raw[i]
            error("roundtrip byte mismatch at $i")
        end
    end

    hex = fnv1a64_hex(w.buf, w.len)
    return "$(w.len) $(node_count) $(int_sum) $(hex)\n"
end

function run_main()
    n = (length(ARGS) >= 1 && !isempty(ARGS[1])) ? parse(Int, ARGS[1]) : 50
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
