const LEAF_SALT = 0x9e3779b97f4a7c15
const NODE_SALT = 0xd1b54a32d192ed03
const M1 = 0xbf58476d1ce4e5b9
const M2 = 0x94d049bb133111eb

@inline function mix64(x::UInt64)::UInt64
    x = xor(x, x >>> 30) * M1
    x = xor(x, x >>> 27) * M2
    return xor(x, x >>> 31)
end

@inline function node_hash(lh::UInt64, rh::UInt64)::UInt64
    rot = (rh << 17) | (rh >>> 47)
    return mix64(xor(xor(lh, rot), NODE_SALT))
end

struct MerkleNode
    hash::UInt64
    left::Union{MerkleNode, Nothing}
    right::Union{MerkleNode, Nothing}
end

function build_tree(depth::Int, idx::UInt64)::MerkleNode
    if depth == 0
        return MerkleNode(mix64(xor(idx, LEAF_SALT)), nothing, nothing)
    end
    left = build_tree(depth - 1, idx << 1)
    right = build_tree(depth - 1, (idx << 1) | UInt64(1))
    return MerkleNode(node_hash(left.hash, right.hash), left, right)
end

function verify_tree(node::MerkleNode)::Int
    l = node.left
    r = node.right
    if l === nothing || r === nothing
        return 1
    end
    lc = verify_tree(l)
    rc = verify_tree(r)
    if lc == 0 || rc == 0
        return 0
    end
    if node.hash != node_hash(l.hash, r.hash)
        return 0
    end
    return 1 + lc + rc
end

function solve(depth::Int)::String
    root = build_tree(depth, UInt64(0))
    verified = verify_tree(root)
    hex = lpad(string(root.hash, base=16), 16, '0')
    return "$(hex) $(verified)\n"
end

function run_main()
    depth = (length(ARGS) >= 1 && !isempty(ARGS[1])) ? parse(Int, ARGS[1]) : 10
    raw_iters = get(ENV, "BENCH_ITERS", "")
    iters = something(tryparse(Int, raw_iters), 0)
    if iters > 0
        out = ""
        for _ in 1:iters
            t0 = time_ns()
            out = solve(depth)
            dt = time_ns() - t0
            println(stderr, "ITER_NS ", dt)
        end
        write(stdout, out)
    else
        write(stdout, solve(depth))
    end
end

run_main()
