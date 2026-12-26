import std.conv : to;
import std.stdio : writefln;

struct Node {
    int left;
    int right;
}

struct Arena {
    Node[] nodes;
    size_t used;

    this(size_t cap) @safe pure nothrow {
        nodes = new Node[](cap);
        used = 0;
    }

    void reset() @safe pure nothrow @nogc {
        used = 0;
    }

    int alloc(int left, int right) @safe pure nothrow @nogc {
        int idx = cast(int) used;
        nodes[used++] = Node(left, right);
        return idx;
    }
}

int makeTree(ref Arena arena, int depth) @safe pure nothrow @nogc {
    if (depth == 0) {
        return arena.alloc(-1, -1);
    }
    int left = makeTree(arena, depth - 1);
    int right = makeTree(arena, depth - 1);
    return arena.alloc(left, right);
}

long checkTree(const(Node)[] nodes, int idx) @safe pure nothrow @nogc {
    const node = nodes[idx];
    if (node.left < 0) {
        return 1;
    }
    return 1 + checkTree(nodes, node.left) + checkTree(nodes, node.right);
}

size_t nodesForDepth(int depth) @safe pure nothrow @nogc {
    return (cast(size_t) 1 << (depth + 1)) - 1;
}

void main(string[] args) @safe {
    int n = (args.length > 1) ? to!int(args[1]) : 10;
    enum int minDepth = 4;
    int maxDepth = (minDepth + 2 > n) ? (minDepth + 2) : n;
    int stretchDepth = maxDepth + 1;

    {
        auto stretchArena = Arena(nodesForDepth(stretchDepth));
        int stretchRoot = makeTree(stretchArena, stretchDepth);
        writefln("stretch tree of depth %d\t check: %d", stretchDepth, checkTree(stretchArena.nodes, stretchRoot));
    }

    auto longArena = Arena(nodesForDepth(maxDepth));
    int longRoot = makeTree(longArena, maxDepth);

    auto workArena = Arena(nodesForDepth(maxDepth));
    for (int depth = minDepth; depth <= maxDepth; depth += 2) {
        long iterations = 1L << (maxDepth - depth + minDepth);
        long total = 0;
        for (long i = 0; i < iterations; i++) {
            workArena.reset();
            int root = makeTree(workArena, depth);
            total += checkTree(workArena.nodes, root);
        }
        writefln("%d\t trees of depth %d\t check: %d", iterations, depth, total);
    }

    writefln("long lived tree of depth %d\t check: %d", maxDepth, checkTree(longArena.nodes, longRoot));
}
