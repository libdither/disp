import std.conv : to;
import std.stdio : writefln;

final class Node {
    Node left;
    Node right;

    this(Node l, Node r) @safe pure nothrow @nogc {
        left = l;
        right = r;
    }
}

Node makeTree(int depth) @safe pure nothrow {
    if (depth == 0) {
        return new Node(null, null);
    }
    return new Node(makeTree(depth - 1), makeTree(depth - 1));
}

long checkTree(const Node node) @safe pure nothrow @nogc {
    if (node.left is null) {
        return 1;
    }
    return 1 + checkTree(node.left) + checkTree(node.right);
}

void main(string[] args) @safe {
    int n = (args.length > 1) ? to!int(args[1]) : 10;
    enum int minDepth = 4;
    int maxDepth = (minDepth + 2 > n) ? (minDepth + 2) : n;
    int stretchDepth = maxDepth + 1;

    auto stretch = makeTree(stretchDepth);
    writefln("stretch tree of depth %d\t check: %d", stretchDepth, checkTree(stretch));

    auto longLived = makeTree(maxDepth);

    for (int depth = minDepth; depth <= maxDepth; depth += 2) {
        long iterations = 1L << (maxDepth - depth + minDepth);
        long total = 0;
        for (long i = 0; i < iterations; i++) {
            auto tree = makeTree(depth);
            total += checkTree(tree);
        }
        writefln("%d\t trees of depth %d\t check: %d", iterations, depth, total);
    }

    writefln("long lived tree of depth %d\t check: %d", maxDepth, checkTree(longLived));
}
