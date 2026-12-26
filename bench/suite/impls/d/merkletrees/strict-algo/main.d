import std.conv : to;
import std.stdio : writefln;

enum ulong LEAF_SALT = 0x9E3779B97F4A7C15UL;
enum ulong NODE_SALT = 0xD1B54A32D192ED03UL;

struct Node {
    ulong hash;
    int left;
    int right;
}

ulong mix64(ulong x) @safe pure nothrow @nogc {
    x = (x ^ (x >> 30)) * 0xBF58476D1CE4E5B9UL;
    x = (x ^ (x >> 27)) * 0x94D049BB133111EBUL;
    return x ^ (x >> 31);
}

ulong nodeHash(ulong lh, ulong rh) @safe pure nothrow @nogc {
    ulong rot = (rh << 17) | (rh >> 47);
    return mix64(lh ^ rot ^ NODE_SALT);
}

int buildTree(Node[] arena, ref int nextId, int depth, ulong idx) @safe pure nothrow @nogc {
    int id = nextId++;
    if (depth == 0) {
        arena[id] = Node(mix64(idx ^ LEAF_SALT), -1, -1);
        return id;
    }
    int left = buildTree(arena, nextId, depth - 1, idx << 1);
    int right = buildTree(arena, nextId, depth - 1, (idx << 1) | 1UL);
    ulong h = nodeHash(arena[left].hash, arena[right].hash);
    arena[id] = Node(h, left, right);
    return id;
}

ulong verifyTree(const Node[] arena, int id) @safe pure nothrow @nogc {
    const node = arena[id];
    if (node.left < 0 || node.right < 0) {
        return 1;
    }
    ulong lc = verifyTree(arena, node.left);
    ulong rc = verifyTree(arena, node.right);
    if (lc == 0 || rc == 0 || node.hash != nodeHash(arena[node.left].hash, arena[node.right].hash)) {
        return 0;
    }
    return 1 + lc + rc;
}

void main(string[] args) @safe {
    int depth = (args.length > 1) ? to!int(args[1]) : 10;
    size_t totalNodes = cast(size_t) ((1UL << (depth + 1)) - 1UL);
    Node[] arena = new Node[](totalNodes);
    int nextId = 0;

    int root = buildTree(arena, nextId, depth, 0UL);
    ulong verified = verifyTree(arena, root);

    writefln("%016x %d", arena[root].hash, verified);
}
