#include <cinttypes>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <vector>

namespace {

constexpr uint64_t LEAF_SALT = 0x9E3779B97F4A7C15ULL;
constexpr uint64_t NODE_SALT = 0xD1B54A32D192ED03ULL;

struct Node {
    uint64_t hash;
    int64_t left;
    int64_t right;
};

inline uint64_t mix64(uint64_t x) {
    x = (x ^ (x >> 30)) * 0xBF58476D1CE4E5B9ULL;
    x = (x ^ (x >> 27)) * 0x94D049BB133111EBULL;
    return x ^ (x >> 31);
}

inline uint64_t node_hash(uint64_t lh, uint64_t rh) {
    uint64_t rot = (rh << 17) | (rh >> 47);
    return mix64(lh ^ rot ^ NODE_SALT);
}

int64_t build_tree(std::vector<Node> &pool, int depth, uint64_t idx) {
    int64_t id = static_cast<int64_t>(pool.size());
    pool.push_back({0ULL, -1, -1});
    if (depth == 0) {
        pool[static_cast<size_t>(id)].hash = mix64(idx ^ LEAF_SALT);
        return id;
    }
    int64_t left = build_tree(pool, depth - 1, idx << 1);
    int64_t right = build_tree(pool, depth - 1, (idx << 1) | 1ULL);
    pool[static_cast<size_t>(id)].hash =
        node_hash(pool[static_cast<size_t>(left)].hash, pool[static_cast<size_t>(right)].hash);
    pool[static_cast<size_t>(id)].left = left;
    pool[static_cast<size_t>(id)].right = right;
    return id;
}

uint64_t verify_tree(const std::vector<Node> &pool, int64_t id) {
    const Node &node = pool[static_cast<size_t>(id)];
    if (node.left < 0 || node.right < 0) {
        return 1ULL;
    }
    uint64_t lc = verify_tree(pool, node.left);
    uint64_t rc = verify_tree(pool, node.right);
    if (lc == 0ULL || rc == 0ULL ||
        node.hash != node_hash(pool[static_cast<size_t>(node.left)].hash,
                               pool[static_cast<size_t>(node.right)].hash)) {
        return 0ULL;
    }
    return 1ULL + lc + rc;
}

} // namespace

int main(int argc, char **argv) {
    int depth = 10;
    if (argc > 1 && argv[1][0] != '\0') {
        char *end = nullptr;
        long parsed = std::strtol(argv[1], &end, 10);
        if (end != argv[1]) {
            if (parsed < 0 || parsed > 62) {
                return 1;
            }
            depth = static_cast<int>(parsed);
        }
    }
    if (depth < 0 || static_cast<size_t>(depth + 1) >= sizeof(size_t) * 8) {
        return 1;
    }

    size_t total_nodes = (static_cast<size_t>(1) << static_cast<unsigned>(depth + 1)) - 1;
    std::vector<Node> pool;
    pool.reserve(total_nodes);

    int64_t root = build_tree(pool, depth, 0ULL);
    uint64_t verified = verify_tree(pool, root);

    std::printf("%016" PRIx64 " %" PRIu64 "\n", pool[static_cast<size_t>(root)].hash, verified);
    return 0;
}
