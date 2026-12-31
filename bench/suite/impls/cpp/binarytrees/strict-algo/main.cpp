#include <algorithm>
#include <cinttypes>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <memory>

namespace {

struct Node {
    std::unique_ptr<Node> left;
    std::unique_ptr<Node> right;
};

std::unique_ptr<Node> make_tree(int64_t depth) {
    auto node = std::make_unique<Node>();
    if (depth > 0) {
        node->left = make_tree(depth - 1);
        node->right = make_tree(depth - 1);
    }
    return node;
}

uint64_t check_tree(const Node *node) {
    if (!node->left) {
        return 1;
    }
    return 1 + check_tree(node->left.get()) + check_tree(node->right.get());
}

} // namespace

int main(int argc, char **argv) {
    int64_t n = 10;
    if (argc > 1 && argv[1][0] != '\0') {
        char *end = nullptr;
        long long parsed = std::strtoll(argv[1], &end, 10);
        if (end != argv[1]) {
            n = static_cast<int64_t>(parsed);
        }
    }
    constexpr int64_t min_depth = 4;
    const int64_t max_depth = std::max(min_depth + 2, n);
    if (max_depth >= 62) {
        return 1;
    }
    const int64_t stretch_depth = max_depth + 1;

    {
        auto stretch = make_tree(stretch_depth);
        std::printf("stretch tree of depth %" PRId64 "\t check: %" PRIu64 "\n", stretch_depth, check_tree(stretch.get()));
    }

    auto long_lived = make_tree(max_depth);

    for (int64_t depth = min_depth; depth <= max_depth; depth += 2) {
        const unsigned shift = static_cast<unsigned>(max_depth - depth + min_depth);
        const uint64_t iterations = uint64_t{1} << shift;
        uint64_t total = 0;
        for (uint64_t i = 0; i < iterations; i++) {
            auto tree = make_tree(depth);
            total += check_tree(tree.get());
        }
        std::printf("%" PRIu64 "\t trees of depth %" PRId64 "\t check: %" PRIu64 "\n", iterations, depth, total);
    }

    std::printf("long lived tree of depth %" PRId64 "\t check: %" PRIu64 "\n", max_depth, check_tree(long_lived.get()));
    return 0;
}
