#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <memory>

namespace {

struct Node {
    std::unique_ptr<Node> left;
    std::unique_ptr<Node> right;
};

std::unique_ptr<Node> make_tree(int depth) {
    auto node = std::make_unique<Node>();
    if (depth > 0) {
        node->left = make_tree(depth - 1);
        node->right = make_tree(depth - 1);
    }
    return node;
}

long long check_tree(const Node *node) {
    if (!node->left) {
        return 1;
    }
    return 1 + check_tree(node->left.get()) + check_tree(node->right.get());
}

} // namespace

int main(int argc, char **argv) {
    int n = (argc > 1) ? std::atoi(argv[1]) : 10;
    constexpr int min_depth = 4;
    const int max_depth = std::max(min_depth + 2, n);
    const int stretch_depth = max_depth + 1;

    {
        auto stretch = make_tree(stretch_depth);
        std::printf("stretch tree of depth %d\t check: %lld\n", stretch_depth, check_tree(stretch.get()));
    }

    auto long_lived = make_tree(max_depth);

    for (int depth = min_depth; depth <= max_depth; depth += 2) {
        long long iterations = 1LL << (max_depth - depth + min_depth);
        long long total = 0;
        for (long long i = 0; i < iterations; i++) {
            auto tree = make_tree(depth);
            total += check_tree(tree.get());
        }
        std::printf("%lld\t trees of depth %d\t check: %lld\n", iterations, depth, total);
    }

    std::printf("long lived tree of depth %d\t check: %lld\n", max_depth, check_tree(long_lived.get()));
    return 0;
}
