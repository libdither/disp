#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct Node {
    struct Node *left;
    struct Node *right;
} Node;

static Node *make_tree(int64_t depth) {
    Node *node = malloc(sizeof(Node));
    if (!node) {
        exit(1);
    }
    if (depth <= 0) {
        node->left = NULL;
        node->right = NULL;
    } else {
        node->left = make_tree(depth - 1);
        node->right = make_tree(depth - 1);
    }
    return node;
}

static uint64_t check_tree(const Node *node) {
    if (!node->left) {
        return 1;
    }
    return 1 + check_tree(node->left) + check_tree(node->right);
}

static void free_tree(Node *node) {
    if (!node) {
        return;
    }
    free_tree(node->left);
    free_tree(node->right);
    free(node);
}

int main(int argc, char **argv) {
    int64_t n = 10;
    if (argc > 1 && argv[1][0] != '\0') {
        char *end = NULL;
        long long parsed = strtoll(argv[1], &end, 10);
        if (end != argv[1]) {
            n = (int64_t)parsed;
        }
    }
    const int64_t min_depth = 4;
    const int64_t max_depth = (min_depth + 2 > n) ? (min_depth + 2) : n;
    if (max_depth >= 62) {
        return 1;
    }
    const int64_t stretch_depth = max_depth + 1;

    Node *stretch = make_tree(stretch_depth);
    printf("stretch tree of depth %" PRId64 "\t check: %" PRIu64 "\n", stretch_depth, check_tree(stretch));
    free_tree(stretch);

    Node *long_lived = make_tree(max_depth);

    for (int64_t depth = min_depth; depth <= max_depth; depth += 2) {
        unsigned shift = (unsigned)(max_depth - depth + min_depth);
        uint64_t iterations = (uint64_t)1 << shift;
        uint64_t total = 0;
        for (uint64_t i = 0; i < iterations; i++) {
            Node *tree = make_tree(depth);
            total += check_tree(tree);
            free_tree(tree);
        }
        printf("%" PRIu64 "\t trees of depth %" PRId64 "\t check: %" PRIu64 "\n", iterations, depth, total);
    }

    printf("long lived tree of depth %" PRId64 "\t check: %" PRIu64 "\n", max_depth, check_tree(long_lived));
    free_tree(long_lived);
    return 0;
}
