#include <stdio.h>
#include <stdlib.h>

typedef struct Node {
    struct Node *left;
    struct Node *right;
} Node;

static Node *make_tree(int depth) {
    Node *node = malloc(sizeof(Node));
    if (!node) {
        exit(1);
    }
    if (depth == 0) {
        node->left = NULL;
        node->right = NULL;
    } else {
        node->left = make_tree(depth - 1);
        node->right = make_tree(depth - 1);
    }
    return node;
}

static long long check_tree(const Node *node) {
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
    int n = (argc > 1) ? atoi(argv[1]) : 10;
    const int min_depth = 4;
    const int max_depth = (min_depth + 2 > n) ? (min_depth + 2) : n;
    const int stretch_depth = max_depth + 1;

    Node *stretch = make_tree(stretch_depth);
    printf("stretch tree of depth %d\t check: %lld\n", stretch_depth, check_tree(stretch));
    free_tree(stretch);

    Node *long_lived = make_tree(max_depth);

    for (int depth = min_depth; depth <= max_depth; depth += 2) {
        long long iterations = 1LL << (max_depth - depth + min_depth);
        long long total = 0;
        for (long long i = 0; i < iterations; i++) {
            Node *tree = make_tree(depth);
            total += check_tree(tree);
            free_tree(tree);
        }
        printf("%lld\t trees of depth %d\t check: %lld\n", iterations, depth, total);
    }

    printf("long lived tree of depth %d\t check: %lld\n", max_depth, check_tree(long_lived));
    free_tree(long_lived);
    return 0;
}
