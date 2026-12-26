#include <stdio.h>
#include <stdlib.h>

typedef struct Node {
    struct Node *left;
    struct Node *right;
} Node;

typedef struct Arena {
    Node *nodes;
    size_t used;
    size_t cap;
} Arena;

static void arena_init(Arena *a, size_t cap) {
    a->nodes = malloc(cap * sizeof(Node));
    if (!a->nodes) {
        exit(1);
    }
    a->used = 0;
    a->cap = cap;
}

static void arena_reset(Arena *a) {
    a->used = 0;
}

static void arena_free(Arena *a) {
    free(a->nodes);
    a->nodes = NULL;
    a->used = 0;
    a->cap = 0;
}

static Node *arena_alloc(Arena *a) {
    if (a->used >= a->cap) {
        exit(1);
    }
    return &a->nodes[a->used++];
}

static Node *make_tree(Arena *a, int depth) {
    Node *node = arena_alloc(a);
    if (depth == 0) {
        node->left = NULL;
        node->right = NULL;
    } else {
        node->left = make_tree(a, depth - 1);
        node->right = make_tree(a, depth - 1);
    }
    return node;
}

static long long check_tree(const Node *node) {
    if (!node->left) {
        return 1;
    }
    return 1 + check_tree(node->left) + check_tree(node->right);
}

static size_t nodes_for_depth(int depth) {
    return ((size_t)1 << (depth + 1)) - 1;
}

int main(int argc, char **argv) {
    int n = (argc > 1) ? atoi(argv[1]) : 10;
    const int min_depth = 4;
    const int max_depth = (min_depth + 2 > n) ? (min_depth + 2) : n;
    const int stretch_depth = max_depth + 1;

    Arena stretch_arena;
    arena_init(&stretch_arena, nodes_for_depth(stretch_depth));
    Node *stretch = make_tree(&stretch_arena, stretch_depth);
    printf("stretch tree of depth %d\t check: %lld\n", stretch_depth, check_tree(stretch));
    arena_free(&stretch_arena);

    Arena long_arena;
    arena_init(&long_arena, nodes_for_depth(max_depth));
    Node *long_lived = make_tree(&long_arena, max_depth);

    Arena work_arena;
    arena_init(&work_arena, nodes_for_depth(max_depth));

    for (int depth = min_depth; depth <= max_depth; depth += 2) {
        long long iterations = 1LL << (max_depth - depth + min_depth);
        long long total = 0;
        for (long long i = 0; i < iterations; i++) {
            arena_reset(&work_arena);
            Node *tree = make_tree(&work_arena, depth);
            total += check_tree(tree);
        }
        printf("%lld\t trees of depth %d\t check: %lld\n", iterations, depth, total);
    }

    printf("long lived tree of depth %d\t check: %lld\n", max_depth, check_tree(long_lived));
    arena_free(&work_arena);
    arena_free(&long_arena);
    return 0;
}
