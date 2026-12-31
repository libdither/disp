#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#define LEAF_SALT 0x9E3779B97F4A7C15ULL
#define NODE_SALT 0xD1B54A32D192ED03ULL

typedef struct Node {
    uint64_t hash;
    struct Node *left;
    struct Node *right;
} Node;

typedef struct {
    Node *pool;
    size_t next;
} Arena;

static inline uint64_t mix64(uint64_t x) {
    x = (x ^ (x >> 30)) * 0xBF58476D1CE4E5B9ULL;
    x = (x ^ (x >> 27)) * 0x94D049BB133111EBULL;
    return x ^ (x >> 31);
}

static inline uint64_t node_hash(uint64_t lh, uint64_t rh) {
    uint64_t rot = (rh << 17) | (rh >> 47);
    return mix64(lh ^ rot ^ NODE_SALT);
}

static Node *build_tree(Arena *arena, int depth, uint64_t idx) {
    Node *n = &arena->pool[arena->next++];
    if (depth == 0) {
        n->hash = mix64(idx ^ LEAF_SALT);
        n->left = NULL;
        n->right = NULL;
        return n;
    }
    Node *left = build_tree(arena, depth - 1, idx << 1);
    Node *right = build_tree(arena, depth - 1, (idx << 1) | 1ULL);
    n->hash = node_hash(left->hash, right->hash);
    n->left = left;
    n->right = right;
    return n;
}

static uint64_t verify_tree(const Node *node) {
    if (!node->left || !node->right) {
        return 1ULL;
    }
    uint64_t lc = verify_tree(node->left);
    uint64_t rc = verify_tree(node->right);
    if (lc == 0ULL || rc == 0ULL || node->hash != node_hash(node->left->hash, node->right->hash)) {
        return 0ULL;
    }
    return 1ULL + lc + rc;
}

int main(int argc, char **argv) {
    int depth = 10;
    if (argc > 1 && argv[1][0] != '\0') {
        char *end = NULL;
        long parsed = strtol(argv[1], &end, 10);
        if (end != argv[1]) {
            if (parsed < 0 || parsed > 62) {
                return 1;
            }
            depth = (int)parsed;
        }
    }
    if (depth < 0 || (size_t)(depth + 1) >= sizeof(size_t) * 8) {
        return 1;
    }

    size_t total_nodes = ((size_t)1 << (unsigned)(depth + 1)) - 1;
    if (total_nodes > SIZE_MAX / sizeof(Node)) {
        return 1;
    }
    Arena arena;
    arena.pool = (Node *)malloc(total_nodes * sizeof(Node));
    arena.next = 0;
    if (!arena.pool) {
        return 1;
    }

    Node *root = build_tree(&arena, depth, 0ULL);
    uint64_t verified = verify_tree(root);

    printf("%016" PRIx64 " %" PRIu64 "\n", root->hash, verified);

    free(arena.pool);
    return 0;
}
