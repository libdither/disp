/* Hash-consed trees, the .dcert reader and Merkle SHA-256, shared by both checkers. C11, libc only. */
#ifndef DISP_TREE_H
#define DISP_TREE_H
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Exit codes. Only ACCEPT means the claim was certified. */
enum { ACCEPT = 0, REJECT = 1, BAD_INPUT = 2, NO_RESOURCES = 3 };

_Noreturn static void die(int code, const char *why, const char *what) {
    fprintf(stderr, "error: %s%s%s\n", why, *what ? ": " : "", what);
    exit(code);
}

static void *grow(void *p, size_t count, size_t size) {
    if (count > SIZE_MAX / size || !(p = realloc(p, count * size))) die(NO_RESOURCES, "out of memory", "");
    return p;
}

/* A tree is an index. Equal trees have equal indices. Leaf is 1, stem(a) is {a, 0} and fork(a, b) is {a, b}. */
typedef uint32_t Tree;
typedef struct { Tree a, b; } Node;
enum { NONE = 0, LEAF = 1, MAX_NODES = 1 << 30 };

static Node *nodes;
static uint32_t node_count, node_cap, *slots, slot_mask;

static uint32_t mix(uint32_t a, uint32_t b) {
    uint64_t h = ((uint64_t)a << 32 | b) * 0x9E3779B97F4A7C15u;
    h = (h ^ h >> 32) * 0xD6E8FEB86659FD93u;
    return (uint32_t)(h >> 32);
}

static uint32_t find_slot(Tree a, Tree b) {
    uint32_t i = mix(a, b) & slot_mask;
    while (slots[i] && (nodes[slots[i]].a != a || nodes[slots[i]].b != b)) i = (i + 1) & slot_mask;
    return i;
}

static void trees_init(void) {
    node_cap = 1u << 16;
    nodes = grow(NULL, node_cap, sizeof *nodes);
    nodes[NONE] = nodes[LEAF] = (Node){0, 0};
    node_count = 2;
    slot_mask = 2 * node_cap - 1;
    slots = calloc(2 * (size_t)node_cap, sizeof *slots);
    if (!slots) die(NO_RESOURCES, "out of memory", "");
}

static Tree intern(Tree a, Tree b) {
    uint32_t i = find_slot(a, b);
    if (slots[i]) return slots[i];
    if (node_count == node_cap) {
        if (node_cap == MAX_NODES) die(NO_RESOURCES, "node limit reached", "");
        node_cap *= 2;
        nodes = grow(nodes, node_cap, sizeof *nodes);
        free(slots);
        slot_mask = (uint32_t)(2 * (uint64_t)node_cap - 1);
        slots = calloc(2 * (size_t)node_cap, sizeof *slots);
        if (!slots) die(NO_RESOURCES, "out of memory", "");
        for (Tree t = 2; t < node_count; t++) slots[find_slot(nodes[t].a, nodes[t].b)] = t;
        i = find_slot(a, b);
    }
    nodes[node_count] = (Node){a, b};
    return slots[i] = node_count++;
}

static Tree stem(Tree a) { return intern(a, 0); }
static Tree fork(Tree a, Tree b) { return intern(a, b); }
static int is_stem(Tree t) { return nodes[t].a && !nodes[t].b; }
static int is_fork(Tree t) { return nodes[t].b != 0; }

/* A file is the magic, then one little-endian word per node: tag (1 stem, 2 fork) | a << 2 | b << 33.
   Index 1 is leaf, 2 is stem(leaf), and word i defines index i + 3 from smaller indices. The last word is the root. */
static const char MAGIC[8] = {'D', 'C', 'E', 'R', 'T', '1', '\r', '\n'};

static Tree read_tree(const char *path) {
    unsigned char w[8];
    FILE *f = fopen(path, "rb");
    if (!f) die(BAD_INPUT, "cannot open", path);
    if (fread(w, 1, 8, f) != 8 || memcmp(w, MAGIC, 8)) die(BAD_INPUT, "not a dcert file", path);
    size_t count = 3, cap = 1024, got;
    Tree *ids = grow(NULL, cap, sizeof *ids);
    ids[1] = LEAF;
    ids[2] = stem(LEAF);
    while ((got = fread(w, 1, 8, f)) == 8) {
        uint64_t word = 0;
        for (int i = 7; i >= 0; i--) word = word << 8 | w[i];
        uint64_t tag = word & 3, a = word >> 2 & 0x7fffffff, b = word >> 33;
        if (!a || a >= count || b >= count || !((tag == 1 && !b) || (tag == 2 && b))) die(BAD_INPUT, "malformed node", path);
        if (count == cap) ids = grow(ids, cap *= 2, sizeof *ids);
        ids[count++] = intern(ids[a], b ? ids[b] : 0);
    }
    if (got || ferror(f) || count == 3) die(BAD_INPUT, "truncated file", path);
    fclose(f);
    Tree root = ids[count - 1];
    free(ids);
    return root;
}

static uint32_t rotr(uint32_t x, int n) { return x >> n | x << (32 - n); }

static const uint32_t SHA_K[64] = {
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2};

/* SHA-256 of a message shorter than 184 bytes, as lowercase hex. */
static void sha256(const char *msg, size_t len, char hex[65]) {
    uint32_t h[8] = {
        0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19};
    unsigned char block[192] = {0};
    size_t blocks = (len + 72) / 64;
    memcpy(block, msg, len);
    block[len] = 0x80;
    for (int i = 0; i < 4; i++) block[blocks * 64 - 1 - i] = (unsigned char)(len * 8 >> 8 * i);
    for (size_t at = 0; at < blocks; at++) {
        uint32_t w[64], s[8];
        memcpy(s, h, sizeof s);
        for (int i = 0; i < 64; i++) {
            if (i < 16) {
                const unsigned char *c = block + at * 64 + i * 4;
                w[i] = (uint32_t)c[0] << 24 | (uint32_t)c[1] << 16 | (uint32_t)c[2] << 8 | c[3];
            } else w[i] = w[i - 16] + w[i - 7] + (rotr(w[i - 15], 7) ^ rotr(w[i - 15], 18) ^ w[i - 15] >> 3)
                      + (rotr(w[i - 2], 17) ^ rotr(w[i - 2], 19) ^ w[i - 2] >> 10);
            uint32_t t1 = s[7] + (rotr(s[4], 6) ^ rotr(s[4], 11) ^ rotr(s[4], 25)) + ((s[4] & s[5]) ^ (~s[4] & s[6])) + SHA_K[i] + w[i];
            uint32_t t2 = (rotr(s[0], 2) ^ rotr(s[0], 13) ^ rotr(s[0], 22)) + ((s[0] & s[1]) ^ (s[0] & s[2]) ^ (s[1] & s[2]));
            memmove(s + 1, s, 7 * sizeof *s);
            s[0] = t1 + t2;
            s[4] += t1;
        }
        for (int i = 0; i < 8; i++) h[i] += s[i];
    }
    for (int i = 0; i < 8; i++) snprintf(hex + 8 * i, 9, "%08x", h[i]);
}

typedef char Hash[65];

/* Merkle hashes of every node so far, computed like core/export.py. Children always precede parents. */
static Hash *hash_trees(void) {
    Hash *h = grow(NULL, node_count, sizeof *h);
    h[NONE][0] = 0;
    for (Tree t = LEAF; t < node_count; t++) {
        char msg[132];
        int n = is_fork(t) ? snprintf(msg, sizeof msg, "F:%s:%s", h[nodes[t].a], h[nodes[t].b])
              : is_stem(t) ? snprintf(msg, sizeof msg, "S:%s", h[nodes[t].a]) : snprintf(msg, sizeof msg, "L");
        sha256(msg, (size_t)n, h[t]);
    }
    return h;
}

/* The tree whose hash the lock file records under `name`. `h` must cover every node. */
static Tree find_locked(const char *lock_path, const char *name, Hash *h) {
    char key[128], line[512];
    FILE *f = fopen(lock_path, "rb");
    if (!f) die(BAD_INPUT, "cannot open", lock_path);
    int n = snprintf(key, sizeof key, "\"%s\": \"", name);
    while (fgets(line, sizeof line, f)) {
        const char *at = strstr(line, key);
        for (Tree t = LEAF; at && t < node_count; t++)
            if (!strncmp(at + n, h[t], 64) && at[n + 64] == '"') { fclose(f); return t; }
    }
    die(BAD_INPUT, "the kernel file has no tree matching the lock", name);
}

/* Read every certificate, then check each one and print the hashes of the claim it makes. */
static int check_files(int count, char **paths, int (*check)(Tree)) {
    Tree *certs = grow(NULL, (size_t)count, sizeof *certs);
    for (int i = 0; i < count; i++) certs[i] = read_tree(paths[i]);
    Hash *h = hash_trees();
    int all = 1;
    for (int i = 0; i < count; i++) {
        int accepted = check(certs[i]);
        Node claim = nodes[nodes[nodes[certs[i]].b].b];
        printf("%s %s type=%s value=%s\n", accepted ? "ACCEPT" : "REJECT", paths[i], h[claim.a], h[nodes[claim.b].a]);
        all &= accepted;
    }
    free(h);
    free(certs);
    return fflush(stdout) || ferror(stdout) ? NO_RESOURCES : all ? ACCEPT : REJECT;
}
#endif
