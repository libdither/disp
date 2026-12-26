#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#define CAP 256
#define KEY_SPACE 512
#define KEY_MASK 511u
#define FNV_OFFSET 0xCBF29CE484222325ULL
#define FNV_PRIME 1099511628211ULL
#define LCG_A 6364136223846793005ULL
#define LCG_C 1442695040888963407ULL

typedef struct {
    uint32_t key;
    uint32_t val;
    int prev;
    int next;
} Entry;

typedef struct {
    Entry entries[CAP];
    int slot_by_key[KEY_SPACE];
    int head;
    int tail;
    int size;
} LruCache;

static void lru_init(LruCache *c) {
    for (int i = 0; i < KEY_SPACE; i++) {
        c->slot_by_key[i] = -1;
    }
    c->head = -1;
    c->tail = -1;
    c->size = 0;
}

static inline void lru_push_head(LruCache *c, int idx) {
    c->entries[idx].prev = -1;
    c->entries[idx].next = c->head;
    if (c->head != -1) {
        c->entries[c->head].prev = idx;
    } else {
        c->tail = idx;
    }
    c->head = idx;
}

static inline void lru_move_to_head(LruCache *c, int idx) {
    if (idx == c->head) {
        return;
    }
    int p = c->entries[idx].prev;
    int nx = c->entries[idx].next;
    if (p != -1) {
        c->entries[p].next = nx;
    }
    if (nx != -1) {
        c->entries[nx].prev = p;
    } else {
        c->tail = p;
    }
    lru_push_head(c, idx);
}

int main(int argc, char **argv) {
    long long n_arg = (argc > 1) ? atoll(argv[1]) : 2000LL;
    if (n_arg < 0) {
        return 1;
    }
    uint64_t n = (uint64_t)n_arg;

    LruCache *cache = (LruCache *)malloc(sizeof(LruCache));
    if (!cache) {
        return 1;
    }
    lru_init(cache);

    uint64_t state = 0x123456789ABCDEF0ULL;
    uint64_t checksum = FNV_OFFSET;
    uint64_t hits = 0;
    uint64_t misses = 0;
    uint64_t evictions = 0;

    for (uint64_t step = 0; step < n; step++) {
        state = state * LCG_A + LCG_C;
        uint64_t op = (state >> 32) % 10ULL;
        uint32_t key = (uint32_t)((state >> 16) & (uint64_t)KEY_MASK);

        if (op < 6ULL) {
            int idx = cache->slot_by_key[key];
            if (idx != -1) {
                lru_move_to_head(cache, idx);
                hits++;
                checksum = (checksum ^ (uint64_t)cache->entries[idx].val) * FNV_PRIME;
            } else {
                misses++;
                checksum = (checksum ^ (uint64_t)(key + 1u)) * FNV_PRIME;
            }
        } else {
            uint32_t val = (uint32_t)(((state >> 8) ^ step) & 0xFFFFFFFFULL);
            int idx = cache->slot_by_key[key];
            if (idx != -1) {
                cache->entries[idx].val = val;
                lru_move_to_head(cache, idx);
            } else {
                int slot;
                if (cache->size < CAP) {
                    slot = cache->size++;
                } else {
                    slot = cache->tail;
                    cache->slot_by_key[cache->entries[slot].key] = -1;
                    evictions++;
                    int p = cache->entries[slot].prev;
                    cache->tail = p;
                    if (p != -1) {
                        cache->entries[p].next = -1;
                    } else {
                        cache->head = -1;
                    }
                }
                cache->entries[slot].key = key;
                cache->entries[slot].val = val;
                lru_push_head(cache, slot);
                cache->slot_by_key[key] = slot;
            }
        }
    }

    for (int cur = cache->head; cur != -1; cur = cache->entries[cur].next) {
        uint64_t mixed = ((uint64_t)cache->entries[cur].key << 32) |
                         (uint64_t)cache->entries[cur].val;
        checksum = (checksum ^ mixed) * FNV_PRIME;
    }

    printf("%" PRIu64 " %" PRIu64 " %" PRIu64 " %d %016" PRIx64 "\n",
           hits, misses, evictions, cache->size, checksum);

    free(cache);
    return 0;
}
