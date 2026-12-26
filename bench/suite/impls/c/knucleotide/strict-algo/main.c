#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define EMPTY_KEY UINT64_MAX
#define IO_BUF_CAP 65536

typedef struct {
    uint64_t key;
    uint64_t val;
} Slot;

typedef struct {
    Slot *slots;
    size_t cap;
    size_t size;
} HashTable;

static inline uint64_t hash_u64(uint64_t x) {
    x ^= x >> 33;
    x *= 0xff51afd7ed558ccdULL;
    x ^= x >> 33;
    return x;
}

static int ht_init(HashTable *ht, size_t initial_cap) {
    ht->slots = (Slot *)malloc(initial_cap * sizeof(Slot));
    if (!ht->slots) {
        return 0;
    }
    for (size_t i = 0; i < initial_cap; i++) {
        ht->slots[i].key = EMPTY_KEY;
        ht->slots[i].val = 0;
    }
    ht->cap = initial_cap;
    ht->size = 0;
    return 1;
}

static void ht_free(HashTable *ht) {
    free(ht->slots);
    ht->slots = NULL;
    ht->cap = 0;
    ht->size = 0;
}

static int ht_grow(HashTable *ht) {
    size_t new_cap = ht->cap * 2;
    Slot *ns = (Slot *)malloc(new_cap * sizeof(Slot));
    if (!ns) {
        return 0;
    }
    for (size_t i = 0; i < new_cap; i++) {
        ns[i].key = EMPTY_KEY;
        ns[i].val = 0;
    }
    size_t mask = new_cap - 1;
    for (size_t i = 0; i < ht->cap; i++) {
        uint64_t k = ht->slots[i].key;
        if (k != EMPTY_KEY) {
            size_t idx = (size_t)hash_u64(k) & mask;
            while (ns[idx].key != EMPTY_KEY) {
                idx = (idx + 1) & mask;
            }
            ns[idx].key = k;
            ns[idx].val = ht->slots[i].val;
        }
    }
    free(ht->slots);
    ht->slots = ns;
    ht->cap = new_cap;
    return 1;
}

static int ht_inc(HashTable *ht, uint64_t key) {
    if (ht->size * 2 >= ht->cap) {
        if (!ht_grow(ht)) {
            return 0;
        }
    }
    size_t mask = ht->cap - 1;
    size_t idx = (size_t)hash_u64(key) & mask;
    for (;;) {
        uint64_t k = ht->slots[idx].key;
        if (k == key) {
            ht->slots[idx].val++;
            return 1;
        }
        if (k == EMPTY_KEY) {
            ht->slots[idx].key = key;
            ht->slots[idx].val = 1;
            ht->size++;
            return 1;
        }
        idx = (idx + 1) & mask;
    }
}

static uint64_t ht_get(const HashTable *ht, uint64_t key) {
    size_t mask = ht->cap - 1;
    size_t idx = (size_t)hash_u64(key) & mask;
    for (;;) {
        uint64_t k = ht->slots[idx].key;
        if (k == key) {
            return ht->slots[idx].val;
        }
        if (k == EMPTY_KEY) {
            return 0;
        }
        idx = (idx + 1) & mask;
    }
}

typedef struct {
    int code;
    uint64_t count;
} FreqEntry;

static int cmp_freq(const void *a, const void *b) {
    const FreqEntry *ea = (const FreqEntry *)a;
    const FreqEntry *eb = (const FreqEntry *)b;
    if (ea->count != eb->count) {
        return (ea->count < eb->count) ? 1 : -1;
    }
    return (ea->code < eb->code) ? -1 : (ea->code > eb->code ? 1 : 0);
}

static void print_pct(uint64_t cnt, uint64_t total) {
    uint64_t val = (UINT64_C(200000) * cnt + total) / (UINT64_C(2) * total);
    printf("%" PRIu64 ".%03" PRIu64 "\n", val / UINT64_C(1000), val % UINT64_C(1000));
}

static uint64_t encode_query(const char *q) {
    uint64_t key = 0;
    for (size_t i = 0; q[i] != '\0'; i++) {
        uint64_t code = 0;
        switch (q[i]) {
            case 'A': case 'a': code = 0; break;
            case 'C': case 'c': code = 1; break;
            case 'G': case 'g': code = 2; break;
            case 'T': case 't': code = 3; break;
            default: break;
        }
        key = (key << 2) | code;
    }
    return key;
}

static uint64_t count_kmer(const uint8_t *seq, size_t n, int k, uint64_t qkey, int *ok) {
    if (n < (size_t)k) {
        return 0;
    }
    size_t init_cap = 1024;
    if (k == 3) init_cap = 256;
    else if (k == 4) init_cap = 1024;
    else if (k == 6) init_cap = 8192;
    else init_cap = 65536;

    HashTable ht;
    if (!ht_init(&ht, init_cap)) {
        *ok = 0;
        return 0;
    }

    uint64_t mask = (1ULL << (2 * k)) - 1ULL;
    uint64_t key = 0;
    for (int i = 0; i < k; i++) {
        key = (key << 2) | (uint64_t)seq[i];
    }
    if (!ht_inc(&ht, key)) {
        ht_free(&ht);
        *ok = 0;
        return 0;
    }
    for (size_t i = (size_t)k; i < n; i++) {
        key = ((key << 2) | (uint64_t)seq[i]) & mask;
        if (!ht_inc(&ht, key)) {
            ht_free(&ht);
            *ok = 0;
            return 0;
        }
    }

    uint64_t ans = ht_get(&ht, qkey);
    ht_free(&ht);
    return ans;
}

int main(void) {
    int8_t enc[256];
    for (int i = 0; i < 256; i++) {
        enc[i] = -1;
    }
    enc['A'] = enc['a'] = 0;
    enc['C'] = enc['c'] = 1;
    enc['G'] = enc['g'] = 2;
    enc['T'] = enc['t'] = 3;

    char *in_buf = (char *)malloc(IO_BUF_CAP);
    if (!in_buf) {
        return 1;
    }

    size_t seq_cap = 65536;
    size_t seq_len = 0;
    uint8_t *seq = (uint8_t *)malloc(seq_cap);
    if (!seq) {
        free(in_buf);
        return 1;
    }

    // State machine: 0=searching for ">THREE", 1=skipping rest of ">THREE" header, 2=collecting, 3=done
    int state = 0;
    int at_bol = 1;
    static const char target[] = ">THREE";
    size_t match_pos = 0;

    size_t nread;
    while (state != 3 && (nread = fread(in_buf, 1, IO_BUF_CAP, stdin)) > 0) {
        for (size_t i = 0; i < nread; i++) {
            unsigned char c = (unsigned char)in_buf[i];
            if (state == 0) {
                if (at_bol) {
                    match_pos = (c == (unsigned char)target[0]) ? 1 : 0;
                    at_bol = 0;
                } else if (match_pos > 0 && match_pos < 6) {
                    if (c == (unsigned char)target[match_pos]) {
                        match_pos++;
                        if (match_pos == 6) {
                            state = 1;
                        }
                    } else {
                        match_pos = 0;
                    }
                }
                if (c == '\n') {
                    at_bol = 1;
                    match_pos = 0;
                }
            } else if (state == 1) {
                if (c == '\n') {
                    state = 2;
                    at_bol = 1;
                }
            } else if (state == 2) {
                if (at_bol && c == '>') {
                    state = 3;
                    break;
                }
                if (c == '\n') {
                    at_bol = 1;
                } else {
                    at_bol = 0;
                    int8_t b = enc[c];
                    if (b >= 0) {
                        if (seq_len == seq_cap) {
                            seq_cap *= 2;
                            uint8_t *ns = (uint8_t *)realloc(seq, seq_cap);
                            if (!ns) {
                                free(seq);
                                free(in_buf);
                                return 1;
                            }
                            seq = ns;
                        }
                        seq[seq_len++] = (uint8_t)b;
                    }
                }
            }
        }
    }
    free(in_buf);

    static const char bases[4] = {'A', 'C', 'G', 'T'};

    uint64_t c1[4] = {0, 0, 0, 0};
    for (size_t i = 0; i < seq_len; i++) {
        c1[seq[i]]++;
    }
    FreqEntry e1[4];
    for (int i = 0; i < 4; i++) {
        e1[i].code = i;
        e1[i].count = c1[i];
    }
    qsort(e1, 4, sizeof(FreqEntry), cmp_freq);
    uint64_t denom1 = (seq_len > 0) ? (uint64_t)seq_len : 1ULL;
    for (int i = 0; i < 4; i++) {
        printf("%c ", bases[e1[i].code]);
        print_pct(e1[i].count, denom1);
    }
    putchar('\n');

    uint64_t c2[16];
    memset(c2, 0, sizeof(c2));
    for (size_t i = 0; i + 1 < seq_len; i++) {
        c2[(seq[i] << 2) | seq[i + 1]]++;
    }
    FreqEntry e2[16];
    for (int i = 0; i < 16; i++) {
        e2[i].code = i;
        e2[i].count = c2[i];
    }
    qsort(e2, 16, sizeof(FreqEntry), cmp_freq);
    uint64_t denom2 = (seq_len > 1) ? (uint64_t)(seq_len - 1) : 1ULL;
    for (int i = 0; i < 16; i++) {
        printf("%c%c ", bases[e2[i].code >> 2], bases[e2[i].code & 3]);
        print_pct(e2[i].count, denom2);
    }
    putchar('\n');

    static const char *queries[5] = {
        "GGT",
        "GGTA",
        "GGTATT",
        "GGTATTTTAATT",
        "GGTATTTTAATTTATAGT",
    };

    int ok = 1;
    for (int qi = 0; qi < 5; qi++) {
        int k = (int)strlen(queries[qi]);
        uint64_t qkey = encode_query(queries[qi]);
        uint64_t cnt = count_kmer(seq, seq_len, k, qkey, &ok);
        if (!ok) {
            free(seq);
            return 1;
        }
        printf("%" PRIu64 "\t%s\n", cnt, queries[qi]);
    }

    free(seq);
    return 0;
}
