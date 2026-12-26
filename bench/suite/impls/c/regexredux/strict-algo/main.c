#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define IO_BUF_CAP 65536

typedef struct {
    unsigned char *data;
    size_t len;
    size_t cap;
} ByteBuf;

static int buf_reserve(ByteBuf *b, size_t need) {
    if (need <= b->cap) {
        return 1;
    }
    size_t new_cap = (b->cap == 0) ? 65536 : b->cap;
    while (new_cap < need) {
        new_cap *= 2;
    }
    unsigned char *p = (unsigned char *)realloc(b->data, new_cap);
    if (!p) {
        return 0;
    }
    b->data = p;
    b->cap = new_cap;
    return 1;
}

static int read_all_stdin(ByteBuf *out) {
    unsigned char chunk[IO_BUF_CAP];
    size_t n;
    while ((n = fread(chunk, 1, sizeof(chunk), stdin)) > 0) {
        if (!buf_reserve(out, out->len + n)) {
            return 0;
        }
        memcpy(out->data + out->len, chunk, n);
        out->len += n;
    }
    return 1;
}

static inline void record_match(size_t idx, int pat, size_t *counts, size_t *last_end) {
    size_t start = idx - 7;
    if (start >= last_end[pat]) {
        counts[pat]++;
        last_end[pat] = idx + 1;
    }
}

static void count_variants(const unsigned char *seq, size_t len, size_t counts[9]) {
    uint8_t base_id[256];
    memset(base_id, 0, sizeof(base_id));
    base_id['a'] = base_id['A'] = 1;
    base_id['c'] = base_id['C'] = 2;
    base_id['g'] = base_id['G'] = 3;
    base_id['t'] = base_id['T'] = 4;

    const uint32_t win_mask = (1u << 24) - 1u;
    const uint32_t lo12_mask = (1u << 12) - 1u;
    const uint32_t fwd_stem =
        (1u << 21) | (3u << 18) | (3u << 15) | (3u << 12) |
        (4u << 9)  | (1u << 6)  | (1u << 3)  | 1u;
    const uint32_t rev_stem =
        (4u << 21) | (4u << 18) | (4u << 15) | (1u << 12) |
        (2u << 9)  | (2u << 6)  | (2u << 3)  | 4u;

    const uint32_t m_p0 = win_mask & ~(7u << 21);
    const uint32_t m_p1 = win_mask & ~(7u << 18);
    const uint32_t m_p2 = win_mask & ~(7u << 15);
    const uint32_t m_p3 = win_mask & ~(7u << 12);
    const uint32_t m_p4 = win_mask & ~(7u << 9);
    const uint32_t m_p5 = win_mask & ~(7u << 6);
    const uint32_t m_p6 = win_mask & ~(7u << 3);
    const uint32_t m_p7 = win_mask & ~7u;

    size_t last_end[9];
    for (int p = 0; p < 9; p++) {
        counts[p] = 0;
        last_end[p] = 0;
    }

    uint32_t win = 0;
    size_t ok = 0;

    for (size_t i = 0; i < len; i++) {
        uint32_t bid = base_id[seq[i]];
        if (bid == 0) {
            win = 0;
            ok = 0;
            continue;
        }
        win = ((win << 3) | bid) & win_mask;
        ok++;
        if (ok < 8) {
            continue;
        }

        uint32_t df = win ^ fwd_stem;
        if ((df & lo12_mask) == 0 || (df >> 12) == 0) {
            if (df == 0) record_match(i, 0, counts, last_end);
            else if ((df & m_p0) == 0) record_match(i, 1, counts, last_end);
            else if ((df & m_p1) == 0) record_match(i, 2, counts, last_end);
            else if ((df & m_p2) == 0) record_match(i, 3, counts, last_end);
            else if ((df & m_p3) == 0) record_match(i, 4, counts, last_end);
            else if ((df & m_p4) == 0) record_match(i, 5, counts, last_end);
            else if ((df & m_p5) == 0) record_match(i, 6, counts, last_end);
            else if ((df & m_p6) == 0) record_match(i, 7, counts, last_end);
            else if ((df & m_p7) == 0) record_match(i, 8, counts, last_end);
        }

        uint32_t dr = win ^ rev_stem;
        if ((dr & lo12_mask) == 0 || (dr >> 12) == 0) {
            if (dr == 0) record_match(i, 0, counts, last_end);
            else if ((dr & m_p7) == 0) record_match(i, 1, counts, last_end);
            else if ((dr & m_p6) == 0) record_match(i, 2, counts, last_end);
            else if ((dr & m_p5) == 0) record_match(i, 3, counts, last_end);
            else if ((dr & m_p4) == 0) record_match(i, 4, counts, last_end);
            else if ((dr & m_p3) == 0) record_match(i, 5, counts, last_end);
            else if ((dr & m_p2) == 0) record_match(i, 6, counts, last_end);
            else if ((dr & m_p1) == 0) record_match(i, 7, counts, last_end);
            else if ((dr & m_p0) == 0) record_match(i, 8, counts, last_end);
        }
    }
}

static size_t pass1_sub(const unsigned char *in, size_t n, unsigned char *out) {
    size_t j = 0;
    for (size_t i = 0; i < n; ) {
        if (in[i] == 't' && i + 4 <= n && in[i + 1] == 'H' && in[i + 2] == 'a' &&
            (in[i + 3] == 'N' || in[i + 3] == 't')) {
            out[j++] = '<';
            out[j++] = '4';
            out[j++] = '>';
            i += 4;
        } else {
            out[j++] = in[i++];
        }
    }
    return j;
}

static size_t pass2_sub(const unsigned char *in, size_t n, unsigned char *out) {
    size_t j = 0;
    for (size_t i = 0; i < n; ) {
        unsigned char c0 = in[i];
        int hit = 0;
        if (i + 3 <= n) {
            if (c0 == 'a' && in[i + 1] == 'N' && in[i + 2] == 'D') hit = 1;
            else if (c0 == 'c' && in[i + 1] == 'a' && in[i + 2] == 'N') hit = 1;
            else if (c0 == 'H' && in[i + 1] == 'a' && (in[i + 2] == 'D' || in[i + 2] == 'S')) hit = 1;
            else if (c0 == 'W' && in[i + 1] == 'a' && in[i + 2] == 'S') hit = 1;
        }
        if (hit) {
            out[j++] = '<';
            out[j++] = '3';
            out[j++] = '>';
            i += 3;
        } else {
            out[j++] = c0;
            i++;
        }
    }
    return j;
}

static size_t pass3_sub(const unsigned char *in, size_t n, unsigned char *out) {
    size_t j = 0;
    for (size_t i = 0; i < n; ) {
        unsigned char c0 = in[i];
        int hit = 0;
        if (i + 2 <= n) {
            if (c0 == 'a' && (in[i + 1] == 'N' || in[i + 1] == 'S' || in[i + 1] == 't')) hit = 1;
            else if (c0 == 'B' && in[i + 1] == 'Y') hit = 1;
        }
        if (hit) {
            out[j++] = '<';
            out[j++] = '2';
            out[j++] = '>';
            i += 2;
        } else {
            out[j++] = c0;
            i++;
        }
    }
    return j;
}

static size_t pass4_sub(const unsigned char *in, size_t n, unsigned char *out) {
    size_t j = 0;
    int no_gt = 0;
    for (size_t i = 0; i < n; ) {
        if (!no_gt && in[i] == '<') {
            const unsigned char *gt = (const unsigned char *)memchr(in + i + 1, '>', n - i - 1);
            if (gt) {
                out[j++] = '|';
                i = (size_t)(gt - in) + 1;
                continue;
            }
            no_gt = 1;
        }
        out[j++] = in[i++];
    }
    return j;
}

static size_t pass5_sub(const unsigned char *in, size_t n, unsigned char *out) {
    size_t j = 0;
    for (size_t i = 0; i < n; ) {
        if (in[i] == '|' && i + 1 < n && in[i + 1] != '|') {
            const unsigned char *bar = (const unsigned char *)memchr(in + i + 2, '|', n - i - 2);
            if (bar) {
                out[j++] = '-';
                i = (size_t)(bar - in) + 1;
                continue;
            }
            memcpy(out + j, in + i, n - i);
            j += (n - i);
            break;
        }
        out[j++] = in[i++];
    }
    return j;
}

int main(void) {
    ByteBuf raw = {NULL, 0, 0};
    if (!read_all_stdin(&raw)) {
        free(raw.data);
        return 1;
    }

    size_t ilen = raw.len;
    size_t cap = ilen * 2 + 16;
    unsigned char *buf_a = (unsigned char *)malloc(cap);
    unsigned char *buf_b = (unsigned char *)malloc(cap);
    if (!buf_a || !buf_b) {
        free(raw.data);
        free(buf_a);
        free(buf_b);
        return 1;
    }

    size_t clen = 0;
    for (size_t i = 0; i < ilen; ) {
        if (raw.data[i] == '>') {
            size_t k = i + 1;
            while (k < ilen && raw.data[k] != '\n') {
                k++;
            }
            if (k < ilen) {
                i = k + 1;
                continue;
            }
        }
        if (raw.data[i] == '\n') {
            i++;
            continue;
        }
        buf_a[clen++] = raw.data[i++];
    }
    free(raw.data);

    size_t counts[9];
    count_variants(buf_a, clen, counts);

    static const char *patterns[9] = {
        "agggtaaa|tttaccct",
        "[cgt]gggtaaa|tttaccc[acg]",
        "a[act]ggtaaa|tttacc[agt]t",
        "ag[act]gtaaa|tttac[agt]ct",
        "agg[act]taaa|ttta[agt]cct",
        "aggg[acg]aaa|ttt[cgt]ccct",
        "agggt[cgt]aa|tt[acg]accct",
        "agggta[cgt]a|t[acg]taccct",
        "agggtaa[cgt]|[acg]ttaccct",
    };

    size_t l1 = pass1_sub(buf_a, clen, buf_b);
    size_t l2 = pass2_sub(buf_b, l1, buf_a);
    size_t l3 = pass3_sub(buf_a, l2, buf_b);
    size_t l4 = pass4_sub(buf_b, l3, buf_a);
    size_t flen = pass5_sub(buf_a, l4, buf_b);

    for (int p = 0; p < 9; p++) {
        printf("%s %zu\n", patterns[p], counts[p]);
    }
    printf("\n%zu\n%zu\n%zu\n", ilen, clen, flen);

    free(buf_a);
    free(buf_b);
    return 0;
}
