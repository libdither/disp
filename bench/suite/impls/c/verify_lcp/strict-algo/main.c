#include <errno.h>
#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void sort_by(int n, int *order, int *out, int *rank, int shift, int *counts, int classes) {
    memset(counts, 0, (classes+1)*sizeof(*counts));
    for (int i = 0; i < n; ++i) ++counts[rank[order[i]+shift]];
    for (int i = 1; i <= classes; ++i) counts[i] += counts[i-1];
    for (int i = n-1; i >= 0; --i) out[--counts[rank[order[i]+shift]]] = order[i];
}

int main(int argc, char **argv) {
    int n = 256;
    if (argc > 1) {
        errno = 0;
        char *end = NULL;
        long long parsed = strtoll(argv[1], &end, 10);
        if (errno != 0 || end == argv[1] || *end != '\0' || parsed < 1 || parsed > (INT_MAX - 5) / 2) return 1;
        n = (int)parsed;
    }
    int *text = calloc(2*n+1, sizeof(int)), *rank = calloc(2*n+1, sizeof(int));
    int *next = calloc(2*n+1, sizeof(int)), *counts = calloc(n+5, sizeof(int));
    int *sa = calloc(n, sizeof(int)), *tmp = calloc(n, sizeof(int)), *lcp = calloc(n, sizeof(int));
    if (!text || !rank || !next || !counts || !sa || !tmp || !lcp) return 1;
    uint32_t state = 42;
    for (int i = 0; i < n; ++i) {
        state = 1664525u * state + 1013904223u;
        text[i] = rank[i] = 1 + (state >> 30);
        sa[i] = i;
    }
    int classes = 4;
    for (int span = 1; ; span *= 2) {
        sort_by(n, sa, tmp, rank, span, counts, classes);
        sort_by(n, tmp, sa, rank, 0, counts, classes);
        classes = 0;
        for (int r = 0; r < n; ++r) {
            int i = sa[r], j = r ? sa[r-1] : i;
            if (!r || rank[i] != rank[j] || rank[i+span] != rank[j+span]) ++classes;
            next[i] = classes;
        }
        int *swap = rank;
        rank = next;
        next = swap;
        if (classes == n) break;
    }
    for (int i = 0, k = 0; i < n; ++i) {
        int r = rank[i]-1;
        if (!r) { k = 0; continue; }
        int j = sa[r-1];
        while (text[i+k] == text[j+k]) ++k;
        lcp[r] = k;
        if (k) --k;
    }

    long long hash = 0, total = 0;
    int longest = 0;
    for (int r = 0; r < n; ++r) {
        int i = sa[r], k = lcp[r];
        if (rank[i] != r+1 || (!r && k)) return 2;
        if (r) {
            int j = sa[r-1];
            if (text[j] > text[i] || (text[j] == text[i] && rank[j+1] >= rank[i+1])) return 2;
            if (j+k > n || i+k > n || text[j+k] >= text[i+k]) return 2;
        }
        hash = (hash*257 + i+1) % 1000000007;
        total += k;
        if (k > longest) longest = k;
    }
    printf("%lld %lld %d\n", hash, total, longest);
    free(text);
    free(rank);
    free(next);
    free(counts);
    free(sa);
    free(tmp);
    free(lcp);
    return 0;
}
