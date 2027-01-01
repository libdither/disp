#include <errno.h>
#include <inttypes.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>

// Preferred edit displaces the stay at the end of the determining path.
static int redirect(int *owner, int root, int *plan) {
    int prev = root, count = 0;
    while (owner[root] != root) {
        int parent = owner[root];
        owner[root] = prev;
        plan[count++] = parent;
        prev = root;
        root = parent;
    }
    owner[root] = prev;
    return count;
}

int main(int argc, char **argv) {
    int n = 50;
    if (argc > 1) {
        errno = 0;
        char *end = NULL;
        long long parsed = strtoll(argv[1], &end, 10);
        if (errno != 0 || end == argv[1] || *end != '\0' || parsed < 1 || parsed > (INT_MAX - 2) / 3) return 1;
        n = (int)parsed;
    }
    int scale = 3*n+1, offset = scale+1;
    int64_t *value = calloc(offset+1, sizeof(*value));
    int *owner = calloc(offset+1, sizeof(*owner));
    int *plan = calloc(n, sizeof(*plan));
    if (!value || !owner || !plan) return 1;
    for (int i = 0; i <= offset; ++i) owner[i] = i;
    value[scale] = 10;
    value[offset] = 1000;
    for (int i = 0; i < n; ++i) {
        owner[i] = i+1;
        int src = n+i+1;
        value[src] = i+1;
        owner[src+n] = src;
        value[src+n] = value[src]*10 + 1000;
    }

    int64_t checksum = 0;
    int edits[] = {0, 2*n, 3*n, scale, offset};
    int targets[] = {0, 17, 1050, 5, 2000};
    for (int e = 0; e < 5; ++e) {
        int edit = edits[e];
        int count = redirect(owner, edit, plan);
        int stay = count ? plan[count-1] : edit;
        if (edit >= scale) {
            for (int i = 2*n+1; i <= 3*n; ++i) plan[count++] = i;
        } else if (edit > n && edit <= 2*n) {
            plan[count++] = edit+n;
        }
        for (int step = 0; step < (e ? 10 : 100); ++step) {
            value[edit] = e ? targets[e] : step;
            for (int p = 0; p < count; ++p) {
                int dst = plan[p];
                int64_t x = value[owner[dst]];
                if (dst > 2*n) x = x*value[scale] + value[offset];
                else if (dst > n) x = (x-value[offset]) / value[scale];
                value[dst] = x;
                checksum += x;
            }
        }
        redirect(owner, stay, plan);
    }
    printf("%" PRId64 " %" PRId64 " %" PRId64 " %" PRId64 "\n",
           checksum, value[n], value[2*n], value[3*n]);
    free(plan);
    free(owner);
    free(value);
    return 0;
}
