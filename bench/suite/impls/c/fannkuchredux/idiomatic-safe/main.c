#include <stdio.h>
#include <stdlib.h>
#include <string.h>

enum { STACK_LIMIT = 64 };

int main(int argc, char **argv) {
    int n = (argc > 1) ? atoi(argv[1]) : 7;
    if (n < 1) {
        return 1;
    }

    int perm_buf[STACK_LIMIT];
    int perm1_buf[STACK_LIMIT];
    int count_buf[STACK_LIMIT];

    int *perm = perm_buf;
    int *perm1 = perm1_buf;
    int *count = count_buf;
    int heap_alloc = 0;

    if (n > STACK_LIMIT) {
        perm = malloc((size_t)n * sizeof(int));
        perm1 = malloc((size_t)n * sizeof(int));
        count = malloc((size_t)n * sizeof(int));
        if (!perm || !perm1 || !count) {
            free(perm);
            free(perm1);
            free(count);
            return 1;
        }
        heap_alloc = 1;
    }

    for (int i = 0; i < n; i++) {
        perm1[i] = i;
    }

    int r = n;
    int max_flips = 0;
    long long checksum = 0;
    int sign = 1;

    for (;;) {
        while (r != 1) {
            count[r - 1] = r;
            r--;
        }

        int flips = 0;
        if (perm1[0] != 0) {
            memcpy(perm, perm1, (size_t)n * sizeof(int));
            int k;
            while ((k = perm[0]) != 0) {
                int lo = 0;
                int hi = k;
                while (lo < hi) {
                    int tmp = perm[lo];
                    perm[lo] = perm[hi];
                    perm[hi] = tmp;
                    lo++;
                    hi--;
                }
                flips++;
            }
            if (flips > max_flips) {
                max_flips = flips;
            }
            checksum += (long long)sign * flips;
        }
        sign = -sign;

        int done = 0;
        for (;;) {
            if (r == n) {
                done = 1;
                break;
            }
            int p0 = perm1[0];
            for (int i = 0; i < r; i++) {
                perm1[i] = perm1[i + 1];
            }
            perm1[r] = p0;
            if (--count[r] > 0) {
                break;
            }
            r++;
        }
        if (done) {
            break;
        }
    }

    printf("%lld\nPfannkuchen(%d) = %d\n", checksum, n, max_flips);

    if (heap_alloc) {
        free(perm);
        free(perm1);
        free(count);
    }
    return 0;
}
