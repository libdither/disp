#include <stdio.h>
#include <stdlib.h>

int main(int argc, char **argv) {
    int n = (argc > 1) ? atoi(argv[1]) : 7;
    if (n < 1) {
        return 1;
    }

    int *perm = malloc((size_t)n * sizeof(int));
    int *perm1 = malloc((size_t)n * sizeof(int));
    int *count = malloc((size_t)n * sizeof(int));
    if (!perm || !perm1 || !count) {
        free(perm);
        free(perm1);
        free(count);
        return 1;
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

        for (int i = 0; i < n; i++) {
            perm[i] = perm1[i];
        }

        int flips = 0;
        int k;
        while ((k = perm[0]) != 0) {
            int k2 = (k + 1) >> 1;
            for (int i = 0; i < k2; i++) {
                int tmp = perm[i];
                perm[i] = perm[k - i];
                perm[k - i] = tmp;
            }
            flips++;
        }

        if (flips > max_flips) {
            max_flips = flips;
        }
        checksum += (long long)sign * flips;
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
            count[r]--;
            if (count[r] > 0) {
                break;
            }
            r++;
        }
        if (done) {
            break;
        }
    }

    printf("%lld\nPfannkuchen(%d) = %d\n", checksum, n, max_flips);

    free(perm);
    free(perm1);
    free(count);
    return 0;
}
