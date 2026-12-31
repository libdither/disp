#include <stdio.h>
#include <stdlib.h>

int main(int argc, char **argv) {
    int n = 200;
    if (argc > 1 && argv[1][0] != '\0') {
        char *end = NULL;
        long parsed = strtol(argv[1], &end, 10);
        if (end != argv[1]) {
            if (parsed < 1 || parsed > 2147483647L) {
                return 1;
            }
            n = (int)parsed;
        }
    }
    if (n < 1) {
        return 1;
    }

    size_t row_bytes = ((size_t)n / 8) + (((size_t)n % 8) != 0 ? 1 : 0);
    unsigned char *row = malloc(row_bytes);
    if (!row) {
        return 1;
    }

    printf("P4\n%d %d\n", n, n);
    double inv_n = 2.0 / (double)n;

    for (int y = 0; y < n; y++) {
        double ci = (double)y * inv_n - 1.0;
        unsigned char byte_acc = 0;
        int bit_num = 0;
        size_t out_idx = 0;

        for (int x = 0; x < n; x++) {
            double cr = (double)x * inv_n - 1.5;
            double zr = 0.0;
            double zi = 0.0;
            int inside = 1;

            for (int iter = 0; iter < 50; iter++) {
                double tr = zr * zr;
                double ti = zi * zi;
                if (tr + ti > 4.0) {
                    inside = 0;
                    break;
                }
                zi = (zr + zr) * zi + ci;
                zr = tr - ti + cr;
            }
            if (inside && (zr * zr + zi * zi > 4.0)) {
                inside = 0;
            }

            byte_acc = (unsigned char)((byte_acc << 1) | (unsigned char)inside);
            bit_num++;
            if (bit_num == 8) {
                row[out_idx++] = byte_acc;
                byte_acc = 0;
                bit_num = 0;
            }
        }

        if (bit_num != 0) {
            row[out_idx++] = (unsigned char)(byte_acc << (8 - bit_num));
        }
        if (fwrite(row, 1, row_bytes, stdout) != row_bytes) {
            free(row);
            return 1;
        }
    }

    free(row);
    return 0;
}
