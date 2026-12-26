#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

static inline double eval_a(int i, int j) {
    int64_t s = (int64_t)i + (int64_t)j;
    int64_t denom = (s * (s + 1)) / 2 + (int64_t)i + 1;
    return 1.0 / (double)denom;
}

static void mul_av(int n, const double *u, double *out) {
    for (int i = 0; i < n; i++) {
        double sum = 0.0;
        for (int j = 0; j < n; j++) {
            sum += eval_a(i, j) * u[j];
        }
        out[i] = sum;
    }
}

static void mul_atv(int n, const double *u, double *out) {
    for (int i = 0; i < n; i++) {
        double sum = 0.0;
        for (int j = 0; j < n; j++) {
            sum += eval_a(j, i) * u[j];
        }
        out[i] = sum;
    }
}

static void mul_atav(int n, const double *u, double *out, double *tmp) {
    mul_av(n, u, tmp);
    mul_atv(n, tmp, out);
}

int main(int argc, char **argv) {
    int n = (argc > 1) ? atoi(argv[1]) : 100;
    if (n < 1) {
        return 1;
    }

    double *u = (double *)malloc((size_t)n * sizeof(double));
    double *v = (double *)malloc((size_t)n * sizeof(double));
    double *tmp = (double *)malloc((size_t)n * sizeof(double));
    if (!u || !v || !tmp) {
        free(u);
        free(v);
        free(tmp);
        return 1;
    }

    for (int i = 0; i < n; i++) {
        u[i] = 1.0;
        v[i] = 0.0;
    }

    for (int iter = 0; iter < 10; iter++) {
        mul_atav(n, u, v, tmp);
        mul_atav(n, v, u, tmp);
    }

    double v_bv = 0.0;
    double vv = 0.0;
    for (int i = 0; i < n; i++) {
        v_bv += u[i] * v[i];
        vv += v[i] * v[i];
    }

    printf("%.9f\n", sqrt(v_bv / vv));

    free(u);
    free(v);
    free(tmp);
    return 0;
}
