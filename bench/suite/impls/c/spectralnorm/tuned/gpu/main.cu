#define _POSIX_C_SOURCE 200809L
#include <cuda_runtime.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

#define CUDA_CHECK(call) do { \
    cudaError_t _e = (call); \
    if (_e != cudaSuccess) { \
        fprintf(stderr, "CUDA error %s:%d: %s\n", __FILE__, __LINE__, cudaGetErrorString(_e)); \
        return 1; \
    } \
} while (0)

__device__ __forceinline__ double eval_a(int i, int j) {
    uint64_t s = (uint64_t)(i + j);
    uint64_t denom = (s * (s + 1ULL)) / 2ULL + (uint64_t)i + 1ULL;
    return 1.0 / (double)denom;
}

__global__ void mul_av_kernel(int n, const double *v, double *out) {
    int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i >= n) return;
    double sum = 0.0;
    for (int j = 0; j < n; j++) sum += eval_a(i, j) * v[j];
    out[i] = sum;
}

__global__ void mul_atv_kernel(int n, const double *v, double *out) {
    int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i >= n) return;
    double sum = 0.0;
    for (int j = 0; j < n; j++) sum += eval_a(j, i) * v[j];
    out[i] = sum;
}

static long long now_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (long long)ts.tv_sec * 1000000000LL + (long long)ts.tv_nsec;
}

int main(int argc, char **argv) {
    int n = 100;
    if (argc > 1 && argv[1][0] != '\0') {
        char *end = NULL;
        long parsed = strtol(argv[1], &end, 10);
        if (end == argv[1] || *end != '\0' || parsed < 1 || parsed > 1000000) return 1;
        n = (int)parsed;
    }

    int iters = 1;
    int emit_iters = 0;
    const char *env = getenv("BENCH_ITERS");
    if (env && env[0] != '\0') {
        char *end = NULL;
        long parsed = strtol(env, &end, 10);
        if (end != env && *end == '\0' && parsed > 0) {
            iters = (int)parsed;
            emit_iters = 1;
        }
    }

    double *u = NULL, *v = NULL, *tmp = NULL;
    CUDA_CHECK(cudaMallocManaged(&u, (size_t)n * sizeof(double)));
    CUDA_CHECK(cudaMallocManaged(&v, (size_t)n * sizeof(double)));
    CUDA_CHECK(cudaMallocManaged(&tmp, (size_t)n * sizeof(double)));

    const int threads = 256;
    int blocks = (n + threads - 1) / threads;
    double ans = 0.0;

    for (int it = 0; it < iters; it++) {
        long long t0 = now_ns();
        for (int i = 0; i < n; i++) {
            u[i] = 1.0;
            v[i] = 0.0;
        }
        for (int step = 0; step < 10; step++) {
            mul_av_kernel<<<blocks, threads>>>(n, u, tmp);
            mul_atv_kernel<<<blocks, threads>>>(n, tmp, v);
            mul_av_kernel<<<blocks, threads>>>(n, v, tmp);
            mul_atv_kernel<<<blocks, threads>>>(n, tmp, u);
        }
        CUDA_CHECK(cudaGetLastError());
        CUDA_CHECK(cudaDeviceSynchronize());
        double vBv = 0.0, vv = 0.0;
        for (int i = 0; i < n; i++) {
            vBv += u[i] * v[i];
            vv += v[i] * v[i];
        }
        ans = sqrt(vBv / vv);
        long long dt = now_ns() - t0;
        if (emit_iters) fprintf(stderr, "ITER_NS %lld\n", dt > 0 ? dt : 1LL);
    }

    printf("%.9f\n", ans);
    CUDA_CHECK(cudaFree(u));
    CUDA_CHECK(cudaFree(v));
    CUDA_CHECK(cudaFree(tmp));
    return 0;
}
