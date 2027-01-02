#define _POSIX_C_SOURCE 200809L
#include <cuda_runtime.h>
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

__global__ void mandel_kernel(uint8_t *out, int n, size_t bpr, size_t total_bytes) {
    size_t idx = (size_t)blockIdx.x * (size_t)blockDim.x + (size_t)threadIdx.x;
    if (idx >= total_bytes) return;
    int y = (int)(idx / bpr);
    int x0 = (int)((idx % bpr) * 8);
    double inv_n = 2.0 / (double)n;
    double ci = (double)y * inv_n - 1.0;
    uint8_t acc = 0;
    for (int bit = 0; bit < 8; bit++) {
        int x = x0 + bit;
        int inside = 0;
        if (x < n) {
            double cr = (double)x * inv_n - 1.5;
            double zr = 0.0, zi = 0.0;
            inside = 1;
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
            if (inside && (zr * zr + zi * zi > 4.0)) inside = 0;
        }
        acc = (uint8_t)((acc << 1) | (uint8_t)inside);
    }
    out[idx] = acc;
}

static long long now_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (long long)ts.tv_sec * 1000000000LL + (long long)ts.tv_nsec;
}

int main(int argc, char **argv) {
    int n = 200;
    if (argc > 1 && argv[1][0] != '\0') {
        char *end = NULL;
        long parsed = strtol(argv[1], &end, 10);
        if (end == argv[1] || *end != '\0' || parsed < 1 || parsed > 100000) return 1;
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

    size_t bpr = ((size_t)n + 7u) / 8u;
    size_t total = (size_t)n * bpr;
    uint8_t *buf = NULL;
    CUDA_CHECK(cudaMallocManaged(&buf, total));

    int threads = 256;
    int blocks = (int)((total + (size_t)threads - 1u) / (size_t)threads);
    for (int it = 0; it < iters; it++) {
        long long t0 = now_ns();
        mandel_kernel<<<blocks, threads>>>(buf, n, bpr, total);
        CUDA_CHECK(cudaGetLastError());
        CUDA_CHECK(cudaDeviceSynchronize());
        long long dt = now_ns() - t0;
        if (emit_iters) fprintf(stderr, "ITER_NS %lld\n", dt > 0 ? dt : 1LL);
    }

    printf("P4\n%d %d\n", n, n);
    if (fwrite(buf, 1, total, stdout) != total) {
        cudaFree(buf);
        return 1;
    }
    CUDA_CHECK(cudaFree(buf));
    return 0;
}
