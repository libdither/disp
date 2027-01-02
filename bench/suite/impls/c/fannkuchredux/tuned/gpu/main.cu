#define _POSIX_C_SOURCE 200809L
#include <cuda_runtime.h>
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

#define GPU_THREADS 16384
#define CUDA_CHECK(call) do { \
    cudaError_t _e = (call); \
    if (_e != cudaSuccess) { \
        fprintf(stderr, "CUDA error %s:%d: %s\n", __FILE__, __LINE__, cudaGetErrorString(_e)); \
        return 1; \
    } \
} while (0)

__device__ __forceinline__ uint64_t rot_left1(uint64_t p, int r) {
    int bits = (r + 1) * 4;
    uint64_t m = (bits == 64) ? ~0ULL : ((1ULL << bits) - 1ULL);
    uint64_t low = p & m;
    return (p & ~m) | (low >> 4) | ((low & 15ULL) << (r * 4));
}

__global__ void fannkuch_kernel(int n, uint64_t total, int nthreads, int64_t *out_chk, int32_t *out_mx) {
    int tid = blockIdx.x * blockDim.x + threadIdx.x;
    if (tid >= nthreads) return;
    uint64_t base = total / (uint64_t)nthreads;
    uint64_t rem = total % (uint64_t)nthreads;
    uint64_t start = (uint64_t)tid * base + ((uint64_t)tid < rem ? (uint64_t)tid : rem);
    uint64_t len = base + ((uint64_t)tid < rem ? 1ULL : 0ULL);
    if (len == 0) {
        out_chk[tid] = 0;
        out_mx[tid] = 0;
        return;
    }

    uint64_t fact[17];
    fact[0] = 1ULL;
    for (int i = 1; i <= n; i++) fact[i] = fact[i - 1] * (uint64_t)i;

    uint64_t p = 0xFEDCBA9876543210ULL;
    uint64_t cnt = 0ULL;
    uint64_t idx = start;
    for (int i = n - 1; i > 0; i--) {
        uint64_t d = idx / fact[i];
        idx %= fact[i];
        cnt |= (d << (i * 4));
        for (uint64_t s = 0; s < d; s++) p = rot_left1(p, i);
    }

    int64_t chk = 0;
    int32_t mx = 0;
    for (uint64_t step = 0; step < len; step++) {
        uint32_t k = (uint32_t)(p & 15ULL);
        if (k > 0) {
            uint64_t q = p;
            int32_t fl = 0;
            while (k > 0) {
                int l = 0, r = (int)k;
                while (l < r) {
                    uint64_t a = (q >> (l * 4)) & 15ULL;
                    uint64_t b = (q >> (r * 4)) & 15ULL;
                    q ^= ((a ^ b) << (l * 4)) | ((a ^ b) << (r * 4));
                    l++;
                    r--;
                }
                fl++;
                k = (uint32_t)(q & 15ULL);
            }
            chk += (((start + step) & 1ULL) == 0ULL) ? (int64_t)fl : -(int64_t)fl;
            if (fl > mx) mx = fl;
        }
        if (step + 1 < len) {
            for (int r = 1; r < n; r++) {
                p = rot_left1(p, r);
                uint32_t c = (uint32_t)((cnt >> (r * 4)) & 15ULL) + 1u;
                if (c <= (uint32_t)r) {
                    cnt = (cnt & ~(15ULL << (r * 4))) | ((uint64_t)c << (r * 4));
                    break;
                }
                cnt &= ~(15ULL << (r * 4));
            }
        }
    }
    out_chk[tid] = chk;
    out_mx[tid] = mx;
}

static long long now_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (long long)ts.tv_sec * 1000000000LL + (long long)ts.tv_nsec;
}

int main(int argc, char **argv) {
    int n = 7;
    if (argc > 1 && argv[1][0] != '\0') {
        char *end = NULL;
        long parsed = strtol(argv[1], &end, 10);
        if (end == argv[1] || *end != '\0' || parsed < 1 || parsed > 16) return 1;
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

    if (n <= 1) {
        for (int it = 0; it < iters; it++) {
            long long t0 = now_ns();
            long long dt = now_ns() - t0;
            if (emit_iters) fprintf(stderr, "ITER_NS %lld\n", dt > 0 ? dt : 1LL);
        }
        printf("0\nPfannkuchen(%d) = 0\n", n);
        return 0;
    }

    uint64_t total = 1ULL;
    for (int i = 2; i <= n; i++) total *= (uint64_t)i;

    int64_t *chk = NULL;
    int32_t *mx = NULL;
    CUDA_CHECK(cudaMallocManaged(&chk, (size_t)GPU_THREADS * sizeof(int64_t)));
    CUDA_CHECK(cudaMallocManaged(&mx, (size_t)GPU_THREADS * sizeof(int32_t)));

    int64_t final_chk = 0;
    int32_t final_mx = 0;
    for (int it = 0; it < iters; it++) {
        long long t0 = now_ns();
        fannkuch_kernel<<<GPU_THREADS / 256, 256>>>(n, total, GPU_THREADS, chk, mx);
        CUDA_CHECK(cudaGetLastError());
        CUDA_CHECK(cudaDeviceSynchronize());
        int64_t sum = 0;
        int32_t best = 0;
        for (int i = 0; i < GPU_THREADS; i++) {
            sum += chk[i];
            if (mx[i] > best) best = mx[i];
        }
        long long dt = now_ns() - t0;
        if (emit_iters) fprintf(stderr, "ITER_NS %lld\n", dt > 0 ? dt : 1LL);
        final_chk = sum;
        final_mx = best;
    }

    printf("%" PRId64 "\nPfannkuchen(%d) = %" PRId32 "\n", final_chk, n, final_mx);
    CUDA_CHECK(cudaFree(chk));
    CUDA_CHECK(cudaFree(mx));
    return 0;
}
