#define _POSIX_C_SOURCE 200809L
#include <cuda_runtime.h>
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

#define LEAF_SALT 0x9E3779B97F4A7C15ULL
#define NODE_SALT 0xD1B54A32D192ED03ULL
#define CUDA_CHECK(call) do { \
    cudaError_t _e = (call); \
    if (_e != cudaSuccess) { \
        fprintf(stderr, "CUDA error %s:%d: %s\n", __FILE__, __LINE__, cudaGetErrorString(_e)); \
        return 1; \
    } \
} while (0)

typedef struct Node {
    uint64_t hash;
    struct Node *left;
    struct Node *right;
} Node;

__device__ __forceinline__ uint64_t mix64(uint64_t x) {
    x = (x ^ (x >> 30)) * 0xBF58476D1CE4E5B9ULL;
    x = (x ^ (x >> 27)) * 0x94D049BB133111EBULL;
    return x ^ (x >> 31);
}

__device__ __forceinline__ uint64_t node_hash(uint64_t lh, uint64_t rh) {
    uint64_t rot = (rh << 17) | (rh >> 47);
    return mix64(lh ^ rot ^ NODE_SALT);
}

__global__ void build_leaves_kernel(Node *nodes, size_t leaf_start, size_t count) {
    size_t i = (size_t)blockIdx.x * (size_t)blockDim.x + (size_t)threadIdx.x;
    if (i >= count) return;
    Node *nd = &nodes[leaf_start + i];
    nd->hash = mix64((uint64_t)i ^ LEAF_SALT);
    nd->left = NULL;
    nd->right = NULL;
}

__global__ void build_level_kernel(Node *nodes, size_t level_start, size_t count) {
    size_t i = (size_t)blockIdx.x * (size_t)blockDim.x + (size_t)threadIdx.x;
    if (i >= count) return;
    size_t idx = level_start + i; // 1-based heap index
    Node *left = &nodes[idx << 1];
    Node *right = &nodes[(idx << 1) | 1u];
    Node *nd = &nodes[idx];
    nd->hash = node_hash(left->hash, right->hash);
    nd->left = left;
    nd->right = right;
}

__global__ void verify_all_kernel(const Node *nodes, size_t total_nodes, unsigned long long *verified, unsigned int *bad) {
    size_t i = (size_t)blockIdx.x * (size_t)blockDim.x + (size_t)threadIdx.x;
    if (i >= total_nodes) return;
    const Node *nd = &nodes[i + 1u];
    int ok = 1;
    if (nd->left || nd->right) {
        if (!nd->left || !nd->right || nd->hash != node_hash(nd->left->hash, nd->right->hash)) {
            ok = 0;
        }
    }
    if (!ok) {
        atomicExch(bad, 1u);
    } else {
        atomicAdd(verified, 1ULL);
    }
}

static long long now_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (long long)ts.tv_sec * 1000000000LL + (long long)ts.tv_nsec;
}

int main(int argc, char **argv) {
    int depth = 10;
    if (argc > 1 && argv[1][0] != '\0') {
        char *end = NULL;
        long parsed = strtol(argv[1], &end, 10);
        if (end == argv[1] || *end != '\0' || parsed < 0 || parsed > 26) return 1;
        depth = (int)parsed;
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

    size_t total_nodes = ((size_t)1 << (unsigned)(depth + 1)) - 1u;
    Node *nodes = NULL;
    unsigned long long *verified = NULL;
    unsigned int *bad = NULL;
    CUDA_CHECK(cudaMallocManaged(&nodes, (total_nodes + 1u) * sizeof(Node)));
    CUDA_CHECK(cudaMallocManaged(&verified, sizeof(unsigned long long)));
    CUDA_CHECK(cudaMallocManaged(&bad, sizeof(unsigned int)));

    uint64_t root_hash = 0;
    uint64_t final_verified = 0;
    const int threads = 256;

    for (int it = 0; it < iters; it++) {
        long long t0 = now_ns();
        size_t leaf_start = (size_t)1 << (unsigned)depth;
        size_t leaf_count = leaf_start;
        int blocks = (int)((leaf_count + (size_t)threads - 1u) / (size_t)threads);
        build_leaves_kernel<<<blocks, threads>>>(nodes, leaf_start, leaf_count);
        CUDA_CHECK(cudaGetLastError());

        for (int lvl = depth - 1; lvl >= 0; lvl--) {
            size_t lvl_start = (size_t)1 << (unsigned)lvl;
            int lb = (int)((lvl_start + (size_t)threads - 1u) / (size_t)threads);
            build_level_kernel<<<lb, threads>>>(nodes, lvl_start, lvl_start);
            CUDA_CHECK(cudaGetLastError());
        }

        // Separate verification pass over the fully materialized tree.
        CUDA_CHECK(cudaDeviceSynchronize());
        *verified = 0ULL;
        *bad = 0u;
        int vb = (int)((total_nodes + (size_t)threads - 1u) / (size_t)threads);
        verify_all_kernel<<<vb, threads>>>(nodes, total_nodes, verified, bad);
        CUDA_CHECK(cudaGetLastError());
        CUDA_CHECK(cudaDeviceSynchronize());

        long long dt = now_ns() - t0;
        if (emit_iters) fprintf(stderr, "ITER_NS %lld\n", dt > 0 ? dt : 1LL);
        root_hash = nodes[1].hash;
        final_verified = (*bad == 0u) ? (uint64_t)(*verified) : 0ULL;
    }

    printf("%016" PRIx64 " %" PRIu64 "\n", root_hash, final_verified);
    CUDA_CHECK(cudaFree(nodes));
    CUDA_CHECK(cudaFree(verified));
    CUDA_CHECK(cudaFree(bad));
    return 0;
}
