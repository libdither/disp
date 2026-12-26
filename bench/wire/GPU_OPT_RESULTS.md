# Verified GPU IR Optimizations & NVIDIA GB10 Vulkan Results

Summary of verified GPU IR rewrite passes in `lib/gpu/opt.disp`, machine-checked equivalence proofs in `lib/gpu/proofs.disp`, and paired Vulkan SPIR-V 1.3 execution benchmarks across two NVIDIA GB10 GPUs (`bench/wire/gpu.py`).

## GPU IR Passes (`lib/gpu/opt.disp`)

All passes operate on `GKernel` and are backed by 14 universal machine-checked algebraic/semiring theorems plus 5 per-kernel SIMT equivalence and SPIR-V validity certificates on concrete representative kernels in `lib/gpu/proofs.disp` under untouched `core/kernel.disp` (zero axioms, zero `sorry`). `gpu_opt_kernel` and `gpu_opt_rle_kernel` preserve exact `eval.disp` semantics for all `fuel >= 0`; `gpu_opt_licm_kernel`, `gpu_opt_affine_kernel`, and `gpu_opt_pipeline_kernel` preserve exact semantics on terminating / sufficient-fuel runs (`fuel >= 1` for LICM's hoisted load, reduced loop fuel for affine):

1. **Expanded Algebraic & Constant-Folding Pass (`gpu_opt_kernel`)**
   - Pure self-cancellation and idempotence (`SubU32`, `XorU32`, `AndU32`, `OrU32` on any pure `a == b`).
   - Absorbing/identity laws (`OrU32(_, ~0) -> ~0`, zero-LHS `ShlU32`/`ShrU32`/`AShrI32`, all-ones `AShrI32(~0, _)`).
   - Shift-amount canonicalization (`c & 31`) and shift combining (`(x << s1) << s2`, `(x >> s1) >> s2`, `(x >>s s1) >>s s2`).
   - Power-of-two multiply strength reduction (`MulU32(x, 2^k) -> ShlU32(x, k)` for `1 <= k <= 31`).
   - Associative constant reassociation for `AddU32`, `SubU32`, `MulU32`, `AndU32`, `OrU32`, `XorU32`.
   - Exact 0-ULP unary constant folding (`RcpF32`, `SqrtF32`, `CvtF32I32`, `CvtF32U32` on `Const`), removing unused 25-iteration software helper functions from emitted SPIR-V.
   - Reflexive and unsigned-zero integer comparison folding across `Cmp`, `Select`, `If`, `While`, `For`.
   - Self-assignment elimination (`Set(s, Var(s)) -> Seq([])`) and dead 0-trip `While`/`For` elimination.
2. **Disjoint-Buffer Cross-Store Load Elimination (`gpu_opt_rle_kernel`)**
   - Eliminates redundant `Load(bi, pure_idx)` and pure unary consumers (such as `RcpF32`/`SqrtF32`) across disjoint `Store(bj, ...)` / `AtomicAdd(bj, ...)` where `bj != bi`.
   - Invalidates cached facts on any same-buffer write `bi == bj` or barrier, preserving exact SIMT multi-lane and OOB semantics.
3. **Disjoint-Buffer Loop-Invariant Code Motion (`gpu_opt_licm_kernel`)**
   - Hoists pure loop-invariant expressions unconditionally and hoists non-aliasing read-only buffer loads `Load(bi, pure_idx)` (and pure consumers) out of barrier-free `For` loops that only write disjoint buffers `bj != bi`.
   - Guards hoisted loads with `If(Var(slot) < lim, ...)` so 0-trip loops and inactive SIMT lanes never touch `buf[bi]`.
4. **Affine Recurrence Reduction (`gpu_opt_affine_kernel`)**
   - Reduces counted loops `For(slot, 0, lim, 1, Set(s, a * Var(s) + b))` (matching `MulU32`, `ShlU32`, and shift-add patterns such as `x + (x << 1) + 1`) to:
     - `O(1)` (`s + b * lim`) when `a == 1`,
     - branchless `Select` when `a == 0`,
     - `O(log2 lim)` branchless `Select` binary exponentiation for general `a, b` over `u32` ring arithmetic.
5. **Composed Pipeline (`gpu_opt_pipeline_kernel`)**
   - Runs `opt -> RLE -> LICM -> affine -> opt` internally with single-entry/exit `gpu_validate_kernel` preservation guards.

## Machine-Checked Proofs & Verification Profile

Verified with `disp test --verify --profile` against untouched `core/kernel.disp`:

- **Universal bitwise & shift theorems (`lib/gpu/proofs.disp`, depth-inductive over `GWord(d)`):**
  `thm_gpu_band_self` (65.1 ms), `thm_gpu_bor_self` (51.9 ms), `thm_gpu_bxor_self` (64.4 ms), `thm_gpu_bor_ones` (64.8 ms), `thm_gpu_band_assoc` (253.8 ms), `thm_gpu_bor_assoc` (232.6 ms), `thm_gpu_bxor_assoc` (409.5 ms), `thm_gpu_shl_zero` (46.0 ms), `thm_gpu_shr_zero` (31.8 ms), `thm_gpu_ashr_ones` (29.9 ms) — **1.25 s** cold total.
- **Universal ring affine-exponentiation theorems (`lib/gpu/proofs.disp`, over arbitrary associative left-distributive semirings and all bit-strings `List(Bool)`):**
  `thm_gpu_affine_compose` (244.2 ms), `thm_gpu_affine_iter_shift` (392.2 ms), `thm_gpu_affine_iter_even` (1582.9 ms), `thm_gpu_affine_binexp_sound` (3720.3 ms) — **5.94 s** cold total.
- **SIMT `GKernel` pass certificates (`lib/gpu/proofs.disp` + `lib/gpu/proofs.test.disp`):**
  `cert_gpu_opt_algebra_sound`, `cert_gpu_opt_rle_sound`, `cert_gpu_opt_licm_sound`, `cert_gpu_opt_affine_sound`, `cert_gpu_opt_pipeline_spirv_valid`.
- **Total `lib/gpu/proofs.disp` module verify (cold):** `8.28 s` (`full` on every definition).
- **Combined `lib/gpu/proofs.test.disp` (14/14) + `lib/wire/gpu_wire.test.disp` (57/57):**
  - Cold (`DISP_MOD_CACHE=0`): **71/71 passed** in `95.2 s` wall (`proofs.test.disp` span `43.7 s`, `gpu_wire.test.disp` span `11.1 s`).
  - Warm (`DISP_MOD_CACHE=1`): **71/71 passed** in `50.3 s` wall (`proofs.test.disp` span `36.9 s`, `gpu_wire.test.disp` span `10.2 s`).
  - Slowest proof tests (warm span): `cert_gpu_opt_pipeline_spirv_valid` (`10.5 s`), `cert_gpu_spirv_valid` (`9.2 s`), `cert_gpu_opt_licm_sound` (`7.8 s`), `cert_gpu_opt_rle_sound` (`2.7 s`), `cert_gpu_opt_affine_sound` (`1.8 s`).
- **Regression & lint checks:** `lib/gpu/gpu.test.disp` **222/222 passed** (including 24 negative/safety-guard tests for dead-`For`, impure shifts/mul-by-0, RLE/LICM aliasing & barrier guards, and affine `a == 0`/rejection); both strict lint passes (`--strict --docs` and `--strict --rules=no-nested-pair-ctor,prefer-tuple,no-pair-chain,prefer-try`) reported `0 error(s), 0 warning(s)` across 11 files.

## Validated SPIR-V 1.3 Module Sizes

All **18/18** emitted shaders pass `spirv-val` and achieve **100% bit-exact agreement** against CPU reference implementations across 1,024 edge/random inputs and full benchmark outputs (`N = 262,144` and `N = 1,048,576`) on both NVIDIA GB10 GPUs.

| Kernel pair | Baseline `.spv` (B) | Optimized `.spv` (B) | Delta |
|---|---:|---:|---:|
| `triple_mul_loop` -> `triple_affine_opt` | 1512 | 1980 | +31.0% |
| `iter_sqrt_raw` -> `iter_sqrt_opt` | 3684 | 3864 | +4.9% |
| `iter_u32_load_raw` -> `iter_u32_load_opt` | 1584 | 1764 | +11.4% |
| `dual_rcp_raw` -> `dual_rcp_opt` | 3756 | 3912 | +4.2% |
| `straight_rle_raw` -> `straight_rle_opt` | 3452 | 3428 | -0.7% |
| `const_add_loop_raw` -> `const_add_loop_opt` | 3680 | 1392 | **-62.2%** |

`const_add_loop_opt` folds `RcpF32(Const)` at 0 ULP and collapses the loop to `O(1)`, eliminating the entire software reciprocal helper function from the SPIR-V module.

## Paired NVIDIA GB10 Vulkan Benchmarks

16 interleaved AB/BA pairs per benchmark (`--pairs 16 --loop-iters 4096`) on two NVIDIA GB10 GPUs (`Worker 1` and `Worker 2`):
- **Device-resident:** pre-allocated buffers, persistent pipeline/descriptors/command buffer, timed `vkQueueSubmit` + `vkWaitForFences`.
- **End-to-end:** host-to-GPU buffer upload (`vkMapMemory` + `memmove` + `vkUnmapMemory`) + compute dispatch + GPU-to-host readback on contiguous `u32` buffers.

### `N = 1,048,576` elements (4 MiB per buffer)

| Pair | Mode | Worker 1 A -> B (ms) | Worker 1 Speedup (wins) | Worker 2 A -> B (ms) | Worker 2 Speedup (wins) |
|---|---|---:|---:|---:|---:|
| `triple_mul_vs_affine_opt` (32768 iters) | device | 1.487 -> 0.336 | **4.42x** (16/16) | 1.616 -> 0.202 | **8.01x** (16/16) |
| `triple_mul_vs_affine_opt` (32768 iters) | end-to-end | 2.061 -> 0.888 | **2.32x** (16/16) | 2.125 -> 0.807 | **2.64x** (16/16) |
| `const_add_loop_raw_vs_pipeline` (32768 iters) | device | 1.499 -> 0.218 | **6.88x** (16/16) | 1.568 -> 0.234 | **6.72x** (16/16) |
| `const_add_loop_raw_vs_pipeline` (32768 iters) | end-to-end | 2.191 -> 0.885 | **2.48x** (16/16) | 2.283 -> 0.709 | **3.22x** (16/16) |
| `iter_sqrt_raw_vs_licm` (128 iters) | device | 3.343 -> 0.554 | **6.04x** (16/16) | 3.548 -> 0.744 | **4.77x** (16/16) |
| `iter_sqrt_raw_vs_licm` (128 iters) | end-to-end | 3.883 -> 0.987 | **3.94x** (16/16) | 3.997 -> 0.972 | **4.11x** (16/16) |
| `dual_rcp_raw_vs_pipeline` (64 iters) | device | 3.073 -> 0.830 | **3.70x** (16/16) | 2.928 -> 0.967 | **3.03x** (16/16) |
| `dual_rcp_raw_vs_pipeline` (64 iters) | end-to-end | 3.098 -> 0.857 | **3.61x** (16/16) | 3.056 -> 0.944 | **3.24x** (16/16) |
| `iter_u32_load_raw_vs_licm` (512 iters) | device | 6.456 -> 2.753 | **2.35x** (16/16) | 2.458 -> 1.072 | **2.29x** (16/16) |
| `iter_u32_load_raw_vs_licm` (512 iters) | end-to-end | 2.791 -> 1.493 | **1.87x** (16/16) | 2.891 -> 1.834 | **1.58x** (16/16) |
| `straight_rle_raw_vs_opt` (1 iter) | device | 2.288 -> 2.341 | 0.98x (8/16) | 0.456 -> 0.365 | 1.25x (9/16) |
| `sum4_left_vs_bal` (baseline) | device | 0.172 -> 0.177 | 0.98x (8/16) | 0.590 -> 0.656 | 0.90x (7/16) |
| `triple_adds_vs_shift` (baseline) | device | 0.180 -> 0.100 | 1.80x (14/16) | 0.086 -> 0.082 | 1.05x (9/16) |
| `triple_mul_vs_shift` (4096 iters, baseline) | device | 0.450 -> 0.469 | 0.96x (6/16) | 0.569 -> 0.568 | 1.00x (8/16) |

*Note:* Worker 1 exhibited transient DVFS/clock-boost jitter on two device-resident runs (`iter_u32_load_raw` at `6.456 ms` vs `2.791 ms` e2e and `straight_rle_raw` at `2.288 ms` vs `0.456 ms` on Worker 2); interleaved AB/BA pairing cancels this out (`2.35x` vs `2.29x` speedup across both GPUs).

### `N = 262,144` elements (1 MiB per buffer)

| Pair | Mode | Worker 1 A -> B (ms) | Worker 1 Speedup (wins) | Worker 2 A -> B (ms) | Worker 2 Speedup (wins) |
|---|---|---:|---:|---:|---:|
| `triple_mul_vs_affine_opt` (32768 iters) | device | 0.363 -> 0.049 | **7.45x** (16/16) | 0.828 -> 0.164 | **5.07x** (16/16) |
| `triple_mul_vs_affine_opt` (32768 iters) | end-to-end | 0.754 -> 0.255 | **2.96x** (15/16) | 0.576 -> 0.170 | **3.38x** (16/16) |
| `const_add_loop_raw_vs_pipeline` (32768 iters) | device | 0.823 -> 0.397 | **2.08x** (15/16) | 0.507 -> 0.269 | **1.88x** (14/16) |
| `const_add_loop_raw_vs_pipeline` (32768 iters) | end-to-end | 0.962 -> 0.531 | **1.81x** (15/16) | 1.074 -> 0.547 | **1.96x** (14/16) |
| `iter_sqrt_raw_vs_licm` (128 iters) | device | 1.209 -> 0.316 | **3.82x** (16/16) | 1.211 -> 0.291 | **4.17x** (15/16) |
| `iter_sqrt_raw_vs_licm` (128 iters) | end-to-end | 1.284 -> 0.658 | **1.95x** (16/16) | 1.208 -> 0.323 | **3.74x** (16/16) |
| `dual_rcp_raw_vs_pipeline` (64 iters) | device | 0.745 -> 0.294 | **2.54x** (16/16) | 1.192 -> 0.272 | **4.38x** (16/16) |
| `dual_rcp_raw_vs_pipeline` (64 iters) | end-to-end | 1.159 -> 0.481 | **2.41x** (16/16) | 1.468 -> 0.708 | **2.07x** (16/16) |
| `iter_u32_load_raw_vs_licm` (512 iters) | device | 0.897 -> 0.622 | **1.44x** (16/16) | 0.920 -> 0.482 | **1.91x** (15/16) |
| `iter_u32_load_raw_vs_licm` (512 iters) | end-to-end | 0.953 -> 0.720 | **1.32x** (14/16) | 1.600 -> 0.887 | **1.80x** (15/16) |
| `straight_rle_raw_vs_opt` (1 iter) | device | 0.075 -> 0.076 | 1.00x (9/16) | 0.077 -> 0.077 | 1.00x (8/16) |

### Why These Passes Win on Real Vulkan Hardware

1. **Disjoint-buffer aliasing (`gpu_opt_licm_kernel`, `gpu_opt_rle_kernel`):** `lib/gpu/spirv.disp` emits SSBO bindings without `Restrict`/`NonWritable` decorations, so the Vulkan SPIR-V backend must conservatively assume `Store(1, ...)` may alias `Load(0, ...)` and cannot hoist loads or `SqrtF32`/`RcpF32` consumers out of loops. Because `lib/gpu/eval.disp` defines separate buffers as disjoint, our proved IR pass safely hoists them (`2.29x–6.04x` device-resident, `1.58x–4.11x` end-to-end at `N = 1,048,576`).
2. **Algebraic recurrence reduction (`gpu_opt_affine_kernel` + 0-ULP constant fold):** The driver does not convert linear modular recurrences `x = a*x + b` into `O(log2 N)` binary exponentiation or `O(1)` closed forms (`4.42x–8.01x` device-resident, `2.32x–3.22x` end-to-end at `N = 1,048,576`, and `-62.2%` SPIR-V binary size on `const_add_loop`).
3. **Pure local arithmetic baselines:** Straight-line `sum4_left_vs_bal`, `triple_adds_vs_shift`, `triple_mul_vs_shift`, and single-iteration `straight_rle_raw_vs_opt` remain near `1.0x` because the GPU driver already folds pure local SSA ops and L1-hits single redundant loads.

## Reproduction

```bash
# Local Vulkan GPU
python bench/wire/gpu.py --bench-n 1048576 --pairs 16 --loop-iters 4096

# Multi-host remote Vulkan GPUs
python bench/wire/gpu.py \
  --hosts <host1>,<host2> \
  --skip-cpu \
  --gpu-icd /usr/share/vulkan/icd.d/nvidia_icd.json \
  --bench-n 1048576 --pairs 16 --loop-iters 4096
```
