# Task: `spectralnorm` (CLBG Spectral Norm)

## CLI & Output
- Argument: positive integer `N` (default `100` if omitted).
- Stdout: single line formatted to 9 decimal places (`%.9f\n`).

## Algorithm (`strict-algo`)
1. Define infinite matrix entry $A(i, j) = \frac{1}{(i + j)(i + j + 1) / 2 + i + 1}$ in IEEE-754 `f64` (zero-based indices $0 \le i, j < N$).
2. Initialize `u[0..N-1] = 1.0`, `v[0..N-1] = 0.0`.
3. Repeat 10 times: `v = A^T (A u)` then `u = A^T (A v)`.
4. Compute `vBv = sum_i u[i]*v[i]`, `vv = sum_i v[i]*v[i]`, and print `sqrt(vBv / vv)` to 9 decimal digits.
5. Single-threaded, no SIMD intrinsics, no FMA contraction (`-ffp-contract=off`).
