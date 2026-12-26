# Task: `mandelbrot`

## Contract
- **Arguments**: `argv[1]` = integer $N \ge 1$ (default `200` if omitted).
- **Stdin**: none.
- **Stdout**: binary PBM (`P4`) image:
  - Header: `P4\n<N> <N>\n` (ASCII).
  - Body: $N$ rows, each row packed MSB-first into $\lceil N / 8 \rceil$ bytes (bit `1` if pixel did not escape within 50 iterations, `0` if it escaped; trailing unused low bits in the last byte of a row are `0` when $N \bmod 8 \neq 0$).
- **Exact IEEE-754 double math** (no FMA contraction so every language produces identical bytes):
  - `inv_n = 2.0 / float(N)`
  - For row `y` in `0..N-1`: `ci = float(y) * inv_n - 1.0`
  - For col `x` in `0..N-1`: `cr = float(x) * inv_n - 1.5`
  - Start `zr = 0.0, zi = 0.0` (equivalently after iteration 1: `zr = cr, zi = ci` for 49 remaining iterations):
    - Loop 50 times:
      - `tr = zr * zr`, `ti = zi * zi`
      - If `tr + ti > 4.0`, escaped (bit = 0)
      - `zi = (zr + zr) * zi + ci`
      - `zr = tr - ti + cr`
    - After final update, check `zr * zr + zi * zi <= 4.0` (equivalently check `tr + ti <= 4.0` starting from `(cr, ci)` for 50 checks—both yield exact CLBG `games.json` SHA-256).

## Track Rules
- `strict-algo`: single-threaded, scalar IEEE-754 f64 (no explicit SIMD intrinsics, no `unsafe`, no FMA contraction).
- `idiomatic-safe`: idiomatic safe single-threaded code, no C-FFI, strict IEEE-754 f64 parity.
- `jit_harness` (optional): if env `BENCH_ITERS=M` is set (`M > 0`), run `M` iterations printing `ITER_NS <ns>` to stderr and normal stdout once at the end.
