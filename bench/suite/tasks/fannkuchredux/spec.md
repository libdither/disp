# Task: `fannkuchredux`

## Contract
- **Arguments**: `argv[1]` = integer $N \ge 1$ (default `7` if omitted).
- **Stdin**: none.
- **Stdout**: two lines:
  ```text
  <checksum>
  Pfannkuchen(<N>) = <max_flips>
  ```
- **Algorithm**: iterate over all $N!$ permutations of $\{0, \dots, N-1\}$ in exact CLBG fannkuch-redux order (using `perm1` and `count` prefix-rotation schedule):
  - For each permutation, repeatedly reverse the prefix `perm[0..k]` where `k = perm[0]` until `perm[0] == 0`, counting the number of flips `flips`.
  - Track `max_flips = max(max_flips, flips)`.
  - Maintain signed `checksum`: add `flips` on even permutation indices (0, 2, 4, ...) and subtract `flips` on odd permutation indices (1, 3, 5, ...).
- **Edge cases**: for $N = 1$, output `0\nPfannkuchen(1) = 0\n`; for $N = 2$, output `-1\nPfannkuchen(2) = 1\n`.

## Track Rules
- `strict-algo`: single-threaded, no SIMD intrinsics, no `unsafe`, no lookup tables; execute the prefix-flip loop on every permutation.
- `idiomatic-safe`: idiomatic safe code in the target language, single-threaded, no C-FFI.
- `jit_harness` (optional for JITs): if env `BENCH_ITERS=M` is set (and `M > 0`), run the core computation `M` times and emit `ITER_NS <ns>` lines to stderr for each iteration, writing normal stdout once on the final iteration.
