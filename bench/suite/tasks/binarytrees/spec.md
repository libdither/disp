# Task: `binarytrees`

## Contract
- **Arguments**: `argv[1]` = integer $N \ge 0$ (default `10` if omitted).
- **Stdin**: none.
- **Algorithm**: exact CLBG binary-trees structure:
  - `min_depth = 4`, `max_depth = max(min_depth + 2, N)`, `stretch_depth = max_depth + 1`.
  - Build a perfect binary tree of depth `stretch_depth`, count its nodes via recursive traversal (`check`), free/drop it, and print:
    `stretch tree of depth <stretch_depth>\t check: <c>`
  - Allocate a `long_lived_tree` of depth `max_depth` and keep it alive through the depth loop.
  - For `depth` in `min_depth, min_depth + 2, ..., max_depth`:
    - `iterations = 1 << (max_depth - depth + min_depth)`
    - Build, check, and release `iterations` separate binary trees of depth `depth`, summing their `check` counts into `total`.
    - Print `<iterations>\t trees of depth <depth>\t check: <total>`
  - Check `long_lived_tree` and print:
    `long lived tree of depth <max_depth>\t check: <c>`
  - Note: fields are separated by an ASCII TAB (`\t`) followed by a space before `trees` / `check:`, matching exact CLBG formatting:
    - `stretch tree of depth 11\t check: 4095\n`
    - `1024\t trees of depth 4\t check: 31744\n`
    - `long lived tree of depth 10\t check: 2047\n`

## Track Rules
- `strict-algo`: MUST actually allocate/construct binary tree nodes in memory (recursive node struct or flat node pool) and traverse them recursively—**closed-form `(1 << (d + 1)) - 1` shortcuts are strictly forbidden**. Single-threaded, no `unsafe`, no external allocator libraries (like APR).
- `idiomatic-safe`: idiomatic safe tree allocation & traversal in the target language, single-threaded, no C-FFI.
- `jit_harness` (optional): if env `BENCH_ITERS=M` is set (`M > 0`), run `M` iterations printing `ITER_NS <ns>` to stderr and normal stdout once at the end.
