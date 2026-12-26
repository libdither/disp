# Task: `nbody`

## Contract
- **Arguments**: `argv[1]` = integer $N \ge 0$ time steps (default `1000` if omitted).
- **Stdin**: none.
- **Stdout**: two lines formatted to 9 decimal places (`%.9f`):
  1. Initial total energy of the 5-body solar system (Sun, Jupiter, Saturn, Uranus, Neptune) after offsetting the Sun's initial momentum.
  2. Final total energy after $N$ symplectic Euler steps with `dt = 0.01`.
- **Exact constants** (CLBG solar system):
  - `PI = 3.141592653589793`
  - `SOLAR_MASS = 4 * PI * PI`
  - `DAYS_PER_YEAR = 365.24`
  - Bodies: Sun `(0,0,0, 0,0,0, SOLAR_MASS)`, Jupiter, Saturn, Uranus, Neptune (exact constants in `oracle.py` and `bench/clbg/nbody.disp`).
- **Math**: strict IEEE-754 f64 (`-ffp-contract=off` in C/C++ so every compiler produces byte-identical output!).

## Track Rules
- `strict-algo`: single-threaded, scalar IEEE-754 f64, no SIMD intrinsics, no `unsafe`, no FMA contraction.
- `idiomatic-safe`: idiomatic safe single-threaded code, no C-FFI, strict IEEE-754 parity.
- `jit_harness` (optional): if env `BENCH_ITERS=M` is set (`M > 0`), run `M` iterations printing `ITER_NS <ns>` to stderr and normal stdout once at the end.
