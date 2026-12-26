# Task: `pidigits` (CLBG Pi Digits Spigot)

## CLI & Output
- Argument: positive integer `N` (default `30` if omitted).
- Stdout: first `N` decimal digits of $\pi$, 10 digits per line followed by `\t:<cumulative_count>\n`; if `N` is not a multiple of 10, right-pad the last line's digits with ASCII spaces to width 10 before `\t:<N>\n`.

## Algorithm (`strict-algo`)
- Gibbons unbounded spigot algorithm using pure-language arbitrary-precision arithmetic over base-$2^{32}$ unsigned limbs (or language-native BigInt where built into stdlib, NEVER `libgmp` C-FFI in `strict-algo`!).
- Maintain signed accumulator `acc` (init 0), positive denominator `den` (init 1), positive numerator `num` (init 1), `k = 0`:
  - `next_term`: `k += 1`, `k2 = 2*k + 1`, `acc += 2*num`, `acc *= k2`, `den *= k2`, `num *= k`.
  - If `acc < num`, continue.
  - Extract `d3 = floor((3*num + acc) / den)` and `d4 = floor((4*num + acc) / den)`.
  - If `d3 != d4`, continue.
  - Emit digit `d3`, then `elim_digit`: `acc -= den * d3`, `acc *= 10`, `num *= 10`.
- Single-threaded, no external C-FFI libraries.
