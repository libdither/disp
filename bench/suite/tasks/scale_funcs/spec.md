# Task: `scale_funcs` (Parametric Compile-Stress Generator)

Measures **cold compiler throughput (`µs/function`, `LOC/s`), compiler peak RSS,
binary bytes per function, scaling exponent `O(N^alpha)`, and incremental edit latency**
(`unchanged`, `leaf`, `shared`, `bad`) while **defeating dead-code elimination** via a
cross-language verified 64-bit checksum!

## Mathematical Specification (Exact 64-bit Unsigned Wrapping Arithmetic)

Let `M64 = 0xFFFFFFFFFFFFFFFF` (all `+`, `*`, `^`, `<<`, `>>` are unsigned 64-bit wrapping).

1. **Shared helper** `shared_mix(x: u64, k: u64) -> u64` (lives in module `mod_0`):
   - Normal (`edit != "shared"`): `c = 0x9e3779b97f4a7c15`
   - Shared-edit (`edit == "shared"`): `c = 0xbf58476d1ce4e5b9`
   - Formula:
     ```text
     a = (x ^ (x >> 13)) + k + c
     b = (a ^ (a << 7)) + (k * 3 + 1)
     return b ^ (b >> 17)
     ```
2. **Generated functions** `fn_0 .. fn_{N-1}` split round-robin or contiguously across `M` modules (`mod_0 .. mod_{M-1}`):
   - Function `i` computes:
     - `extra = 1` if (`edit == "leaf"` and `i == N - 1`) else `0`
     - `v0 = shared_mix(x, i * 17 + 3 + extra)`
     - `v1 = (v0 ^ (v0 >> 11)) + (i * 31 + 7)`
     - If `(v1 & 1) == 0`: `v2 = (v1 + (i * 13 + 5)) ^ (v1 << 5)`
     - Else: `v2 = (v1 ^ (i * 29 + 11)) + (v1 >> 3)`
     - Return `v2 ^ (v2 >> 19)`
3. **Entry point `main`**:
   - Parse `seed = uint64(argv[1])` if `argv[1]` is provided, else `1`.
   - Start `acc = seed`.
   - For `i` in `0 .. N - 1`: `acc = fn_i(acc) ^ ((acc << 1) + i)` (unsigned 64-bit wrapping).
   - Print `acc` as **16 lowercase hex digits** followed by `\n` (e.g. `0123456789abcdef\n`).
4. **Emitter CLI** (`langs/<lang>/stress_emitter.py`):
   ```text
   python stress_emitter.py --funcs N --modules M --out-dir DIR [--edit none|leaf|shared|bad]
   ```
   - Emits source files into `DIR` and prints a JSON manifest to stdout:
     `{"entry": "<path>", "sources": ["<path>", ...], "funcs": N, "modules": M, "loc": <int>}`.
   - When `--edit bad` is requested, emits a guaranteed compile/type/syntax error in the last module.
   - Note: for `--edit leaf` / `--edit shared` on an existing `DIR`, ONLY overwrite the modified file(s) so incremental build systems (`cargo`, `zig`, `make`, `disp` module cache) preserve timestamps/caches of untouched modules!
