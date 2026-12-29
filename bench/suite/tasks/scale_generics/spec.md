# Task: `scale_generics` (Parametric Generics / Monomorphization Compile-Stress)

Measures **generic/parametric instantiation compile throughput, compiler peak RSS,
binary bloat per instantiation, scaling exponent `O(N^alpha)`, and incremental edit latency**
(`unchanged`, `leaf`, `shared`, `bad`) while **defeating dead-code elimination** via a
cross-language verified 64-bit checksum.

## Mathematical Specification (Exact 64-bit Unsigned Wrapping Arithmetic)

Let `M64 = 0xFFFFFFFFFFFFFFFF` (all `+`, `*`, `^`, `|`, `<<`, `>>` are unsigned 64-bit wrapping).

1. **Tag types** `Tag_0 .. Tag_{N-1}` partitioned contiguously across `M` modules (`mod_0 .. mod_{M-1}`):
   - Each `Tag_i` is a distinct nominal tag type implementing a `Salt` trait / interface / typeclass / module signature / macro-instantiated descriptor returning:
     - `extra = 1` if (`edit == "leaf"` and `i == N - 1`) else `0`
     - `salt_i = ((i * 0x9e3779b97f4a7c15 + 0xbf58476d1ce4e5b9 + extra) & M64)`
2. **Shared generic/parametric function** `step<T: Salt>(acc: u64) -> u64` (lives in module `mod_0`):
   - Normal (`edit != "shared"`): `c = 0x94d049bb133111eb`
   - Shared-edit (`edit == "shared"`): `c = 0x2545f4914f6cdd1d`
   - Formula:
     ```text
     s = T.salt()
     a = (acc ^ (acc >> 13)) + s + c
     b = (a ^ (a << 7)) * (s | 1)
     return b ^ (b >> 17)
     ```
   - Languages without first-class monomorphized generics use their closest native parametric instantiation mechanism (e.g., C macro/template instantiation + `_Generic` per `Tag_i`, OCaml functor instantiation `Step(Tag_i)`, Go generic `Step[Tag_i]`, Lean 4 `@[specialize]` typeclass `Salt`, Disp parametric functor/record specialization, Node class specialization).
3. **Entry point `main`**:
   - Parse `seed = uint64(argv[1])` if `argv[1]` is provided, else `1`.
   - Start `acc = seed`.
   - For `i` in `0 .. N - 1`: `acc = step<Tag_i>(acc) ^ ((acc << 1) + i)` (unsigned 64-bit wrapping).
   - Print `acc` as **16 lowercase hex digits** followed by `\n`.
4. **Emitter CLI** (`langs/<lang>/stress_generics_emitter.py`, wired via `[stress_emitters] scale_generics = "stress_generics_emitter.py"` in `lang.toml`):
   ```text
   python stress_generics_emitter.py --funcs N --modules M --out-dir DIR [--edit none|leaf|shared|bad]
   ```
   - Emits source files into `DIR` and prints a JSON manifest to stdout:
     `{"entry": "<path>", "sources": ["<path>", ...], "funcs": N, "modules": M, "loc": <int>}`.
   - When `--edit bad` is requested, emits a guaranteed generic/type/constraint compile error in the last module.
   - For `--edit leaf` / `--edit shared` on an existing `DIR`, ONLY overwrite modified files so incremental caches of untouched modules remain valid.
