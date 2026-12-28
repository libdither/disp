# Task: `scale_types` (Nominal Type-Graph & Proof-Leaf Compile-Stress)

Measures **nominal type-table scaling, cross-module type-chain elaboration, compiler peak RSS,
and incremental edit latency** (`unchanged`, `leaf`, `shared`, `bad`) — plus **checked proof-leaf
verification** on T4 verified languages (`disp`, `lean4`, modeled on `bench/antt/`).

## Mathematical Specification (Exact 64-bit Unsigned Wrapping Arithmetic)

Let `M64 = 0xFFFFFFFFFFFFFFFF` (all `+`, `*`, `^`, `|`, `<<`, `>>` are unsigned 64-bit wrapping).

1. **Shared record & combiner** (lives in module `mod_0`):
   - `NodeBase { a: u64, b: u64 }`
   - `combine(x: NodeBase, k: u64) -> NodeBase`:
     - Normal (`edit != "shared"`): `c = 0x9e3779b97f4a7c15`
     - Shared-edit (`edit == "shared"`): `c = 0xbf58476d1ce4e5b9`
     - Formula:
       ```text
       na = (x.a ^ (x.b >> 11)) + k + c
       nb = (x.b ^ (na << 5)) + (k * 3 + 1)
       return NodeBase { a = na ^ (na >> 17), b = nb ^ (nb >> 19) }
       ```
2. **Chained nominal wrapper types** `Rec_0 .. Rec_{N-1}` split contiguously across `M` modules (`mod_0 .. mod_{M-1}`):
   - Each `Rec_i` is a distinct nominal wrapper type holding a `NodeBase` payload.
   - `lift_0(seed: u64) -> Rec_0`:
     - `base0 = NodeBase { a = seed, b = seed ^ 0x5555555555555555 }`
     - `extra = 1` if (`edit == "leaf"` and `N == 1`) else `0`
     - `return Rec_0 { inner = combine(base0, 3 + extra) }`
   - For `i` in `1 .. N - 1`, `lift_i(prev: Rec_{i-1}) -> Rec_i`:
     - `extra = 1` if (`edit == "leaf"` and `i == N - 1`) else `0`
     - `return Rec_i { inner = combine(prev.inner, i * 17 + 3 + extra) }`
   - **T4 verified languages (`disp`, `lean4`)**: in addition to the nominal wrapper chain, each `Rec_i` module emits a checked proof leaf (no `sorry`/`axiom`) witness per type and joins them in `main`, stressing both nominal typing and proof checking.
3. **Entry point `main`**:
   - Parse `seed = uint64(argv[1])` if `argv[1]` is provided, else `1`.
   - Evaluate the full typed chain `r_0 = lift_0(seed)`, `r_1 = lift_1(r_0)`, ..., `r_{N-1} = lift_{N-1}(r_{N-2})`.
   - Accumulate checksum across all `N` nodes:
     ```text
     acc = 0
     for i in 0 .. N - 1:
         term = r_i.inner.a ^ ((r_i.inner.b << 1) + i)
         rot  = (acc << 3) | (acc >> 61)
         acc  = rot ^ term
     ```
   - Print `acc` as **16 lowercase hex digits** followed by `\n`.
4. **Emitter CLI** (`langs/<lang>/stress_types_emitter.py`, wired via `[stress_emitters] scale_types = "stress_types_emitter.py"` in `lang.toml`):
   ```text
   python stress_types_emitter.py --funcs N --modules M --out-dir DIR [--edit none|leaf|shared|bad]
   ```
   - Emits source files into `DIR` and prints a JSON manifest to stdout:
     `{"entry": "<path>", "sources": ["<path>", ...], "funcs": N, "modules": M, "loc": <int>}`.
   - When `--edit bad` is requested, emits a guaranteed nominal type mismatch (or failing proof leaf on T4) in the last module.
   - For `--edit leaf` / `--edit shared` on an existing `DIR`, ONLY overwrite modified files so incremental caches of untouched modules remain valid.
