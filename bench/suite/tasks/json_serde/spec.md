# Task: `json_serde` (D3 Real-World JSON Parse, AST Walk & Canonical Roundtrip)

## CLI & Output
- Argument: positive integer `N` (number of item records, default `50` if omitted).
- Stdout: `<byte_len> <node_count> <int_sum> <fnv1a_hex16>\n` (lowercase 16-char zero-padded 64-bit FNV-1a hash of the re-serialized bytes).

## Algorithm (`strict-algo`)
1. **Generate** the exact compact ASCII JSON byte string `S`:
   - `{"items":[<item_0>,...,<item_{N-1}>],"count":<N>}`
   - Each `<item_i>` (`0 <= i < N`) is:
     - `active`: `true` if `i % 2 == 0` else `false`
     - `opt`: `null` if `i % 5 == 0` else `(i * 17 + 3) % 1000`
     - `score`: `(i * 37 + 11) % 10000`
     - `{"id":<i>,"active":<active>,"name":"item_<i>","tags":[<i%7>,<(i+1)%7>,<(i+2)%7>],"meta":{"score":<score>,"opt":<opt>}}`
2. **Parse** `S` into an in-memory AST (`Null | Bool | Int | Str | Arr | Obj`, preserving object key insertion order) using a **hand-written recursive-descent JSON parser** (zero external JSON libraries; do NOT call built-in `JSON.parse` / `JSON.stringify` in `strict-algo`).
3. **Walk** the AST recursively:
   - `node_count`: `1` per leaf (`Null`, `Bool`, `Int`, `Str`); `1 + sum(children)` for `Arr`; `1 + sum(values)` for `Obj`.
   - `int_sum`: sum of all `Int` values in the AST (64-bit unsigned).
4. **Serialize** the AST back to compact canonical JSON bytes `S2` (no whitespace, preserving key order).
5. **Verify** `S2 == S` byte-for-byte (exit non-zero on mismatch).
6. Compute 64-bit FNV-1a (`offset = 0xCBF29CE484222325`, `prime = 1099511628211`) over `S2`, and print `<len(S2)> <node_count> <int_sum> <hash_hex16>\n`.
- Single-threaded, no external libraries.
