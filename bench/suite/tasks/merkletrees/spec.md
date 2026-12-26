# Task: `merkletrees` (D3 Real-World Binary Merkle Tree Build & Verify)

## CLI & Output
- Argument: non-negative integer `D` (tree depth, default `10` if omitted).
- Stdout: `<root_hash_hex16> <verified_nodes>\n` (lowercase 16-char zero-padded 64-bit hex + integer node count `2^(D+1) - 1`).

## Algorithm (`strict-algo`)
All arithmetic is wrapping 64-bit unsigned (`u64`):
- `mix64(x)`:
  - `x = (x ^ (x >> 30)) * 0xBF58476D1CE4E5B9`
  - `x = (x ^ (x >> 27)) * 0x94D049BB133111EB`
  - `return x ^ (x >> 31)`
- `node_hash(lh, rh)`:
  - `rot = (rh << 17) | (rh >> 47)`
  - `return mix64(lh ^ rot ^ 0xD1B54A32D192ED03)`
- `build(depth, idx)`:
  - If `depth == 0`: materialize a leaf node with `hash = mix64(idx ^ 0x9E3779B97F4A7C15)`.
  - Else: recursively materialize `left = build(depth - 1, idx << 1)` and `right = build(depth - 1, (idx << 1) | 1)`, and materialize internal node with `hash = node_hash(left.hash, right.hash)` referencing `left` and `right`.
- `verify(node)`:
  - Perform a separate traversal over the materialized tree: for every leaf return `1`; for every internal node verify `node.hash == node_hash(left.hash, right.hash)` and both subtrees verified (`> 0`), returning `1 + lc + rc` (or `0` on mismatch).
- Must materialize the full tree before verifying (do not fuse build and verify into a hash-only recursion without storing tree nodes).
- Single-threaded, no external libraries.
