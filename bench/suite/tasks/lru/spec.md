# Task: `lru` (D3 Real-World Bounded O(1) LRU Cache)

## CLI & Output
- Argument: positive integer `N` (number of cache operations, default `2000` if omitted).
- Stdout: `<hits> <misses> <evictions> <final_size> <checksum_hex16>\n` (lowercase 16-char zero-padded 64-bit hex).

## Algorithm (`strict-algo`)
- Fixed capacity `CAP = 256`, key space `0..511`.
- Must use an O(1) lookup table (direct/hash map) + doubly-linked recency list (array-backed or pointer-backed).
- Initial state: `state = 0x123456789ABCDEF0`, `checksum = 0xCBF29CE484222325` (FNV-1a 64-bit offset basis), `FNV_PRIME = 1099511628211`, `hits = misses = evictions = 0`.
- For `step = 0 .. N-1` (all wrapping 64-bit unsigned arithmetic):
  1. `state = state * 6364136223846793005 + 1442695040888963407`
  2. `op = (state >> 32) % 10`, `key = (state >> 16) & 511`
  3. If `op < 6` (`get(key)`):
     - On hit: move entry to MRU head, `hits += 1`, `checksum = (checksum ^ val) * FNV_PRIME`.
     - On miss: `misses += 1`, `checksum = (checksum ^ (key + 1)) * FNV_PRIME`.
  4. Else (`put(key, val)` with `val = ((state >> 8) ^ step) & 0xFFFFFFFF`):
     - If present: update value and move to MRU head.
     - Else: if `size == 256`, evict LRU tail (`evictions += 1`); insert `(key, val)` at MRU head.
- After `N` steps, traverse the cache from MRU head to LRU tail: for each `(k, v)`, `checksum = (checksum ^ ((k << 32) | v)) * FNV_PRIME`.
- Single-threaded, no external libraries.
