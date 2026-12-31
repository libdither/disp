# Strongly connected components and shortest paths

The positive integer argument `N` defaults to 2000 vertices. Print `<scc_count> <max_scc> <reachable> <dist_sum_hex>\n` with decimal counts and a zero-padded, lowercase 16-digit sum.

## Graph stream

Number vertices from 0 through N−1. Start a 64-bit unsigned xorshift generator at `0x123456789abcdef0`. Each draw applies these three updates in order, discarding bits above bit 63 after each update.

1. XOR the state with itself shifted left by 13.
2. XOR the result with itself shifted right logically by 7.
3. XOR the result with itself shifted left by 17 and return the new state.

For each of 3N edges take three consecutive draws x, y, z. Add a directed edge from `x % N` to `y % N` with weight `1 + z % 1000`. Keep parallel edges and self-loops.

## Strict algorithm

Run Tarjan's algorithm over the entire graph. Count all strongly connected components, including isolated vertices, and find the size of the largest. Run Dijkstra's algorithm with a binary min-heap from vertex 0 on the same graph. Count finite distances, including the source at distance zero, and sum them modulo 2^64. Traversal order and heap tie-breaking do not affect the output.
