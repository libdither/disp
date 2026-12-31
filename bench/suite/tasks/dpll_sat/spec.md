# Deterministic 3-SAT

The positive integer argument `N` defaults to 20. Print `<sat_count> <unsat_count> <assignment_fnv1a_hex>\n` with decimal counts and a zero-padded, lowercase 16-digit hash.

## Formula stream

Generate N independent formulas of 130 clauses on variables 0 through 29. Start the 64-bit unsigned state at `0x123456789abcdef0` once and carry it across formulas. Each candidate literal advances the state to `6364136223846793005 * state + 1442695040888963407` modulo 2^64.

Use variable `(state >> 33) % 30`. Bit 32 of the state is 1 for a positive literal and 0 for a negated one. Discard a candidate if its variable already occurs in the current clause, consuming the draw. Finish each clause after three distinct variables.

## Strict algorithm

Use DPLL. Propagate unit clauses to a fixed point. A clause with no true or unassigned literal forces a conflict. On a decision, pick the lowest unassigned variable and try false before true. Backtrack chronologically. Continue until every variable has a value, even when all clauses are already satisfied.

Count each satisfiable formula once. Feed the first complete model into one running 64-bit FNV-1a hash in variable order, as 30 bytes with values 0 or 1. Unsatisfiable formulas add no bytes. Start at `0xcbf29ce484222325` and replace the hash with `(hash XOR byte) * 1099511628211` modulo 2^64 for each byte.
