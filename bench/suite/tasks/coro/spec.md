# Task: `coro` (D3 Real-World Coroutine / Daisy-Chained Prime Sieve)

## CLI & Output
- Argument: positive integer `N` (number of primes to emit, default `100` if omitted).
- Stdout: the first `N` prime numbers, one decimal integer per line (`2\n3\n5\n...\n`), matching Programming Language Benchmarks `coro-prime-sieve`.

## Algorithm (`strict-algo`)
McIlroy's daisy-chained prime sieve pipeline (no bit-array Sieve of Eratosthenes and no `sqrt` trial-division shortcut):
- Start with a source stage generating integers `2, 3, 4, ...`.
- Repeat `N` times:
  1. Pull the next integer `p` from the current head stage (guaranteed prime) and print `p`.
  2. Attach a new filter stage wrapping the previous stage that forwards only values `x` with `x % p != 0`.
- Languages with native coroutines/channels/generators (Go channels, JS generators, D fibers, etc.) use their idiomatic pipeline; languages without stackful coroutines represent the dynamically constructed filter chain as linked heap/arena filter stages or chained closures/streams so each candidate flows through the chain of stages until dropped by its smallest prime factor or accepted as prime.
- Single-threaded (except where native lightweight runtime schedulers like Go goroutines are the language's coroutine mechanism; no parallel worker pools in `strict-algo`), no external libraries.
