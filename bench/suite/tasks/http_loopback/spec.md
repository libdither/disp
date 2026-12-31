# Concurrent loopback HTTP/1.1

The positive integer argument `N` defaults to 200 requests. Print `<N> <sum_u64_hex>\n` with a decimal count and a zero-padded, lowercase 16-digit sum.

## Strict algorithm

Bind an IPv4 TCP listener to `127.0.0.1:0` and obtain the kernel-assigned port. Establish four persistent client connections to that address. Use four concurrent client workers, with a thread, goroutine or asynchronous task per worker. Worker j handles indices j, j+4, … below N, starting at j in 0 through 3. Each worker waits for its response before sending another request. Close all connections and the listener on completion. Use no external hosts or subprocesses.

Send `GET /json?i=<i> HTTP/1.1` with a Host header. The server reads the index from the request and computes h using unsigned 64-bit arithmetic. Each right shift is logical and each addition and multiplication wraps modulo 2^64.

1. Set x to `i + 0x9e3779b97f4a7c15`.
2. Set x to `(x XOR (x >> 30)) * 0xbf58476d1ce4e5b9`.
3. Set x to `(x XOR (x >> 27)) * 0x94d049bb133111eb`.
4. Set h to `x XOR (x >> 31)`.

Respond with `HTTP/1.1 200 OK`, `Content-Type: application/json`, the correct Content-Length and body `{"i":<i>,"h":<h>}`. Both numbers use unsigned decimal without quotes or leading zeros. Use CRLF for HTTP lines and a blank line before the body. The body has no trailing newline. Clients must verify the exact status and body before counting the response. Sum the validated h values modulo 2^64 in any order.

## Latency file

Time each request with a monotonic clock from immediately before sending through receipt and verification of the complete response. Measure throughput over the concurrent client phase after connection setup. When `BENCH_LATENCY_OUT` is set, atomically replace that path via a temporary file in the same directory. Write a JSON object with numeric fields `p50_us`, `p95_us`, `p99_us` and `req_per_sec`. Use nearest ranks, taking the sample at one-based position `ceil(p * N / 100)` in the sorted microsecond timings. Throughput is N divided by elapsed seconds. Each JIT iteration uses a fresh listener and replaces the previous summary.
