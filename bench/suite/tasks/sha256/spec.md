# SHA-256 over a generated message

The positive integer argument `N` defaults to 64 KiB. Print the SHA-256 digest of exactly `1024 * N` message bytes as 64 lowercase hexadecimal digits followed by one newline.

## Strict algorithm

Start a 32-bit unsigned state at `0x12345678`. For each of `256 * N` words, advance it to `1664525 * state + 1013904223` modulo 2^32. Append the new state as four bytes, most significant byte first.

Implement FIPS 180-4 SHA-256 directly in the benchmark language. Process 16N full 64-byte blocks and one padding block. The latter contains byte `0x80`, 55 zero bytes and the original bit length `8192 * N` as an unsigned 64-bit big-endian integer. A generated word can feed the message schedule directly because SHA-256 also reads big-endian words.

Use the standard eight initial words, schedule expansion, 64 compression rounds per block and feed-forward addition modulo 2^32. Library hashing, cryptographic intrinsics and foreign calls are forbidden in strict implementations. The independent oracle uses the standard library to check the digest.
