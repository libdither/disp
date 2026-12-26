# Task: `fasta` (CLBG FASTA DNA Sequence Generator)

## CLI & Output
- Argument: positive integer `N` (default `1000` if omitted).
- Stdout: exact CLBG FASTA byte stream with 60-character wrapped lines.

## Algorithm (`strict-algo`)
1. Section `>ONE Homo sapiens alu\n`: repeat the 287-byte Homo sapiens ALU sequence for `2 * N` characters, wrapped at 60 bytes per line.
2. PRNG: `seed = 42`; `next(): seed = (seed * 3877 + 29573) % 139968; return seed / 139968.0`.
3. Section `>TWO IUB ambiguity codes\n`: emit `3 * N` characters from the standard CLBG IUB cumulative probability table (wrapped at 60 bytes/line).
4. Section `>THREE Homo sapiens frequency\n`: continuing the same PRNG `seed`, emit `5 * N` characters from the standard CLBG Homo sapiens cumulative probability table (`a=0.3029549426680, c=0.1979883004921, g=0.1975473066391, t=0.3015094502008`), wrapped at 60 bytes/line.
5. Single-threaded, buffered stdout, exact byte parity with `oracle.py`.
