from __future__ import annotations

from bisect import bisect_right
import os
import sys
import time

IM = 139968
IA = 3877
IC = 29573
LINE_LEN = 60

ALU = (
    b"GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG"
    b"GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT"
    b"GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG"
    b"CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
)

IUB_ENTRIES = (
    (ord("a"), 0.27),
    (ord("c"), 0.12),
    (ord("g"), 0.12),
    (ord("t"), 0.27),
    (ord("B"), 0.02),
    (ord("D"), 0.02),
    (ord("H"), 0.02),
    (ord("K"), 0.02),
    (ord("M"), 0.02),
    (ord("N"), 0.02),
    (ord("R"), 0.02),
    (ord("S"), 0.02),
    (ord("V"), 0.02),
    (ord("W"), 0.02),
    (ord("Y"), 0.02),
)

HOMOSAPIENS_ENTRIES = (
    (ord("a"), 0.3029549426680),
    (ord("c"), 0.1979883004921),
    (ord("g"), 0.1975473066391),
    (ord("t"), 0.3015094502008),
)


def make_cumulative(entries: tuple[tuple[int, float], ...]) -> tuple[bytes, list[float]]:
    chars = bytearray(len(entries))
    probs: list[float] = []
    cum = 0.0
    last = len(entries) - 1
    for i, (ch, p) in enumerate(entries):
        chars[i] = ch
        cum += p
        probs.append(2.0 if i == last else cum)
    return bytes(chars), probs


IUB_CHARS, IUB_PROBS = make_cumulative(IUB_ENTRIES)
HS_CHARS, HS_PROBS = make_cumulative(HOMOSAPIENS_ENTRIES)


def repeat_fasta(seq: bytes, count: int) -> bytearray:
    out = bytearray()
    k = len(seq)
    ext = seq + seq[:LINE_LEN]
    pos = 0
    rem = count
    while rem > 0:
        m = LINE_LEN if rem >= LINE_LEN else rem
        out.extend(ext[pos : pos + m])
        out.append(10)
        pos += m
        if pos >= k:
            pos -= k
        rem -= m
    return out


def random_fasta(chars: bytes, probs: list[float], count: int, seed: int) -> tuple[bytearray, int]:
    total_bytes = count + (count + LINE_LEN - 1) // LINE_LEN if count > 0 else 0
    out = bytearray(total_bytes)
    pos = 0
    rem = count
    s = seed
    im = IM
    ia = IA
    ic = IC
    bisect = bisect_right
    while rem > 0:
        m = LINE_LEN if rem >= LINE_LEN else rem
        end = pos + m
        while pos < end:
            s = (s * ia + ic) % im
            out[pos] = chars[bisect(probs, s / im)]
            pos += 1
        out[pos] = 10
        pos += 1
        rem -= m
    return out, s


def solve(n: int) -> bytes:
    b1 = repeat_fasta(ALU, 2 * n)
    b2, seed = random_fasta(IUB_CHARS, IUB_PROBS, 3 * n, 42)
    b3, _ = random_fasta(HS_CHARS, HS_PROBS, 5 * n, seed)
    return (
        b">ONE Homo sapiens alu\n"
        + b1
        + b">TWO IUB ambiguity codes\n"
        + b2
        + b">THREE Homo sapiens frequency\n"
        + b3
    )


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 1000
    raw_iters = os.environ.get("BENCH_ITERS", "")
    try:
        iters = int(raw_iters) if raw_iters else 0
    except ValueError:
        iters = 0
    if iters > 0:
        out = b""
        for _ in range(iters):
            t0 = time.perf_counter_ns()
            out = solve(n)
            dt = time.perf_counter_ns() - t0
            sys.stderr.write(f"ITER_NS {dt}\n")
        sys.stdout.buffer.write(out)
    else:
        sys.stdout.buffer.write(solve(n))


if __name__ == "__main__":
    main()
