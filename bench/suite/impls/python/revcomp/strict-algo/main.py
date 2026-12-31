from __future__ import annotations

import os
import sys
import time

COMP_TRANS = bytes.maketrans(
    b"ABCDGHKMNRSTUVWYabcdghkmnrstuvwy",
    b"TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR",
)


def solve(data: bytes) -> bytes:
    out = bytearray()
    header: bytes | None = None
    seq_parts: list[bytes] = []

    def flush() -> None:
        if header is None and not seq_parts:
            return
        if header is not None:
            out.extend(header)
        seq = b"".join(seq_parts).translate(COMP_TRANS)[::-1]
        for i in range(0, len(seq), 60):
            out.extend(seq[i : i + 60])
            out.append(10)

    for line in data.splitlines(keepends=True):
        if line.startswith(b">"):
            flush()
            header = line
            seq_parts = []
        else:
            seq_parts.append(line.rstrip(b"\r\n"))
    flush()
    return bytes(out)


def main() -> None:
    data = sys.stdin.buffer.read()
    raw_iters = os.environ.get("BENCH_ITERS", "")
    try:
        iters = int(raw_iters) if raw_iters else 0
    except ValueError:
        iters = 0
    if iters > 0:
        out = b""
        for _ in range(iters):
            t0 = time.perf_counter_ns()
            out = solve(data)
            dt = time.perf_counter_ns() - t0
            sys.stderr.write(f"ITER_NS {dt}\n")
        sys.stdout.buffer.write(out)
    else:
        sys.stdout.buffer.write(solve(data))


if __name__ == "__main__":
    main()
