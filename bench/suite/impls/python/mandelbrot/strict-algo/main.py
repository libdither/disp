from __future__ import annotations

import os
import sys
import time


def solve(n: int) -> bytes:
    header = f"P4\n{n} {n}\n".encode("ascii")
    row_bytes = (n + 7) >> 3
    out = bytearray(len(header) + n * row_bytes)
    out[: len(header)] = header
    pos = len(header)

    inv_n = 2.0 / float(n)
    crs = [float(x) * inv_n - 1.5 for x in range(n)]
    iters_range = range(50)

    for y in range(n):
        ci = float(y) * inv_n - 1.0
        bit_acc = 0
        bit_num = 0
        for cr in crs:
            zr = cr
            zi = ci
            bit = 1
            for _ in iters_range:
                tr = zr * zr
                ti = zi * zi
                if tr + ti > 4.0:
                    bit = 0
                    break
                zi = (zr + zr) * zi + ci
                zr = tr - ti + cr
            bit_acc = (bit_acc << 1) | bit
            bit_num += 1
            if bit_num == 8:
                out[pos] = bit_acc
                pos += 1
                bit_acc = 0
                bit_num = 0
        if bit_num > 0:
            out[pos] = bit_acc << (8 - bit_num)
            pos += 1

    return bytes(out)


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 200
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
