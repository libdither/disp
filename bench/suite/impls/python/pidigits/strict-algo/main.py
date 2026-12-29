from __future__ import annotations

import os
import sys
import time


def solve(n: int) -> str:
    acc = 0
    den = 1
    num = 1
    k = 0
    i = 0
    out: list[str] = []
    line: list[str] = []

    while i < n:
        k += 1
        k2 = (k << 1) + 1
        acc += num << 1
        acc *= k2
        den *= k2
        num *= k
        if num > acc:
            continue
        tmp = num * 3 + acc
        d3 = tmp // den
        d4 = (tmp + num) // den
        if d3 != d4:
            continue
        line.append(str(d3))
        i += 1
        if len(line) == 10:
            out.append(f"{''.join(line)}\t:{i}\n")
            line.clear()
        acc -= den * d3
        acc *= 10
        num *= 10

    if line:
        out.append(f"{''.join(line).ljust(10)}\t:{i}\n")
    return "".join(out)


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 30
    raw_iters = os.environ.get("BENCH_ITERS", "")
    try:
        iters = int(raw_iters) if raw_iters else 0
    except ValueError:
        iters = 0
    if iters > 0:
        out = ""
        for _ in range(iters):
            t0 = time.perf_counter_ns()
            out = solve(n)
            dt = time.perf_counter_ns() - t0
            sys.stderr.write(f"ITER_NS {dt}\n")
        sys.stdout.write(out)
    else:
        sys.stdout.write(solve(n))


if __name__ == "__main__":
    main()
