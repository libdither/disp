from __future__ import annotations

import math
import os
import sys
import time


def mul_av(u: list[float], out: list[float], n: int) -> None:
    for i in range(n):
        s = 0.0
        i1 = i + 1
        ij = i
        for uj in u:
            s += (1.0 / (((ij * (ij + 1)) >> 1) + i1)) * uj
            ij += 1
        out[i] = s


def mul_atv(u: list[float], out: list[float], n: int) -> None:
    for i in range(n):
        s = 0.0
        ij = i
        j1 = 1
        for uj in u:
            s += (1.0 / (((ij * (ij + 1)) >> 1) + j1)) * uj
            ij += 1
            j1 += 1
        out[i] = s


def solve(n: int) -> str:
    u = [1.0] * n
    v = [0.0] * n
    tmp = [0.0] * n
    for _ in range(10):
        mul_av(u, tmp, n)
        mul_atv(tmp, v, n)
        mul_av(v, tmp, n)
        mul_atv(tmp, u, n)

    v_bv = 0.0
    vv = 0.0
    for ui, vi in zip(u, v):
        v_bv += ui * vi
        vv += vi * vi
    return f"{math.sqrt(v_bv / vv):.9f}\n"


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 100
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
