from __future__ import annotations

import os
import sys
import time


def solve(n: int) -> str:
    if n <= 1:
        return f"0\nPfannkuchen({n}) = 0\n"

    perm1 = list(range(n))
    count = list(range(1, n + 1))
    max_flips = 0
    checksum = 0
    perm_idx = 0

    while True:
        k = perm1[0]
        if k != 0:
            perm = perm1[:]
            flips = 0
            while k != 0:
                if k == 1:
                    perm[0], perm[1] = perm[1], perm[0]
                elif k == 2:
                    perm[0], perm[2] = perm[2], perm[0]
                else:
                    perm[: k + 1] = perm[k::-1]
                flips += 1
                k = perm[0]
            if flips > max_flips:
                max_flips = flips
            if (perm_idx & 1) == 0:
                checksum += flips
            else:
                checksum -= flips
        perm_idx += 1

        # Advance permutation in exact CLBG order
        perm1[0], perm1[1] = perm1[1], perm1[0]
        c = count[1] - 1
        if c > 0:
            count[1] = c
            continue
        count[1] = 2

        r = 2
        while True:
            if r == n:
                return f"{checksum}\nPfannkuchen({n}) = {max_flips}\n"
            perm1.insert(r, perm1.pop(0))
            c = count[r] - 1
            if c > 0:
                count[r] = c
                break
            count[r] = r + 1
            r += 1


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 7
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
