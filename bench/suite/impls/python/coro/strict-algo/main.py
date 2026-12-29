from __future__ import annotations

import os
import sys
import time


class Stage:
    __slots__ = ("prime", "next")

    def __init__(self, prime: int) -> None:
        self.prime = prime
        self.next: Stage | None = None


def solve(n: int) -> str:
    if n <= 0:
        return ""
    head: Stage | None = None
    tail: Stage | None = None
    found = 0
    cand = 2
    out: list[str] = []

    while found < n:
        cur = head
        passed = True
        while cur is not None:
            if cand % cur.prime == 0:
                passed = False
                break
            cur = cur.next
        if passed:
            out.append(str(cand))
            node = Stage(cand)
            if tail is not None:
                tail.next = node
            else:
                head = node
            tail = node
            found += 1
        cand += 1

    return "\n".join(out) + "\n"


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
