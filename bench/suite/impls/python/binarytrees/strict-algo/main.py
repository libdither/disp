from __future__ import annotations

import os
import sys
import time


def make_tree(depth: int):
    if depth <= 0:
        return (None, None)
    d1 = depth - 1
    return (make_tree(d1), make_tree(d1))


def check_tree(node) -> int:
    left, right = node
    if left is None:
        return 1
    return 1 + check_tree(left) + check_tree(right)


def solve(n: int) -> str:
    min_depth = 4
    max_depth = max(min_depth + 2, n)
    stretch_depth = max_depth + 1

    lines: list[str] = []
    lines.append(f"stretch tree of depth {stretch_depth}\t check: {check_tree(make_tree(stretch_depth))}")

    long_lived = make_tree(max_depth)

    for depth in range(min_depth, max_depth + 1, 2):
        iters = 1 << (max_depth - depth + min_depth)
        chk = 0
        for _ in range(iters):
            chk += check_tree(make_tree(depth))
        lines.append(f"{iters}\t trees of depth {depth}\t check: {chk}")

    lines.append(f"long lived tree of depth {max_depth}\t check: {check_tree(long_lived)}")
    return "\n".join(lines) + "\n"


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 10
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
