from __future__ import annotations

import os
import sys
import time

MASK64 = (1 << 64) - 1
LEAF_SALT = 0x9E3779B97F4A7C15
NODE_SALT = 0xD1B54A32D192ED03
M1 = 0xBF58476D1CE4E5B9
M2 = 0x94D049BB133111EB


def mix64(x: int) -> int:
    x = ((x ^ (x >> 30)) * M1) & MASK64
    x = ((x ^ (x >> 27)) * M2) & MASK64
    return (x ^ (x >> 31)) & MASK64


def node_hash(lh: int, rh: int) -> int:
    rot = ((rh << 17) | (rh >> 47)) & MASK64
    return mix64((lh ^ rot ^ NODE_SALT) & MASK64)


def build_tree(depth: int, idx: int):
    if depth == 0:
        return (mix64((idx ^ LEAF_SALT) & MASK64), None, None)
    d1 = depth - 1
    next_idx = idx << 1
    left = build_tree(d1, next_idx)
    right = build_tree(d1, next_idx | 1)
    return (node_hash(left[0], right[0]), left, right)


def verify_tree(node) -> int:
    h, left, right = node
    if left is None or right is None:
        return 1
    lc = verify_tree(left)
    rc = verify_tree(right)
    if lc == 0 or rc == 0 or h != node_hash(left[0], right[0]):
        return 0
    return 1 + lc + rc


def solve(depth: int) -> str:
    root = build_tree(depth, 0)
    verified = verify_tree(root)
    return f"{root[0]:016x} {verified}\n"


def main() -> None:
    depth = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 10
    raw_iters = os.environ.get("BENCH_ITERS", "")
    try:
        iters = int(raw_iters) if raw_iters else 0
    except ValueError:
        iters = 0
    if iters > 0:
        out = ""
        for _ in range(iters):
            t0 = time.perf_counter_ns()
            out = solve(depth)
            dt = time.perf_counter_ns() - t0
            sys.stderr.write(f"ITER_NS {dt}\n")
        sys.stdout.write(out)
    else:
        sys.stdout.write(solve(depth))


if __name__ == "__main__":
    main()
