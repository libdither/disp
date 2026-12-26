#!/usr/bin/env python
"""Reference oracle and vector generator for `binarytrees`."""

import argparse
import base64
import hashlib
import json
import random
import sys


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


def solve(arg: str) -> bytes:
    n = int(arg) if arg.strip() else 10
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
    return ("\n".join(lines) + "\n").encode("ascii")


def make_vec(n: int, desc: str) -> dict:
    out = solve(str(n))
    return {
        "arg": str(n),
        "stdin_b64": "",
        "expected_sha256": hashlib.sha256(out).hexdigest(),
        "expected_b64": base64.b64encode(out).decode("ascii"),
        "desc": desc,
    }


def main() -> int:
    ap = argparse.ArgumentParser()
    sub = ap.add_subparsers(dest="cmd", required=True)
    p_run = sub.add_parser("run")
    p_run.add_argument("arg", nargs="?", default="10")
    p_vec = sub.add_parser("vectors")
    p_vec.add_argument("--split", choices=("public", "holdout", "fuzz"), required=True)
    p_vec.add_argument("--seed", type=int, default=42)
    p_vec.add_argument("--count", type=int, default=10)
    args = ap.parse_args()
    if args.cmd == "run":
        sys.stdout.buffer.write(solve(args.arg))
        return 0
    if args.split == "public":
        vecs = [make_vec(n, f"public N={n}") for n in (4, 6, 10)]
    elif args.split == "holdout":
        vecs = [make_vec(n, f"holdout N={n}") for n in (0, 5, 7, 8, 9)]
    else:
        rng = random.Random(args.seed)
        pool = [2, 4, 5, 6, 7, 8, 9, 10]
        chosen = [rng.choice(pool) for _ in range(min(args.count, 10))]
        vecs = [make_vec(n, f"fuzz N={n}") for n in chosen]
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
