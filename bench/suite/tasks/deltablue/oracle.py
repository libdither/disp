#!/usr/bin/env python
"""Deterministic reference oracle for deltablue."""

from __future__ import annotations

import argparse
import hashlib
import json
import random
import sys

def solve(n):
    # Independent closed form for the two networks after each edit.
    chain = sum(range(100)) * n
    source_sum = (n - 1) * n // 2 + 5
    projected = 10 * (1170 + 5 + 2 * source_sum * 5 + n * 3000)
    return f"{chain + projected} 99 5 2025\n"


def solve_bytes(n: int) -> bytes:
    return solve(n).encode("ascii")


def make_vector(n: int, desc: str) -> dict:
    out = solve_bytes(n)
    return {
        "arg": str(n),
        "stdin_b64": "",
        "expected_sha256": hashlib.sha256(out).hexdigest(),
        "expected_b64": None,
        "desc": desc,
    }


def main() -> int:
    ap = argparse.ArgumentParser()
    sub = ap.add_subparsers(dest="cmd", required=True)
    p_run = sub.add_parser("run")
    p_run.add_argument("arg", nargs="?", default="50")
    p_vec = sub.add_parser("vectors")
    p_vec.add_argument("--split", choices=("public", "holdout", "fuzz"), required=True)
    p_vec.add_argument("--seed", type=int, default=42)
    p_vec.add_argument("--count", type=int, default=10)
    argv = sys.argv[1:]
    if len(argv) == 3 and argv[0] == "--generate-fuzz":
        argv = ["vectors", "--split", "fuzz", "--seed", argv[1], "--count", argv[2]]
    args = ap.parse_args(argv)

    if args.cmd == "run":
        sys.stdout.buffer.write(solve_bytes(int(args.arg)))
        return 0

    vecs = []
    if args.split == "public":
        for n in (3, 50):
            vecs.append(make_vector(n, f"public N={n}"))
    elif args.split == "holdout":
        for n in (1, 2, 7, 51, 257):
            vecs.append(make_vector(n, f"holdout N={n}"))
    else:
        rng = random.Random(args.seed)
        for _ in range(args.count):
            n = rng.randint(1, 384)
            vecs.append(make_vector(n, f"fuzz N={n}"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
