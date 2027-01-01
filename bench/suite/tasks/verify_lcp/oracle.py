#!/usr/bin/env python
"""Deterministic reference oracle for verify_lcp."""

from __future__ import annotations

import argparse
import hashlib
import json
import random
import sys

def solve(n):
    state = 42
    text = bytearray()
    for _ in range(n):
        state = (1664525 * state + 1013904223) & 0xffffffff
        text.append(state >> 30)

    # Sort doubled prefixes independently of the implementations' counting passes.
    order = list(range(n))
    rank = list(text)
    span = 1
    while span < n:
        keys = [(rank[i], rank[i + span] if i + span < n else -1) for i in range(n)]
        order.sort(key=keys.__getitem__)
        groups = 0
        for r, i in enumerate(order):
            if r and keys[i] != keys[order[r - 1]]:
                groups += 1
            rank[i] = groups
        if groups == n - 1:
            break
        span *= 2

    h = total = longest = 0
    for r, i in enumerate(order):
        h = (257 * h + i + 1) % 1000000007
        if r:
            j = order[r - 1]
            k = 0
            while i + k < n and j + k < n and text[i + k] == text[j + k]:
                k += 1
            total += k
            longest = max(longest, k)
    return f"{h} {total} {longest}\n"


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
    p_run.add_argument("arg", nargs="?", default="256")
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
        for n in (3, 256):
            vecs.append(make_vector(n, f"public N={n}"))
    elif args.split == "holdout":
        for n in (1, 2, 7, 31, 255, 257, 1025):
            vecs.append(make_vector(n, f"holdout N={n}"))
    else:
        rng = random.Random(args.seed)
        for _ in range(args.count):
            n = rng.randint(1, 1536)
            vecs.append(make_vector(n, f"fuzz N={n}"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
