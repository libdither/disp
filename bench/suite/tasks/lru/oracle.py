#!/usr/bin/env python
"""Deterministic reference oracle for D3 real-world task: bounded O(1) LRU cache."""

from __future__ import annotations

import argparse
from collections import OrderedDict
import hashlib
import json
import random
import sys

MASK64 = (1 << 64) - 1
FNV_OFFSET = 0xCBF29CE484222325
FNV_PRIME = 1099511628211
LCG_A = 6364136223846793005
LCG_C = 1442695040888963407
CAP = 256
KEY_MASK = 511


def solve_bytes(n: int) -> bytes:
    cache: OrderedDict[int, int] = OrderedDict()
    state = 0x123456789ABCDEF0
    checksum = FNV_OFFSET
    hits = 0
    misses = 0
    evictions = 0

    for step in range(n):
        state = (state * LCG_A + LCG_C) & MASK64
        op = (state >> 32) % 10
        key = (state >> 16) & KEY_MASK
        if op < 6:
            val = cache.get(key)
            if val is not None:
                cache.move_to_end(key, last=False)
                hits += 1
                checksum = ((checksum ^ val) * FNV_PRIME) & MASK64
            else:
                misses += 1
                checksum = ((checksum ^ (key + 1)) * FNV_PRIME) & MASK64
        else:
            val = ((state >> 8) ^ step) & 0xFFFFFFFF
            if key in cache:
                cache[key] = val
                cache.move_to_end(key, last=False)
            else:
                if len(cache) >= CAP:
                    cache.popitem(last=True)
                    evictions += 1
                cache[key] = val
                cache.move_to_end(key, last=False)

    for k, v in cache.items():
        mixed = ((k << 32) | v) & MASK64
        checksum = ((checksum ^ mixed) * FNV_PRIME) & MASK64

    return f"{hits} {misses} {evictions} {len(cache)} {checksum:016x}\n".encode("ascii")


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
    p_run.add_argument("arg", nargs="?", default="2000")
    p_vec = sub.add_parser("vectors")
    p_vec.add_argument("--split", choices=("public", "holdout", "fuzz"), required=True)
    p_vec.add_argument("--seed", type=int, default=42)
    p_vec.add_argument("--count", type=int, default=10)
    args = ap.parse_args()

    if args.cmd == "run":
        sys.stdout.buffer.write(solve_bytes(int(args.arg)))
        return 0

    vecs = []
    if args.split == "public":
        for n in (500, 2000):
            vecs.append(make_vector(n, f"public N={n}"))
    elif args.split == "holdout":
        for n in (1, 10, 256, 700, 5000):
            vecs.append(make_vector(n, f"holdout N={n}"))
    else:
        rng = random.Random(args.seed)
        for _ in range(args.count):
            n = rng.randint(50, 4000)
            vecs.append(make_vector(n, f"fuzz N={n}"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
