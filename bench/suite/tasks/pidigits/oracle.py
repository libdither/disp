#!/usr/bin/env python
"""Deterministic reference oracle for CLBG pidigits (Gibbons spigot)."""

from __future__ import annotations

import argparse
import hashlib
import json
import random
import sys


def solve_bytes(n: int) -> bytes:
    acc = 0
    den = 1
    num = 1
    k = 0
    i = 0
    out: list[str] = []
    line: list[str] = []

    while i < n:
        k += 1
        k2 = k * 2 + 1
        acc += num * 2
        acc *= k2
        den *= k2
        num *= k
        if num > acc:
            continue
        d3 = (num * 3 + acc) // den
        d4 = (num * 4 + acc) // den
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
    return "".join(out).encode("ascii")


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
    p_run.add_argument("arg", nargs="?", default="30")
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
        for n in (10, 30):
            vecs.append(make_vector(n, f"public N={n}"))
    elif args.split == "holdout":
        for n in (1, 5, 17, 27, 100):
            vecs.append(make_vector(n, f"holdout N={n}"))
    else:
        rng = random.Random(args.seed)
        pool = sorted(rng.sample(range(2, 250), min(args.count, 200)))
        for n in pool[: args.count]:
            vecs.append(make_vector(n, f"fuzz N={n}"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
