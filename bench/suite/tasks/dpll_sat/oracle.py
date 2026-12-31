#!/usr/bin/env python
"""Deterministic reference oracle for dpll_sat."""

from __future__ import annotations

import argparse
import hashlib
import json
import random
import sys

MASK = (1 << 64) - 1


def search(clauses, values):
    while True:
        for clause in clauses:
            if any(values[k] == value for k, value in clause):
                continue
            free = [(k, value) for k, value in clause if values[k] is None]
            if not free:
                return None
            if len(free) == 1:
                k, value = free[0]
                values[k] = value
                break
        else:
            break
    if None not in values:
        return values
    k = values.index(None)
    for value in (0, 1):
        values[k] = value
        result = search(clauses, values.copy())
        if result is not None:
            return result
    return None


def solve(n):
    state = 0x123456789ABCDEF0
    h = 0xCBF29CE484222325
    sat = 0
    for _ in range(n):
        clauses = []
        for _ in range(130):
            clause = {}
            while len(clause) < 3:
                state = (state * 6364136223846793005 + 1442695040888963407) & MASK
                clause.setdefault((state >> 33) % 30, (state >> 32) & 1)
            clauses.append(tuple(clause.items()))
        model = search(clauses, [None] * 30)
        if model is not None:
            sat += 1
            for byte in model:
                h = ((h ^ byte) * 1099511628211) & MASK
    return f"{sat} {n - sat} {h:016x}\n"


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
    p_run.add_argument("arg", nargs="?", default="20")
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
        for n in (3, 20):
            vecs.append(make_vector(n, f"public N={n}"))
    elif args.split == "holdout":
        for n in (1, 2, 5, 13, 24):
            vecs.append(make_vector(n, f"holdout N={n}"))
    else:
        rng = random.Random(args.seed)
        for _ in range(args.count):
            n = rng.randint(1, 24)
            vecs.append(make_vector(n, f"fuzz N={n}"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
