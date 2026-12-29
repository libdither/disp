#!/usr/bin/env python
"""Deterministic reference oracle for D3 task: McIlroy daisy-chained prime sieve (first N primes)."""

from __future__ import annotations

import argparse
import hashlib
import json
import random
import sys


def first_n_primes(n: int) -> list[int]:
    if n <= 0:
        return []
    primes: list[int] = []
    cand = 2
    while len(primes) < n:
        is_p = True
        for p in primes:
            if p * p > cand:
                break
            if cand % p == 0:
                is_p = False
                break
        if is_p:
            primes.append(cand)
        cand += 1
    return primes


def solve_bytes(n: int) -> bytes:
    ps = first_n_primes(n)
    if not ps:
        return b""
    return ("\n".join(str(p) for p in ps) + "\n").encode("ascii")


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
    p_run.add_argument("arg", nargs="?", default="100")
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
        for n in (10, 100):
            vecs.append(make_vector(n, f"public N={n}"))
    elif args.split == "holdout":
        for n in (1, 2, 25, 150, 300):
            vecs.append(make_vector(n, f"holdout N={n}"))
    else:
        rng = random.Random(args.seed)
        for _ in range(args.count):
            n = rng.randint(5, 250)
            vecs.append(make_vector(n, f"fuzz N={n}"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
