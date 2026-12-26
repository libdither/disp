#!/usr/bin/env python
"""Deterministic reference oracle for CLBG spectral-norm."""

from __future__ import annotations

import argparse
import hashlib
import json
import math
import random
import sys


def eval_A(i: int, j: int) -> float:
    return 1.0 / (((i + j) * (i + j + 1)) // 2 + i + 1)


def mul_Av(u: list[float]) -> list[float]:
    n = len(u)
    out = [0.0] * n
    for i in range(n):
        s = 0.0
        for j in range(n):
            s += eval_A(i, j) * u[j]
        out[i] = s
    return out


def mul_Atv(u: list[float]) -> list[float]:
    n = len(u)
    out = [0.0] * n
    for i in range(n):
        s = 0.0
        for j in range(n):
            s += eval_A(j, i) * u[j]
        out[i] = s
    return out


def mul_AtAv(u: list[float]) -> list[float]:
    return mul_Atv(mul_Av(u))


def solve_bytes(n: int) -> bytes:
    u = [1.0] * n
    v = [0.0] * n
    for _ in range(10):
        v = mul_AtAv(u)
        u = mul_AtAv(v)
    vBv = 0.0
    vv = 0.0
    for ui, vi in zip(u, v):
        vBv += ui * vi
        vv += vi * vi
    val = math.sqrt(vBv / vv)
    return f"{val:.9f}\n".encode("ascii")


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
        for n in (1, 2, 7, 33, 128):
            vecs.append(make_vector(n, f"holdout N={n}"))
    else:
        rng = random.Random(args.seed)
        pool = sorted(rng.sample(range(3, 120), min(args.count, 100)))
        for n in pool[: args.count]:
            vecs.append(make_vector(n, f"fuzz N={n}"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
