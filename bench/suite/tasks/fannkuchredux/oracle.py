#!/usr/bin/env python
"""Reference oracle and vector generator for `fannkuchredux`."""

import argparse
import base64
import hashlib
import json
import random
import sys


def solve_int(n: int) -> tuple[int, int]:
    if n <= 1:
        return 0, 0
    perm1 = list(range(n))
    count = list(range(1, n + 1))
    max_flips = 0
    checksum = 0
    perm_idx = 0
    while True:
        k = perm1[0]
        if k != 0:
            perm = perm1[:]
            flips = 0
            while k != 0:
                perm[: k + 1] = perm[k::-1]
                flips += 1
                k = perm[0]
            if flips > max_flips:
                max_flips = flips
            checksum += flips if (perm_idx & 1) == 0 else -flips
        perm_idx += 1
        # Advance permutation in CLBG order
        r = 1
        while True:
            if r == n:
                return checksum, max_flips
            p0 = perm1[0]
            for i in range(r):
                perm1[i] = perm1[i + 1]
            perm1[r] = p0
            count[r] -= 1
            if count[r] > 0:
                break
            count[r] = r + 1
            r += 1


def solve(arg: str) -> bytes:
    n = int(arg) if arg.strip() else 7
    chk, mf = solve_int(n)
    return f"{chk}\nPfannkuchen({n}) = {mf}\n".encode("ascii")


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
    p_run.add_argument("arg", nargs="?", default="7")
    p_vec = sub.add_parser("vectors")
    p_vec.add_argument("--split", choices=("public", "holdout", "fuzz"), required=True)
    p_vec.add_argument("--seed", type=int, default=42)
    p_vec.add_argument("--count", type=int, default=12)
    args = ap.parse_args()
    if args.cmd == "run":
        sys.stdout.buffer.write(solve(args.arg))
        return 0
    if args.split == "public":
        vecs = [make_vec(n, f"public N={n}") for n in (4, 5, 7)]
    elif args.split == "holdout":
        vecs = [make_vec(n, f"holdout N={n}") for n in (2, 3, 6, 8)]
    else:
        rng = random.Random(args.seed)
        # Small fast fuzz set covering distinct small N
        pool = [2, 3, 4, 5, 6, 7]
        chosen = [rng.choice(pool) for _ in range(min(args.count, 12))]
        vecs = [make_vec(n, f"fuzz N={n}") for n in chosen]
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
