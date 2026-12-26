#!/usr/bin/env python
"""Deterministic reference oracle for D3 real-world task: binary Merkle tree build & verify."""

from __future__ import annotations

import argparse
import hashlib
import json
import random
import sys

MASK64 = (1 << 64) - 1
LEAF_SALT = 0x9E3779B97F4A7C15
NODE_SALT = 0xD1B54A32D192ED03


def mix64(x: int) -> int:
    x = ((x ^ (x >> 30)) * 0xBF58476D1CE4E5B9) & MASK64
    x = ((x ^ (x >> 27)) * 0x94D049BB133111EB) & MASK64
    return (x ^ (x >> 31)) & MASK64


def node_hash(lh: int, rh: int) -> int:
    rot = ((rh << 17) | (rh >> 47)) & MASK64
    return mix64((lh ^ rot ^ NODE_SALT) & MASK64)


def build_tree(depth: int, idx: int) -> tuple[int, tuple | None, tuple | None]:
    if depth == 0:
        return (mix64((idx ^ LEAF_SALT) & MASK64), None, None)
    left = build_tree(depth - 1, idx << 1)
    right = build_tree(depth - 1, (idx << 1) | 1)
    return (node_hash(left[0], right[0]), left, right)


def verify_tree(node: tuple[int, tuple | None, tuple | None]) -> int:
    h, left, right = node
    if left is None or right is None:
        return 1
    lc = verify_tree(left)
    rc = verify_tree(right)
    if lc == 0 or rc == 0 or h != node_hash(left[0], right[0]):
        return 0
    return 1 + lc + rc


def solve_bytes(depth: int) -> bytes:
    root = build_tree(depth, 0)
    verified = verify_tree(root)
    return f"{root[0]:016x} {verified}\n".encode("ascii")


def make_vector(d: int, desc: str) -> dict:
    out = solve_bytes(d)
    return {
        "arg": str(d),
        "stdin_b64": "",
        "expected_sha256": hashlib.sha256(out).hexdigest(),
        "expected_b64": None,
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
        sys.stdout.buffer.write(solve_bytes(int(args.arg)))
        return 0

    vecs = []
    if args.split == "public":
        for d in (4, 10):
            vecs.append(make_vector(d, f"public D={d}"))
    elif args.split == "holdout":
        for d in (0, 1, 2, 7, 12):
            vecs.append(make_vector(d, f"holdout D={d}"))
    else:
        rng = random.Random(args.seed)
        pool = list(range(1, 14))
        rng.shuffle(pool)
        for d in pool[: min(args.count, len(pool))]:
            vecs.append(make_vector(d, f"fuzz D={d}"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
