#!/usr/bin/env python
"""Deterministic reference oracle for D3 real-world task: JSON parse -> AST -> canonical serialize."""

from __future__ import annotations

import argparse
import hashlib
import json
import random
import sys

MASK64 = (1 << 64) - 1
FNV_OFFSET = 0xCBF29CE484222325
FNV_PRIME = 1099511628211


def generate_json(n: int) -> bytes:
    parts: list[str] = ['{"items":[']
    for i in range(n):
        if i > 0:
            parts.append(",")
        active = "true" if (i % 2 == 0) else "false"
        opt = "null" if (i % 5 == 0) else str((i * 17 + 3) % 1000)
        score = (i * 37 + 11) % 10000
        parts.append(
            f'{{"id":{i},"active":{active},"name":"item_{i}",'
            f'"tags":[{i % 7},{(i + 1) % 7},{(i + 2) % 7}],'
            f'"meta":{{"score":{score},"opt":{opt}}}}}'
        )
    parts.append(f'],"count":{n}}}')
    return "".join(parts).encode("ascii")


def walk_ast(val) -> tuple[int, int]:
    if val is None or isinstance(val, bool) or isinstance(val, str):
        return (1, 0)
    if isinstance(val, int):
        return (1, val)
    if isinstance(val, list):
        cnt, total = 1, 0
        for item in val:
            c, s = walk_ast(item)
            cnt += c
            total += s
        return (cnt, total)
    if isinstance(val, dict):
        cnt, total = 1, 0
        for v in val.values():
            c, s = walk_ast(v)
            cnt += c
            total += s
        return (cnt, total)
    raise TypeError(f"unsupported JSON value: {type(val)}")


def fnv1a_64(data: bytes) -> int:
    h = FNV_OFFSET
    for b in data:
        h = ((h ^ b) * FNV_PRIME) & MASK64
    return h


def solve_bytes(n: int) -> bytes:
    raw = generate_json(n)
    ast = json.loads(raw.decode("ascii"))
    node_count, int_sum = walk_ast(ast)
    reserialized = json.dumps(ast, separators=(",", ":")).encode("ascii")
    if reserialized != raw:
        raise AssertionError("roundtrip mismatch")
    h = fnv1a_64(reserialized)
    return f"{len(reserialized)} {node_count} {int_sum} {h:016x}\n".encode("ascii")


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
    args = ap.parse_args()

    if args.cmd == "run":
        sys.stdout.buffer.write(solve_bytes(int(args.arg)))
        return 0

    vecs = []
    if args.split == "public":
        for n in (10, 50):
            vecs.append(make_vector(n, f"public N={n}"))
    elif args.split == "holdout":
        for n in (1, 2, 5, 17, 120):
            vecs.append(make_vector(n, f"holdout N={n}"))
    else:
        rng = random.Random(args.seed)
        pool = sorted(rng.sample(range(3, 180), min(args.count, 150)))
        for n in pool[: args.count]:
            vecs.append(make_vector(n, f"fuzz N={n}"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
