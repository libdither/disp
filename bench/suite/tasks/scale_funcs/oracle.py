#!/usr/bin/env python
"""Reference oracle for `scale_funcs` (exact 64-bit unsigned wrapping arithmetic)."""

import argparse
import base64
import hashlib
import json
import sys

M64 = (1 << 64) - 1


def shared_mix(x: int, k: int, edit: str = "none") -> int:
    c = 0xBF58476D1CE4E5B9 if edit == "shared" else 0x9E3779B97F4A7C15
    a = ((x ^ (x >> 13)) + k + c) & M64
    b = ((a ^ ((a << 7) & M64)) + ((k * 3 + 1) & M64)) & M64
    return (b ^ (b >> 17)) & M64


def fn_i(i: int, x: int, n: int, edit: str = "none") -> int:
    extra = 1 if (edit == "leaf" and i == n - 1) else 0
    v0 = shared_mix(x, (i * 17 + 3 + extra) & M64, edit=edit)
    v1 = ((v0 ^ (v0 >> 11)) + ((i * 31 + 7) & M64)) & M64
    if (v1 & 1) == 0:
        v2 = (((v1 + ((i * 13 + 5) & M64)) & M64) ^ ((v1 << 5) & M64)) & M64
    else:
        v2 = ((v1 ^ ((i * 29 + 11) & M64)) + (v1 >> 3)) & M64
    return (v2 ^ (v2 >> 19)) & M64


def solve_val(n: int, seed: int, edit: str = "none") -> int:
    acc = seed & M64
    for i in range(n):
        acc = (fn_i(i, acc, n, edit=edit) ^ ((((acc << 1) & M64) + i) & M64)) & M64
    return acc


def solve(arg: str, funcs: int = 64, edit: str = "none") -> bytes:
    seed = int(arg) if arg.strip() else 1
    return f"{solve_val(funcs, seed, edit=edit):016x}\n".encode("ascii")


def make_vec(seed: int, funcs: int, edit: str, desc: str) -> dict:
    out = solve(str(seed), funcs=funcs, edit=edit)
    return {
        "arg": str(seed),
        "stdin_b64": "",
        "expected_sha256": hashlib.sha256(out).hexdigest(),
        "expected_b64": base64.b64encode(out).decode("ascii"),
        "desc": desc,
        "funcs": funcs,
        "edit": edit,
    }


def main() -> int:
    ap = argparse.ArgumentParser()
    sub = ap.add_subparsers(dest="cmd", required=True)
    p_run = sub.add_parser("run")
    p_run.add_argument("arg", nargs="?", default="1")
    p_run.add_argument("--funcs", type=int, default=64)
    p_run.add_argument("--edit", choices=("none", "leaf", "shared"), default="none")
    p_vec = sub.add_parser("vectors")
    p_vec.add_argument("--split", choices=("public", "holdout", "fuzz"), required=True)
    p_vec.add_argument("--funcs", type=int, default=64)
    p_vec.add_argument("--edit", choices=("none", "leaf", "shared"), default="none")
    p_vec.add_argument("--seed", type=int, default=42)
    p_vec.add_argument("--count", type=int, default=5)
    args = ap.parse_args()
    if args.cmd == "run":
        sys.stdout.buffer.write(solve(args.arg, funcs=args.funcs, edit=args.edit))
        return 0
    if args.split == "public":
        vecs = [make_vec(s, args.funcs, args.edit, f"seed={s}") for s in (1, 7)]
    elif args.split == "holdout":
        vecs = [make_vec(s, args.funcs, args.edit, f"holdout seed={s}") for s in (0, 42, 999999)]
    else:
        vecs = [make_vec(args.seed + i * 1337, args.funcs, args.edit, f"fuzz {i}") for i in range(args.count)]
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
