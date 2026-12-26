#!/usr/bin/env python
"""Reference oracle and vector generator for `mandelbrot`."""

import argparse
import base64
import hashlib
import json
import random
import sys


def solve(arg: str) -> bytes:
    n = int(arg) if arg.strip() else 200
    inv_n = 2.0 / float(n)
    crs = [float(x) * inv_n - 1.5 for x in range(n)]
    out = bytearray(f"P4\n{n} {n}\n".encode("ascii"))
    for y in range(n):
        ci = float(y) * inv_n - 1.0
        bit_acc = 0
        bit_num = 0
        for x in range(n):
            cr = crs[x]
            zr = cr
            zi = ci
            bit = 1
            for _ in range(50):
                tr = zr * zr
                ti = zi * zi
                if tr + ti > 4.0:
                    bit = 0
                    break
                zi = (zr + zr) * zi + ci
                zr = tr - ti + cr
            bit_acc = (bit_acc << 1) | bit
            bit_num += 1
            if bit_num == 8:
                out.append(bit_acc)
                bit_acc = 0
                bit_num = 0
        if bit_num > 0:
            out.append(bit_acc << (8 - bit_num))
    return bytes(out)


def make_vec(n: int, desc: str) -> dict:
    out = solve(str(n))
    return {
        "arg": str(n),
        "stdin_b64": "",
        "expected_sha256": hashlib.sha256(out).hexdigest(),
        "expected_b64": base64.b64encode(out).decode("ascii") if len(out) <= 8192 else None,
        "desc": desc,
    }


def main() -> int:
    ap = argparse.ArgumentParser()
    sub = ap.add_subparsers(dest="cmd", required=True)
    p_run = sub.add_parser("run")
    p_run.add_argument("arg", nargs="?", default="200")
    p_vec = sub.add_parser("vectors")
    p_vec.add_argument("--split", choices=("public", "holdout", "fuzz"), required=True)
    p_vec.add_argument("--seed", type=int, default=42)
    p_vec.add_argument("--count", type=int, default=15)
    args = ap.parse_args()
    if args.cmd == "run":
        sys.stdout.buffer.write(solve(args.arg))
        return 0
    if args.split == "public":
        vecs = [make_vec(n, f"public N={n}") for n in (16, 40, 200)]
    elif args.split == "holdout":
        vecs = [make_vec(n, f"holdout N={n}") for n in (1, 7, 8, 9, 15, 33, 64)]
    else:
        rng = random.Random(args.seed)
        sizes = [rng.randint(2, 96) for _ in range(min(args.count, 15))]
        vecs = [make_vec(n, f"fuzz N={n}") for n in sizes]
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
