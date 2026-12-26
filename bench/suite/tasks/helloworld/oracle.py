#!/usr/bin/env python
"""Reference oracle and vector generator for `helloworld`."""

import argparse
import base64
import hashlib
import json
import sys

OUT = b"Hello world!\n"


def solve(_arg: str) -> bytes:
    return OUT


def make_vec(arg: str, desc: str) -> dict:
    return {
        "arg": arg,
        "stdin_b64": "",
        "expected_sha256": hashlib.sha256(OUT).hexdigest(),
        "expected_b64": base64.b64encode(OUT).decode("ascii"),
        "desc": desc,
    }


def main() -> int:
    ap = argparse.ArgumentParser()
    sub = ap.add_subparsers(dest="cmd", required=True)
    p_run = sub.add_parser("run")
    p_run.add_argument("arg", nargs="?", default="")
    p_vec = sub.add_parser("vectors")
    p_vec.add_argument("--split", choices=("public", "holdout", "fuzz"), required=True)
    p_vec.add_argument("--seed", type=int, default=42)
    p_vec.add_argument("--count", type=int, default=5)
    args = ap.parse_args()
    if args.cmd == "run":
        sys.stdout.buffer.write(solve(args.arg))
        return 0
    if args.split == "public":
        vecs = [make_vec("", "no args")]
    elif args.split == "holdout":
        vecs = [make_vec("ignored", "extra arg ignored")]
    else:
        vecs = [make_vec(str(i), f"fuzz arg {i}") for i in range(min(args.count, 5))]
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
