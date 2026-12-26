#!/usr/bin/env python
"""Deterministic reference oracle for CLBG reverse-complement."""

from __future__ import annotations

import argparse
import base64
import hashlib
import json
from pathlib import Path
import random
import sys

FASTA_DIR = Path(__file__).resolve().parent.parent / "fasta"
if str(FASTA_DIR) not in sys.path:
    sys.path.insert(0, str(FASTA_DIR))
import oracle as fasta_oracle  # type: ignore[import-not-found]

COMP_TRANS = bytes.maketrans(
    b"ABCDGHKMNRSTUVWYabcdghkmnrstuvwy",
    b"TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR",
)


def solve_bytes(data: bytes) -> bytes:
    out = bytearray()
    header: bytes | None = None
    seq_parts: list[bytes] = []

    def flush() -> None:
        if header is None and not seq_parts:
            return
        if header is not None:
            out.extend(header)
        seq = b"".join(seq_parts).translate(COMP_TRANS)[::-1]
        for i in range(0, len(seq), 60):
            out.extend(seq[i : i + 60])
            out.append(10)

    for line in data.splitlines(keepends=True):
        if line.startswith(b">"):
            flush()
            header = line
            seq_parts = []
        else:
            seq_parts.append(line.rstrip(b"\r\n"))
    flush()
    return bytes(out)


def make_vector(stdin_data: bytes, desc: str) -> dict:
    out = solve_bytes(stdin_data)
    return {
        "arg": "",
        "stdin_b64": base64.b64encode(stdin_data).decode("ascii"),
        "expected_sha256": hashlib.sha256(out).hexdigest(),
        "expected_b64": None,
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
    p_vec.add_argument("--count", type=int, default=10)
    args = ap.parse_args()

    if args.cmd == "run":
        data = sys.stdin.buffer.read()
        sys.stdout.buffer.write(solve_bytes(data))
        return 0

    vecs = []
    if args.split == "public":
        for n in (25, 1000):
            vecs.append(make_vector(fasta_oracle.solve_bytes(n), f"public fasta({n})"))
    elif args.split == "holdout":
        for n in (1, 12, 60, 61):
            vecs.append(make_vector(fasta_oracle.solve_bytes(n), f"holdout fasta({n})"))
        vecs.append(
            make_vector(
                b">SINGLE\nacgtuBDHKMRSVWY\nACGTUbdhkmrsvwy\n",
                "holdout all-iub-codes",
            )
        )
    else:
        rng = random.Random(args.seed)
        for _ in range(args.count):
            n = rng.randint(5, 800)
            vecs.append(make_vector(fasta_oracle.solve_bytes(n), f"fuzz fasta({n})"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
