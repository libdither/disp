#!/usr/bin/env python
"""Deterministic reference oracle for CLBG regex-redux."""

from __future__ import annotations

import argparse
import base64
import hashlib
import json
from pathlib import Path
import random
import re
import sys

FASTA_DIR = Path(__file__).resolve().parent.parent / "fasta"
if str(FASTA_DIR) not in sys.path:
    sys.path.insert(0, str(FASTA_DIR))
import oracle as fasta_oracle  # type: ignore[import-not-found]

VARIANTS = (
    "agggtaaa|tttaccct",
    "[cgt]gggtaaa|tttaccc[acg]",
    "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct",
    "agg[act]taaa|ttta[agt]cct",
    "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct",
    "agggta[cgt]a|t[acg]taccct",
    "agggtaa[cgt]|[acg]ttaccct",
)

SUBS = (
    (re.compile(r"tHa[Nt]"), "<4>"),
    (re.compile(r"aND|caN|Ha[DS]|WaS"), "<3>"),
    (re.compile(r"a[NSt]|BY"), "<2>"),
    (re.compile(r"<[^>]*>"), "|"),
    (re.compile(r"\|[^|][^|]*\|"), "-"),
)


def solve_bytes(data: bytes) -> bytes:
    text = data.decode("ascii")
    ilen = len(text)
    seq = re.sub(r">.*\n|\n", "", text)
    clen = len(seq)

    out: list[str] = []
    for pat in VARIANTS:
        cnt = len(re.findall(pat, seq, flags=re.IGNORECASE))
        out.append(f"{pat} {cnt}\n")

    subbed = seq
    for rx, rep in SUBS:
        subbed = rx.sub(rep, subbed)

    out.append(f"\n{ilen}\n{clen}\n{len(subbed)}\n")
    return "".join(out).encode("ascii")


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
        for n in (50, 1000):
            vecs.append(make_vector(fasta_oracle.solve_bytes(n), f"public fasta({n})"))
    elif args.split == "holdout":
        for n in (1, 15, 100, 400):
            vecs.append(make_vector(fasta_oracle.solve_bytes(n), f"holdout fasta({n})"))
        vecs.append(
            make_vector(
                b">TEST\nagggtaaaTTTACCCTcgggtaaatHaNaNDaNBY\n",
                "holdout explicit-hits",
            )
        )
    else:
        rng = random.Random(args.seed)
        for _ in range(args.count):
            n = rng.randint(10, 800)
            vecs.append(make_vector(fasta_oracle.solve_bytes(n), f"fuzz fasta({n})"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
