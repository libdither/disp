#!/usr/bin/env python
"""Deterministic reference oracle for CLBG k-nucleotide."""

from __future__ import annotations

import argparse
import base64
from collections import Counter
import hashlib
import json
from pathlib import Path
import random
import sys

FASTA_DIR = Path(__file__).resolve().parent.parent / "fasta"
if str(FASTA_DIR) not in sys.path:
    sys.path.insert(0, str(FASTA_DIR))
import oracle as fasta_oracle  # type: ignore[import-not-found]

QUERIES = ("GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT")


def _extract_three(data: bytes) -> str:
    lines = data.splitlines()
    collecting = False
    parts: list[bytes] = []
    for ln in lines:
        if ln.startswith(b">"):
            if collecting:
                break
            if ln.startswith(b">THREE"):
                collecting = True
            continue
        if collecting:
            parts.append(ln.strip())
    return b"".join(parts).decode("ascii").upper()


def _fmt_pct_half_up(cnt: int, total: int) -> str:
    val = (200000 * cnt + total) // (2 * total)
    return f"{val // 1000}.{val % 1000:03d}"


def solve_bytes(data: bytes) -> bytes:
    seq = _extract_three(data)
    n = len(seq)
    out: list[str] = []

    # 1-mers (always show A, C, G, T)
    c1 = Counter(seq)
    e1 = [(k, c1.get(k, 0)) for k in ("A", "C", "G", "T")]
    e1.sort(key=lambda kv: (-kv[1], kv[0]))
    for k, cnt in e1:
        out.append(f"{k} {_fmt_pct_half_up(cnt, n)}\n")
    out.append("\n")

    # 2-mers (all 16 pairs)
    c2: Counter[str] = Counter()
    for i in range(max(0, n - 1)):
        c2[seq[i : i + 2]] += 1
    e2 = [(a + b, c2.get(a + b, 0)) for a in "ACGT" for b in "ACGT"]
    e2.sort(key=lambda kv: (-kv[1], kv[0]))
    denom2 = max(1, n - 1)
    for k, cnt in e2:
        out.append(f"{k} {_fmt_pct_half_up(cnt, denom2)}\n")
    out.append("\n")

    for q in QUERIES:
        ql = len(q)
        if n < ql:
            cnt = 0
        else:
            cnt = sum(1 for i in range(n - ql + 1) if seq[i : i + ql] == q)
        out.append(f"{cnt}\t{q}\n")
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
        for n in (4, 15, 100, 350):
            vecs.append(make_vector(fasta_oracle.solve_bytes(n), f"holdout fasta({n})"))
    else:
        rng = random.Random(args.seed)
        for _ in range(args.count):
            n = rng.randint(10, 800)
            vecs.append(make_vector(fasta_oracle.solve_bytes(n), f"fuzz fasta({n})"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
