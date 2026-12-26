#!/usr/bin/env python
"""Deterministic reference oracle for CLBG fasta."""

from __future__ import annotations

import argparse
import hashlib
import json
import random
import sys

ALU = (
    b"GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG"
    b"GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT"
    b"GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG"
    b"CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
)

IUB_PROBS = [
    (ord("a"), 0.27),
    (ord("c"), 0.12),
    (ord("g"), 0.12),
    (ord("t"), 0.27),
    (ord("B"), 0.02),
    (ord("D"), 0.02),
    (ord("H"), 0.02),
    (ord("K"), 0.02),
    (ord("M"), 0.02),
    (ord("N"), 0.02),
    (ord("R"), 0.02),
    (ord("S"), 0.02),
    (ord("V"), 0.02),
    (ord("W"), 0.02),
    (ord("Y"), 0.02),
]

HOMOSAPIENS_PROBS = [
    (ord("a"), 0.3029549426680),
    (ord("c"), 0.1979883004921),
    (ord("g"), 0.1975473066391),
    (ord("t"), 0.3015094502008),
]

IM = 139968
IA = 3877
IC = 29573


def _build_lut(table: list[tuple[int, float]]) -> bytearray:
    lut = bytearray(IM)
    cum = 0.0
    prev = 0
    for idx, (ch, p) in enumerate(table):
        cum += p
        if idx == len(table) - 1:
            end = IM
        else:
            # r = seed / IM < cum <=> seed < cum * IM
            limit = int(cum * IM)
            while limit < IM and (limit / IM) < cum:
                limit += 1
            while limit > 0 and ((limit - 1) / IM) >= cum:
                limit -= 1
            end = min(IM, limit)
        if end > prev:
            lut[prev:end] = bytes([ch]) * (end - prev)
            prev = end
    return lut


IUB_LUT = _build_lut(IUB_PROBS)
HS_LUT = _build_lut(HOMOSAPIENS_PROBS)


def _repeat_fasta(seq: bytes, n: int) -> bytes:
    out = bytearray()
    k = len(seq)
    ext = seq + seq[:60]
    pos = 0
    rem = n
    while rem > 0:
        m = 60 if rem >= 60 else rem
        out.extend(ext[pos : pos + m])
        out.append(10)
        pos = (pos + m) % k
        rem -= m
    return bytes(out)


def _random_fasta(lut: bytearray, n: int, seed: int) -> tuple[bytes, int]:
    out = bytearray()
    rem = n
    s = seed
    while rem > 0:
        m = 60 if rem >= 60 else rem
        line = bytearray(m + 1)
        for i in range(m):
            s = (s * IA + IC) % IM
            line[i] = lut[s]
        line[m] = 10
        out.extend(line)
        rem -= m
    return bytes(out), s


def solve_bytes(n: int) -> bytes:
    parts = [b">ONE Homo sapiens alu\n", _repeat_fasta(ALU, 2 * n)]
    parts.append(b">TWO IUB ambiguity codes\n")
    b2, seed = _random_fasta(IUB_LUT, 3 * n, 42)
    parts.append(b2)
    parts.append(b">THREE Homo sapiens frequency\n")
    b3, _ = _random_fasta(HS_LUT, 5 * n, seed)
    parts.append(b3)
    return b"".join(parts)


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
    p_run.add_argument("arg", nargs="?", default="1000")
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
        for n in (25, 1000):
            vecs.append(make_vector(n, f"public N={n}"))
    elif args.split == "holdout":
        for n in (1, 12, 60, 61, 250):
            vecs.append(make_vector(n, f"holdout N={n}"))
    else:
        rng = random.Random(args.seed)
        for _ in range(args.count):
            n = rng.randint(5, 2000)
            vecs.append(make_vector(n, f"fuzz N={n}"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
