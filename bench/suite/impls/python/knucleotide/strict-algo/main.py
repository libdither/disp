from __future__ import annotations

import os
import sys
import time

BASES = ("A", "C", "G", "T")
QUERIES = ("GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT")

_BASE_VAL = {"A": 0, "C": 1, "G": 2, "T": 3}

_ENC_TABLE = bytearray([255] * 256)
for _ch, _v in ((b"A", 0), (b"a", 0), (b"C", 1), (b"c", 1), (b"G", 2), (b"g", 2), (b"T", 3), (b"t", 3)):
    _ENC_TABLE[_ch[0]] = _v
_ENC_TRANS = bytes(_ENC_TABLE)
_DROP_BYTES = bytes(i for i in range(256) if _ENC_TABLE[i] == 255)


def extract_three(data: bytes) -> bytes:
    start = -1
    pos = 0
    n = len(data)
    while pos < n:
        idx = data.find(b">", pos)
        if idx == -1:
            break
        if idx > 0 and data[idx - 1] not in (10, 13):
            pos = idx + 1
            continue
        if data.startswith(b">THREE", idx):
            nl = data.find(b"\n", idx + 6)
            start = n if nl == -1 else nl + 1
            break
        pos = idx + 1

    if start == -1 or start >= n:
        return b""

    end = n
    scan = start
    while scan < n:
        idx = data.find(b">", scan)
        if idx == -1:
            break
        if idx == start or data[idx - 1] in (10, 13):
            end = idx
            break
        scan = idx + 1

    return data[start:end].translate(_ENC_TRANS, _DROP_BYTES)


def pack_pattern(pat: str) -> int:
    key = 0
    for ch in pat:
        key = (key << 2) | _BASE_VAL[ch]
    return key


def count_kmer(seq: bytes, k: int, target: int) -> int:
    n = len(seq)
    if n < k:
        return 0
    mask = (1 << (2 * k)) - 1
    key = 0
    for i in range(k - 1):
        key = (key << 2) | seq[i]
    counts: dict[int, int] = {}
    get = counts.get
    for b in seq[k - 1 :]:
        key = ((key << 2) & mask) | b
        counts[key] = get(key, 0) + 1
    return get(target, 0)


def fmt_pct_half_up(cnt: int, total: int) -> str:
    val = (200000 * cnt + total) // (2 * total)
    return f"{val // 1000}.{val % 1000:03d}"


def solve(data: bytes) -> str:
    seq = extract_three(data)
    n = len(seq)

    c1 = [0, 0, 0, 0]
    c2 = [0] * 16
    if n > 0:
        prev = seq[0]
        c1[prev] = 1
        for cur in seq[1:]:
            c1[cur] += 1
            c2[(prev << 2) | cur] += 1
            prev = cur

    e1 = [(BASES[i], c1[i]) for i in range(4)]
    e1.sort(key=lambda kv: (-kv[1], kv[0]))

    e2 = [(BASES[a] + BASES[b], c2[(a << 2) | b]) for a in range(4) for b in range(4)]
    e2.sort(key=lambda kv: (-kv[1], kv[0]))

    out: list[str] = []
    denom1 = n if n > 0 else 1
    for k_str, cnt in e1:
        out.append(f"{k_str} {fmt_pct_half_up(cnt, denom1)}\n")
    out.append("\n")

    denom2 = n - 1 if n > 1 else 1
    for k_str, cnt in e2:
        out.append(f"{k_str} {fmt_pct_half_up(cnt, denom2)}\n")
    out.append("\n")

    for q in QUERIES:
        cnt = count_kmer(seq, len(q), pack_pattern(q))
        out.append(f"{cnt}\t{q}\n")
    return "".join(out)


def main() -> None:
    data = sys.stdin.buffer.read()
    raw_iters = os.environ.get("BENCH_ITERS", "")
    try:
        iters = int(raw_iters) if raw_iters else 0
    except ValueError:
        iters = 0
    if iters > 0:
        out = ""
        for _ in range(iters):
            t0 = time.perf_counter_ns()
            out = solve(data)
            dt = time.perf_counter_ns() - t0
            sys.stderr.write(f"ITER_NS {dt}\n")
        sys.stdout.write(out)
    else:
        sys.stdout.write(solve(data))


if __name__ == "__main__":
    main()
