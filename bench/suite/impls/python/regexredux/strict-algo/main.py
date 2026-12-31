from __future__ import annotations

import os
import sys
import time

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

_BASE_ID = bytearray(256)
_BASE_ID[65] = _BASE_ID[97] = 1
_BASE_ID[67] = _BASE_ID[99] = 2
_BASE_ID[71] = _BASE_ID[103] = 3
_BASE_ID[84] = _BASE_ID[116] = 4


def _pack3(arr: tuple[int, ...]) -> int:
    acc = 0
    for v in arr:
        acc = (acc << 3) | v
    return acc


WIN_MASK = (1 << 24) - 1
LO12_MASK = (1 << 12) - 1
FWD_STEM = _pack3((1, 3, 3, 3, 4, 1, 1, 1))
REV_STEM = _pack3((4, 4, 4, 1, 2, 2, 2, 4))

M_P0 = WIN_MASK & ~(7 << 21)
M_P1 = WIN_MASK & ~(7 << 18)
M_P2 = WIN_MASK & ~(7 << 15)
M_P3 = WIN_MASK & ~(7 << 12)
M_P4 = WIN_MASK & ~(7 << 9)
M_P5 = WIN_MASK & ~(7 << 6)
M_P6 = WIN_MASK & ~(7 << 3)
M_P7 = WIN_MASK & ~7


def strip_fasta(data: bytes) -> bytes:
    n = len(data)
    parts: list[bytes] = []
    pos = 0
    while pos < n:
        gt = data.find(b">", pos)
        if gt == -1:
            parts.append(data[pos:].replace(b"\n", b""))
            break
        if gt > pos:
            parts.append(data[pos:gt].replace(b"\n", b""))
        nl = data.find(b"\n", gt + 1)
        if nl == -1:
            parts.append(b">")
            pos = gt + 1
        else:
            pos = nl + 1
    return b"".join(parts)


def count_variants(seq: bytes) -> list[int]:
    counts = [0] * 9
    next_allowed = [0] * 9
    base_id = _BASE_ID
    win_mask = WIN_MASK
    lo12_mask = LO12_MASK
    fwd_stem = FWD_STEM
    rev_stem = REV_STEM
    mp0, mp1, mp2, mp3, mp4, mp5, mp6, mp7 = M_P0, M_P1, M_P2, M_P3, M_P4, M_P5, M_P6, M_P7

    win = 0
    ok = 0
    for i, b in enumerate(seq):
        bid = base_id[b]
        if bid == 0:
            win = 0
            ok = 0
            continue
        win = ((win << 3) | bid) & win_mask
        ok += 1
        if ok < 8:
            continue

        df = win ^ fwd_stem
        if (df & lo12_mask) == 0 or (df >> 12) == 0:
            v = -1
            if df == 0:
                v = 0
            elif (df & mp0) == 0:
                v = 1
            elif (df & mp1) == 0:
                v = 2
            elif (df & mp2) == 0:
                v = 3
            elif (df & mp3) == 0:
                v = 4
            elif (df & mp4) == 0:
                v = 5
            elif (df & mp5) == 0:
                v = 6
            elif (df & mp6) == 0:
                v = 7
            elif (df & mp7) == 0:
                v = 8
            if v >= 0 and i - 7 >= next_allowed[v]:
                counts[v] += 1
                next_allowed[v] = i + 1

        dr = win ^ rev_stem
        if (dr & lo12_mask) == 0 or (dr >> 12) == 0:
            v = -1
            if dr == 0:
                v = 0
            elif (dr & mp7) == 0:
                v = 1
            elif (dr & mp6) == 0:
                v = 2
            elif (dr & mp5) == 0:
                v = 3
            elif (dr & mp4) == 0:
                v = 4
            elif (dr & mp3) == 0:
                v = 5
            elif (dr & mp2) == 0:
                v = 6
            elif (dr & mp1) == 0:
                v = 7
            elif (dr & mp0) == 0:
                v = 8
            if v >= 0 and i - 7 >= next_allowed[v]:
                counts[v] += 1
                next_allowed[v] = i + 1

    return counts


def sub1(src: bytes) -> bytes:
    # tHa[Nt] -> <4>
    n = len(src)
    out = bytearray()
    pos = 0
    find = src.find
    while pos < n:
        idx = find(b"tHa", pos)
        if idx == -1:
            out.extend(src[pos:])
            break
        if idx + 3 < n and (src[idx + 3] == 78 or src[idx + 3] == 116):
            out.extend(src[pos:idx])
            out.extend(b"<4>")
            pos = idx + 4
        else:
            out.extend(src[pos : idx + 1])
            pos = idx + 1
    return bytes(out)


def sub2(src: bytes) -> bytes:
    # aND|caN|Ha[DS]|WaS -> <3>
    n = len(src)
    out = bytearray()
    i = 0
    last = 0
    end3 = n - 2
    while i < end3:
        c0 = src[i]
        if (
            (c0 == 97 and src[i + 1] == 78 and src[i + 2] == 68)
            or (c0 == 99 and src[i + 1] == 97 and src[i + 2] == 78)
            or (c0 == 72 and src[i + 1] == 97 and (src[i + 2] == 68 or src[i + 2] == 83))
            or (c0 == 87 and src[i + 1] == 97 and src[i + 2] == 83)
        ):
            out.extend(src[last:i])
            out.extend(b"<3>")
            i += 3
            last = i
        else:
            i += 1
    out.extend(src[last:])
    return bytes(out)


def sub3(src: bytes) -> bytes:
    # a[NSt]|BY -> <2>
    n = len(src)
    out = bytearray()
    i = 0
    last = 0
    end2 = n - 1
    while i < end2:
        c0 = src[i]
        if (c0 == 97 and (src[i + 1] == 78 or src[i + 1] == 83 or src[i + 1] == 116)) or (
            c0 == 66 and src[i + 1] == 89
        ):
            out.extend(src[last:i])
            out.extend(b"<2>")
            i += 2
            last = i
        else:
            i += 1
    out.extend(src[last:])
    return bytes(out)


def sub4(src: bytes) -> bytes:
    # <[^>]*> -> |
    n = len(src)
    out = bytearray()
    pos = 0
    find = src.find
    while pos < n:
        idx = find(b"<", pos)
        if idx == -1:
            out.extend(src[pos:])
            break
        end = find(b">", idx + 1)
        if end == -1:
            out.extend(src[pos:])
            break
        out.extend(src[pos:idx])
        out.append(124)
        pos = end + 1
    return bytes(out)


def sub5(src: bytes) -> bytes:
    # \|[^|][^|]*\| -> -
    n = len(src)
    out = bytearray()
    pos = 0
    find = src.find
    while pos < n:
        idx = find(b"|", pos)
        if idx == -1:
            out.extend(src[pos:])
            break
        if idx + 1 < n and src[idx + 1] != 124:
            end = find(b"|", idx + 2)
            if end != -1:
                out.extend(src[pos:idx])
                out.append(45)
                pos = end + 1
                continue
        out.extend(src[pos : idx + 1])
        pos = idx + 1
    return bytes(out)


def solve(data: bytes) -> str:
    ilen = len(data)
    seq = strip_fasta(data)
    clen = len(seq)
    counts = count_variants(seq)
    s = sub5(sub4(sub3(sub2(sub1(seq)))))
    flen = len(s)

    out = [f"{VARIANTS[v]} {counts[v]}\n" for v in range(9)]
    out.append(f"\n{ilen}\n{clen}\n{flen}\n")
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
