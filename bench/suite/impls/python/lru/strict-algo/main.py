from __future__ import annotations

import os
import sys
import time

MASK64 = (1 << 64) - 1
FNV_OFFSET = 0xCBF29CE484222325
FNV_PRIME = 1099511628211
LCG_A = 6364136223846793005
LCG_C = 1442695040888963407
CAP = 256
KEY_SPACE = 512
KEY_MASK = 511


def solve(n: int) -> str:
    prev = [-1] * KEY_SPACE
    nxt = [-1] * KEY_SPACE
    vals = [0] * KEY_SPACE
    present = bytearray(KEY_SPACE)

    head = -1
    tail = -1
    size = 0

    state = 0x123456789ABCDEF0
    checksum = FNV_OFFSET
    hits = 0
    misses = 0
    evictions = 0

    mask64 = MASK64
    lcg_a = LCG_A
    lcg_c = LCG_C
    fnv_prime = FNV_PRIME
    cap = CAP
    key_mask = KEY_MASK

    for step in range(n):
        state = (state * lcg_a + lcg_c) & mask64
        op = (state >> 32) % 10
        key = (state >> 16) & key_mask

        if op < 6:
            if present[key]:
                if key != head:
                    p = prev[key]
                    nx = nxt[key]
                    if p != -1:
                        nxt[p] = nx
                    if nx != -1:
                        prev[nx] = p
                    else:
                        tail = p
                    prev[key] = -1
                    nxt[key] = head
                    if head != -1:
                        prev[head] = key
                    head = key
                hits += 1
                checksum = ((checksum ^ vals[key]) * fnv_prime) & mask64
            else:
                misses += 1
                checksum = ((checksum ^ (key + 1)) * fnv_prime) & mask64
        else:
            val = ((state >> 8) ^ step) & 0xFFFFFFFF
            if present[key]:
                vals[key] = val
                if key != head:
                    p = prev[key]
                    nx = nxt[key]
                    if p != -1:
                        nxt[p] = nx
                    if nx != -1:
                        prev[nx] = p
                    else:
                        tail = p
                    prev[key] = -1
                    nxt[key] = head
                    if head != -1:
                        prev[head] = key
                    head = key
            else:
                if size == cap:
                    old = tail
                    present[old] = 0
                    p = prev[old]
                    tail = p
                    if p != -1:
                        nxt[p] = -1
                    else:
                        head = -1
                    prev[old] = -1
                    nxt[old] = -1
                    size -= 1
                    evictions += 1
                present[key] = 1
                vals[key] = val
                prev[key] = -1
                nxt[key] = head
                if head != -1:
                    prev[head] = key
                else:
                    tail = key
                head = key
                size += 1

    cur = head
    while cur != -1:
        mixed = ((cur << 32) | vals[cur]) & mask64
        checksum = ((checksum ^ mixed) * fnv_prime) & mask64
        cur = nxt[cur]

    return f"{hits} {misses} {evictions} {size} {checksum:016x}\n"


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 2000
    raw_iters = os.environ.get("BENCH_ITERS", "")
    try:
        iters = int(raw_iters) if raw_iters else 0
    except ValueError:
        iters = 0
    if iters > 0:
        out = ""
        for _ in range(iters):
            t0 = time.perf_counter_ns()
            out = solve(n)
            dt = time.perf_counter_ns() - t0
            sys.stderr.write(f"ITER_NS {dt}\n")
        sys.stdout.write(out)
    else:
        sys.stdout.write(solve(n))


if __name__ == "__main__":
    main()
