#!/usr/bin/env python
"""Deterministic reference oracle for graph_scc."""

from __future__ import annotations

import argparse
import hashlib
import heapq
import json
import random
import sys

MASK = (1 << 64) - 1


def graph(n):
    state = 0x123456789ABCDEF0

    def draw():
        nonlocal state
        state ^= (state << 13) & MASK
        state ^= state >> 7
        state ^= (state << 17) & MASK
        return state

    edges = [[] for _ in range(n)]
    for _ in range(3 * n):
        edges[draw() % n].append((draw() % n, draw() % 1000 + 1))
    return edges


def components(edges):
    # Independent Kosaraju check for the implementations' Tarjan traversal.
    reverse = [[] for _ in edges]
    for u, row in enumerate(edges):
        for v, _ in row:
            reverse[v].append(u)
    seen = set()
    order = []
    for root in range(len(edges)):
        todo = [root]
        while todo:
            u = todo.pop()
            if u < 0:
                order.append(~u)
            elif u not in seen:
                seen.add(u)
                todo.append(~u)
                todo.extend(v for v, _ in edges[u])
    count = largest = 0
    for root in reversed(order):
        if root not in seen:
            continue
        count += 1
        start = len(seen)
        todo = [root]
        while todo:
            u = todo.pop()
            if u in seen:
                seen.remove(u)
                todo.extend(reverse[u])
        largest = max(largest, start - len(seen))
    return count, largest


def solve(n):
    edges = graph(n)
    count, largest = components(edges)
    dist = [MASK] * n
    dist[0] = 0
    heap = [(0, 0)]
    while heap:
        d, u = heapq.heappop(heap)
        if d != dist[u]:
            continue
        for v, weight in edges[u]:
            if d + weight < dist[v]:
                dist[v] = d + weight
                heapq.heappush(heap, (dist[v], v))
    reachable = [d for d in dist if d != MASK]
    return f"{count} {largest} {len(reachable)} {sum(reachable) & MASK:016x}\n"


def solve_bytes(n: int) -> bytes:
    return solve(n).encode("ascii")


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
    p_run.add_argument("arg", nargs="?", default="2000")
    p_vec = sub.add_parser("vectors")
    p_vec.add_argument("--split", choices=("public", "holdout", "fuzz"), required=True)
    p_vec.add_argument("--seed", type=int, default=42)
    p_vec.add_argument("--count", type=int, default=10)
    argv = sys.argv[1:]
    if len(argv) == 3 and argv[0] == "--generate-fuzz":
        argv = ["vectors", "--split", "fuzz", "--seed", argv[1], "--count", argv[2]]
    args = ap.parse_args(argv)

    if args.cmd == "run":
        sys.stdout.buffer.write(solve_bytes(int(args.arg)))
        return 0

    vecs = []
    if args.split == "public":
        for n in (100, 2000):
            vecs.append(make_vector(n, f"public N={n}"))
    elif args.split == "holdout":
        for n in (1, 2, 19, 257, 4100):
            vecs.append(make_vector(n, f"holdout N={n}"))
    else:
        rng = random.Random(args.seed)
        for _ in range(args.count):
            n = rng.randint(1, 3000)
            vecs.append(make_vector(n, f"fuzz N={n}"))
    print(json.dumps(vecs))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
