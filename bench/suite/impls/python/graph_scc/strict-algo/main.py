import heapq
import os
import sys
import time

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


def tarjan(edges):
    n = len(edges)
    index = [-1] * n
    low = [0] * n
    active = [False] * n
    stack = []
    count = largest = clock = 0
    for root in range(n):
        if index[root] != -1:
            continue
        frames = [(root, 0)]
        while frames:
            u, pos = frames[-1]
            if pos == 0:
                index[u] = low[u] = clock
                clock += 1
                active[u] = True
                stack.append(u)
            if pos < len(edges[u]):
                v, _ = edges[u][pos]
                frames[-1] = (u, pos + 1)
                if index[v] == -1:
                    frames.append((v, 0))
                elif active[v]:
                    low[u] = min(low[u], index[v])
                continue
            frames.pop()
            if frames:
                parent = frames[-1][0]
                low[parent] = min(low[parent], low[u])
            if low[u] == index[u]:
                count += 1
                size = 0
                while True:
                    v = stack.pop()
                    active[v] = False
                    size += 1
                    if v == u:
                        break
                largest = max(largest, size)
    return count, largest


def solve(n):
    edges = graph(n)
    count, largest = tarjan(edges)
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
