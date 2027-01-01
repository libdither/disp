import os
import sys
import time


def sort_by(order, rank, shift, classes):
    counts = [0] * (classes + 1)
    for i in order:
        counts[rank[i + shift]] += 1
    start = 0
    for k, size in enumerate(counts):
        counts[k] = start
        start += size
    result = [0] * len(order)
    for i in order:
        key = rank[i + shift]
        result[counts[key]] = i
        counts[key] += 1
    return result


def solve(n):
    state = 42
    text = [0] * (2 * n + 1)
    for i in range(n):
        state = (1664525 * state + 1013904223) & 0xffffffff
        text[i] = 1 + (state >> 30)

    order = list(range(n))
    rank = text
    span, classes = 1, 4
    while True:
        order = sort_by(sort_by(order, rank, span, classes), rank, 0, classes)
        new = [0] * len(rank)
        classes = 0
        for r, i in enumerate(order):
            j = order[r - 1]
            if not r or rank[i] != rank[j] or rank[i + span] != rank[j + span]:
                classes += 1
            new[i] = classes
        rank = new
        if classes == n:
            break
        span *= 2

    lcp = [0] * n
    k = 0
    for i in range(n):
        r = rank[i] - 1
        if r == 0:
            k = 0
            continue
        j = order[r - 1]
        while text[i + k] == text[j + k]:
            k += 1
        lcp[r] = k
        k = max(k - 1, 0)

    h = total = longest = 0
    for r, i in enumerate(order):
        k = lcp[r]
        if rank[i] != r + 1 or (not r and k):
            raise ValueError("invalid rank")
        if r:
            j = order[r - 1]
            if not ((text[j], rank[j + 1]) < (text[i], rank[i + 1])
                    and j + k <= n and i + k <= n and text[j + k] < text[i + k]):
                raise ValueError("invalid suffix order or LCP")
        h = (h * 257 + i + 1) % 1000000007
        total += k
        longest = max(longest, k)
    return f"{h} {total} {longest}\n"


if __name__ == "__main__":
    n = int(sys.argv[1]) if len(sys.argv) > 1 else 256
    iters = int(os.getenv("BENCH_ITERS") or 0)
    for _ in range(max(1, iters)):
        start = time.perf_counter_ns()
        out = solve(n)
        if iters:
            print("ITER_NS", time.perf_counter_ns() - start, file=sys.stderr)
    sys.stdout.write(out)
