import os
import sys
import time


def redirect(owner, root):
    """Override the stay at the far end of the determining path."""
    plan = []
    prev = root
    while owner[root] != root:
        parent = owner[root]
        owner[root] = prev
        plan.append(parent)
        prev, root = root, parent
    owner[root] = prev
    return plan


def solve(n):
    # Equality chain, sources, destinations, shared scale and offset.
    scale, offset = 3 * n + 1, 3 * n + 2
    value = [0] * (offset + 1)
    owner = list(range(offset + 1))
    value[scale], value[offset] = 10, 1000
    for i in range(n):
        owner[i] = i + 1
        src = n + i + 1
        value[src] = i + 1
        owner[src + n] = src
        value[src + n] = 10 * value[src] + 1000

    checksum = 0
    for edit, target in ((0, 0), (2*n, 17), (3*n, 1050), (scale, 5), (offset, 2000)):
        plan = redirect(owner, edit)
        stay = plan[-1] if plan else edit
        if edit >= scale:
            plan.extend(range(2 * n + 1, 3 * n + 1))
        elif n < edit <= 2 * n:
            plan.append(edit + n)
        changes = range(100) if edit == 0 else [target] * 10
        for change in changes:
            value[edit] = change
            for dst in plan:
                x = value[owner[dst]]
                if dst > 2 * n:
                    x = x * value[scale] + value[offset]
                elif dst > n:
                    x = (x - value[offset]) // value[scale]
                value[dst] = x
                checksum += x
        redirect(owner, stay)
    return f"{checksum} {value[n]} {value[2*n]} {value[3*n]}\n"


if __name__ == "__main__":
    n = int(sys.argv[1]) if len(sys.argv) > 1 else 50
    iters = int(os.getenv("BENCH_ITERS") or 0)
    for _ in range(max(1, iters)):
        start = time.perf_counter_ns()
        out = solve(n)
        if iters:
            print("ITER_NS", time.perf_counter_ns() - start, file=sys.stderr)
    sys.stdout.write(out)
