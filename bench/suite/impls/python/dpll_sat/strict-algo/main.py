import os
import sys
import time

MASK = (1 << 64) - 1
ALL = (1 << 30) - 1


def search(clauses, assigned=0, truth=0):
    while True:
        before = assigned
        for variables, positive in clauses:
            if (truth ^ variables ^ positive) & assigned & variables:
                continue
            free = variables & ~assigned
            if not free:
                return None
            if free & (free - 1) == 0:
                assigned |= free
                truth |= free & positive
        if before == assigned:
            break
    if assigned == ALL:
        return truth
    bit = (assigned + 1) & ~assigned
    result = search(clauses, assigned | bit, truth)
    if result is None:
        result = search(clauses, assigned | bit, truth | bit)
    return result


def solve(n):
    state = 0x123456789ABCDEF0
    h = 0xCBF29CE484222325
    sat = 0
    for _ in range(n):
        clauses = []
        for _ in range(130):
            variables = positive = 0
            while variables.bit_count() < 3:
                state = (state * 6364136223846793005 + 1442695040888963407) & MASK
                bit = 1 << ((state >> 33) % 30)
                if not variables & bit:
                    variables |= bit
                    if state & (1 << 32):
                        positive |= bit
            clauses.append((variables, positive))
        model = search(clauses)
        if model is not None:
            sat += 1
            for i in range(30):
                h = ((h ^ ((model >> i) & 1)) * 1099511628211) & MASK
    return f"{sat} {n - sat} {h:016x}\n"


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 20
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
