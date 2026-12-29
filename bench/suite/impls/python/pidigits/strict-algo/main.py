from __future__ import annotations

import sys


def solve(n: int) -> str:
    acc = 0
    den = 1
    num = 1
    k = 0
    i = 0
    out: list[str] = []
    line: list[str] = []

    while i < n:
        k += 1
        k2 = (k << 1) + 1
        acc += num << 1
        acc *= k2
        den *= k2
        num *= k
        if num > acc:
            continue
        tmp = num * 3 + acc
        d3 = tmp // den
        d4 = (tmp + num) // den
        if d3 != d4:
            continue
        line.append(str(d3))
        i += 1
        if len(line) == 10:
            out.append(f"{''.join(line)}\t:{i}\n")
            line.clear()
        acc -= den * d3
        acc *= 10
        num *= 10

    if line:
        out.append(f"{''.join(line).ljust(10)}\t:{i}\n")
    return "".join(out)


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 30
    sys.stdout.write(solve(n))


if __name__ == "__main__":
    main()
