from __future__ import annotations

import sys


class Stage:
    __slots__ = ("prime", "next")

    def __init__(self, prime: int) -> None:
        self.prime = prime
        self.next: Stage | None = None


def solve(n: int) -> str:
    if n <= 0:
        return ""
    head: Stage | None = None
    tail: Stage | None = None
    found = 0
    cand = 2
    out: list[str] = []

    while found < n:
        cur = head
        passed = True
        while cur is not None:
            if cand % cur.prime == 0:
                passed = False
                break
            cur = cur.next
        if passed:
            out.append(str(cand))
            node = Stage(cand)
            if tail is not None:
                tail.next = node
            else:
                head = node
            tail = node
            found += 1
        cand += 1

    return "\n".join(out) + "\n"


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 100
    sys.stdout.write(solve(n))


if __name__ == "__main__":
    main()
