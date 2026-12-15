"""Stress test of unseen selector profiles. Branch on token data or move the decreasing argument.

Use all 3 × 4 compositions with the frozen final history, compiler, controls
and thresholds of the follow-up experiment. A new profile should be at least
two bits from every training and validation consumer. Count every program,
including any nearer profile or failed proof. Look for at least two native
wins over fresh one in each of at least two different consumer profiles.
Also compare with the previous history, fresh four and exhaustive search.
Report the three producers separately. These related tasks share definitions.

Repeat the three filtered stack computations with the branch moved outside
the recursive call. This source-form sensitivity control has the same oracle
and inputs, is reported separately and earns no additional transfer credit.
All outcomes are diagnostic. Do not change or retrain the optimizer.
"""

from hashlib import sha256
from itertools import chain, pairwise, product
from pathlib import Path
from random import Random

from trees import Case, nat, nats, sequence

HERE = Path(__file__).parent
SHARED = "cc35bff89b4352621cf780d9aeb62db70469317723dd9558a06ccaad5a0779f6"
PRODUCERS = {
    "infix": ("expr : Tree", "notation(expr)", "infix traversal"),
    "masked": ("rows : List(List(Nat)), mask : List(Nat)", "active_rows(rows, mask)", "selected rows"),
    "pattern": ("frame : List(Nat), data : List(Nat)", "interpolate(frame, data)", "repeated frame"),
}
CONSUMERS = {
    "runs": ("runs", "pair(4, 0)", "count runs and return the last token"),
    "stack": ("stack_data", "[3]", "stack the data tokens"),
    "flags": ("positions", "tail", "mark every token equal to two"),
    "end": ("terminate_stream", "tail", "add a double terminator and trailer"),
    "branch": ("branch_data", "[3]", "stack data tokens with two recursive branches"),
}


def source(producer, consumer):
    args, call, _ = PRODUCERS[producer]
    consume, initial, _ = CONSUMERS[consumer]
    result = "Pair(Nat, Nat)" if consumer == "runs" else "List(Nat)"
    if initial == "tail":
        args += ", tail : List(Nat)"
    operands = f"{initial}, {call}" if consumer in ("flags", "end") else f"{call}, {initial}"
    name = f"{producer}_{consumer}"
    return name, (
        'open use "../../../lib/surface.disp"\n'
        'open use "streams.disp"\n\n'
        f"{name} : {{{args}}} -> {result} :=>\n\t{consume}({operands})\n"
    )


def infix(tree):
    todo = [tree]
    leaves = []
    while todo:
        node = todo.pop()
        if node and len(node) == 2:
            todo.extend(reversed(node))
        else:
            leaves.append(int(bool(node)))
    tokens = [x for bit in leaves for x in (2, bit)][1:]
    return (tree,), tokens


def masked(rows, mask):
    active = [row + [0] for row, flag in zip(rows, mask, strict=False) if flag]
    return (sequence(map(nats, rows)), nats(mask)), list(chain.from_iterable(active))


def pattern(frame, data):
    result = list(frame)
    for x in data:
        result.append(x)
        result.extend(frame)
    return (nats(frame), nats(data)), result


def streams(producer, n):
    rng = Random(8054 + n)
    if producer == "infix":
        tree = None
        for _ in range(n):
            y = (None,) if rng.randrange(2) else None
            tree = (tree, y) if rng.randrange(3) else (y, tree)
        return infix(tree)
    if producer == "masked":
        rows = [[rng.randrange(3) for _ in range(rng.randrange(7))] for _ in range(n)]
        return masked(rows, [rng.randrange(3) for _ in range(n - n // 8)])
    return pattern([1, 2, 1], [rng.randrange(3) for _ in range(n)])


def short_streams():
    bit = (None,)
    tiny = [([], []), ([], [1]), ([1], []), ([0, 2], [1]), ([2, 1], [0, 1, 2, 1])]
    return {
        "infix": [infix(x) for x in (None, bit, (bit, None), (None, (bit, bit)), ((None, bit), bit))],
        "masked": [masked([list(range(k)) for k in sizes], mask) for sizes, mask in tiny],
        "pattern": [pattern(frame, data) for frame, data in tiny],
    }


def example(consumer, stream):
    args, xs = stream
    if consumer == "runs":
        changes = sum(a != b for a, b in pairwise([4, *xs]))
        return args, (nat(xs[-1] if xs else 4), nat(changes))
    if consumer in ("flags", "end"):
        tail = [3, 2, 1][: len(xs) % 4]
        body = [int(x == 2) for x in xs] if consumer == "flags" else xs + [0, 0]
        return (*args, nats(tail)), nats(body + tail)
    return args, nats([x for x in reversed(xs) if x != 2] + [3])


def cases():
    if sha256((HERE / "streams.disp").read_bytes()).hexdigest() != SHARED:
        raise ValueError("shared definitions changed")
    small = short_streams()
    result = []
    for p, c in product(PRODUCERS, CONSUMERS):
        name, text = source(p, c)
        if (HERE / f"{name}.disp").read_text() != text:
            raise ValueError(f"changed caller {name}")
        result.append(
            Case(
                name,
                c,
                f"{PRODUCERS[p][2].capitalize()}, {CONSUMERS[c][2]}",
                [example(c, stream) for stream in small[p]],
                [(n, *example(c, streams(p, n))) for n in (32, 1024)],
            )
        )
    return result


if __name__ == "__main__":
    for p, c in product(PRODUCERS, CONSUMERS):
        name, text = source(p, c)
        with (HERE / f"{name}.disp").open("x") as new:
            new.write(text)
