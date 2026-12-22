"""Independent oracles. The optimizer only gets the source path and entry."""

import itertools
from random import Random

from trees import Case, nat, nats, sequence, unary

MARK = (None,)
LISTS = [[], [0], [3, 1, 0], [2, 2, 2, 0, 0], [1, 0, 1, 0]]
ROWS = [[], [[]], [[], [1]], [[0, 2], [], [1], [3, 0]]]


def values(n):
    rng = Random(1911 + n)
    return [rng.randrange(4) for _ in range(n)]


def rows(n):
    rng = Random(394 + n)
    return [[rng.randrange(3) for _ in range(rng.randrange(4))] for _ in range(n)]


def comb(n, right=False):
    x = MARK
    for i in range(n):
        y = None if i % 3 == 1 else MARK
        x = (y, x) if right else (x, y)
    return x


def balanced(depth):
    layer = [None if i % 7 < 3 else MARK for i in range(2**depth)]
    while len(layer) > 1:
        layer = list(zip(layer[::2], layer[1::2], strict=True))
    return layer[0]


def traverse(tree):
    leaves, turns, postfix = [], [], []
    todo = [(tree, 0)]
    while todo:
        node, d = todo.pop()
        if d < 0:
            postfix.append(2)
        elif not node or len(node) == 1:
            flag = int(bool(node))
            leaves.append(flag)
            turns.append(d)
            postfix.append(flag)
        else:
            todo.extend([(None, -1), (node[1], d + 1), (node[0], d)])
    return leaves, turns, postfix


def branching(name, description, answer):
    def example(x):
        return (x,), answer(*traverse(x))

    checks = [None, MARK, (MARK, None), (None, (MARK, MARK)), balanced(3), comb(7, True), comb(6)]
    workloads = [
        (32, comb(32)),
        ("balanced", balanced(10)),
        ("right", comb(64 if name == "right_turns" else 1024, True)),
        (2048, comb(2048)),
    ]
    return Case(
        name,
        "branching",
        description,
        [example(x) for x in checks],
        [(n, *example(tree)) for n, tree in workloads],
    )


def classify(xss):
    xs = [x for row in xss for x in row]
    return sequence(map(nats, xss)), (nat(xs.count(0)), nat(len(xs) - xs.count(0)))


def log_spine(tree):
    node, path = tree, []
    while node:
        path.append(int(bool(node[-1])))
        node = node[0]
    return tree, nats(path)


def message(xs):
    keys = [v for x in reversed(xs) for v in (1, x + 1)]
    payload = [v for x in xs for v in (0, x)]
    return nats(xs), nats(keys + payload + [0])


def digest():
    def example(xs, marker):
        data = [c + 1 for x in xs for c in (x, marker)]
        return (nats(xs), nat(marker)), (nats(data), nat(len(data)))

    return Case(
        "digest",
        "combined",
        "Packet contents and length with caller-supplied marker",
        [example(xs, i % 3) for i, xs in enumerate(LISTS)],
        [(n, *example(values(n), 2)) for n in (32, 1536)],
    )


def cases():
    return [
        branching("fringe", "Read the terminal node kinds in order", lambda leaves, _, __: nats(leaves)),
        branching(
            "leaf_codes",
            "Encode terminal kinds on a stack with a sentinel",
            lambda leaves, _, __: nats(
                [v for bit in reversed(leaves) for v in ([1, 2] if bit else [1])] + [0]
            ),
        ),
        branching(
            "right_turns",
            "Count right turns to each terminal, last terminal first",
            lambda _, turns, __: nats(reversed(turns)),
        ),
        branching(
            "trimmed",
            "Count occupied tips after pruning empty right children",
            lambda leaves, _, __: nat(sum(leaves)),
        ),
        branching(
            "postfix", "Serialize a binary expression in postfix order", lambda _, __, tokens: nats(tokens)
        ),
        unary(
            "half_minutes",
            "numeric",
            "Convert a sum of durations to half-minute units",
            lambda xs: (nats(xs), nat(2 * sum(xs))),
            LISTS,
            values,
        ),
        unary(
            "collisions",
            "numeric",
            "Count equal adjacent values including overlapping runs",
            lambda xs: (nats(xs), nat(sum(a == b for a, b in itertools.pairwise(xs)))),
            LISTS,
            values,
        ),
        unary("bins", "numeric", "Count zero and nonzero cells in a ragged matrix", classify, ROWS, rows),
        unary(
            "packing",
            "numeric",
            "Pack each pair of units in three slots and a singleton in two",
            lambda n: (nat(n), nat((3 * n + 1) // 2)),
            [0, 1, 2, 3, 8],
            int,
        ),
        unary(
            "ledger",
            "accumulated",
            "Running total with a base charge and per-item fee",
            lambda xs: (nats(xs), nat(2 + len(xs) + sum(xs))),
            LISTS,
            values,
        ),
        unary(
            "ranges",
            "accumulated",
            "Append interval endpoints after an origin marker",
            lambda xs: (nats(xs), nats([0] + [v for x in xs for v in (x, x + 1)])),
            LISTS,
            values,
        ),
        unary(
            "alternates",
            "accumulated",
            "Collect every other row with a final partial stride",
            lambda xss: (sequence(map(nats, xss)), nats(x for row in xss[::2] for x in row)),
            ROWS,
            rows,
        ),
        unary(
            "spine",
            "accumulated",
            "Log occupied side branches while descending the left spine",
            log_spine,
            [None, MARK, (None, None), comb(5), balanced(3)],
            comb,
        ),
        unary(
            "packet",
            "combined",
            "Header folded onto another traversal's encoded payload",
            message,
            LISTS,
            values,
            (32, 1280),
        ),
        digest(),
        unary(
            "stream",
            "combined",
            "Feed the result of a framed stream back through the encoder",
            lambda xs: (nats(xs), nats(v for x in xs for v in (1, 1, 1, x))),
            LISTS,
            values,
            (32, 1280),
        ),
        unary(
            "drift",
            "control",
            "Nonassociative concatenation increments old entries",
            lambda xs: (nats(xs), nats(reversed([i + x for i, x in enumerate(xs)]))),
            LISTS,
            values,
            (8, 72),
        ),
        unary(
            "bump",
            "control",
            "Single-pass map with no binary helper",
            lambda xs: (nats(xs), nats(x + 1 for x in xs)),
            LISTS,
            values,
        ),
        unary(
            "linear",
            "control",
            "Concatenate a bounded prefix with the recursive result",
            lambda xs: (nats(xs), nats(v for x in xs for v in (0, x))),
            LISTS,
            values,
        ),
        unary(
            "reverse",
            "control",
            "Ordinary reverse already covered by a built-in tactic",
            lambda xs: (nats(xs), nats(reversed(xs))),
            LISTS,
            values,
        ),
    ]
