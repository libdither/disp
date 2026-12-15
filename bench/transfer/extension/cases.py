"""Transfer of a numeric equation to sequences and arbitrary tree contexts."""

from itertools import chain
from random import Random

from trees import Case, nat, nats, sequence, unary

SMALL = [[], [[]], [[], [2, 1]], [[1], [], [2, 0, 3]], [[3, 1, 0], [1]]]


def chunks(n, seed=14):
    rng = Random(n + seed)
    return [[rng.randrange(4) for _ in range(rng.randrange(13))] for _ in range(n)]


def rows(parts):
    return sequence(map(nats, parts))


def flat(parts):
    return list(chain.from_iterable(parts))


def scenario(name, group, description, example, sizes=(32, 1280)):
    return Case(
        name, group, description, [example(x) for x in SMALL], [(n, *example(chunks(n))) for n in sizes]
    )


def footer(parts):
    tail = [1, 2, 3]
    return (rows(parts), nats(tail)), nats(flat(parts) + [0] + tail)


def batch_pairs(parts):
    def tagged(values):
        return [(nat(i % 3), nat(x)) for i, x in enumerate(values)]

    events = list(map(tagged, parts))
    return sequence(map(sequence, events)), sequence(flat(events) + [(None, nat(1)), (None, None)])


def deal(parts):
    other = chunks(len(parts) - len(parts) // 8, 731)
    interleaved = list(chain.from_iterable(zip(parts, other)))
    return (rows(parts), rows(other), nats([0, 1])), nats(flat(interleaved) + [1, 0, 1])


def path(parts):
    # An irregular tree of paths terminating in a stem, rather than a list of numbers.
    leaves = [[(nat(x), None) if x else (None,) for x in row] for row in parts]
    node = (None,)
    for row in reversed(leaves):
        node = (sequence(row), node)
    parent = ((None,), None)
    out = (parent,)
    for x in reversed(flat(leaves)):
        out = x, out
    return (node, parent), out


def cases():
    return [
        scenario("footer", "segments", "Reserve a checksum slot before a caller's footer", footer),
        unary(
            "separated",
            "segments",
            "Skip empty fields and emit distinct field and record separators",
            lambda parts: (rows(parts), nats(flat([row + [0] for row in parts if row]) + [1, 2])),
            SMALL,
            chunks,
            (32, 1280),
        ),
        unary(
            "batch_pairs",
            "segments",
            "Append checkpoint and end events to tagged batches",
            batch_pairs,
            SMALL,
            chunks,
            (32, 1024),
        ),
        scenario("alternating", "context", "Deal rows from two sources before a custom trailer", deal),
        scenario(
            "offsets",
            "context",
            "Number each block from a supplied offset",
            lambda parts: (
                (rows(parts), nat(2)),
                nats(flat([row + [i + 2] for i, row in enumerate(parts)]) + [0]),
            ),
            (16, 128),
        ),
        scenario("leaves", "context", "Join tree paths and put a parent link at the end", path),
        unary(
            "escape",
            "retention",
            "Encode each item of reversed rows with an escape prefix",
            lambda parts: (rows(parts), nats([v for x in flat(reversed(parts)) for v in (1, x)] + [0])),
            SMALL,
            chunks,
            (32, 768),
        ),
        unary(
            "quotes",
            "retention",
            "Change each byte and add a single terminator",
            lambda parts: (rows(parts), nats([x + 1 for x in flat(parts)] + [1, 1])),
            SMALL,
            chunks,
            (32, 1280),
        ),
    ]
