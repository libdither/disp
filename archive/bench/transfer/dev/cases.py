"""Unscored end-to-end checks used to develop the harness."""

from trees import nats, sequence, unary


def paired(xs):
    words = [c for x in xs for c in (1, x, 0)]
    marked = [c for x in reversed(words) for c in (1, x)] + [0]
    return nats(xs), (nats(words), nats(marked))


def chunks(xss):
    return sequence(map(nats, xss)), nats(c for xs in xss for c in xs)


def cases():
    return [
        unary(
            "paired",
            "dev",
            "Two consumers of a single output",
            paired,
            [[], [0], [2, 0, 1]],
            lambda n: [i % 3 for i in range(n)],
            (8, 128),
        ),
        unary(
            "chunks",
            "dev",
            "Left-associated flatten",
            chunks,
            [[], [[]], [[1], [], [0, 2]]],
            lambda n: [[0, i % 2] for i in range(n)],
            (8, 128),
        ),
    ]
