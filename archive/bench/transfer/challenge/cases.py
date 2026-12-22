"""A fresh holdout after changing only the argument order in reified proofs.

Use the same validated history and original six controls. No more changes
to the compiler or training data. Include all nine tasks. Three use a
conditional accumulator, three add a final element, one builds flags in
forward order, two tempt invalid equations. The author knows the grammar.
Each task uses its own definitions. Hamming distance is measured to every
consumer in training and validation, including the second round.

Require two or more equal-budget native wins in each of two different
consumer profiles at least two bits from the nearest training example.
Require at least two wins over four fresh attempts. Require exact outputs
for every binary and preservation of both boundary cases. Report process
time, failures, proof cost and earlier-history comparisons separately. Do
not combine these counts with the previous studies or regression replays.
"""

from itertools import chain, pairwise
from random import Random

from trees import Case, nat, nats, sequence, unary


def numbers(n):
    rng = Random(614 + n)
    return [rng.randrange(4) for _ in range(n)]


def rows(n):
    rng = Random(905 + n)
    return [[rng.randrange(4) for _ in range(rng.randrange(7))] for _ in range(n)]


def matrix(xs):
    return sequence(map(nats, xs))


def layovers(stops):
    return nats(stops), nat(sum(x == y for x, y in pairwise(stops)))


def corrections(prior, latest):
    changed = [y for x, y in zip(prior, latest, strict=False) if x != y]
    return (nats(prior), nats(latest)), nats(changed)


def quiet(groups):
    log = list(chain.from_iterable([0, *row] for row in reversed(groups)))
    elapsed = list(reversed(log)).index(2) if 2 in log else len(log)
    return (matrix(groups), nat(0)), nat(elapsed)


def fallback(strings):
    blank = [1, 3]
    tail = [2, 0]
    text = list(chain.from_iterable(row or blank for row in strings))
    return (matrix(strings), nats(blank), nats(tail)), nats(text + [2, 1] + tail)


def directory(pieces):
    root, sep, tail = 2, 1, [1, 2, 0]
    path = list(chain.from_iterable(row + [sep] for row in pieces))
    return (matrix(pieces), nat(root), nat(sep), nats(tail)), nats(
        path + [root, 0] + tail
    )


def logbook(sections):
    pages = [[row[:2], row[2:]] if row else [] for row in sections]
    appendix = [[2, 1], [], [0]]
    start = 2
    book = [row for i, page in enumerate(pages, start) for row in ([[i]] + page)]
    return (sequence(map(matrix, pages)), nat(start), matrix(appendix)), matrix(
        book + [[]] + appendix
    )


def layout(n):
    rng = Random(154 + n)
    tree = None
    for _ in range(n):
        bit = (None,) if rng.randrange(2) else None
        tree = (bit, tree) if rng.randrange(4) == 0 else (tree, bit)
    return tree


def slots(tree):
    stack, flags = [tree], []
    while stack:
        node = stack.pop()
        if node is None:
            flags.extend([1, 1])
        elif len(node) == 1:
            flags.append(0)
        else:
            stack.extend(reversed(node))
    return (tree, nats([3])), nats(flags + [3])


def stuffed(blocks):
    tail = [1]
    return (matrix(blocks), nats(tail)), nats(
        [v for row in blocks for x in row for v in (x, x)] + [2] + tail
    )


def moving(xs):
    shifted = [i + x for i, x in enumerate(xs)]
    return nats(xs), nats(x for x in shifted if x != 1)


def cases():
    tiny = [[], [1], [0, 0], [2, 3, 1, 1], [2, 2, 2, 1, 1]]
    blocks = [[], [[]], [[1], [], [2]], [[], [0, 2, 1], [2], []], [[3, 1], [1, 0, 1]]]
    trees = [None, (None,), ((None,), None), (None, (None, None)), layout(7)]

    def table(name, family, description, f, large=1024):
        return Case(
            name,
            family,
            description,
            list(map(f, blocks)),
            [(n, *f(rows(n))) for n in (32, large)],
        )

    return [
        unary(
            "layovers",
            "accumulate",
            "Count adjacent stops at the same station",
            layovers,
            tiny,
            numbers,
            (32, 1280),
        ),
        Case(
            "corrections",
            "accumulate",
            "Keep the new values at changed positions in a shared prefix",
            [corrections(x, y) for x, y in zip(tiny, reversed(tiny), strict=True)],
            [(n, *corrections(numbers(n), numbers(7 * n // 8))) for n in (32, 1024)],
        ),
        table(
            "quiet_time",
            "accumulate",
            "Elapsed slots since the last alarm in newest-first logs",
            quiet,
        ),
        table(
            "fallback_text",
            "finalize",
            "Fill missing text fragments before closing a record",
            fallback,
        ),
        table(
            "directory",
            "finalize",
            "Qualify path components and add a terminated root",
            directory,
        ),
        table(
            "logbook",
            "finalize",
            "Number batches of rows and close the book before its appendix",
            logbook,
            160,
        ),
        Case(
            "free_slots",
            "forward",
            "Mark both free slots in every unoccupied terminal",
            list(map(slots, trees)),
            [(n, *slots(layout(n))) for n in (32, 1280)],
        ),
        table(
            "stuffed",
            "boundary",
            "Repeat every byte before writing a final marker",
            stuffed,
        ),
        unary(
            "moving_key",
            "boundary",
            "Remove ones after adding the position to each key",
            moving,
            tiny,
            numbers,
            (8, 96),
        ),
    ]
