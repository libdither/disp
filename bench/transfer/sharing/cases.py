"""Independent programs for the frozen compiler with sharing.

Train and validate on the same eight examples. No changes to search or
the history, no input from a benchmark during optimization. Compare all
six configurations. Look for two native wins over one fresh attempt and
plain compilation in each of two consumer profiles. Those profiles must
be absent from training, validation, the earlier distance grid and the
previous challenge, and at least two bits from the development examples
used to learn or promote equations. Report wins over four attempts and
whole-process wins separately. Keep both boundary tasks unchanged.
Require complete output checks, no timeout and no material regression
against the ordinary compiler on the primary inputs. These eight sources
are new, written with knowledge of the mechanisms. Count replays separately.
"""

from itertools import chain
from random import Random

from trees import Case, nat, nats, sequence


def word_count(shape):
    todo, width = [shape], 0
    while todo:
        node = todo.pop()
        if node is None:
            width += 1
        elif len(node) == 1:
            width += 3
        else:
            width += 1
            todo.extend(node)
    init, total = width % 2, 2
    return (shape, (nat(init), nat(total))), (
        nat((width + init) % 2),
        nat(total + (width + init) // 2),
    )


def structure(n):
    tree = None
    rng = Random(912 + n)
    for i in range(n):
        tag = (None,) if rng.randrange(2) else None
        tree = (tree, tag) if i % 5 == 0 else (tag, tree)
    return tree


def chunks(n):
    rng = Random(344 + n)
    return [[rng.randrange(4) for _ in range(rng.randrange(5))] for _ in range(n)]


def counts(xs):
    mark = len(xs) % 3
    fields = list(chain.from_iterable(xs))
    total = len(fields) + len(xs)
    missing = fields.count(0) + len(xs) * (mark == 0)
    return (sequence(map(nats, xs)), nat(mark), (nat(1), nat(0))), (
        nat(total + 1),
        nat(missing),
    )


def edits(ab):
    xs, changes = ab
    extra = [3, 0]
    values = [y or x for x, y in zip(xs, changes, strict=False)]
    return (nats(xs), nats(changes), nats(extra)), nats(values[::-1] + extra)


def pairs(n):
    rng = Random(444 + n)
    return [rng.randrange(4) for _ in range(n)], [
        rng.randrange(4) for _ in range(n - n // 7)
    ]


def clip(xs):
    groups = [xs[i : i + 3] for i in range(0, len(xs), 3)]
    stream = [row for group in groups for row in [*group, []]]
    result = [row[1:] if row else [0] for row in stream]
    extra = [[1, 2]]
    tables = sequence(sequence(map(nats, g)) for g in groups)
    return (tables, sequence(map(nats, extra))), sequence(map(nats, result + extra))


def spine(xs, end=None):
    for x in reversed(xs):
        end = x, end
    return end


def frames(xs, allow_stem=True):
    # Some rows and outer chains end in stems, which are not frame cells.
    end = (None,)
    rows = [
        spine(list(map(nat, row)), end if i % 2 else None) for i, row in enumerate(xs)
    ]
    return spine(rows, end if allow_stem and len(rows) % 2 else None)


def paths(xs):
    trail = ((None,), None)
    labels = list(map(nat, chain.from_iterable(xs)))
    return (frames(xs), trail), spine(labels, (None, trail))


def multiplex(xs):
    markers = [nat(i % 3) for i in range(len(xs) - len(xs) // 5)]
    parts = [[*map(nat, row), mark] for row, mark in zip(xs, markers, strict=False)]
    trail = (None,)
    return (frames(xs, False), spine(markers), trail), spine(
        list(chain.from_iterable(parts)), (trail,)
    )


def stop(xs):
    values = list(chain.from_iterable(xs))
    prefix = values.index(0) if 0 in values else len(values)
    return (sequence(map(nats, xs)), nat(2)), nat(2 + prefix)


def stamp(xs):
    key = ((None,), (None, None))
    labels = [x for row in xs for x in [*map(nat, row), None]]
    return (frames(xs), key), spine([(key[0], x) for x in labels], (key,))


def cases():
    tiny = [
        [],
        [[]],
        [[0, 3], [], [1]],
        [[], [2, 2, 2], []],
        [[3, 0], [1, 3], [2, 1], [0], []],
    ]
    shapes = [None, (None,), (None, None), ((None,), (None, None)), structure(4)]
    changes = [([], []), ([1], []), ([], [2]), ([2, 3], [0, 1, 2]), ([1, 0, 2], [0, 2])]

    def program(name, group, description, f, small=tiny, workload=chunks, large=768):
        return Case(
            name,
            group,
            description,
            list(map(f, small)),
            [(n, *f(workload(n))) for n in (32, large)],
        )

    return [
        program(
            "packed_words",
            "counts",
            "Pack a variable-width tree into two-bit words",
            word_count,
            shapes,
            structure,
        ),
        program(
            "empty_fields",
            "counts",
            "Count all fields and missing fields in newest-first pages",
            counts,
        ),
        program(
            "decode_edits",
            "map",
            "Apply nonzero edits in reverse order",
            edits,
            changes,
            pairs,
            1024,
        ),
        program(
            "clip_rows", "map", "Strip headers and mark blank rows across tables", clip
        ),
        program(
            "gather_paths",
            "frames",
            "Collect labels along paths with irregular endings",
            paths,
        ),
        program(
            "pair_frames",
            "frames",
            "Interleave frames with a shorter stream of markers",
            multiplex,
        ),
        program(
            "stop_at_gap",
            "boundary",
            "Stop at a gap even if later batches have data",
            stop,
        ),
        program(
            "watermark",
            "boundary",
            "Stamp every record with part of the original key",
            stamp,
        ),
    ]
