"""New transfer cases after adding observable-state proofs and a learned selector.

Use the fixed controls and scoring in PROTOCOL.md and EXTENSION.md. No change to
the search grammar, history or learner after compilation starts. The old cohorts
and the scanner are now development data for this compiler. Only these twelve
new programs test a fresh transfer claim.

Look for at least two equal-budget native wins in each of two families, as
before. In addition, look for two wins against four fresh attempts in the
additional family. Check for retention on all three programs using the original
equation. Require the resulting code to match or beat the previous history
there. Both boundary cases must keep the original answers and decline the
unsafe projection. Separate controls for the observable-state transformation
and equation learning are the original compiler and cold one-trial search.
"""

from itertools import chain
from random import Random

from trees import Case, nat, nats, sequence, unary

ROWS = [[], [[]], [[], [1, 3]], [[2, 1], [], [3]], [[0, 1], [3], [1, 0, 1]]]
LISTS = [[], [0], [2, 0], [0, 1, 3], [1, 2, 0, 2, 1]]
END = (None,)


def numbers(n):
    rng = Random(n + 128)
    return [rng.randrange(4) for _ in range(n)]


def parts(n):
    rng = Random(n + 9931)
    return [[rng.randrange(4) for _ in range(rng.randrange(9))] for _ in range(n)]


def rows(xss):
    return sequence(map(nats, xss))


def flat(xss):
    return list(chain.from_iterable(xss))


def branch(name, group, description, convert):
    def example(xs):
        tree = None if not xs[0] else END
        for x in xs[1:]:
            tree = tree, (END if x else None)
        return (tree,), convert([int(bool(x)) for x in xs])

    return Case(
        name,
        group,
        description,
        [example(xs) for xs in ([0], [1], [0, 0], [1, 0, 1], [0, 1, 2, 1, 0])],
        [(n, *example(numbers(n))) for n in (32, 1536)],
    )


def with_args(name, group, description, example, small=ROWS, inputs=parts, sizes=(32, 1280)):
    return Case(
        name, group, description, list(map(example, small)), [(n, *example(inputs(n))) for n in sizes]
    )


def two_counts(xss):
    n = 1 + len(flat(xss))
    return rows(xss), (nat(n), nat(1 + 2 * n))


def quota(xss):
    limit = len(xss) * 3 // 4
    suffix = [1, 2, 3]
    return (rows(xss), nat(limit), nats(suffix)), nats(flat(xss[:limit]) + [2] + suffix)


def terminated(xss):
    return (rows(xss), nats([2])), nats(flat([[0] + row for row in xss])[1:] + [3, 2])


def tables(xss):
    batches = [[r[:1], r[1:]] if r else [] for r in xss]
    totals = [1, 2, 3]
    return (sequence(map(rows, batches)), nats(totals)), rows(flat(batches) + [[], totals])


def edge_list(xs):
    return sequence((nat(x), nat(x + 1)) for bit in xs for x in ([1] if bit else [0, 1]))


def cases():
    return [
        branch(
            "events_seen",
            "projected",
            "Count occupied tips and discard the depth log",
            lambda xs: nat(sum(xs)),
        ),
        unary(
            "audit_trail",
            "projected",
            "Read a nested audit field without the raw history or count",
            lambda xs: (nats(xs), nats(y for x in xs if x for y in (2, x + 1))),
            LISTS,
            numbers,
            (32, 1280),
        ),
        with_args(
            "billable",
            "projected",
            "Compute billed units without the running usage history",
            lambda xs: ((nats(xs), nat(3)), nat(1 + 2 * (sum(xs) + len(xs) + 3))),
            LISTS,
            numbers,
            (32, 1024),
        ),
        unary(
            "counts",
            "projected",
            "Keep both counters and discard the payload",
            two_counts,
            ROWS,
            parts,
            (32, 640),
        ),
        with_args(
            "bounded", "additional", "Decode up to a quota before appending a supplied footer", quota
        ),
        with_args(
            "records",
            "additional",
            "Insert separators only between records, then close the stream",
            terminated,
        ),
        with_args("columns", "additional", "Batch tables with an empty row before totals", tables),
        branch("edges", "original", "Turn flags in a tree into intervals", edge_list),
        with_args(
            "labelled",
            "original",
            "Turn reversed blocks into individual label rows",
            lambda xss: ((rows(xss), nat(2)), rows([[x, 0] for x in [2] + flat(reversed(xss))])),
            sizes=(32, 768),
        ),
        unary(
            "compact_log",
            "original",
            "Compute two slots per entry of a reversed log",
            lambda xss: (rows(xss), nat(2 * len(flat(xss)))),
            ROWS,
            parts,
            (32, 768),
        ),
        unary(
            "dependence",
            "boundary",
            "The observed field needs the previous value of the other field",
            lambda xs: (nats(xs), nat(0 if not xs else 2 if len(xs) == 1 else xs[-2] + 1)),
            LISTS,
            numbers,
        ),
        unary(
            "full_state",
            "boundary",
            "Both the log and the count escape",
            lambda xs: (nats(xs), (nats(x + 1 for x in xs), nat(len(xs)))),
            LISTS,
            numbers,
        ),
    ]
