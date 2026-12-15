"""Final transfer test after the base-case indicator regressed on two programs.

Use the original twelve training/validation graphs. A producer either forwards
its state unchanged in recursive calls, or uses it some other way. The first
six programs pair operations whose base cases *both* modify the state and
whose readers look identical under the previous eight structural tests.
Three areas, including forward and backward traversals. No further fitting.

Credit a double rewrite only for two different checked equations, two
attempts, an unseen feature combination (at least one site), agreement with
exhaustive search, and a strict site gain over both prior selectors on these
same inputs. Require four of six including two complete areas. Also require
the original 117 optimized graphs to survive, and the last two programs to
decline the dependent site but still solve the independent one. Keep every
failure. Separately score speed against ordinary builds, previous training,
one and ten fresh attempts and both selector ablations. Use 12/15, 1.20x
on each physical core; report native and process separately. Compare to
51, full enumeration, a fixed stored inventory and the legacy ledger too.
"""

from random import Random

from trees import Case, nat, nats, sequence


def flag(value):
    return None if value else (None,)


def joined(values, sep):
    return sequence([sep] + [a for item in values for a in (item, sep)])


def example(name, n, seed):
    rng = Random(seed)
    codes = [rng.randrange(4) for _ in range(n)]
    xs = list(map(nat, codes))
    mark = (None,)
    if name == "revisions":
        changes = [v for i, v in enumerate(xs) if v != (xs[i + 1] if i + 1 < n else None)]
        return (sequence(xs),), (joined(xs, mark), sequence([None, *reversed(changes)]))
    if name == "tolls":
        free = [0] + [n - i for i in reversed(range(n)) if not codes[i]]
        return (nat(n), sequence(xs)), (
            joined([a for a in xs if a], None),
            sequence(flag(b == a + 1) for a, b in zip(free, free[1:])),
        )
    if name == "alarms":
        out = [a for count in codes if count for a in ([None] * count + [mark])]
        hours = [flag(i < 2) for i in range(n, 0, -2)]
        return (nat(n), sequence(xs)), (sequence([*out, mark, mark]), sequence([*hours, flag(True)]))
    if name == "decisions":
        path = [rng.randrange(2) for _ in codes]
        tree = mark
        labels = [mark]
        choices = []
        for i in reversed(range(n)):
            if codes[i] <= 1:
                side = None if codes[i] == 0 else mark
                leaves = [side]
            else:
                side = (mark, None) if codes[i] == 2 else (None, mark)
                leaves = list(side)
            if path[i]:
                choices.append(flag(len(leaves) > 1))
                tree = (side, tree)
                labels = leaves + labels
            else:
                choices.append(flag(len(labels) > 1))
                tree = (tree, side)
                labels.extend(leaves)
        order = sequence([a for v in reversed(labels) for a in ((mark,), v)])
        return (tree, nats(path)), (order, sequence([flag(False), *choices]))

    parts = [[nat(rng.randrange(4)) for _ in range(w)] for w in codes]
    stream = sequence(sequence(p) for p in parts)
    if name == "offsets":
        out = []
        empty = (None, flag(False))
        for i, p in enumerate(parts):
            out.extend((label, flag(i + 1 < n)) for label in p)
            out.append(empty)
        return (stream,), (sequence([*out, empty]), sequence([*(flag(not p) for p in parts), flag(True)]))
    if name == "provenance":
        refs = []
        for part in parts:
            link = None
            for i in range(len(part), 0, -1):
                link = ((sequence(part[i:]), link), None)
            refs.append(link)
        flat = [a for p in parts for a in [*p, None]]
        return (stream,), (sequence([*flat, mark]), sequence([*refs, None]))
    footer = [nat(seed % 4)]
    if name == "blocks":
        words = [a for p in parts for a in [*p, None]]
        first = [p[0] for p in parts if p]
        return (stream, sequence(footer)), (sequence([*words, mark, *footer]), sequence([*first, None]))
    if name == "tokens":
        kinds = [nat(rng.randrange(3)) for _ in parts]
        expr = sequence((sequence(p), k) for p, k in zip(parts, kinds, strict=True))
        tokens = [a for p in parts for a in [*p, mark]]
        classes = [k for k in kinds if k]
        return (expr, sequence(footer)), (sequence([*tokens, None, *footer]), sequence([*classes, None]))
    raise ValueError(name)


PROGRAMS = [
    ("revisions", "edits", "Version history and changes", 1280),
    ("blocks", "edits", "Paragraphs and chapter initials", 1280),
    ("tolls", "time", "Receipts and consecutive holidays", 1280),
    ("alarms", "time", "Bell codes and final hours", 1280),
    ("decisions", "trees", "In-order choices and path shapes", 512),
    ("tokens", "trees", "Expression tokens and keyword classes", 512),
    ("provenance", "dependent", "Column back-references", 768),
    ("offsets", "dependent", "Labels with links to the next row", 768),
]


def cases():
    return [
        Case(
            name,
            group,
            description,
            [example(name, n, 49361 + n) for n in (0, 1, 2, 3, 5, 9)],
            [(n, *example(name, n, 67391 + n)) for n in (16, size // 4, size)],
        )
        for name, group, description, size in PROGRAMS
    ]
