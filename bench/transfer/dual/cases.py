"""A frozen transfer test with two uses of one consumer in each program.

After investigating regressions in the earlier index study, freeze the
one-bit extension and retrain on the same twelve programs. The six new
programs come in three pairs. In each, the two uses of a single reader
need different equations, although all eight consumer features agree.
Two additional programs actually use the metadata. The optimizer must
decline just that site, while still improving the other one.

Require four of six double rewrites in two complete pairs with one
attempt per site. In each, require two kernel jobs, agreement with
unrestricted search, at least one previously unseen joint profile,
and fewer successful rewrites after projecting out just the new bit.
Also compare execution against prior training, one fresh attempt, ten
and 51 fresh attempts, ordinary compilation and a fixed inventory.
Use 12/15 and 1.20x on both physical cores, native and process separately.
Do not credit a speedup against an identical binary. Keep all failures.
"""

from random import Random

from trees import Case, nat, nats, sequence


def flag(value):
    return None if value else (None,)


def fork(tree):
    return isinstance(tree, tuple) and len(tree) == 2


def example(name, n, seed):
    rng = Random(seed)
    vals = [rng.randrange(4) for _ in range(n)]
    keys = [rng.randrange(2) for _ in vals]
    rows = [(nat(k), nat(v)) for k, v in zip(keys, vals, strict=True)]
    if name == "registry":
        return (sequence(rows), nat(seed % 2)), (
            nats(vals[::-1]),
            sequence(v for k, v in rows if k == nat(seed % 2)),
        )
    if name in ("playlist", "reported"):
        parts = []
        for i, v in enumerate(vals):
            parts.append([(nat((i + j) % 4), nat(j)) for j in range(v)])
        data = sequence(sequence(p) for p in parts)
        if name == "playlist":
            ids = [a for p in parts for a, _ in p]
            first = [p[0][0] for p in parts if p]
            return (data, nat(2)), (sequence([*reversed(ids), None, None]), sequence(first[::-1]))

        def subindex(p):
            tail = None
            for i in range(len(p), 0, -1):
                tail = ((sequence(p[i:]), tail), None)
            return tail

        return (data,), (sequence(b for p in parts for _, b in p), sequence(map(subindex, parts)))
    if name in ("outlines", "trail"):
        steps = nats(keys)
        tree = (None,)
        labels = [tree]
        visits = []
        for i in reversed(range(n)):
            aux = (None, (None,)) if vals[i] % 2 else None
            leaves = [None, (None,)] if aux else [None]
            if keys[i]:
                labels = leaves + labels
                tree = aux, tree
            else:
                labels.extend(leaves)
                tree = tree, aux
            visits.append((flag(fork(tree[0])), flag(fork(tree[1]))))
        if name == "outlines":
            return (tree, steps), (sequence(labels), sequence(a for a, _ in reversed(visits)))
        return (tree, steps), (sequence(visits), steps)
    if name == "calendar":
        return (nat(n), nats(vals)), (nats([x for x in vals if x]), nat(vals.count(0)))
    if name == "reminders":
        toggles = [x for i, x in enumerate(vals) if x != (vals[i + 1] if i + 1 < n else 0)]
        days = []
        i = 0
        while i < n:
            if vals[i] == 0:
                days.append(flag(n - i <= 2))
                i += 2
            else:
                i += 1
        return (nats(vals), nat(n)), (sequence(days), nats(toggles[::-1]))
    if name == "timestamps":
        zero = ((None, None), None)
        paths = [((zero, k), None) if k else zero for k, _ in reversed(rows)]
        return (sequence(rows),), (sequence(paths), nats(keys))
    raise ValueError(name)


def cases():
    programs = [
        ("registry", "records", "Recent writes and matching values", 1792),
        ("playlist", "records", "Queued tracks and album openers", 2048),
        ("outlines", "trees", "Leaf labels and branch directions", 768),
        ("trail", "trees", "Parent shapes and traversal order", 768),
        ("calendar", "intervals", "Booked days and free slots", 1792),
        ("reminders", "intervals", "Upcoming reminders and schedule changes", 1792),
        ("reported", "dependent", "Read page details and the nested index", 512),
        ("timestamps", "dependent", "Read the full key history", 768),
    ]
    return [
        Case(
            name,
            g,
            title,
            [example(name, n, 5081 + n) for n in (0, 1, 2, 4, 5, 7)],
            [(n, *example(name, n, 45709 + n)) for n in (16, size // 4, size)],
        )
        for name, g, title, size in programs
    ]
