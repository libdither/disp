"""Test transfer beyond the first ten equations without changing the optimizer.

We saw the two fitting ranks (21, 51) and the two misses in 'development'.
The compiler and the isolated and mixed ledgers are frozen. Six fresh programs
in three areas vary the consumer or seed, producer recursion, data domain and
caller. Two further programs deliberately collide with old consumer features.
Two consumers use the field that would be discarded. Keep both early misses.

Count at least four wins on both physical cores across two areas with both
members winning, both equations represented, against plain, prior history
and ten fresh tries. Use the larger input, median paired speedup >=1.20
and >=12/15 faster for each reference. Score native time and whole process
separately. Require a fresh graph, replayed proof, no fitting profile for
the six primary cases, and agreement on all outputs. Both near misses must
stay unchanged. Report all cases, the two collisions separately, plus a
51-attempt control chosen with hindsight and unrestricted enumeration.
"""

from random import Random

from trees import Case, nat, nats, sequence


def sequence_with(xs, tail):
    for x in reversed(xs):
        tail = x, tail
    return tail


def example(name, n, seed):
    rng = Random(seed)
    values = [rng.randrange(4) for _ in range(n)]
    xs = nats(values)
    marker = nat(seed % 3)
    if name == "followers":
        letter = seed % 4
        out = [values[i + 1] if i + 1 < n else 0 for i, x in enumerate(values) if x == letter]
        return (xs, nat(letter)), nats(out)
    if name == "digraphs":
        pairs = [(nat(values[i]), nat(values[i + 1] if i + 1 < n else 0)) for i in range(0, n, 2)]
        return (xs,), sequence([(None, None), *reversed(pairs)])
    if name == "checkpoints":
        return (nat(n), marker), sequence_with(list(map(nat, range(n, 0, -2))), marker)
    if name == "departures":
        open_times = [nat(n - i) for i, x in enumerate(values) if x == 0]
        return (nat(n), xs, marker), sequence_with(open_times[::-1], marker)
    if name in ("breadcrumbs", "spine"):
        # Construct a tree with the requested spine, plus nontrivial branches
        # on alternating sides. Build the answer from the saved construction path.
        path = nats([x % 2 for x in values])
        node = (marker,)
        ancestors = []
        for i in reversed(range(n)):
            side = (nat(i % 3), (marker,))
            node = (side, node) if name == "breadcrumbs" and values[i] % 2 else (node, side)
            ancestors.append(node)
        if name == "spine":
            return (node, marker), (None, sequence_with(ancestors, marker))
        return (node, path), sequence_with(ancestors[::-1], (path,))
    if name == "sections":
        doc = [(nat(x), nat(i % 3)) for i, x in enumerate(values)]
        return (sequence(doc), marker), sequence_with([a for a, _ in doc], marker)
    if name == "recent_pairs":
        new = [rng.randrange(4) for _ in range(n)]
        updated = [(nat(x), nat(y)) for x, y in zip(values, new, strict=True) if x != y]
        return (xs, nats(new)), sequence(reversed(updated))
    if name == "flags":
        return (xs,), sequence(None if x else (None,) for x in values)
    if name == "traceback":
        items = [(nat(i % 3), nat(x)) if x else None for i, x in enumerate(values)]
        return (sequence(items),), sequence(x[0] if x else None for x in reversed(items))
    if name == "contents":
        return (xs,), nats([*values, 0])
    if name == "recent":
        return (xs,), nats(values[::-1])
    raise ValueError(name)


def cases():
    groups = {
        "suffixes": (2048, {"followers": "Tokens after a match", "digraphs": "Read pairs in reverse order"}),
        "schedules": (
            512,
            {"checkpoints": "Count back by two", "departures": "Available times in ascending order"},
        ),
        "trees": (384, {"breadcrumbs": "Ancestor trail for a path", "spine": "Return up the left edge"}),
        "collisions": (2048, {"sections": "List section titles", "recent_pairs": "Recent changes first"}),
        "dependent": (2048, {"flags": "Which entries have children?", "traceback": "Read previous keys"}),
        "development": (2048, {"contents": "Tagged values", "recent": "Untagged keys in reverse"}),
    }
    return [
        Case(
            name,
            group,
            caption,
            [example(name, n, 1009 + n) for n in (0, 1, 2, 3, 5, 9)],
            [(n, *example(name, n, 32171 + n)) for n in (16, large // 4, large)],
        )
        for group, (large, programs) in groups.items()
        for name, caption in programs.items()
    ]
