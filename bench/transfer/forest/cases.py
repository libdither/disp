"""A deliberate shift from linear annotations to overlapping branching recursion.

Keep the frozen six-equation history, the selected tree I/O and the choices
of compiler functions learned on a previous source revision. Each of the
first six programs asks about state labels without opening the alternatives.
The last two need information inside a branch. Keep every failure.
New graph identities required. Evaluate each executable from bytes, with
15 balanced pairs per size per core, checking the entire answer.

Require wins over both ten fresh attempts and the ordinary build with the
same I/O on at least four of the first six, including two complete groups.
Use whole processes including startup and I/O, 1.20x paired median and
12/15 faster on both cores. Also compare to fresh 51 and to checking the
five relevant stored laws, and require byte-identical results when changing
just the optimizer's native compiler functions. Keep the controls and the
small sizes. Report compilation, training, execution and audit separately.
The earlier experiments motivated this favorable regime. It is a stress
test of an unused part of a data structure, not a random sample.
"""

from random import Random

from trees import Case, nat, sequence

PROGRAMS = (
    ("word_heads", "tokens", "Marked word initials", 27),
    ("after_breaks", "tokens", "Following characters in reverse", 27),
    ("finish_order", "trips", "Milestones closest first", 34),
    ("itinerary", "trips", "A route of short and long moves", 34),
    ("open_questions", "ballots", "Unresolved questions in arrival order", 19),
    ("vote_changes", "ballots", "Transitions between votes", 19),
    ("two_ahead", "dependent", "Symbol after a two-character token", 12),
    ("can_skip", "dependent", "Does a long move leave more to travel?", 13),
)


def example(name, n, seed):
    rng = Random(seed)
    values = [rng.randrange(5) for _ in range(n)]
    if n and name == "after_breaks":
        values[0] = 0
    if n and name == "open_questions":
        values[0] = 1 + rng.randrange(4)
    xs = [nat(v) for v in values]
    stream = sequence(xs)
    marks = [rng.randrange(2) for _ in range(n)]
    if n and name == "word_heads":
        marks[0] = 0
    flags = sequence(nat(m) for m in marks)
    if name == "word_heads":
        return (stream, flags), sequence(x for x, m in zip(xs, marks, strict=True) if not m)
    if name == "after_breaks":
        return (stream,), sequence((xs + [None])[i + 1] for i in reversed(range(n)) if not values[i])
    if name == "finish_order":
        prior = [nat(rng.randrange(4)) for _ in range(3)]
        return (nat(n), sequence(prior)), sequence([*map(nat, reversed(range(n, 0, -2))), *prior])
    if name == "itinerary":
        remaining = n
        visits = []
        while remaining > 0:
            remaining -= 3 if marks[len(visits)] else 1
            visits.append(remaining)
        return (flags, nat(n)), sequence(map(nat, [n, *visits[:-1], 0] if n else [0]))
    agenda = None
    for value in reversed(xs):
        agenda = (agenda, value)
    if name == "open_questions":
        return (agenda,), sequence([None, *(v for v in reversed(xs) if v is not None)])
    if name == "vote_changes":
        return (agenda,), sequence((old, new) for new, old in zip(xs, xs[1:] + [None]) if old != new)
    if name == "two_ahead":
        return (stream,), sequence((xs + [None, None])[2 : 2 + n])
    if name == "can_skip":
        return (nat(n),), sequence(None if k > 3 else (None,) for k in range(1, n + 1))
    raise ValueError(name)


def cases():
    return [
        Case(
            name,
            group,
            description,
            [example(name, n, 58919 + n) for n in (0, 1, 2, 3, 5, 7)],
            [(n, *example(name, n, 9389 + n)) for n in (8, large)],
        )
        for name, group, description, large in PROGRAMS
    ]


# Same size schedule on both cores, with a different stream of mixed values.
# can_skip takes only a distance. Its measurements at a given size repeat
# that input. All measurements start a fresh process.
SEED = 715496812
LIMIT = {"plain": 0, "ten": 10, "wide": 51, "fixed": 1, "inventory": 5, "learned": 1}
LEVELS = ("small", "large")
SAMPLES = 15


def requests(name, level, lane):
    size = next(n for k, _, _, n in PROGRAMS if k == name)
    rng = Random(f"{SEED}/{name}/{level}/{lane}")
    for i in range(SAMPLES):
        n = (8 if level == "small" else size) - i % 3
        yield example(name, n, rng.getrandbits(63))
