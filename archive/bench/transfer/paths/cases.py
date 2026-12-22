"""Can one stored strategy choose between two proofs of the same statement?

Keep the six-equation ledger. Fit a proof choice on reminders, validate on
calendar and registry and freeze it. No input examples enter the choice.
The first six subjects have two conditional traversals in different orders.
Require both rewrites, one attempt per site, at least one new profile, and
agreement with trying both methods. Neither single method may suffice.
Require at least four such subjects in two complete pairs, including two
subjects needing different strategies for the same equation. The final
two cases combine the difficult guards or remove the decision entirely.
Time and instruction savings are separate outcomes.
"""

from random import Random

from trees import Case, nat, sequence


TASKS = (
    ("interrupts", "countdowns", "Busy windows and individual signals", 192),
    ("returns", "countdowns", "Return streaks and pending orders", 192),
    ("escapes", "cursors", "Escaped characters and run endings", 960),
    ("checkins", "cursors", "Starred locations and stops on a route", 960),
    ("tickets", "mixed", "Two-slot passes and duplicate gate codes", 192),
    ("unlocks", "mixed", "Key matches and consumed credits", 192),
    ("paired_hits", "controls", "Equality together with a long step", 192),
    ("indexes", "controls", "A single path through each loop", 192),
)
SYMBOLS = (None, (None,), (None, None), ((None,), None), (None, (None,)))


def example(name, size, seed):
    rng = Random(seed)
    xs = rng.choices(SYMBOLS, k=size)
    flags = rng.choices(SYMBOLS, k=size)
    value = rng.choice(SYMBOLS)
    count, items = nat(size), sequence(xs)
    repeated = [a == b for a, b in zip(xs, xs[1:] + [None])]

    def collect(selected, step=1, numbers=True, backward=False):
        output = []
        i = 0
        while i < size:
            if selected[i]:
                output.append(nat(size - i) if numbers else xs[i])
                i += step
            else:
                i += 1
        return sequence(output[::-1] if backward else output)

    leaves = [x is None for x in xs]
    pairs = [x is not None and len(x) == 2 for x in xs]
    equal = [x == value for x in xs]
    free = [x is None for x in flags]
    if name == "interrupts":
        return (count, items, value), (collect(pairs, 2), collect(equal))
    if name == "returns":
        return (items, count), (collect(repeated, backward=True), collect(leaves, 2, backward=True))
    if name == "escapes":
        return (items, sequence(flags)), (
            collect(free, 2, False),
            collect([not v for v in repeated], numbers=False),
        )
    if name == "checkins":
        path = None
        for x in reversed(xs):
            path = (path, x)
        return (path, value, sequence(flags)), (collect(equal, 1, False, True), collect(free, 2, False, True))
    if name == "tickets":
        return (count, items), (collect(leaves, 2), collect(repeated, numbers=False))
    if name == "unlocks":
        return (items, value, count), (
            sequence([x for x in xs if x == value] + [None]),
            collect(pairs, 2, backward=True),
        )
    if name == "paired_hits":
        return (count, items, value), collect(equal, 2)
    if name == "indexes":
        return (items, count), (items, collect([True] * size))
    raise ValueError(name)


def cases():
    return [
        Case(
            name,
            group,
            description,
            [example(name, n, 21719 + i) for i, n in enumerate((0, 1, 2, 3, 5, 7))],
            [(n, *example(name, n, 617357 + n)) for n in (12, large)],
        )
        for name, group, description, large in TASKS
    ]
