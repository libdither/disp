"""Out-of-sample test after extending the compiler to carry independent helpers.

The optimizer, proof tactics and training store are frozen before this test.
Each input describes work that can be much larger than the input and output.
Measure the generated executable, not the Python cost of preparing its inputs.
The specifications intentionally describe the expanded events. The Python
references use arithmetic, occurrence counts and first occurrences instead.

Use ordinary compilation, one and four fresh proposals per site, full search,
the six-example history and the frozen eight-example history. Rerun the
earlier single-step and intermediate chaining compilers with that same
eight-example history. Complete chains require every step certified on
proposal one, at least two different approved equations, the same ELF as
full search and at most three total attempts against at least four fresh.
The last column in each row is a boundary and cannot count as a win.

Predeclared criterion on the large input, separately on TWO CORES of the
same machine. A joint win must beat ordinary, four fresh AND the earlier
trained single-step compiler in at least 12/15 pairs at a median ratio
of 1.20 or higher. Require two such native wins per input family and two
per output group, including two at depth three. Also require three such
whole-process wins across at least two input families, all output checks,
and no qualifying native loss to ordinary or four fresh. Report all
threshold misses, the smaller workloads, and the cost of search.
Do not conflate the three expansions with twelve independent software samples.
"""

from hashlib import sha256
from pathlib import Path
from random import Random

from trees import Case, nat, nats, sequence

GROUPS = ("state", "output", "three", "boundary")
HELPERS = {
    "queue": "5575f52cb6cc86e02fe9734d9bafe805c76bff522ca81b3d4e6b12d8589c628c",
    "score": "37addbc6bde83234be02bbf72c34cbda21da123c42e6f8ae812ef457e8d00cfa",
    "clock": "f4d792846b2b710aac09992027cbfa19231d0b9861ff1335a956c4193c3e6944",
}
TASKS = {
    "queue": [
        ("switches", "Toggle the indicator each time a job of class one runs"),
        ("priority_job", "Find the first urgent job, including overtime"),
        ("batch_credit", "Spend credits across all rounds, overtime and the night shift"),
        ("before_break", "Stop toggling at the first break"),
    ],
    "score": [
        ("channels", "Toggle the two channels of a sequence of repeated bars"),
        ("solo", "Look up the first featured note after expanding a score"),
        ("accents", "Parity of accents including a coda and an encore"),
        ("measures", "Toggle once for each complete two-beat measure"),
    ],
    "clock": [
        ("clockwise", "Final phase of a three-state machine after a ramp and coast"),
        ("odd_tick", "Invert a flag each tick, working from the end"),
        ("deadline", "Time left after a ramp, coast and braking"),
        ("alternator", "Toggle on every second tick"),
    ],
}
NOTES = (None, (None,), (None, (None,)), ((None,), None))
EXAMPLES = ([], [0], [3], [1, 2], [2, 0, 3], [3, 3, 1], [0, 1, 0, 0], [0, 2, 3, 1, 1])
SIZES = (12, 192, 1152)


def flag(value):
    return None if value else (None,)


def queue(name, xs, i):
    extra = [2, 0, 1][:i]
    base = nats(xs), nats(extra)

    # Job j runs j+1 times before leaving. The first round visits every job.
    def count(kind):
        return sum(j + 1 for j, x in enumerate(xs) if x == kind) + extra.count(kind)

    match name:
        case "switches":
            start = i == 2
            return (*base, flag(start)), flag((count(1) + start) % 2)
        case "priority_job":
            first = next((x for x in xs + extra if x in (1, 2)), i)
            return (*base, nat(i)), nat(first)
        case "batch_credit":
            night = [1, 0] if i else []
            credit = list(NOTES[: i + 1])
            return (*base, nats(night), sequence(credit)), sequence(credit[count(0) + night.count(0) :])
        case "before_break":
            start = i == 1
            n = xs.index(3) if 3 in xs else len(xs) * (len(xs) + 1) // 2
            return (*base, flag(start)), flag((n + start) % 2)
        case _:
            raise ValueError(name)


def score(name, xs, i):
    cues = xs[1::2] + ([i] if i else [])
    repeats = sum(x != 0 for x in cues)
    ending = list(NOTES[:i])
    notes = [NOTES[x] for x in xs]
    base = sequence(notes), nats(cues), sequence(ending)
    length = len(notes) * repeats + 1 + len(ending)
    rests = notes.count(None) * repeats + ending.count(None)
    match name:
        case "channels":
            return base, (flag(rests % 2), flag((length - rests) % 2 == 0))
        case "solo":
            visible = (notes if repeats else []) + ending
            first = next((p[1] for p in visible if p and len(p) == 2), NOTES[i])
            return (*base, NOTES[i]), first
        case "accents":
            extra = list(reversed(NOTES[i:]))
            total = notes.count(NOTES[1]) * repeats + 1 + (ending + extra).count(NOTES[1])
            return (*base, sequence(extra)), flag(total % 2)
        case "measures":
            return base, flag((length // 2) % 2 == 0)
        case _:
            raise ValueError(name)


def clock(name, xs, i):
    n = len(xs)
    ticks = n * (n + 1) // 2 + i + 3
    base = nat(n), nat(i)
    phases = (None, (None,), (None, None))
    start = i == 1
    match name:
        case "clockwise":
            return (*base, phases[i % 3]), phases[(i + ticks) % 3]
        case "odd_tick":
            return (*base, flag(start)), flag((ticks + start) % 2)
        case "deadline":
            delay, budget = i % 3, 2 * n + 8
            return (*base, nat(delay), nat(budget)), nat(max(0, budget - ticks - delay - 1))
        case "alternator":
            return (*base, flag(start)), flag((ticks // 2 + start) % 2)
        case _:
            raise ValueError(name)


def workload(n):
    rng = Random(207131 + n)
    return [rng.randrange(4) for _ in range(n)]


def cases():
    cases = []
    for family, spec in TASKS.items():
        src = Path(__file__).with_name(family + ".disp")
        if sha256(src.read_bytes()).hexdigest() != HELPERS[family]:
            raise ValueError("changed definitions")
        oracle = {"clock": clock, "score": score, "queue": queue}[family]
        for group, (name, description) in zip(GROUPS, spec, strict=True):
            checks = [oracle(name, xs, i % 4) for i, xs in enumerate(EXAMPLES)]
            work = [(n, *oracle(name, workload(n), 2)) for n in SIZES]
            cases.append(Case(name, group, description, checks, work))
    return cases
