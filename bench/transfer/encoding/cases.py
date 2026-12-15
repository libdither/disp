"""One additional paired test, after inspecting the earlier results.

The same eight problems use two ways of representing a delay. A step
either wraps the remaining steps in a stem, or pairs them with an empty
right child. Both representations move down the left child and receive
the same input bytes. Incoming durations consist of forks with a payload
on the right, so both representations can consume them. When the result
contains a delay, check its full encoding as well as its decoded meaning.

Reuse both measured eight-example histories and the current compiler.
Do not change search or training. Run all six arms on both cores, with
the usual primary input and 15 paired observations per arm. Count a task
once only if both encodings win on both cores, against ordinary compilation
as well as one fresh proposal. Require two such native wins in each group
other than the controls and two also against four proposals. For each
group require at least one profile with two such winners, absent from all
earlier suites and two or more features from training and validation.
Require every output check, both controls unchanged and no native loss
against ordinary compilation. Report process wins separately.

The author chose the encodings and programs knowing the selector and the
previous failures. This exploratory test probes representation changes
within a family of folds. Do not combine it with earlier cohorts or
change anything in response to measurement outcomes.
"""

from hashlib import sha256
from pathlib import Path
from random import Random

from trees import Case, encode, nats, sequence

HERE = Path(__file__).resolve().parent
MODULES = {
    "stem": "99bbce015c2ec9b5064febd20332e99cd055421aeeed00c7bf484d68f28a13fa",
    "fork": "8ba2f0a68c3062bcf6fde9139bb1cd9f04fe484d1c379c1b6409d62b9bc4077d",
}
PROBLEMS = {
    "queue": ("advance", "Drop a batch of events for each queued page", 1280),
    "lights": ("advance", "Toggle the lamp once for every active tip in a circuit", 3072),
    "phase": ("advance", "Advance a three-state cycle for each mismatch in the common prefix", 3072),
    "nesting": ("seal", "Add a scope for each group and each of its members", 1024),
    "route": ("seal", "Delay a destination by the weights along a route through a tree", 768),
    "permit": ("seal", "Delay a ticket by the lengths of approved jobs", 1280),
    "enough": ("boundary", "Stop when there are too few events for the queued pages", 256),
    "mirror": ("boundary", "Emit two wrappers for each level of nesting", 384),
}
STATES = (None, (None,), (None, None))


def duration(length):
    node = None
    for i in range(length):
        node = node, STATES[i % len(STATES)]
    return node


def sealed(kind, length, value):
    result = None, (value,)
    for _ in range(length):
        result = (result,) if kind == "stem" else (result, None)
    return result


def decode(kind, result):
    length = 0
    while result is not None and (
        len(result) == 1 if kind == "stem" else len(result) == 2 and result[1] is None
    ):
        result = result[0]
        length += 1
    if result is None or len(result) != 2 or result[0] is not None or len(result[1] or ()) != 1:
        raise ValueError("missing terminal value")
    return length, encode(result[1][0])


def network(turns, widths):
    node = None
    for direction, size in reversed(list(zip(turns, widths, strict=True))):
        other = (duration(1), (None, None))
        choices = (other, node) if direction else (node, other)
        node = duration(size), choices
    return node


def example(kind, task, n):
    rng = Random(2470 + n)
    widths = [rng.randrange(5) for _ in range(n)]
    pages = sequence(map(duration, widths))
    size = sum(widths)
    if task in ("queue", "enough"):
        count = max(0, size + (3 if n % 2 == 0 else -1))
        stream = [rng.randrange(3) for _ in range(count)]
        answer = nats(stream[size:]) if task == "queue" else STATES[int(count < size)]
        return (pages, nats(stream)), answer
    if task == "lights":
        lamps = [bool(rng.randrange(5)) for _ in range(n)]
        circuit = None
        for on in lamps:
            circuit = (circuit, (None,) if on else None)
        return (circuit, STATES[n % 2]), STATES[(sum(lamps) + n) % 2]
    if task == "phase":
        a = [rng.randrange(3) for _ in range(n)]
        b = [rng.randrange(3) for _ in range(max(0, n + n % 3 - 1))]
        count = sum(x != y for x, y in zip(a, b, strict=False))
        return (nats(a), nats(b), STATES[n % 3]), STATES[(n + count) % 3]
    payload = nats([2, n % 4, 1])
    if task in ("nesting", "mirror"):
        levels = (size + n) * (2 if task == "mirror" else 1)
        return (pages, payload), sealed(kind, levels, payload)
    if task == "route":
        turns = [rng.randrange(2) for _ in range(n)]
        node = network(turns, widths)
        # Some small checks stop at an intermediate node or run off the path.
        path = [*turns, 1] if n % 2 == 0 else turns[:-1]
        if n == 5:
            path[0] ^= 1
            delays = [widths[0], 1]
        else:
            delays = widths[: len(path)]
        return (nats(path), node, payload), sealed(kind, sum(delays), payload)
    if task == "permit":
        flags = [rng.randrange(3) for _ in range(n + 1 if n % 2 == 0 else n - 1)]
        wait = sum(w for w, flag in zip(widths, flags, strict=False) if flag)
        return (pages, nats(flags), payload), sealed(kind, wait, payload)
    raise ValueError(task)


def cases():
    for kind, checksum in MODULES.items():
        if sha256((HERE / f"{kind}.disp").read_bytes()).hexdigest() != checksum:
            raise ValueError("common definitions changed")
    result = []
    for task, (group, name, large) in PROBLEMS.items():
        sizes = [0, 1, 2, 3, 5, 8, 32, large]
        canonical = {}
        for kind in MODULES:
            samples = []
            for size in sizes:
                args, answer = example(kind, task, size)
                value = decode(kind, answer) if group == "seal" or task == "mirror" else encode(answer)
                signature = tuple(map(encode, args)), value
                if signature != canonical.setdefault(size, signature):
                    raise ValueError("representations changed the task")
                samples.append((size, args, answer))
            checks = [(args, expected) for _, args, expected in samples[:-2]]
            result.append(Case(f"{kind}_{task}", group, name, checks, samples[-2:]))
    return result
