"""Freeze two spellings of six fresh tasks and two boundaries before optimizing.

The same law history is replayed under both compiler versions. Match every
task by input bytes and answers across spellings. Credit a new task only if
the earlier compiler declined the outer-branch site with that history and the
new compiler passed the kernel in a single attempt on both forms. Both forms
must beat ordinary compilation and one fresh attempt at the original 1.2x,
12/15 threshold. Require two such wins per group, both controls unchanged,
no native losses. Score startup and I/O separately. Four attempts and full
search stay visible. The three programs that suggested this change are not
eligible. A paired win counts once and does not imply a new consumer profile.
"""

from hashlib import sha256
from pathlib import Path
from random import Random

from trees import Case, nat, nats, sequence

PRODUCERS = "2df8d36c0459d6e55ed9d43b18eaf6bd39d288d875b69b0366f99c89caa6e0f8"

TASKS = {
    "fields": ("input", "Collect nonzero fields of two-column records before a trailer", 768),
    "elapsed": ("input", "Count elapsed ticks since a reset in a tree of logs", 1024),
    "agreement": ("input", "Tally agreements and disagreements on two ballot tapes", 1024),
    "changes": ("state", "Track the latest sample and number of changes across blocks", 768),
    "packet": ("state", "Count missing payload bytes in a bounded length-prefixed stream", 1152),
    "drift": ("state", "Check an enabled sequence and reset on mismatch", 1536),
    "first_mark": ("boundary", "Stop scanning at the first marker", 768),
    "escapes": ("boundary", "Advance one or two codes per character", 768),
}

SMALL = [
    ([], [], 0),
    ([], [1], 1),
    ([0], [], 0),
    ([1], [1], 2),
    ([1, 2, 3], [2, 2], 3),
    ([0, 2, 0, 3, 2], [0, 1, 1, 1, 2, 3], 3),
    ([3, 3, 2, 1], [1, 0, 0, 1], 5),
    ([2, 0, 1, 2, 0], [2, 0, 2, 1, 2], 4),
]


def history(values):
    if not values:
        return None
    if len(values) == 1:
        return (None,) if values[0] else None
    middle = len(values) // 2
    return history(values[:middle]), history(values[middle:])


def sample(task, a, b, k):
    pairs = list(zip(a, b))
    records = sequence((nat(x), nat(y)) for x, y in pairs)
    stream = [x for p in reversed(pairs) for x in p]
    blocks = [[(i + j) % 4 for j in range(x)] for i, x in enumerate(a)]
    rows = sequence(map(nats, blocks))
    data = [x for block in reversed(blocks) for x in block]
    match task:
        case "fields":
            trailer = [k, 0]
            return (records, nats(trailer)), nats([x for x in reversed(stream) if x] + trailer)
        case "elapsed":
            last = max((i for i, x in enumerate(a) if not x), default=-1)
            elapsed = 2 * (len(a) - last - 1) + (k if last < 0 else 0)
            return (history(a), nat(k)), nat(elapsed if a else 0)
        case "agreement":
            same = sum(x == y for x, y in pairs)
            return (nats(a), nats(b)), (nat(same), nat(len(pairs) - same))
        case "changes":
            changes = sum(x != y for x, y in zip([k, *data], data))
            return (rows, nat(k)), (nat(data[-1] if data else k), nat(changes))
        case "packet":
            wire = a[:k][::-1]
            cursor = 0
            while cursor < len(wire):
                cursor += 1 + wire[cursor]
            return (nats(a), nat(k)), nat(cursor - len(wire))
        case "drift":
            expected = k
            for x, active in reversed(pairs):
                if active:
                    expected = expected + 1 if x == expected else 0
            return (nats(a), nats(b), nat(k)), nat(expected)
        case "first_mark":
            return (rows,), nat(data.index(2) if 2 in data else len(data))
        case "escapes":
            items = iter(stream)
            count = 0
            for x in items:
                if x == 0:
                    next(items, None)
                count += 1
            return (records,), nat(count)
    raise ValueError(task)


def workload(task, size):
    rng = Random(308351 + size)
    a = [rng.randrange(4) for _ in range(size)]
    b = [rng.randrange(4) for _ in range(size - 5)]
    k = size - 2 if task == "packet" else 2
    return size, *sample(task, a, b, k)


def cases():
    if sha256(Path(__file__).with_name("producers.disp").read_bytes()).hexdigest() != PRODUCERS:
        raise ValueError("conditional study helpers changed")
    result = []
    for name, (group, description, n) in TASKS.items():
        checks = [sample(name, *args) for args in SMALL]
        workloads = [workload(name, size) for size in (29, n)]
        for suffix in ([""] if group == "boundary" else ["_inner", "_outer"]):
            result.append(Case(name + suffix, group, description, checks, workloads))
    return result
