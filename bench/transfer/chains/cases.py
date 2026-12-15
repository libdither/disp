"""Can a learned rewrite produce a program that itself benefits from learning?

Freeze both compilers, these sources and the previously measured eight-example
ledger. Assemble a matrix with three types of input, two ways to consume a
finalized value, one deeper nesting, and one termination or expansion boundary.
Never use the development example for credit. The helper declarations are
shared within each row, so the twelve programs are not twelve independent draws.

Compare against ordinary compilation, fresh search with one, four or 512
attempts per site, the six-example ledger and the earlier compiler with the
same eight examples. A trained run gets one attempt per site, at most three
attempts TOTAL on an eligible task. Four fresh attempts must actually be
made, even if that run only ever sees one site. Credit a chain when the
earlier compiler stops at the first rule, the new one proves all two or three
steps with at least two distinct approved rules and matches full search.
Require a 1.20x paired native win in 12/15 pairs over ordinary, four fresh
AND the earlier trained build, on two cores of the same host. Require
two such wins per output group and two per input family. No regression
against ordinary or four fresh. All sources and outputs must pass. Boundaries
may apply a prefix but cannot count as successful chains. Report any complete
process wins separately. Show both sizes and all negative results.
"""

from hashlib import sha256
from pathlib import Path
from random import Random

from trees import Case, nat, nats, sequence

HELPERS = "8cf1e2fa36a1607c6cc25fbfa1a5370d4ccb382cfe659c3e70f24328fd6ace29"
GROUPS = ("state", "output", "three", "boundary")
TASKS = {
    "rows": [
        ("latest", "Last nonzero reading across records and a suffix"),
        ("quoted", "Offset readings to reserve a control code"),
        ("committed", "Last nonzero reading with trailer and checksums"),
        ("earliest", "Return at the first nonzero reading"),
    ],
    "router": [
        ("ones", "Count high bits along a route including its check field"),
        ("signals", "Encode the routed packet followed by padding"),
        ("envelope_bits", "Count high bits in a sealed and padded frame"),
        ("double_wire", "Duplicate every signal before terminating"),
    ],
    "sizes": [
        ("align_bit", "Compute alignment after variable-length records and index"),
        ("storage", "Reserve data and index cells before existing storage"),
        ("framed_size", "Check alignment after both index and checksum"),
        ("doubled", "Allocate two units per byte and one guard unit"),
    ],
}
EXAMPLES = [[], [[]], [[1]], [[], [0]], [[0], [2]], [[3, 0], [], [3]], [[1], [1, 0], [0, 2]]]


def packet(rows):
    # Each unused branch carries a decoy packet to catch a wrong turn.
    decoy = ((nats([1, 1, 1]), None), (None, None))
    tree = None
    for i, row in reversed(list(enumerate(rows))):
        right = (sum(row) + i) % 2
        children = (decoy, tree) if right else (tree, decoy)
        tree = ((nats(row), nat(right)), children)
    return tree


def flag(b):
    return None if b else (None,)


def instance(name, rows, k):
    flat = [x for row in rows for x in row]
    trailer = [k, 0, k % 2] if k else []
    tail = [3, k] if k % 2 else []
    args = sequence(map(nats, rows)), nats(trailer)
    items = flat + [0] + trailer
    if name == "latest":
        return (*args, nat(k)), nat(next((x for x in reversed(items) if x), k))
    if name == "earliest":
        return (*args, nat(k)), nat(next((x for x in items if x), k))
    if name == "quoted":
        return (*args, nats(tail)), nats([x + 1 for x in items] + tail)
    if name == "committed":
        checked = items + [1, 1] + tail
        return (*args, nats(tail)), nat([x for x in checked if x][-1])

    if name in ("ones", "signals", "envelope_bits", "double_wire"):
        args = packet(rows), nats(trailer)
        bits = list(map(nat, flat)) + [(None,)] + list(map(nat, trailer))
        count = sum(b is not None for b in bits)
        if name == "ones":
            return (*args, nat(k)), nat(k + count)
        if name == "envelope_bits":
            return (*args, nats(tail)), nat(1 + count + sum(x > 0 for x in tail))
        if name == "signals":
            codes = [(bit,) for bit in bits]
        else:
            codes = [bit for bit in bits for _ in range(2)] + [None]
        return (*args, nats(tail)), sequence(codes + list(map(nat, tail)))

    sizes = [(len(row), sum(row)) for row in rows]
    args = sequence((nat(a), nat(b)) for a, b in sizes), nat(k)
    width = sum(a + b for a, b in sizes) + 2 + k
    if name == "align_bit":
        return (*args, flag(k == 2)), flag((width + (k == 2)) % 2)
    if name == "storage":
        return (*args, nats(tail)), nats([0] * width + tail)
    if name == "framed_size":
        return (*args, nat(k % 3)), flag((width + 1 + k % 3) % 2)
    if name == "doubled":
        return (*args, nat(k % 4)), nat(2 * width + k % 4 + 1)
    raise ValueError(name)


def workload(n):
    rng = Random(6713 + n)
    return [[rng.randrange(4) for _ in range(rng.randrange(9))] for _ in range(n)]


def cases():
    source = Path(__file__).with_name("format.disp")
    if sha256(source.read_bytes()).hexdigest() != HELPERS:
        raise ValueError("changed chain definitions")
    tasks = []
    for family in TASKS.values():
        for group, (name, description) in zip(GROUPS, family, strict=True):
            checks = [instance(name, rows, i % 4) for i, rows in enumerate(EXAMPLES)]
            timings = [(n, *instance(name, workload(n), 3)) for n in (8, 640)]
            tasks.append(Case(name, group, description, checks, timings))
    return tasks
