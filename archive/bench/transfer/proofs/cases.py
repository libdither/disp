"""Prospective transfer of proof strategies trained on four pairs of linear programs.

Freeze all fourteen specifications before attempting optimized builds. The first
twelve cross four kinds of output construction with three input structures. Two
controls have no corresponding compositional law. No fitting on this set.

For each target, fix the equation history. Compare the automatic proof guide
with the full prover in fresh processes, alternating launch order. Require
identical workers and binaries, all reference outputs, and original controls.
Claim proof reuse only for successful restored obligations on new graphs.
For a speed claim require a median paired ratio of 1.20x or more, faster in at least
five of seven pairs, on two or more programs
in each of two output groups. Score generation, the full proof interval and
the whole build separately. Report regressions at the symmetric threshold.
"""

from hashlib import sha256
from pathlib import Path
from random import Random

from trees import Case, nat, nats, sequence

COMMON = "71187ff7d7055e9e4c5f0661d87a2554042a69f347ffffa2f0162c618983010f"

TASKS = {
    "outlines": ("join", "List the depths of occupied leaves", 768),
    "spool": ("join", "Drain buffered lines newest first", 768),
    "debounce": ("join", "Record only changes in a signal, most recent first", 1536),
    "right_first": ("stack", "Visit right branches first in prefix order", 512),
    "bands": ("stack", "Flatten pairs of bounds before a supplied trailer", 1024),
    "mesh": ("stack", "Interleave two channels until one ends", 768),
    "audit_tree": ("escape", "Escape the labels of occupied tree leaves", 512),
    "wire_marks": ("escape", "Frame the first byte of each nonempty record", 768),
    "tag_block": ("escape", "Duplicate, escape and terminate a bounded block", 768),
    "branch_total": ("total", "Reserve differently sized tree leaves with padding", 512),
    "tiles": ("total", "Budget widths, gaps and margins for a tiled strip", 768),
    "frame_budget": ("total", "Reserve space up to a zero-length record", 1024),
    "last_live": ("boundary", "Recover the last live sample before disconnection", 1024),
    "interleave": ("boundary", "Follow each row by the same number of zeros", 768),
}

SMALL = [
    ([], [], 0),
    ([0], [], 1),
    ([1], [2], 0),
    ([1, 1, 2], [0, 1], 1),
    ([2, 0, 1], [1, 3, 1, 0], 3),
    ([3, 2, 0, 1], [1, 1, 0], 5),
    ([3, 3, 3, 3, 3], [0, 2, 1, 0, 3], 3),
]


def tree(data):
    level = [[None, (None,), ((None,),)][x % 3] for x in data]
    while len(level) > 1:
        level = [(a, b) for a, b in zip(level[::2], level[1::2])] + level[2 * (len(level) // 2) :]
    return level[0] if level else None


def visit(root, start, right_first=False):
    todo = [(root, start)]
    while todo:
        node, depth = todo.pop()
        yield node, depth
        if node is not None and len(node) == 2:
            a, b = node
            if right_first:
                a, b = b, a
            todo.extend([(b, depth + 1), (a, depth + 1)])


def escape(values):
    return [code for x in values for code in (0, x)]


def sample(name, a, b, k):
    branch = tree(a)
    fringe = [(x, depth) for x, depth in visit(branch, k) if x is None or len(x) == 1]
    pairs = list(zip(a, b))
    ranges = sequence((nat(x), nat(y)) for x, y in pairs)
    records = [[(x + i) % 4 for i in range(x)] for x in a]
    rows = sequence(map(nats, records))
    live = a[: a.index(0)] if 0 in a else a
    match name:
        case "outlines":
            return (branch, nat(k)), nats(depth for node, depth in fringe if node)
        case "spool":
            return (rows,), nats(x for row in reversed(records) for x in (10, *row))
        case "debounce":
            changes = [x for x, last in zip(a, [k, *a]) if x != last]
            return (nats(a), nat(k)), nats(reversed(changes))
        case "right_first":
            return (branch,), nats(len(x) if x else 0 for x, _ in visit(branch, 0, True))
        case "bands":
            bounds = [x for pair in pairs for x in pair]
            return (ranges, nats([k, 0])), nats([*bounds, k, 0])
        case "mesh":
            return (nats(a), nats(b)), nats(x for pair in pairs for x in pair)
        case "audit_tree":
            labels = [1 if node[0] is None else 2 for node, _ in fringe if node]
            return (branch,), nats(escape(labels) + [1, 1])
        case "wire_marks":
            return (rows,), nats(escape(row[0] for row in records if row) + [1])
        case "tag_block":
            return (nat(k), nats(a)), nats(escape(x for x in a[:k] for _ in range(2)) + [1])
        case "branch_total":
            return (branch,), nat(sum(3 if node else 1 for node, _ in fringe) + 3)
        case "tiles":
            return (ranges, nat(k)), nat(sum(x + y for x, y in pairs) + k + 2)
        case "frame_budget":
            return (nats(a),), nat(sum(live) + 2)
        case "last_live":
            return (nats(a), nat(k)), nat(live[-1] if live else k)
        case "interleave":
            return (rows,), nats(x for row in records for x in row + [0] * len(row))
    raise ValueError(name)


def workload(name, size):
    rng = Random(size + 2947)
    a = [rng.randrange(4) for _ in range(size)]
    if name in ("frame_budget", "last_live"):
        a = [x or 1 for x in a]
        a[-3] = 0
    b = [rng.randrange(4) for _ in range(size - 3)]
    return size, *sample(name, a, b, size - 1 if name == "tag_block" else 2)


def cases():
    if sha256(Path(__file__).with_name("common.disp").read_bytes()).hexdigest() != COMMON:
        raise ValueError("proof study helpers changed")
    result = []
    for name, (group, description, n) in TASKS.items():
        checks = [sample(name, *args) for args in SMALL]
        result.append(Case(name, group, description, checks, [workload(name, size) for size in (24, n)]))
    return result
