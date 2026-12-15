"""Second cohort. No change to the learner or the six examples between cohorts."""

from itertools import pairwise, takewhile
from random import Random

from trees import Case, nat, nats, sequence, unary

TINY = [((), ()), ((0,), ()), ((), (1,)), ((0, 2), (0, 2)), ((2, 1, 0), (1, 0)), ((1, 1), (1, 0, 2))]
TREES = [None, (None,), (None, None), ((None,), (None, (None,))), ((None, (None,)), None)]


def irregular(n):
    # Combine runs of different lengths and alternate the side with the short run.
    rng = Random(1319 + n)
    tree = None
    while n:
        length = rng.randint(1, min(n, 6))
        run = (None,)
        for _ in range(length - 1):
            run = (run, (None,) if rng.randrange(3) else None)
        tree = (tree, run) if rng.randrange(4) else (run, tree)
        n -= length
    return tree


def tips(tree):
    todo = [tree]
    while todo:
        x = todo.pop()
        if x and len(x) == 2:
            todo.extend(reversed(x))
        else:
            yield int(bool(x))


def footprint(tree):
    return tree, nat(1 + sum(6 if flag else 2 for flag in tips(tree)))


def signal(tree, initial):
    values = [initial, *tips(tree)]
    return (tree, nat(initial)), (nat(values[-1]), nat(sum(a != b for a, b in pairwise(values))))


def infix(tree):
    # A full binary expression has exactly one operator between adjacent operands.
    stack = None
    for i, bit in enumerate(tips(tree)):
        if i:
            stack = (stack, nat(2))
        stack = (stack, nat(bit))
    return tree, stack


def twin(name, description, render):
    def example(left, right):
        args, result = render(left, right)
        return (nats(left), nats(right), *args), result

    def workload(n):
        rng = Random(71 + n)
        lhs = [rng.randrange(4) for _ in range(n)]
        rhs = [rng.randrange(3) for _ in range(n - n // 8)]
        return n, *example(lhs, rhs)

    return Case(name, "streams", description, [example(*x) for x in TINY], list(map(workload, (32, 1536))))


def censor(xs, mask):
    marker = 3
    values = [x if i < len(mask) and mask[i] else marker for i, x in enumerate(xs)]
    return (nat(marker),), nats(x + 1 for x in values)


def journal(xs, previous):
    out = [*previous, *(x - 1 for x in takewhile(bool, xs))]
    return (nats(xs), nats(previous)), nats(out)


def charges(balance, items):
    cost = sum(1 if category else value for category, value in items)
    return (nat(balance), sequence((nat(x), nat(y)) for x, y in items)), nat(balance + cost)


def reflect(tree):
    def flip(node):
        if not node or len(node) == 1:
            return node
        return flip(node[1]), flip(node[0])

    return tree, flip(tree)


def cases():
    return [
        unary(
            "footprints",
            "mixed",
            "Storage bytes for variable-width expression leaves",
            footprint,
            TREES,
            irregular,
        ),
        Case(
            "transitions",
            "mixed",
            "Signal edges across subtree boundaries with an initial bit",
            [signal(tree, i % 2) for i, tree in enumerate(TREES)],
            [(n, *signal(irregular(n), 1)) for n in (32, 2048)],
        ),
        unary(
            "infix", "mixed", "Turn an expression into a left-nested token tree", infix, TREES, irregular
        ),
        twin(
            "weave",
            "Interleave streams to the shorter length",
            lambda a, b: ((), nats(x for p in zip(a, b) for x in p)),
        ),
        twin("redact", "Apply a short mask and escape the result", censor),
        twin(
            "patches",
            "Count revision indices in a shared prefix",
            lambda a, b: ((), nat(sum(x != y for x, y in zip(a, b)))),
        ),
        unary(
            "triangle",
            "state",
            "Area of a staircase with increasing row width",
            lambda n: (nat(n), nat(n * (n + 1) // 2)),
            [0, 1, 2, 5, 8],
            int,
            (12, 160),
        ),
        Case(
            "prefix_log",
            "state",
            "Append decoded events to a caller's history up to the first zero",
            [journal(*x) for x in TINY],
            [(n, *journal([i % 3 + 1 for i in range(n)] + [0, 1], [1, 0, 1])) for n in (32, 2048)],
        ),
        Case(
            "expenses",
            "state",
            "Variable fees over tagged pairs with reversed argument roles",
            [charges(i, list(zip(left, right))) for i, (left, right) in enumerate(TINY)],
            [(n, *charges(3, [(i % 2, i % 5) for i in range(n)])) for n in (32, 2048)],
        ),
        unary(
            "separator",
            "boundary",
            "Associative join with no empty right identity",
            lambda rows: (
                sequence(map(nats, rows)),
                nats([1] + [x for row in reversed(rows) for x in [0, *row]]),
            ),
            [[], [[]], [[0, 1]], [[], [2], []], [[2], [1, 1], [], [0]]],
            lambda n: [[i % 3] if i % 4 else [] for i in range(n)],
        ),
        unary(
            "trailer",
            "boundary",
            "Consumer emits a single trailer only after all chunks",
            lambda xs: (nats(xs), nats([1] + [x for value in xs for x in (0, value)])),
            [[], [1], [0, 0], [1, 0, 2], [2, 1, 0, 0]],
            lambda n: [i % 3 for i in range(n)],
            (32, 1536),
        ),
        unary(
            "reflection",
            "boundary",
            "Reflect a tree with no intermediate stream",
            reflect,
            TREES,
            irregular,
        ),
    ]
