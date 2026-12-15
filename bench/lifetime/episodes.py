"""Public practice and sealed jobs. Only the two trees in Job.packet enter the executable."""

from dataclasses import dataclass
from hashlib import sha256
from random import Random

# A Disp Boolean is either the leaf or its stem. A record nests to the right.
T, F = None, (None,)


def bit(value):
    return T if value else F


def pair(x, y, *tail):
    return (x, pair(y, *tail)) if tail else (x, y)


def chain(items, end=T):
    for v in reversed(items):
        end = (v, end)
    return end


def encode(tree):
    result = bytearray()
    stack = [tree]
    while stack:
        x = stack.pop()
        result.append(0 if x is None else len(x))
        if x is not None:
            stack.extend(reversed(x))
    return bytes(result)


def rule(feature, yes, no):
    if yes == no:
        return yes
    return (yes, no) if feature is T else ((yes, no),)


HOT = rule(F, T, F)
LOCAL = rule(T, HOT, rule(F, F, T))
P = pair(T, T, HOT, T, T)


def fixed(mask):
    # Bits select the order on (a,b) = 11, 10, 01 and 00 respectively.
    x, y, z, w = [bit(mask & (1 << i)) for i in range(4)]
    return (rule(T, rule(F, x, y), rule(F, z, w)),)


START = {
    "agent": P,
    "no-practice": pair(T, T, F, T, T),
    "frozen": pair(T, T, HOT, T, F),
    "broadcast": pair(T, T, HOT, F, T),
    "local": pair(T, T, HOT, F, LOCAL),
    "always-practice": pair(T, T, T, T, T),
    "source": T,
    "sample": (T, T),
    **{f"fixed-{mask:x}": fixed(mask) for mask in range(16)},
}
IMAGES = {k: encode(v) for k, v in START.items()}


@dataclass(frozen=True)
class Job:
    phase: str
    key: bool
    flip: bool
    hot: bool
    training: int
    depth: int
    public: bytes
    private: bytes
    sizes: tuple

    @property
    def packet(self):
        return b"\x02" + self.public + self.private


def path(rng, depth, concrete):
    route = [bit(rng.randrange(2)) for _ in range(depth)]
    return chain(route, F if concrete else T)


def field(rng, code, keep, ragged):
    if ragged and not keep and code not in (T, F) and rng.randrange(3) == 0:
        return F
    if code in (T, F):
        return bit((code is T) == keep)
    cell = field(rng, code[1], keep, ragged)
    other = bit(rng.randrange(2))
    return (cell, other) if code[0] is T else (other, cell)


def passes(code, cell):
    while code and len(code) == 2:
        if not cell or len(cell) != 2:
            return False
        cell = cell[int(code[0] is not T)]
        code = code[1]
    return (cell is T) == (code is T)


def table(rng, recipe, preferences, n, key, ragged=False):
    # Independent permutations for each projection. At least one survivor on larger jobs.
    def draws(left):
        rare = max(1, n // 12)
        same = [0] * rare + [3] * rare if n >= 4 else []
        rest = [2 if left else 1] * (n - len(same))
        items = same + rest
        rng.shuffle(items)
        return items

    rows, expected = [], []
    for first, second in zip(*(draws(p) for p in preferences)):
        record = tuple(
            tuple(field(rng, code, bool(flags & mask), ragged) for flags in (first, second))
            for code, mask in zip(recipe, (1, 2))
        )
        rows.append(record)
        if all(passes(code, col[int(not key)]) for code, col in zip(recipe, record)):
            expected.append(record)
    return chain(rows), chain(expected)


def make(
    seed, phase, key, flip, prefs, *, hot=True, practice=False, heavy=False, quiet=False, ragged=False
):
    # Separate random streams for the program, public practice and every actual use.
    def stream(part):
        return Random(sha256(f"{seed}/{part}".encode()).digest())

    r = stream("recipe")
    depth = r.choice((0, 1)) if practice else r.choice((3, 4, 5, 6))
    recipe = tuple(path(r, depth, not practice and (i == 0 or bool(r.randrange(2)))) for i in range(2))
    n = 4 if practice else 0
    pool = table(stream("practice"), recipe, prefs, n, key)[0]
    public = pair(bit(key), bit(flip), recipe, bit(hot), pool)
    sizes_rng = stream("uses")
    if heavy:
        sizes = tuple(sizes_rng.randint(13, 16) for _ in range(sizes_rng.randint(13, 16)))
    else:
        sizes = (sizes_rng.randint(1, 3 if quiet else 6),)
    tests = [table(stream(i), recipe, prefs, size, key, ragged) for i, size in enumerate(sizes)]
    return Job(phase, key, flip, hot, n, depth, encode(public), encode(chain(tests)), sizes)


def shifts(seed, reverse):
    """Learn a distinction, switch both columns, and test the earlier projection after a gap."""
    stream = []
    rng = Random(seed)
    keys = [not reverse, reverse]

    def add(phase, key, flip=False, **kwargs):
        stream.append(make(f"{seed}/{len(stream)}", phase, key, flip, prefs, ragged=reverse, **kwargs))

    for change in (False, True):
        prefs = (change != reverse, change == reverse)
        for key in keys:
            add("change" if change else "learn", key, practice=True)
        order = [(key, flip) for key in keys for flip in (False, True)]
        rng.shuffle(order)
        for key, flip in order:
            add("new" if change else "transfer", key, flip, heavy=True)
        if not change:
            for i in range(9):
                add("quiet", keys[i % 2], bool(i % 3), hot=False, practice=i % 4 == 0, quiet=True)
            add("return", keys[0], True, heavy=True)
    return stream


def common(seed):
    # Only one projection offers practice in each phase. Sharing across projections now helps.
    stream = []
    for left in (True, False):
        for j, key in enumerate((left, not left, not left)):
            stream.append(
                make(
                    f"{seed}/{len(stream)}",
                    "common",
                    key,
                    j == 2,
                    (left, left),
                    practice=j == 0,
                    heavy=j > 0,
                )
            )
    return stream


def adverse(seed):
    # An optimistic public forecast followed by short runs. Deliberately expensive to adapt.
    return [
        make(f"{seed}/{i}", "brief", i % 2 == 0, i % 3 == 0, (i % 2 == 0, i % 2 == 1), practice=True)
        for i in range(6)
    ]


def exam():
    return {
        "change": shifts("switch-197", False),
        "reverse": shifts("switch-266", True),
        "sharing": common("common-128"),
        "short": adverse("short-279"),
    }


def development():
    # Smoke tests use separate seeds. No promotion or learning from the sealed jobs.
    return [
        make(f"dry/{i}", "pilot", i % 2 == 0, i == 3, (False, True), practice=i < 2, hot=True)
        for i in range(4)
    ]


def interaction():
    # Shared forecast and P's first proposal. A different job from any promotion trial.
    return [make("joint-781", "joint", True, False, (False, True), heavy=True)]
