"""Two spellings of a three-stage program, plus previously inspected library functions.

Hold the eight-example history fixed. Pair a typed use of map with direct
recursion over the same inputs. Both compilers run all six controls. Only
credit learning if both spellings pass, the old compiler with the history
cannot do it, a fresh attempt under the new compiler uses the same fusion,
and the next site is solved using an approved law. Both spellings must
beat ordinary and equally budgeted fresh search by 1.20x on 12/15 pairs.
Require at least two paired wins each in state and trailer, two paired wins
over four fresh proposals, no native reversal against ordinary or fresh, all
checks completed, and no learning credit for the two boundary tasks. Keep
the two simple output tasks where the cold order may already be optimal.
The four unchanged library definitions are separate diagnostic controls.
No training, selection or proposal tuning on these programs.

Specification tests construct small trees with opaque tags. The library
workloads use the actual constructor layout and tags. Token payloads and
extension bodies are synthetic. No parsing is included in their timings.
"""

from hashlib import sha256
from pathlib import Path
from random import Random

from trees import Case, nat, nats, sequence

TASKS = {
    "age": ("state", "Number of events since the last reset across pages", "left"),
    "undo": ("state", "Replay pushes and undos from a nested transaction log", "inner"),
    "latch": ("state", "Keep the last present alarm, toggling off identical repeats", "right"),
    "suffix": ("trailer", "Add a final separator after a batch of fields", "inner"),
    "envelope": ("trailer", "Tag each piece of a message and close it once", "right"),
    "letters": ("trailer", "Extract letters and emit a two-part footer", "left"),
    "archive": ("preserve", "Keep just the nonempty records before an existing archive", "right"),
    "repeat": ("preserve", "Repeat each event in order before the next batch", "inner"),
    "until": ("boundary", "Stop advancing at the first empty event", "left"),
    "odd": ("boundary", "Keep the event in each odd position, even across chunk boundaries", "right"),
}
LIBRARY = {
    "trivia": ("Flatten whitespace and comments", 32),
    "concrete": ("Flatten tokens with leading and trailing trivia", 8),
    "handlers": ("Gather handler lists from extension records", 8),
    "tokens": ("Gather declared tokens, keeping the last occurrence", 8),
}
VALUES = [None, (None,), (None, None), (None, (None,)), ((None,), None), ((None,), (None, None))]
SMALL = [
    [],
    [[]],
    [[], [], []],
    [[0], [], [1]],
    [[0, 2], [3], [0, 1]],
    [[1, 4, 0, 4], [3, 3]],
    [[3, 4], [4, 4], [1, 3, 5]],
    [[4, 1, 2], [], [5, 4, 3], [0, 1]],
]


def answer(name, events, seed):
    if name in ("age", "until"):
        age = seed
        for e in events:
            if e is None and name == "until":
                break
            age = 0 if e is None else age + 1
        return nat(age)
    if name == "undo":
        stack = nat(seed)
        for item in events:
            if item and len(item) == 2:
                stack = item[0], stack
            else:
                stack = stack[-1] if stack else None
        return stack
    if name == "latch":
        alarm = nat(seed)
        for e in events:
            if e is not None:
                alarm = None if alarm == e else e
        return alarm
    if name == "suffix":
        result = events + [None]
    elif name == "envelope":
        result = [(None, item) for item in events] + [(None,)]
    elif name == "letters":
        result = [item[0] if item else None for item in events] + [None, (None,)]
    elif name == "archive":
        result = [e for e in events if e is not None]
    elif name == "repeat":
        result = [e for e in events for _ in range(2)]
    elif name == "odd":
        result = events[::2]
    else:
        raise ValueError(name)
    return sequence(result + [None] * seed)


def sample(name, shape, chunks, seed):
    pages = []
    items = []
    for index, row in enumerate(chunks):
        body = [VALUES[n] for n in row]
        items.extend(body)
        tag = VALUES[index % len(VALUES)]
        if shape == "left":
            pages.append((sequence(body), tag))
        elif shape == "inner":
            pages.append((tag, (sequence(body), None)))
        elif shape == "right":
            pages.append(((tag, tag), sequence(body)))
        else:
            raise ValueError(shape)
    return (sequence(pages), nat(seed)), answer(name, items, seed)


def library(name, n, small):
    def tag(s):
        return None if small else nats(s.encode())

    ws = tag("Ws")
    args, out = [], []
    for i in range(n):
        line = [i % 3] if small else [[9], [32], [47, 47, 65], [10]][i % 4]
        if name == "trivia":
            args.append((tag("LineCmt") if i % 4 == 2 else ws, nats(line)))
            out.extend(map(nat, line))
        elif name == "concrete":
            space = [0 if small else 32]
            pad = sequence([(ws, nats(space))])
            text = [i % 3 if small else 65 + i % 26]
            args.append(
                (tag("GTok"), sequence([pad, tag("Id"), nats(text), pad, nat(3 * i), nat(3 * i + 3)]))
            )
            out.extend(map(nat, space + text + space))
        elif name in ("handlers", "tokens"):
            handlers = [(nat(i % 3), nat((i + 1) % 3))] * (i % 3)
            keys = [nat(i % 3), nat((i + 1) % 5)]
            record = [nat(i), nat(1), sequence(keys), None, sequence(handlers), None]
            args.append((tag("SynExt"), sequence(record)))
            out.extend(handlers if name == "handlers" else keys)
        else:
            raise ValueError(name)
    if name == "tokens":
        out = list(reversed(dict.fromkeys(reversed(out))))
    return (sequence(args),), sequence(out)


def cases():
    helper = Path(__file__).with_name("chunks.disp")
    if (
        sha256(helper.read_bytes()).hexdigest()
        != "38974418f703a6201c3c8d7a2d98268c67bb1a176aa0ef4e5916e41c9f8a941c"
    ):
        raise ValueError("chunk declarations changed")
    result = []
    for i, (name, (group, description, shape)) in enumerate(TASKS.items()):
        checks = [sample(name, shape, chunks, j % 3) for j, chunks in enumerate(SMALL)]
        rng = Random(9411 + i)
        work = []
        for n in (8, 512):
            pages = [[rng.randrange(len(VALUES)) for _ in range(rng.randrange(13))] for _ in range(n)]
            work.append((n, *sample(name, shape, pages, 3)))
        for form in ("direct", "mapped"):
            result.append(Case(name + "_" + form, group, description, checks, work))
    for name, (description, size) in LIBRARY.items():
        checks = [library(name, n, True) for n in range(4)]
        work = [(n, *library(name, n, False)) for n in (2, size)]
        result.append(Case(name, "library", description, checks, work))
    return result
