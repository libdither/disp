"""Type-directed composition of existing library functions.

Take every single-argument list function in list.disp and raw_util.disp
with the signatures below, instantiating the implicit element type to Tree.
Cross all producers of List(Tree) with all consumers of List(Tree), including
self-compositions. No code from the implementation of either function is
inspected for eligibility. Source wrappers contain nothing but the two calls.

Use the frozen eight-example compiler, five original controls and unchanged
criterion from PROTOCOL.md. Count only the first occurrence of each extracted
program. Retain unsupported cases, collisions with prior suites and aliases
in the report. All pairs get the same underlying sequence and all programs
taking rows get the same row boundaries. This is a coverage study. It does
not establish an additional transfer threshold.
"""

import re
from itertools import chain
from pathlib import Path
from random import Random

from trees import Case, nat, sequence

HERE = Path(__file__).resolve().parent
LIB = HERE.parents[2] / "lib"
ITEM = "List(Tree)"
ROWS = "List(List(Tree))"
ELEMENTS = (None, (None,), (None, None), ((None,), None), (None, (None,)))


def functions():
    for module in ("list", "raw_util"):
        source = (LIB / f"{module}.disp").read_text()
        for name, typ in re.findall(r"^raw (?:rec )?(\w+) : (.*?)(?: :=)", source, re.MULTILINE):
            if typ.startswith("Implicit({A} => ") and typ.endswith(")"):
                typ = typ[len("Implicit({A} => ") : -1].replace("(A)", "(Tree)")
            typ = re.sub(r"^\{\w+ : ([^,{}]+)\}", r"\1", typ)
            if typ.count(" -> ") == 1:
                arg, result = typ.split(" -> ")
                if arg in (ITEM, ROWS) and result in (ITEM, "Nat", "Bool"):
                    yield name, arg, result


def grid():
    all_fns = sorted(functions())
    for producer, arg, mid in all_fns:
        for consumer, consume, result in all_fns:
            if mid == ITEM and consume == mid:
                yield producer, consumer, arg, result


def source(producer, consumer, arg, result):
    name = f"{producer}_then_{consumer}"
    return name, (
        'open use "../../../lib/surface.disp"\n'
        'open use "../../../lib/list.disp"\n'
        'open use "../../../lib/raw_util.disp"\n\n'
        f"{name} : {arg} -> {result} := {{xs}} => {consumer}({producer}(xs))\n"
    )


def apply(operation, xs):
    if operation in ("concat", "raw_str_concat"):
        return list(chain.from_iterable(xs))
    if operation in ("reverse", "raw_rev"):
        return list(reversed(xs))
    if operation in ("length", "raw_len"):
        return nat(len(xs))
    if operation == "dedup":
        return list(reversed(dict.fromkeys(reversed(xs))))
    if operation == "is_nil":
        return (None,) if xs else None
    raise ValueError(operation)


def parts(n):
    rng = Random(8101 + n)
    xs = [rng.choice(ELEMENTS) for _ in range(n)]
    rows = []
    while xs:
        width = rng.randint(1, 8)
        if rng.randrange(4) == 0:
            rows.append([])
        rows.append(xs[:width])
        xs = xs[width:]
    return rows


def case(producer, consumer, arg, result):
    name, text = source(producer, consumer, arg, result)
    if (HERE / f"{name}.disp").read_text() != text:
        raise ValueError(f"noncanonical source for {name}")

    def example(rows):
        xs = rows if arg == ROWS else list(chain.from_iterable(rows))
        tree = sequence(map(sequence, rows)) if arg == ROWS else sequence(xs)
        y = apply(consumer, apply(producer, xs))
        return (tree,), sequence(y) if result == ITEM else y

    small = [[], [[]], [[None]], [[], [None, (None,)], [], [None]], parts(8)]
    return Case(
        name,
        producer,
        f"Apply {producer} and then {consumer}",
        [example(rows) for rows in small],
        [(n, *example(parts(n))) for n in (32, 1024)],
    )


def cases():
    result = [case(*parts) for parts in grid()]
    if len(result) != 30:
        raise ValueError("library signatures changed")
    return result


if __name__ == "__main__":
    for parts in grid():
        name, text = source(*parts)
        with (HERE / f"{name}.disp").open("x") as new:
            new.write(text)
