#!/usr/bin/env python
"""Compare ordinary, learned and instrumented learned binaries on all primary trees up to eight nodes.

The first ten entries check agreement with the ordinary compiler. The
optional later entries use independent answers, including for irregular
trees that do not represent well-formed ropes. There is no feedback to search.
"""

import argparse
import re
from concurrent.futures import ThreadPoolExecutor
from functools import cache
from pathlib import Path
from time import monotonic

from study import HERE, digest, execute, invoke, read, require
from trees import encode, nat


@cache
def trees(nodes):
    if nodes == 1:
        return (b"\0",)
    stems = [b"\1" + child for child in trees(nodes - 1)]
    forks = [
        b"\2" + left + right
        for i in range(1, nodes - 1)
        for left in trees(i)
        for right in trees(nodes - 1 - i)
    ]
    return tuple(stems + forks)


def arguments(arity, limit):
    """Every tuple with at most limit nodes across all its arguments."""
    if not arity:
        yield b""
        return
    for size in range(1, limit - arity + 2):
        for arg in trees(size):
            for tail in arguments(arity - 1, limit - size):
                yield arg + tail


def targets(initial, final):
    for suite in ("holdout", "confirmation", "extension", "followup"):
        folder = (initial if suite in ("holdout", "confirmation") else final / "extended") / suite
        result = read(folder / "results.json")
        for name, case in result["cases"].items():
            spec = HERE / suite / f"{name}.disp"
            require(
                digest(spec) == result["sources"][str(spec.relative_to(HERE))],
                "source changed",
            )
            signature = re.search(
                rf"^{name} : (Tree|\{{\w+ : Tree, \w+ : (\w+)\}}) ->",
                spec.read_text(),
                re.MULTILINE,
            )
            if not signature:
                continue
            tails = {
                None: [b""],
                "Nat": [encode(nat(n)) for n in (0, 1, 3)],
                "Tree": [encode(t) for t in (None, (None,), (None, None))],
            }[signature.group(2)]
            binaries = []
            for mode in ("plain", "learned"):
                exe = folder / name / mode / "run"
                require(digest(exe) == case["builds"][mode]["elf"], "different executable")
                binaries.append(exe)
            yield name, tails, binaries


def check(target):
    name, tails, (plain, learned) = target
    start = monotonic()
    count = 0
    for nodes in range(1, 9):
        for tree in trees(nodes):
            for tail in tails:
                data = tree + tail
                try:
                    answer = invoke([plain], 45, data)[0]
                    execute(learned, data, answer, False)
                    execute(learned, data, answer, True)
                except Exception as error:
                    raise ValueError(f"{name} on {data.hex()}") from error
                count += 1
    print(f"{name} matched on {count} inputs in {monotonic() - start:.2f} s", flush=True)
    return count


def parse_tree(tokens):
    tag = next(tokens)
    return tuple(parse_tree(tokens) for _ in range(tag)) if tag else None


def leaves(tree):
    if tree and len(tree) == 2:
        yield from leaves(tree[0])
        yield from leaves(tree[1])
    else:
        yield tree


def answers(tree):
    tips = list(leaves(tree))
    # Infix tokens alternate with separators, so each token starts a new run.
    yield (
        "distance",
        "infix_runs",
        (),
        (nat(int(bool(tips[-1]))), nat(2 * len(tips) - 1)),
    )
    width = len(tips) - 1 + sum(3 if t else 1 for t in tips)
    for carry, used in ((0, 0), (1, 2)):
        size = width + carry
        yield (
            "sharing",
            "packed_words",
            ((nat(carry), nat(used)),),
            (nat(size % 2), nat(used + size // 2)),
        )
    data = []
    for t in tips:
        block = t and t[0]
        while block and len(block) == 2:
            value, block = block
            data.append(value)
    for key in (None, (None,), (None, None)):
        yield "corpus", "line_breaks", (key,), (key, nat(data.count(key)))


def independent(shared):
    start = monotonic()
    binaries = {}
    count = 0
    for size in range(1, 9):
        for encoded in trees(size):
            tree = parse_tree(iter(encoded))
            require(encode(tree) == encoded, "different tree encoding")
            for suite, name, tail, answer in answers(tree):
                if name not in binaries:
                    root = shared / "extended" / suite
                    sources = read(root / "inputs.json")
                    require(
                        digest(HERE / suite / f"{name}.disp") == sources[f"{suite}/{name}.disp"],
                        "source changed",
                    )
                    binaries[name] = []
                    for mode in ("plain", "learned"):
                        directory = root / name / mode
                        exe = directory / "run"
                        require(
                            digest(exe) == read(directory / "build.json")["elf"],
                            "different executable",
                        )
                        binaries[name].append(exe)
                original, learned = binaries[name]
                payload = encoded + b"".join(map(encode, tail))
                try:
                    for exe, timed in (
                        (original, False),
                        (learned, False),
                        (learned, True),
                    ):
                        execute(exe, payload, encode(answer), timed)
                except Exception as error:
                    raise ValueError(f"{name} on {payload.hex()}") from error
                count += 1
    print(
        f"Independent answers matched on {count} inputs in {monotonic() - start:.2f} s",
        flush=True,
    )
    require(count == 6 * 216, "missing independent cases")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("initial", type=Path)
    parser.add_argument("final", type=Path)
    parser.add_argument(
        "--shared",
        type=Path,
        help="also check the current compiler against independent answers",
    )
    parser.add_argument("--jobs", type=int, default=1)
    args = parser.parse_args()
    subjects = list(targets(args.initial.resolve(), args.final.resolve()))
    require(len(subjects) == 10, "different set of tree signatures")
    require(len({t for i in range(1, 9) for t in trees(i)}) == 216, "wrong tree enumeration")
    with ThreadPoolExecutor(max_workers=args.jobs) as pool:
        print(
            "Checked",
            sum(pool.map(check, subjects)),
            "inputs across",
            len(subjects),
            "programs",
        )
    if args.shared:
        independent(args.shared.resolve())
