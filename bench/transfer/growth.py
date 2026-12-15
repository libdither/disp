"""Diagnose repeated recursive evaluation on left-leaning trees. Separate from performance scoring."""

import argparse
import os
import random
from hashlib import sha256
from pathlib import Path
from statistics import median

from study import PAIRS, SEED, digest, execute, read, require, save
from trees import encode, nat

CASE = "infix_runs"
DEPTHS = range(4, 21, 4)


def trial(depth):
    tree = None
    for _ in range(depth):
        tree = tree, None
    # Zero at each tip and a distinct separator between every two tips.
    return encode(tree), encode((nat(0), nat(2 * depth + 1)))


def hashes(depth):
    return [sha256(x).hexdigest() for x in trial(depth)]


def identities(before, after):
    def build(r, mode):
        return r["cases"][CASE]["builds"][mode]

    require(before["freeze"]["active"] == after["freeze"]["active"], "different history")
    require(before["sources"] == after["sources"], "different sources")
    for mode in ("plain", "learned"):
        for key in ("program", "feature", "law", "state"):
            require(build(before, mode)[key] == build(after, mode)[key], "different proposal")
    require(build(before, "plain")["elf"] == build(after, "plain")["elf"], "different baseline")
    return {
        "plain": build(after, "plain")["elf"],
        "before": build(before, "learned")["elf"],
        "after": build(after, "learned")["elf"],
    }


def verify(data, before, after):
    expected = identities(before, after)
    require(data["binaries"] == expected, "wrong binaries in growth diagnostic")
    require(set(data["samples"]) == set(map(str, DEPTHS)), "missing depth")
    rows = []
    for n in DEPTHS:
        sample = data["samples"][str(n)]
        require(sample["hashes"] == hashes(n), "wrong tree or result")
        values = sample["ticks"]
        require(values.keys() == expected.keys(), "missing growth control")
        for series in values.values():
            require(len(series) == PAIRS and min(series) > 0, "incomplete sample")
        rows.append([n, *(median(values[m]) for m in ("plain", "before", "after"))])
    return rows


def measure(ordered, shared, cpu):
    previous = ordered / "extended/distance"
    current = shared / "extended/distance"
    before, after = (read(p / "results.json") for p in (previous, current))
    images = identities(before, after)
    bins = {
        "plain": current / CASE / "plain/run",
        "before": previous / CASE / "learned/run",
        "after": current / CASE / "learned/run",
    }
    require({k: digest(p) for k, p in bins.items()} == images, "executable changed")
    os.sched_setaffinity(0, [cpu])
    samples = {}
    rng = random.Random(SEED)
    for n in DEPTHS:
        payload, expected = trial(n)
        times = {k: [] for k in bins}
        order = list(bins)
        for i in range(PAIRS):
            if i % 2:
                order.reverse()
            else:
                rng.shuffle(order)
            for k in order:
                times[k].append(execute(bins[k], payload, expected, True))
        samples[str(n)] = {"hashes": hashes(n), "ticks": times}
    data = {"cpu": cpu, "binaries": images, "samples": samples}
    print("depth  plain  before  after (median native ticks)")
    for row in verify(data, before, after):
        print(*row)
    save(shared / "growth.json", data)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("ordered", type=Path)
    parser.add_argument("shared", type=Path)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    args = parser.parse_args()
    measure(args.ordered.resolve(), args.shared.resolve(), args.cpu)
