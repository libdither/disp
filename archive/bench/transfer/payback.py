#!/usr/bin/env python
"""Charge an actual deployment from an empty store to 512 batches of mixed requests.

This is a cost diagnostic, not a new generalization test. Use all twelve recent
programs including the three controls. No warmups or dropped times. One training
history, one compilation per program per strategy, all process times including
I/O. Execute each distinct binary once per request. Different paths to the
same bytes share all execution times. Report EVERY strategy, even when one
would make training unnecessary. The crossover is the first completed batch
after which total elapsed cost stays lower through the end of this workload.
The training and build budget is included from the first request onward.
"""

import argparse
import hashlib
import os
from functools import lru_cache
from itertools import product
from pathlib import Path
from random import Random

import audit
import chain_trials
import expense
import extend
import replication
import robustness
import study
from study import HERE, digest, require
from trees import encode
from windows import cases as tasks

ARCHIVE = HERE / "results/payback.json.gz"
MODES = {"plain": 0, **expense.MODES}
COUNT = 512
SEED = 482594
SEQUENCE = "61bd628b43b9e89bc9a99214acabda4a09011225376db16f578bf84ad756d3d2"
SIZES = {"small": (16, 48), "medium": (144, 240), "large": (1024, 1152)}
STRATA = ("small", "medium", "large", "large")
SUITE = "windows"


def compilation_order():
    """Two complete rotations plus two extra programs, in shuffled program order."""
    rng = Random(SEED)
    order = rng.sample(list(MODES), len(MODES))
    for i, name in enumerate(rng.sample(sorted(robustness.FAMILY), len(robustness.FAMILY))):
        pos = i % len(MODES)
        yield name, order[pos:] + order[:pos]


def compile_all(work, compiler, cpu):
    os.sched_setaffinity(0, {cpu})
    require(digest(compiler) == chain_trials.HELPERS[1], "different compiler")
    work.mkdir(parents=True)
    parent, trained = work / "original", work / "fitted"
    study.freeze(parent, compiler)
    extend.freeze(parent, trained, study.verify(parent))
    history = study.verify(trained)
    audit.ledger(history)
    cases = {case.name: case for case in chain_trials.subjects(SUITE)}
    draws = {}
    study.MODES["ten"] = 10
    try:
        for name, modes in compilation_order():
            builds = {k: study.compile_one(trained, SUITE, cases[name], k, history) for k in modes}
            require(all("error" not in b for b in builds.values()), "missing build")
            draws[name] = builds
    finally:
        study.MODES.pop("ten")
    require(study.verify(trained) == history, "training data changed")
    result = {"core": cpu, "history": history, "builds": draws, "sources": study.paths(SUITE, cases.values())}
    study.save(work / "builds.json", result)
    return result


NAMES = sorted(robustness.FAMILY)
IMAGES = {k: ("plain" if k in ("plain", "four") else "learned") for k in MODES}
RUNS = ("plain", "learned")


def requests():
    """An AB/BA pair per size in each eight consecutive batches, with shuffled programs."""
    rng = Random(SEED + 1)
    pools = {}
    for size, (low, high) in SIZES.items():
        for name in NAMES:
            choices = list(product(range(low, high + 1), range(4, 20)))
            pools[size, name] = rng.sample(choices, COUNT // 4 * STRATA.count(size))
    state = Random(SEED + 2)
    for _ in range(COUNT // 8):
        orders = {}
        for size in SIZES:
            for name in NAMES:
                n = STRATA.count(size)
                orders[size, name] = rng.sample([0, 1] * n, 2 * n)
        for size in rng.sample(STRATA * 2, 8):
            row = []
            for name in rng.sample(NAMES, len(NAMES)):
                family = robustness.FAMILY[name]
                n, idle = pools[size, name].pop()
                if family == "clock":
                    args, result = tasks.clock(name, range(n), idle)
                else:
                    values = [state.randrange(4) for _ in range(n)]
                    oracle = tasks.queue if family == "queue" else tasks.score
                    args, result = oracle(name, values, state.randrange(4))
                order = RUNS[::-1] if orders[size, name].pop() else RUNS
                row.append((name, b"".join(map(encode, args)), encode(result), order))
            yield size, row


def workload(run=None):
    """Digest the exact sequence of jobs, input, reference bytes and execution order."""
    inputs = {n: set() for n in NAMES}
    manifest = hashlib.sha256()
    groups = []
    for i, (size, row) in enumerate(requests()):
        groups.append(size)
        for name, payload, result, order in row:
            key = hashlib.sha256(payload).digest()
            inputs[name].add(key)
            manifest.update(f"{i}/{size}/{name}/{order[0]}/".encode())
            manifest.update(key)
            manifest.update(hashlib.sha256(result).digest())
            if run:
                run(i, name, payload, result, order)
    require(len(groups) == COUNT and all(len(s) == COUNT for s in inputs.values()), "repeated input")
    require(manifest.hexdigest() == SEQUENCE, "unexpected request sequence")
    return {"sha256": manifest.hexdigest(), "groups": groups}


@lru_cache(maxsize=1)
def expected():
    return workload()


def check_builds(data, reference, controls):
    history = data["history"]
    audit.ledger(history)
    cases = chain_trials.subjects(SUITE)
    require(data["sources"] == reference["sources"] == study.paths(SUITE, cases), "changed subjects")
    require(set(data["builds"]) == set(NAMES) == set(reference["cases"]), "missing program")
    require(history["version"] == reference["freeze"]["version"], "different compiler")
    require(history["additional_inputs"] == extend.inputs(), "different training sources")
    require(
        [r["program"] for r in history["examples"]]
        == [r["program"] for r in reference["freeze"]["examples"]],
        "different training split",
    )
    require(
        {k: v for k, v in history["active"].items() if k != "equations"}
        == {k: v for k, v in reference["freeze"]["active"].items() if k != "equations"},
        "different active laws",
    )
    require(type(data["core"]) is int and data["core"] >= 0, "invalid CPU")
    ten = {row["name"]: row["builds"]["ten"] for row in controls["rounds"][0]}
    costs = {mode: 0 for mode in MODES}
    for name in NAMES:
        builds = data["builds"][name]
        require(set(builds) == MODES.keys(), "missing control")
        audit.verify_trials(builds, history, MODES)
        for label, b in builds.items():
            require("error" not in b and b["proof_state"] == "-", "unexpected proof profile")
            old = ten[name] if label == "ten" else reference["cases"][name]["builds"][label]
            require(all(b[k] == old[k] for k in expense.IDENTITY if k != "state"), "changed search")
            require(b["elf"] == builds[IMAGES[label]]["elf"], "unmeasured executable")
            costs[label] += b["elapsed_ns"]
        require(builds["plain"]["elf"] != builds["learned"]["elf"], "duplicate runtime measurement")
    return costs


def collect(work, data, reference, controls):
    os.sched_setaffinity(0, {data["core"]})
    check_builds(data, reference, controls)
    paths, times = {}, {mode: {name: [] for name in NAMES} for mode in RUNS}
    for name, builds in data["builds"].items():
        for mode, b in builds.items():
            path = work / "fitted" / SUITE / name / mode / "run"
            require(digest(path) == b["elf"], "wrong executable")
            paths[name, mode] = path

    def run(i, name, payload, result, order):
        for mode in order:
            times[mode][name].append(study.execute(paths[name, mode], payload, result, False))
        if (i + 1) % 16 == 0 and all(len(t) == i + 1 for t in times["plain"].values()):
            print(
                i + 1,
                "batches",
                *[round(sum(map(sum, times[m].values())) / 1e9, 2) for m in RUNS],
                flush=True,
            )

    return dict(data, stream=workload(run), times=times)


def check(data, reference, controls):
    costs = check_builds(data, reference, controls)
    require(data["stream"] == expected(), "different workload")
    times = data["times"]
    require(set(times) == set(RUNS), "unexpected runtime series")
    totals = {}
    groups = data["stream"]["groups"]
    for mode in RUNS:
        series = times[mode]
        require(set(series) == set(NAMES), "missing runtime series")
        for values in series.values():
            require(
                len(values) == COUNT and all(type(v) is int and v > 0 for v in values), "incomplete stream"
            )
        totals[mode] = list(map(sum, zip(*series.values(), strict=True)))
    require(
        len({tuple(x) for rows in times.values() for x in rows.values()}) == 2 * len(NAMES),
        "duplicate runtime series",
    )
    training = data["history"]["train_ns"]
    upfront = dict(costs, learned=costs["learned"] + training)
    result = {}
    for mode in MODES:
        delta = upfront[mode] - upfront["learned"]
        last = 0 if delta <= 0 else -1
        batch_times = totals[IMAGES[mode]]
        for i, t in enumerate(batch_times, 1):
            delta += t - totals["learned"][i - 1]
            if delta <= 0:
                last = i
        result[mode] = {
            "build": costs[mode],
            "upfront": upfront[mode],
            "runtime": sum(batch_times),
            "total": upfront[mode] + sum(batch_times),
            "saving": delta,
            "since": last + 1 if last < COUNT else None,
            "image": IMAGES[mode],
        }
    strata = {
        g: {m: sum(v for v, s in zip(totals[m], groups, strict=True) if s == g) for m in RUNS} for g in SIZES
    }
    return {
        "core": data["core"],
        "training": training,
        "batches": COUNT,
        "requests": COUNT * len(NAMES),
        "costs": result,
        "runtime": totals,
        "strata": strata,
    }


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--run", type=Path, help="new trial directory")
    p.add_argument("--compiler", type=Path)
    p.add_argument("--cpu", type=int)
    p.add_argument("--archive", type=Path, default=ARCHIVE)
    p.add_argument("--windows", type=Path, default=chain_trials.WINDOWS)
    p.add_argument("--controls", type=Path, default=expense.ARCHIVE)
    args = p.parse_args()
    primary = chain_trials.archive(args.windows)
    controls = expense.archive(args.controls)
    expense.check(controls, primary)
    if args.run:
        require(
            args.compiler and args.cpu is not None and not args.archive.exists(),
            "specify compiler, CPU, new archive",
        )
        builds = compile_all(args.run, args.compiler, args.cpu)
        data = collect(args.run, builds, primary[0], controls)
    else:
        data = chain_trials.archive(args.archive)
    outcome = check(data, primary[0], controls)
    if args.run:
        with args.archive.open("xb") as f:
            f.write(replication.compress(data))
    print("Batches", COUNT, "requests", outcome["requests"], "training", outcome["training"] / 1e9, "s")
    for mode, row in outcome["costs"].items():
        print(
            mode,
            "total",
            round(row["total"] / 1e9, 3),
            "saved",
            round(row["saving"] / 1e9, 3),
            "since",
            row["since"],
        )


if __name__ == "__main__":
    main()
