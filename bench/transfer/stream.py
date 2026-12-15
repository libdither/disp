#!/usr/bin/env python
"""How much is the selection rule worth on a new stream of inputs?

Use the complete frozen forwarding cohort and all eleven compilation modes.
Pay for all fitting and validation programs, failed attempts and the actual
first build for each target, including proof, loading and emission. Run one
fresh process per byte-distinct image per request, checking every output.
This prices reuse after training. It is not a fresh test of program transfer.
"""

import argparse
import hashlib
import os
from functools import lru_cache
from pathlib import Path
from random import Random

import chain_trials
import forward_trials as forward
import index_trials as index
import replication
import study
from forward.cases import PROGRAMS, example
from study import HERE, digest, read, require
from trees import encode

ARCHIVE = HERE / "results/stream.json.gz"
MODES = forward.MODES
NAMES = {name: size for name, _, _, size in PROGRAMS}
SEED = 1310807
COUNT = 2048
MIX = ("small", "medium", "large", "large")
SEQUENCE = "20f62e8ecb36ff45187525deab0f3c934ed662d7de880be937f5ccd716cd6546"


def schedule():
    """Half large, a quarter medium and a quarter small within each four batches."""
    rng = Random(SEED)
    for first in range(0, COUNT, len(MIX)):
        for offset, group in enumerate(rng.sample(MIX, len(MIX))):
            for name in rng.sample(list(NAMES), len(NAMES)):
                size = NAMES[name]
                target = {"large": size, "medium": size // 4, "small": 32}[group]
                n = rng.randint(target * 7 // 8, target * 9 // 8)
                yield first + offset, group, name, n, rng.getrandbits(64)


def requests():
    for i, group, name, n, seed in schedule():
        args, output = example(name, n, seed)
        yield i, group, name, b"".join(map(encode, args)), encode(output)


def workload(run=None):
    h = hashlib.sha256()
    seen = {n: set() for n in NAMES}
    sizes = {}
    for i, size, name, payload, expected in requests():
        key = hashlib.sha256(payload).digest()
        seen[name].add(key)
        require(sizes.setdefault(i, size) == size, "mixed sizes in one batch")
        h.update(f"{i}/{size}/{name}/".encode())
        h.update(key)
        h.update(hashlib.sha256(expected).digest())
        if run:
            run(i, name, payload, expected)
    require(len(sizes) == COUNT and all(len(s) == COUNT for s in seen.values()), "duplicate request")
    return {"inputs": h.hexdigest(), "groups": list(sizes.values())}


@lru_cache(maxsize=1)
def expected():
    result = workload()
    require(result["inputs"] == SEQUENCE, "changed schedule or oracle")
    return result


def images(builds):
    rows = {}
    for name in NAMES:
        require(builds[name].keys() == MODES.keys(), "missing build")
        mapping = {}
        for mode in MODES:
            row = builds[name][mode]
            mapping.setdefault(row["elf"], []).append(mode)
        rows[name] = mapping
    return rows


def collect(folder, cpu, out):
    os.sched_setaffinity(0, {cpu})
    forward.subjects()
    builds = {n: {m: read(folder / "images" / n / m / "build.json") for m in MODES} for n in NAMES}
    aliases = images(builds)
    paths, times = {}, {}
    for name, groups in aliases.items():
        times[name] = {}
        for sha, labels in groups.items():
            for mode in labels:
                path = folder / "images" / name / mode / "run"
                require(digest(path) == sha, "different executable")
                paths[name, sha] = path
            times[name][sha] = []
    rng = Random(SEED + 1)
    orders = {}
    order_hash = hashlib.sha256()

    def run(i, name, payload, oracle):
        if i % 2 == 0:
            orders[name] = rng.sample(sorted(aliases[name]), len(aliases[name]))
        else:
            orders[name].reverse()
        for sha in orders[name]:
            order_hash.update(f"{i}/{name}/{sha}".encode())
            elapsed = study.execute(paths[name, sha], payload, oracle, False)
            times[name][sha].append(elapsed)
        if (i + 1) % 64 == 0 and all(len(next(iter(t.values()))) == i + 1 for t in times.values()):
            print("Checked", i + 1, "batches", flush=True)

    inputs = workload(run)
    require(inputs["inputs"] == SEQUENCE, "different requests")
    for (name, sha), path in paths.items():
        require(digest(path) == sha, "executable changed during run")
    data = {"core": cpu, "times": times, "stream": inputs, "order": order_hash.hexdigest()}
    with out.open("xb") as f:
        f.write(replication.compress(data))
    require(chain_trials.archive(out) == data, "decoded different observations")
    return data


def order_digest(groups):
    h = hashlib.sha256()
    rng = Random(SEED + 1)
    order = {}
    for i, _, name, _, _ in schedule():
        if i % 2 == 0:
            order[name] = rng.sample(sorted(groups[name]), len(groups[name]))
        else:
            order[name].reverse()
        for sha in order[name]:
            h.update(f"{i}/{name}/{sha}".encode())
    return h.hexdigest()


def training(record):
    current, earlier = record["training"], record["previous"]
    initial = current["second"]["train_ns"]
    full = initial + current["full"]["train_ns"]
    costs = dict.fromkeys(MODES, 0)
    costs.update(
        learned=full,
        inventory=full,
        projected=full,
        prior=initial,
        basecase=earlier["second"]["train_ns"] + earlier["full"]["train_ns"],
        legacy=index.old_history()["train_ns"] + current["legacy"]["train_ns"],
    )
    return costs


def check(data, record):
    require(data["stream"] == expected(), "different requests")
    require(type(data["core"]) is int and data["core"] >= 0, "invalid processor")
    require(
        record["suite"] == forward.MANIFEST and tuple(record["compiler"]) == forward.REVISION, "wrong builds"
    )
    builds = {k: row["builds"] for k, row in record["runs"][0]["rows"].items()}
    groups = images(builds)
    require(data["order"] == order_digest(groups), "different execution order")
    times = data["times"]
    require(times.keys() == groups.keys() == builds.keys(), "missing requests")
    series = set()
    executed = 0
    for name in NAMES:
        require(times[name].keys() == groups[name].keys(), "changed executable identity")
        for values in times[name].values():
            require(len(values) == COUNT and all(type(x) is int and x > 0 for x in values), "invalid timing")
            require(tuple(values) not in series, "copied timing")
            series.add(tuple(values))
            executed += len(values)
    upfront = training(record)
    build = {m: sum(row[m]["elapsed_ns"] for row in builds.values()) for m in MODES}
    runtime = {}
    for m in MODES:
        arrays = [times[n][builds[n][m]["elf"]] for n in NAMES]
        runtime[m] = list(map(sum, zip(*arrays, strict=True)))
    costs = {}
    for m in MODES:
        base = upfront[m] + build[m]
        delta = base - upfront["learned"] - build["learned"]
        last = 0 if delta <= 0 else -1
        for i, (a, b) in enumerate(zip(runtime[m], runtime["learned"], strict=True), 1):
            delta += a - b
            if delta <= 0:
                last = i
        total = sum(runtime[m])
        costs[m] = {
            "build": build[m],
            "training": upfront[m],
            "upfront": base,
            "runtime": total,
            "total": total + base,
            "saving": delta,
            "since": last + 1 if last < COUNT else None,
            "same": sum(b[m]["elf"] == b["learned"]["elf"] for b in builds.values()),
        }
    return {
        "core": data["core"],
        "build_core": record["build_core"],
        "batches": COUNT,
        "requests": COUNT * len(NAMES),
        "executions": executed,
        "images": len(series),
        "costs": costs,
        "runtime": runtime,
    }


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--build", type=Path)
    p.add_argument("--out", type=Path)
    p.add_argument("--cpu", type=int)
    p.add_argument("--index", type=Path, default=index.ARCHIVE)
    p.add_argument("--dual", type=Path, default=forward.dual.ARCHIVE)
    p.add_argument("--reference", type=Path, default=forward.ARCHIVE)
    a = p.parse_args()
    record = chain_trials.archive(a.reference)
    forward.check(record, forward.previous(a.index, a.dual))
    if a.build:
        if a.cpu is None or not a.out:
            p.error("--build requires --cpu and --out")
        data = collect(a.build, a.cpu, a.out)
    else:
        data = chain_trials.archive(ARCHIVE)
    report = check(data, record)
    print("Requests", report["requests"], "fresh processes", report["executions"])
    for label, row in report["costs"].items():
        print(
            label,
            *(round(row[k] / 1e9, 2) for k in ("training", "build", "runtime", "total", "saving")),
            row["since"],
        )


if __name__ == "__main__":
    main()
