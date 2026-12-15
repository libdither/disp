#!/usr/bin/env python
"""Measure the two compiler changes in isolation and together.

Freeze all four actual images, including the rejected first emitter. No new
selection. For each of the twelve programs run two balanced four-period
Williams designs per physical core, shuffled independently by block. Check
the exact old input, proof record and output ELF for each new process. A
gain requires 7/8 faster, including 5/8 by >=5%, on both cores. Count the
remaining programs. Report timing interaction descriptively, not as a new
selection test. The comparisons were motivated by the two adoption results.
"""

import argparse
import os
from pathlib import Path
from random import Random
from statistics import median
from tempfile import TemporaryDirectory

import activation
import audit
import chain_trials
import native_trials
import replication
import study
from study import HERE, digest, read, require, save

ARCHIVE = HERE / "results/factorial.json.gz"
EMIT = "x86_emit_fo_mod_opt"
VERIFY = "x86_verify_opt_emit"
METHODS = ("parent", "emitter", "verifier", "both")
EDGES = (
    ("parent", "emitter"),
    ("parent", "verifier"),
    ("parent", "both"),
    ("verifier", "both"),
    ("emitter", "both"),
)
DESIGN = (0, 1, 3, 2)


def expected(trials):
    first, second = activation.steps(trials)
    require(
        first["active"] == [VERIFY] and second["active"] == [VERIFY, EMIT],
        "the observed two switches are required for this diagnostic",
    )
    return {
        "parent": activation.PARENT,
        "emitter": first["candidates"][EMIT]["compiler"],
        "verifier": first["compiler"],
        "both": second["compiler"],
    }


def audit_pair(parent, checker, root, trials):
    require(
        digest(parent) == activation.PARENT and digest(checker) == activation.CHECKER, "different compiler"
    )
    require(activation.frozen.key(parent.parent) == activation.KEY, "changed compiler sources")
    root.mkdir(parents=True)
    ids = expected(trials)
    logs = {}
    for m, name in (("emitter", EMIT), ("verifier", VERIFY)):
        path = root / m
        lines = activation.run(checker, parent.parent, ["build-view", path, name])
        require(
            digest(path) == ids[m] and lines == ["verified " + name, str(path.stat().st_size)], "bad image"
        )
        activation.image_check(parent, path, 1)
        logs[name] = lines
    save(root / "audit.json", logs)


def schedule(names, core):
    rng = Random(f"{study.SEED}/two-views/{core}")
    order = {}
    for block in range(2):
        for name in sorted(names):
            labels = rng.sample(METHODS, 4)
            order[name] = [[labels[(i + j) % 4] for j in DESIGN] for i in rng.sample(range(4), 4)]
        for j in range(4):
            for name in rng.sample(sorted(names), len(names)):
                yield name, 4 * block + j, order[name][j]


def collect(parent, state, emitter, verifier, selection, core, work):
    os.sched_setaffinity(0, {core})
    logs = selection["trials"]
    both = activation.current(parent, state, logs)
    methods = {"parent": parent, "verifier": verifier, "emitter": emitter, "both": both}
    ids = expected(logs)
    require({k: digest(x) for k, x in methods.items()} == ids, "different compiler")
    sizes = {}
    for k in ("verifier", "emitter"):
        sizes[k] = activation.image_check(parent, methods[k], 1)["size"]
    cases = {c.name: c for c in chain_trials.subjects("windows")}
    reference = chain_trials.archive(chain_trials.WINDOWS)[0]
    ledger = audit.ledger(reference["freeze"])
    work.mkdir(parents=True)
    result = {"ids": ids, "core": core, "sizes": sizes, "runs": []}
    for name, i, order in schedule(cases, core):
        measurements = {}
        for m in order:
            with TemporaryDirectory(dir=work) as scratch:
                row = native_trials.compile_program(methods[m], cases[name], Path(scratch), ledger, None)
                native_trials.check_program(row, reference["cases"][name]["builds"]["learned"])
                measurements[m] = row
        result["runs"].append({"name": name, "round": i, "order": order, "builds": measurements})
        save(work / "results.json", result)
        print(i + 1, name, *(f"{m} {measurements[m]['process_ns'] / 1e9:.3f}" for m in order), flush=True)
    require({k: digest(x) for k, x in methods.items()} == ids, "compiler changed during trial")


def paired(left, right):
    changes = [a - b for a, b in zip(left, right, strict=True)]
    wins = sum(x > 0 for x in changes)
    large = sum(delta * 20 >= a for delta, a in zip(changes, left, strict=True))
    return {
        "wins": wins,
        "large": large,
        "met": wins >= 7 and large >= 5,
        "saving": median(changes),
        "ratio": median(a / b for a, b in zip(left, right, strict=True)),
    }


def assess(trial, ids, audits, cases):
    require(trial["ids"] == ids, "different binary")
    for m, key in (("emitter", EMIT), ("verifier", VERIFY)):
        require(audits[key] == ["verified " + key, str(trial["sizes"][m])], "missing machine check")
    values = {name: {k: [] for k in METHODS} for name in cases}
    require(len(trial["runs"]) == 8 * len(cases), "omitted a run")
    for row, (name, i, order) in zip(trial["runs"], schedule(cases, trial["core"]), strict=True):
        require((row["name"], row["round"], row["order"]) == (name, i, order), "changed schedule")
        require(set(row["builds"]) == set(METHODS), "different controls")
        for k, m in row["builds"].items():
            native_trials.check_program(m, cases[name]["builds"]["learned"])
            require(type(m["process_ns"]) is int and m["process_ns"] > 0, "bad duration")
            values[name][k].append(m["process_ns"])
    require(
        len({tuple(s) for r in values.values() for s in r.values()}) == 4 * len(cases),
        "duplicate measurements",
    )
    return values


def check(data, selection, windows):
    activation.check(selection)
    ids = expected(selection["trials"])
    cases = windows["cases"]
    left, right = data["cores"]
    require(left["core"] != right["core"] and left["runs"] != right["runs"], "one run")
    traces = [assess(t, ids, data["audit"], cases) for t in [left, right]]
    totals = [{m: sum(median(r[m]) for r in run.values()) for m in METHODS} for run in traces]
    edges = {}
    for a, b in EDGES:
        rows = {k: [paired(t[k][a], t[k][b]) for t in traces] for k in cases}
        edges[a + "_" + b] = {
            "wins": [k for k, v in rows.items() if all(r["met"] for r in v)],
            "losses": [k for k in cases if all(paired(t[k][b], t[k][a])["met"] for t in traces)],
            "saving": [sum(r[i]["saving"] for r in rows.values()) for i in (0, 1)],
            "results": rows,
        }
    return {
        "totals": totals,
        "edges": edges,
        "cores": [left["core"], right["core"]],
        "runs": sum(len(c["runs"]) * len(METHODS) for c in (left, right)),
        "interaction": [r["emitter"] + r["verifier"] - r["parent"] - r["both"] for r in totals],
    }


def pack(cores, audits, selection, output):
    data = {"cores": [read(p / "results.json") for p in cores], "audit": read(audits)}
    check(data, selection, chain_trials.archive(chain_trials.WINDOWS)[0])
    with output.open("xb") as f:
        f.write(replication.compress(data))
    require(chain_trials.archive(output) == data, "archive differs")
    return data


def reconstruct(root, lean, trial):
    """Recreate the measured treatment groups, without repeating the timing-based adoption decision."""
    stages = activation.check(trial)
    expected(trial["trials"])
    parent = activation.build(root / "original", lean)
    checker = activation.build(root / "checker", lean, True)
    state = root / "groups"
    state.mkdir()
    for stage in stages:
        file = state / ("tool-" + stage["selected"])
        lines = activation.run(checker, parent.parent, ["build-view", file, *stage["active"]])
        require(
            lines == ["verified " + x for x in stage["active"]] + [str(file.stat().st_size)],
            "incomplete check",
        )
        require(digest(file) == stage["compiler"], "different reconstructed binary")
        (state / stage["pointer"]).write_text(stage["body"])
        (state / "chosen").write_text(stage["pointer"])
    activation.current(parent, state, trial["trials"])
    return parent, checker, state


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--run", type=Path)
    p.add_argument("--cpu", type=int, nargs=2)
    p.add_argument("--parent", type=Path)
    p.add_argument("--state", type=Path)
    p.add_argument("--checker", type=Path)
    p.add_argument("--selection", type=Path)
    p.add_argument("--lean", type=Path)
    p.add_argument("--out", type=Path)
    a = p.parse_args()
    trial = read(a.selection) if a.selection else chain_trials.archive(activation.ARCHIVE)["selection"]
    if a.run:
        root = a.run.resolve()
        if a.lean:
            a.parent, a.checker, a.state = reconstruct(root / "reproduction", a.lean.resolve(), trial)
        if not all((a.parent, a.state, a.checker, a.cpu, a.out)):
            p.error("supply --out --cpu A B and either --lean or --parent --checker --state")
        audit_pair(a.parent, a.checker, root / "controls", trial["trials"])
        cores = []
        for c in a.cpu:
            cores.append(root / str(c))
            collect(
                a.parent,
                a.state,
                root / "controls" / "emitter",
                root / "controls" / "verifier",
                trial,
                c,
                cores[-1],
            )
        data = pack(cores, root / "controls" / "audit.json", trial, a.out)
    else:
        data = chain_trials.archive(ARCHIVE)
    result = check(data, trial, chain_trials.archive(chain_trials.WINDOWS)[0])
    print("Checked", result["runs"], "builds", result["totals"])
    for edge, row in result["edges"].items():
        print(edge, len(row["wins"]), "won", len(row["losses"]), "lost", row["saving"])


if __name__ == "__main__":
    main()
