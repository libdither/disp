#!/usr/bin/env python
"""Run decisions two and three from a private copy of the first compiler trial.

The original launcher dispatches to the active compiler. No target or
optimization option is supplied. Validate the receipts and the saved
parent after each decision. In another copy, test rollback to the root.
"""

import argparse
import os
import re
import shutil
import subprocess
from pathlib import Path
from tempfile import TemporaryDirectory

import chain_trials
import policies
import replication
import study
import upgrade
from study import HERE, ROOT, digest, require

ARCHIVE = HERE / "results/generations.json.gz"


def run(state, compiler):
    cmd = [compiler, "evolve", f"--state-dir={state}"]
    before = (state / "compiler-latest").read_text()
    proc = subprocess.run(
        [*cmd, "--time-ms=9800000", "--expected-uses=1000"], cwd=ROOT, timeout=10400, check=False
    )
    trial = (state / "compiler-latest").read_text()
    active = (state / "compiler-active").read_text()
    require(before != trial and proc.returncode in (0, 1), "missing compiler decision")
    promoted = upgrade.READ(state, "compiler-trial", trial).decode().splitlines()[3].startswith("promoted ")
    require(promoted == (proc.returncode == 0), "wrong decision status")
    require(
        study.invoke([*cmd, "--info"], 300)[0].decode().strip() == "active " + str(exe(state, active)),
        "wrong pointer",
    )
    return trial, active


def exe(directory, active):
    key = upgrade.READ(directory, "compiler", active).decode().splitlines()[1]
    path = directory / ("disp-" + key)
    require(digest(path) == key, "changed image")
    return path


def rollback(state, compiler):
    with TemporaryDirectory() as root:
        copy = Path(root) / "rollback"
        shutil.copytree(state, copy)
        path = [(copy / "compiler-active").read_text()]
        cmd = [compiler, "evolve", f"--state-dir={copy}"]
        while True:
            parent = upgrade.READ(copy, "compiler", path[-1]).decode().splitlines()[4]
            if parent == "-":
                break
            require(parent not in path and len(path) <= 3, "wrong ancestry")
            output = study.invoke([*cmd, "--rollback"], 300)[0].decode().strip()
            require(output == "restored " + str(exe(copy, parent)), "wrong rollback")
            require((copy / "compiler-active").read_text() == parent, "rollback pointer unchanged")
            require(
                study.invoke([*cmd, "--info"], 300)[0].decode().strip() == "active " + str(exe(copy, parent)),
                "wrong rollback image",
            )
            path.append(parent)
        require((state / "compiler-active").read_text() == path[0], "modified original study")
        return path


def collect(state, compiler, initial, pointers=None):
    require(digest(compiler) == chain_trials.HELPERS[1], "wrong launcher")
    before = initial
    records = []
    for n in range(2):
        pair = pointers[n] if pointers else run(state, compiler)
        trial, _ = upgrade.record(state, before, pair)
        last = trial["receipt"].splitlines()[0]
        trial["markers"] = [
            f.name for f in state.glob("rejected-" + last + "-*") if f.read_text() == trial["trial"]
        ]
        before = trial
        records.append(trial)
    return {"trials": records, "rollback": rollback(state, compiler)}


def check(data, initial, policy):
    summary = policies.check(policy)
    selected = summary["policy"]["selected"]
    first = upgrade.decision(initial)
    require(policy["objects"]["active"] == initial["policy"], "wrong saved policy")
    require(len(data["trials"]) == 2, "incomplete campaign")
    original = initial["receipt"].splitlines()[0]
    path = [original]
    if first["accepted"]:
        path.append(initial["active"])
    result = []
    prior = initial
    for r in data["trials"]:
        d = upgrade.decision(r, prior)
        if d["strategy"] == "x86":
            require(d["recipe"] == selected, "different recipe")
        if d["accepted"]:
            path.append(r["active"])
            require(not r["markers"], "excluded a winner")
        else:
            marker = f"rejected-{prior['active']}-{d['strategy']}-{d['target']}"
            if d["strategy"] == "x86" and not d["reason"].startswith("no verified replacement fits"):
                require(selected.startswith("*") and "," not in selected, "expected a global policy")
                marker += "-" + selected[1:].replace("/", "-")
            require(
                r["markers"] == [marker] or (not r["markers"] and d["cost"] >= 9800 * 10**9),
                "incorrect exclusion",
            )
        prior = r
        result.append(d)
    require(data["rollback"] == path[::-1], "wrong rollback chain")
    return {"rounds": [first, *result], "rollback": len(path) - 1}


def main():
    p = argparse.ArgumentParser(description=__doc__)
    choice = p.add_mutually_exclusive_group()
    choice.add_argument("--continue-from", type=Path)
    choice.add_argument("--log", type=Path, help="existing log with both pairs of pointers")
    p.add_argument("--state", type=Path)
    p.add_argument("--compiler", type=Path)
    p.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    p.add_argument("--first", type=Path, default=upgrade.ARCHIVE)
    p.add_argument("--policy", type=Path, default=policies.ARCHIVE)
    p.add_argument("--out", type=Path)
    args = p.parse_args()
    initial = chain_trials.archive(args.first)[0]["evidence"]
    if args.continue_from or args.log:
        if not args.state or not args.compiler or not args.out:
            p.error("supply --state, --compiler and --out")
        state = args.state.resolve()
        os.sched_setaffinity(0, {args.cpu})
        if args.log:
            pointers = re.findall(r"^trial=\d+ latest=(\w+) active=(\w+)$", args.log.read_text(), re.MULTILINE)
            require(len(pointers) == 2, "incomplete log")
        else:
            pointers = None
            shutil.copytree(args.continue_from, state)
            require(upgrade.record(state)[0] == initial, "wrong state")
        data = collect(state, args.compiler.resolve(), initial, pointers)
    else:
        data = chain_trials.archive(ARCHIVE)
    result = check(data, initial, chain_trials.archive(args.policy))
    print(result)
    if args.continue_from or args.log:
        with args.out.open("xb") as f:
            f.write(replication.compress(data))
        require(chain_trials.archive(args.out) == data, "changed archive")


if __name__ == "__main__":
    main()
