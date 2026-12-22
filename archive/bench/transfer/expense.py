#!/usr/bin/env python
"""Follow-up on the expansion study. Is one trained proposal actually cheaper?

The depth of fresh search was chosen with hindsight. The first equation
that worked on this set was number ten. Run it, four, enumeration and one
trained proposal in fresh processes on a single core. Include all programs
and charge for verifying and loading the store. Exclude benchmark setup.
The proof guide is off. Repeat eight times, twice through a balanced Latin
square. A clear build win requires a paired median of at least 1.20 and
at least seven of eight positive pairs. Model the cost of training once.
"""

import argparse
import gzip
import json
import math
import os
import shutil
from pathlib import Path
from random import Random
from statistics import median

import audit
import chain_trials
import replication
import study
from study import HERE, digest, read, require, save
from trees import encode

ARCHIVE = HERE / "results/expense.json.gz"
MODES = {"learned": 1, "four": 4, "ten": 10, "full": 512}
ROUNDS = 8
SUITE = "windows"
METRICS = ("elapsed_ns", "search_ns", "proof_ns")
IDENTITY = (
    "program",
    "graph",
    "elf",
    "feature",
    "state",
    "sites",
    "attempts",
    "rank",
    "refused",
    "valid",
    "builtin",
    "law",
    "proof_ops",
    "proof_method",
)


def schedule(cases):
    rng = Random(study.SEED + 79)
    orders = [[list(MODES)[(start + d) % 4] for d in (0, 1, 3, 2)] for start in range(4)]
    for _ in range(ROUNDS // 4):
        by_case = {case.name: rng.sample(orders, 4) for case in cases}
        for i in range(4):
            yield [(c.name, by_case[c.name][i]) for c in rng.sample(cases, len(cases))]


def collect(source, output, core):
    os.sched_setaffinity(0, {core})
    frozen = study.verify(source)
    chain_trials.expect(frozen, chain_trials.HELPERS)
    cases = chain_trials.subjects(SUITE)
    by_name = {c.name: c for c in cases}
    history = audit.ledger(frozen)
    output.mkdir(parents=True)
    save(output / "config.json", {"affinity": core, "history": frozen, "sources": study.paths(SUITE, cases)})
    study.MODES["ten"] = MODES["ten"]
    try:
        for r, batch in enumerate(schedule(cases)):
            folder = output / str(r)
            folder.mkdir()
            shutil.copy2(source / "disp", folder / "disp")
            shutil.copytree(source / "store", folder / "store")
            save(folder / "freeze.json", frozen)
            require(study.verify(folder) == frozen, "changed independent copy")
            rows = []
            for name, order in batch:
                case = by_name[name]
                builds = {k: study.compile_one(folder, SUITE, case, k, frozen) for k in order}
                for k, b in builds.items():
                    require("error" not in b, f"build failed {name} {k} {b.get('error')}")
                    path = folder / SUITE / name / k
                    if k == "learned":
                        require(
                            all((path / "state" / p).read_bytes() == v for p, v in history.items()),
                            "changed measured rules",
                        )
                    exe = path / "run"
                    require(b["elf"] == digest(exe), "changed image")
                    # This check and image hashing are outside the compilation timer.
                    args, answer = case.checks[r % len(case.checks)]
                    study.execute(exe, b"".join(map(encode, args)), encode(answer), False)
                rows.append({"name": name, "order": order, "builds": builds})
                save(folder / "round.json", rows)
            require(study.verify(folder) == frozen, "ledger changed during builds")
    finally:
        study.MODES.pop("ten")
    require(study.verify(source) == frozen and chain_trials.subjects(SUITE), "source changed")


def read_run(path):
    return dict(
        read(path / "config.json"), rounds=[read(path / str(i) / "round.json") for i in range(ROUNDS)]
    )


def paired(rows, key, ref):
    before, after = ([r[k][key] for r in rows] for k in (ref, "learned"))
    faster = sum(b > a for a, b in zip(after, before, strict=True))
    slower = sum(b < a for a, b in zip(after, before, strict=True))
    if not any(before + after):
        ratio = 1
    elif not all(before + after):
        ratio = None
    else:
        ratio = median(b / a for a, b in zip(after, before, strict=True))
    return {
        "ratio": ratio,
        "win": ratio is not None and ratio >= 1.2 and faster >= 7,
        "loss": ratio is not None and ratio <= 1 / 1.2 and slower >= 7,
        "faster": faster,
        "extra": median(a - b for a, b in zip(after, before, strict=True)),
    }


def check(data, results):
    reference = results[0]
    cases = chain_trials.subjects(SUITE)
    require(
        reference["suite"] == SUITE and data["sources"] == reference["sources"] == study.paths(SUITE, cases),
        "different sources",
    )
    require(data["history"] == reference["freeze"], "different history")
    chain_trials.expect(data["history"], chain_trials.HELPERS)
    require(len(data["rounds"]) == ROUNDS, "missing round")
    require(type(data["affinity"]) is int and data["affinity"] >= 0, "invalid core")
    by_case = {case.name: [] for case in cases}
    seen = set()
    for expected, batch in zip(schedule(cases), data["rounds"], strict=True):
        require([(row["name"], row["order"]) for row in batch] == expected, "wrong order")
        for row in batch:
            builds = row["builds"]
            require(set(builds) == MODES.keys(), "missing baseline")
            audit.verify_trials(builds, data["history"], MODES)
            name = row["name"]
            primary = reference["cases"][name]["builds"]
            for label, b in builds.items():
                require(
                    "error" not in b
                    and b["proof_state"] == "-"
                    and not int(b["restored"])
                    and not int(b["fallbacks"]),
                    "unexpected proof choice",
                )
                if by_case[name]:
                    previous = by_case[name][0][label]
                    require(all(previous[k] == b[k] for k in IDENTITY), "different search between rounds")
                if label == "ten":
                    # Check the new control against a timed executable before using its timings.
                    require(
                        any(b["elf"] == t["elf"] and b["graph"] == t["graph"] for t in primary.values()),
                        "new control needs separate timing",
                    )
                    require(b["program"] == primary["plain"]["program"], "changed target")
                else:
                    require(all(primary[label][k] == b[k] for k in IDENTITY), "changed search or output")
                token = (b["prepare_ns"], b["search_ns"], b["emit_ns"], b["elapsed_ns"])
                require(token not in seen, "reused build")
                seen.add(token)
            by_case[name].append(builds)
    return {
        name: {
            "time": {k: {key: median(r[k][key] for r in rows) for key in METRICS} for k in MODES},
            "comparisons": {
                k: {key: paired(rows, key, k) for key in METRICS} for k in MODES if k != "learned"
            },
            "images": {k: rows[0][k]["elf"] for k in MODES},
            "attempts": {k: rows[0][k]["attempts"] for k in MODES},
        }
        for name, rows in by_case.items()
    }


def budget(summary, report, ref):
    build = saving = 0
    for name, result in summary.items():
        build += result["comparisons"][ref]["elapsed_ns"]["extra"]
        row = report["cases"][name]
        matches = [mode for mode, b in row["builds"].items() if b["elf"] == result["images"][ref]]
        require(matches, "unmeasured control")
        raw = row["samples"][row["large"]]["wall_ns"]["raw"]
        before, after = (raw[row["aliases"][m]] for m in (matches[0], "learned"))
        saving += median(b - a for b, a in zip(before, after, strict=True))
    training = report["freeze"]["train_ns"]
    return {
        "build": build,
        "saving": saving,
        "training": training,
        "payback": max(0, math.ceil((build + training) / saving)) if saving > 0 else None,
    }


def archive(path=ARCHIVE):
    with gzip.open(path, "rt") as src:
        return json.load(src)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    steps = p.add_mutually_exclusive_group()
    steps.add_argument(
        "--collect", type=Path, help="directory with an optimizer and an eight-example history"
    )
    steps.add_argument("--pack", type=Path)
    steps.add_argument("--archive", type=Path)
    p.add_argument("--windows", type=Path, default=chain_trials.WINDOWS)
    p.add_argument("--out", type=Path)
    p.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    args = p.parse_args()
    if bool(args.out) != bool(args.collect or args.pack):
        p.error("use --out with --collect or --pack")
    if args.collect:
        collect(args.collect.resolve(), args.out.resolve(), args.cpu)
        return
    data = read_run(args.pack) if args.pack else archive(args.archive or ARCHIVE)
    results = chain_trials.archive(args.windows)
    chain_trials.check(results)
    summary = check(data, results)
    for k in MODES:
        n = sum(r["images"][k] == r["images"]["learned"] for r in summary.values())
        print(k, n, "matches", sum(r["attempts"][k] for r in summary.values()), "attempts")
        for key in METRICS:
            print(key, round(sum(r["time"][k][key] for r in summary.values()) / 1e9, 2))
            if k != "learned":
                votes = [r["comparisons"][k][key] for r in summary.values()]
                print("wins", sum(v["win"] for v in votes), "losses", sum(v["loss"] for v in votes))
        if k != "learned":
            print([budget(summary, report, k) for report in results])
    if args.pack:
        with args.out.open("xb") as output:
            output.write(replication.compress(data))
        require(archive(args.out) == data, "changed archive")


if __name__ == "__main__":
    main()
