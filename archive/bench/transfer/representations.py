#!/usr/bin/env python
"""Restore both law generations and check the paired representation experiment."""

import argparse
import gzip
import json
import shutil
from collections import Counter
from pathlib import Path

import audit
import replication
import study
from study import require

ARCHIVE = audit.RESULTS / "encodings.json.gz"
MANIFEST = "4e2f250c46f266522718b815c1afce6361cb338c1349b767946e7eee2116f9ae"
KEY = "shared/encoding"
KINDS = ("stem", "fork")
GROUPS = ("advance", "seal")


def sources():
    manifest = study.paths("encoding", study.load_suite("encoding"))
    require(
        audit.sha(json.dumps(manifest, sort_keys=True).encode()) == MANIFEST, "representation input changed"
    )
    return manifest


def prepare(folder, compiler, runs):
    manifest = sources()
    child = audit.audit(audit.record("shared/distance", runs))["freeze"]
    parent = audit.audit(audit.record("final/frontend", runs))["freeze"]
    require(child["parent"] == parent["active"]["equations"], "different previous history")
    parent = dict(parent, version=child["version"], trained_with=parent["version"])
    for dest, snapshot in ((folder, parent), (folder / "extended", child)):
        dest.mkdir(parents=True)
        shutil.copy2(compiler, dest / "disp")
        store = dest / "store"
        store.mkdir()
        for key, data in audit.ledger(snapshot).items():
            (store / key).write_bytes(data)
        study.save(dest / "freeze.json", snapshot)
        require(study.verify(dest) == snapshot, "different compiler")
        info, _ = study.optimize(dest, store, ["--info"])
        require(study.fields(info[-1]) == snapshot["active"], "activation changed")
    study.save(folder / "subjects.json", manifest)
    print(f"Restored both histories. Inputs {MANIFEST}")


def problems(report):
    kinds = {s.split("_", 1)[0] for s in report["cases"]}
    require(kinds == set(KINDS), "wrong representations")
    tasks = {n.split("_", 1)[1] for n in report["cases"]}
    require(len(tasks) == 8 and len(report["cases"]) == 16, "incomplete pairs")
    return {t: [f"{k}_{t}" for k in KINDS] for t in sorted(tasks)}


def paired_wins(runs, ref, metric="ticks"):
    both = set.intersection(*(set(audit.score(r, ref, metric)[0]) for r in runs))
    return [task for task, names in problems(runs[0]).items() if both.issuperset(names)]


def check(runs, originals):
    """Compare with the earlier samples while leaving those frozen reports unchanged."""
    require(len(runs) == len(originals) == 2, "need two independent runs")
    profiles = set()
    for raw, previous in zip(runs, originals, strict=True):
        data = audit.audit(raw)
        require(data["suite"] == "encoding" and data["sources"] == sources(), "changed encoding inputs")
        frozen = previous["shared/distance"]
        require(data["freeze"] == frozen["freeze"] and data["affinity"] == frozen["affinity"], "wrong run")
        seen = set()
        for batch in previous.values():
            for row in batch["cases"].values():
                seen.add(row["builds"]["plain"].get("program"))
                profiles.update(row["builds"]["learned"].get("feature", "").split(","))
        for name, item in data["cases"].items():
            identity = item["builds"]["plain"].get("program")
            require(not identity or identity not in seen, f"reused graph {name}")
    a, b = runs
    require(a["affinity"] != b["affinity"], "same CPU")
    list(replication.compare({KEY: a}, {KEY: b}, (KEY,)))
    for name, row in a["cases"].items():
        left, right = (d["cases"][name]["builds"]["learned"] for d in runs)
        if "error" not in left and "error" not in right:
            require(left["feature"] == right["feature"], f"changed profile {name}")
    distances = audit.consumer_distances(a)
    tasks = problems(a)
    paired = paired_wins(runs, "cold")
    scores = {}
    for group in GROUPS:
        wins = [t for t in paired if a["cases"][tasks[t][0]]["group"] == group]
        counts = Counter()
        for task in wins:
            eligible = set()
            for name in tasks[task]:
                profile = a["cases"][name]["builds"]["learned"]["feature"]
                if profile not in profiles and distances.get(name, 0) >= 2:
                    eligible.add(profile)
            counts.update(eligible)
        scores[f"two paired wins on a new profile in {group}"] = max(counts.values(), default=0) >= 2
    scores["two paired wins also over four attempts"] = len(set(paired) & set(paired_wins(runs, "four"))) >= 2
    rows = [r for d in runs for r in d["cases"].values()]
    scores["all checks and timings completed"] = all("samples" in r for r in rows)
    boundary = [r for r in rows if r["group"] == "boundary"]
    scores["both controls unchanged"] = len(boundary) == 8 and all(
        "samples" in r and r["aliases"]["learned"] == r["aliases"]["plain"] for r in boundary
    )
    scores["no native regression"] = all(not audit.losses(r) for r in runs)
    return scores


def read(path=ARCHIVE):
    with gzip.open(path, "rt") as stream:
        return json.load(stream)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    audit.add_runs(parser)
    parser.add_argument("--prepare", type=Path, help="new directory for one six-way experiment")
    parser.add_argument("--compiler", type=Path)
    parser.add_argument("--pack", type=Path, nargs=2, metavar=("ORIGINAL", "REPEAT"))
    parser.add_argument("--save", type=Path, help="write both verified runs to a new .json.gz")
    args = parser.parse_args()
    if args.prepare or args.compiler:
        if not (args.prepare and args.compiler) or args.pack or args.save:
            parser.error("prepare needs --prepare and --compiler only, plus an optional --archive or --runs")
        prepare(args.prepare.resolve(), args.compiler, args.runs)
        return
    if bool(args.pack) != bool(args.save):
        parser.error("use --pack together with --save")
    repeat = args.runs if args.runs else audit.archive(replication.ARCHIVE)
    originals = [dict(audit.reports(runs=source)) for source in (None, repeat)]
    data = (
        [study.read(folder / "extended/encoding/results.json") for folder in args.pack]
        if args.pack
        else read()
    )
    criteria = check(data, originals)
    for report in data:
        print("CPU", report["affinity"])
        audit.summary(KEY, report)
    for metric in ("ticks", "wall_ns"):
        for ref in ("plain", "cold", "four", "prior", "full"):
            wins = paired_wins(data, ref, metric)
            print(metric, ref, f"{len(wins)}/8", *wins)
    print("Identical learned executables, count and differences", replication.identity(*data))
    print("Criteria", criteria)
    if args.save:
        with args.save.open("xb") as stream:
            stream.write(replication.compress(data))
        require(read(args.save) == data, "archive differs")


if __name__ == "__main__":
    main()
