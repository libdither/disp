#!/usr/bin/env python
"""Replay both compilers. Rerun the old trained binaries in the new compiler's timed blocks."""

import argparse
import gzip
import json
import os
import shutil
from pathlib import Path

import audit
import branches
import callers
import frozen
import proof_trials
import replication
import study
from study import HERE, ROOT, digest, read, require

ARCHIVE = HERE / "results/pipelines.json.gz"
MANIFEST = "3cd31401f40b28b01e9c66345bdcd12b5ab16bbf43db8ebfe1c79b891bb95fd7"
VERSIONS = (
    (frozen.KEYS["private"], "cce8e5bbf9b0ad0b9a3796e9e48470cc28f4f08d89eb6ed9198db025e9963b80"),
    (frozen.KEYS["compose"], "d7b3b2bc6ca203e461f61ec1d2c9cd819dfb0e2fb9530d98180a561c673bf213"),
)
PILOTS = {
    "f437bc66170339c0814514ae6cf003d5faa78c8f4f12fb95e068db350cd1b6c3",
    "b50fd9c56c1c9d72d00df4e2056e1e62393fe0090791ae9cab96533063fd4231",
}
LIBRARY = {
    "trivia": "lib/syntax/cst.disp:flatten_trivia",
    "concrete": "lib/syntax/cst.disp:flatten_gtoks",
    "handlers": "lib/syntax/ext.disp:collect_ext_disp_handlers",
    "tokens": "lib/syntax/ext.disp:collect_ext_tokens",
}


def subjects():
    cases = study.load_suite("pipelines")
    sources = study.paths("pipelines", cases)
    require(audit.sha(json.dumps(sources, sort_keys=True).encode()) == MANIFEST, "pipelines changed")
    return cases


def matched():
    groups = ("state", "trailer", "preserve", "boundary")
    return branches.pair_tasks(subjects(), groups, ("direct", "mapped"), 10)


def prepare(dest, compiler):
    cases = subjects()
    proof_trials.prepare(dest, compiler, "pipelines", cases)
    version = study.verify(dest)["version"]
    require((version["inputs"], digest(compiler)) in VERSIONS, "unexpected compiler")
    study.save(dest / "subjects.json", study.paths("pipelines", cases))


def measure(parent, cpu, earlier=None):
    cases = subjects()
    i = int(earlier is not None)
    where = parent / "extended"
    record = study.verify(where)
    require((record["version"]["inputs"], digest(where / "disp")) == VERSIONS[i], "wrong compiler")
    require(read(parent / "subjects.json") == study.paths("pipelines", cases), "changed subjects")
    study.MODES["prior"] = 1
    try:
        if i:
            study.MODES["earlier"] = 1
            for c in cases:
                src = earlier / "extended/pipelines" / c.name / "learned"
                dest = where / "pipelines" / c.name / "earlier"
                if not dest.exists():
                    shutil.copytree(src, dest)
                require(read(dest / "build.json") == read(src / "build.json"), "wrong earlier build")
        study.measure(where, "pipelines", cases, cpu)
    finally:
        study.MODES.pop("prior", None)
        study.MODES.pop("earlier", None)


def reused(row, active):
    a, b = (row["builds"][k] for k in ("cold", "learned"))
    if "samples" not in row:
        return False
    laws = b["law"].split(",")
    return (
        len(laws) == 2
        and laws[0] == "compose"
        and laws[1] in active
        and b["feature"].split(",")[0] == "compose"
        and a["law"].split(",")[0] == "compose"
        and a["sites"] == b["sites"] == a["attempts"] == b["attempts"] == 2
        and a["builtin"] == b["builtin"] == b["refused"] == 0
        and b["proof_method"] == "full,full"
        and b["rank"] == "1,1"
        and b["valid"] == 2
        and int(b["proof_ops"]) > 0
    )


def wins(data, ref="cold", metric="ticks", novel=True):
    before, after = data
    active = {r["law"] for r in after["freeze"]["examples"] if r["law"] != "-" and r["phase"] == "validate"}
    eligible = set(audit.score(after, ref, metric)[0]) & set(audit.score(after, "cold", metric)[0])
    result = []
    for name, keys in matched().items():
        old = [before["cases"][k] for k in keys]
        new = [after["cases"][k] for k in keys]
        if not set(keys) <= eligible or not all(reused(row, active) for row in new):
            continue
        if not all("samples" in r for r in old):
            continue
        if novel and any(r["aliases"]["plain"] != r["aliases"]["learned"] for r in old):
            continue
        if new[0]["builds"]["learned"]["law"] == new[1]["builds"]["learned"]["law"]:
            result.append(name)
    return result


def check(data):
    before, after = data
    inventory = callers.read()
    for target in LIBRARY.values():
        require(digest(ROOT / target.split(":")[0]) == inventory["sources"][target], "library source changed")
    controls = {k: inventory["cases"][s]["cold"]["program"] for k, s in LIBRARY.items()}
    extra = PILOTS | {r["builds"]["plain"]["program"] for r in branches.archive()[1]["cases"].values()}
    branches.verify_runs(data, "pipelines", VERSIONS, extra=extra, controls=controls)
    require(
        "earlier" not in before["limits"] and after["limits"].get("earlier") == 1, "missing earlier control"
    )
    for name, row in after["cases"].items():
        earlier = before["cases"][name]["builds"]["learned"]
        require(row["builds"]["earlier"] == earlier, "wrong trained executable")
    tasks = matched()
    primary = wins(data)
    scores = {
        f"two new paired wins in {group}": sum(after["cases"][tasks[t][0]]["group"] == group for t in primary)
        >= 2
        for group in ("state", "trailer")
    }
    scores["two of these also beat four proposals"] = len(wins(data, "four")) >= 2
    rows = list(after["cases"].values())
    scores["all source and executable checks complete"] = all(
        "samples" in r for report in data for r in report["cases"].values()
    )
    boundary = [r for r in rows if r["group"] == "boundary"]
    scores["no boundary credit"] = len(boundary) == 4 and all(
        "samples" in r and r["aliases"]["cold"] == r["aliases"]["learned"] for r in boundary
    )
    scores["no native regression"] = not any(audit.losses(after, ref) for ref in ("plain", "cold"))
    return scores


def archive(path=ARCHIVE):
    with gzip.open(path, "rt") as stream:
        return json.load(stream)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--prepare", type=Path)
    group.add_argument("--measure", type=Path)
    parser.add_argument("--earlier", type=Path)
    group.add_argument("--pack", type=Path, nargs=2, metavar=("BEFORE", "AFTER"))
    group.add_argument("--archive", type=Path)
    parser.add_argument("--compiler", type=Path)
    parser.add_argument("--save", type=Path)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    args = parser.parse_args()
    if bool(args.prepare) != bool(args.compiler) or bool(args.pack) != bool(args.save):
        parser.error("use --prepare with --compiler or --pack with --save")
    if args.prepare:
        prepare(args.prepare.resolve(), args.compiler.resolve())
        return
    if args.measure:
        measure(args.measure.resolve(), args.cpu, args.earlier.resolve() if args.earlier else None)
        return
    data = (
        [read(d / "extended/pipelines/results.json") for d in args.pack]
        if args.pack
        else archive(args.archive or ARCHIVE)
    )
    scores = check(data)
    for i, report in enumerate(data):
        audit.summary(("before", "after")[i] + "/pipelines", report)
    for metric in ("ticks", "wall_ns"):
        print(metric, "previously unchanged", wins(data, "cold", metric))
        for ref in ("cold", "earlier", "four", "prior", "full"):
            print(metric, ref, wins(data, ref, metric, False))
        print("Library over plain", sorted(set(audit.score(data[1], "plain", metric)[0]) & LIBRARY.keys()))
        print("Library over cold", sorted(set(audit.score(data[1], "cold", metric)[0]) & LIBRARY.keys()))
    print("Criteria", scores)
    if args.save:
        with args.save.open("xb") as output:
            output.write(replication.compress(data))
        require(archive(args.save) == data, "archive differs")


if __name__ == "__main__":
    main()
