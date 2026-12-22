#!/usr/bin/env python
"""Replay two frozen compilers on paired spellings of new conditional programs."""

import argparse
import gzip
import json
from pathlib import Path

import audit
import proof_trials
import replication
import study
from study import HERE, digest, read, require
from trees import encode

ARCHIVE = HERE / "results/conditions.json.gz"
MANIFEST = "c21e500b158bd4844b11ba3c181ef50a6aed60bcd96515fad13df8ed135d895e"
BEFORE = (
    "0c278dde29d311b2717d2fae9ea449f1a40924d0af22f1ac50ed6e8313f39626",
    "44c0c3559c5929906c373f42b3fc60050b879b68513602e7240850009babe84b",
)
AFTER = (
    "a7357834a5442ae715d54bed8617d16da3a79a17a2a29d43ac55aa5a63f74bcf",
    "4e652fe413b9f2c536a494ef61598d8eecb04f9f746eda7909f33f0eeaeedd97",
)
GROUPS = ("input", "state")
STYLES = ("inner", "outer")


def subjects():
    cases = study.load_suite("conditions")
    sources = study.paths("conditions", cases)
    require(audit.sha(json.dumps(sources, sort_keys=True).encode()) == MANIFEST, "conditions changed")
    return cases


def prepare(dest, compiler):
    cases = subjects()
    proof_trials.prepare(dest, compiler, "conditions", cases)
    version = study.verify(dest)["version"]
    require((version["inputs"], digest(compiler)) in (BEFORE, AFTER), "unexpected compiler")
    study.save(dest / "subjects.json", study.paths("conditions", cases))


def matched():
    return pair_tasks(subjects(), GROUPS, STYLES, 6)


def pair_tasks(cases, groups, styles, n):
    pairs = {}
    for case in cases:
        if case.group in groups:
            name, form = case.name.rsplit("_", 1)
            require(form in styles and form not in pairs.get(name, {}), "unexpected task spelling")
            pairs.setdefault(name, {})[form] = case
    require(len(pairs) == n, "incomplete paired study")
    for name, pair in pairs.items():
        require(set(pair) == set(styles), "missing spelling")
        a, b = (pair[style] for style in styles)
        require(a.group == b.group and a.description == b.description, "different tasks")
        for left, right in zip(a.checks + a.workloads, b.checks + b.workloads, strict=True):
            # The unary trees can be deeper than the interpreter's recursion limit.
            require(left[:-2] == right[:-2], "different workload labels")
            require(list(map(encode, left[-2])) == list(map(encode, right[-2])), "different inputs")
            require(encode(left[-1]) == encode(right[-1]), "different expected values")
    return {key: [pair[form].name for form in styles] for key, pair in pairs.items()}


def checked(row):
    build = row["builds"]["learned"]
    return (
        "samples" in row
        and build["rank"] == "1"
        and build["attempts"] == build["valid"] == 1
        and build["refused"] == build["builtin"] == 0
        and int(build["proof_ops"]) > 0
    )


def wins(data, ref="cold", metric="ticks"):
    before, after = data
    eligible = set(audit.score(after, ref, metric)[0]) & set(audit.score(after, "cold", metric)[0])
    result = []
    for name, (inner, outer) in matched().items():
        old = before["cases"][outer]
        rows = [after["cases"][side] for side in (inner, outer)]
        if (
            "samples" in old
            and old["builds"]["learned"]["law"] == "-"
            and {inner, outer} <= eligible
            and all(map(checked, rows))
            and len({r["builds"]["learned"]["law"] for r in rows}) == 1
        ):
            result.append(name)
    return result


def check(data):
    after = data[1]
    verify_runs(data, "conditions", (BEFORE, AFTER))
    tasks = matched()
    native = wins(data)
    scores = {
        f"two paired wins in {group}": sum(after["cases"][tasks[t][0]]["group"] == group for t in native) >= 2
        for group in GROUPS
    }
    rows = [row for report in data for row in report["cases"].values()]
    controls = [r for r in rows if r["group"] == "boundary"]
    scores["both controls unchanged"] = len(controls) == 4 and all(
        "samples" in r and r["aliases"]["learned"] == r["aliases"]["plain"] for r in controls
    )
    scores["all timings complete"] = all("samples" in r for r in rows)
    scores["no native regression"] = all(not audit.losses(after, ref) for ref in ("plain", "cold"))
    return scores


def verify_runs(data, suite, versions, *, extra=(), controls=None):
    before, after = data
    prior = proof_trials.previous()
    prior.update(extra)
    controls = controls or {}
    prior.update(
        row["builds"]["plain"].get("program") for row in proof_trials.archive()["native"]["cases"].values()
    )
    reference = audit.record("shared/distance", None)["freeze"]
    for report, compiler in zip(data, versions, strict=True):
        require(report["suite"] == suite, "unexpected trial")
        audit.audit(report)
        version = dict(reference["version"], inputs=compiler[0], compiler=compiler[1])
        require(report["freeze"] == dict(reference, version=version), "different compiler or ledger")
        for name, row in report["cases"].items():
            plain = row["builds"]["plain"]
            if "error" not in plain:
                if name in controls:
                    require(plain["program"] == controls[name], "changed library graph")
                else:
                    require(plain["program"] not in prior, f"reused program {name}")
            for build in row["builds"].values():
                if "error" not in build:
                    require(build["proof_state"] == "-" and int(build["restored"]) == 0, "guided build")
    require((before["affinity"], before["cpu"]) == (after["affinity"], after["cpu"]), "wrong CPU")
    for name, old in before["cases"].items():
        new = after["cases"][name]
        a, b = (r["builds"]["plain"] for r in (old, new))
        if "error" not in a and "error" not in b:
            require(a["program"] == b["program"] and a["elf"] == b["elf"], "different baseline")
        if "samples" in old and "samples" in new:
            require(old["samples"] != new["samples"], "reused measurements")


def archive(path=ARCHIVE):
    with gzip.open(path, "rt") as stream:
        return json.load(stream)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--prepare", type=Path)
    group.add_argument("--pack", type=Path, nargs=2, metavar=("BEFORE", "AFTER"))
    group.add_argument("--archive", type=Path)
    parser.add_argument("--compiler", type=Path)
    parser.add_argument("--save", type=Path)
    args = parser.parse_args()
    if bool(args.prepare) != bool(args.compiler) or bool(args.pack) != bool(args.save):
        parser.error("use --prepare with --compiler or --pack with --save")
    if args.prepare:
        prepare(args.prepare.resolve(), args.compiler.resolve())
        return
    data = (
        [read(d / "extended/conditions/results.json") for d in args.pack]
        if args.pack
        else archive(args.archive or ARCHIVE)
    )
    scores = check(data)
    for i, report in enumerate(data):
        audit.summary(("before", "after")[i] + "/conditions", report)
    for metric in ("ticks", "wall_ns"):
        for ref in ("cold", "four", "prior", "full"):
            matched_wins = wins(data, ref, metric)
            print(metric, ref, f"{len(matched_wins)}/6", *matched_wins)
    print("Criteria", scores)
    if args.save:
        with args.save.open("xb") as output:
            output.write(replication.compress(data))
        require(archive(args.save) == data, "archive differs")


if __name__ == "__main__":
    main()
