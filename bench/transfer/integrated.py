#!/usr/bin/env python
"""Retrain from an empty directory on the integrated compiler. Replay the old programs as regression tests."""

import argparse
import base64
import gzip
import io
import json
import os
import shutil
import struct
import subprocess
from concurrent.futures import ThreadPoolExecutor
from contextlib import redirect_stdout
from functools import partial
from pathlib import Path

import audit
import compositions
import extend
import proof_trials
import replication
import retention
import study
from study import HERE, ROOT, read, require, save
from trees import nat, nats

ARCHIVE = HERE / "results/integrated.json.gz"
REPAIRED = HERE / "results/repaired.json.gz"
BATCHES = (*retention.PREVIOUS, "shared/distance", "shared/sharing", "shared/corpus")


# One opaque closure changed when the underlying definition environment changed.
# Retain both packed source graphs. Pin the transition, verify every other node
# and demand zero attempts on this unsupported wrapper in every comparison.
CLOSURES = (
    "8aa1e071b5c51cfce2ba37554195d38c4f400156ff646ccbb00aa168e042a31d",
    "6595e4be69add47ba0800fbe83b5924693fe34f5b795541a43c73bb4afb88a8f",
)


def check_closures():
    with gzip.open(HERE / "results/closures.json.gz", "rt") as stream:
        pair = json.load(stream)
    for entry, expected in zip(pair, CLOSURES, strict=True):
        data = base64.b64decode(entry, validate=True)
        nodes = [None, None, (None,)]
        for (word,) in struct.iter_unpack("<Q", data):
            if word & 3 == 1:
                nodes.append((nodes[word >> 2],))
            else:
                require(word & 3 == 2, "invalid graph")
                nodes.append((nodes[(word >> 2) & 0x7FFFFFFF], nodes[word >> 33]))
        digest = audit.sha(f"program:{len(nodes) - 1}\n".encode() + data)
        require(digest == expected, "different closure graph")

        def tag(label):
            return nats(label.encode())

        root = nodes[-1]
        closure = root[1][0][0][1][1][1][0][1][0][1]
        first = tag("Apply"), ((tag("Const"), closure), (tag("Var"), None))
        body = tag("Apply"), (first, (tag("Var"), nat(1)))
        fn = tag("FoFn"), ((nat(2), None), body)
        require(root == (tag("FoMod"), ((fn, None), None)), "changed forwarding function")


def corpus():
    for label in BATCHES:
        name = label.split("/")[1]
        cases = study.load_suite(name)
        reference = audit.record(label, None)
        require(reference["sources"] == study.paths(name, cases), "changed regression subjects")
        yield name, cases, reference


def activate(frozen, fitted):
    objects = dict(frozen["objects"])
    for k, v in fitted["objects"].items():
        require(k not in objects, "overlapping histories")
        objects[k] = audit.sha(base64.b64decode(v, validate=True))
    return dict(frozen, objects=objects)


def learn(work, compiler, cpu):
    os.sched_setaffinity(0, {cpu})
    study.freeze(work, compiler)
    directory = work / "extended"
    extend.freeze(work, directory, study.verify(work))
    frozen = study.verify(directory)
    audit.ledger(frozen)
    proof_trials.fit(directory)
    fitted = read(directory / "fit.json")
    guide = proof_trials.validate_fit(fitted, frozen)
    # Apply the history in a fresh directory without any training intermediates.
    active = work / "active"
    active.mkdir()
    shutil.copy2(directory / "disp", active / "disp")
    proof_trials.restore(active / "store", fitted, frozen)
    save(active / "freeze.json", activate(frozen, fitted))
    study.verify(active)
    lines, _ = study.optimize(active, active / "store", ["--info"])
    require(lines == fitted["log"][-2:], "fresh activation differs")
    print("Loaded", guide, flush=True)


def rejected_sources(directory, cases, output):
    """Keep a verified source rejection in the denominator. All other test failures stop the run."""
    lines = output.splitlines()
    failed = []
    for case in cases:
        name = case.name
        test = directory / "checks/pairs" / f"{name}.test.disp"
        source = HERE / "pairs" / f"{name}.disp"
        n = len(case.checks)
        if lines.count(f"FAIL {test}: {source}: kernel verification failed: {name}") == 1:
            failed.append(name)
        else:
            require(lines.count(f"PASS {test} ({n}/{n})") == 1, f"missing source result for {name}")
    passed = sum(len(case.checks) for case in cases if case.name not in failed)
    summary = (
        f"disp test: {len(cases) - len(failed)} file(s) ok, {len(failed)} failed ({passed} passed, 0 failed)"
    )
    require(failed and lines.count(summary) == 1, "unexpected source failure")
    return failed


def check_pairs(directory, cases):
    output = io.StringIO()
    failed = []
    try:
        with redirect_stdout(output):
            study.check_specs(directory, "pairs", cases)
    except ValueError as error:
        if str(error) != "source interpretation or check failed":
            raise
        failed = rejected_sources(directory, cases, output.getvalue())
    finally:
        print(output.getvalue(), end="")
    save(directory / "rejections.json", failed)


def build(work, jobs):
    directory = work / "active"
    history = study.verify(work)
    frozen = study.verify(directory)
    require(history["active"]["equations"] == frozen["parent"], "different parent")
    for suite, cases, _ in corpus():
        print(suite, flush=True)
        if suite == "frontend":
            subprocess.run(
                [directory / "disp", "test", "--profile", HERE / suite / "examples.test.disp"],
                check=True,
                cwd=ROOT,
                timeout=420,
                env=dict(os.environ, DISP_ROOT=str(ROOT)),
            )
        elif suite == "pairs":
            check_pairs(directory, cases)
        else:
            study.check_specs(directory, suite, cases)
        study.build(directory, suite, cases, jobs)
        if suite != "pairs":
            with ThreadPoolExecutor(max_workers=jobs) as pool:
                list(pool.map(partial(prior, work, directory, history, suite), cases))
    study.verify(work)
    study.verify(directory)


def prior(work, directory, history, suite, case):
    result = study.compile_one(work, suite, case, "learned", history)
    path = directory / suite / case.name / "prior"
    if not path.exists():
        shutil.copytree(work / suite / case.name / "learned", path)
    require(read(path / "build.json") == result, "previous history build changed")


def measure(work, cpu):
    active = work / "active"
    for suite, cases, _ in corpus():
        if suite != "pairs":
            study.MODES["prior"] = 1
        try:
            study.measure(active, suite, cases, cpu)
        finally:
            study.MODES.pop("prior", None)
        if suite == "pairs":
            compositions.check_aliases(active / suite, cases)


def collect(work):
    active = work / "active"
    data = {
        "initial": read(work / "freeze.json"),
        "extended": read(work / "extended/freeze.json"),
        "fit": read(work / "extended/fit.json"),
        "rejections": read(active / "rejections.json"),
        "reports": {s: read(active / s / "results.json") for s, _, _ in corpus()},
    }
    return data


def check(data):
    parent, child = data["initial"], data["extended"]
    for record in (parent, child):
        audit.ledger(record)
    require(parent["version"] == child["version"], "changed compiler")
    require(
        parent["active"]["equations"] == child["parent"] and child["examples"][:6] == parent["examples"],
        "previous training changed",
    )
    require(child["train_ns"] == parent["train_ns"] + child["additional_ns"], "invalid training duration")
    frozen = activate(child, data["fit"])
    guide = proof_trials.validate_fit(data["fit"], child)
    reports = data["reports"]
    require(set(reports) == {k.split("/")[1] for k in BATCHES}, "incomplete regression")
    check_closures()
    seen = set()
    rejected = []
    scores = {}
    for name, cases, reference in corpus():
        report = reports[name]
        require(report["suite"] == name and report["freeze"] == frozen, "different compiler or guide")
        # The measured store also contains the guide. Audit the equation ledger separately.
        audit.audit(dict(report, freeze=child))
        require(child["active"]["equations"] != reference["freeze"]["active"]["equations"], "copied history")
        same = restored = fallback = 0
        failures = []
        changed = []
        for case in cases:
            row = report["cases"][case.name]
            previous = reference["cases"][case.name]
            if name == "pairs" and "error" in row["builds"]["plain"]:
                reason = f"disp exited 1 disp opt: kernel verification failed: {case.name}"
                require(
                    all(b.get("error", "").strip() == reason for b in row["builds"].values()),
                    "source rejection did not reproduce on every arm",
                )
                rejected.append(case.name)
                require("alias_of" not in row, "aliased a failed source")
                if "alias_of" in previous:
                    require(previous["alias_of"] in rejected, "inconsistent source rejection")
            else:
                require(row.get("alias_of") == previous.get("alias_of"), "alias changed")
            for method, build in row["builds"].items():
                if "error" not in build:
                    require(build["proof_state"] == (guide if method == "learned" else "-"), "wrong strategy")
                    original = previous["builds"]["plain"]["program"]
                    if original == CLOSURES[0]:
                        require(
                            build["program"] == CLOSURES[1] and build["attempts"] == 0, "different closure"
                        )
                        require(build["graph"] == build["program"], "unlicensed closure transformation")
                    else:
                        require(build["program"] == original, "changed target")
                    require(
                        0 <= int(build["generate_ns"]) + int(build["check_ns"]) <= build["proof_ns"],
                        "bad proof timing",
                    )
                    require(0 <= int(build["restored"]) <= int(build["proof_ops"]), "incorrect proof count")
                    if method != "learned":
                        require(int(build["restored"]) == int(build["fallbacks"]) == 0, "guided control")
            if "alias_of" in previous:
                continue
            key = previous["builds"]["plain"]["program"]
            require(key not in seen, "repeated program")
            seen.add(key)
            if "error" in row:
                failures.append(case.name)
                continue
            old = previous["builds"]["learned"]
            new = row["builds"]["learned"]
            restored += int(new["restored"]) > 0
            fallback += int(new["fallbacks"]) > 0
            same += old.get("elf") == new["elf"]
            if old.get("graph") != new["graph"]:
                changed.append(case.name)
            require(previous.get("samples") != row["samples"], "old timings reused")
        scores[name] = {
            "count": sum("alias_of" not in r for r in reference["cases"].values()),
            "failures": failures,
            "changed": changed,
            "same": same,
            "restored": restored,
            "fallback": fallback,
            "wins": {
                metric: {
                    ref: len(audit.score(report, ref, metric)[0])
                    for ref in report["limits"]
                    if ref != "learned"
                }
                for metric in ("ticks", "wall_ns")
            },
            "losses": audit.losses(report),
        }
    require(rejected == data["rejections"], "source and compiler failures disagree")
    require(
        len(seen) == 117 and CLOSURES[0] in seen and CLOSURES[1] not in seen,
        "wrong number of regression subjects",
    )
    require(len({r["affinity"] for r in reports.values()}) == 1, "different timing cores")
    return scores


def archive(path=ARCHIVE):
    with gzip.open(path, "rt") as stream:
        return json.load(stream)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group()
    for name in ("learn", "build", "measure", "pack", "archive"):
        group.add_argument("--" + name, type=Path)
    parser.add_argument("--save", type=Path)
    parser.add_argument("--compiler", type=Path)
    parser.add_argument("--jobs", type=int, default=1)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    args = parser.parse_args()
    if args.save and not args.pack:
        parser.error("--save requires --pack")
    if args.learn:
        if not args.compiler:
            parser.error("--learn requires --compiler")
        learn(args.learn.resolve(), args.compiler.resolve(), args.cpu)
    elif args.build:
        build(args.build.resolve(), args.jobs)
    elif args.measure:
        measure(args.measure.resolve(), args.cpu)
    else:
        data = collect(args.pack.resolve()) if args.pack else archive(args.archive or ARCHIVE)
        scores = check(data)
        print(
            "Equation training",
            round(data["extended"]["train_ns"] / 1e9, 2),
            "s, proof training",
            round(data["fit"]["train_ns"] / 1e9, 2),
            "s",
        )
        for name, row in scores.items():
            print(name, json.dumps(row, sort_keys=True))
        if args.save:
            with args.save.open("xb") as stream:
                stream.write(replication.compress(data))
            require(archive(args.save) == data, "archive changed")


if __name__ == "__main__":
    main()
