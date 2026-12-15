#!/usr/bin/env python
"""Extend a private copy of the ledger. Keep the previous generation as an executable control."""

import argparse
import os
import shutil
import subprocess
from pathlib import Path

import study
from study import HERE, digest, fields, read, require, save

SUITE = "extension"
EXTRA = ["reservation", "words"]


def inputs():
    return {
        str(p.relative_to(HERE)): digest(p)
        for p in [Path(__file__), HERE / "EXTENSION.md", *(HERE / "extend").glob("*.disp")]
    }


def freeze(parent, directory, history):
    directory.mkdir()
    shutil.copy2(parent / "disp", directory / "disp")
    store = directory / "store"
    shutil.copytree(parent / "store", store)
    initial = inputs()
    args = [
        f"--{phase}-target={HERE / 'extend' / (name + '.disp')}:{name}"
        for phase, name in zip(["train", "validation"], EXTRA, strict=True)
    ]
    lines, elapsed = study.optimize(directory, store, args)
    reload, _ = study.optimize(directory, store, ["--info"])
    require(reload == [lines[-1]], "extended store did not survive reload")
    extra = [dict(fields(line), phase=line.split()[0]) for line in lines[:-1]]
    examples = history["examples"] + extra
    require(
        len(extra) == 2 and len({row["program"] for row in examples}) == len(examples),
        "invalid training ids",
    )
    # Duplicate keys in --info are newest first, matching the learner's lookup.
    active = dict(reversed([part.split("=", 1) for part in lines[-1].split()]))
    require(initial == inputs() and study.verify(parent) == history, "input changed")
    require(study.version(directory) == history["version"], "compiler changed")
    result = {
        "version": history["version"],
        "parent": history["active"]["equations"],
        "additional_inputs": initial,
        "examples": examples,
        "active": active,
        "train_ns": elapsed + history["train_ns"],
        "additional_ns": elapsed,
        "objects": {f.name: digest(f) for f in store.iterdir() if f.is_file()},
    }
    save(directory / "freeze.json", result)
    print(*lines, sep="\n")
    print(f"Extending the history took {elapsed / 1e9:.2f} s")


def prior_build(parent, directory, history, case):
    # A normal learned build with the original store. Give it the label
    # "prior" only after the study runner checked its state and measured it.
    result = study.compile_one(parent, SUITE, case, "learned", history)
    dest = directory / SUITE / case.name / "prior"
    if not dest.exists():
        shutil.copytree(parent / SUITE / case.name / "learned", dest)
    require(result == read(dest / "build.json"), "different prior build")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["freeze", "check", "build", "measure"])
    parser.add_argument("parent", type=Path)
    parser.add_argument("--jobs", type=int, default=1)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    args = parser.parse_args()
    parent = args.parent.resolve()
    history = study.verify(parent)
    directory = parent / "extended"
    if args.action == "freeze":
        freeze(parent, directory, history)
        return
    frozen = study.verify(directory)
    require(frozen["parent"] == history["active"]["equations"], "wrong parent")
    require(inputs() == frozen["additional_inputs"], "extension inputs changed")
    cases = study.load_suite(SUITE)
    require(len(cases) == len({case.name for case in cases}), "duplicate case name")
    if args.action == "check":
        subprocess.run(
            [directory / "disp", "test", "--profile", HERE / "extend" / "examples.test.disp"],
            check=True,
            cwd=study.ROOT,
            env=dict(os.environ, DISP_ROOT=str(study.ROOT)),
            timeout=300,
        )
        study.check_specs(directory, SUITE, cases)
    elif args.action == "build":
        study.build(directory, SUITE, cases, args.jobs)
        for case in cases:
            prior_build(parent, directory, history, case)
    else:
        previous = {
            r["builds"]["plain"]["program"]
            for file in parent.glob("*/results.json")
            for r in read(file)["cases"].values()
            if "program" in r["builds"]["plain"]
        }
        for case in cases:
            case_dir = directory / SUITE / case.name
            require(
                read(case_dir / "plain/build.json").get("program") not in previous,
                "duplicate from prior cohort",
            )
            prior = read(case_dir / "prior/build.json")
            require("error" in prior or prior["state"] == frozen["parent"], "wrong prior state")
        # Only this process measures the additional arm. The other five
        # configurations and the timing and scoring code are unchanged.
        study.MODES["prior"] = 1
        study.measure(directory, SUITE, cases, args.cpu)
    require(inputs() == frozen["additional_inputs"], "extension inputs changed")
    study.verify(directory)
    study.verify(parent)


if __name__ == "__main__":
    main()
