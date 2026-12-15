#!/usr/bin/env python
"""Repeat the frozen six-arm experiment on fresh programs, without another training run."""

import argparse
import os
import shutil
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import extend
import study
from study import read, require


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["check", "build", "measure"])
    parser.add_argument("parent", type=Path)
    parser.add_argument("--jobs", type=int, default=1)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    parser.add_argument(
        "--suite",
        choices=["followup", "distance", "challenge", "sharing", "corpus", "encoding", "proofs", "conditions", "pipelines"],
        default="followup",
    )
    args = parser.parse_args()
    parent = args.parent.resolve()
    directory = parent / "extended"
    history = study.verify(parent)
    frozen = study.verify(directory)
    require(history["active"]["equations"] == frozen["parent"], "different parent")
    require(extend.inputs() == frozen["additional_inputs"], "training sources changed")
    suite = args.suite
    cases = study.load_suite(suite)
    require(len({c.name for c in cases}) == len(cases), "duplicate name")
    if args.action == "check":
        study.check_specs(directory, suite, cases)
    elif args.action == "build":
        study.build(directory, suite, cases, args.jobs)

        def prior(case):
            result = study.compile_one(parent, suite, case, "learned", history)
            dest = directory / suite / case.name / "prior"
            if not dest.exists():
                shutil.copytree(parent / suite / case.name / "learned", dest)
            require(read(dest / "build.json") == result, "prior result changed")

        with ThreadPoolExecutor(max_workers=args.jobs) as pool:
            list(pool.map(prior, cases))
    else:
        for case in cases:
            build = read(directory / suite / case.name / "prior/build.json")
            require(
                "error" in build or build["state"] == frozen["parent"],
                "prior state mismatch",
            )
        study.MODES["prior"] = 1
        study.measure(directory, suite, cases, args.cpu)
    study.verify(parent)
    study.verify(directory)


if __name__ == "__main__":
    main()
