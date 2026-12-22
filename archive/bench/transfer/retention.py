#!/usr/bin/env python
"""Recompile the previous programs with a frozen history. Compare bytes without retiming."""

import argparse
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import study
from study import HERE, read, require
from trees import encode

FIRST = ("first/holdout", "first/confirmation")
PREVIOUS = FIRST + ("final/extension", "final/frontend", "final/followup", "final/pairs", "ordered/challenge")


def replay(directory, frozen, label, jobs, result, qualified):
    _, suite = label.split("/")
    original = read(HERE / "results" / f"{label}.json")
    cases = study.load_suite(suite)
    require(original["sources"] == study.paths(suite, cases), "different original examples")
    rows = original["cases"]

    def check(case):
        name = case.name
        old = rows[name]["builds"]["learned"]
        new = study.compile_one(directory, suite, case, "learned", frozen)
        if "error" not in new:
            require(old["program"] == new["program"], "different subject")
            if new["elf"] != old["elf"]:
                print(f"{name} changed, checking the new binary", flush=True)
                exe = directory / suite / name / "learned/run"
                samples = [*case.checks, *((a, y) for _, a, y in case.workloads)]
                for args, answer in samples:
                    for timed in (False, True):
                        study.execute(exe, b"".join(map(encode, args)), encode(answer), timed)
                new = dict(new, checked=len(samples))
        return (f"{suite}/{name}" if qualified else name), new

    with ThreadPoolExecutor(max_workers=jobs) as pool:
        subjects = [c for c in cases if "alias_of" not in rows[c.name]]
        for key, build in pool.map(check, subjects):
            require(key not in result, "duplicate example")
            result[key] = build
    require(original["sources"] == study.paths(suite, cases), "source changed while compiling")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("parent", type=Path)
    parser.add_argument("--jobs", type=int, default=1)
    parser.add_argument("--all", action="store_true", help="include the later cohorts and library coverage")
    args = parser.parse_args()
    directory = args.parent.resolve() / "extended"
    frozen = study.verify(directory)
    result = {
        "compiler": frozen["version"]["compiler"],
        "state": frozen["active"]["equations"],
        "cases": {},
    }
    require(len(frozen["examples"]) == 8, "expected the extended history")
    for label in PREVIOUS if args.all else FIRST:
        replay(directory, frozen, label, args.jobs, result["cases"], args.all)
    study.verify(directory)
    study.save(directory / "retention.json", result)


if __name__ == "__main__":
    main()
