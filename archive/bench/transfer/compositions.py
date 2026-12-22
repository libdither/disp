#!/usr/bin/env python
"""Use the same timing harness on the complete grid of unary library calls."""

import argparse
import os
from pathlib import Path

import study
from study import require
from trees import encode


def check_aliases(folder, cases):
    # The original runner excludes repeated graphs. Keep the source coverage
    # visible and check all associated binaries, without timing them again.
    output = folder / "results.json"
    data = study.read(output)
    seen = {}
    for case in cases:
        row = data["cases"][case.name]
        program = row["builds"]["plain"].get("program")
        if program is None:
            continue
        first = seen.setdefault(program, case.name)
        if first == case.name:
            continue
        require(row.get("error") == "duplicate or missing program", "duplicate timing")
        row["alias_of"] = first
        checked = set()
        for mode, b in row["builds"].items():
            if "error" in b or b["elf"] in checked:
                continue
            exe = folder / case.name / mode / "run"
            require(b["elf"] == study.digest(exe), "alias artifact changed")
            for args, answer in [*case.checks, *((a, y) for _, a, y in case.workloads)]:
                for timed in (False, True):
                    study.execute(exe, b"".join(map(encode, args)), encode(answer), timed)
            checked.add(b["elf"])
        row["checked_binaries"] = len(checked)
        print(f"{case.name} repeats {first}, checked {len(checked)} binaries")
    study.save(output, data)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["check", "build", "measure"])
    parser.add_argument("parent", type=Path)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    parser.add_argument("--jobs", type=int, default=1)
    args = parser.parse_args()
    folder = args.parent.resolve() / "extended"
    suite = "pairs"
    cases = study.load_suite(suite)
    study.verify(folder)
    if args.action == "check":
        study.check_specs(folder, suite, cases)
    elif args.action == "build":
        study.build(folder, suite, cases, args.jobs)
    else:
        study.measure(folder, suite, cases, args.cpu)
        check_aliases(folder / suite, cases)


if __name__ == "__main__":
    main()
