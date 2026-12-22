#!/usr/bin/env python
"""Use the frozen experiment on the compiler's existing scanner, outside the primary cohorts."""

import argparse
import os
import subprocess
from pathlib import Path

import study


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["check", "build", "measure"])
    parser.add_argument("directory", type=Path)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    args = parser.parse_args()
    directory = args.directory.resolve()
    suite = "frontend"
    study.verify(directory)
    if args.action == "check":
        subprocess.run(
            [directory / "disp", "test", "--profile", study.HERE / suite / "examples.test.disp"],
            check=True,
            cwd=study.ROOT,
            env=dict(os.environ, DISP_ROOT=str(study.ROOT)),
            timeout=300,
        )
    elif args.action == "build":
        study.build(directory, suite, study.load_suite(suite), 1)
    else:
        study.measure(directory, suite, study.load_suite(suite), args.cpu)


if __name__ == "__main__":
    main()
