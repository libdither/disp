#!/usr/bin/env python
"""Train a clean store with the lists of training and validation targets reversed, then replay."""

import argparse
from pathlib import Path

import extend
import study
from study import require


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("parent", type=Path)
    parser.add_argument("--suite", choices=["followup", "sharing"], default="followup")
    args = parser.parse_args()
    parent = args.parent.resolve()
    previous = parent / "extended"
    history = study.verify(previous)
    name = args.suite
    cases = study.load_suite(name)
    sources = study.paths(name, cases)
    require(sources == study.read(previous / name / "inputs.json"), "different targets")
    fresh = parent / "reversed"
    study.TRAIN = study.TRAIN[::-1]
    study.VALIDATION = study.VALIDATION[::-1]
    study.freeze(fresh, previous / "disp")
    directory = fresh / "extended"
    extend.freeze(fresh, directory, study.verify(fresh))
    frozen = study.verify(directory)
    require(history["version"] == frozen["version"], "changed compiler")
    builds = {case.name: study.compile_one(directory, name, case, "learned", frozen) for case in cases}
    require(study.verify(previous) == history and study.verify(directory) == frozen, "history changed")
    require(sources == study.paths(name, cases), "source changed")
    study.save(fresh / "reversed.json", {"freeze": frozen, "cases": builds})


if __name__ == "__main__":
    main()
