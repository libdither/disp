#!/usr/bin/env python
"""Run one task with five compiler configurations, optionally training from scratch."""

import argparse
import os
from pathlib import Path
from tempfile import TemporaryDirectory

import audit
import chain_trials
import integrated
import proof_trials
import study
from study import ROOT, fields, require


def learn(directory, store):
    args = [x for x in proof_trials.law_args() if x.startswith(("--train-target=", "--validation-target="))]
    examples = []
    elapsed = 0
    for batch in (args[:6], args[6:]):
        lines, duration = study.optimize(directory, store, batch)
        elapsed += duration
        print(*lines, sep="\n", flush=True)
        examples.extend(fields(line) for line in lines[:-1])
        active = fields(lines[-1])
    require(len(examples) == 8 == len({row["program"] for row in examples}), "training input changed")
    print(f"Training and independent validation took {elapsed / 1e9:.2f} s", flush=True)
    return {"active": active, "examples": examples, "train_ns": elapsed}


def compare(builds, name, report):
    """Use the original ledger for learning, but compare executables built with the same runtime."""
    baseline = report["cases"][name]["builds"]
    if report["suite"] == "challenge":
        path = integrated.REPAIRED if integrated.REPAIRED.exists() else integrated.ARCHIVE
        recent = integrated.archive(path)["reports"]["challenge"]
        require(recent["sources"] == report["sources"], "different challenge sources")
        baseline = recent["cases"][name]["builds"]
    for key, label in (("graph", "Program graphs"), ("elf", "Standalone executables")):
        matches = sum(b[key] == baseline[mode].get(key) for mode, b in builds.items())
        print(f"{label} matching the reference run: {matches}/{len(builds)}")


def demo(compiler, dest, name, cpu, train=False):
    os.sched_setaffinity(0, [cpu])
    if name in {c.name for c in chain_trials.subjects("windows")}:
        report = audit.audit(chain_trials.archive(chain_trials.WINDOWS)[0])
    else:
        report = audit.audit(audit.record("ordered/challenge", None))
    suite = report["suite"]
    case = next(c for c in study.load_suite(suite) if c.name == name)
    dest.mkdir(parents=True)
    (dest / "disp").symlink_to(compiler.resolve(strict=True))
    store = dest / "store"
    store.mkdir()
    # The default launcher builds a compiler on first use. Keep setup out of training.
    info, _, setup = study.invoke(
        [dest / "disp", "opt", "--recursive", "--derive", "--info", f"--state-dir={store}"], 1800
    )
    require(fields(info.decode()) == {"equations": "-", "examples": "0"}, "expected an empty store")
    print(f"Compiler setup and empty-store check took {setup / 1e9:.2f} s", flush=True)
    if train:
        frozen = learn(dest, store)
        require(
            {e["program"] for e in frozen["examples"]}
            == {e["program"] for e in report["freeze"]["examples"]},
            "different training program",
        )
    else:
        frozen = report["freeze"]
        for key, contents in audit.ledger(frozen).items():
            (store / key).write_bytes(contents)

    lines, _ = study.optimize(dest, store, ["--info"])
    require(fields(lines[-1]) == frozen["active"], "history did not survive reload")
    print(lines[-1], flush=True)
    study.check_specs(dest, suite, [case])
    builds = {mode: study.compile_one(dest, suite, case, mode, frozen) for mode in study.MODES}
    row = {"builds": builds, "description": case.description, "group": case.group}
    paths = {mode: dest / suite / name / mode for mode in builds}
    chain_trials.run_case(paths, case, row, cpu)
    audit.verify_case(
        row, case, {"suite": suite, "freeze": frozen, "limits": study.MODES, "pairs": study.PAIRS}
    )
    chain_trials.check_rotation(row, case.name, cpu)
    study.save(dest / "measurement.json", dict(row, history=frozen, cpu=cpu, setup_ns=setup))
    print(f"{name} on CPU {cpu}, {study.PAIRS} pairs per input, exact outputs")
    for size, sample in row["samples"].items():
        print(f"  input {size}")
        for ref in ("plain", "cold", "four", "full"):
            native = sample["ticks"]["comparison"][ref]
            wall = sample["wall_ns"]["comparison"][ref]
            print(f"    vs {ref:6} native {native['ratio']:.2f}×, process {wall['ratio']:.2f}×")
    compare(builds, name, report)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--compiler", type=Path, default=ROOT / "bin/disp")
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    parser.add_argument("--out", type=Path, help="keep the results and executables in a new directory")
    parser.add_argument("--learn", action="store_true", help="start with an empty store")
    cases = study.load_suite("challenge") + chain_trials.subjects("windows")
    parser.add_argument("case", choices=[c.name for c in cases])
    args = parser.parse_args()
    if args.out:
        demo(args.compiler, args.out.resolve(), args.case, args.cpu, args.learn)
    else:
        with TemporaryDirectory() as folder:
            demo(args.compiler, Path(folder) / "demo", args.case, args.cpu, args.learn)
