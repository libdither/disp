#!/usr/bin/env python
"""Rebuild the proof-choice experiment with recovery and the two checked I/O routines."""

import argparse
import os
import shutil
import subprocess
from pathlib import Path

import carry
import chain_trials
import codecs_study as io
import forward_trials as forward
import proof_paths as paths
import study
from study import HERE, digest, read, require, save

PATCH = HERE / "first-proof.patch"
SOURCE = "c9a99df06989a80f9e6093a09d11b63d3d697966bf8ee515cd32f91b85fc440f"
MODES = ("learned-first", "fallback", "split-first", "portfolio")


def prepare(work, base):
    require(digest(paths.PATCH) == paths.SOURCE and digest(PATCH) == SOURCE, "changed proof source")
    io.check_setup(read(base / "setup.json"))
    src = work / "source"
    shutil.copytree(base / "source", src)
    # The I/O experiment added a final argument at these two call sites.
    delta = paths.PATCH.read_bytes()
    for label in (
        b"raw let replay := {config, store, mode, spec, path}",
        b"replay(config, store, mode, test.head, path)",
    ):
        require(delta.count(label) == 1, "changed interface")
        delta = delta.replace(label, label[:-1] + b", slots" + label[-1:])
    subprocess.run(["git", "apply", "-"], cwd=src, input=delta, check=True)
    subprocess.run(["git", "apply", PATCH], cwd=src, check=True)
    return src


def compile_tool(work, packer):
    require(digest(packer) in (io.BUILDER, carry.PACKER), "unexpected packer")
    record = carry.compile_image(work / "source", packer, work / "optimizer")
    require(record["digest"] == TOOLS[digest(packer)], "unexpected optimizer")
    save(work / "installed.json", record)
    return record


# Reuse the earlier subjects as regression tests. These are not a new holdout.
ARCHIVE = HERE / "results/proof-order.json.gz"
TOOLS = {
    io.BUILDER: "158437831dc6518408eae0ba57183a06de264955d03499be0fa49ea2248cf13c",
    carry.PACKER: "efe6f5ff2b2e7e3ceddb143d8c81cf39421dd68573d2705d6aa8c49ee2ecc303",
}


def identity():
    require(digest(paths.PATCH) == paths.SOURCE and digest(PATCH) == SOURCE, "changed proof sources")
    return {"proof": paths.SOURCE, "order": SOURCE, "inputs": paths.INPUTS}


def verify_subject(name, builds, original, labels):
    require(set(builds) == set(MODES), "incomplete strategy comparison")
    best = builds["portfolio"]
    expected = original["subjects"][name]["builds"]["portfolio"]
    require(all(best[k] == expected[k] for k in paths.IDENTITY), "changed proof portfolio")
    choices = [paths.choice(x) for x in best["choices"]]
    for mode, row in builds.items():
        paths.verify_style(mode, row, best, choices, labels)
        require(row["graph"] == best["graph"] and row["elf"] == best["elf"], "different optimized program")
    return {m: int(row["fallbacks"]) for m, row in builds.items()}


def check(data, equations, prior):
    paths.check(prior, equations)
    require(data["identity"] == identity() and data["compiler"] == TOOLS[carry.PACKER], "different inputs")
    require(io.validate_fit(data["io"]) == "both", "different I/O selection")
    _, labels = paths.validate_history(data["fit"], equations)
    cases = paths.subjects()
    require(set(data["rows"]) == {c.name for c in cases}, "missing proof workload")
    counts = {k: 0 for k in MODES}
    commands = {k: 0 for k in MODES}
    for subject in cases:
        rows = data["rows"][subject.name]
        paid = verify_subject(subject.name, rows, prior, labels)
        for mode in MODES:
            counts[mode] += paid[mode]
            commands[mode] += rows[mode]["elapsed_ns"]
    return {
        "extra_proofs": counts,
        "commands_ns": commands,
        "training_ns": data["fit"]["elapsed_ns"],
        "checked_outputs": sum(2 * len(list(paths.examples(c))) for c in cases),
    }


def reproductions(equations, prior):
    outcomes = {}
    runs = []
    for file in ("proof-order.json.gz", "proof-order-repeat.json.gz", "proof-order-rebuild.json.gz"):
        data = chain_trials.archive(ARCHIVE.with_name(file))
        result = check(data, equations, prior)
        for name, builds in data["rows"].items():
            for mode, row in builds.items():
                answer = io.core(row), row["elf"]
                require(outcomes.setdefault((name, mode), answer) == answer, "different proof on replay")
        require(all(r["commands_ns"] != result["commands_ns"] for r in runs), "copied proof timings")
        runs.append(result)
    return runs


def measure(root, compiler, cpu, fit, equations, prior):
    os.sched_setaffinity(0, {cpu})
    require(digest(compiler) == TOOLS[carry.PACKER], "wrong proof optimizer")
    choice = io.validate_fit(fit)
    require(choice == "both", "different validated I/O")
    root.mkdir()
    paths.fit(root, compiler, equations)
    training = read(root / "training.json")
    _, labels = paths.validate_history(training, equations)
    state = root / "state"
    io.select(state, choice)
    sample = {
        "identity": identity(),
        "compiler": digest(compiler),
        "cpu": cpu,
        "io": fit,
        "fit": training,
        "rows": {},
    }
    for i, case in enumerate(paths.subjects()):
        row = sample["rows"][case.name] = {}
        offset = i % len(MODES)
        for mode in MODES[offset:] + MODES[:offset]:
            path = root / case.name / mode
            saved = shutil.copytree(state, path / "state")
            row[mode] = paths.run(compiler, mode, saved, case.name, path / "run")
        verify_subject(case.name, row, prior, labels)
        for payload, want in paths.examples(case):
            for instrumented in (False, True):
                study.execute(root / case.name / "learned-first/run", payload, want, instrumented)
        save(root / "results.json", sample)
    check(sample, equations, prior)
    return sample


def main():
    import replication

    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--run", type=Path)
    p.add_argument("--codecs", type=Path)
    p.add_argument("--packer", type=Path)
    p.add_argument("--cpu", type=int)
    p.add_argument("--archive", type=Path, default=ARCHIVE)
    a = p.parse_args()
    equations = chain_trials.archive(forward.ARCHIVE)
    prior = chain_trials.archive(paths.ARCHIVE)
    if a.run:
        require(
            a.cpu is not None and a.codecs and a.packer and digest(a.packer) == carry.PACKER,
            "supply --cpu, --codecs and the checking --packer from carry.py",
        )
        require(not a.archive.exists() and not a.run.exists(), "use new destinations")
        work = a.run.resolve()
        base = a.codecs.resolve()
        prepare(work, base)
        compile_tool(work, a.packer.resolve())
        record = measure(
            work / "comparison", work / "optimizer", a.cpu, read(base / "fit/trained.json"), equations, prior
        )
        with a.archive.open("xb") as output:
            output.write(replication.compress(record))
    print(check(chain_trials.archive(a.archive), equations, prior))


if __name__ == "__main__":
    main()
