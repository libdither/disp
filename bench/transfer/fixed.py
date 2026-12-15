#!/usr/bin/env python
"""Compare the selector with always proposing any one of its validated consumer laws.

Use an existing timing directory for the selected cohort. Leave one consumer
law's original receipts in a separate store for each run. Every run still
uses the same proof checker, observation pass and single-proposal limit.
Measure how many exhaustive solutions each constant choice recovers. Only
transfer a timing result when the new ELF matches a timed ELF byte for byte.
"""

import argparse
import shutil
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import study
from study import require


def subsets(frozen):
    rows = frozen["examples"]
    laws = {r["law"] for r in rows if r["feature"].startswith("c") and r["phase"] == "train"}
    for law in sorted(laws):
        keep = [r for r in rows if r["law"] == law]
        require(
            [r["phase"] for r in keep] == ["train", "validate"],
            "missing independent validation",
        )
        yield law, keep


def generate(parent, jobs, suite="followup"):
    original = parent / "extended"
    frozen = study.verify(original)
    subjects = study.load_suite(suite)
    sources = study.paths(suite, subjects)
    require(
        sources == study.read(original / suite / "inputs.json"),
        "changed benchmark source",
    )
    out = parent / "fixed"
    out.mkdir()
    store = original / "store"
    data = (store / frozen["active"]["equations"]).read_bytes()
    records = {}
    for law, keep in subsets(frozen):
        folder = out / law
        state = folder / "store"
        state.mkdir(parents=True)
        shutil.copy2(original / "disp", folder / "disp")
        lines = [line for line in data.splitlines(True) if line.split()[3] == law.encode()]
        require(len(lines) == len(keep), "incomplete history")
        receipt = b"".join(lines)
        key = study.sha256(b"derived-equations-v1:" + receipt).hexdigest()
        (state / key).write_bytes(receipt)
        (state / "equations").write_text(key)
        info, _ = study.optimize(folder, state, ["--info"])
        active = study.fields(info[-1])
        require(
            active.get(keep[0]["feature"]) == law and active["equations"] == key,
            "law unavailable",
        )
        subset = {
            "version": frozen["version"],
            "examples": keep,
            "active": active,
            "objects": {p.name: study.digest(p) for p in state.iterdir()},
        }
        study.save(folder / "freeze.json", subset)
        study.verify(folder)
        with ThreadPoolExecutor(max_workers=jobs) as pool:
            tasks = {
                c.name: pool.submit(study.compile_one, folder, suite, c, "learned", subset) for c in subjects
            }
            builds = {name: task.result() for name, task in tasks.items()}
        study.verify(folder)
        records[law] = {"state": key, "cases": builds}
    require(
        study.verify(original) == frozen and sources == study.paths(suite, subjects),
        "changed inputs",
    )
    study.save(
        out / "fixed.json",
        {
            "compiler": frozen["version"]["compiler"],
            "parent": frozen["active"]["equations"],
            "choices": records,
        },
    )


def pack(work, dest):
    import audit
    import branches
    import replication
    import representations

    result = {}
    for suite, parent, report in (
        ("encoding", "form-2", representations.read(work / "encodings.json.gz")[0]),
        ("conditions", "branch-condition", branches.archive(work / "conditions.json.gz")[1]),
    ):
        control = study.read(work / parent / "fixed/fixed.json")
        scores = audit.check_fixed(control, report)
        print(
            suite,
            {k: len(matches) for k, (matches, _) in scores.items()},
            audit.lookup_controls(report, control),
        )
        result[suite] = control
    with dest.open("xb") as stream:
        stream.write(replication.compress(result))
    require(branches.archive(dest) == result, "archive changed")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("parent", type=Path)
    parser.add_argument("--jobs", type=int, default=1)
    parser.add_argument("--pack", type=Path, help="combine the two additional studies into a new archive")
    parser.add_argument("--suite", choices=["followup", "encoding", "conditions"], default="followup")
    args = parser.parse_args()
    if args.pack:
        pack(args.parent.resolve(), args.pack)
    else:
        generate(args.parent.resolve(), args.jobs, args.suite)
