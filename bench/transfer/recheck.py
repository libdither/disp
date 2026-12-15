#!/usr/bin/env python
"""Replay the six later suites with the latest independently trained compiler.

The proof guide is on. Check each source with the interpreter, then check
all outputs in both executable modes. These are untimed regression checks.
"""

import argparse
import hashlib
import shutil
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import audit
import branches
import chain_trials
import engines
import integrated
import pipeline_trials
import proof_trials
import replication
import representations
import study
from study import HERE, digest, read, require, save
from trees import encode

ARCHIVE = HERE / "results/recheck.json.gz"
SUITES = ("encoding", "proofs", "conditions", "pipelines", "chains", "windows")


def outputs(case, exe=None):
    log = hashlib.sha256()
    for args, answer in [*case.checks, *((xs, y) for _, xs, y in case.workloads)]:
        payload, result = b"".join(map(encode, args)), encode(answer)
        log.update(payload)
        log.update(result)
        if exe:
            for timed in (False, True):
                study.execute(exe, payload, result, timed)
    return log.hexdigest()


def collect(work, where, jobs):
    active = work / "active"
    history = study.verify(active)
    where.mkdir()
    for file in ("disp", "freeze.json"):
        shutil.copy2(active / file, where / file)
    shutil.copytree(active / "store", where / "store")
    require(study.verify(where) == history, "wrong copy")
    for suite in SUITES:
        cases = study.load_suite(suite)
        study.check_specs(where, suite, cases)

        def build(case, suite=suite):
            report = study.compile_one(where, suite, case, "learned", history)
            require("error" not in report, f"missing {case.name}: {report.get('error')}")
            exe = where / suite / case.name / "learned/run"
            require(digest(exe) == report["elf"], "different executable")
            return case.name, {"build": report, "oracle": outputs(case, exe)}

        with ThreadPoolExecutor(max_workers=jobs) as pool:
            builds = dict(pool.map(build, cases))
        save(where / (suite + ".json"), {"sources": study.paths(suite, cases), "cases": builds})
        require(study.verify(where) == history, "changed history")


def compare_bodies(earlier, current):
    """Compare executable functions across runtime versions, using both complete image hashes."""
    old = representations.read()[0]["cases"]
    new = read(current / "encoding.json")["cases"]

    def body(path, expected):
        require(digest(path) == expected, "wrong comparison binary")
        code, _, _, slots, _ = engines.layout(path.read_bytes(), 1)
        address = slots[0][1] - 0x400000 - 125
        require(0 < address < len(code), "invalid function address")
        return audit.sha(code[address:])

    result = {}
    for name, row in old.items():
        rel = Path("encoding", name, "learned", "run")
        before = body(earlier / rel, row["builds"]["learned"]["elf"])
        after = body(current / rel, new[name]["build"]["elf"])
        require(before == after, "changed native body")
        result[name] = after
    return result


def check(data, study_record):
    frozen = study_record["extended"]
    require(data["history"] == integrated.activate(frozen, study_record["fit"]), "changed active state")
    guide = proof_trials.validate_fit(study_record["fit"], frozen)
    reference = {
        "encoding": representations.read()[0],
        "proofs": proof_trials.archive()["native"],
        "conditions": branches.archive()[1],
        "pipelines": pipeline_trials.archive()[1],
        "chains": chain_trials.archive(chain_trials.REPAIRED)[0],
        "windows": chain_trials.archive(chain_trials.WINDOWS)[0],
    }
    require(set(data["reports"]) == set(SUITES), "incomplete replay")
    summary = {}
    for suite, previous in reference.items():
        cases = study.load_suite(suite)
        source = data["reports"][suite]
        require(
            source["sources"] == previous["sources"] == study.paths(suite, cases), "different program source"
        )
        require(set(source["cases"]) == {c.name for c in cases}, "incomplete programs")
        summary[suite] = group = {
            "count": len(cases),
            "outputs": 0,
            "changed": [],
            "images": [],
            "restored": 0,
            "fallback": 0,
        }
        for c in cases:
            row = source["cases"][c.name]
            require(row["oracle"] == outputs(c), "different oracle")
            b = row["build"]
            audit.verify_trials({"learned": b}, frozen, {"learned": 1})
            before = previous["cases"][c.name]["builds"]["learned"]
            require(
                b["proof_state"] == guide and b["program"] == before["program"], "different guide or graph"
            )
            # The input-representation study used a different ELF runtime.
            if suite == "encoding":
                require(b["graph"] == before["graph"] and b["elf"] != before["elf"], "unexpected rebuild")
            else:
                require((b["elf"] == before["elf"]) == (b["graph"] == before["graph"]), "changed emission")
            if b["elf"] != before["elf"]:
                group["images"].append(c.name)
            if b["graph"] != before["graph"]:
                group["changed"].append(c.name)
            group["outputs"] += 2 * (len(c.checks) + len(c.workloads))
            group["restored"] += int(b["restored"]) > 0
            group["fallback"] += int(b["fallbacks"]) > 0
    if "bodies" in data:
        require(data["bodies"].keys() == reference["encoding"]["cases"].keys(), "incomplete comparison")
        require(all(len(bytes.fromhex(h)) == 32 for h in data["bodies"].values()), "wrong code hash")
    return summary


def main():
    p = argparse.ArgumentParser(description=__doc__)
    group = p.add_mutually_exclusive_group()
    group.add_argument("--collect", type=Path, help="parent of the trained active store")
    group.add_argument("--pack", type=Path)
    group.add_argument("--archive", type=Path)
    p.add_argument("--encoding", type=Path, help="compare bodies with a built representation study")
    p.add_argument("--regression", type=Path, default=integrated.REPAIRED)
    p.add_argument("--jobs", type=int, default=1)
    p.add_argument("--out", type=Path)
    args = p.parse_args()
    if bool(args.collect or args.pack) != bool(args.out):
        p.error("use --collect or --pack with --out")
    if args.collect:
        collect(args.collect.resolve(), args.out.resolve(), args.jobs)
        return
    if args.pack:
        data = {
            "history": read(args.pack / "freeze.json"),
            "reports": {k: read(args.pack / (k + ".json")) for k in SUITES},
        }
        if args.encoding:
            data["bodies"] = compare_bodies(args.encoding, args.pack)
    else:
        data = chain_trials.archive(args.archive or ARCHIVE)
    report = integrated.archive(args.regression)
    integrated.check(report)
    for label, record in check(data, report).items():
        print(label, record)
    if args.pack:
        with args.out.open("xb") as stream:
            stream.write(replication.compress(data))
        require(chain_trials.archive(args.out) == data, "changed archive")


if __name__ == "__main__":
    main()
