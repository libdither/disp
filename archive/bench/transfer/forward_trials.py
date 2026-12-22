#!/usr/bin/env python
"""Can state forwarding distinguish operators even when neither returns the unmodified state?"""

import argparse
import json
import os
from pathlib import Path

import audit
import chain_trials
import dual_trials as dual
import frozen
import index_trials as index
import ranking
import replication
import study
from study import HERE, ROOT, digest, read, require, save

SUITE = "forward"
ARCHIVE = HERE / "results/forward.json.gz"
MANIFEST = "2a467950b81ccbb65fef81cb69cb1a204316c4f51ce4bbd23cd592abda33f85c"
REVISION = (
    "d444c508afd8762539f2e35408137be66e46a750fe5b95156effe6881d76bc12",
    "3eca47f69ce33c11a994df9f0370ae7ca958e51f1ec41b501eec41d2dd24629d",
)
BANK = (
    "fe43c0538562fb2c4966b527311705a08995d87216ab84f31ffd943d3f927957",
    "8821726d475214af9c51cb4d4bd248051b2275be5b2276d451dc3073b2566358",
)
MODES = {**dual.MODES, "basecase": 1}


def subjects():
    cases = study.load_suite(SUITE)
    require(
        audit.sha(json.dumps(study.paths(SUITE, cases), sort_keys=True).encode()) == MANIFEST,
        "different forwarding examples",
    )
    return cases


def histories(current, previous):
    ledger = dual.histories(current, REVISION, "f")
    earlier = dual.histories(previous)["learned"]
    for a, b in zip(ledger["learned"][0]["examples"], earlier[0]["examples"], strict=True):
        require(all(a[k] == b[k] for k in ("program", "law", "phase")), "different fitting graph or law")
        require(a["feature"].replace("f", "j") == b["feature"], "different fitting split")
    return dict(ledger, basecase=earlier)


def replay(output, compiler, record):
    require((frozen.key(ROOT), digest(compiler)) == REVISION, "different compiler")
    states = dual.histories(record, REVISION, "f")
    modes = {"learned": 1, "legacy": 1}
    for suite, cases in [(index.SUITE, index.subjects()), (dual.SUITE, dual.subjects())]:
        root = output / suite
        root.mkdir(parents=True)
        index.compile_set(root, suite, cases, states, modes, {m: compiler for m in modes})
        rows = {c.name: {m: read(root / "images" / c.name / m / "build.json") for m in modes} for c in cases}
        save(root / "replay.json", rows)


def build(root, compiler, bank, previous, record, earlier, core):
    require((frozen.key(ROOT), digest(compiler)) == REVISION, "different compiler")
    require((digest(bank), digest(previous)) == (BANK[1], dual.REVISION[1]), "different control")
    os.sched_setaffinity(0, {core})
    states = histories(record, earlier)
    cases = subjects()
    root.mkdir(parents=True)
    save(root / "training.json", record)
    save(root / "previous.json", earlier)
    save(root / "core.json", core)
    binaries = {m: compiler for m in MODES}
    binaries.update(inventory=bank, basecase=previous)
    index.compile_set(root, SUITE, cases, states, MODES, binaries)
    subjects()


def measure(root, core):
    index.measure(root, core, subjects, MODES)


def verify_replay(rows, reference, states):
    require(set(rows) == {index.SUITE, dual.SUITE}, "missing replay suite")
    result = {}
    for suite, groups in rows.items():
        earlier = reference[suite]["runs"][0]["rows"]
        require(groups.keys() == earlier.keys(), "missing replay")
        for name, builds in groups.items():
            require(set(builds) == {"learned", "legacy"}, "incomplete replay")
            ref = earlier[name]["builds"]
            for mode, b in builds.items():
                index.verify_solution(b, states[mode], 1)
                require(b["program"] == ref["full"]["program"], "different replay input")
            result[f"{suite}/{name}"] = {
                mode: {
                    "full": b["elf"] == ref["full"]["elf"],
                    "prior": b["elf"] == ref["learned"]["elf"],
                    "changed_sites": dual.visits(b) - dual.visits(ref["learned"]),
                }
                for mode, b in builds.items()
            }
    return result


def check(data, reference):
    require(
        data["suite"] == MANIFEST and tuple(data["compiler"]) == REVISION and tuple(data["control"]) == BANK,
        "source or compiler mismatch",
    )
    earlier = reference[dual.SUITE]["training"]
    require(data["previous"] == earlier, "different prior ablation")
    ledger = histories(data["training"], earlier)
    states = {k: v[0]["active"]["equations"] for k, v in ledger.items()}
    training = ledger["learned"][0]["examples"]
    profiles = {r["feature"] for r in training}
    known = {r["program"] for r in training}
    known.update(r["program"] for r in data["retention"]["full"].values())
    for subject in reference.values():
        known.update(r["builds"]["plain"]["program"] for r in subject["runs"][0]["rows"].values())
    cases = subjects()
    rows = index.validate_runs(data["runs"], cases, states, MODES)
    details = {}
    for c in cases:
        builds = rows[c.name]["builds"]
        dual.verify_inventory(builds, training, ("basecase",))
        b = builds["learned"]
        require(b["program"] not in known, "duplicate program")
        known.add(b["program"])
        fresh = b["feature"].split(",")
        old = builds["basecase"]["feature"].split(",")
        require(
            len(fresh) == len(old) == 2
            and all(
                len(new) == 10 and new.startswith("f") and base == "j0" + new[2:]
                for new, base in zip(fresh, old, strict=True)
            ),
            "unmatched sites or changed past features",
        )
        require(fresh[0][2:] == fresh[1][2:], "different consumer profiles")
        if c.group != "dependent":
            dual.site_features(b, "f")
        changed = {k: dual.visits(r) for k, r in builds.items()}
        identical = {k: r["elf"] == builds["full"]["elf"] for k, r in builds.items()}
        unseen = sum(feature not in profiles for feature in fresh)
        accepted = b["law"].split(",")
        switch = (
            changed["learned"] == 2
            and len(set(accepted)) == 2
            and int(b["valid"]) == b["attempts"] == 2
            and unseen > 0
            and identical["learned"]
            and max(changed["projected"], changed["basecase"]) < 2
        )
        scores = {
            metric: {
                base: index.ratios(data["runs"], c, "learned", [base], metric)
                for base in MODES
                if base != "learned"
            }
            for metric in ("ticks", "wall_ns")
        }
        details[c.name] = {
            "group": c.group,
            "description": c.description,
            "features": fresh,
            "fresh": unseen,
            "laws": accepted,
            "double": switch,
            "sites": changed,
            "identical": identical,
            "scores": scores,
            "safe": c.group != "dependent"
            or (max(changed.values()) <= 1 and changed["learned"] == 1 and identical["learned"]),
        }
    retained = {
        k: index.check_retention(data["retention"][k], states["learned" if k == "full" else "legacy"])
        for k in ("full", "legacy")
    }
    safe = all(r["safe"] for r in details.values())
    goals = {}
    for metric in ("double", "ticks", "wall_ns"):
        wins = {}
        for name, row in details.items():
            if row["group"] == "dependent" or not row["double"]:
                continue
            if metric == "double" or all(
                row["scores"][metric][k]["win"]
                for k in ("plain", "prior", "ten", "cold", "projected", "basecase")
            ):
                wins.setdefault(row["group"], []).append(name)
        goals[metric] = {
            "wins": wins,
            "met": safe and not retained["full"]["changed"] and sum(len(v) == 2 for v in wins.values()) >= 2,
        }
    return {
        "cases": details,
        "safe": safe,
        "retained": retained,
        "goals": goals,
        "replayed": verify_replay(data["replayed"], reference, states),
        "cores": [r["core"] for r in data["runs"]],
        "training_ns": data["training"]["second"]["train_ns"] + data["training"]["full"]["train_ns"],
    }


def pack(root, builds, replayed, cores, reference, out):
    record = dual.training(root)
    require(record == read(builds / "training.json"), "changed training")
    data = {
        "suite": MANIFEST,
        "compiler": list(REVISION),
        "control": list(BANK),
        "training": record,
        "previous": read(builds / "previous.json"),
        "retention": {k: read(root / k / "retained.json") for k in ("full", "legacy")},
        "replayed": {k: read(replayed / k / "replay.json") for k in (index.SUITE, dual.SUITE)},
        "runs": [read(builds / f"core-{c}.json") for c in cores],
        "build_core": read(builds / "core.json"),
    }
    check(data, reference)
    with out.open("xb") as f:
        f.write(replication.compress(data))
    require(chain_trials.archive(out) == data, "archive differs")
    return data


def previous(index_path=index.ARCHIVE, dual_path=dual.ARCHIVE):
    first, second = (chain_trials.archive(p) for p in (index_path, dual_path))
    index.check(first)
    dual.check(second, first)
    return {index.SUITE: first, dual.SUITE: second}


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path)
    p.add_argument("--lean", type=Path)
    p.add_argument("--basecase", type=Path)
    p.add_argument("--cpu", type=int, nargs=2)
    p.add_argument("--index", type=Path, default=index.ARCHIVE)
    p.add_argument("--dual", type=Path, default=dual.ARCHIVE)
    p.add_argument("--out", type=Path)
    p.add_argument("--run", type=Path)
    a = p.parse_args()
    reference = previous(a.index, a.dual)
    if a.run:
        if not all((a.compiler, a.lean, a.basecase, a.cpu, a.out)):
            p.error("supply --compiler --lean --basecase --cpu A B --out")
        root = a.run.resolve()
        past = root / "history"
        os.sched_setaffinity(0, {a.cpu[0]})
        bank = ranking.build(root / "inventory", a.lean.resolve(), "forward", BANK)
        dual.train(past, a.compiler, REVISION)
        for name in ("full", "legacy"):
            index.retained(past / name, REVISION[1])
        record = dual.training(past)
        study.check_specs(past / "full", SUITE, subjects())
        replay(root / "rerun", a.compiler, record)
        build(
            root / "build", a.compiler, bank, a.basecase, record, reference[dual.SUITE]["training"], a.cpu[0]
        )
        for cpu in a.cpu:
            measure(root / "build", cpu)
        data = pack(past, root / "build", root / "rerun", a.cpu, reference, a.out)
    else:
        data = chain_trials.archive(ARCHIVE)
    result = check(data, reference)
    print("Retained", result["retained"])
    print("Targets", result["goals"])
    for name, row in result["cases"].items():
        print(name, row["features"], row["laws"], row["scores"]["wall_ns"]["ten"])


if __name__ == "__main__":
    main()
