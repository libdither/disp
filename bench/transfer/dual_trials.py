#!/usr/bin/env python
"""Choose two different equations for the very same reader in one ordinary program."""

import argparse
import json
import os
from pathlib import Path

import audit
import chain_trials
import extend
import frozen
import index_trials as index
import ranking
import replication
import study
from study import HERE, ROOT, digest, read, require, save

SUITE = "dual"
ARCHIVE = HERE / "results/dual.json.gz"
MANIFEST = "6f321bb41c2e8f9e76ec57e0120043070444cd6859aae699c3c729e1c2619db2"
REVISION = (
    "f83b40a4cd9a18d02bc7e89135e29b3340c95dee45fd62e3df2c9d28f73f0d86",
    "5367d0dcf9372d099b66ee68d9aedc4937e1fcbeb1331712635c37a1b4f74ddd",
)
BANK = (
    "3fbdaebb7abc8f8be0a21423fc6cb597ff8178d9e2ead8834ce7547ea11e6e5d",
    "9417d0015b06d597e84b20d8bfab6aa99cfb7d57a0c7fefd9a16c141bb5047c1",
)
MODES = {
    "plain": 0,
    "cold": 1,
    "ten": 10,
    "wide": 51,
    "full": 512,
    "prior": 1,
    "legacy": 1,
    "projected": 1,
    "inventory": 5,
    "learned": 1,
}


def subjects():
    cases = study.load_suite(SUITE)
    require(
        audit.sha(json.dumps(study.paths(SUITE, cases), sort_keys=True).encode()) == MANIFEST,
        "different dual cases",
    )
    return cases


def train(root, compiler, revision=REVISION):
    require((frozen.key(ROOT), digest(compiler)) == revision, "unexpected compiler")
    index.subjects()
    root.mkdir(parents=True)
    study.freeze(root / "first", compiler)
    initial = study.verify(root / "first")
    audit.ledger(initial)
    extend.freeze(root / "first", root / "second", initial)
    for name, prev in [("full", study.verify(root / "second")), ("legacy", index.old_history())]:
        index.learn(root / name, compiler, prev)
        _, expected = index.history(read(root / name / "fit.json"), prev)
        require(
            expected == {p.name: p.read_bytes() for p in (root / name / "store").iterdir() if p.is_file()},
            "ledger mismatch",
        )


def training(root):
    return {
        k: read(root / k / ("freeze.json" if k in ("first", "second") else "fit.json"))
        for k in ("first", "second", "full", "legacy")
    }


def consumer_only(history):
    """Keep every label, cost, order and split. Remove only the producer observation."""
    prior, _ = history

    def project(k):
        return "c" + k[2:] if k.startswith(("j", "f")) else k

    examples = [dict(r, feature=project(r["feature"])) for r in prior["examples"]]
    data = audit.receipts(examples)
    key = audit.sha(b"derived-equations-v1:" + data)
    active = {project(k): v for k, v in prior["active"].items()}
    require(len(active) == len(prior["active"]), "the projection merged two training profiles")
    active["equations"] = key
    return {"active": active, "examples": examples}, {"equations": key.encode(), key: data}


def histories(record, revision=REVISION, prefix="j"):
    initial, prior = record["first"], record["second"]
    audit.ledger(initial)
    require(
        prior["parent"] == initial["active"]["equations"] and prior["examples"][:6] == initial["examples"],
        "changed initial training",
    )
    require(prior["train_ns"] == initial["train_ns"] + prior["additional_ns"], "wrong training cost")
    require(
        initial["version"] == prior["version"]
        and (prior["version"]["inputs"], prior["version"]["compiler"]) == revision,
        "wrong compiler",
    )
    original = index.old_history()
    for r, b in zip(prior["examples"], original["examples"], strict=True):
        expected = prefix + "1" + b["feature"][1:] if b["feature"].startswith("c") else b["feature"]
        require(
            r["program"] == b["program"] and r["feature"] == expected and r["law"] == b["law"],
            "old solutions changed",
        )
    learned = index.history(record["full"], prior)
    legacy = index.history(record["legacy"], original)
    for a, b in zip(learned[0]["examples"][-4:], legacy[0]["examples"][-4:], strict=True):
        require(all(a[k] == b[k] for k in ("feature", "program", "law")), "different update")
    projected = consumer_only(learned)
    return {
        "prior": (prior, audit.ledger(prior)),
        "learned": learned,
        "legacy": legacy,
        "projected": projected,
        "inventory": learned,
    }


def build(root, compiler, control, record):
    require(
        (frozen.key(ROOT), digest(compiler)) == REVISION and digest(control) == BANK[1], "different compilers"
    )
    cases = subjects()
    root.mkdir(parents=True)
    save(root / "training.json", record)
    binaries = {m: control if m == "inventory" else compiler for m in MODES}
    index.compile_set(root, SUITE, cases, histories(record), MODES, binaries)
    subjects()


def replay(root, compiler, record):
    """Test all indexing programs again. Keep the original timings and failures separate."""
    require((frozen.key(ROOT), digest(compiler)) == REVISION, "different compiler")
    root.mkdir(parents=True)
    methods = {m: 1 for m in ("learned", "legacy", "projected")}
    index.compile_set(
        root, index.SUITE, index.subjects(), histories(record), methods, {m: compiler for m in methods}
    )
    rows = {
        c.name: {m: read(root / "images" / c.name / m / "build.json") for m in methods}
        for c in index.subjects()
    }
    save(root / "replay.json", rows)


def measure(root, core):
    index.measure(root, core, subjects, MODES)


def visits(b):
    return sum(s != "-" for s in b["law"].split(","))


def verify_inventory(build, hints, other=()):
    order = [r["law"] for r in reversed(hints) if r["phase"] == "train" and r["feature"] != "direct"]
    require(len(order) == len(set(order)) == 5, "changed inventory")
    full = build["full"]
    bank = build["inventory"]
    require(bank["attempts"] == 5 * bank["sites"], "incomplete bank")
    ranks = [order.index(k) + 1 if k != "-" else 0 for k in bank["law"].split(",")]
    require(ranks == list(map(int, bank["rank"].split(","))), "different fixed order")
    for k in ("program", "feature", "sites"):
        require(
            all(b[k] == full[k] for m, b in build.items() if m != "plain" and m not in other),
            "different sites or target",
        )
    require(full["attempts"] == 216 * full["sites"], "incomplete enumeration")


def site_features(b, prefix="j"):
    fields = b["feature"].split(",")
    a, other = fields[0], fields[-1]
    require(
        len(fields) == b["sites"] == 2
        and len(a) == 10
        and a[0] == other[0] == prefix
        and {a[1], other[1]} == {"0", "1"}
        and a[2:] == other[2:],
        "different readers or undistinguished producers",
    )
    return fields


def verify_replay(rows, states, before):
    old = before["runs"][0]["rows"]
    require(rows.keys() == old.keys(), "incomplete indexing replay")
    results = {}
    for name, builds in rows.items():
        require(set(builds) == {"learned", "legacy", "projected"}, "missing control")
        ref = old[name]["builds"]
        for method, r in builds.items():
            index.verify_solution(r, states[method], 1)
            require(r["program"] == ref["plain"]["program"], "changed input")
            if method == "projected":
                require(
                    r["law"] == ref["learned"]["law"] and r["graph"] == ref["learned"]["graph"],
                    "projection did not reproduce the previous decision",
                )
        results[name] = {k: b["elf"] == ref["full"]["elf"] for k, b in builds.items()}
    return results


def check(data, reference):
    require(
        data["suite"] == MANIFEST and tuple(data["compiler"]) == REVISION and tuple(data["control"]) == BANK,
        "source or compiler mismatch",
    )
    ledger = histories(data["training"])
    states = {name: h[0]["active"]["equations"] for name, h in ledger.items()}
    training = ledger["learned"][0]["examples"]
    known = {r["program"] for r in training}
    known.update(r["builds"]["plain"]["program"] for r in reference["runs"][0]["rows"].values())
    known.update(r["program"] for r in data["retention"]["full"].values())
    profiles = {r["feature"] for r in training}
    cases = subjects()
    table = index.validate_runs(data["runs"], cases, states, MODES)
    details = {}
    for c in cases:
        builds = table[c.name]["builds"]
        b = builds["learned"]
        require(b["program"] not in known, "duplicate input")
        known.add(b["program"])
        verify_inventory(builds, training)
        features = site_features(b)
        changed = {k: visits(r) for k, r in builds.items()}
        require(changed["projected"] < 2, "consumer-only model selected different rules")
        identical = {method: r["elf"] == builds["full"]["elf"] for method, r in builds.items()}
        if c.group == "dependent":
            require(
                all(visits(r) <= 1 for r in builds.values())
                and changed["learned"] == 1
                and identical["learned"],
                "changed a dependent site or lost its neighbour",
            )
        accepted = b["law"].split(",")
        unseen = sum(x not in profiles for x in features)
        switched = (
            changed["learned"] == 2
            and len(set(accepted)) == 2
            and int(b["valid"]) == b["attempts"] == 2
            and identical["learned"]
            and unseen > 0
            and changed["projected"] < 2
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
            "features": features,
            "fresh": unseen,
            "laws": accepted,
            "double": switched,
            "sites": changed,
            "identical": identical,
            "scores": scores,
        }
    goals = {}
    for metric in ("double", "ticks", "wall_ns"):
        wins = {}
        for name, row in details.items():
            if row["group"] == "dependent" or not row["double"]:
                continue
            if metric == "double" or all(
                row["scores"][metric][k]["win"] for k in ("ten", "plain", "prior", "cold", "projected")
            ):
                wins.setdefault(row["group"], []).append(name)
        goals[metric] = {"wins": wins, "met": sum(len(v) == 2 for v in wins.values()) >= 2}
    retained = {
        k: index.check_retention(data["retention"][k], states["learned" if k == "full" else "legacy"])
        for k in ("full", "legacy")
    }
    return {
        "cases": details,
        "retained": retained,
        "goals": goals,
        "replayed": verify_replay(data["replayed"], states, reference),
        "cores": [r["core"] for r in data["runs"]],
        "training_ns": data["training"]["second"]["train_ns"] + data["training"]["full"]["train_ns"],
    }


def pack(root, build_dir, replayed, cores, reference, out):
    record = training(root)
    require(record == read(build_dir / "training.json"), "changed training")
    data = {
        "suite": MANIFEST,
        "compiler": list(REVISION),
        "control": list(BANK),
        "training": record,
        "retention": {k: read(root / k / "retained.json") for k in ("full", "legacy")},
        "replayed": read(replayed / "replay.json"),
        "runs": [read(build_dir / f"core-{c}.json") for c in cores],
    }
    check(data, reference)
    with out.open("xb") as f:
        f.write(replication.compress(data))
    require(chain_trials.archive(out) == data, "archive differs")
    return data


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path)
    p.add_argument("--lean", type=Path)
    p.add_argument("--cpu", type=int, nargs=2)
    p.add_argument("--index", type=Path, default=index.ARCHIVE)
    p.add_argument("--out", type=Path)
    p.add_argument("--run", type=Path)
    a = p.parse_args()
    reference = chain_trials.archive(a.index)
    index.check(reference)
    if a.run:
        require(a.compiler and a.lean and a.cpu and a.out, "supply --compiler --lean --cpu A B --out")
        root = a.run.resolve()
        past = root / "history"
        control = ranking.build(root / "inventory", a.lean.resolve(), "producer", BANK)
        train(past, a.compiler)
        for k in ("full", "legacy"):
            index.retained(past / k, REVISION[1])
        record = training(past)
        study.check_specs(past / "full", SUITE, subjects())
        replay(root / "index", a.compiler, record)
        os.sched_setaffinity(0, {a.cpu[0]})
        build(root / "build", a.compiler, control, record)
        for core in a.cpu:
            measure(root / "build", core)
        data = pack(past, root / "build", root / "index", a.cpu, reference, a.out)
    else:
        data = chain_trials.archive(ARCHIVE)
    report = check(data, reference)
    print("Earlier programs", report["retained"])
    print("Targets", report["goals"])
    for k, r in report["cases"].items():
        print(k, r["features"], r["laws"], r["double"], r["scores"]["wall_ns"]["ten"])


if __name__ == "__main__":
    main()
