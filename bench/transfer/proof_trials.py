#!/usr/bin/env python
"""Measure the proof learner against the same equation history in paired fresh processes."""

import argparse
import base64
import gzip
import json
import os
import shutil
import subprocess
import sys
from pathlib import Path
from statistics import median

import audit
import callers
import replication
import study
from study import HERE, ROOT, digest, fields, read, require, save

ARCHIVE = HERE / "results/proofs.json.gz"
MANIFEST = "2de7ed752a72e8dbf88bbd1478b588bad11f9fa8f034a880d5487fb7a9996a29"
ROUNDS = 7
METRICS = ("generate_ns", "proof_ns", "elapsed_ns")
GROUPS = ("join", "stack", "escape", "total")
METHODS = ("full", "direct", "local")
NUMERIC = ("valid", "refused", "builtin", "sites", "attempts", "restored", "fallbacks", "proof_ops")
AGREE = (
    "program",
    "graph",
    "feature",
    "law",
    "rank",
    "sites",
    "attempts",
    "valid",
    "refused",
    "builtin",
    "elf",
    "state",
)


def subjects():
    cases = study.load_suite("proofs")
    sources = study.paths("proofs", cases)
    require(audit.sha(json.dumps(sources, sort_keys=True).encode()) == MANIFEST, "proof subjects changed")
    return cases


def prepare(dest, compiler, suite="proofs", cases=None):
    for where, label in [(dest, "final/frontend"), (dest / "extended", "shared/distance")]:
        source = audit.audit(audit.record(label, None))["freeze"]
        store = where / "store"
        store.mkdir(parents=True)
        shutil.copy2(compiler, where / "disp")
        for key, value in audit.ledger(source).items():
            (store / key).write_bytes(value)
        version = study.version(where)
        for field in ("protocol", "runner", "training"):
            require(source["version"][field] == version[field], f"different {field}")
        snapshot = dict(source, version=version, trained_with=source.get("trained_with", source["version"]))
        save(where / "freeze.json", snapshot)
        study.verify(where)
        lines, _ = study.optimize(where, store, ["--info"])
        require(fields(lines[-1]) == source["active"], "activation changed")
    study.check_specs(dest / "extended", suite, subjects() if cases is None else cases)


def law_args():
    flags = ["--proof-strategy=learn", "--fuel=3"]
    for phase, folder, names in (
        ("train", "train", study.TRAIN),
        ("validation", "validate", study.VALIDATION),
    ):
        for name in names:
            file, entry = name.split(":")
            flags.append(f"--{phase}-target={HERE / folder / file}.disp:{entry}")
    for phase, name in (("train", "reservation"), ("validation", "words")):
        flags.append(f"--{phase}-target={HERE / 'extend' / name}.disp:{name}")
    return flags


def extra_files(store, frozen):
    known = audit.ledger(frozen)
    require(all((store / k).read_bytes() == v for k, v in known.items()), "changed equation state")
    return {
        path.name: base64.b64encode(path.read_bytes()).decode()
        for path in store.iterdir()
        if path.is_file() and path.name not in known
    }


def fit(where):
    frozen = study.verify(where)
    store = where / "guided"
    shutil.copytree(where / "store", store)
    lines, elapsed = study.optimize(where, store, law_args())
    again, _ = study.optimize(where, store, ["--info"])
    require(lines[-2:] == again and fields(again[0]) == frozen["active"], "guide reload changed")
    fitted = {"train_ns": elapsed, "log": lines, "objects": extra_files(store, frozen)}
    save(where / "fit.json", fitted)
    validate_fit(fitted, frozen)
    print(*lines, sep="\n", flush=True)


def validate_fit(fitted, frozen):
    lines = fitted["log"]
    require(len(lines) == 10 and fields(lines[-2]) == frozen["active"], "wrong proof fit")
    train = [fields(x) for x in lines[:4]]
    valid = [fields(x) for x in lines[4:8]]
    require(sum(int(x["search_ns"]) for x in train) <= fitted["train_ns"], "wrong training duration")
    for phase, batch in (("train", train), ("validate", valid)):
        expected = [(x["program"], x["law"]) for x in frozen["examples"] if x["phase"] == phase]
        require([(x["program"], x["law"]) for x in batch] == expected, "wrong proof partition")
    active = fields(lines[-1])
    state = frozen["active"]["equations"]
    guide = active["proof_state"]
    objects = {k: base64.b64decode(v, validate=True) for k, v in fitted["objects"].items()}
    require(objects.pop("proofs-" + state) == guide.encode(), "wrong guide pointer")
    receipt = objects.pop(guide)
    require(audit.sha(b"proof-strategies-v2:" + receipt) == guide, "wrong guide digest")
    rows = receipt.decode().splitlines()
    require(rows[0] == state and len(rows) == 5, "wrong guide parent")
    for row, base, test in zip(rows[1:], train, valid, strict=True):
        law = base["law"]
        measurements = [list(map(int, base[k].split("/"))) for k in METHODS]
        costs = [x[0] for x in measurements]
        require(all(len(m) == 3 and min(m) >= 0 and m[0] > 0 for m in measurements), "wrong proof trial")
        require(sum(a + b for _, a, b in measurements) <= int(base["search_ns"]), "wrong trial timing")
        require(base["method"] == METHODS[costs.index(min(costs))], "wrong training winner")
        before, after, kept, entries = (int(test[k]) for k in ("before", "after", "restored", "entries"))
        require(test["law"] == law and 0 < after <= before and 0 <= kept <= entries, "bad validation")
        chosen = "template" if kept else base["method"] if after < before else "full"
        require(test["method"] == chosen, "incorrect validation decision")
        obj = test["object"]
        ids = [law, base["program"], test["program"]]
        require(row.split() == ids + list(map(str, [*costs, before, after, kept])) + [obj], "wrong receipt")
        if kept:
            data = objects.pop(obj)
            domain = f"proof-template-v2:{state}:{law}:".encode()
            require(audit.sha(domain + data) == obj, "wrong template digest")
            chunks = data.split(b"\xff")
            require(
                len(chunks) == entries + 1 and not chunks[-1] and sum(map(bool, chunks)) == kept, "wrong mask"
            )
            require(all(b"\xfe" in c for c in chunks if c), "missing control profile")
        else:
            require(obj == "-", "template without promotion")
        require(active[law] == f"{test['method']}/{kept}", "different saved guide")
    require(not objects, "unexpected fitted object")
    return guide


def restore(folder, fitted, frozen):
    """Materialize the checked law and proof histories, without modifying an existing store."""
    ledger = audit.ledger(frozen)
    guide = validate_fit(fitted, frozen)
    extras = {k: base64.b64decode(value, validate=True) for k, value in fitted["objects"].items()}
    pointer = "proofs-" + frozen["active"]["equations"]
    require(all(k == pointer or audit.valid_digest(k) for k in extras), "unsafe object name")
    require(not ledger.keys() & extras.keys(), "overlapping histories")
    folder.mkdir(parents=True)
    for key, data in (ledger | extras).items():
        (folder / key).write_bytes(data)
    require(extra_files(folder, frozen) == fitted["objects"], "corrupt restored history")
    return guide


def compile_one(where, case, method, output):
    lines, elapsed = study.optimize(
        where,
        where / "guided",
        [
            f"--target={HERE / 'proofs' / case.name}.disp:{case.name}",
            "--fuel=1",
            f"--proof-strategy={method}",
            f"--out={output}",
        ],
    )
    row = fields(lines[-1])
    for k in row:
        if k in NUMERIC or k.endswith("_ns"):
            row[k] = int(row[k])
    return dict(row, elapsed_ns=elapsed, elf=digest(output))


def compare(where, cpu):
    frozen = study.verify(where)
    fitted = read(where / "fit.json")
    validate_fit(fitted, frozen)
    require(extra_files(where / "guided", frozen) == fitted["objects"], "proof guide changed")
    data = read(where / "proofs/results.json")
    require(data["affinity"] == cpu and data["freeze"] == frozen, "different native run")
    runs = paired(where, data, fitted, cpu)
    study.verify(where)
    return {"native": data, "fit": fitted, "runs": runs}


def paired(where, data, fitted, cpu):
    frozen = data["freeze"]
    cases = subjects()
    os.sched_setaffinity(0, {cpu})
    runs = {}
    path = where / "comparison"
    path.mkdir()
    for index in range(ROUNDS):
        sequence = cases if index % 2 == 0 else reversed(cases)
        for j, case in enumerate(sequence):
            folder = path / case.name
            folder.mkdir(exist_ok=True)
            order = ["auto", "full"] if j % 2 == 0 else ["full", "auto"]
            pair = {"order": order}
            for method in order:
                pair[method] = compile_one(where, case, method, folder / method)
            runs.setdefault(case.name, []).append(pair)
            save(folder / "measurements.json", runs[case.name])
            check_pair(
                pair, data["cases"][case.name]["builds"]["learned"], fields(fitted["log"][-1])["proof_state"]
            )
            print(
                index + 1,
                case.name,
                pair["auto"]["restored"],
                pair["auto"]["fallbacks"],
                *(pair[m]["proof_ns"] for m in order),
                flush=True,
            )
    require(extra_files(where / "guided", frozen) == fitted["objects"], "held-out execution changed guide")
    return runs


def check_pair(pair, base, guide):
    a, b = pair["auto"], pair["full"]
    require(a["proof_state"] == guide and b["proof_state"] == "-", "wrong proof control")
    require(all(a[k] == b[k] == base[k] for k in AGREE), "changed law, graph or executable")
    require(not b["fallbacks"] and not b["restored"], "contaminated full control")
    require(
        b["proof_ops"] == int(base["proof_ops"]) and b["proof_method"] == base["proof_method"],
        "full proof changed",
    )
    for x in (a, b):
        require(all(v >= 0 for k, v in x.items() if k.endswith("_ns")), "negative duration")
        require(0 <= x["restored"] <= x["proof_ops"] and 0 <= x["fallbacks"] <= x["attempts"], "bad counters")
        require(0 <= x["generate_ns"] + x["check_ns"] <= x["proof_ns"] <= x["search_ns"], "bad proof timer")
        require(x["prepare_ns"] + x["search_ns"] + x["emit_ns"] <= x["elapsed_ns"], "bad build timer")
        methods = x["proof_method"].split(",") if x["proof_method"] != "-" else []
        require(("template" in methods) == bool(x["restored"]), "missing restored proof")


def metric(pairs, key):
    ratios = []
    for pair in pairs:
        a, b = (pair[method][key] for method in ("auto", "full"))
        require(a >= 0 and b >= 0, "negative duration")
        if not a and not b:
            continue
        require(a and b, "incomplete proof timing")
        ratios.append(b / a)
    if not ratios:
        return {"ratio": None, "faster": 0, "win": False, "loss": False}
    require(len(ratios) == ROUNDS, "inconsistent proof coverage")
    ratio = median(ratios)
    faster = sum(r > 1 for r in ratios)
    slower = sum(r < 1 for r in ratios)
    return {
        "ratio": ratio,
        "faster": faster,
        "win": ratio >= 1.2 and faster >= 5,
        "loss": ratio <= 1 / 1.2 and slower >= 5,
    }


def previous():
    seen = {
        row["builds"]["plain"].get("program")
        for label in audit.BATCHES
        for row in audit.record(label, None)["cases"].values()
    }
    for report in (callers.read(), audit.record("final/inventory", None)):
        seen.update(build.get("program") for row in report["cases"].values() for build in row.values())
    addition = HERE / "results/encodings.json.gz"
    if addition.exists():
        with gzip.open(addition, "rt") as f:
            for run in json.load(f):
                seen.update(row["builds"]["plain"].get("program") for row in run["cases"].values())
    return seen


def check(data):
    report = audit.audit(data["native"])
    frozen = report["freeze"]
    reference = audit.record("shared/distance", None)["freeze"]
    expected = dict(reference, version=frozen["version"])
    require(frozen == expected and report["suite"] == "proofs", "different law history")
    require(all(audit.valid_digest(frozen["version"][k]) for k in ("compiler", "inputs")), "invalid compiler")
    guide = validate_fit(data["fit"], frozen)
    runs = data["runs"]
    require(set(runs) == set(report["cases"]), "incomplete proof experiment")
    seen = previous()
    summary = {}
    for index, case in enumerate(subjects()):
        name = case.name
        row = report["cases"][name]
        require("samples" in row and "error" not in row, f"missing output checks for {name}")
        base = row["builds"]["learned"]
        require(base["proof_state"] == "-" and not int(base["restored"]), "previously guided baseline")
        pairs = runs[name]
        require(len(pairs) == ROUNDS, "wrong number of proof pairs")
        for round_id, pair in enumerate(pairs):
            order = ["auto", "full"] if (index + round_id) % 2 == 0 else ["full", "auto"]
            require(pair["order"] == order, "wrong proof order")
            check_pair(pair, base, guide)
            for mode in order:
                for key in ("proof_ops", "restored", "fallbacks", "proof_method"):
                    require(pair[mode][key] == pairs[0][mode][key], "changed proof decision")
        stats = {key: metric(pairs, key) for key in METRICS}
        auto = pairs[0]["auto"]
        summary[name] = dict(
            stats,
            group=case.group,
            fresh=base["program"] not in seen,
            restored=auto["restored"],
            fallbacks=auto["fallbacks"],
            ops=auto["proof_ops"],
            full_ops=pairs[0]["full"]["proof_ops"],
            method=auto["proof_method"],
        )
    return summary


def scores(summary, key):
    wins = [n for n, s in summary.items() if s[key]["win"] and s["fresh"] and s["group"] in GROUPS]
    losses = [n for n, s in summary.items() if s[key]["loss"]]
    groups = [g for g in GROUPS if sum(summary[n]["group"] == g for n in wins) >= 2]
    return wins, losses, groups


def collect(dest):
    folder = dest / "extended"
    return {
        "native": read(folder / "proofs/results.json"),
        "fit": read(folder / "fit.json"),
        "runs": {c.name: read(folder / "comparison" / c.name / "measurements.json") for c in subjects()},
    }


def archive(path=ARCHIVE):
    with gzip.open(path, "rt") as stream:
        return json.load(stream)


def describe(data):
    summary = check(data)
    report = data["native"]
    print("Proof training and validation", round(data["fit"]["train_ns"] / 1e9, 2), "s")
    for name, s in summary.items():
        ratios = [f"{s[k]['ratio']:.2f}" if s[k]["ratio"] else "-" for k in METRICS]
        print(
            f"{name:14}",
            s["group"],
            s["restored"],
            "restored",
            s["fallbacks"],
            "fallbacks",
            *ratios,
            "" if s["fresh"] else "previous graph",
        )
    for k in METRICS:
        wins, losses, groups = scores(summary, k)
        print(k, "wins", wins, "losses", losses, "groups", groups, "passed", len(groups) >= 2)
    for metric_name in ("ticks", "wall_ns"):
        for ref in ("cold", "four", "full"):
            print(
                metric_name,
                ref,
                "wins",
                audit.score(report, ref, metric_name)[0],
                "losses",
                audit.losses(report, ref, metric_name),
            )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    action = parser.add_mutually_exclusive_group()
    for name in ("prepare", "build", "measure", "compare", "pack", "archive", "restore"):
        action.add_argument("--" + name, type=Path)
    parser.add_argument("--compiler", type=Path)
    parser.add_argument("--jobs", type=int, default=1)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    parser.add_argument("--save", type=Path)
    args = parser.parse_args()
    if args.save and not args.pack:
        parser.error("--save requires --pack")
    if args.prepare:
        if not args.compiler:
            parser.error("--prepare requires --compiler")
        work = args.prepare.resolve()
        prepare(work, args.compiler.resolve())
        fit(work / "extended")
    elif args.build or args.measure:
        subjects()
        subprocess.run(
            [
                sys.executable,
                HERE / "followup.py",
                "build" if args.build else "measure",
                (args.build or args.measure).resolve(),
                "--suite",
                "proofs",
                "--jobs",
                str(args.jobs),
                "--cpu",
                str(args.cpu),
            ],
            cwd=ROOT,
            check=True,
        )
    elif args.restore:
        data = archive()
        check(data)
        print("Restored proof strategy", restore(args.restore, data["fit"], data["native"]["freeze"]))
    elif args.compare:
        describe(compare(args.compare.resolve() / "extended", args.cpu))
    else:
        data = collect(args.pack.resolve()) if args.pack else archive(args.archive or ARCHIVE)
        describe(data)
        if args.save:
            compressed = replication.compress(data)
            require(json.loads(gzip.decompress(compressed)) == data, "compression error")
            with args.save.open("xb") as stream:
                stream.write(compressed)


if __name__ == "__main__":
    main()
