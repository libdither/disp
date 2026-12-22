#!/usr/bin/env python
"""Audit policy selection, fresh-process transfer and two independent compiler rejections."""

import argparse
import base64
import gzip
import json
import os
import runpy
from pathlib import Path
from statistics import median

import audit
import chain_trials
import engines
import replication
from study import HERE, ROOT, digest, fields, read, require

ARCHIVE = HERE / "results/policy.json.gz"
PROVER = HERE / "results/prover.json.gz"
RECORD = "99a3a7d40203dfe752feb5fa8be7116345862bdeef6d8a51e8f0ca9737986dca"
EXPERIMENT = runpy.run_path(str(ROOT / "scripts/optimizer-study.py"))
SPLIT = {
    "train": ["sym_machine:v_is_sym"],
    "validation": ["sym_machine:env_lookup_tagged"],
    "heldout": ["sym_machine:env_has_pair", "sym_machine:resolve_head"],
}
BATCHES = {
    "library": EXPERIMENT["CONFIRM"],
    "optimizer": EXPERIMENT["OPTIMIZER"],
    "terms": ["flywheel/derive/terms:Term." + n for n in ("calls", "smaller", "children", "factor")],
    "proposals": ["flywheel/derive/grammar:Schema.valid", "flywheel/derive/selector:Selector.valid"],
}


def assess(pairs):
    require(len(pairs) == 5 and min(min(p) for p in pairs) > 0, "invalid policy sample")
    wins = sum(b < a for a, b in pairs)
    useful = sum(20 * b <= 19 * a for a, b in pairs)
    difference = median(a - b for a, b in pairs)
    return {
        "wins": wins,
        "at_least_five_percent": useful,
        "saving_ns": difference if wins >= 4 and useful >= 3 else 0,
        "ratio": median(a / b for a, b in pairs),
    }


def promotion(lines):
    info = EXPERIMENT["summarize"]("\n".join(lines), SPLIT, None)
    require(info["decision"] == "promoted", "no policy promotion")
    for role, prefix in [("train", "train"), ("validation", "reference")]:
        require(
            [s.split()[1] for s in lines if s.startswith(prefix + " ")] == [SPLIT[role][0].split(":")[1]],
            "wrong training split",
        )
    trials = {
        s.split()[0]: int(fields(s)["validation_ns"]) for s in info["proposals"] if "validation_ns=" in s
    }
    require(info["selected"] == min(trials, key=trials.get), "wrong policy selected")
    return {
        k: info[k] for k in ("selected", "cost_ns", "median_saving_ns", "expected_uses", "measurements")
    } | {"gain": {n: assess(r["pairs_ns"]) for n, r in info["transfer"].items()}}


def evolution(path=PROVER):
    """Recompute the gates from the original receipts. These two builds predate the frozen guide."""
    raw = gzip.decompress(path.read_bytes())
    require(audit.sha(raw) == RECORD, "changed prover record")
    data = json.loads(raw)
    joint = data["joint"]
    require(
        (joint["native_image"], joint["control_image"]) == (engines.OPTIMIZER, engines.CONTROL),
        "wrong control",
    )
    o = data["optimization"]
    policy = promotion(o["learned_search"])
    state = o["final_state"]
    require(state["recipe"] == policy["selected"] and state["original"] == state["active"], "changed parent")
    result = {}
    for (kind, name), receipt in zip(
        [("search", "auto_search_run"), ("evaluator", "m_steps_env_go")], state["receipts"], strict=True
    ):
        run = o["trials"][kind]
        image = o["images"][name]
        require(
            run[0] == state["original"]
            and run[1] == image["image"] != image["parent"] == state["active_image"],
            "different trial",
        )
        require(run[2].split()[2] == name and fields(run[2])["policy"] == state["recipe"], "different policy")
        require(
            run[7].startswith("verified " + name + " ") and run[3].startswith("rejected "), "wrong decision"
        )
        cost = int(fields(run[3])["cost_ns"])
        require(
            not receipt["accepted"] and receipt["cost_ns"] == cost and receipt["saving_ns"] == 0,
            "invalid receipt",
        )
        require(
            cost > int(fields(run[4])["build_ns"]) + int(fields(run[5])["replay_ns"]) > 0,
            "undercharged build",
        )
        for i, row in zip((9, 11), receipt["results"], strict=True):
            left, right = map(int, fields(run[i - 1])["executions"].split("/"))
            require(
                left == right > 0 and run[i - 1].split()[1] == row["task"] == run[i].split()[0],
                "different profile",
            )
            pairs = [list(map(int, x.split("/"))) for x in run[i].split()[2:-1]]
            stats = assess(pairs)
            require(
                all(row[key] == stats[key] for key in ("wins", "at_least_five_percent", "saving_ns")),
                "invalid counts",
            )
            require(stats["saving_ns"] == int(fields(run[i])["saving_ns"]) == 0, "wrong savings")
        result[name] = receipt
    return {"policy": policy, "trials": result, "profile": o["body_percent_of_elapsed_tsc"]}


def collect(work, compiler, core):
    store = work / "state"
    objects = {}
    for path in (store / "seen", store / "latest", store / "active"):
        objects[path.name] = path.read_text()
    for key, kind in (("seen", "history"), ("active", "policy"), ("latest", "experiment")):
        objects[kind] = EXPERIMENT["read_object"](store, kind, objects[key]).decode()
    lines = (work / "learning").read_text().splitlines()
    rec = promotion(lines)
    objects["detail"] = EXPERIMENT["read_object"](store, "measurements", rec["measurements"]).decode()
    first = fields(objects["detail"].splitlines()[1])["history"]
    objects["initial"] = EXPERIMENT["read_object"](store, "history", first).decode()
    # Both commands retain the selected bodies and constant pools by content.
    # Validate the digests from each independent store before sharing a copy.
    artifacts = {}
    groups = {}
    for batch in BATCHES:
        groups[batch] = g = read(work / (batch + ".json"))
        for item in g["artifacts"].values():
            for label, kind in [("code_sha256", "body"), ("constants_sha256", "constants")]:
                for folder in (store, work / "full"):
                    artifacts.setdefault(item[label], None)
                    if artifacts[item[label]] is None:
                        candidates = [
                            f for f in folder.iterdir() if len(f.name) == 64 and digest(f) == item[label]
                        ]
                        require(len(candidates) == 1, "missing selected body")
                        artifacts[item[label]] = base64.b64encode(candidates[0].read_bytes()).decode()
                    value = base64.b64decode(artifacts[item[label]])
                    actual = EXPERIMENT["read_object"](folder, kind, audit.sha(kind.encode() + b":" + value))
                    require(value == actual, "different selected body")
    return {
        "compiler": digest(compiler),
        "cpu": core,
        "objects": objects,
        "learning": lines,
        "groups": groups,
        "artifacts": artifacts,
    }


def check(data):
    require(
        data["compiler"] == chain_trials.HELPERS[1] and set(data["groups"]) == set(BATCHES),
        "incomplete policy study",
    )
    lines = data["learning"]
    p = promotion(lines)
    objects = data["objects"]
    for key, kind in (("active", "policy"), ("latest", "experiment"), ("seen", "history")):
        require(audit.sha((kind + ":" + objects[kind]).encode()) == objects[key], "corrupt " + kind)
    require(
        audit.sha(("measurements:" + objects["detail"]).encode()) == p["measurements"],
        "corrupt policy receipt",
    )
    info = objects["detail"].splitlines()
    require(
        objects["policy"].splitlines() == ["-", p["selected"], objects["latest"]], "different active policy"
    )
    require(objects["experiment"].splitlines() == [lines[-1], info[0], p["measurements"]], "different trial")
    first = audit.sha(("history:" + objects["initial"]).encode())
    require(info[1:4] == ["history=" + first, "prior=-", "setup_ns=0"], "reused training store")
    require(info[7:] == [lines[0], "response=local", *lines[1:-1]], "different training evidence")
    known = set()
    for row, targets in zip(info[4:7], SPLIT.values(), strict=True):
        mapping = fields(row)
        require(set(mapping) == {s.split(":")[1] for s in targets}, "unexpected policy examples")
        known.update(mapping.values())
    require(len(known) == 4 and set(objects["initial"].splitlines()) == known, "non-disjoint training inputs")
    results = {}
    used = set()
    for kind, targets in BATCHES.items():
        group = data["groups"][kind]
        require(
            data["compiler"] == group["compiler_sha256"] and group["targets"] == targets,
            "different compiler or functions",
        )
        require(group["policy"] == {"full": "*BOIEAL/RXM", "learned": p["selected"]}, "different policy")
        names = {s.split(":")[1] for s in targets}
        require(group["artifacts"].keys() == names, "missing selected view")
        for a in group["artifacts"].values():
            require(1 <= a["arity"] <= 6 and a["module"] not in known, "reused target")
            known.add(a["module"])
            for key in ("code_sha256", "constants_sha256"):
                require(
                    a[key] in data["artifacts"]
                    and audit.sha(base64.b64decode(data["artifacts"][a[key]], validate=True)) == a[key],
                    "changed artifact",
                )
                used.add(a[key])
        runs = group["runs"]
        for r in runs:
            require(set(r) == set(group["policy"]), "missing comparison")
            for sample in r.values():
                require(
                    sample["search_ns"].keys() == names
                    and min(sample["search_ns"].values()) > 0
                    and sum(sample["search_ns"].values()) <= sample["process_ns"],
                    "inconsistent search time",
                )
        stats = {}
        for name in sorted(names):
            stats[name] = assess([[r[k]["search_ns"][name] for k in ("full", "learned")] for r in runs])
        results[kind] = {
            "search": stats,
            "process": assess([[r[k]["process_ns"] for k in ("full", "learned")] for r in runs]),
        }
    require(known == set(objects["history"].splitlines()), "policy saw other functions")
    require(used == data["artifacts"].keys(), "unused outputs")
    direct = [
        [
            sum(data["groups"][group]["runs"][i][kind]["process_ns"] for group in ("terms", "proposals"))
            for kind in ("full", "learned")
        ]
        for i in range(5)
    ]
    return {"policy": p, "batches": results, "cpu": data["cpu"], "commands": direct}


def run(work, compiler, core):
    os.sched_setaffinity(0, {core})
    work.mkdir(parents=True)
    args = [
        f"--{label}-target=core/{s.replace(':', '.disp:')}"
        for label, targets in SPLIT.items()
        for s in targets
    ]
    log, _ = EXPERIMENT["invoke"](
        compiler,
        "opt",
        "--recursive",
        f"--state-dir={work / 'state'}",
        *args,
        "--expected-uses=1000",
        "--time-ms=600000",
    )
    (work / "learning").write_text(log)
    chosen = promotion(log.splitlines())["selected"]
    for label, batch in BATCHES.items():
        EXPERIMENT["confirm"](compiler, work, chosen, batch, label + ".json")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--run", type=Path)
    mode.add_argument("--pack", type=Path)
    parser.add_argument("--compiler", type=Path)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    parser.add_argument("--out", type=Path)
    args = parser.parse_args()
    print("Earlier decisions", evolution())
    folder = args.run or args.pack
    if folder:
        if not args.compiler or not args.out:
            parser.error("--compiler and --out are required")
        if args.run:
            run(folder.resolve(), args.compiler.resolve(), args.cpu)
        data = collect(folder.resolve(), args.compiler.resolve(), args.cpu)
    else:
        data = engines.archive(ARCHIVE)
    report = check(data)
    print("Repeat", report["policy"])
    for label, batch in report["batches"].items():
        print(label, batch["process"])
        for name, result in batch["search"].items():
            print(" ", name, result)
    if folder:
        with args.out.open("xb") as f:
            f.write(replication.compress(data))
        require(engines.archive(args.out) == data, "changed policy archive")


if __name__ == "__main__":
    main()
