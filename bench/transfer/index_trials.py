#!/usr/bin/env python
"""Transfer two learned index equations. All laws, search orders and proofs come from the frozen compiler."""

import argparse
import json
import os
import shutil
from pathlib import Path
from random import Random

import audit
import chain_trials
import frozen
import integrated
import replication
import study
from study import HERE, ROOT, digest, fields, read, require, save

ARCHIVE = HERE / "results/indexing.json.gz"
SUITE = "indexing"
RULES = ("sacpasbc", "sacsbpac")
TRAIN = ("listing", "latest")
VALIDATE = ("extract", "restore")
MODES = {"plain": 0, "cold": 1, "ten": 10, "wide": 51, "full": 512, "prior": 1, "isolated": 1, "learned": 1}


def retained(directory, expected=chain_trials.HELPERS[1]):
    """One mixed-history attempt on all earlier program graphs, including aliases."""
    require(digest(directory / "disp") == expected, "different optimizer")
    store = directory / "store"
    pointer = (store / "equations").read_text()
    previous = integrated.archive(integrated.REPAIRED)["reports"]
    rows = {}
    for suite, report in previous.items():
        for name, case in report["cases"].items():
            spec = HERE / suite / (name + ".disp")
            lines, cost = study.optimize(directory, store, [f"--target={spec}:{name}", "--fuel=1"])
            r = dict(fields(lines[-1]), elapsed_ns=cost)
            before = case["builds"]["learned"]
            require(
                r["program"] == before["program"] and r["state"] == pointer, "different problem or history"
            )
            rows[f"{suite}/{name}"] = r
            print(
                suite,
                name,
                before["law"],
                r["law"],
                "same" if r["graph"] == before["graph"] else "changed",
                flush=True,
            )
            save(directory / "retained.json", rows)
    return rows


MANIFEST = "c57b22409c032f90912db511dc662406149b768154866900c966d123a05c0c7e"


def subjects():
    cases = study.load_suite(SUITE)
    sources = study.paths(SUITE, cases)
    for name in (*TRAIN, *VALIDATE):
        path = HERE / SUITE / (name + ".disp")
        sources[str(path.relative_to(HERE))] = digest(path)
    require(audit.sha(json.dumps(sources, sort_keys=True).encode()) == MANIFEST, "different index cases")
    return cases


def examples():
    from trees import Case, nats

    values = [[], [0], [2, 0], [0, 3, 3], [2, 1, 0, 3], [0, 4, 1, 2, 3]]
    expected = {
        "listing": lambda xs: [*xs, 0],
        "latest": lambda xs: xs[::-1],
        "extract": lambda xs: [x + 1 for x in xs],
        "restore": lambda xs: [*(x for x in xs[::-1] if x), 0],
    }
    return [
        Case(name, "fitting", name, [((nats(xs),), nats(f(xs))) for xs in values], [])
        for name, f in expected.items()
    ]


def old_history():
    return chain_trials.archive(chain_trials.WINDOWS)[0]["freeze"]


def learn(directory, compiler, previous=None):
    directory.mkdir(parents=True)
    shutil.copy2(compiler, directory / "disp")
    store = directory / "store"
    if previous:
        store.mkdir()
        for name, value in audit.ledger(previous).items():
            (store / name).write_bytes(value)
    args = [
        f"--{phase}-target={HERE}/{SUITE}/{spec}.disp:{spec}"
        for phase, names in [("train", TRAIN), ("validation", VALIDATE)]
        for spec in names
    ]
    lines, elapsed = study.optimize(directory, store, args)
    active, cost = study.optimize(directory, store, ["--info"])
    print(*lines, sep="\n", flush=True)
    require(active == [lines[-1]], "reload")
    save(directory / "fit.json", {"lines": lines, "train_ns": elapsed, "reload_ns": cost})


def history(fit, previous=None):
    lines = fit["lines"]
    examples = [dict(fields(line), phase=line.split()[0]) for line in lines[:-1]]
    require([r["phase"] for r in examples] == ["train"] * 2 + ["validate"] * 2, "wrong split")
    require(
        sum(int(r["prepare_ns"]) + int(r["search_ns"]) for r in examples) <= fit["train_ns"]
        and fit["reload_ns"] > 0,
        "wrong cost",
    )
    for i, r in enumerate(examples):
        require(
            audit.valid_digest(r["program"]) and 0 < int(r["proof_ns"]) <= int(r["search_ns"]),
            "wrong training",
        )
        require(
            int(r["attempts"]) == (216 if i < 2 else 1) and int(r["valid"]) == 1 and int(r["refused"]) == 0,
            "unexpected budget",
        )
        require(
            r["law"] == RULES[i % 2] and int(r["before"]) * 5 >= int(r["after"]) * 6 > 0,
            "unqualified equation",
        )
    old = previous["examples"] if previous else []
    objects = audit.ledger(previous) if previous else {}
    all_rows = old + examples
    require(len({r["program"] for r in all_rows}) == len(all_rows), "duplicate train or validation")
    data = audit.receipts(all_rows)
    key = audit.sha(b"derived-equations-v1:" + data)
    objects[key] = data
    objects["equations"] = key.encode()
    active = fields(lines[-1])
    confirmed = {r["law"] for r in all_rows if r["phase"] == "validate"}
    wanted = {r["feature"]: r["law"] for r in all_rows if r["phase"] == "train" and r["law"] in confirmed}
    require(
        active == dict(wanted, equations=key, examples=str(len(all_rows))), "wrong pointer or rejected law"
    )
    return {"active": active, "examples": all_rows}, objects


def stores(isolated, mixed):
    prior = old_history()
    single = history(isolated)
    combined = history(mixed, prior)
    for a, b in zip(single[0]["examples"], combined[0]["examples"][-4:], strict=True):
        require(all(a[k] == b[k] for k in ("program", "feature", "law")), "training changed")
    return {"prior": (prior, audit.ledger(prior)), "isolated": single, "learned": combined}


def build(root, compiler, isolated, mixed):
    require(
        digest(compiler) == chain_trials.HELPERS[1] and frozen.key(ROOT) == chain_trials.HELPERS[0],
        "wrong compiler",
    )
    cases = subjects()
    histories = stores(isolated, mixed)
    root.mkdir(parents=True)
    save(root / "histories.json", {"isolated": isolated, "learned": mixed})
    compile_set(root, SUITE, cases, histories, MODES, {mode: compiler for mode in MODES})
    subjects()


def compile_set(root, suite, cases, histories, modes, binaries):
    for mode in modes:
        folder = root / mode
        folder.mkdir()
        shutil.copy2(binaries[mode], folder / "disp")
        if mode in histories:
            store = folder / "store"
            store.mkdir()
            for name, data in histories[mode][1].items():
                (store / name).write_bytes(data)
            lines, _ = study.optimize(folder, store, ["--info"])
            require(fields(lines[-1]) == histories[mode][0]["active"], "wrong history")
    ordered = [(mode, case) for case in cases for mode in modes]
    Random(study.SEED + 122).shuffle(ordered)

    def emit(pair):
        mode, case = pair
        folder = root / mode
        label = "learned" if mode in histories else mode
        active = histories.get(mode, histories["learned"])[0]
        study.MODES = {**modes, label: modes[mode]}
        print(f"{mode:10}", end=" ", flush=True)
        r = study.compile_one(folder, suite, case, label, active)
        require("error" not in r, str(r.get("error", "build error")))
        target = root / "images" / case.name / mode
        target.parent.mkdir(parents=True, exist_ok=True)
        target.symlink_to(folder / suite / case.name / label, target_is_directory=True)

    previous = study.MODES
    try:
        for pair in ordered:
            emit(pair)
    finally:
        study.MODES = previous


def measure(root, core, choose=subjects, modes=MODES):
    os.sched_setaffinity(0, {core})
    study.MODES = dict(modes)
    rows = {}
    for c in choose():
        folder = root / "images" / c.name
        builds = {k: read(folder / k / "build.json") for k in modes}
        row = study.run_case(folder, c, builds)
        rows[c.name] = dict(row, builds=builds)
        print(
            core,
            c.name,
            builds["learned"]["law"],
            row["binaries"],
            row["samples"][row["large"]]["ticks"]["comparison"]["ten"],
            flush=True,
        )
        save(root / f"core-{core}.json", {"core": core, "rows": rows})
    choose()


def check_retention(rows, state):
    prior = integrated.archive(integrated.REPAIRED)["reports"]
    expected = {
        f"{suite}/{name}": row["builds"]["learned"]
        for suite, report in prior.items()
        for name, row in report["cases"].items()
    }
    require(expected.keys() == rows.keys(), "missing older tasks")
    seen = {}
    changed = []
    for spec, old in expected.items():
        r = rows[spec]
        require(r["program"] == old["program"] and r["state"] == state, "changed earlier input or state")
        verify_solution(r, state, 1)
        require(seen.setdefault(r["program"], r["graph"]) == r["graph"], "inconsistent alias")
        if old["graph"] != r["graph"]:
            changed.append({"name": spec, "old": old["law"], "new": r["law"]})
    return {"names": len(rows), "graphs": len(seen), "changed": changed}


def verify_solution(row, state, fuel):
    integers = (
        "attempts",
        "valid",
        "refused",
        "sites",
        "prepare_ns",
        "search_ns",
        "proof_ns",
        "emit_ns",
        "builtin",
    )
    numbers = {k: int(row[k]) for k in integers}
    audit.verify_trials({"learned": dict(row, **numbers)}, {}, {"learned": fuel}, states={"learned": state})
    require(row["proof_state"] == "-" and int(row["restored"]) == 0, "unexpected proof guide")
    if numbers["valid"]:
        require(
            int(row["proof_ops"]) > 0 and int(row["check_ns"]) > 0 and numbers["proof_ns"] > 0,
            "missing proof",
        )
    require(row["elapsed_ns"] > 0, "invalid duration")


def validate_runs(data, cases, states, modes):
    a, b = data
    require(a["core"] != b["core"] and a["rows"] != b["rows"], "one run")
    targets = {case.name for case in cases}
    require(a["rows"].keys() == b["rows"].keys() == targets, "wrong targets")
    report = {"limits": modes, "freeze": {}, "suite": SUITE, "pairs": 15}
    for c in cases:
        ra, rb = a["rows"][c.name], b["rows"][c.name]
        require(
            ra["builds"] == rb["builds"] and ra["samples"] != rb["samples"],
            "changed builds or repeated timings",
        )
        for row in [ra, rb]:
            audit.verify_case(dict(row, group=c.group, description=c.description), c, report, states=states)
        for k, r in ra["builds"].items():
            verify_solution(r, states.get(k, "-"), modes[k])
    return a["rows"]


def ratios(data, case, active, refs, metric):
    results = []
    for trial in data:
        row = trial["rows"][case.name]
        series = row["samples"][row["large"]][metric]["raw"]
        times = {name: series[key] for name, key in row["aliases"].items()}
        stats = {ref: study.compare(dict(times, learned=times[active]), ref) for ref in refs}
        results.append(stats)
    return {
        "win": all(s["win"] for r in results for s in r.values()),
        "ratios": [min(s["ratio"] for s in r.values()) for r in results],
    }


def check(data):
    require(
        data["source"] == MANIFEST and data["compiler"] == chain_trials.HELPERS[1],
        "changed compiler or tests",
    )
    cases = subjects()
    histories = stores(data["isolated"], data["learned"])
    states = {k: v[0]["active"]["equations"] for k, v in histories.items()}
    all_rows = histories["learned"][0]["examples"]
    known = {r["program"] for r in all_rows}
    profiles = {r["feature"] for r in all_rows}
    rows = validate_runs(data["runs"], cases, states, MODES)
    summaries = {}
    for c in cases:
        programs = rows[c.name]["builds"]
        b = programs["learned"]
        require(b["program"] not in known, "reused program")
        known.add(b["program"])
        if c.group in ("dependent", "development"):
            require(len({r["elf"] for r in programs.values()}) == 1, "unexpected control change")
        summaries[c.name] = item = {
            "group": c.group,
            "description": c.description,
            "feature": b["feature"],
            "unseen": b["feature"] not in profiles and b["feature"] != "-",
            "mixed": b["law"],
            "isolated": programs["isolated"]["law"],
            "prior": programs["prior"]["law"],
            "full": programs["full"]["law"],
            "rank": programs["full"]["rank"],
            "wide": programs["wide"]["elf"] == b["elf"],
            "exhaustive": programs["full"]["elf"] == b["elf"],
        }
        for method in ("learned", "isolated"):
            item[method + "_scores"] = {
                m: ratios(data["runs"], c, method, ("plain", "prior", "ten", "cold"), m)
                for m in ("ticks", "wall_ns")
            }
    goals = {}
    for metric in ("ticks", "wall_ns"):
        groups = {}
        for name, r in summaries.items():
            if (
                r["group"] in ("suffixes", "schedules", "trees")
                and r["unseen"]
                and r["learned_scores"][metric]["win"]
                and r["mixed"] in RULES
            ):
                groups.setdefault(r["group"], []).append(name)
        goals[metric] = {"groups": groups, "met": sum(len(g) == 2 for g in groups.values()) >= 2}
    return {
        "cases": summaries,
        "goals": goals,
        "retained": check_retention(data["retention"], states["learned"]),
        "train_ns": {mode: data[mode]["train_ns"] for mode in ("isolated", "learned")},
        "cores": [r["core"] for r in data["runs"]],
    }


def pack(build_dir, mixed, cores, out):
    trial = read(build_dir / "histories.json")
    trial.update(
        source=MANIFEST,
        compiler=chain_trials.HELPERS[1],
        runs=[read(build_dir / f"core-{c}.json") for c in cores],
        retention=read(mixed / "retained.json"),
    )
    check(trial)
    with out.open("xb") as f:
        f.write(replication.compress(trial))
    require(chain_trials.archive(out) == trial, "changed archive")
    return trial


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path)
    p.add_argument("--cpu", type=int, nargs=2)
    p.add_argument("--out", type=Path)
    p.add_argument("--run", type=Path)
    a = p.parse_args()
    if a.run:
        require(a.compiler and a.cpu and a.out, "supply --compiler, --cpu A B, --out")
        root = a.run.resolve()
        mixed, single, build_dir = root / "mixed", root / "isolated", root / "build"
        learn(single, a.compiler)
        learn(mixed, a.compiler, old_history())
        study.check_specs(single, SUITE, subjects() + examples())
        retained(mixed)
        build(build_dir, a.compiler, read(single / "fit.json"), read(mixed / "fit.json"))
        for core in a.cpu:
            measure(build_dir, core)
        data = pack(build_dir, mixed, a.cpu, a.out)
    else:
        data = chain_trials.archive(ARCHIVE)
    report = check(data)
    print("Older results", report["retained"])
    print("Targets", report["goals"])
    for k, r in report["cases"].items():
        print(k, r["feature"], r["mixed"], r["isolated"], r["rank"], r["learned_scores"])


if __name__ == "__main__":
    main()
