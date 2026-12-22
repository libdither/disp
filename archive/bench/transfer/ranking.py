#!/usr/bin/env python
"""What does the fitted ranking buy over testing the three validated consumer equations?

Use the identical frozen history, ordinary source and kernel. Rebuild a control
that tries the saved rules in ledger order, with three attempts instead of one.
Check both against the original programs before counting a timing. Eight
alternating fresh-process pairs on one core including loading and emission.
Use the same threshold as expense.py. This is a diagnostic on known examples.
"""

import argparse
import os
import shutil
import subprocess
from pathlib import Path
from random import Random

import audit
import chain_trials
import expense
import frozen
import replication
import study
from study import HERE, ROOT, digest, require, save
from trees import encode

ARCHIVE = HERE / "results/ranking.json.gz"
MODES = {"learned": 1, "stored": 3}
OLD = """		let hit := Selector.select(Selector.feature(binding), hints)
		let cold := Schema.order(ops)
		if (is_stem(hit) && Schema.valid(ops, hit.fst)) {
			[hit.fst, ...filter(cold, {k} => k != hit.fst)]
		} else { cold }"""
NEW = """		let approved := filter(hints, {r} =>
			(r.fst == "direct") == (ops.fst == ops.snd) && Schema.valid(ops, r.snd))
		let saved := dedup(map(approved, pair_snd))
		saved ++ filter(Schema.order(ops), {k} => not(raw_mem(saved, k)))"""


CONTROL = (
    "2f8e1dfb8c56e151f9c1d41502c5b414f3f280a98ffc6f15fc376d7289d91e84",
    "eeb0505c55147253bce0cca2ccea68dfbf67e4294d9e0ad8e4362b3c7d8343c8",
)


def build(dest, lean, version="helpers", expected=CONTROL):
    require(not dest.is_relative_to(ROOT), "use an external scratch directory")
    dest.mkdir(parents=True)
    source = dest / "source"
    frozen.compiler_source(source, version)
    path = source / "lib/flywheel/derive/search.disp"
    text = path.read_text()
    require(text.count(OLD) == 1, "different selector")
    path.write_text(text.replace(OLD, NEW))
    key = frozen.key(source)
    require(key == expected[0], "incorrect control source")
    print("Control source", key, flush=True)
    target = dest / "stored"
    subprocess.run(
        [lean, "self-build", "--with-optimizer", "-o", target],
        env=dict(os.environ, DISP_ROOT=str(source)),
        cwd=source,
        timeout=1200,
        check=True,
    )
    target.chmod(0o755)
    require(digest(target) == expected[1], "wrong inventory compiler")
    print("Control executable", digest(target), flush=True)
    return target


def schedule():
    cases = chain_trials.subjects("windows")
    rng = Random(study.SEED + 83)
    first = rng.sample(cases, len(cases) // 2)
    for index in range(expense.ROUNDS):
        for case in rng.sample(cases, len(cases)):
            order = list(MODES)
            if (case in first) ^ (index % 2 == 1):
                order.reverse()
            yield index, case, order


def prepare(parent, control, out):
    frozen = study.verify(parent)
    chain_trials.expect(frozen, chain_trials.HELPERS)
    require(digest(control) == CONTROL[1], "different control compiler")
    out.mkdir(parents=True)
    for label, program in (("stored", control), ("learned", parent / "disp")):
        folder = out / label
        folder.mkdir()
        shutil.copy2(program, folder / "disp")
        shutil.copytree(parent / "store", folder / "store")
        active, _ = study.optimize(folder, folder / "store", ["--info"])
        require(study.fields(active[-1]) == frozen["active"], "different loaded history")
    return frozen


def collect(parent, control, out, cpu):
    os.sched_setaffinity(0, {cpu})
    history = prepare(parent, control, out)
    result = {"control": CONTROL, "history": history, "core": cpu, "runs": []}
    for r, case, order in schedule():
        pair = {"name": case.name, "order": order}
        for mode in order:
            folder = out / mode / str(r)
            if not folder.exists():
                folder.mkdir()
                (folder / "disp").symlink_to(folder.parent / "disp")
                (folder / "store").symlink_to(folder.parent / "store")
            old = study.MODES["learned"]
            try:
                study.MODES["learned"] = MODES[mode]
                b = study.compile_one(folder, "windows", case, "learned", history)
            finally:
                study.MODES["learned"] = old
            require("error" not in b, f"failed build {case.name} {mode}")
            pair[mode] = b
        require(pair["stored"]["elf"] == pair["learned"]["elf"], "different program")
        for mode in order:
            exe = out / mode / str(r) / "windows" / case.name / "learned" / "run"
            args, expected = case.checks[r % len(case.checks)]
            study.execute(exe, b"".join(map(encode, args)), encode(expected), False)
        result["runs"].append(pair)
        save(out / "measurements.json", result)
    for mode, expected in (("learned", chain_trials.HELPERS), ("stored", CONTROL)):
        folder = out / mode
        require(digest(folder / "disp") == expected[1], "compiler changed")
        require(
            {p.name: digest(p) for p in (folder / "store").iterdir()} == history["objects"], "state changed"
        )
    require(study.verify(parent) == history, "changed study")


def check(data, windows):
    primary = windows[0]
    history = primary["freeze"]
    require(data["history"] == history and tuple(data["control"]) == CONTROL, "different experiment")
    chain_trials.expect(history, chain_trials.HELPERS)
    require(type(data["core"]) is int and data["core"] >= 0, "invalid core")
    stored = [
        r["law"]
        for r in reversed(history["examples"])
        if r["feature"].startswith("c")
        and r["phase"] == "train"
        and history["active"].get(r["feature"]) == r["law"]
    ]
    require(len(set(stored)) == len(stored) == MODES["stored"], "missing validated equations")
    results = {}
    for (_, case, order), pair in zip(schedule(), data["runs"], strict=True):
        require(pair["name"] == case.name and pair["order"] == order, "changed order")
        reference = primary["cases"][case.name]["builds"]["learned"]
        rank = [stored.index(k) + 1 if k != "-" else 0 for k in reference["law"].split(",")]
        for mode in order:
            b = pair[mode]
            require("error" not in b, "failed timing")
            audit.verify_trials({"learned": b}, history, {"learned": MODES[mode]})
            require(
                b["attempts"] == b["sites"] * MODES[mode]
                and b["proof_state"] == "-"
                and not int(b["restored"])
                and not int(b["fallbacks"]),
                "different budget or proof method",
            )
            require(
                all(reference[k] == b[k] for k in expense.IDENTITY if k not in {"rank", "attempts"}),
                "different search or output",
            )
            expected = reference["rank"] if mode == "learned" else ",".join(map(str, rank))
            require(b["rank"] == expected, "different ordering")
        results.setdefault(case.name, []).append(pair)
    return {
        name: {k: expense.paired(rows, k, "stored") for k in expense.METRICS}
        for name, rows in results.items()
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    either = parser.add_mutually_exclusive_group()
    either.add_argument("--build", type=Path)
    either.add_argument("--collect", type=Path)
    either.add_argument("--pack", type=Path)
    parser.add_argument("--lean", type=Path)
    parser.add_argument("--control", type=Path)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    parser.add_argument("--windows", type=Path, default=chain_trials.WINDOWS)
    parser.add_argument("--out", type=Path)
    args = parser.parse_args()
    if args.build:
        if not args.lean:
            parser.error("--build requires --lean")
        build(args.build.resolve(), args.lean.resolve())
        require(digest(args.build / "stored") == CONTROL[1], "unexpected control")
        return
    if args.collect:
        if not args.control or not args.out:
            parser.error("--collect requires --control and --out")
        collect(args.collect.resolve(), args.control.resolve(), args.out.resolve(), args.cpu)
        return
    if bool(args.pack) != bool(args.out):
        parser.error("use --pack with --out")
    data = study.read(args.pack / "measurements.json") if args.pack else chain_trials.archive(ARCHIVE)
    result = check(data, chain_trials.archive(args.windows))
    for k in expense.METRICS:
        rows = [m[k] for m in result.values()]
        print(k, sum(v["win"] for v in rows), "wins", sum(v["loss"] for v in rows), "losses")
    if args.pack:
        with args.out.open("xb") as out:
            out.write(replication.compress(data))
        require(chain_trials.archive(args.out) == data, "archive changed")


if __name__ == "__main__":
    main()
