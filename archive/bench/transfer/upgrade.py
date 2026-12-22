#!/usr/bin/env python
"""Test the *first* standard upgrade on directories outside training and admission.

No target, change or workload override. Keep a rejection. For a promotion
compare linting every other subdirectory of lib in 15 fresh-process pairs
on two physical cores. Success needs 9/13 at 1.2x and 12/15 on each core,
the selected routine exercised without traps, matching output and no
corresponding losses. Independently test compilation on three previously
timed programs, using one from each expansion family. Use five pairs there
and report the compiler's four-win, three-at-five-percent rule separately.
These are probes of the new executable, not new examples for rule learning.
"""

import argparse
import json
import os
import struct
import subprocess
from pathlib import Path
from random import Random

import audit
import chain_trials
import policies
import replication
import study
from study import HERE, ROOT, digest, fields, read, require, save

ARCHIVE = HERE / "results/upgrade.json.gz"
MANIFEST = "39bdeaea0fa626f9ea99c831bdb3cfcab68b589a09807f8f901309981a08c633"
USED = {"frontend", "tools", "flywheel"}
FOLDERS = [
    "bench",
    "crypto",
    "graph",
    "presheaf",
    "search",
    "stage",
    "syntax",
    "tests",
    "theories",
    "traits",
    "wasm",
    "worlds",
    "x86",
]
PROGRAMS = ("switches", "solo", "deadline")
SLOTS = [
    "x86_emit_instr",
    "x86_emit_fo_mod",
    "core_extract_fo_mod",
    "disp_lex",
    "parse_disp_surface_tokens",
    "desugar_front_items",
    "front_step",
    "front_supply_module",
    "sha256_hex",
    "merkle_hash_step",
    "core_export_check_hashes",
    "wasm_emit_bytes",
    "dl_use_edges_toks",
    "doc_lint_source_toks",
    "lint_source_body",
    "auto_search_run",
    "m_steps_env_go",
]
TOOLS = ("parent", "successor")
READ = policies.EXPERIMENT["read_object"]


def manifest():
    dirs = {d.name for d in (ROOT / "lib").iterdir() if d.is_dir()}
    require(dirs - USED == set(FOLDERS), "different directory list")

    def files(group):
        return {str(p.relative_to(ROOT)): digest(p) for p in (ROOT / "lib" / group).rglob("*.disp")}

    seen = {v for name in USED for v in files(name).values()}
    result = {group: files(group) for group in FOLDERS}
    require(all(group and seen.isdisjoint(group.values()) for group in result.values()), "repeated file")
    return result


def prepare(state, study_dir, compiler, core):
    """Copy only the promotion evidence. Never update a normal compiler installation."""
    state.mkdir()
    policy = (study_dir / "active").read_text()

    def inherit(kind, key):
        contents = READ(study_dir, kind, key)
        (state / key).write_bytes(contents)
        return contents.decode().splitlines()

    parent, _, receipt = inherit("policy", policy)
    require(parent == "-", "expected the first saved search policy")
    _, _, detail = inherit("experiment", receipt)
    history = fields(inherit("measurements", detail)[1])["history"]
    require(len(inherit("history", history)) == 4, "wrong policy split")
    for key, value in {"active": policy, "latest": receipt, "seen": history}.items():
        (state / key).write_text(value)
    os.sched_setaffinity(0, {core})
    command = [compiler, "evolve", f"--state-dir={state}"]
    first = subprocess.run(
        [*command, "--time-ms=9800000", "--expected-uses=1000"], cwd=ROOT, timeout=10200, check=False
    )
    require(
        first.returncode in (0, 1) and (state / "compiler-latest").is_file(), "missing automatic decision"
    )
    study.invoke([*command, "--info"], 300)


def record(state, previous=None, pointers=None):
    def get(kind, key):
        return READ(state, kind, key).decode()

    trial, active = pointers or (
        (state / "compiler-latest").read_text(),
        (state / "compiler-active").read_text(),
    )
    receipt = get("compiler-trial", trial)
    parent = receipt.splitlines()[0]
    parent_info = get("compiler", parent)
    active_info = get("compiler", active)
    data = {
        "receipt": receipt,
        "before": parent_info,
        "after": active_info,
        "active": active,
        "trial": trial,
        "policy": (state / "active").read_text(),
    }
    tools = {}
    for key, item in zip(TOOLS, (parent_info, active_info), strict=True):
        image = item.splitlines()[1]
        path = state / ("disp-" + image)
        require(digest(path) == image, "compiler changed")
        tools[key] = path
    verdict = decision(data, previous)
    if verdict["accepted"] and verdict["strategy"] == "memo":
        a, b = (path.read_bytes() for path in tools.values())
        diff = [i for i, (x, y) in enumerate(zip(a, b, strict=True)) if x != y]
        require(len(diff) == 1 and b[diff[0]] == a[diff[0]] + 1, "expected a single cache bit")
        start = 125 + struct.unpack_from("<i", a, 121)[0]
        table = start + 943 + struct.unpack_from("<Q", a, start + 714)[0]
        require(diff == [table + 32 * SLOTS.index(verdict["target"]) + 25], "wrong cache slot")
        data["byte"] = diff[0]
    return data, tools


def decision(data, previous=None):
    text = data["receipt"]
    require(audit.sha(("compiler-trial:" + text).encode()) == data["trial"], "corrupt decision")
    parent, child, train, line, *rows = text.splitlines()
    require(audit.sha(("compiler:" + data["before"]).encode()) == parent, "changed parent")
    require(audit.sha(("compiler:" + data["after"]).encode()) == data["active"], "changed successor")
    old, new = (data[k].splitlines() for k in ("before", "after"))
    if previous is None:
        require(
            old[1] == chain_trials.HELPERS[1] and old[4:] == ["-", "-", "--with-optimizer"],
            "wrong starting image",
        )
    else:
        require(previous["after"] == data["before"] and previous["active"] == parent, "wrong parent")
        require(previous["policy"] == data["policy"], "changed policy")
        require(previous["trial"] != data["trial"], "repeated decision")
    require(audit.valid_digest(data["policy"]), "invalid policy ID")
    require(old[0] == new[0] and old[2:4] == new[2:4], "source or processor changed")
    tag, strategy, name, *_ = train.split()
    require(
        tag == "training"
        and strategy in ("memo", "x86")
        and name in SLOTS[:-2]
        and int(fields(train)["calls"]) > 0
        and int(fields(train)["cycles"]) > 0
        and fields(train)["traps"] == "0",
        "wrong target",
    )
    paid = line.startswith("promoted ")
    cost = int(fields(line)["cost_ns"])
    require(cost > 0 and (paid or line.startswith("rejected ")), "unknown decision")
    require((data["active"] != parent) == paid, "wrong active image")
    results = {}
    if child != "-":
        require(rows[0].startswith("build_ns=") and rows[1].startswith("replay_ns="), "missing replay")
        elapsed = [
            int(fields(rows[0])["build_ns"]),
            int(fields(rows[1])["replay_ns"]),
            *map(int, fields(rows[1])["core_ns"].split("/")),
        ]
        require(len(elapsed) == 4 and min(elapsed) > 0 and sum(elapsed) < cost, "undercharged replay")
        require(audit.valid_digest(child) and child != old[1], "invalid candidate")
        changes = [x.split("=", 1)[1].split(":", 1)[0] for x in old[6:] if x.startswith("--x86=")]
        if strategy == "x86":
            changes.append(name)
        messages = [s.split() for s in rows[2:-4]]
        require(len(messages) == 2 * len(changes) and len(set(changes)) == len(changes), "missing evidence")
        for label, n in [("proposal", 3), ("verified", 4)]:
            items = [r for r in messages if r[0] == label]
            require(
                all(len(r) == n for r in items) and sorted(r[1] for r in items) == sorted(changes),
                "wrong replacement evidence",
            )
            if label == "verified":
                require(all(int(r[2]) > 0 and int(r[3]) >= 0 for r in items), "invalid replacement size")
        for index, folder in enumerate(("lib/tools", "lib/flywheel")):
            profile, trial = rows[-4 + 2 * index : len(rows) - 2 + 2 * index]
            require(profile.split()[1] == trial.split()[0] == folder, "unexpected admission task")
            a, b = map(int, fields(profile)["executions"].split("/"))
            require(min(a, b) > 0, "unused replacement")
            if strategy == "memo":
                require(b < a and int(fields(profile)["hits"]) > 0, "missing reuse")
            pairs = [list(map(int, p.split("/"))) for p in trial.split()[2:-1]]
            results[folder] = policies.assess(pairs)
            require(results[folder]["saving_ns"] == int(fields(trial)["saving_ns"]), "wrong credit")
        gains = [row["saving_ns"] for row in results.values()]
        require(
            sum(gains) == int(fields(line)["saving_ns"]) and fields(line)["expected_uses"] == "1000",
            "changed forecast",
        )
        justified = min(gains) > 0 and sum(gains) * 1000 > cost and cost < 9800 * 10**9
        require(paid == justified, "admission decision invalid")
        if paid:
            flag = (
                "--memoize=" + name if strategy == "memo" else "--x86=" + name + ":" + fields(train)["policy"]
            )
            require(
                new[1] == child and new[4:] == [parent, data["trial"], flag, *old[6:]],
                "wrong compiler receipt",
            )
    else:
        require(not paid and not rows and "reason=" in line, "accepted a failed trial")
    return {
        "accepted": paid,
        "strategy": strategy,
        "target": name,
        "cost": cost,
        "tests": results,
        "reason": line.partition("reason=")[2],
        "recipe": fields(train).get("policy"),
    }


def order(cpu, n, name):
    index = (*FOLDERS, *PROGRAMS).index(name)
    return list(TOOLS[:: 1 if (n + index + cpu // 2) % 2 else -1])


def lint(command, folder, observer=None):
    profile = ["profile", observer] if observer else []
    out, err, ns = study.invoke([command, *profile, "lint", "lib/" + folder], 180)
    row = {"output": [audit.sha(v) for v in (out, err)], "ns": ns}
    if observer:
        row["counters"] = list(map(list, struct.iter_unpack("<4Q", observer.read_bytes())))
        observer.unlink()
    return row


def program(command, path, name):
    target = HERE / "windows" / (name + ".disp")
    output = path / "run"
    out, _, ns = study.invoke(
        [
            command,
            "opt",
            "--recursive",
            "--derive",
            f"--state-dir={path / 'store'}",
            "--fuel=1",
            f"--target={target}:{name}",
            f"--out={output}",
        ],
        780,
    )
    stats = fields(out.decode().splitlines()[-1])
    return {
        "ns": ns,
        "elf": digest(output),
        **{k: stats[k] for k in ("graph", "program", "law", "state", "proof_state")},
    }


def measure(state, work, core):
    work.mkdir()
    os.sched_setaffinity(0, {core})
    evidence, tools = record(state)
    result = {"core": core, "evidence": evidence, "files": manifest(), "samples": {}, "profiles": {}}
    if decision(evidence)["accepted"]:
        original = chain_trials.archive(chain_trials.WINDOWS)[0]
        store = work / "store"
        store.mkdir()
        for name, body in audit.ledger(original["freeze"]).items():
            (store / name).write_bytes(body)
        for name in FOLDERS:
            result["profiles"][name] = {k: lint(cmd, name, work / "profile") for k, cmd in tools.items()}
        for names, count in [(FOLDERS, study.PAIRS), (PROGRAMS, 5)]:
            rng = Random(study.SEED + core)
            for n in range(count):
                for name in rng.sample(names, len(names)):
                    seq = order(core, n, name)
                    sample = {"order": seq}
                    for kind in seq:
                        cmd = tools[kind]
                        sample[kind] = lint(cmd, name) if name in FOLDERS else program(cmd, work, name)
                    result["samples"].setdefault(name, []).append(sample)
                    print(n + 1, name, *(round(sample[k]["ns"] / 1e6, 2) for k in TOOLS), flush=True)
                save(work / "measurements.json", result)
        require(
            manifest() == result["files"] and record(state)[0] == evidence, "upgrade changed during timing"
        )
    else:
        save(work / "measurements.json", result)


def check(data, reference=None):
    first = data[0]
    evidence = first["evidence"]
    verdict = decision(evidence)
    verdict["files"] = sum(len(group) for group in first["files"].values())
    require(
        audit.sha(json.dumps(first["files"], sort_keys=True).encode()) == MANIFEST,
        "changed follow-up workload",
    )
    if not verdict["accepted"]:
        require(
            len(data) == 1 and not first["samples"] and not first["profiles"], "credited rejected compiler"
        )
        return verdict
    require(len(data) == 2 and len({r["core"] for r in data}) == 2, "need two cores")
    require(data[0]["samples"] != data[1]["samples"], "copied measurements")
    if verdict["strategy"] == "memo":
        # Location of the cache flag in this pinned 17-slot executable.
        require(
            evidence.get("byte") == 3752819 + 32 * (SLOTS.index(verdict["target"]) - SLOTS.index("disp_lex")),
            "missing image comparison",
        )
        verdict["byte"] = evidence["byte"]
    base = reference or chain_trials.archive(chain_trials.WINDOWS)[0]
    verdict["results"] = []
    passed = set(FOLDERS)
    losses = set()
    for trial in data:
        require(evidence == trial["evidence"] and trial["files"] == first["files"], "different treatment")
        require(set(trial["profiles"]) == set(FOLDERS), "missing profile")
        require(set(trial["samples"]) == set(PROGRAMS) | set(FOLDERS), "missing timing")
        stats = {}
        for name, pairs in trial["samples"].items():
            require(len(pairs) == (study.PAIRS if name in FOLDERS else 5), "missing paired timing")
            for r, pair in enumerate(pairs):
                require(pair["order"] == order(trial["core"], r, name), "changed order")
                for kind in TOOLS:
                    sample = pair[kind]
                    require(sample["ns"] > 0, "invalid time")
                    if name in FOLDERS:
                        want = trial["profiles"][name]["parent"]["output"]
                        require(
                            len(want) == 2
                            and all(audit.valid_digest(h) for h in want)
                            and sample["output"] == want,
                            "different lint output",
                        )
                    else:
                        b = base["cases"][name]["builds"]["learned"]
                        require(
                            all(
                                sample[k] == b[k]
                                for k in ("program", "graph", "law", "elf", "state", "proof_state")
                            ),
                            "different program",
                        )
            if name in PROGRAMS:
                stats[name] = policies.assess([[r[k]["ns"] for k in TOOLS] for r in pairs])
                continue
            a, b = (trial["profiles"][name][k] for k in TOOLS)
            require(
                a["output"] == b["output"] and len(a["counters"]) == len(b["counters"]) == len(SLOTS) + 1,
                "different profile",
            )
            idx = SLOTS.index(verdict["target"]) + 1
            old, new = (r["counters"][idx] for r in (a, b))
            exercised = old[3] == new[3] == 0 and old[0] > 0 and new[0] > 0
            if verdict["strategy"] == "memo":
                exercised = exercised and new[0] < old[0] and b["counters"][0][3] > 0
            times = [[r[k]["ns"] for r in pairs] for k in TOOLS]
            win = study.compare({"old": times[0], "learned": times[1]}, "old")
            loss = study.compare({"old": times[1], "learned": times[0]}, "old")["win"]
            win["win"] = win["win"] and exercised
            if not win["win"]:
                passed.discard(name)
            if loss:
                losses.add(name)
            stats[name] = {**win, "loss": loss, "executions": [old[0], new[0]], "exercised": exercised}
        sweeps = [
            [sum(trial["samples"][key][i][mode]["ns"] for key in FOLDERS) for mode in TOOLS]
            for i in range(study.PAIRS)
        ]
        verdict["results"].append({"core": trial["core"], "timings": stats, "rounds": sweeps})
    verdict.update(won=sorted(passed), lost=sorted(losses), met=len(passed) >= 9 and not losses)
    return verdict


def main():
    p = argparse.ArgumentParser(description=__doc__)
    a = p.add_mutually_exclusive_group()
    a.add_argument("--start", type=Path, help="directory holding a freshly learned policy")
    a.add_argument("--measure", type=Path, help="new observation directory")
    a.add_argument("--pack", nargs="+", type=Path, help="one observation directory per core")
    a.add_argument("--archive", type=Path)
    p.add_argument("--state", type=Path)
    p.add_argument("--compiler", type=Path)
    p.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    p.add_argument("--out", type=Path)
    args = p.parse_args()
    if args.start or args.measure:
        if not args.state or (args.start and not args.compiler):
            p.error("provide --state and a compiler to start")
        if args.start:
            prepare(args.state.resolve(), args.start.resolve(), args.compiler.resolve(), args.cpu)
        else:
            measure(args.state.resolve(), args.measure.resolve(), args.cpu)
        print(decision(record(args.state)[0]))
        return
    data = (
        [read(d / "measurements.json") for d in args.pack]
        if args.pack
        else chain_trials.archive(args.archive or ARCHIVE)
    )
    print(json.dumps(check(data), indent=2))
    if args.pack:
        if not args.out:
            p.error("--pack requires --out")
        with args.out.open("xb") as f:
            f.write(replication.compress(data))
        require(chain_trials.archive(args.out) == data, "archive changed")


if __name__ == "__main__":
    main()
