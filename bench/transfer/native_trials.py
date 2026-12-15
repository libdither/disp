#!/usr/bin/env python
"""How far does a compiler's choice of new native entries transfer?

Freeze selection after two generations or the first retention. No benchmark
data flows back. Each timing round is a fresh process and a private directory.
For every verified result, compare all program bytes or code and constants.
Keep all failures, changed programs and duplicate targets in the denominator.

A process win requires four faster rounds of five with at least three savings
of 5%, on both cores against BOTH the experimental parent and the ordinary
packed compiler. For equation-guided program builds require 8/12 covering
three producer families and at least two three-step programs. For the next
two unused hashes per stratum from the library sample, require a majority
across three areas including a recursive function. Learning the emitter
policy is held fixed in that comparison. Also test each layer separately.
"""

import argparse
import base64
import json
import os
import struct
from pathlib import Path
from random import Random
from tempfile import TemporaryDirectory

import activation
import audit
import chain_trials
import frozen
import policies
import replication
import robustness
import sample
import study
import witness
from study import digest, fields, require
from trees import encode

MANIFEST = "480afb3daf8b25e68c55a17997345ded4402eb4a2fa249ad74720be7f5f131a0"
BUILDS = ("release", "parent", "child")
SEARCH = (*BUILDS, "exhaustive", "child_full")
ORDER = "programs", "library"
FULL = "*BOIEAL/RXM"


def cohort(root=study.ROOT):
    manifest = sample.subjects(2, root=root)
    require(audit.sha(json.dumps(manifest, sort_keys=True).encode()) == MANIFEST, "changed library selection")
    require(
        not (manifest["targets"].keys() & sample.selection(root=root)["targets"].keys()),
        "repeated policy sample",
    )
    return manifest["targets"]


def schedule(specs, core, methods):
    rng = Random(study.SEED + 419 + core)
    ranks = {spec: rng.sample(methods, len(methods)) for spec in sorted(specs)}
    for index in range(5):
        for spec in rng.sample(sorted(specs), len(specs)):
            order = ranks[spec]
            pos = index % len(order)
            yield spec, index, order[pos:] + order[:pos]


def compile_program(binary, case, directory, ledger, profile):
    for key, content in ledger.items():
        (directory / key).write_bytes(content)
    spec = witness.spec(case.name)
    run = directory / "run"
    cmd = ["opt"] if profile is None else ["view-profile", profile]
    stdout, stderr, elapsed = study.invoke(
        [
            binary,
            *cmd,
            "--recursive",
            "--derive",
            "--fuel=1",
            f"--target={spec}",
            f"--state-dir={directory}",
            f"--out={run}",
        ],
        300,
    )
    require(not stderr, "unexpected compiler message")
    require(all((directory / k).read_bytes() == v for k, v in ledger.items()), "changed learned equations")
    row = fields(stdout.decode())
    args, expected = case.checks[0]
    study.execute(run, b"".join(map(encode, args)), encode(expected), False)
    return dict(row, elf=digest(run), process_ns=elapsed)


def observe(view, n):
    rows = list(struct.iter_unpack("<QQQQ", view.read_bytes()))
    require(len(rows) == 18 + n and all(r[3] == 0 for r in rows[1:]), "missing profile or native trap")
    return rows[-n:]


def collect(parent, state, release, record, policy, windows, out, core):
    final = activation.check(record)[-1]
    active = activation.current(parent, state, record["trials"])
    require(
        final["active"] and digest(release) == chain_trials.HELPERS[1] == policy["compiler"], "wrong binaries"
    )
    binaries = dict(zip(SEARCH, [release, parent, active, release, active], strict=True))
    recipe = policies.check(policy)["policy"]["selected"]
    ledger = audit.ledger(windows["freeze"])
    os.sched_setaffinity(0, {core})
    out.mkdir(parents=True)
    data = {
        "cpu": core,
        "child": final["compiler"],
        "inputs": MANIFEST,
        "policy": policy["objects"]["active"],
        "artifacts": {},
        "programs": {},
        "library": {},
    }
    work = [({c.name: c for c in chain_trials.subjects("windows")}, BUILDS), (cohort(), SEARCH)]
    for suite, (subjects, methods) in zip(ORDER, work, strict=True):
        for spec, i, order in schedule(subjects, core, methods):
            results = data[suite].setdefault(spec, [])
            if results and any("error" in results[-1][k] for k in methods):
                continue
            row = {"order": order}
            profile = not i
            for key in order + (["observer"] if profile else []):
                name = key if key != "observer" else "child"
                with TemporaryDirectory(dir=out) as tmp:
                    folder = Path(tmp)
                    dest = folder / "profile" if key == "observer" else None
                    if suite == "programs":
                        r = compile_program(binaries[name], subjects[spec], folder, ledger, dest)
                    else:
                        learned = name in BUILDS
                        if learned:
                            sample.setup(folder, policy)
                        r = sample.command(
                            binaries[name], spec, folder, recipe if learned else FULL, data["artifacts"], dest
                        )
                    if dest and "error" not in r:
                        r["counters"] = observe(dest, len(final["active"]))
                    row[key] = r
            results.append(row)
            print(
                i + 1,
                spec,
                *[
                    round(row[k]["process_ns"] / 1e9, 2) if "error" not in row[k] else "failed"
                    for k in methods
                ],
                flush=True,
            )
            study.save(out / "results.json", data)
    require(
        active == activation.current(parent, state, record["trials"])
        and digest(release) == policy["compiler"],
        "changed compiler",
    )


def output(r, artifacts, used, recipe):
    require(r["policy"] == recipe and 0 < r["search_ns"] <= r["process_ns"], "incorrect recipe or time")
    require(audit.sha(b"view:" + r["view"].encode()) == r["id"], "bad view id")
    graph, arity, label, body, table = r["view"].splitlines()
    require(audit.valid_digest(graph) and 1 <= int(arity) <= 6 and len(label) == 2, "wrong graph")
    for k, target in (("body", body), ("constants", table)):
        used.add(target)
        require(
            audit.sha(k.encode() + b":" + base64.b64decode(artifacts[target], validate=True)) == target,
            "changed native code or constants",
        )
    return graph, (arity, body, table)


def check_program(r, expected):
    for k, v in expected.items():
        if not k.endswith("_ns"):
            require(str(r[k]) == str(v), "different program, proof path or executable")
    require(
        0 < int(r["emit_ns"])
        and 0 < int(r["search_ns"])
        and int(r["emit_ns"]) + int(r["search_ns"]) <= r["process_ns"],
        "invalid build timer",
    )
    return r["program"], r["elf"]


def assess(run, trial, policy, windows, groups):
    require(
        run["child"] == trial["compiler"]
        and run["inputs"] == MANIFEST
        and run["policy"] == policy["objects"]["active"],
        "different selection",
    )
    recipe = policy["objects"]["policy"].splitlines()[1]
    history = set(policy["objects"]["history"].splitlines())
    history.update(row["program"] for row in windows["freeze"]["examples"])
    used = set()
    records = {"cpu": run["cpu"]}
    for suite, methods in zip(ORDER, (BUILDS, SEARCH), strict=True):
        cases = run[suite]
        require(cases.keys() == groups[suite].keys(), "missing selection")
        plan = {(s, i): order for s, i, order in schedule(cases, run["cpu"], methods)}
        result = records[suite] = {}
        for spec in sorted(cases):
            rows = cases[spec]
            require(1 <= len(rows) <= 5, "missing trial")
            inputs, outputs, errors = set(), set(), []
            for i, row in enumerate(rows):
                observer = [] if i else ["observer"]
                require(
                    row["order"] == plan[spec, i] and set(row) == {"order", *methods, *observer},
                    "changed order",
                )
                for name in [*methods, *observer]:
                    r = row[name]
                    require(r["process_ns"] > 0, "invalid duration")
                    if "error" in r:
                        require(
                            suite == "library" and r["error"] and i == len(rows) - 1, "unexpected failure"
                        )
                        errors.append(name)
                        continue
                    if suite == "library":
                        method = recipe if name in (*BUILDS, "observer") else FULL
                        graph, code = output(r, run["artifacts"], used, method)
                    else:
                        graph, code = check_program(r, windows["cases"][spec]["builds"]["learned"])
                    inputs.add(graph)
                    outputs.add(code)
            require(len(inputs) <= 1, "different program per method")
            if errors:
                result[spec] = {"miss": "unavailable", "errors": errors}
                continue
            require(len(rows) == 5, "incomplete run")
            graph = inputs.pop()
            seen = graph in history
            history.add(graph)
            profile = rows[0]["observer"]["counters"]
            require(
                len(profile) == len(trial["active"])
                and all(len(r) == 4 and min(r) >= 0 and r[-1] == 0 for r in profile),
                "invalid counters",
            )
            if seen or len(outputs) != 1 or not all(row[0] for row in profile):
                reason = "duplicate" if seen else "different" if len(outputs) != 1 else "unused"
                result[spec] = {"miss": reason}
                continue
            comparisons = {"released": ("release", "child"), "parent": ("parent", "child")}
            if suite == "library":
                comparisons.update(
                    policy=("exhaustive", "release"),
                    both=("exhaustive", "child"),
                    native=("exhaustive", "child_full"),
                    combined=("child_full", "child"),
                )
            report = {}
            for name, (a, b) in comparisons.items():
                pairs = [(row[a]["process_ns"], row[b]["process_ns"]) for row in rows]
                report[name] = policies.assess(pairs) | {
                    "loss_ns": policies.assess([(y, x) for x, y in pairs])["saving_ns"],
                    "net_ns": sum(x - y for x, y in pairs),
                }
            result[spec] = {
                "graph": graph,
                "code": outputs.pop(),
                "comparisons": report,
                "calls": [r[0] for r in profile],
            }
    require(used == set(run["artifacts"]), "unused native outputs")
    return records


def summarize(a, b, groups, suite):
    left, right = a[suite], b[suite]
    eligible, missed = [], {}
    for spec in groups:
        if "miss" in left[spec] or "miss" in right[spec]:
            missed[spec] = [r[spec].get("miss", "-") for r in (left, right)]
        else:
            require(all(left[spec][k] == right[spec][k] for k in ("code", "graph")), "conflicting targets")
            eligible.append(spec)

    def passing(name, field="saving_ns"):
        return sorted(
            spec for spec in eligible if all(r[spec]["comparisons"][name][field] for r in (left, right))
        )

    won = sorted(set(passing("released")) & set(passing("parent")))
    areas = len({groups[s]["area"] for s in won})
    key = "three" if suite == "programs" else "recursive"
    count = sum(groups[s][key] for s in won)
    enough = (
        len(won) >= 8 and count >= 2 if suite == "programs" else 2 * len(won) > len(groups) and count >= 1
    )
    names = next(iter(left[s]["comparisons"] for s in eligible), ())
    comparisons = {
        name: {
            "won": passing(name),
            "lost": passing(name, "loss_ns"),
            "net_ns": [sum(r[s]["comparisons"][name]["net_ns"] for s in eligible) for r in (left, right)],
        }
        for name in names
    }
    return {
        "matched": eligible,
        "missed": missed,
        "won": won,
        "areas": areas,
        key: count,
        "met": areas >= 3 and enough,
        "comparisons": comparisons,
    }


def check(data, policy, windows):
    policies.check(policy)
    trials = activation.check(data["selection"])
    summary = {"trials": trials, "cost_ns": sum(t["cost_ns"] for t in trials)}
    if not trials[-1]["active"]:
        require(not data["runs"], "no transfer without activation")
        return summary
    subjects = {
        c.name: {"area": robustness.FAMILY[c.name], "three": c.group == "three"}
        for c in chain_trials.subjects("windows")
    }
    with frozen.library("helpers") as root:
        groups = {"programs": subjects, "library": cohort(root)}
    require(
        len(data["runs"]) == 2
        and data["runs"][0]["cpu"] != data["runs"][1]["cpu"]
        and all(data["runs"][0][s] != data["runs"][1][s] for s in ORDER),
        "need two runs",
    )
    a, b = [assess(run, trials[-1], policy, windows, groups) for run in data["runs"]]
    return dict(summary, runs=[a, b], **{s: summarize(a, b, groups[s], s) for s in ORDER})


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--selection", type=Path)
    p.add_argument("--parent", type=Path)
    p.add_argument("--state", type=Path)
    p.add_argument("--compiler", type=Path)
    p.add_argument("--policy", type=Path, default=policies.ARCHIVE)
    p.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    p.add_argument("--measure", type=Path)
    p.add_argument("--pack", nargs="*", type=Path)
    p.add_argument("--out", type=Path)
    args = p.parse_args()
    policy = chain_trials.archive(args.policy)
    windows = chain_trials.archive(chain_trials.WINDOWS)[0]
    if args.measure:
        record = study.read(args.selection)
        if activation.check(record)[-1]["active"]:
            collect(
                args.parent.resolve(),
                args.state.resolve(),
                args.compiler.resolve(),
                record,
                policy,
                windows,
                args.measure.resolve(),
                args.cpu,
            )
        else:
            print("Retained original compiler")
        return
    if args.pack is not None:
        record = study.read(args.selection)
        runs = (
            [study.read(d / "results.json") for d in args.pack]
            if activation.check(record)[-1]["active"]
            else []
        )
        data = {"selection": record, "runs": runs}
    else:
        data = chain_trials.archive(activation.ARCHIVE)
    result = check(data, policy, windows)
    print("Active", result["trials"][-1]["active"], "trial cost", result["cost_ns"] / 1e9)
    for suite in ORDER:
        if suite in result:
            r = result[suite]
            print(suite, len(r["matched"]), "matched,", len(r["won"]), "won,", r["areas"], "groups", r["met"])
            print("Excluded", r["missed"])
            for label, row in r["comparisons"].items():
                print(label, len(row["won"]), "wins", len(row["lost"]), "losses", row["net_ns"])
    if args.pack is not None:
        with args.out.open("xb") as out:
            out.write(replication.compress(data))
        require(chain_trials.archive(args.out) == data, "different packed evidence")


if __name__ == "__main__":
    main()
