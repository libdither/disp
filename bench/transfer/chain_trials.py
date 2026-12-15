#!/usr/bin/env python
"""Test whether learned equations compose on newly created programs."""

import argparse
import gzip
import json
import os
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from functools import partial
from importlib import import_module
from itertools import permutations
from pathlib import Path
from random import Random

import audit
import branches
import integrated
import pipeline_trials
import proof_trials
import replication
import study
from study import HERE, digest, read, require, save
from trees import encode

ARCHIVE = HERE / "results/chains.json.gz"
MANIFEST = "43f8c255830315543c469f96de991d919542675a2c470a40bf35c24d8383e71f"
BEFORE = (
    "8da249248c56056af03813959de0c89cdb511639f4b50fca1a95678e55fa65f3",
    "50c25ca01ac225deb786cecc9cb82a83d469ca870325b9d389b6bf37a22a2722",
)
AFTER = (
    "21ba0782a53073c8c98cef26bad19f0f6c5fb957fa08585182db54bb07dda7c4",
    "e903b89ef642a7bbcb330887336b1344e7f226e259ef2fe5c9838f3cf55754c4",
)
PILOT = "e71ab9f5d0a4238d16ea69d0af4b331eb1408df195833e6180a40e96bfe75c34"


HELPERS = (
    "5faadbd358167910d6182b02ce425344b9d150d29371352dc0ecd905caed7f5b",
    "e0b104375e9f2cccc69ea1d5512a7f9896cf74a9497e0c5faef1663c1c1307dc",
)
REPAIRED = HERE / "results/helpers.json.gz"
WINDOWS = HERE / "results/windows.json.gz"
SOURCES = {"chains": MANIFEST, "windows": "4cc8f2f48bd2127ff10e4a457580bdc7d44370db4ea3ba58199196ecb1edc15c"}


def subjects(suite="chains"):
    cases = study.load_suite(suite)
    sources = study.paths(suite, cases)
    require(audit.sha(json.dumps(sources, sort_keys=True).encode()) == SOURCES[suite], "different chains")
    return cases


def expect(record, identity):
    v = record["version"]
    require((v["inputs"], v["compiler"]) == identity, "unexpected compiler")
    frozen = audit.record("shared/distance", None)["freeze"]
    require(
        record == dict(frozen, version=dict(frozen["version"], **{k: v[k] for k in ("inputs", "compiler")})),
        "different ledger or inputs",
    )


def build(work, jobs, earlier=False, suite="chains"):
    cases = subjects(suite)
    directory = work / "extended"
    frozen = study.verify(directory)
    allowed = (BEFORE, AFTER) if earlier else (AFTER, HELPERS)
    identity = (frozen["version"]["inputs"], frozen["version"]["compiler"])
    require(identity in allowed, "wrong compiler")
    expect(frozen, identity)
    if earlier:
        with ThreadPoolExecutor(max_workers=jobs) as pool:
            list(pool.map(lambda c: study.compile_one(directory, suite, c, "learned", frozen), cases))
        save(directory / suite / "inputs.json", study.paths(suite, cases))
    else:
        study.build(directory, suite, cases, jobs)
        prior = study.verify(work)
        with ThreadPoolExecutor(max_workers=jobs) as pool:
            list(pool.map(partial(integrated.prior, work, directory, prior, suite), cases))
        study.verify(work)
    study.verify(directory)
    subjects(suite)


def run_case(paths, case, row, cpu):
    images = {}
    aliases = {}
    for mode, b in row["builds"].items():
        require("error" not in b, "incomplete compilation")
        require(digest(paths[mode] / "run") == b["elf"], "changed image")
        aliases[mode] = images.setdefault(b["elf"], mode)
    names = list(images.values())
    for args, answer in case.checks:
        data, expected = b"".join(map(encode, args)), encode(answer)
        for mode in names:
            for native in (False, True):
                study.execute(paths[mode] / "run", data, expected, native)

    # Rotate each executable through every position before reshuffling.
    rng = Random(f"{study.SEED}/chains/{cpu}/{case.name}")
    samples = {}
    for size, args, answer in case.workloads:
        data, expected = b"".join(map(encode, args)), encode(answer)
        sample = {
            "input_bytes": len(data),
            "input_hash": audit.sha(data),
            "output_bytes": len(expected),
            "output_hash": audit.sha(expected),
        }
        for metric in ("ticks", "wall_ns"):
            times = {k: [] for k in names}
            order = []
            for index in range(study.PAIRS):
                start = index % len(names)
                if not start:
                    rng.shuffle(names)
                order.append(names[start:] + names[:start])
                for k in order[-1]:
                    times[k].append(study.execute(paths[k] / "run", data, expected, metric == "ticks"))
            runs = {k: times[v] for k, v in aliases.items()}
            comparisons = {k: study.compare(runs, k) for k in aliases if k != "learned"}
            sample[metric] = {"raw": times, "order": order, "comparison": comparisons}
        samples[str(size)] = sample
    row.update(
        aliases=aliases,
        samples=samples,
        binaries=len(images),
        checks=len(case.checks),
        large=str(case.workloads[-1][0]),
    )


def measure(work, earlier, cpu, suite="chains", partial_run=None):
    cases = subjects(suite)
    sources = study.paths(suite, cases)
    os.sched_setaffinity(0, {cpu})
    directory = work / "extended"
    folder = directory / suite
    require(read(folder / "inputs.json") == sources, "changed inputs")
    frozen = study.verify(directory)
    expect(frozen, HELPERS if partial_run else AFTER)
    controls = {"earlier": (earlier, BEFORE)}
    if partial_run:
        controls["partial"] = partial_run, AFTER
    previous = {}
    modes = dict(study.MODES, prior=1)
    for label, (root, version) in controls.items():
        require(read(root / "extended" / suite / "inputs.json") == sources, "changed reference inputs")
        require(digest(root / "extended/disp") == version[1], "wrong reference compiler")
        previous[label] = read(root / "extended/freeze.json")
        expect(previous[label], version)
        modes[label] = 1
    model = next(
        line.split(":", 1)[1].strip()
        for line in Path("/proc/cpuinfo").read_text().splitlines()
        if line.startswith("model name")
    )
    report = {
        "suite": suite,
        "freeze": frozen,
        **previous,
        "limits": modes,
        "sources": sources,
        "pairs": study.PAIRS,
        "seed": study.SEED,
        "timeout_ms": study.LIMIT_MS,
        "affinity": cpu,
        "cpu": model,
        "cases": {},
    }
    for case in cases:
        paths = {m: folder / case.name / m for m in modes}
        for label, (root, _) in controls.items():
            paths[label] = root / "extended" / suite / case.name / "learned"
        builds = {m: read(paths[m] / "build.json") for m in modes}
        row = {"builds": builds, "group": case.group, "description": case.description}
        try:
            run_case(paths, case, row, cpu)
        except (OSError, ValueError, RuntimeError) as error:
            row["error"] = str(error).replace(str(work), "WORK")
        report["cases"][case.name] = row
        print(
            case.name,
            builds["learned"].get("law"),
            row.get("error")
            or [audit.comparison(row, ref, "ticks")["ratio"] for ref in ("plain", "four", "earlier", "full")],
            flush=True,
        )
    require(study.verify(directory) == frozen, "changed during measurement")
    subjects(suite)
    save(folder / f"cpu-{cpu}.json", report)


def archive(path=ARCHIVE):
    with gzip.open(path, "rt") as stream:
        return json.load(stream)


def depth(case):
    return 3 if case.group == "three" else 2


def complete(case, builds, active):
    if case.group == "boundary" or any("error" in b for b in builds.values()):
        return False
    a, b, c, full = (builds[k] for k in ("earlier", "learned", "four", "full"))
    n = depth(case)
    path = b["law"].split(",")
    return (
        len(path) == n
        and len(set(path)) >= 2
        and set(path) <= active
        and b["attempts"] == b["sites"] == b["valid"] == n
        and c["attempts"] >= 4 > n
        and b["refused"] == b["builtin"] == 0
        and int(b["proof_ops"]) > 0
        and b["rank"].split(",") == ["1"] * n
        and b["proof_method"].split(",") == ["full"] * n
        and a["law"] == path[0]
        and a["attempts"] == a["sites"] == a["valid"] == 1
        and a["feature"] == b["feature"].split(",")[0]
        and a["elf"] != b["elf"] == full["elf"]
    )


def predict(key, labels):
    """Reconstruct the selector solely from approved training rows and a logged target profile."""
    if key == "direct":
        return labels[key], []
    require(len(key) == 9 and key[0] == "c" and set(key[1:]) <= {"0", "1"}, "bad consumer profile")
    remaining = [p for p in labels if p.startswith("c")]
    decisions = []
    while len({labels[p] for p in remaining}) > 1:
        # Each conflicting pair counts once in each direction. Use the first maximum.
        def score(i, rows=remaining):
            return sum(a[i] != b[i] and labels[a] != labels[b] for a in rows for b in rows)

        best = max(range(1, len(key)), key=score)
        require(score(best) > 0, "conflicting training rows")
        decisions.append(best)
        remaining = [p for p in remaining if p[best] == key[best]]
    return labels[remaining[0]], decisions


def decisions(report):
    history = report["freeze"]
    labels = {
        r["feature"]: r["law"]
        for r in history["examples"]
        if r["phase"] == "train" and history["active"].get(r["feature"]) == r["law"]
    }
    result = {}
    for name, case in report["cases"].items():
        if "error" in case:
            continue
        new, full = (case["builds"][k] for k in ("learned", "full"))
        steps = []
        for key, law, rank in zip(*(new[k].split(",") for k in ("feature", "law", "rank")), strict=True):
            proposal, questions = predict(key, labels)
            require((law, rank) in [(proposal, "1"), ("-", "0")], "different first proposal")
            steps.append(
                {
                    "feature": key,
                    "questions": questions,
                    "known": key in labels,
                    "proposal": proposal,
                    "used": law != "-",
                }
            )
        require(len(steps) == new["attempts"], "different number of proposals")
        same = all(new[k] == full[k] for k in ("graph", "feature", "law"))
        result[name] = {
            "steps": steps,
            "ops": int(new["proof_ops"]),
            "positions": list(map(int, full["rank"].split(","))) if same else None,
        }
    return result


def sequences(report, eligible):
    # If the complete grammar yielded exactly one valid worker at each step,
    # any different first choice with one trial cannot reach the next step.
    paths = []
    exact = 0
    accepted = report["freeze"]["active"]
    for name in eligible:
        builds = report["cases"][name]["builds"]
        full, b = builds["full"], builds["learned"]
        n = b["sites"]
        constituents = b["feature"].split(",")
        width = sum(192 if f == "direct" else 216 for f in constituents)
        if (
            full["valid"] == full["sites"] == n
            and full["attempts"] == width
            and full["law"] == b["law"]
            and full["feature"] == b["feature"]
        ):
            laws = tuple(b["law"].split(","))
            paths.append((tuple(constituents), laws))
            # A missed key falls back to the first proposal in fresh search.
            exact += all(
                accepted[k] == law if k in accepted else rank == "1"
                for k, law, rank in zip(constituents, laws, full["rank"].split(","), strict=True)
            )
    if not paths:
        return {}
    profiles = {
        r["feature"]: r["law"]
        for r in report["freeze"]["examples"]
        if r["phase"] == "train"
        and r["feature"].startswith("c")
        and report["freeze"]["active"].get(r["feature"]) == r["law"]
    }
    require(len(profiles) == 3, "expected three validated consumers")

    def near(order, key):
        if key == "direct":
            return report["freeze"]["active"]["direct"]
        return profiles[min(order, key=lambda p: audit.distance(p, key))]

    nearest = [
        sum(tuple(near(o, f) for f in keys) == laws for keys, laws in paths)
        for o in permutations(sorted(profiles))
    ]
    fixed = Counter(laws for _, laws in paths)
    best = max(sum(n for prefix, n in fixed.items() if order[: len(prefix)] == prefix) for order in fixed)
    # Replay all fixed orderings of the three validated consumer rules. For
    # a direct call the separate associativity rule is always available.
    orders = list(permutations(sorted(set(profiles.values()))))
    inventory = [
        max(sum(set(laws) <= {accepted["direct"], *order[:budget]} for _, laws in paths) for order in orders)
        for budget in range(1, len(profiles) + 1)
    ]
    return {
        "unique": len(paths),
        "exact": exact,
        "unseen": sum(any(f not in accepted for f in keys) for keys, _ in paths),
        "best_fixed": best,
        "inventory": inventory,
        "nearest": nearest,
        "laws": {",".join(k): n for k, n in fixed.items()},
    }


def check_rotation(row, name, core):
    rng = Random(f"{study.SEED}/chains/{core}/{name}")
    names = [k for k in (*study.MODES, "prior", "earlier", "partial") if row["aliases"].get(k) == k]
    for size in sorted(row["samples"], key=int):
        for metric in ("ticks", "wall_ns"):
            orders = row["samples"][size][metric]["order"]
            require(len(orders) == study.PAIRS, "missing execution order")
            for i, order in enumerate(orders):
                offset = i % len(names)
                if offset == 0:
                    rng.shuffle(names)
                require(order == names[offset:] + names[:offset], "wrong execution order")


def check(data):
    a, b = data
    suite = a["suite"]
    require(suite in SOURCES, "unknown suite")
    matrix = import_module(suite + ".cases")
    expanded = "partial" in a
    require(expanded or suite == "chains", "wrong compiler for new suite")
    require(a["affinity"] != b["affinity"] and a["cpu"] == b["cpu"], "expected different cores of one CPU")
    past = proof_trials.previous() | pipeline_trials.PILOTS | {PILOT}
    for src in (proof_trials.archive()["native"], branches.archive()[1], pipeline_trials.archive()[1]):
        past.update(r["builds"]["plain"].get("program") for r in src["cases"].values())
    if suite == "windows":
        past.update(row["builds"]["plain"]["program"] for row in archive()[0]["cases"].values())
    cases = subjects(suite)
    for report in data:
        require(report["suite"] == suite, "wrong study")
        require(("partial" in report) == ("partial" in report["limits"]) == expanded, "missing compiler")
        if expanded:
            expect(report["partial"], AFTER)
        audit.audit(report)
        expect(report["freeze"], HELPERS if expanded else AFTER)
        expect(report["earlier"], BEFORE)
        for name, row in report["cases"].items():
            builds = row["builds"]
            require(builds == a["cases"][name]["builds"], "different binaries across cores")
            for build in builds.values():
                if "error" not in build:
                    require(build["program"] not in past, "reused program")
                    require(build["proof_state"] == "-" and int(build["restored"]) == 0, "guided proof")
            if "samples" not in row:
                continue
            check_rotation(row, name, report["affinity"])
    done = [name for name, r in a["cases"].items() if "samples" in r and "samples" in b["cases"][name]]
    require(
        all(a["cases"][name]["samples"] != b["cases"][name]["samples"] for name in done), "reused timings"
    )
    labels = a["freeze"]["active"]
    active = {v for k, v in labels.items() if k == "direct" or k.startswith("c")}
    eligible = [c.name for c in cases if c.name in done and complete(c, a["cases"][c.name]["builds"], active)]

    def both(metric):
        scores = {
            ref: sorted(set.intersection(*(set(audit.score(r, ref, metric)[0]) for r in data)))
            for ref in a["limits"]
            if ref != "learned"
        }
        scores["joint"] = sorted(set(eligible) & set(scores["four"]) & set(scores["earlier"]))
        return scores

    native = both("ticks")
    processes = both("wall_ns")
    criteria = {
        "all complete": len(done) == len(cases),
        "no reversal": not any(audit.losses(r, ref) for r in data for ref in ("plain", "four")),
        "no full chain at boundaries": all(
            c.name in done
            and a["cases"][c.name]["builds"]["learned"]["elf"]
            == a["cases"][c.name]["builds"]["earlier"]["elf"]
            for c in cases
            if c.group == "boundary"
        ),
    }
    for group in matrix.GROUPS[:-1]:
        criteria["two in " + group] = sum(c.name in native["joint"] for c in cases if c.group == group) >= 2
    for family, names in matrix.TASKS.items():
        criteria["two in " + family] = sum(name in native["joint"] for name, _ in names) >= 2
    if suite == "windows":
        whole = set(processes["joint"])
        criteria["three whole-process wins"] = len(whole) >= 3
        criteria["whole-process wins in two families"] = (
            sum(any(name in whole for name, _ in names) for names in matrix.TASKS.values()) >= 2
        )
    return {
        "complete": eligible,
        "sequences": sequences(a, eligible),
        "decisions": decisions(a),
        "ticks": native,
        "wall_ns": processes,
        "criteria": criteria,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group()
    for name in ("prepare", "build", "measure", "archive"):
        group.add_argument("--" + name, type=Path)
    group.add_argument("--pack", nargs=2, type=Path)
    parser.add_argument("--suite", choices=SOURCES, default="chains")
    parser.add_argument("--partial", type=Path)
    parser.add_argument("--compiler", type=Path)
    parser.add_argument("--earlier", type=Path)
    parser.add_argument("--first-only", action="store_true")
    parser.add_argument("--jobs", type=int, default=1)
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    parser.add_argument("--save", type=Path)
    args = parser.parse_args()
    if (
        bool(args.prepare) != bool(args.compiler)
        or bool(args.measure) != bool(args.earlier)
        or bool(args.pack) != bool(args.save)
    ):
        parser.error("use --prepare with --compiler, --measure with --earlier, --pack with --save")
    if args.prepare:
        proof_trials.prepare(
            args.prepare.resolve(), args.compiler.resolve(), args.suite, subjects(args.suite)
        )
    elif args.build:
        build(args.build.resolve(), args.jobs, args.first_only, args.suite)
    elif args.measure:
        measure(
            args.measure.resolve(),
            args.earlier.resolve(),
            args.cpu,
            args.suite,
            args.partial.resolve() if args.partial else None,
        )
    else:
        data = [read(p) for p in args.pack] if args.pack else archive(args.archive or ARCHIVE)
        result = check(data)
        print(json.dumps(result, indent=2))
        if args.save:
            with args.save.open("xb") as output:
                output.write(replication.compress(data))
            require(archive(args.save) == data, "archive changed")


if __name__ == "__main__":
    main()
