#!/usr/bin/env python
"""Check the recorded split, state, workloads, executable identities and every paired statistic."""

import argparse
import gzip
import hashlib
import json
from collections import Counter
from itertools import permutations
from pathlib import Path
from statistics import median

import extend
import fixed
import frozen as measured_sources
import growth
import inventory
import retention
import study
from study import HERE, digest, read, require
from trees import encode

RESULTS = HERE / "results"
BATCHES = (
    "first/holdout",
    "first/confirmation",
    "first/extension",
    "first/frontend",
    "final/extension",
    "final/frontend",
    "final/followup",
    "final/pairs",
    "final/distance",
    "ordered/distance",
    "ordered/challenge",
    "shared/distance",
    "shared/sharing",
    "shared/corpus",
)
CONTROLS = (
    "final/retention",
    "final/fixed",
    "final/inventory",
    "final/reversed",
    "shared/retention",
    "shared/growth",
    "shared/reversed",
)


def sha(data):
    return hashlib.sha256(data).hexdigest()


def valid_digest(value):
    return isinstance(value, str) and len(value) == 64 and all(c in "0123456789abcdef" for c in value)


def receipts(rows):
    fields = ["phase", "program", "feature", "law", "before", "after"]
    return "".join(" ".join(r[k] for k in fields) + "\n" for r in reversed(rows)).encode()


def ledger(frozen):
    """Recover content-addressed objects from the full measurements, including the old generation."""
    objects = {}
    rows = frozen["examples"]
    phases = ["train"] * 3 + ["validate"] * 3
    if "parent" in frozen:
        phases.extend(["train", "validate"])
    require([r["phase"] for r in rows] == phases, "different split")
    require(len({r["program"] for r in rows}) == len(rows), "duplicate training identity")
    require(
        sum(int(row["prepare_ns"]) + int(row["search_ns"]) for row in rows) <= frozen["train_ns"],
        "invalid training cost",
    )
    for index, row in enumerate(rows):
        require(valid_digest(row["program"]), "invalid training identity")
        require(0 < int(row["before"]) and int(row["after"]) >= 0, "invalid measurement")
        require((row["law"] == "-") == (int(row["after"]) == 0), "missing winning measurement")
        require(row["law"] == "-" or int(row["valid"]) > 0, "unproved training rule")
        require(
            min(int(row[k]) for k in ("prepare_ns", "proof_ns", "refused", "valid")) >= 0,
            "negative training field",
        )
        require(
            int(row["valid"]) + int(row["refused"]) <= int(row["attempts"]),
            "inconsistent trials",
        )
        require(int(row["proof_ns"]) <= int(row["search_ns"]), "incorrect training timer")
        require(
            row["phase"] != "validate" or int(row["attempts"]) <= 1,
            "validation searched",
        )
        if index + 1 not in (6, len(rows)):
            continue
        data = receipts(rows[: index + 1])
        pointer = sha(b"derived-equations-v1:" + data)
        if index + 1 < len(rows):
            require(frozen["parent"] == pointer, "wrong previous receipt")
        objects[pointer] = data
    active = frozen["active"]["equations"]
    require(
        active == pointer and len(rows) == int(frozen["active"]["examples"]),
        "invalid equation history",
    )
    # Recompute the promotion gate using only measurements on independent graphs.
    winners = [r for r in rows if r["law"] != "-" and int(r["before"]) * 5 >= int(r["after"]) * 6 > 0]
    confirmed = {r["law"] for r in winners if r["phase"] == "validate"}
    expected = {r["feature"]: r["law"] for r in winners if r["phase"] == "train" and r["law"] in confirmed}
    require(
        frozen["active"] == dict(expected, examples=str(len(rows)), equations=active),
        "wrong active rules",
    )
    objects["equations"] = active.encode()
    require(
        {name: sha(data) for name, data in objects.items()} == frozen["objects"],
        "state digest mismatch",
    )
    return objects


def verify_trials(builds, frozen, limits, *, states=None):
    for mode, b in builds.items():
        if "error" in b:
            continue
        state = states.get(mode, "-") if states is not None else {
            "learned": frozen["active"]["equations"],
            "earlier": frozen["active"]["equations"],
            "partial": frozen["active"]["equations"],
            "prior": frozen.get("parent"),
        }.get(mode, "-")
        require(state == b["state"], "incorrect history")
        require(all(valid_digest(b[k]) for k in ("graph", "program")), "invalid program identity")
        if "elf" in b:
            require(valid_digest(b["elf"]), "invalid executable digest")
        require(
            min(b[k] for k in ("valid", "refused", "proof_ns", "prepare_ns", "emit_ns")) >= 0,
            "negative build field",
        )
        require(
            b["valid"] + b["refused"] <= b["attempts"] <= limits[mode] * b["sites"],
            "wrong budget",
        )
        require(b["proof_ns"] <= b["search_ns"], "inconsistent timers")
        require(
            b["search_ns"] + b["prepare_ns"] + b["emit_ns"] <= b["elapsed_ns"],
            "invalid duration",
        )
        ranks = list(map(int, b["rank"].split(","))) if b["sites"] else []
        require(
            len(ranks) == b["sites"] and all(0 <= i <= limits[mode] for i in ranks),
            "incorrect rank",
        )
        if not ranks:
            require(b["law"] == b["feature"] == b["rank"] == "-", "candidate without a site")
        else:
            laws = b["law"].split(",")
            require(len(laws) == len(b["feature"].split(",")) == len(ranks), "different site counts")
            require(
                all((law == "-") == (rank == 0) for law, rank in zip(laws, ranks, strict=True)), "missing law"
            )
        require(sum(ranks) <= b["attempts"], "rank exceeds attempts")
        require((b["graph"] != b["program"]) == any(ranks), "unearned change")
        require(sum(i != 0 for i in ranks) <= b["valid"], "installed an unproved candidate")
    if "plain" in builds and "error" not in builds["plain"]:
        require(builds["plain"]["graph"] == builds["plain"]["program"], "changed baseline")


def verify_case(row, case, report, *, states=None):
    modes = report["limits"]
    require(set(row["builds"]) == set(modes), "missing control")
    require(
        row["group"] == case.group and row["description"] == case.description,
        "changed case",
    )
    verify_trials(row["builds"], report["freeze"], modes, states=states)
    built = [b for b in row["builds"].values() if "error" not in b]
    require(len({b["program"] for b in built}) <= 1, "different input programs")
    if "error" in row:
        require(
            "samples" not in row and "aliases" not in row,
            "failure with reported timings",
        )
        if "alias_of" not in row:
            require(
                any("error" in build for build in row["builds"].values()) or row["error"],
                "missing failure reason",
            )
        return
    require(row["checks"] == len(case.checks), "missing checks")
    require(row["large"] == str(case.workloads[-1][0]), "primary workload changed")
    require(set(row["samples"]) == {str(x[0]) for x in case.workloads}, "workload omitted")
    require(len(built) == len(modes), "timed a failed build")
    if report["suite"] in ("chains", "windows"):
        # A success can expose a new site. Compare total attempts with the four-attempt control.
        search = row["builds"]
        require(search["learned"]["attempts"] <= search["four"]["attempts"], "different chain budgets")
    else:
        require(
            row["builds"]["cold"]["sites"] == row["builds"]["learned"]["sites"],
            "different budgets",
        )
    aliases = row["aliases"]
    require(set(aliases) == set(modes), "missing alias")
    require(all(aliases.get(m) == m for m in aliases.values()), "invalid canonical executable")
    require(row["binaries"] == len(set(aliases.values())), "wrong number of artifacts")
    for a in modes:
        for b in modes:
            left, right = row["builds"][a], row["builds"][b]
            require(
                (left["graph"] == right["graph"])
                == (left["elf"] == right["elf"])
                == (aliases[a] == aliases[b]),
                "aliasing or emission mismatch",
            )
    for label, args, answer in case.workloads:
        sample = row["samples"][str(label)]
        for name, data in (
            ("input", b"".join(map(encode, args))),
            ("output", encode(answer)),
        ):
            require(
                len(data) == sample[f"{name}_bytes"] and sha(data) == sample[f"{name}_hash"],
                "changed oracle",
            )
        for metric in ("ticks", "wall_ns"):
            block = sample[metric]
            require(set(block["raw"]) == set(aliases.values()), "missing samples")
            require(
                set(block["comparison"]) == set(modes) - {"learned"},
                "missing comparison",
            )
            for values in block["raw"].values():
                require(
                    len(values) == report["pairs"] and min(values) > 0,
                    "invalid timing samples",
                )
            all_samples = {mode: block["raw"][aliases[mode]] for mode in modes}
            for m, comparison in block["comparison"].items():
                require(
                    study.compare(all_samples, m) == comparison,
                    "inconsistent paired statistic",
                )


def audit(report):
    suite = report["suite"]
    cases = study.load_suite(suite)
    expected = dict(study.MODES)
    if suite in ("chains", "windows") or (suite == "pipelines" and "earlier" in report["limits"]):
        expected["earlier"] = 1
    if suite in ("chains", "windows") and "partial" in report:
        expected["partial"] = 1
    if "parent" in report["freeze"] and suite != "pairs":
        expected["prior"] = 1
    require(
        report["limits"] == expected and report["pairs"] == study.PAIRS,
        "protocol changed",
    )
    require(
        report["timeout_ms"] == study.LIMIT_MS and report["seed"] == study.SEED,
        "settings changed",
    )
    require(study.paths(suite, cases) == report["sources"], "suite or oracle changed")
    require({case.name for case in cases} == set(report["cases"]), "case missing")
    frozen = report["freeze"]
    ledger(frozen)
    version = frozen["version"]
    require(version["runner"] == digest(Path(study.__file__)), "runner changed")
    require(version["protocol"] == digest(HERE / "PROTOCOL.md"), "protocol changed")
    if "additional_inputs" in frozen:
        require(extend.inputs() == frozen["additional_inputs"], "training additions changed")
    training = {
        str(p.relative_to(HERE)): digest(p) for d in ("train", "validate") for p in (HERE / d).glob("*.disp")
    }
    require(version["training"] == training, "training source changed")
    seen = {e["program"] for e in frozen["examples"]}
    require(len(seen) == len(frozen["examples"]), "reused example")
    by_program = {}
    for case in cases:
        row = report["cases"][case.name]
        verify_case(row, case, report)
        key = row["builds"]["plain"].get("program")
        if "alias_of" in row:
            require(suite == "pairs" and key in by_program, "unexpected alias")
            require(
                row.get("error") == "duplicate or missing program" and "samples" not in row,
                "timed a duplicate graph",
            )
            require(row["alias_of"] == by_program[key], "incorrect alias")
            original = report["cases"][by_program[key]]["builds"]
            for mode, b in row["builds"].items():
                if "error" not in b:
                    require(
                        b["program"] == key
                        and b["graph"] == original[mode]["graph"]
                        and b["elf"] == original[mode]["elf"],
                        "alias mismatch",
                    )
            binaries = {b["elf"] for b in row["builds"].values() if "error" not in b}
            require(
                row["checked_binaries"] == len(binaries),
                "some alias binaries went unchecked",
            )
        elif key is not None:
            require(key not in seen, f"duplicate extracted graph for {case.name}")
            seen.add(key)
            by_program[key] = case.name
    return report


def check_retention(originals, archive, final):
    require(archive["compiler"] == final["version"]["compiler"], "wrong retention compiler")
    require(archive["state"] == final["active"]["equations"], "wrong retention ledger")
    require(set(archive["cases"]) == set(originals), "missing retention case")
    identical = []
    for name, new in archive["cases"].items():
        verify_trials({"learned": new}, final, study.MODES)
        if "error" not in new:
            old = originals[name]
            require(old["program"] == new["program"], "different retention target")
            same = old["graph"] == new["graph"]
            require(same == (old["elf"] == new["elf"]), "inconsistent retained executable")
            if same:
                identical.append(name)
    return identical


def check_fixed(control, report):
    frozen = report["freeze"]
    require(
        control["compiler"] == frozen["version"]["compiler"],
        "different compiler for fixed law",
    )
    require(
        control["parent"] == frozen["active"]["equations"],
        "different history for fixed law",
    )
    subsets = dict(fixed.subsets(frozen))
    require(control["choices"].keys() == subsets.keys(), "missing competitor")
    scores = {}
    for law, run in control["choices"].items():
        state = sha(b"derived-equations-v1:" + receipts(subsets[law]))
        require(run["state"] == state, "changed receipt in fixed-law experiment")
        require(
            run["cases"].keys() == report["cases"].keys(),
            "incomplete fixed-law experiment",
        )
        matches = []
        other = []
        for key, b in run["cases"].items():
            verify_trials({"learned": b}, {"active": {"equations": state}}, report["limits"])
            if "error" in b:
                other.append(key)
                continue
            timed = report["cases"][key]["builds"]
            require(b["program"] == timed["plain"]["program"], "different fixed-law subject")
            require(b["sites"] == timed["learned"]["sites"], "different fixed-law budget")
            require(
                all(s in ("-", law) or s.startswith(".") for s in b["law"].split(",")),
                "nonconstant proposal",
            )
            require(
                all((b["graph"] == t["graph"]) == (b["elf"] == t["elf"]) for t in timed.values()),
                "inconsistent executable identity",
            )
            if b["elf"] == timed["full"]["elf"] and timed["full"]["elf"] != timed["plain"]["elf"]:
                matches.append(key)
            if not any(b["elf"] == t["elf"] for t in timed.values()):
                other.append(key)
        scores[law] = (matches, other)
    return scores


def distance(x, y):
    return sum(i != j for i, j in zip(x, y, strict=True))


def consumer_distances(report):
    """Distance to any training or validation example. Ignore an initial projection."""
    known = {e["feature"] for e in report["freeze"]["examples"] if e["feature"].startswith("c")}
    result = {}
    for name, row in report["cases"].items():
        builds = row["builds"]
        if any("error" in b for b in builds.values()):
            continue
        feature = builds["learned"]["feature"]
        if feature.startswith("observe,"):
            feature = feature.removeprefix("observe,")
        if not known or not feature.startswith("c") or "," in feature:
            continue
        require(
            len(feature) == 9 and set(feature[1:]) <= {"0", "1"},
            "invalid consumer profile",
        )
        for mode in ("cold", "four", "full"):
            require(
                builds[mode]["feature"] == builds["learned"]["feature"],
                "different profiles",
            )
        result[name] = min(distance(feature, p) for p in known)
    return result


def lookup_controls(report, control):
    """Replay simple lookup choices using the actual fixed-rule and empty-store builds."""
    training = {
        e["feature"]: e["law"]
        for e in report["freeze"]["examples"]
        if e["phase"] == "train" and e["feature"].startswith("c") and e["law"] in control["choices"]
    }
    require(
        len(training) == len(control["choices"]) == 3,
        "expected three validated consumer profiles",
    )
    exact, nearest = 0, {order: 0 for order in permutations(training)}
    distances = consumer_distances(report)
    for name, row in report["cases"].items():
        b = row["builds"]
        if b["plain"]["elf"] == b["full"]["elf"]:
            continue
        require(
            name in distances,
            "lookup expects one consumer site with an optional projection",
        )
        feature = b["cold"]["feature"].split(",")[-1]
        fixed_builds = {p: control["choices"][law]["cases"][name] for p, law in training.items()}
        for candidate in fixed_builds.values():
            require(
                candidate["feature"] == b["cold"]["feature"]
                and candidate["law"].split(",")[:-1] == b["cold"]["law"].split(",")[:-1],
                "incomparable lookup controls",
            )
        target = b["full"]["elf"]
        exact += fixed_builds.get(feature, b["cold"])["elf"] == target
        for order in nearest:
            best = min(order, key=lambda p: distance(feature, p))
            nearest[order] += fixed_builds[best]["elf"] == target
    return exact, min(nearest.values()), max(nearest.values())


def nearest_hints(report):
    """Which installed consumer equations would simple nearest lookup have proposed?"""
    frozen = report["freeze"]
    labels = {
        r["feature"]: r["law"]
        for r in frozen["examples"]
        if r["phase"] == "train"
        and r["feature"].startswith("c")
        and frozen["active"].get(r["feature"]) == r["law"]
    }
    accepted = []
    for name in consumer_distances(report):
        result = report["cases"][name]["builds"]["learned"]
        law = result["law"].split(",")[-1]
        if law != "-":
            accepted.append((result["feature"].split(",")[-1], law))
    require(len(labels) <= 3, "too many tie orders to enumerate")
    scores = {}
    for order in permutations(sorted(labels)):
        scores[order] = sum(
            bool(order) and labels[min(order, key=lambda p: distance(p, profile))] == law
            for profile, law in accepted
        )
    return len(accepted), sum(p in labels for p, _ in accepted), scores


def source_inventory():
    with measured_sources.library() as root:
        return inventory.subjects(root)


def check_inventory(data, report, subjects=source_inventory):
    frozen = report["freeze"]
    require(data["compiler"] == frozen["version"]["compiler"], "wrong inventory compiler")
    require(data["state"] == frozen["active"]["equations"], "wrong inventory state")
    require(data["sources"] == subjects(), "library sample changed")
    require(data["cases"].keys() == data["sources"].keys(), "missing definition")
    eligible, changed, distinct = [], [], []
    for spec, builds in data["cases"].items():
        require(set(builds) == {"cold", "learned"}, "missing inventory control")
        for build in builds.values():
            if "error" in build:
                require(
                    set(build) == {"error", "elapsed_ns"} and build["error"] and build["elapsed_ns"] > 0,
                    "invalid inventory failure",
                )
        verify_trials(builds, frozen, report["limits"])
        cold, learned = builds["cold"], builds["learned"]
        if "error" in cold or "error" in learned:
            continue
        require(cold["program"] == learned["program"], "inventory subject changed")
        eligible.append(spec)
        if learned["graph"] != learned["program"]:
            changed.append(spec)
        if learned["graph"] != cold["graph"]:
            distinct.append(spec)
    return len(data["cases"]), len(eligible), changed, distinct


def check_reversed(data, report):
    old, new = report["freeze"], data["freeze"]
    require(old["version"] == new["version"], "different compiler or examples on retraining")
    require(old["additional_inputs"] == new["additional_inputs"], "different added examples")
    ledger(new)
    rows = old["examples"]
    expected = rows[2::-1] + rows[5:2:-1] + rows[6:]
    require(
        [r["program"] for r in new["examples"]] == [r["program"] for r in expected],
        "wrong retraining order",
    )
    require(
        new["parent"] == sha(b"derived-equations-v1:" + receipts(new["examples"][:6])),
        "wrong parent",
    )
    require(data["cases"].keys() == report["cases"].keys(), "missing retrained result")
    same = []
    for name, b in data["cases"].items():
        verify_trials({"learned": b}, new, report["limits"])
        original = report["cases"][name]["builds"]["learned"]
        if "error" not in b:
            require(original["program"] == b["program"], "different target on retraining")
            require(
                (original["elf"] == b["elf"]) == (original["graph"] == b["graph"]),
                "different emission",
            )
            if b["elf"] == original["elf"]:
                same.append(name)
    return len(same), len(data["cases"])


def archive(path):
    with gzip.open(path, "rt") as stream:
        result = json.load(stream)
    require(set(result) == set(BATCHES + CONTROLS), "incomplete result archive")
    return result


def add_runs(parser):
    source = parser.add_mutually_exclusive_group()
    source.add_argument(
        "--archive", dest="runs", type=archive, metavar="FILE", help="read a complete compressed experiment"
    )
    source.add_argument(
        "--runs",
        type=Path,
        nargs=4,
        metavar=("INITIAL", "SELECTOR", "ORDERED", "SHARED"),
        help="read the four experiment directories instead of the published measurements",
    )


def record(label, runs):
    if isinstance(runs, dict):
        return runs[label]
    if runs is None:
        return read(RESULTS / f"{label}.json")
    phase, name = label.split("/")
    base = runs[("first", "final", "ordered", "shared").index(phase)]
    if name == "growth":
        return read(base / "growth.json")
    if name in (
        "extension",
        "followup",
        "retention",
        "pairs",
        "distance",
        "challenge",
        "sharing",
        "corpus",
    ):
        base = base / "extended"
    if name == "retention":
        return read(base / "retention.json")
    if name in ("fixed", "inventory", "reversed"):
        return read(base / name / f"{name}.json")
    return read(base / name / "results.json")


def cohorts(label, report):
    """Keep the equivalent branch spellings visible, outside the primary denominator."""
    if report["suite"] != "distance":
        yield label, report
        return
    for control in (False, True):
        cases = {name: row for name, row in report["cases"].items() if (row["group"] == "branch") == control}
        yield (label + "/branch" if control else label), dict(report, cases=cases)


def check_distance(report):
    profiles = consumer_distances(report)
    features = {}
    for name, row in report["cases"].items():
        if any("error" in b for b in row["builds"].values()):
            continue
        require(name in profiles, "missing consumer profile")
        feature = row["builds"]["learned"]["feature"]
        require(
            features.setdefault(row["group"], feature) == feature,
            "consumer profile changed",
        )
        if row["group"] == "branch" and "error" not in row:
            other = report["cases"][name.removesuffix("_branch") + "_stack"]
            if "error" not in other:
                for size, sample in row["samples"].items():
                    for key in ("input_hash", "output_hash"):
                        require(
                            sample[key] == other["samples"][size][key],
                            "branch test changed the task",
                        )


def reports(details=None, runs=None):
    seen, cases, versions, histories, references = {}, {}, {}, {}, {}
    originals, previous, stress = {}, {}, {}
    for label in BATCHES:
        report = audit(record(label, runs))
        phase, name = label.split("/")
        frozen = report["freeze"]
        require(name == report["suite"], "wrong study label")
        if label in retention.PREVIOUS:
            for example, record0 in report["cases"].items():
                if "alias_of" not in record0:
                    previous[f"{name}/{example}"] = record0["builds"]["learned"]
        if name in ("holdout", "confirmation"):
            originals.update({k: r["builds"]["learned"] for k, r in report["cases"].items()})
        require(
            versions.setdefault(phase, frozen["version"]) == frozen["version"],
            "changed within phase",
        )
        group = phase, len(frozen["examples"])
        require(histories.setdefault(group, frozen) == frozen, "changed history")
        for key, row in report["cases"].items():
            identity = row["builds"]["plain"].get("program")
            if identity is None:
                continue
            case = name, row.get("alias_of", key)
            if name in ("distance", "challenge"):
                builds = row["builds"]
                if "error" not in builds["learned"]:
                    ref = builds["plain"]["elf"], builds["learned"]["feature"]
                    require(
                        references.setdefault(case, ref) == ref,
                        "changed baseline or profile",
                    )
            require(
                seen.setdefault(identity, case) == case,
                f"duplicate across suites at {label}/{key}",
            )
            require(
                cases.setdefault(case, identity) == identity,
                "regression did not use the same subject",
            )
        if name == "distance":
            check_distance(report)
            stress[phase] = report
        if label == "shared/sharing":
            new_repeat = check_reversed(record("shared/reversed", runs), report)
            if details is not None:
                details.update(current_repeat=new_repeat)
        if label == "final/followup":
            fixed_data = record("final/fixed", runs)
            fixed_scores = check_fixed(fixed_data, report)
            lookup = lookup_controls(report, fixed_data)
            inventory_stats = check_inventory(record("final/inventory", runs), report)
            retrained = check_reversed(record("final/reversed", runs), report)
            if details is not None:
                details.update(
                    fixed=fixed_scores,
                    lookup=lookup,
                    inventory=inventory_stats,
                    retrained=retrained,
                )
        yield label, report
    for phase in ("ordered", "shared"):
        old = histories["final", 8]
        require(
            histories[phase, 8] == dict(old, version=versions[phase], trained_with=old["version"]),
            "replay used a different history",
        )
        for field in ("training", "runner", "protocol"):
            require(
                versions[phase][field] == versions["final"][field],
                "replay inputs changed",
            )
    for phase in ("first", "final"):
        parent, child = histories[phase, 6], histories[phase, 8]
        require(parent["active"]["equations"] == child["parent"], "wrong parent generation")
        require(child["examples"][:6] == parent["examples"], "prior measurements changed")
        require(
            child["train_ns"] == parent["train_ns"] + child["additional_ns"],
            "wrong training cost",
        )
        require(
            not seen.keys() & {e["program"] for e in child["examples"]},
            "trained on an evaluated graph",
        )

    same = check_retention(originals, record("final/retention", runs), histories["final", 8])
    latest = check_retention(previous, record("shared/retention", runs), histories["shared", 8])
    sizes = growth.verify(record("shared/growth", runs), stress["ordered"], stress["shared"])
    if details is not None:
        details.update(
            retention=(len(same), len(originals)),
            latest=(len(latest), len(previous)),
            growth=sizes,
        )


def comparison(row, ref, metric="ticks", size=None):
    return row["samples"][size or row["large"]][metric]["comparison"][ref]


def projection(report, ref):
    """Model one build per distinct program, then one large launch of each, in nanoseconds."""
    rows = [r for r in report["cases"].values() if "alias_of" not in r]
    if not rows or any("error" in row for row in rows):
        return None
    frozen = report["freeze"]
    training = frozen["additional_ns"] if ref == "prior" else frozen["train_ns"]
    build = saving = 0
    for row in rows:
        builds = row["builds"]
        build += builds["learned"]["elapsed_ns"] - builds[ref]["elapsed_ns"]
        series = row["samples"][row["large"]]["wall_ns"]["raw"]
        before, after = (series[row["aliases"][mode]] for mode in (ref, "learned"))
        saving += median(x - y for x, y in zip(before, after, strict=True))
    return {"programs": len(rows), "training": training, "build": build, "saving": saving}


def score(report, ref, metric="ticks"):
    rows = report["cases"].values()
    wins = [
        name
        for name, r in report["cases"].items()
        if "error" not in r and comparison(r, ref, metric)["win"] and comparison(r, "plain", metric)["win"]
    ]
    ties = sum("error" not in r and r["aliases"]["learned"] == r["aliases"][ref] for r in rows)
    return wins, ties


def losses(report, ref="plain", metric="ticks"):
    result = []
    for name, row in report["cases"].items():
        if "error" not in row:
            raw = row["samples"][row["large"]][metric]["raw"]
            # Reverse the pair to apply the same rule to slowdowns.
            runs = {
                "learned": raw[row["aliases"][ref]],
                "other": raw[row["aliases"]["learned"]],
            }
            if study.compare(runs, "other")["win"]:
                result.append(name)
    return result


def criteria(label, data):
    """Report the stricter preregistered criteria separately from the runner's family count."""
    report = data[label]
    rows = report["cases"]
    tests = {}
    omitted = set()
    if report["suite"] == "sharing":
        for previous in ("ordered/distance", "ordered/challenge"):
            for row in data[previous]["cases"].values():
                omitted.add(row["builds"]["learned"].get("feature"))
        tests["no primary regression"] = not losses(report) and not losses(report, metric="wall_ns")
    else:
        tests["two wins over four fresh attempts"] = len(score(report, "four")[0]) >= 2
    if report["suite"] == "corpus":
        for previous in BATCHES[: BATCHES.index(label)]:
            for row in data[previous]["cases"].values():
                omitted.update(row["builds"]["learned"].get("feature", "").split(","))
        tests["no native regression"] = not losses(report)
    diff = consumer_distances(report)
    winners = score(report, "cold")[0]
    eligible = Counter(
        rows[k]["builds"]["learned"]["feature"]
        for k in winners
        if diff.get(k, 0) >= 2 and rows[k]["builds"]["learned"]["feature"] not in omitted
    )
    tests["two wins in two eligible profiles"] = sum(count >= 2 for count in eligible.values()) >= 2
    tests["no failed measurements"] = all("error" not in r for r in rows.values())
    tests["both boundary programs unchanged"] = (
        sum(
            r["group"] == "boundary" and "error" not in r and r["aliases"]["learned"] == r["aliases"]["plain"]
            for r in rows.values()
        )
        == 2
    )
    return tests


def summary(name, report):
    count = len(report["cases"])
    refs = ["plain", "cold", "four", "full"]
    if "prior" in report["limits"]:
        refs.append("prior")
    aliases = sum("alias_of" in row for row in report["cases"].values())
    print(name, count, "programs,", aliases, "repeated graphs")
    for metric in ("ticks", "wall_ns"):
        print(
            " ",
            metric,
            "wins",
            " ".join(f"{m}={len(score(report, m, metric)[0])}" for m in refs),
        )
    groups = {}
    for key, row in report["cases"].items():
        if "alias_of" not in row:
            groups.setdefault(row["group"], set()).add(key)
    wins = set(score(report, "cold")[0])
    print(
        "  native vs fresh and compiler",
        " ".join(f"{k}={len(v & wins)}/{len(v)}" for k, v in groups.items()),
    )
    if report["suite"] in ("distance", "followup", "challenge", "sharing", "corpus"):
        profiles = consumer_distances(report)
        for diff in sorted(set(profiles.values())):
            tasks = {k for k, v in profiles.items() if v == diff}
            print(f"  {diff} different features: {len(wins & tasks)}/{len(tasks)} native wins")
    if report["suite"] in ("distance", "challenge", "sharing", "corpus"):
        by_program, by_feature = {}, {}
        for k, row in report["cases"].items():
            p = k.split("_")[0]
            by_program.setdefault(p, set()).add(k)
            feature = row["builds"]["learned"].get("feature", "unknown")
            by_feature.setdefault(feature, set()).add(k)
        for attr in (by_program, by_feature) if report["suite"] == "distance" else (by_feature,):
            print(
                " ",
                " ".join(f"{v}={len(wins & tasks)}/{len(tasks)}" for v, tasks in attr.items()),
            )
    for key, item in report["cases"].items():
        if "error" in item and "alias_of" not in item:
            print(f"  {key} failed: {item['error']}")
    rows = [r for r in report["cases"].values() if "error" not in r]
    if rows:
        b = [r["builds"]["learned"] for r in rows]
        print(
            " ",
            len(rows),
            "measured,",
            score(report, "full")[1],
            "matched exhaustive search,",
            round(median(r["elapsed_ns"] for r in b) / 1e9, 3),
            "s median compiler wall time",
        )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--restore",
        choices=BATCHES,
        help="restore a ledger from its exact training receipts",
    )
    parser.add_argument("--dest", type=Path, help="new state directory")
    add_runs(parser)
    args = parser.parse_args()
    if bool(args.restore) != bool(args.dest):
        parser.error("--restore and --dest must be used together")
    if args.restore:
        # Restoring a hint only needs the selected study. New uses require new proofs.
        report = audit(record(args.restore, args.runs))
        objects = ledger(report["freeze"])
        args.dest.mkdir(parents=True)
        for key, value in objects.items():
            (args.dest / key).write_bytes(value)
    else:
        details = {}
        data = dict(reports(details, args.runs))
        for label, report in data.items():
            for part, cohort in cohorts(label, report):
                summary(part, cohort)
        for label in ("ordered/challenge", "shared/sharing", "shared/corpus"):
            failed = [name for name, ok in criteria(label, data).items() if not ok]
            print(label, "met criteria" if not failed else f"missed {', '.join(failed)}")
        count, total = details["retention"]
        print(f"Retention across versions: {count}/{total} byte-identical programs.")
        count, total = details["latest"]
        print(f"Current compiler on earlier cohorts: {count}/{total} byte-identical programs.")
        print("Repeated work diagnostic, depth and median ticks for plain, before, after")
        for line in details["growth"]:
            print(" ", *line)
        rerun, total = details["current_repeat"]
        print(f"Retraining the current compiler: {rerun}/{total} byte-identical programs.")
        rerun, total = details["retrained"]
        print(f"Retraining in reverse order: {rerun}/{total} byte-identical programs.")
        n, parsed, changed, distinct = details["inventory"]
        print(
            f"Library sample: {parsed}/{n} processed, {len(changed)} rewrites, {len(distinct)} different from cold."
        )
        rows = data["final/followup"]["cases"].values()
        eligible = [r for r in rows if r["aliases"]["full"] != r["aliases"]["plain"]]
        learned = sum(r["aliases"]["learned"] == r["aliases"]["full"] for r in eligible)
        print(f"Changed exhaustive solutions recovered by selector: {learned}/{len(eligible)}")
        exact, least, most = details["lookup"]
        print(f"  exact lookup {exact}/{len(eligible)}, nearest lookup {least}–{most}/{len(eligible)}")
        for law, (matches, missing) in details["fixed"].items():
            print(f"  fixed {law} matched {len(matches)}/{len(eligible)}, untimed: {missing}")
        orders = None
        for key in ("ordered/challenge", "shared/sharing", "shared/corpus"):
            total, seen, scores = nearest_hints(data[key])
            perfect = {order for order, n in scores.items() if n == total}
            orders = perfect if orders is None else orders & perfect
            print(
                f"{key} nearest hint agreement on installed consumer laws: "
                f"{min(scores.values())}–{max(scores.values())}/{total}, {seen} exact profiles"
            )
        print(f"{len(orders)} tie orders agree with all installed consumer laws across the three cohorts.")


if __name__ == "__main__":
    main()
