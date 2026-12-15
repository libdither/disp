#!/usr/bin/env python
"""Refresh the self-contained chart from audited raw measurements."""

import argparse
import json
from importlib import import_module
from pathlib import Path
from statistics import median

import activation
import audit
import branches
import callers
import chain_trials
import codecs_study
import dual_trials
import engines
import expense
import factorial
import forest_trials
import forward_trials
import generations
import index_trials
import integrated
import native_trials
import payback
import pipeline_trials
import policies
import portable
import proof_order
import proof_paths
import proof_trials
import ranking
import recheck
import replication
import representations
import robustness
import sample as heldout
import scales
import stream
import upgrade
import witness
from audit import (
    add_runs,
    archive,
    cohorts,
    consumer_distances,
    criteria,
    projection,
    reports,
)
from study import HERE, require

OUTPUT = HERE / "report/index.html"
CONSTANTS = HERE / "results/constant.json.gz"
INFO = {
    "first/holdout": (
        "Initial holdout",
        "20 programs, including four controls. Training and validation saw only linear list programs.",
    ),
    "first/confirmation": (
        "Confirmation",
        "12 new programs tested against the unchanged six-example history.",
    ),
    "first/extension": (
        "Another rule",
        "Two numeric examples added. The new rule can displace the previous one. Look at escape.",
    ),
    "final/extension": (
        "Retention replay",
        "The same eight tasks after learning to distinguish conflicting rules. This is regression data.",
    ),
    "final/followup": (
        "Fresh follow-up",
        "12 new programs for the revised compiler, including callers that need only part of the state.",
    ),
    "final/distance": (
        "Distant profiles",
        "Three producers crossed with four consumers whose structures differ from training. The tasks share code.",
    ),
    "final/distance/branch": (
        "Moved branch",
        "The same stack tasks as in Distant profiles, with branching moved outside the recursive call. No additional transfer credit.",
    ),
    "ordered/distance": (
        "Proof replay",
        "The same twelve programs with a different argument order inside the proof. The saved history is identical.",
    ),
    "ordered/distance/branch": (
        "Branch replay",
        "The three equivalent filters again with the proof change. They do not earn extra credit.",
    ),
    "ordered/challenge": (
        "Nine new tasks",
        "Each program has independent definitions. Two are negative controls. All use the same saved eight examples.",
    ),
    "shared/distance": (
        "Sharing replay",
        "Same twelve programs again. The compiler now binds repeated recursive calls once. See the depth test below.",
    ),
    "shared/distance/branch": (
        "Branch with sharing",
        "Same three equivalent filters, run through the compiler that shares work.",
    ),
    "shared/sharing": (
        "Eight new tasks",
        "Eight new programs, including two boundary tests. The stricter test requires two wins in each of two previously unseen consumer profiles at least two features from training and validation.",
    ),
    "shared/corpus": (
        "Source file inputs",
        "Exploratory tests using every byte of two real Disp files, packed into trees before timing. The primary file is primitives.disp (3,141 bytes). The smaller is char.disp (1,851 bytes). The author knew the features when designing the tasks.",
    ),
    "final/pairs": (
        "Library pairs",
        "Every compatible pair of unary list operations from two existing modules. Rows run before columns.",
    ),
    "first/frontend": (
        "Scanner before",
        "One existing compiler function and two new callers. The first compiler could not expose the recursion.",
    ),
    "final/frontend": (
        "Scanner after",
        "Exploratory replay of those three entry points on synthetic syntax trees. Try the shallow input too.",
    ),
}


NEW = (
    "first/holdout",
    "first/confirmation",
    "final/followup",
    "ordered/challenge",
    "shared/sharing",
    "shared/corpus",
)
LIBRARY = ("final/pairs", "first/frontend", "final/frontend")


def build_cost(b):
    return [b[k] for k in ("attempts", "search_ns", "proof_ns", "elapsed_ns", "rank", "law", "refused")]


def compact(row, profile_distance=None, *, joint=True):
    if "error" in row:
        item = {
            "error": row["error"],
            "description": row["description"],
            "alias": row.get("alias_of"),
        }
    else:
        item = {k: row[k] for k in ("description", "group", "large", "aliases")}
    if profile_distance is not None:
        item["difference"] = profile_distance
    item["cost"] = {m: build_cost(b) for m, b in row["builds"].items() if "error" not in b}
    if "error" in row:
        return item
    item["samples"] = {}
    for label, sample in row["samples"].items():
        record = {"bytes": [sample["input_bytes"], sample["output_bytes"]]}
        for metric in ("ticks", "wall_ns"):
            raw = sample[metric]["raw"]
            series = {m: raw[a] for m, a in row["aliases"].items()}
            data = {}
            for mode, c in sample[metric]["comparison"].items():
                reverse = [y / x for x, y in zip(series[mode], series["learned"], strict=True)]
                loss = median(reverse) >= 1.2 and sum(r > 1 for r in reverse) * 5 >= len(reverse) * 4
                status = (
                    "same"
                    if row["aliases"][mode] == row["aliases"]["learned"]
                    else "won"
                    if c["win"] and (not joint or sample[metric]["comparison"]["plain"]["win"])
                    else "lost"
                    if loss
                    else "unclear"
                )
                difference = median(x - y for x, y in zip(series[mode], series["learned"], strict=True))
                data[mode] = [
                    c["ratio"],
                    c["faster"],
                    status,
                    median(series[mode]),
                    difference,
                ]
            data["learned"] = median(series["learned"])
            record[metric] = data
        item["samples"][label] = record
    return item


def summaries(batches, controls):
    result = []
    endpoints = {
        key: criteria(key, batches)
        for key in ("ordered/challenge", "shared/sharing", "shared/corpus")
        if key in batches and "ordered/distance" in batches and "ordered/challenge" in batches
    }
    batches = {k: c for label, r in batches.items() for k, c in cohorts(label, r)}
    require(set(batches) <= INFO.keys(), "unlabelled chart data")
    diagnostics = [label for label in INFO if label not in NEW + LIBRARY]
    for label in (*NEW, *diagnostics, *LIBRARY):
        if label not in batches:
            continue
        name, note = INFO[label]
        report = batches[label]
        difference = consumer_distances(report)
        result.append(
            {
                "id": label,
                "section": "New programs"
                if label in NEW
                else "Library code"
                if label in LIBRARY
                else "Replays and diagnostics",
                "name": name,
                "note": note,
                "modes": list(report["limits"]),
                "projection": {m: projection(report, m) for m in report["limits"] if m != "learned"},
                "rows": {k: compact(r, difference.get(k)) for k, r in report["cases"].items()},
                "criteria": endpoints.get(label),
                "controls": controls
                if label in ("final/followup", "shared/distance", "shared/sharing")
                else None,
                "training": report["freeze"]["train_ns"],
                "cpu": report["cpu"],
                "affinity": report["affinity"],
                "pairs": report["pairs"],
            }
        )
    return result


def representation_view(batches, other):
    raw = representations.read()
    criteria = representations.check(raw, (batches, other))
    return {
        "criteria": criteria,
        "programs": representations.problems(raw[0]),
        "runs": [
            {"core": r["affinity"], "rows": {n: compact(item) for n, item in r["cases"].items()}} for r in raw
        ],
    }


def proof_pairs(runs):
    return {
        name: {
            k: [median(pair[method][k] for pair in pairs) for method in ("full", "auto")]
            for k in proof_trials.METRICS
        }
        for name, pairs in runs.items()
    }


def proof_view():
    data = proof_trials.archive()
    report = data["native"]
    control = None
    if engines.GUIDE.exists():
        other = engines.archive(engines.GUIDE)
        control = {
            "core": other["cpu"],
            "summary": engines.check_control(other, data),
            "paired": proof_pairs(other["runs"]),
        }
    return {
        "summary": proof_trials.check(data),
        "core": report["affinity"],
        "timing": data["fit"]["train_ns"],
        "metrics": proof_trials.METRICS,
        "rows": {n: compact(item) for n, item in report["cases"].items()},
        "paired": proof_pairs(data["runs"]),
        "control": control,
    }


def engine_view():
    data = engines.archive()
    return {
        "core": data["cpu"],
        "summary": engines.check(data, proof_trials.archive()),
        "slots": engines.SLOTS,
        "timings": {
            name: {
                k: [median(p[method][k] for p in pairs) for method in ("regular", "native")]
                for k in proof_trials.METRICS
            }
            for name, pairs in data["times"].items()
        },
    }


def condition_view():
    data = branches.archive()
    return {
        "criteria": branches.check(data),
        "programs": branches.matched(),
        "wins": {
            metric: {ref: branches.wins(data, ref, metric) for ref in data[1]["limits"] if ref != "learned"}
            for metric in ("ticks", "wall_ns")
        },
        "runs": [{n: compact(item) for n, item in r["cases"].items()} for r in data],
    }


def constant_view():
    controls = chain_trials.archive(CONSTANTS)
    result = {}
    for name, data in (("encoding", representations.read()[0]), ("conditions", branches.archive()[1])):
        scores = audit.check_fixed(controls[name], data)
        exact, low, high = audit.lookup_controls(data, controls[name])
        changed = [r for r in data["cases"].values() if r["aliases"]["plain"] != r["aliases"]["full"]]
        require(not any(other for _, other in scores.values()), "unmeasured fixed-law executable")
        result[name] = {
            "total": len(changed),
            "trained": sum(r["aliases"]["learned"] == r["aliases"]["full"] for r in changed),
            "constant": {key: len(matches) for key, (matches, _) in scores.items()},
            "exact": exact,
            "nearest": [low, high],
        }
    return result


def pipeline_view():
    data = pipeline_trials.archive()
    return {
        "criteria": pipeline_trials.check(data),
        "programs": pipeline_trials.matched(),
        "library": pipeline_trials.LIBRARY,
        "runs": [{n: compact(item) for n, item in r["cases"].items()} for r in data],
        "wins": {
            metric: {
                ref: pipeline_trials.wins(data, ref, metric, False)
                for ref in data[1]["limits"]
                if ref != "learned"
            }
            for metric in ("ticks", "wall_ns")
        },
        "novel": pipeline_trials.wins(data),
    }


def chain_view(path):
    data = chain_trials.archive(path)
    first = data[0]
    summary = chain_trials.check(data)
    matrix = import_module(first["suite"] + ".cases")
    directory = HERE / first["suite"]
    modules = ["format"] if first["suite"] == "chains" else list(matrix.HELPERS)
    view = {
        "summary": summary,
        "sources": {n: (directory / f"{n}.disp").read_text() for n in [*first["cases"], *modules]},
        "families": {k: [n for n, _ in names] for k, names in matrix.TASKS.items()},
        "modes": sorted(set(first["limits"]) - {"learned"}),
        "training": first["freeze"]["train_ns"],
        "runs": [
            {"core": r["affinity"], "rows": {n: compact(item) for n, item in r["cases"].items()}}
            for r in data
        ],
    }
    if path == chain_trials.WINDOWS and witness.ARCHIVE.exists():
        view["witnesses"] = witness.check(chain_trials.archive(witness.ARCHIVE), first)
    if path == chain_trials.WINDOWS and robustness.ARCHIVE.exists():
        stress = chain_trials.archive(robustness.ARCHIVE)
        view["stress"] = {
            "runs": robustness.check(stress, data),
            "inputs": robustness.N,
            "misses": [{n: compact(case) for n, case in r["cases"].items()} for r in stress[1:]],
        }
        if robustness.TUPLES.exists():
            view["stress"]["trees"] = robustness.check_tuples(chain_trials.archive(robustness.TUPLES), first)
    if path == chain_trials.WINDOWS and expense.ARCHIVE.exists():
        cost = expense.archive()
        results = expense.check(cost, data)
        # The later control emits the exact full-search images. Reuse those
        # timings just as we do within one invocation of the original trial.
        ten = {r["name"]: r["builds"]["ten"] for r in cost["rounds"][0]}
        if all(result["images"]["ten"] == result["images"]["full"] for result in results.values()):
            view["modes"].append("ten")
            for run in view["runs"]:
                for name, row in run["rows"].items():
                    row["cost"]["ten"] = build_cost(ten[name])
                    row["aliases"] = dict(row["aliases"], ten=row["aliases"]["full"])
                    for sample in row["samples"].values():
                        for metric in ("ticks", "wall_ns"):
                            sample[metric]["ten"] = sample[metric]["full"]
        if payback.ARCHIVE.exists():
            view["deployment"] = payback.check(chain_trials.archive(payback.ARCHIVE), first, cost)
        view["expense"] = {
            "summary": results,
            "core": cost["affinity"],
            "rounds": expense.ROUNDS,
            "budgets": {
                k: [expense.budget(results, r, k) for r in data] for k in expense.MODES if k != "learned"
            },
        }
    if path == chain_trials.WINDOWS and ranking.ARCHIVE.exists():
        diag = chain_trials.archive(ranking.ARCHIVE)
        view["ranking"] = {
            "core": diag["core"],
            "metrics": ranking.check(diag, data),
            "totals": {
                mode: {
                    metric: sum(
                        median(row[mode][metric] for row in diag["runs"] if row["name"] == name)
                        for name in first["cases"]
                    )
                    for metric in ("attempts", *expense.METRICS)
                }
                for mode in ranking.MODES
            },
        }
    return view


def replay_view(path, expected):
    record = integrated.archive(path)
    version = record["extended"]["version"]
    require((version["inputs"], version["compiler"]) == expected, "wrong regression compiler")
    return {
        "summaries": integrated.check(record),
        "history": record["extended"]["train_ns"],
        "proof": record["fit"]["train_ns"],
    }


def equation_views():
    views, previous = {}, {}
    for module in (index_trials, dual_trials, forward_trials):
        if not module.ARCHIVE.exists():
            break
        data = chain_trials.archive(module.ARCHIVE)
        if module is index_trials:
            stats = module.check(data)
            kept = stats["retained"]
            training = stats["train_ns"]["learned"] + module.old_history()["train_ns"]
        else:
            old = previous["indexing"] if module is dual_trials else previous
            stats = module.check(data, old)
            kept = stats["retained"]["full"]
            training = stats["training_ns"]
        results = stats["cases"]
        groups = {c.name: c for c in module.subjects()}
        runs = []
        for record in data["runs"]:
            rows = {}
            for name, case in groups.items():
                row = record["rows"][name]
                summary = compact(dict(row, group=case.group, description=case.description), joint=False)
                summary["features"] = row["builds"]["learned"]["feature"]
                item = results[name]
                summary["unseen"] = item.get("fresh", int(item.get("unseen", False)))
                summary["double"] = item.get("double", False)
                rows[name] = summary
            runs.append({"core": record["core"], "rows": rows})
        views[module.SUITE] = {
            "runs": runs,
            "retained": kept,
            "goals": stats["goals"],
            "training": training,
            "modes": list(module.MODES),
        }
        previous[module.SUITE] = data
    if "forward" in previous:
        data = previous["forward"]
        if stream.ARCHIVE.exists():
            result = stream.check(chain_trials.archive(stream.ARCHIVE), data)
            # All cumulative crossings use all batches. Thin just the interactive chart.
            lines = result.pop("runtime")
            result["points"] = list(range(0, result["batches"] + 1, 8))
            result["times"] = {k: [sum(r[:i]) for i in result["points"]] for k, r in lines.items()}
            views["forward"]["stream"] = result
        if proof_paths.ARCHIVE.exists():
            paths = chain_trials.archive(proof_paths.ARCHIVE)
            views["forward"]["paths"] = proof_paths.check(paths, data)
            if proof_order.ARCHIVE.exists():
                views["forward"]["orders"] = proof_order.reproductions(data, paths)
        if forest_trials.ARCHIVE.exists():
            selection = chain_trials.archive(activation.ARCHIVE)["selection"]
            forest = chain_trials.archive(forest_trials.ARCHIVE)
            repeated = chain_trials.archive(forest_trials.REPEAT)
            for tag, run in (("forest", forest), ("forestRepeat", repeated)):
                result = forest_trials.check(run, data, selection)
                views["forward"][tag] = {**result, "cores": [r["cpu"] for r in run["lanes"]]}
            forest_trials.compare_replay(forest, repeated)
        if codecs_study.ARCHIVE.exists():
            codec_data = chain_trials.archive(codecs_study.ARCHIVE)
            views["forward"]["codecs"] = codecs_study.check(codec_data, data)
            if scales.ARCHIVE.exists():
                views["forward"]["scales"] = scales.check(chain_trials.archive(scales.ARCHIVE), codec_data)
        if portable.ARCHIVE.exists():
            views["forward"]["proofs"] = portable.check(chain_trials.archive(portable.ARCHIVE), data)
    return views


def render(batches, controls=None, repeat=None, coverage=None, supplements=False):
    result = [summaries(batches, controls)]
    if repeat is not None:
        notes = {}
        other = dict(reports(notes, repeat))
        changed = {k: replication.identity(a, b) for k, a, b in replication.compare(batches, other)}
        result.append(summaries(other, notes))
        for run in result:
            for group in run:
                count, different = changed[group["id"]]
                group["identical"] = [count - len(different), count]
    start = '<script id="data" type="application/json">'
    before, tail = OUTPUT.read_text().split(start)
    _, after = tail.split("</script>", 1)
    payload = {"runs": result, "coverage": coverage}
    if supplements and repeat is not None and representations.ARCHIVE.exists():
        payload["encoded"] = representation_view(batches, other)
    if supplements and proof_trials.ARCHIVE.exists():
        payload["proofs"] = proof_view()
    if supplements and engines.ARCHIVE.exists():
        payload["engines"] = engine_view()
    if supplements and branches.ARCHIVE.exists():
        payload["conditions"] = condition_view()
    if supplements and CONSTANTS.exists():
        payload["constant"] = constant_view()
    if supplements and pipeline_trials.ARCHIVE.exists():
        payload["pipelines"] = pipeline_view()
    if supplements:
        if policies.PROVER.exists():
            payload["evolution"] = policies.evolution()
        if policies.ARCHIVE.exists():
            policy = engines.archive(policies.ARCHIVE)
            payload["policies"] = policies.check(policy)
            if activation.ARCHIVE.exists():
                payload["activation"] = native_trials.check(
                    chain_trials.archive(activation.ARCHIVE),
                    policy,
                    chain_trials.archive(chain_trials.WINDOWS)[0],
                )
            if heldout.ARCHIVE.exists():
                payload["sample"] = heldout.check(chain_trials.archive(heldout.ARCHIVE), policy)
            if heldout.TYPED.exists():
                payload["typed"] = heldout.check(chain_trials.archive(heldout.TYPED), policy, True)
            if upgrade.ARCHIVE.exists():
                trial = chain_trials.archive(upgrade.ARCHIVE)
                initial = trial[0]["evidence"]
                require(initial["policy"] == policy["objects"]["active"], "wrong policy in compiler trial")
                payload["upgrade"] = upgrade.check(trial)
                if generations.ARCHIVE.exists():
                    payload["generations"] = generations.check(
                        chain_trials.archive(generations.ARCHIVE), initial, policy
                    )
        if callers.CURRENT.exists():
            payload["rescan"] = callers.coverage(callers.read(callers.CURRENT), batches["shared/sharing"])
        if recheck.ARCHIVE.exists() and integrated.REPAIRED.exists():
            payload["extra"] = recheck.check(
                chain_trials.archive(recheck.ARCHIVE), integrated.archive(integrated.REPAIRED)
            )
        for key, path, expected in (
            ("replay", integrated.ARCHIVE, branches.BEFORE),
            ("repaired", integrated.REPAIRED, chain_trials.HELPERS),
        ):
            if path.exists():
                payload[key] = replay_view(path, expected)
        payload["equations"] = equation_views()
        if factorial.ARCHIVE.exists() and activation.ARCHIVE.exists():
            payload["factorial"] = factorial.check(
                chain_trials.archive(factorial.ARCHIVE),
                chain_trials.archive(activation.ARCHIVE)["selection"],
                chain_trials.archive(chain_trials.WINDOWS)[0],
            )
        payload["chains"] = {
            name: chain_view(path)
            for name, path in (
                ("windows", chain_trials.WINDOWS),
                ("helpers", chain_trials.REPAIRED),
                ("chains", chain_trials.ARCHIVE),
            )
            if path.exists()
        }
    data = json.dumps(payload, ensure_ascii=False, separators=(",", ":")).replace("<", r"\u003c")
    return before + start + data + "</script>" + after


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    add_runs(parser)
    parser.add_argument("--out", type=Path, default=OUTPUT)
    args = parser.parse_args()
    if args.runs and args.out.resolve() == OUTPUT:
        parser.error("use --out to keep the original report intact")
    controls = {}
    batches = dict(reports(controls, args.runs))
    repeat = archive(replication.ARCHIVE) if not args.runs and replication.ARCHIVE.exists() else None
    coverage = None
    if not args.runs and callers.ARCHIVE.exists():
        coverage = callers.coverage(callers.read(), batches["shared/sharing"])
    text = render(batches, controls, repeat, coverage, supplements=not args.runs)
    if args.check:
        require(args.out.read_text() == text, "chart has stale numbers")
    else:
        args.out.write_text(text)


if __name__ == "__main__":
    main()
