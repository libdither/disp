#!/usr/bin/env python
"""Does the code-generation policy help on library functions we did not pick?

Use the original unmodified non-test modules still present on the final
compiler. Exclude the earlier library scans, all known policy targets and
the compiler trial's training and admission areas. Per remaining directory
take the two smallest seeded hashes in each of the recursive and ordinary
strata. Keep every selection, including timeouts and failed extractions.

Credit only previously unseen inputs with identical machine code and
constant tables, in five alternating fresh-process pairs on each of two
cores. A win requires 4/5, with at least three savings of 5%. The search
goal is a majority of all selected functions across at least four directories,
including at least two recursive functions. For the entire command require
one third across at least three directories including a recursive function.
These test the saved choice of passes and emitters, not equation learning.
"""

import argparse
import base64
import json
import os
import re
import subprocess
from pathlib import Path
from random import Random
from tempfile import TemporaryDirectory
from time import monotonic_ns

import audit
import callers
import chain_trials
import engines
import frozen as measured_sources
import policies
import replication
import study
from study import HERE, ROOT, digest, fields, read, require, save

ARCHIVE = HERE / "results/sample.json.gz"
MANIFEST = "61d93efe59b966d3716dfb69bc6db024bb9b01f709c5242a21169f4deb2ea9ba"
TYPED = HERE / "results/typed.json.gz"
TYPED_MANIFEST = "0f34ee5be25323b771618318279fcafe11831c580b18f034c7a3dc950d65959e"
TYPED_COMPILER = "764df1ce657c94f589469092d7d3be490710c77ea16c4d5f30afd12fabdfbb0d"
ORDER = ("full", "learned")
LIMIT = 180
READ = policies.EXPERIMENT["read_object"]


def manifest(root):
    files = {}
    for path, checksum in callers.read()["files"].items():
        if path.split("/")[1] in {"flywheel", "frontend", "tools", "tests", "stage"}:
            continue
        if (root / path).is_file() and digest(root / path) == checksum:
            files[path] = checksum
    return files


def subjects(skip=0, *, typed=False, root=ROOT):
    known = set(callers.read()["sources"]) | set(audit.record("final/inventory", None)["cases"])
    prior = [*policies.BATCHES.values(), *(v for row in policies.EXPERIMENT["ROUNDS"] for v in row.values())]
    known.update("lib/" + s.replace(":", ".disp:") for batch in prior for s in batch)
    if typed:
        for offset in (0, 2):
            known.update(subjects(offset, root=root)["targets"])
    strata = {}
    files = manifest(root)
    for path in files:
        module = Path(path)
        folder = module.parts[1] if len(module.parts) > 2 else "root"
        text = callers.IGNORE.sub(" ", (root / path).read_text())
        for definition in callers.DEFINITION.finditer(text):
            if typed and definition[0].startswith("raw "):
                continue
            rec, name, body = definition.groups(default="")
            lhs, _, rhs = body.partition(":=")
            args = re.match(r"\s*:\s*\{([^{}]+)\}\s*->", lhs) or re.match(r"\s*\{([^{}]+)\}\s*=>", rhs)
            spec = path + ":" + name
            if spec in known or not args or args[1].count(",") >= 6:
                continue
            strata.setdefault((folder, bool(rec)), []).append(spec)

    def rank(spec):
        return audit.sha(f"{study.SEED}:{spec}".encode())

    chosen = {
        name: {"area": group, "recursive": rec, "eligible": len(names)}
        for (group, rec), names in sorted(strata.items())
        for name in sorted(names, key=rank)[skip : skip + 2]
    }
    return {"files": files, "targets": chosen}


def selection(typed=False, *, root=ROOT):
    chosen = subjects(typed=typed, root=root)
    expected = TYPED_MANIFEST if typed else MANIFEST
    require(audit.sha(json.dumps(chosen, sort_keys=True).encode()) == expected, "different library sample")
    return chosen


def recorded_selection(typed):
    with measured_sources.library("typed" if typed else "helpers") as root:
        return selection(typed, root=root)


def setup(folder, reference):
    obj = reference["objects"]
    first = audit.sha(("history:" + obj["initial"]).encode())
    for key, data in {
        "active": obj["active"],
        "seen": first,
        "latest": obj["latest"],
        obj["active"]: obj["policy"],
        first: obj["initial"],
        obj["latest"]: obj["experiment"],
        fields(obj["experiment"].splitlines()[0])["measurements"]: obj["detail"],
    }.items():
        (folder / key).write_text(data)


def command(compiler, spec, directory, policy, artifacts, profile=None, *, checked=False):
    verb = ["opt"] if profile is None else ["view-profile", profile]
    args = [compiler, *verb, "--recursive", f"--state-dir={directory}", f"--target={spec}"]
    if checked:
        args.extend(["--derive", "--fuel=0"])
    start = monotonic_ns()
    try:
        run = subprocess.run(
            args,
            cwd=ROOT,
            capture_output=True,
            timeout=LIMIT,
            env={"PWD": str(ROOT), "DISP_ROOT": str(ROOT), "PATH": "/nonexistent"},
            check=False,
        )
    except subprocess.TimeoutExpired:
        return {"error": "timeout", "process_ns": monotonic_ns() - start}
    elapsed = monotonic_ns() - start
    if run.returncode:
        msg = (run.stderr + run.stdout).decode(errors="replace")
        require(run.returncode == 1, f"unexpected exit {run.returncode}, {spec}")
        msg = msg.replace(str(ROOT) + "/", "").replace(str(directory), "<store>").strip()[:240]
        return {"error": msg or "unsupported", "process_ns": elapsed}

    (line,) = run.stdout.decode().splitlines()
    if checked:
        detail = fields(line)
        require(
            detail["program"] == detail["graph"] and detail["attempts"] == "0" and detail["sites"] == "0",
            "different extraction",
        )
        return {"graph": detail["program"], "process_ns": elapsed}
    require(line.startswith("solved " + spec.split(":")[1] + " "), "wrong name")
    detail = fields(line)
    require(detail["policy"] == policy, "wrong search policy")
    view = READ(directory, "view", detail["view"]).decode()
    _, arity, choices, body, table = view.splitlines()
    require(
        body == detail["body"] and choices == detail["choices"] and 1 <= int(arity) <= 6, "wrong selection"
    )
    for kind, token in [("body", body), ("constants", table)]:
        data = READ(directory, kind, token)
        value = base64.b64encode(data).decode()
        require(artifacts.setdefault(token, value) == value, "changed artifact")
    return {
        "process_ns": elapsed,
        "search_ns": int(detail["search_ns"]),
        "policy": policy,
        "view": view,
        "id": detail["view"],
    }


def order(core, n, index):
    return list(ORDER[:: 1 if (index + n + core // 2) % 2 else -1])


def qualify(work, compiler, core, reference):
    """Compare the old target loader to the old independently checked derivation command."""
    require(digest(compiler) == reference["compiler"], "wrong reference compiler")
    frozen = selection(True)
    work.mkdir(parents=True)
    os.sched_setaffinity(0, {core})
    rows = {}
    for spec in sorted(frozen["targets"]):
        pair = {}
        for checked, name in enumerate(("original", "checked")):
            with TemporaryDirectory(dir=work) as folder:
                pair[name] = command(compiler, spec, Path(folder), "*BOIEAL/RXM", {}, checked=checked)
        rows[spec] = pair
        print(spec, pair["original"].get("error"), pair["checked"].get("error", "checked"), flush=True)
        save(work / "reference.json", {"compiler": digest(compiler), "selection": frozen, "rows": rows})
    require(selection(True) == frozen and digest(compiler) == reference["compiler"], "sources changed")


def check_reference(data, reference, frozen):
    require(
        data["selection"] == frozen and data["rows"].keys() == frozen["targets"].keys(), "different sample"
    )
    require(data["compiler"] == reference["compiler"], "different reference compiler")
    for spec, pair in data["rows"].items():
        raw, checked = pair["original"], pair["checked"]
        require(raw["process_ns"] > 0 and checked["process_ns"] > 0, "missing time")
        require(raw.get("error") == "[disp opt] missing export: " + spec, "original did not miss")
        if "error" in checked:
            require(checked["error"] and "graph" not in checked, "invalid rejection")
        else:
            require(audit.valid_digest(checked["graph"]), "invalid input")
    return data["rows"]


def collect(work, compiler, core, reference, typed=False):
    frozen = selection(typed)
    recipe = policies.check(reference)["policy"]["selected"]
    require(digest(compiler) == (TYPED_COMPILER if typed else reference["compiler"]), "wrong compiler")
    os.sched_setaffinity(0, {core})
    work.mkdir(parents=True)
    methods = {"full": "*BOIEAL/RXM", "learned": recipe}
    result = {
        "core": core,
        "compiler": digest(compiler),
        "policy": reference["objects"]["active"],
        "selection": frozen,
        "artifacts": {},
        "samples": {},
    }
    save(work / "manifest.json", result)
    targets = sorted(frozen["targets"])
    rng = Random(study.SEED + core)
    for n in range(5):
        for spec in rng.sample(targets, len(targets)):
            trials = result["samples"].setdefault(spec, [])
            if trials and any("error" in trials[-1][m] for m in ORDER):
                continue
            seq = order(core, n, targets.index(spec))
            pair = {"order": seq}
            for method in seq:
                with TemporaryDirectory(dir=work) as folder:
                    if method == "learned":
                        setup(Path(folder), reference)
                    pair[method] = command(compiler, spec, Path(folder), methods[method], result["artifacts"])
            trials.append(pair)
            times = [
                str(round(pair[k]["process_ns"] / 1e9, 2)) + "s"
                if "error" not in pair[k]
                else pair[k]["error"][:90]
                for k in ORDER
            ]
            print(n + 1, spec, *times, flush=True)
            save(work / "measurements.json", result)
    require(selection(typed) == frozen and digest(compiler) == result["compiler"], "sources changed")


def check_core(result, reference, chosen, typed=False):
    require(
        chosen == result["selection"] and result["samples"].keys() == chosen["targets"].keys(),
        "different sample",
    )
    require(
        result["compiler"] == (TYPED_COMPILER if typed else reference["compiler"])
        and result["policy"] == reference["objects"]["active"],
        "different compiler or policy",
    )
    recipes = {"full": "*BOIEAL/RXM", "learned": reference["objects"]["policy"].splitlines()[1]}
    history = set(reference["objects"]["history"].splitlines())
    artifacts = result["artifacts"]
    used = set()
    outcomes = {}
    for i, spec in enumerate(sorted(chosen["targets"])):
        trials = result["samples"][spec]
        require(1 <= len(trials) <= 5, "incomplete measurements")
        inputs = set()
        outputs = set()
        error = []
        for n, pair in enumerate(trials):
            require(
                pair["order"] == order(result["core"], n, i) and set(pair) == {"order", *ORDER},
                "wrong pair order",
            )
            for m in ORDER:
                r = pair[m]
                require(r["process_ns"] > 0, "invalid process time")
                if "error" in r:
                    require(
                        set(r) == {"error", "process_ns"} and r["error"] and n + 1 == len(trials),
                        "invalid failure record",
                    )
                    error.append(r["error"])
                    continue
                require(
                    0 < r["search_ns"] <= r["process_ns"] and r["policy"] == recipes[m], "invalid search time"
                )
                require(audit.sha(("view:" + r["view"]).encode()) == r["id"], "invalid view")
                graph, arity, label, body, table = r["view"].splitlines()
                require(
                    audit.valid_digest(graph) and 1 <= int(arity) <= 6 and len(label) == 2, "invalid program"
                )
                inputs.add(graph)
                outputs.add((arity, body, table))
                for kind, token in [("body", body), ("constants", table)]:
                    used.add(token)
                    raw = base64.b64decode(artifacts[token], validate=True)
                    require(audit.sha(kind.encode() + b":" + raw) == token, "invalid result")
        require(len(inputs) <= 1, "target changed across searches")
        if error:
            outcomes[spec] = {"outcome": "unavailable", "reason": error}
            continue
        require(len(trials) == 5, "missing timing")
        graph = inputs.pop()
        outcome = "matched"
        if graph in history:
            outcome = "duplicate"
        elif len(outputs) != 1:
            outcome = "different"
        history.add(graph)
        stats = {
            metric: policies.assess([[p[m][metric + "_ns"] for m in ORDER] for p in trials])
            for metric in ("search", "process")
        }
        outcomes[spec] = {"outcome": outcome, "input": graph, "artifacts": sorted(outputs), **stats}
    require(used == artifacts.keys(), "unused artifact")
    return outcomes


def check(data, reference, typed=False):
    policies.check(reference)
    chosen = recorded_selection(typed)
    if typed:
        original = check_reference(data["reference"], reference, chosen)
        data = data["runs"]
    require(
        len(data) == 2 and data[0]["core"] != data[1]["core"] and data[0]["samples"] != data[1]["samples"],
        "need two distinct runs",
    )
    rows = [check_core(r, reference, chosen, typed) for r in data]
    targets = chosen["targets"]
    eligible = sum(v["eligible"] for v in {(v["area"], v["recursive"]): v for v in targets.values()}.values())
    result = {
        "eligible": eligible,
        "total": len(targets),
        "matched": [],
        "missed": {},
        "targets": targets,
        "runs": [{"core": trial["core"], "rows": run} for trial, run in zip(data, rows, strict=True)],
    }
    if typed:
        result["original"] = original
        for spec in targets:
            for row in rows:
                if "input" in row[spec]:
                    require(row[spec]["input"] == original[spec]["checked"].get("graph"), "wrong extraction")
    for spec in targets:
        a, b = (row[spec] for row in rows)
        if a["outcome"] == b["outcome"] == "matched":
            require(
                (a["input"], a["artifacts"]) == (b["input"], b["artifacts"]), "different program across cores"
            )
            result["matched"].append(spec)
        else:
            result["missed"][spec] = [a["outcome"], b["outcome"]]
    for metric in ("search", "process"):
        won = [s for s in result["matched"] if all(row[s][metric]["saving_ns"] for row in rows)]
        groups = len({targets[s]["area"] for s in won})
        recursive = sum(targets[s]["recursive"] for s in won)
        met = (
            2 * len(won) > len(targets) and groups >= 4 and recursive >= 2
            if metric == "search"
            else 3 * len(won) >= len(targets) and groups >= 3 and recursive >= 1
        )
        result[metric] = {"won": sorted(won), "groups": groups, "recursive": recursive, "met": met}
    return result


def main():
    p = argparse.ArgumentParser(description=__doc__)
    mode = p.add_mutually_exclusive_group()
    mode.add_argument("--list", action="store_true")
    mode.add_argument("--collect", type=Path)
    mode.add_argument("--qualify", type=Path)
    p.add_argument("--typed", action="store_true")
    p.add_argument("--reference", type=Path)
    mode.add_argument("--pack", nargs=2, type=Path)
    p.add_argument("--policy", type=Path, default=policies.ARCHIVE)
    p.add_argument("--compiler", type=Path)
    p.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    p.add_argument("--out", type=Path)
    args = p.parse_args()
    if args.list:
        print(json.dumps(recorded_selection(args.typed)["targets"], indent=2))
        return
    reference = engines.archive(args.policy)
    if args.qualify:
        if not args.compiler or not args.typed:
            p.error("supply --compiler and --typed")
        qualify(args.qualify.resolve(), args.compiler.resolve(), args.cpu, reference)
        check_reference(read(args.qualify / "reference.json"), reference, selection(True))
        return
    if args.collect:
        if not args.compiler:
            p.error("supply --compiler")
        collect(args.collect.resolve(), args.compiler.resolve(), args.cpu, reference, args.typed)
        result = check_core(
            read(args.collect / "measurements.json"), reference, selection(args.typed), args.typed
        )
        for k, r in result.items():
            print(k, r["outcome"], *(r.get(m, {}).get("wins") for m in ("search", "process")))
        return
    if args.pack:
        data = [read(d / "measurements.json") for d in args.pack]
        if args.typed:
            if not args.reference:
                p.error("supply --reference for typed comparisons")
            data = {"reference": read(args.reference / "reference.json"), "runs": data}
    else:
        data = chain_trials.archive(TYPED if args.typed else ARCHIVE)
    result = check(data, reference, args.typed)
    print(result["eligible"], "eligible,", result["total"], "selected,", len(result["matched"]), "matched")
    print("Misses", result["missed"])
    print("Search", result["search"])
    print("Process", result["process"])
    if args.pack:
        if not args.out:
            p.error("supply --out")
        with args.out.open("xb") as f:
            f.write(replication.compress(data))
        require(chain_trials.archive(args.out) == data, "archive changed")


if __name__ == "__main__":
    main()
