#!/usr/bin/env python
"""Count proof-backed graph changes in existing library code, without timing or running the subjects.

The sample is every top-level exported rec or raw rec in non-test lib/*.disp
(including subdirectories) with a textual self call and a concatenation token
in the definition. Include helpers, effects, repeated programs and unsupported
constructs. Use no wrappers or synthetic inputs. This is a coverage diagnostic,
not a parser or a further independent benchmark cohort.
"""

import argparse
import re
import shutil
import subprocess
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from time import perf_counter_ns

import study
from study import ROOT, digest, require

DEFINITION = re.compile(r"^(?:raw )?rec (\w+)\b([^\n]*(?:\n\t[^\n]*)*)", re.MULTILINE)
CONCAT = re.compile(r"\+\+|\b(raw_append|append|concat|raw_str_concat)\(")


def subjects(root=ROOT):
    result = {}
    for path in sorted((root / "lib").rglob("*.disp")):
        if path.name.endswith(".test.disp"):
            continue
        source = path.read_text()
        for name, body in DEFINITION.findall(source):
            if CONCAT.search(body) and re.search(rf"\b{name}\(", body):
                spec = f"{path.relative_to(root)}:{name}"
                require(spec not in result, "ambiguous definition")
                result[spec] = digest(path)
    return result


def check_one(directory, frozen, out, spec, mode):
    state = out / mode
    out.mkdir(exist_ok=True)
    if mode == "learned":
        shutil.copytree(directory / "store", state)
    start = perf_counter_ns()
    try:
        lines, elapsed = study.optimize(directory, state, [f"--target={spec}", "--fuel=1"])
    except (RuntimeError, subprocess.TimeoutExpired) as error:
        message = str(error).replace(str(ROOT), "<repo>").replace(str(directory), "<run>")
        return {"error": message, "elapsed_ns": perf_counter_ns() - start}
    stats = study.fields(lines[-1])
    active = frozen["active"]["equations"] if mode == "learned" else "-"
    require(stats["state"] == active, "wrong store")
    for key in (
        "attempts",
        "valid",
        "refused",
        "sites",
        "builtin",
        "prepare_ns",
        "search_ns",
        "proof_ns",
        "emit_ns",
    ):
        stats[key] = int(stats[key])
    require(stats["attempts"] <= stats["sites"], "wrong fuel")
    return dict(stats, elapsed_ns=elapsed)


def measure(directory, frozen, out, sources, jobs):
    out.mkdir()
    cases = {}
    with ThreadPoolExecutor(max_workers=jobs) as pool:
        tasks = {
            spec: {
                mode: pool.submit(check_one, directory, frozen, out / str(i), spec, mode)
                for mode in ("cold", "learned")
            }
            for i, spec in enumerate(sources)
        }
        for spec, modes in tasks.items():
            builds = {mode: task.result() for mode, task in modes.items()}
            print(spec, *(b.get("law", "unsupported") for b in builds.values()), flush=True)
            cases[spec] = builds
    require(study.verify(directory) == frozen, "compiler or history changed")
    return {
        "compiler": frozen["version"]["compiler"],
        "state": frozen["active"]["equations"],
        "sources": sources,
        "cases": cases,
    }


def generate(parent, jobs):
    directory = parent / "extended"
    out = parent / "inventory"
    data = measure(directory, study.verify(directory), out, subjects(), jobs)
    require(data["sources"] == subjects(), "sources changed")
    study.save(out / "inventory.json", data)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("parent", type=Path)
    parser.add_argument("--jobs", type=int, default=1)
    args = parser.parse_args()
    generate(args.parent.resolve(), args.jobs)
