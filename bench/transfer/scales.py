"""Does the transferred optimization pay for a whole process at larger sizes?

This is a size shift on the existing eight programs, not new source evidence.
Keep the frozen artifacts, both I/O implementations and both negative controls.
For each of 2x and 4x the nominal large size, use a fresh seed and a different
length for every pair on each core. Run byte-identical images once. Compare
ordinary, ten and 51 fresh attempts to one saved choice, under the same I/O.
The criterion at a size is four of six, in two complete groups, over *both*
ordinary and ten, with 12/15 and 1.20x on each core. No tuning or dropping
programs. Keep timeouts and nonzero exits as failures. Invalid outputs are
errors. The earlier size and stream keep their original scores.
"""

import argparse
import hashlib
import os
import subprocess
from functools import lru_cache
from pathlib import Path
from random import Random
from time import monotonic_ns

import chain_trials
import codecs_study as io
import replication
import study
from study import HERE, digest, read, require, save
from trees import encode

ARCHIVE = HERE / "results/scales.json.gz"
FACTORS = (2, 4)
SEED = 71387847
KINDS = ("original", "trained")
INPUTS = "70eff8ca222979b19c382dcc053335ca4abc8f66673650291ead5d17203eacae"


def requests(name, factor, lane):
    seed = SEED + 10**6 * factor + 1000 * list(io.SIZES).index(name) + lane
    rng = Random(seed)
    for j in range(io.N):
        size = factor * io.SIZES[name] - (2 * j + lane)
        args, expected = io.fresh.example(name, size, rng.getrandbits(63))
        yield b"".join(map(encode, args)), encode(expected)


@lru_cache(maxsize=1)
def sequence():
    h = hashlib.sha256()
    for name in io.SIZES:
        seen = set()
        for factor in FACTORS:
            for lane in range(2):
                for payload, expected in requests(name, factor, lane):
                    token = hashlib.sha256(payload).digest()
                    require(token not in seen, "repeated request")
                    seen.add(token)
                    h.update(name.encode() + token + hashlib.sha256(expected).digest())
    return h.hexdigest()


def execute(path, payload, expected):
    start = monotonic_ns()
    try:
        p = subprocess.run([path], input=payload, capture_output=True, timeout=45, check=False)
    except subprocess.TimeoutExpired:
        return "timeout"
    elapsed = monotonic_ns() - start
    if p.returncode:
        return f"exit {p.returncode}"
    require(p.stdout == expected and not p.stderr, "unexpected output at " + str(path))
    return elapsed


def measure(root, lane, cpu):
    os.sched_setaffinity(0, {cpu})
    require(lane in (0, 1) and sequence() == INPUTS, "changed scale inputs")
    rows = read(root / "builds.json")["forward"]
    result = {"cpu": cpu, "inputs": INPUTS, "cases": {}}
    order = hashlib.sha256()
    for factor in FACTORS:
        cases = {}
        for name in io.SIZES:
            aliases = io.images(rows[name])
            paths = {}
            for mode, sha in aliases.items():
                path = root / name / mode
                require(digest(path) == sha, "different image")
                paths.setdefault(sha, path)
            values = {sha: [] for sha in paths}
            for seq, (payload, expected) in zip(
                io.order(aliases, lane, name, factor), requests(name, factor, lane), strict=True
            ):
                for sha in seq:
                    order.update(sha.encode())
                    value = execute(paths[sha], payload, expected)
                    values[sha].append(value)
                    if type(value) != int:
                        print("failure", cpu, factor, name, paths[sha].name, value, flush=True)
            cases[name] = values
            print(
                cpu,
                factor,
                name,
                len(paths),
                "images",
                sum(x for series in values.values() for x in series if type(x) == int) // 10**6,
                "ms",
                flush=True,
            )
        result["cases"][str(factor)] = cases
    result["order"] = order.hexdigest()
    save(root / f"scale-{lane}.json", result)


def check(data, codecs):
    require(
        sequence() == INPUTS and len(data) == 2 and data[0]["cpu"] != data[1]["cpu"],
        "missing core or new inputs",
    )
    builds = codecs["builds"]["forward"]
    groups = {n: g for n, g, _, _ in io.fresh.PROGRAMS}
    calls = 0
    errors = []
    for lane, run in enumerate(data):
        require(
            run["cpu"] == codecs["runs"][lane]["cpu"] and run["inputs"] == INPUTS, "different measurements"
        )
        order = hashlib.sha256()
        require(run["cases"].keys() == set(map(str, FACTORS)), "wrong sizes")
        for factor in FACTORS:
            cases = run["cases"][str(factor)]
            require(cases.keys() == io.SIZES.keys(), "missing programs")
            for name in io.SIZES:
                aliases = io.images(builds[name])
                row = cases[name]
                require(row.keys() == set(aliases.values()), "changed executable")
                for sha, values in row.items():
                    require(len(values) == io.N, "missing timing")
                    calls += len(values)
                    for v in values:
                        if type(v) == int and v > 0:
                            continue
                        require(
                            v == "timeout"
                            or (isinstance(v, str) and v.startswith("exit ") and int(v[5:]) != 0),
                            "invalid measurement",
                        )
                        errors.append([lane, factor, name, sha, v])
                for seq in io.order(aliases, lane, name, factor):
                    for sha in seq:
                        order.update(sha.encode())
        require(order.hexdigest() == run["order"], "changed order")
    result = {}
    for factor in FACTORS:
        modes = {}
        for kind in KINDS:
            rows = {}
            for name in io.SIZES:
                d = io.images(builds[name])
                comparisons = {}
                for method in ("plain", "ten", "wide"):
                    left, right = d[method + "-" + kind], d["learned-" + kind]
                    trials = []
                    for run in data:
                        raw = run["cases"][str(factor)][name]
                        if all(type(v) == int for v in raw[left] + raw[right]):
                            trials.append(
                                study.compare({"reference": raw[left], "learned": raw[right]}, "reference")
                            )
                        else:
                            trials.append({"ratio": None, "faster": 0, "win": False})
                    comparisons[method] = trials
                rows[name] = comparisons
            winners = [
                n
                for n in io.SIZES
                if groups[n] != "dependent" and all(x["win"] for m in ("plain", "ten") for x in rows[n][m])
            ]
            complete = sorted(
                g
                for g in set(groups.values())
                if g != "dependent" and all(n in winners for n, h in groups.items() if g == h)
            )
            modes[kind] = {
                "rows": rows,
                "wins": winners,
                "complete": complete,
                "passed": len(winners) >= 4 and len(complete) >= 2,
            }
        result[str(factor)] = modes
    return {"calls": calls, "errors": errors, "results": result}


def pack(root, codecs, out):
    data = [read(root / f"scale-{lane}.json") for lane in (0, 1)]
    stats = check(data, codecs)
    with out.open("xb") as f:
        f.write(replication.compress(data))
    require(chain_trials.archive(out) == data, "different scale archive")
    return stats


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--builds", type=Path)
    p.add_argument("--codecs", type=Path, default=io.ARCHIVE)
    p.add_argument("--archive", type=Path, default=ARCHIVE)
    args = p.parse_args()
    reference = chain_trials.archive(args.codecs)
    io.check(reference, chain_trials.archive(io.forward.ARCHIVE))
    if args.builds:
        require(
            args.archive != ARCHIVE and read(args.builds / "builds.json") == reference["builds"],
            "supply a fresh archive and matched builds",
        )
        for lane, run in enumerate(reference["runs"]):
            measure(args.builds, lane, run["cpu"])
        summary = pack(args.builds, reference, args.archive)
    else:
        summary = check(chain_trials.archive(args.archive), reference)
    print(summary["calls"], "runs", len(summary["errors"]), "failures")
    for size, groups in summary["results"].items():
        for kind, data in groups.items():
            print(size, kind, data["wins"], data["passed"])


if __name__ == "__main__":
    main()
