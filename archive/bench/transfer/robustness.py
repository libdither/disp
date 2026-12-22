#!/usr/bin/env python
"""Secondary checks on the same programs. No new transfer credit.

Materialize the event streams and simulate them directly, independently of
the arithmetic oracles. Change all the arguments, including tree shapes,
trailers, budgets and initial state. Then make both first-match queries
scan the full stream, holding input size and event count fixed.
"""

import argparse
import hashlib
import os
from pathlib import Path
from random import Random

import audit
import chain_trials as trials
import replication
import small_trees
import study
from study import HERE, digest, read, require, save
from trees import Case, encode, nat, nats, sequence
from windows.cases import TASKS

ARCHIVE = HERE / "results/robustness.json.gz"
TUPLES = HERE / "results/tuples.json.gz"
N = 64
MATCHES = ("priority_job", "solo")
FAMILY = {name: family for family, names in TASKS.items() for name, _ in names}


def items(xs):
    out = []
    while xs:
        x, xs = xs
        out.append(x)
    return out


def count(n):
    return len(items(n))


def flag(bit):
    return None if bit else (None,)


def simulate(name, args):
    a, b, c, *tail = args
    if FAMILY[name] == "queue":
        jobs = items(a)
        events = []
        while jobs:
            events.extend(jobs)
            jobs.pop(0)
        events += [nat(3), *items(b)]
        if name == "priority_job":
            return next((x for x in events if x in (nat(1), nat(2))), c)
        if name == "batch_credit":
            coupons = tail[0]
            for job in events + [nat(3)] * 2 + items(c):
                if not job and coupons:
                    coupons = coupons[1]
            return coupons
        light = not c
        for job in events:
            if name == "before_break" and job == nat(3):
                break
            if name == "before_break" or job == nat(1):
                light = not light
        return flag(light)
    if FAMILY[name] == "score":
        notes = items(a)
        events = []
        for cue in items(b):
            if cue:
                events.extend(notes)
        events += [(None,), *items(c)]
        if name == "solo":
            return next((x[1] for x in events if x and len(x) == 2), tail[0])
        if name == "measures":
            bit = True
            for _ in zip(*[iter(events)] * 2, strict=False):
                bit = not bit
            return flag(bit)
        if name == "accents":
            bit = False
            for note in events + [None] + items(tail[0]):
                if note and len(note) == 1:
                    bit = not bit
            return flag(bit)
        left, right = False, True
        for note in events:
            if note:
                right = not right
            else:
                left = not left
        return flag(left), flag(right)
    periods = [*range(count(a), 0, -1), count(b), 3]
    if name == "deadline":
        periods += [count(c), 1]
        left = tail[0]
        for length in periods:
            for _ in range(length):
                if left:
                    left = left[1]
        return left
    phase = c
    on, half = not c, False
    for length in periods:
        for _ in range(length):
            if name == "clockwise":
                phase = ((None,), (None, None), None)[len(phase or ())]
            else:
                if name == "odd_tick" or half:
                    on = not on
                half = not half
    return phase if name == "clockwise" else flag(on)


def examples(case):
    rng = Random(f"{study.SEED}/simulation/{case.name}")

    def tree(depth=4):
        k = rng.randrange(3) if depth else 0
        return tuple(tree(depth - 1) for _ in range(k)) if k else None

    def sample(kind):
        return sequence(tree() if kind == "tree" else nat(rng.randrange(7)) for _ in range(rng.randrange(13)))

    name = case.name
    seen = set()
    while len(seen) < N:
        if FAMILY[name] == "queue":
            args = sample("nat"), sample("nat")
            if name == "batch_credit":
                args += sample("nat"), sample("tree")
            else:
                args += (nat(rng.randrange(6)) if name == "priority_job" else flag(rng.randrange(2)),)
        elif FAMILY[name] == "score":
            args = sample("tree"), sample("tree"), sample("tree")
            if name in ("accents", "solo"):
                args += (tree() if name == "solo" else sample("tree"),)
        else:
            args = nat(rng.randrange(32)), nat(rng.randrange(13))
            if name == "deadline":
                args += nat(rng.randrange(19)), nat(rng.randrange(512))
            else:
                args += (tree() if name == "clockwise" else flag(rng.randrange(2)),)
        payload = b"".join(map(encode, args))
        if payload not in seen:
            seen.add(payload)
            yield payload, encode(simulate(name, args))


def challenge(case):
    n, original, _ = case.workloads[-1]
    xs, *others = original
    if case.name == "priority_job":
        # Preserve job count, overhead and total unary payload, with no 1s or 2s.
        total = sum(map(count, items(xs) + items(others[0])))
        threes, ones = divmod(total, 3)
        jobs = [4] * ones + [3] * (threes - ones) + [0] * (n - threes)
        require(len(jobs) == n, "changed job count")
        args = nats(jobs), nats([0] * count(others[0])), others[-1]
    else:

        def unbranched(x):
            out = None
            for _ in range(len(encode(x)) - 1):
                out = (out,)
            return out

        args = sequence(map(unbranched, items(xs))), *others
    require(sum(len(encode(x)) for x in original) == sum(len(encode(x)) for x in args), "changed byte count")
    require(encode(simulate(case.name, args)) == encode(args[-1]), "miss should return the default")
    return Case(case.name, case.group, case.description, [], [(n, args, args[-1])])


def paths(args, name):
    paths = {k: args.subjects / name / k for k in (*study.MODES, "prior")}
    for k in ("partial", "earlier"):
        paths[k] = getattr(args, k) / name / "learned"
    return paths


def tuples(case, builds, files=None):
    """Compare raw tree arguments, including inputs outside the high-level types."""
    arity = len(case.checks[0][0])
    payloads = list(small_trees.arguments(arity, 9))
    require(len(set(payloads)) == len(payloads) == {3: 814, 4: 588}[arity], "wrong input domain")
    images = {b["elf"]: m for m, b in builds.items()}
    result = {
        "arity": arity,
        "inputs": len(payloads),
        "input_hash": audit.sha(b"".join(payloads)),
        "executions": len(payloads) * 2 * len(images),
    }
    if files is None:
        return result
    for mode, b in builds.items():
        require(digest(files[mode] / "run") == b["elf"], "wrong executable")
    original = builds["plain"]["elf"]
    outputs = {key: hashlib.sha256() for key in images}
    for payload in payloads:
        try:
            answer = study.invoke([files["plain"] / "run"], 45, payload)[0]
            require(encode(small_trees.parse_tree(iter(answer))) == answer, "invalid reference output")
            for image, mode in images.items():
                exe = files[mode] / "run"
                actual = answer if image == original else study.invoke([exe], 45, payload)[0]
                require(actual == answer, f"{mode} differs from ordinary compilation")
                outputs[image].update(actual)
                study.execute(exe, payload, actual, True)
        except Exception as error:
            raise ValueError(f"{case.name} on {payload.hex()}") from error
    return {**result, "outputs": {k: h.hexdigest() for k, h in outputs.items()}}


def check_tuples(records, reference):
    require(records.keys() == reference["cases"].keys(), "incomplete tree comparison")
    count = runs = 0
    for case in trials.subjects("windows"):
        builds = reference["cases"][case.name]["builds"]
        row = records[case.name]
        outputs = row["outputs"]
        meta = tuples(case, builds)
        require(row == {**meta, "outputs": outputs}, "different tree inputs")
        require(set(outputs) == {b["elf"] for b in builds.values()}, "missing binary")
        require(
            len(set(outputs.values())) == 1 and all(map(audit.valid_digest, outputs.values())),
            "outputs differ",
        )
        count += row["inputs"]
        runs += row["executions"]
    return {"inputs": count, "executions": runs}


def check_inputs(case, builds, executables=None):
    for args, expected in case.checks + [(x, y) for _, x, y in case.workloads]:
        require(encode(simulate(case.name, args)) == encode(expected), "independent oracle mismatch")
    hashes = {b["elf"]: m for m, b in builds.items()}
    if executables:
        for sha, mode in hashes.items():
            require(digest(executables[mode] / "run") == sha, "wrong executable")
    log = hashlib.sha256()
    for payload, out in examples(case):
        log.update(payload)
        log.update(out)
        if executables:
            for mode in hashes.values():
                for instrumented in (False, True):
                    study.execute(executables[mode] / "run", payload, out, instrumented)
    return {"digest": log.hexdigest(), "binaries": sorted(hashes), "runs": 2 * N * len(hashes)}


def collect(args):
    data = {}
    timing = args.cpu is not None
    if timing:
        os.sched_setaffinity(0, {args.cpu})
    for case in trials.subjects("windows"):
        if timing and case.name not in MATCHES:
            continue
        files = paths(args, case.name)
        builds = {k: read(p / "build.json") for k, p in files.items()}
        if timing:
            row = {"builds": builds, "group": case.group, "description": case.description}
            trials.run_case(files, challenge(case), row, args.cpu)
        else:
            row = check_inputs(case, builds, files)
        data[case.name] = row
        print(case.name, row.get("runs") or row["binaries"], flush=True)
    save(args.out, {"affinity": args.cpu, "cases": data})


def check(data, primary):
    inputs, *runs = data
    cases = {c.name: c for c in trials.subjects("windows")}
    require(inputs["affinity"] is None and set(inputs["cases"]) == set(cases), "missing simulation")
    for name, c in cases.items():
        require(
            check_inputs(c, primary[0]["cases"][name]["builds"]) == inputs["cases"][name],
            "different simulation",
        )
    for run, source in zip(runs, primary, strict=True):
        require(run["affinity"] == source["affinity"] and set(run["cases"]) == set(MATCHES), "wrong control")
        for name, row in run["cases"].items():
            ref = source["cases"][name]
            require(row["builds"] == ref["builds"] and "samples" in row, "changed executable")
            audit.verify_case(row, challenge(cases[name]), source)
            trials.check_rotation(row, name, run["affinity"])
            require(
                row["samples"][ref["large"]]["input_hash"] != ref["samples"][ref["large"]]["input_hash"],
                "unchanged input",
            )
    return sum(v["runs"] for v in inputs["cases"].values())


def main():
    p = argparse.ArgumentParser(description=__doc__)
    a = p.add_mutually_exclusive_group()
    a.add_argument("--subjects", type=Path)
    a.add_argument("--pack", type=Path, nargs=3, metavar=("CHECKS", "FIRST", "SECOND"))
    a.add_argument("--archive", type=Path)
    p.add_argument("--earlier", type=Path)
    p.add_argument("--partial", type=Path)
    p.add_argument("--cpu", type=int, help="time no-match cases instead of running simulations")
    p.add_argument("--tuples", action="store_true", help="compare all raw argument tuples up to nine nodes")
    p.add_argument("--windows", type=Path, default=trials.WINDOWS)
    p.add_argument("--out", type=Path)
    args = p.parse_args()
    if bool(args.subjects) != bool(args.earlier and args.partial) or bool(args.pack or args.subjects) != bool(
        args.out
    ):
        p.error("use --subjects with both comparison directories and --out, or --pack with --out")
    if args.tuples:
        if args.pack or args.cpu is not None:
            p.error("--tuples requires a separate run")
        reference = trials.archive(args.windows)[0]
        if args.subjects:
            records = {}
            for case in trials.subjects("windows"):
                builds = reference["cases"][case.name]["builds"]
                records[case.name] = tuples(case, builds, paths(args, case.name))
                print(case.name, records[case.name]["executions"], flush=True)
        else:
            records = trials.archive(args.archive or TUPLES)
        print(check_tuples(records, reference))
        if args.subjects:
            with args.out.open("xb") as stream:
                stream.write(replication.compress(records))
            require(trials.archive(args.out) == records, "changed tree comparison")
        return
    if args.subjects:
        collect(args)
        return
    data = [read(path) for path in args.pack] if args.pack else trials.archive(args.archive or ARCHIVE)
    primary = trials.archive(args.windows)
    trials.check(primary)
    print(check(data, primary), "randomized runs")
    for report in data[1:]:
        for name, row in report["cases"].items():
            print(
                report["affinity"],
                name,
                {m: [audit.comparison(row, k, m) for k in ("four", "earlier")] for m in ("ticks", "wall_ns")},
            )
    if args.pack:
        with args.out.open("xb") as f:
            f.write(replication.compress(data))
        require(trials.archive(args.out) == data, "changed archive")


if __name__ == "__main__":
    main()
