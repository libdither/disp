#!/usr/bin/env python
"""Compare ranked equations, a structural heuristic and the native discovery order."""

from __future__ import annotations

import argparse
from copy import copy
from itertools import permutations
import json
import math
import os
from pathlib import Path
import re
from statistics import median
import subprocess

import rank
from run import CAPPED, ID, ROOT, read_object, run, sha256_file

COHORTS = {
    "frames": ("bench/proposals/frames.disp:frame", "bench/proposals/frames.disp:block",
               "test/fixtures/optimizer/pattern_end.disp:pattern_end"),
    "reverse": tuple("bench/proposals/reverse.disp:" + name for name in ("packet", "batch", "push")),
    "duplicate": tuple("bench/proposals/duplicate.disp:" + name for name in ("backwards", "marked", "selected")),
}


def structural(key):
    """Prefer unchanged variable order and operator counts, then right association."""
    left, right = key[:3].replace("a", "oab"), key[3:]
    variables = lambda s: [v for v in s if v in "abc"]
    return variables(left) != variables(right), sorted(left) != sorted(right), right[1] not in "abc", key


def interleave(keys):
    """Keep the six simple equations tried first by Schema.order in the running."""
    simple = ["sacs" + a + "s" + b + c for a, b, c in permutations("abc")]
    starts = [key for pair in zip(simple, keys) for key in pair]
    return list(dict.fromkeys(starts + keys))


def orders(report, fuel, mixed=False):
    candidates = {key: (left, right) for key, left, right in rank.candidates()}
    if not 1 <= fuel <= len(candidates):
        raise ValueError("invalid equation budget")
    structure = sorted(candidates, key=structural)
    comparison = {"local": [], "structure": structure[:fuel]}
    if mixed:
        comparison["mixed_structure"] = interleave(structure)[:fuel]
    if report is None:
        return comparison
    rows = report["ranking"]
    keys = [row["key"] for row in rows]
    scores = [row["logp"] for row in rows]
    if (len(keys) != len(candidates) or set(keys) != set(candidates)
            or not all(math.isfinite(x) for x in scores) or sorted(scores, reverse=True) != scores
            or not all(candidates[r["key"]] == (r["left"], r["right"]) for r in rows)):
        raise ValueError("invalid ranking or budget")
    comparison["model"] = keys[:fuel]
    if mixed:
        comparison["mixed_model"] = interleave(keys)[:fuel]
    return comparison


def fields(text):
    pairs = [s.split("=", 1) for s in text.split()]
    result = dict(pairs)
    if len(result) != len(pairs) or not re.fullmatch(ID, result["program"]):
        raise ValueError("invalid program report")
    return result


def approved_law(train, validate, hints):
    """Mirror LawStore's speed gate for this one-pair ledger and check the native receipt."""
    law = train["law"]
    faster = all(0 < 6 * int(row["after"]) <= 5 * int(row["before"]) for row in (train, validate))
    approved = law if law != "-" and validate["law"] == law and faster else None
    if hints != ([f"{train['feature']}={law}"] if approved else []):
        raise ValueError("active hints disagree with measured training and validation")
    return approved


def transferred(arm, control):
    """Credit only an approved equation that a one-attempt search without hints missed."""
    result = arm["heldout"]
    if result["program"] != control["program"]:
        raise ValueError("control program differs from held-out program")
    return (result["graph"] != result["program"] and result["law"] == arm["approved"]
            and control["graph"] == control["program"])


def tree(values):
    return b"".join(b"\x02" + b"\x02\x00" * x + b"\0" for x in values) + b"\0"


def example(n, case="frames"):
    frame, data, tail = [2, 1], [x % 4 for x in range(n)], [3]
    if case == "duplicate":
        rows = [[x, (x + 1) % 4] for x in data]
        mask = [i % 3 for i in range(n)]
        packed = b"".join(b"\x02" + tree(row) for row in rows) + b"\0"
        values = [x for row, take in zip(rows, mask) if take for x in (*row, 0) for _ in range(2)]
        return packed + tree(mask) + tree(tail), tree(values + tail)
    payload = tree(frame) + tree(data) + tree(tail)
    span = [v for x in data for v in (*frame, x)] + frame
    expected = tree((span[::-1] if case == "reverse" else span + [0, 0]) + tail)
    return payload, expected


def measure(args, programs):
    results = {}
    for n in (0, 16, 160, 1024):
        payload, expected = example(n, args.case)
        samples = {name: [] for name in programs}
        for i in range(args.samples):
            order = list(programs) if i % 2 == 0 else list(reversed(programs))
            for name in order:
                env = dict(os.environ, DISP_MEM_MAX=args.mem_max, DISP_SWAP_MAX="192M", DISP_TIMEOUT="0")
                out = subprocess.run([CAPPED, "timeout", "15", programs[name], "--cycles"],
                                     env=env, input=payload, capture_output=True, check=True).stdout
                cycles, output = out.split(b"\n", 1)
                if output != expected or int(cycles) <= 0:
                    raise ValueError(f"bad result on {name} at {n}")
                samples[name].append(int(cycles))
        results[n] = {k: dict(median=median(v), cycles=v) for k, v in samples.items()}
    return results


def learn(args, directory, keys):
    directory.mkdir(parents=True, exist_ok=False)
    train_target, valid_target, _ = COHORTS[args.case]
    options = ["--derive", f"--train-target={train_target}", f"--validation-target={valid_target}",
               *(f"--law={key}" for key in keys)]
    out, wall_ns = run(args, directory, options)
    train, validate, receipt = out.splitlines()
    a, b = fields(train.removeprefix("train ")), fields(validate.removeprefix("validate "))
    pointer = (directory / "equations").read_text().strip()
    ledger = read_object(directory, "derived-equations-v1", pointer).decode().splitlines()
    if (receipt.split()[:2] != [f"equations={pointer}", "examples=2"] or len(ledger) != 2
            or a["program"] == b["program"] or int(a["attempts"]) != args.fuel or b["attempts"] != "1"):
        raise ValueError("unmatched training or validation")
    for phase, row in (("train", a), ("validate", b)):
        expected = " ".join([phase, *(row[k] for k in ("program", "feature", "law", "before", "after"))])
        if expected not in ledger or (row["law"] != "-" and
                (int(row["valid"]) < 1 or (keys and row["law"] not in keys))):
            raise ValueError("ledger does not match proposals or measurements")
    approved = approved_law(a, b, receipt.split()[2:])
    return dict(keys=keys, train=a, validate=b, approved=approved, receipt=receipt, wall_ns=wall_ns)


def ledger_id(directory):
    pointer = directory / "equations"
    return pointer.read_text().strip() if pointer.exists() else "-"


def apply(args, directory, fuel):
    options = copy(args)
    options.fuel = fuel
    path = directory / f"heldout-{fuel}"
    pointer = ledger_id(directory)
    out, wall_ns = run(options, directory, ["--derive", f"--target={COHORTS[args.case][2]}", f"--out={path}"])
    result = fields(out.strip())
    if result["state"] != pointer or ledger_id(directory) != pointer:
        raise ValueError("replay changed the ledger")
    if pointer != "-":
        read_object(directory, "derived-equations-v1", pointer)
    if not re.fullmatch(ID, result["graph"]) or int(result["attempts"]) != fuel:
        raise ValueError("unexpected held-out graph or attempt budget")
    if result["graph"] != result["program"] and (fuel == 0 or result["valid"] != "1" or result["rank"] != "1"
            or result["law"] == "-" or int(result["proof_ops"]) < 1):
        raise ValueError("missing fresh proof on held-out program")
    return path, dict(result, wall_ns=wall_ns, sha256=sha256_file(path))


def trial(args, order, index):
    work = args.store / str(index)
    arms = {name: learn(args, work / name, order[name]) for name in order}
    programs = {}
    empty = work / "empty"
    empty.mkdir()
    programs["original"], baseline = apply(args, empty, 0)
    programs["no_hint"], control = apply(args, empty, 1)
    for name, arm in arms.items():
        path, result = apply(args, work / name, 1)
        programs[name] = path
        arm["heldout"] = result
        arm["transferred"] = transferred(arm, control)
        ids = [arm[key]["program"] for key in ("train", "validate", "heldout")]
        if len(set(ids)) != 3 or ids != [arms["local"][key]["program"] for key in ("train", "validate")] + [baseline["program"]]:
            raise ValueError("unexpected cohort overlap or mismatch")
    return dict(trial=index, arms=arms, baseline=baseline, no_hint=control, heldout=measure(args, programs))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--disp", type=Path, required=True)
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument("--store", type=Path, required=True)
    parser.add_argument("--case", choices=COHORTS, help="defaults to the ranking's case, otherwise frames")
    parser.add_argument("--ranking", type=Path, help="add an offline rank.py report to the CPU controls")
    parser.add_argument("--mixed", action="store_true", help="also interleave each ranking with the native prior")
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    parser.add_argument("--fuel", type=int, default=6)
    parser.add_argument("--timeout", type=int, default=360)
    parser.add_argument("--mem-max", default="3G")
    parser.add_argument("--repeat", type=int, default=2)
    parser.add_argument("--samples", type=int, default=10)
    args = parser.parse_args()
    if args.cpu not in os.sched_getaffinity(0) or min(args.repeat, args.samples) < 1 or not 5 < args.timeout <= 86405:
        parser.error("invalid CPU, repeat, sample count or timeout")
    os.sched_setaffinity(0, {args.cpu})
    args.disp, args.root, args.store = args.disp.resolve(), args.root.resolve(), args.store.resolve()
    report = json.loads(args.ranking.read_text()) if args.ranking else None
    args.case = args.case or (report["case"] if report else "frames")
    info = dict(case=args.case, cpu=args.cpu, fuel=args.fuel, executable=sha256_file(args.disp))
    if report is not None:
        if args.case not in COHORTS or report["case"] != args.case or report["prompt"] != rank.prompt(args.case):
            parser.error("ranking must match the training prompt")
        info.update(ranking=sha256_file(args.ranking), model=report["model"],
                    setup_ns=report["setup_ns"], inference_ns=report["inference_ns"])
    order = orders(report, args.fuel, args.mixed)
    for index in range(1, args.repeat+1):
        print(json.dumps(dict(info, **trial(args, order, index))), flush=True)
        order = dict(reversed(list(order.items())))


if __name__ == "__main__":
    main()
