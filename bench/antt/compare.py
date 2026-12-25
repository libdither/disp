#!/usr/bin/env python
"""Interleave cold Disp roots with one-thread AnTT checks on the same CPU."""

from __future__ import annotations

import argparse
import csv
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile

from corpus import DEFAULT_CASES, numeral, revisions
from run import DEFAULT_DISP, ROOT, fresh, measure, record, sha256_file

CORE_MATH = {1: "(λ N s z. s z)", 2: "n2", 3: "n3", 5: "n5", 10: "n10", "alt": "n10b",
             "mul": "(mul {} {})", "add": "(add {} {})"}
TIMINGS = re.compile(r": ([\d.]+) ms wall — prepared in ([\d.]+) ms; checked in ([\d.]+) ms by (\d+) thread")


def upstream(source: Path, case: str) -> str:
    workload = source / "bench/workload"
    kind, _, size = case.partition(":")
    if kind in ("nat", "list"):
        return (workload / f"{kind.title()}.core.antt").read_text()
    if kind in ("fan", "copies"):
        args = ["List.core.antt", size] if kind == "copies" else [size]
        return subprocess.check_output([sys.executable, "-B", f"gen/{kind}.py", *args],
                                       text=True, cwd=workload, timeout=30)

    prelude = (source / "bench/cross/conv_eval.prelude.core.antt").read_text()
    a, b = (numeral(int(size), alt, CORE_MATH) for alt in (False, True))
    if kind == "natconv":
        sort, lhs, rhs, witness = "{3} Nat", a, b, a
    elif kind == "treeconv":
        sort, lhs, rhs = "{2} Tree", f"(fullTree {a})", f"(fullTree {b})"
        witness = lhs
    elif kind == "forcetree":
        sort, lhs, rhs, witness = "{1} Bool", f"(forceTree (fullTree {a}))", "true", "true"
    else:
        raise ValueError(f"unknown workload {case}")
    return f"{prelude}\n{kind} : Eq {sort} {lhs} {rhs}\n{kind} = refl {sort} {witness}\n"


def antt_profile(case: str, out: str, err: str) -> dict:
    summary = TIMINGS.search(err)
    rows = list(csv.DictReader(out.splitlines(), delimiter="\t", quoting=csv.QUOTE_NONE))
    if not rows or not summary or int(summary[4]) != 1:
        raise ValueError("missing one-thread AnTT timing summary or item rows")
    reads = {row["name"]: int(row["body_reads"]) for row in rows}
    if len(reads) != len(rows):
        raise ValueError("duplicate admission")
    kind, _, size = case.partition(":")
    if kind == "fan":
        n = int(size)
        if (len(rows) != n + 3 or reads.get("all") != n + 1
                or any(reads.get(f"step{i}") != 1 for i in range(n))):
            raise ValueError("incorrect Fan membership or body reads")
    if kind in ("nat", "list", "copies"):
        expected = 57 if kind == "nat" else 139 * int(size or 1)
        if len(rows) != expected:
            raise ValueError(f"expected {expected} AnTT items, got {len(rows)}")
    elif kind != "fan" and rows[-1]["name"] != kind:
        raise ValueError("missing conversion case")
    return dict(members=len(rows), load_s=float(summary[1]) / 1000, prepare_s=float(summary[2]) / 1000,
                check_s=float(summary[3]) / 1000, steps=sum(int(row["steps"]) for row in rows),
                body_reads=reads, interface_reads=sum(int(row["interface_reads"]) for row in rows),
                target=dict(name=rows[-1]["name"], check_ms=int(rows[-1]["micros"]) / 1000))


def check_antt(args, case: str, path: Path) -> dict:
    result = measure(args, [args.antt, "check", "--timings", "--no-cache", "-j", "1", path])
    rc = result["rc"]
    row = dict(rc=rc, wall_s=result["wall_ns"] / 1e9, peak_rss_mb=result["peak_rss_mb"],
               source_sha256=sha256_file(path), ok=False)
    if rc:
        row["verdict"] = {124: "timeout", 137: "killed", -9: "killed"}.get(rc, "error")
    else:
        try:
            return dict(row, **antt_profile(case, result["out"], result["err"]), verdict="accept", ok=True)
        except (ValueError, TypeError, KeyError) as error:
            row.update(verdict="error", error=str(error))
    return dict(row, tail=result["err"].splitlines()[-4:])


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--antt", type=Path, required=True, help="AnTT executable")
    parser.add_argument("--source", type=Path, required=True, help="trusted AnTT checkout containing bench/")
    parser.add_argument("--disp", type=Path, default=DEFAULT_DISP)
    parser.add_argument("--root", type=Path, default=ROOT)
    parser.add_argument("--case", action="append")
    parser.add_argument("--repeat", type=int, default=2, help="alternating pairs per case")
    parser.add_argument("--timeout", type=int, default=120, help="seconds per process")
    parser.add_argument("--mem-max", default="3G")
    parser.add_argument("--policy", default=os.environ.get("DISP_PROOF_POLICY", ""))
    parser.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    args = parser.parse_args()
    args.disp, args.antt = args.disp.resolve(), args.antt.resolve()
    args.root, args.source = args.root.resolve(), args.source.resolve()
    for exe in (args.disp, args.antt):
        if not exe.is_file() or not os.access(exe, os.X_OK):
            parser.error(f"no executable at {exe}")
    if min(args.repeat, args.timeout) < 1 or args.cpu not in os.sched_getaffinity(0):
        parser.error("need positive repeat and timeout and an available CPU")
    os.sched_setaffinity(0, {args.cpu})
    try:
        cases = [(case, revisions(case)["base"], upstream(args.source, case)) for case in args.case or DEFAULT_CASES]
    except (ValueError, OSError, subprocess.SubprocessError) as exc:
        parser.error(str(exc))
    hashes = {"disp": sha256_file(args.disp), "antt": sha256_file(args.antt)}
    ok = True
    with tempfile.TemporaryDirectory(prefix="disp-compare-") as tmp:
        path, other, cache = (Path(tmp) / name for name in ("Root.test.disp", "Root.core.antt", "cache"))
        cache.mkdir()
        for trial in range(1, args.repeat + 1):
            for case, base, core in cases:
                path.write_text(base.source)
                other.write_text(core)
                for system in (("antt", "disp") if trial % 2 else ("disp", "antt")):
                    row = (check_antt(args, case, other) if system == "antt"
                           else record(case, "base", base, path, fresh(args, path, cache, True)))
                    ok &= row["ok"]
                    print(json.dumps(dict(row, system=system, mode="cold", trial=trial, cpu=args.cpu,
                                          compiler_sha256=hashes[system], case=case, timeout_s=args.timeout,
                                          mem_max=args.mem_max, policy=args.policy if system == "disp" else None)),
                          flush=True)
    return int(not ok)


if __name__ == "__main__":
    sys.exit(main())
