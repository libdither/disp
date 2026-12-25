#!/usr/bin/env python
"""Measure verified Disp roots as fresh processes and as edits in one native --stdin session."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import subprocess
import sys
import tempfile
from collections.abc import Iterator
from pathlib import Path
from time import perf_counter_ns

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from corpus import DEFAULT_CASES, PRELUDE, Revision, revisions
from perf import CAPPED, DEFAULT_DISP, parse_stderr_telemetry, sha256_file
from proof_bench import VerifySession

MODES = ("cold", "cached", "warm")


def plan(variants: dict[str, Revision], mode: str, fresh_edits: bool) -> list[tuple[str, Revision]]:
    base = variants["base"]
    requests = [("base", base)]
    if mode == "warm":
        requests.append(("unchanged", base))
    if mode == "warm" or fresh_edits:
        for name, edit in variants.items():
            if name != "base":
                requests.append((name, edit))
                if mode == "warm":
                    requests.append((f"restore-{name}", base))
    return requests


def profile(path: Path, lines: list[str], target: str) -> dict:
    """Keep the root's complete dependency counts, including declarations outside perf's top ten."""
    tags = tuple(f"{tag} {path} " for tag in ("verify_ns", "verify_edges_ns", "verify_reuse"))
    root = [line for line in lines if line.startswith(tags)]
    totals = parse_stderr_telemetry(root)
    deps = {}
    target_row = None
    for line in root:
        if line.startswith("verify_edges_ns "):
            fields = line.rsplit(" ", 3)
            if len(fields) != 4 or not all(v.isdecimal() for v in fields[1:]):
                raise ValueError(f"malformed edge profile: {line}")
        if not line.startswith("verify_ns "):
            continue
        fields = line.rsplit(" ", 8)
        if len(fields) != 9 or not all(v.isdecimal() for v in fields[2:8]):
            raise ValueError(f"malformed profile: {line}")
        name = fields[1]
        deps[name] = int(fields[6])
        if name == target:
            target_row = parse_stderr_telemetry([line])["top_decls"][0]
    if totals["stderr_tail"] or sum(line.startswith("verify_reuse ") for line in root) > 1:
        raise ValueError("malformed or repeated root reuse profile")
    return {
        "checked": totals["decls"], "checked_deps": sum(deps.values()), "deps": deps,
        "search_s": totals["search_s"], "check_s": totals["check_s"], "extra_s": totals["extra_s"],
        "edges_s": totals["edges_s"], "stages": totals["stage_counts"], "reuse": totals.get("reuse"),
        "target": target_row, "slowest": totals["top_decls"][0] if totals["top_decls"] else None,
    }


def check_profile(case: str, edit: str, rev: Revision, row: dict) -> str | None:
    names = rev.members
    deps = row["deps"]
    reuse = row["reuse"]
    if row["checked"] != len(deps) or list(deps) != [name for name in names if name in deps]:
        return "duplicate, unknown or out-of-order verified declaration"
    if reuse is not None and (
        reuse["checked"] != len(deps) or reuse["total"] != len(names)
        or reuse["reused"] + len(deps) != len(names)
        or reuse["prefix"] != (names.index(next(iter(deps))) if deps else len(names))
    ):
        return "inconsistent verify_reuse counts"
    if not rev.reject and (edit == "base" or not reuse) and list(deps) != names:
        return f"expected {len(names)} declarations in source order, checked {len(deps)}"
    if case.startswith("fan:"):
        width = int(case.split(":")[1])
        for name, count in deps.items():
            expected = {"fan_add": 0, "join": width}.get(name, 1)
            if count != expected:
                return f"{name} should have {expected} dependencies, got {count}"
    if case.startswith("copies:") and rev.reject is None:
        for name, count in deps.items():
            original = re.sub(r"_c\d+$", "", name)
            if original in deps and deps[original] != count:
                return f"{name} dependency count differs from {original}"
    return None


def check_parity(seen: dict, row: dict) -> str | None:
    """Compare identical inputs in either order. Reused declarations have no profile row."""
    outcome = row["verdict"], row.get("diagnostic")
    expected, deps = seen.setdefault(row["source_sha256"], (outcome, {}))
    if outcome != expected:
        return "verdict or diagnostic changed for identical source"
    for name, count in row["deps"].items():
        if name in deps and deps[name] != count:
            return f"{name} dependency count changed from {deps[name]} to {count} for identical source"
    deps.update(row["deps"])
    return None


def record(case: str, edit: str, rev: Revision, path: Path, result: dict) -> dict:
    lines = result["lines"]
    rc = result.get("rc", int(not result["ok"]))
    verdict = "accept" if result["ok"] else "error"
    diag = next((s for s in lines if s.startswith(f"FAIL {path}: kernel verification failed: ")), "")
    if rc in (-9, 137, 247):
        verdict = "killed"
    elif rc == 124:
        verdict = "timeout"
    elif "disp: evaluator stack limit" in lines:
        verdict = "stack_limit"
    elif rc == 1 and diag:
        verdict = "reject"
    expected = "reject" if rev.reject else "accept"
    row = {
        "edit": edit, "expected": expected, "verdict": verdict, "members": len(rev.members),
        "source_sha256": hashlib.sha256(rev.source.encode()).hexdigest(), "wall_s": result["wall_ns"] / 1e9,
    }
    if "rc" in result:
        row.update(rc=rc, peak_rss_mb=result["peak_rss_mb"])
    try:
        target = "join" if case.startswith("fan:") else rev.members[-1]
        row.update(profile(path, lines, target))
        problem = check_profile(case, edit, rev, row)
    except ValueError as exc:
        problem = str(exc)
    if verdict != expected:
        problem = f"expected {expected}, got {verdict}"
    elif rev.reject and not re.search(rf"kernel verification failed: {re.escape(rev.reject)}\b", diag):
        problem = f"expected kernel rejection at {rev.reject}"
    elif verdict == "accept" and not any(s.startswith(f"verify_edges_ns {path} ") for s in lines):
        problem = "missing root verification profile"
    elif result.get("tests_failed") or result.get("tests_passed"):
        problem = "workload unexpectedly executed tests"
    if diag:
        row["diagnostic"] = diag
    if problem:
        row.update(error=problem, tail=lines[-4:])
    row["ok"] = not problem
    return row


def measure(args, cmd: list, **environment) -> dict:
    """Use identical process boundaries and limits for both checkers."""
    env = dict(os.environ, DISP_MEM_MAX=args.mem_max, DISP_SWAP_MAX="256M", DISP_TIMEOUT="0", **environment)
    command = [CAPPED, "timeout", "--kill-after=5s", str(args.timeout), *cmd]
    with tempfile.TemporaryFile(mode="w+") as err:
        start = perf_counter_ns()
        with subprocess.Popen(command, cwd=args.root, env=env, stdout=subprocess.PIPE, stderr=err, text=True) as proc:
            out = proc.stdout.read()
            _, status, usage = os.wait4(proc.pid, 0)
            proc.returncode = os.waitstatus_to_exitcode(status)
        wall_ns = perf_counter_ns() - start
        err.seek(0)
        return {"rc": proc.returncode, "out": out, "err": err.read(), "wall_ns": wall_ns,
                "peak_rss_mb": round(usage.ru_maxrss / 1024, 1)}


def fresh(args, path: Path, cache: Path, cold: bool) -> dict:
    cmd = [args.disp, "test", "--verify", "--profile"]
    if args.policy:
        cmd.append(f"--proof-policy={args.policy}")
    result = measure(args, [*cmd, path], DISP_ROOT=str(args.root), DISP_MOD_CACHE_DIR=str(cache),
                     DISP_MOD_CACHE="0" if cold else "1")
    lines = result.pop("out").splitlines() + result.pop("err").splitlines()
    return dict(result, lines=lines, ok=result["rc"] == 0 and f"PASS {path} (0/0)" in lines)


def run_case(args, case: str, mode: str, path: Path, cache: Path,
             requests: list[tuple[str, Revision]]) -> Iterator[dict]:
    if mode != "warm":
        for edit, rev in requests:
            path.write_text(rev.source)
            yield record(case, edit, rev, path, fresh(args, path, cache, mode == "cold"))
        return

    rows = []
    session = VerifySession(args.disp, root=args.root, policy=args.policy, cache_dir=cache,
                            req_timeout_s=args.timeout, session_timeout_s=args.timeout * len(requests),
                            mem_max=args.mem_max)
    try:
        with session:
            for edit, rev in requests:
                path.write_text(rev.source)
                rows.append(record(case, edit, rev, path, session.request(path)))
    except (RuntimeError, OSError) as exc:
        verdict = "timeout" if isinstance(exc, TimeoutError) else "error"
        if getattr(getattr(session, "proc", None), "returncode", None) in (-9, 137, 247):
            verdict = "killed"
        elif "disp: evaluator stack limit" in str(exc):
            verdict = "stack_limit"
        if len(rows) == len(requests):
            rows.append({"edit": "close", "ok": False, "verdict": verdict, "error": str(exc)})
        for edit, rev in requests[len(rows):]:
            rows.append({"edit": edit, "ok": False, "members": len(rev.members), "verdict": verdict, "error": str(exc)})
            verdict = "not_run"
    for row in rows:
        yield {**row, "session_peak_rss_mb": session.peak_rss_mb}


def prime_cache(args, path: Path, cache: Path) -> dict | None:
    path.write_text(PRELUDE)
    prime = fresh(args, path, cache, False)
    if prime["ok"] and any(cache.glob("*.dag")) and any(
        re.search(r"^P\t0\t(?:.*/)?lib/surface\.disp$", meta.read_text(), re.MULTILINE)
        for meta in cache.glob("*.meta")
    ):
        return None
    return {"ok": False, "mode": "prime", "rc": prime["rc"], "tail": prime["lines"][-4:],
            "error": "could not prime the private cache for lib/surface.disp"}


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--disp", type=Path, default=DEFAULT_DISP, help="native executable")
    parser.add_argument("--root", type=Path, default=ROOT, help="source tree providing lib/ and core/")
    parser.add_argument("--case", action="append", help=f"repeatable, defaults to {', '.join(DEFAULT_CASES)}")
    parser.add_argument("--mode", choices=MODES, action="append", help="repeatable, defaults to all three")
    parser.add_argument("--fresh-edits", action="store_true", help="also check every edit in a fresh process")
    parser.add_argument("--repeat", type=int, default=1, help="repeat the whole matrix")
    parser.add_argument("--timeout", type=int, default=90, help="seconds per request")
    parser.add_argument("--mem-max", default="3G", help="systemd memory limit")
    parser.add_argument("--policy", default=os.environ.get("DISP_PROOF_POLICY", ""))
    args = parser.parse_args()
    args.disp, args.root = args.disp.resolve(), args.root.resolve()
    if not args.disp.is_file() or not os.access(args.disp, os.X_OK):
        parser.error(f"no executable at {args.disp}")
    if not (args.root / "lib/surface.disp").is_file():
        parser.error(f"missing lib/surface.disp in {args.root}")
    if min(args.repeat, args.timeout) < 1:
        parser.error("--repeat and --timeout must be positive")
    try:
        workloads = [(case, revisions(case)) for case in args.case or DEFAULT_CASES]
    except ValueError as exc:
        parser.error(str(exc))
    modes = args.mode or MODES
    meta = {
        "compiler": str(args.disp), "compiler_sha256": sha256_file(args.disp), "root": str(args.root),
        "policy": args.policy, "timeout_s": args.timeout, "mem_max": args.mem_max,
    }
    success = True
    with tempfile.TemporaryDirectory(prefix="disp-antt-") as tmp:
        path, cache = Path(tmp) / "root.test.disp", Path(tmp) / "cache"
        cache.mkdir()
        error = prime_cache(args, path, cache) if set(modes) & {"cached", "warm"} else None
        if error:
            print(json.dumps({**meta, **error}), flush=True)
            success = False
        for trial in range(1, args.repeat + 1):
            for case, variants in workloads:
                seen = {}
                for mode in modes:
                    sample = {**meta, "case": case, "mode": mode, "trial": trial}
                    requests = plan(variants, mode, args.fresh_edits)
                    if error and mode != "cold":
                        for edit, _ in requests:
                            print(json.dumps({**sample, "edit": edit, "ok": False, "verdict": "not_run",
                                              "error": error["error"]}), flush=True)
                        continue
                    for row in run_case(args, case, mode, path, cache, requests):
                        if row["ok"]:
                            problem = check_parity(seen, row)
                            if problem:
                                row.update(ok=False, error=problem)
                        success &= row["ok"]
                        print(json.dumps({**sample, **row}), flush=True)
    return int(not success)


if __name__ == "__main__":
    sys.exit(main())
