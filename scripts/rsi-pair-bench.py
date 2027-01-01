#!/usr/bin/env python
"""Alternating CPU-0 paired whole-compiler and cold-proof benchmark runner for Continuous RSI.

Supports:
  --baseline  Record single-compiler baselines into a perf.py-compatible JSONL log.
  --cand-disp Run alternating AB/BA paired trials pinned to CPU 0 (`taskset -c 0`), with
              isolated per-compiler `DISP_MOD_CACHE_DIR`, host-load gate, and optional
              A/A same-binary noise control.
"""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import shutil
from statistics import median
import subprocess
import sys
import tempfile
import time
from typing import Any

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from perf import DEFAULT_DISP, append_log, make_base_record, parse_stderr_telemetry

WORKLOADS: dict[str, dict[str, Any]] = {
    "std_load": {
        "kind": "disp_load",
        "path": "lib/std.disp",
        "mod_cache": False,
        "timeout_s": 120,
        "desc": "Cold whole-compiler load of lib/std.disp",
    },
    "domain_test_load": {
        "kind": "disp_test",
        "path": "lib/tests/domain.test.disp",
        "mod_cache": False,
        "timeout_s": 240,
        "desc": "Cold whole-compiler test of lib/tests/domain.test.disp",
    },
    "verdict_load": {
        "kind": "disp_load",
        "path": "lib/meta/verdict.disp",
        "mod_cache": False,
        "timeout_s": 120,
        "desc": "Cold whole-compiler load of lib/meta/verdict.disp",
    },
    "binding_filter_opt_cold": {
        "kind": "disp_verify",
        "path": "lib/frontend/binding_filter.opt.disp",
        "mod_cache": False,
        "timeout_s": 300,
        "desc": "Cold kernel verification of lib/frontend/binding_filter.opt.disp",
    },
    "antt_treeconv_15": {
        "kind": "antt",
        "case": "treeconv:15",
        "mod_cache": False,
        "timeout_s": 180,
        "desc": "Cold AnTT TreeConv 15 conversion proof",
    },
    "antt_fan_1024": {
        "kind": "antt",
        "case": "fan:1024",
        "mod_cache": False,
        "timeout_s": 180,
        "desc": "Cold AnTT Fan 1024 dependency fan-in proof",
    },
}


def build_cmd(disp: Path, spec: dict[str, Any], *, timeout_s: int, mem_max: str) -> tuple[list[str], dict[str, str]]:
    env = dict(os.environ, DISP_ROOT=str(ROOT))
    env["DISP_MOD_CACHE"] = "1" if spec.get("mod_cache") else "0"
    env["DISP_MEM_MAX"] = mem_max
    env["DISP_SWAP_MAX"] = "0"
    env["DISP_TIMEOUT"] = str(timeout_s)
    kind = spec["kind"]
    if kind == "disp_load":
        inner = [str(disp), spec["path"]]
    elif kind == "disp_test":
        inner = [str(disp), "test", "--profile", spec["path"]]
    elif kind == "disp_verify":
        inner = [str(disp), "test", "--verify", "--profile", spec["path"]]
    elif kind == "antt":
        inner = [
            sys.executable, str(ROOT / "bench/antt/run.py"),
            "--disp", str(disp), "--case", spec["case"], "--mode", "cold",
            "--timeout", str(timeout_s), "--mem-max", mem_max,
        ]
    else:
        raise ValueError(f"unknown workload kind: {kind}")

    pin = ["taskset", "-c", "0"] if shutil.which("taskset") else []
    if kind == "antt":
        return [*pin, *inner], env
    return [str(ROOT / "scripts/capped.sh"), *pin, *inner], env


def run_once(disp: Path, name: str, spec: dict[str, Any], *, cache_dir: Path, mem_max: str) -> dict[str, Any]:
    cmd, env = build_cmd(disp, spec, timeout_s=int(spec["timeout_s"]), mem_max=mem_max)
    env["DISP_MOD_CACHE_DIR"] = str(cache_dir)
    t0 = time.monotonic()
    proc = subprocess.Popen(cmd, cwd=ROOT, env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    out, err = proc.communicate()
    wall_s = time.monotonic() - t0
    telem = parse_stderr_telemetry(err.splitlines())
    ok = proc.returncode == 0
    if spec["kind"] == "antt" and ok:
        # Parse AnTT JSON output if available for exact verify timing.
        for ln in out.splitlines():
            s = ln.strip()
            if s.startswith("{"):
                try:
                    row = json.loads(s)
                    if row.get("edit") == "base":
                        ok = bool(row.get("ok"))
                        if row.get("wall_s"):
                            wall_s = float(row["wall_s"])
                except json.JSONDecodeError:
                    pass
    return {
        "ok": ok,
        "rc": proc.returncode,
        "wall_s": round(wall_s, 4),
        "verify": telem,
        "stderr_tail": err.splitlines()[-3:],
    }


def check_load(max_load: float, ignore_load: bool) -> float:
    try:
        load1 = round(os.getloadavg()[0], 2)
    except OSError:
        return 0.0
    if not ignore_load and load1 > max_load:
        raise SystemExit(f"refusing benchmark on loaded host: load1={load1} > max_load={max_load}")
    return load1


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--base-disp", type=Path, default=DEFAULT_DISP)
    ap.add_argument("--cand-disp", type=Path, help="Candidate compiler for paired AB/BA comparison")
    ap.add_argument("--baseline", action="store_true", help="Run single-compiler baseline instead of paired comparison")
    ap.add_argument("--only", default="", help="Comma-separated subset of workload names")
    ap.add_argument("--pairs", type=int, default=5, help="Alternating pair count (5 for screening, 10 for confirmation)")
    ap.add_argument("--aa-control", action="store_true", help="Run same-binary A/A noise check on first workload")
    ap.add_argument("--max-load", type=float, default=2.0, help="Max allowed 1-minute load average")
    ap.add_argument("--ignore-load", action="store_true", help="Proceed even when host load exceeds --max-load")
    ap.add_argument("--mem-max", default="5G")
    ap.add_argument("--log", type=Path, help="Append perf.py-compatible JSONL baseline/candidate records")
    ap.add_argument("--label", default="")
    ap.add_argument("--run-id", default="")
    ap.add_argument("--generation", type=int)
    args = ap.parse_args()

    if not args.baseline and args.cand_disp is None:
        ap.error("pass either --baseline or --cand-disp")

    names = [n.strip() for n in args.only.split(",") if n.strip()] if args.only else list(WORKLOADS)
    unknown = [n for n in names if n not in WORKLOADS]
    if unknown:
        ap.error(f"unknown workload(s): {', '.join(unknown)}")

    base_disp = args.base_disp.resolve()
    if not base_disp.is_file():
        raise SystemExit(f"base compiler not found: {base_disp}")
    cand_disp = args.cand_disp.resolve() if args.cand_disp else None
    if cand_disp is not None and not cand_disp.is_file():
        raise SystemExit(f"candidate compiler not found: {cand_disp}")

    load1 = check_load(args.max_load, args.ignore_load)
    summary: dict[str, Any] = {
        "mode": "baseline" if args.baseline else "paired",
        "host_load1": load1,
        "base_disp": str(base_disp),
        "cand_disp": str(cand_disp) if cand_disp else None,
        "pairs": args.pairs,
        "results": {},
    }

    with tempfile.TemporaryDirectory(prefix="disp-rsi-pair-") as td:
        cache_a = Path(td) / "cache-a"
        cache_b = Path(td) / "cache-b"
        cache_a.mkdir()
        cache_b.mkdir()

        if args.baseline:
            any_fail = False
            for name in names:
                spec = WORKLOADS[name]
                samples = []
                last = None
                for _ in range(max(1, args.pairs)):
                    last = run_once(base_disp, name, spec, cache_dir=cache_a, mem_max=args.mem_max)
                    if not last["ok"]:
                        any_fail = True
                        break
                    samples.append(last["wall_s"])
                med = round(median(samples), 4) if samples else None
                summary["results"][name] = {
                    "ok": bool(last and last["ok"]),
                    "median_s": med,
                    "samples_s": samples,
                    "rc": last["rc"] if last else 1,
                }
                if args.log and last:
                    rec = make_base_record(base_disp, args.label, "rsi_baseline", run_id=args.run_id, generation=args.generation)
                    rec["workload"] = name
                    rec["mod_cache"] = bool(spec.get("mod_cache"))
                    rec["ok"] = bool(last["ok"])
                    rec["rc"] = last["rc"]
                    rec["wall_s"] = med if med is not None else last["wall_s"]
                    rec["other_s"] = round(max(0.0, rec["wall_s"] - (last["verify"]["search_s"] + last["verify"]["check_s"])), 4)
                    rec["peak_rss_mb"] = 0.0
                    rec["verify"] = last["verify"]
                    rec["runtime"] = None
                    append_log(args.log, [rec])
            print(json.dumps(summary, indent=2))
            return 1 if any_fail else 0

        assert cand_disp is not None
        if args.aa_control and names:
            first = names[0]
            aa_a, aa_b = [], []
            for i in range(max(3, min(5, args.pairs))):
                r1 = run_once(base_disp, first, WORKLOADS[first], cache_dir=cache_a, mem_max=args.mem_max)
                r2 = run_once(base_disp, first, WORKLOADS[first], cache_dir=cache_b, mem_max=args.mem_max)
                if r1["ok"] and r2["ok"]:
                    aa_a.append(r1["wall_s"])
                    aa_b.append(r2["wall_s"])
            if aa_a and aa_b:
                ma, mb = median(aa_a), median(aa_b)
                summary["aa_control"] = {
                    "workload": first,
                    "median_a_s": round(ma, 4),
                    "median_b_s": round(mb, 4),
                    "noise_pct": round(100.0 * abs(mb - ma) / max(ma, 1e-6), 2),
                }

        any_fail = False
        for name in names:
            spec = WORKLOADS[name]
            base_s: list[float] = []
            cand_s: list[float] = []
            wins = 0
            ok_all = True
            last_cand = None
            for i in range(args.pairs):
                if i % 2 == 0:
                    rb = run_once(base_disp, name, spec, cache_dir=cache_a, mem_max=args.mem_max)
                    rc = run_once(cand_disp, name, spec, cache_dir=cache_b, mem_max=args.mem_max)
                else:
                    rc = run_once(cand_disp, name, spec, cache_dir=cache_b, mem_max=args.mem_max)
                    rb = run_once(base_disp, name, spec, cache_dir=cache_a, mem_max=args.mem_max)
                last_cand = rc
                if not rb["ok"] or not rc["ok"]:
                    ok_all = False
                    any_fail = True
                    break
                base_s.append(rb["wall_s"])
                cand_s.append(rc["wall_s"])
                if rc["wall_s"] < rb["wall_s"]:
                    wins += 1
            if ok_all and base_s:
                mb = median(base_s)
                mc = median(cand_s)
                delta_pct = round(100.0 * (mc - mb) / max(mb, 1e-6), 2)
                summary["results"][name] = {
                    "ok": True,
                    "base_median_s": round(mb, 4),
                    "cand_median_s": round(mc, 4),
                    "delta_pct": delta_pct,
                    "wins": wins,
                    "pairs": args.pairs,
                    "base_samples_s": base_s,
                    "cand_samples_s": cand_s,
                }
                if args.log and last_cand:
                    rec = make_base_record(cand_disp, args.label, "rsi_paired", run_id=args.run_id, generation=args.generation)
                    rec["workload"] = name
                    rec["mod_cache"] = bool(spec.get("mod_cache"))
                    rec["ok"] = True
                    rec["rc"] = 0
                    rec["wall_s"] = round(mc, 4)
                    rec["other_s"] = 0.0
                    rec["peak_rss_mb"] = 0.0
                    rec["verify"] = last_cand["verify"]
                    rec["runtime"] = None
                    append_log(args.log, [rec])
            else:
                summary["results"][name] = {"ok": False, "wins": wins, "pairs": args.pairs}

    print(json.dumps(summary, indent=2))
    return 1 if any_fail else 0


if __name__ == "__main__":
    raise SystemExit(main())
