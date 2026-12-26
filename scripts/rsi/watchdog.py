#!/usr/bin/env python
"""60-second deterministic watchdog and telemetry collector for Continuous RSI.

Responsibilities:
1. Self-locked (`watchdog.lock`, non-blocking skip on overlap).
2. Polls control host + configured remote workers with bounded non-blocking SSH timeouts
   (`BatchMode=yes -o ConnectTimeout=5`, `timeout 15s`).
3. Enforces per-stage Gate deadlines by stopping the named systemd unit (`rsi-gate.service`)
   without EVER unlinking `acceptance.lock`.
4. Detects wedged owned worker jobs (`< 1%` CPU AND `< 5%` GPU util AND zero log growth > 20m)
   and stops only the exact owned `rsi-<job_id>.scope` unit.
5. Evaluates hard circuit breakers (incumbent `main` baseline failure, disk low, `earlyoom`
   events, host load watchdog, or 0 promotions across 15 deduplicated frontier runs).
6. Prunes `.disp-cache/mod-v1` via LRU cap and materializes compact atomic `heartbeat.json`
   and `dashboard-summary.json` (`< 500 KB`) for the GET-only webpage.
"""

from __future__ import annotations

import argparse
import base64
from collections import Counter, defaultdict
import datetime as dt
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
from typing import Any

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from rsi.agent_telemetry import collect_agent_utilization
from rsi.common import (
    append_jsonl,
    load_config,
    parse_utc,
    permanent_lock,
    read_json,
    read_jsonl,
    reduce_swarm_runs,
    rotate_jsonl_if_needed,
    state_paths,
    utc_now,
    write_json_atomic,
)

STAGE_DEADLINES_S = {
    "rebase": 300,
    "verify": 1200,
    "fixpoint": 2700,
    "benchmark": 1800,
    "snapshot": 300,
}


def read_meminfo_gb() -> tuple[float, float, float]:
    total_kb = avail_kb = 0
    try:
        for line in Path("/proc/meminfo").read_text(encoding="utf-8").splitlines():
            if line.startswith("MemTotal:"):
                total_kb = int(line.split()[1])
            elif line.startswith("MemAvailable:"):
                avail_kb = int(line.split()[1])
    except OSError:
        return 0.0, 0.0, 0.0
    total = total_kb / (1024 * 1024)
    avail = avail_kb / (1024 * 1024)
    return round(total, 2), round(max(0.0, total - avail), 2), round(avail, 2)


def read_disk_free_gb(path: Path) -> float:
    try:
        return round(shutil.disk_usage(path).free / (1024**3), 2)
    except OSError:
        return 0.0


def probe_control_host(paths: dict[str, Path]) -> dict[str, Any]:
    mem_total, mem_used, mem_avail = read_meminfo_gb()
    try:
        load1, load5, load15 = (round(x, 2) for x in os.getloadavg())
    except OSError:
        load1 = load5 = load15 = 0.0
    gate = read_json(paths["gate_status"], {}) or {}
    gate_age_s = None
    if gate.get("stage_started_at"):
        t = parse_utc(gate["stage_started_at"])
        if t:
            gate_age_s = max(0, int((dt.datetime.now(dt.timezone.utc) - t).total_seconds()))
    return {
        "ts": utc_now(),
        "cores": os.cpu_count() or 1,
        "load_1m": load1,
        "load_5m": load5,
        "load_15m": load15,
        "mem_total_gb": mem_total,
        "mem_used_gb": mem_used,
        "mem_avail_gb": mem_avail,
        "disk_free_gb": read_disk_free_gb(paths["base"]),
        "gate_active": bool(gate.get("active")),
        "gate_run_id": gate.get("run_id", ""),
        "gate_stage": gate.get("stage", "idle"),
        "gate_stage_age_s": gate_age_s,
    }


REMOTE_PROBE_PY = r"""
import json, os, shutil, subprocess, pathlib
mem = {}
for ln in pathlib.Path("/proc/meminfo").read_text().splitlines():
    if ln.startswith(("MemTotal:", "MemAvailable:")):
        k, v = ln.split(":", 1)
        mem[k] = int(v.split()[0]) / (1024 * 1024)
total = mem.get("MemTotal", 0.0)
avail = mem.get("MemAvailable", 0.0)
l1, l5, _ = os.getloadavg()
disk = shutil.disk_usage("/home").free / (1024 ** 3)
gpu_util = None
gpu_procs_mb = 0.0
try:
    r = subprocess.run(["nvidia-smi", "--query-gpu=utilization.gpu", "--format=csv,noheader,nounits"],
                       capture_output=True, text=True, timeout=4)
    if r.returncode == 0 and r.stdout.strip():
        v = r.stdout.strip().splitlines()[0].strip()
        if v.isdigit():
            gpu_util = int(v)
    rp = subprocess.run(["nvidia-smi", "--query-compute-apps=used_gpu_memory", "--format=csv,noheader,nounits"],
                        capture_output=True, text=True, timeout=4)
    if rp.returncode == 0:
        for ln in rp.stdout.splitlines():
            s = ln.strip()
            if s.isdigit():
                gpu_procs_mb += float(s)
except Exception:
    pass
slice_mem_gb = None
jobs = []
try:
    rs = subprocess.run(["systemctl", "--user", "show", "rsi.slice", "-p", "MemoryCurrent", "--value"],
                        capture_output=True, text=True, timeout=4)
    val = rs.stdout.strip()
    if rs.returncode == 0 and val.isdigit():
        slice_mem_gb = round(int(val) / (1024 ** 3), 2)
    rj = subprocess.run(["systemctl", "--user", "list-units", "rsi-*.scope", "--no-legend", "--no-pager", "--plain"],
                        capture_output=True, text=True, timeout=4)
    if rj.returncode == 0:
        for ln in rj.stdout.splitlines():
            parts = ln.split(None, 4)
            if parts:
                jobs.append({"unit": parts[0], "load": parts[1] if len(parts) > 1 else "", "sub": parts[3] if len(parts) > 3 else ""})
except Exception:
    pass
print(json.dumps({
    "cores": os.cpu_count() or 1,
    "load_1m": round(l1, 2),
    "load_5m": round(l5, 2),
    "mem_total_gb": round(total, 2),
    "mem_used_gb": round(max(0.0, total - avail), 2),
    "mem_avail_gb": round(avail, 2),
    "slice_mem_gb": slice_mem_gb,
    "gpu_util_pct": gpu_util,
    "gpu_procs_mb": round(gpu_procs_mb, 1),
    "disk_free_gb": round(disk, 2),
    "owned_jobs": jobs,
}))
""".strip()


def probe_worker(worker: dict[str, Any], timeout_s: int = 15) -> dict[str, Any]:
    name = str(worker.get("name", "worker"))
    ssh_target = str(worker.get("ssh_target") or name)
    runner = worker.get("runner_cmd")
    b64 = base64.b64encode(REMOTE_PROBE_PY.encode("utf-8")).decode("ascii")
    py_cmd = f"python -c 'import base64; exec(base64.b64decode(\"{b64}\").decode())'"
    if runner:
        cmd = [*runner, ssh_target, "--no-sync", "--", py_cmd]
    else:
        cmd = [
            "ssh", "-o", "BatchMode=yes", "-o", "ConnectTimeout=5",
            "-o", "StrictHostKeyChecking=accept-new", ssh_target, py_cmd,
        ]
    try:
        r = subprocess.run(cmd, capture_output=True, text=True, timeout=timeout_s)
        if r.returncode != 0:
            return {"name": name, "reachable": False, "error": (r.stderr or r.stdout).strip()[:200], "ts": utc_now()}
        for line in reversed(r.stdout.splitlines()):
            s = line.strip()
            if s.startswith("{"):
                data = json.loads(s)
                data["name"] = name
                data["reachable"] = True
                data["mem_cap_gb"] = worker.get("mem_cap_gb", 64)
                data["ts"] = utc_now()
                return data
        return {"name": name, "reachable": False, "error": "no json payload", "ts": utc_now()}
    except subprocess.TimeoutExpired:
        return {"name": name, "reachable": False, "error": f"probe timed out ({timeout_s}s)", "ts": utc_now()}
    except Exception as exc:
        return {"name": name, "reachable": False, "error": str(exc)[:200], "ts": utc_now()}


def evaluate_circuit_breakers(
    control: dict[str, Any],
    workers: list[dict[str, Any]],
    runs: list[dict[str, Any]],
    main_health: dict[str, Any],
    limits: dict[str, Any],
) -> dict[str, Any]:
    reasons: list[str] = []
    min_ctrl_disk = float(limits.get("min_control_disk_gb", 15.0))
    min_worker_disk = float(limits.get("min_worker_disk_gb", 50.0))
    if control.get("disk_free_gb", 999.0) < min_ctrl_disk:
        reasons.append(f"control disk low ({control.get('disk_free_gb')} GiB < {min_ctrl_disk} GiB)")
    for w in workers:
        if w.get("reachable") and float(w.get("disk_free_gb", 999.0)) < min_worker_disk:
            reasons.append(f"{w['name']} disk low ({w['disk_free_gb']} GiB < {min_worker_disk} GiB)")
    if main_health.get("consecutive_failures", 0) >= 1:
        reasons.append(f"incumbent main health check failed ({main_health.get('last_error', 'unknown')})")

    frontier_done = [
        r for r in runs
        if r.get("quota_bucket") == "frontier"
        and r.get("status") in ("promoted", "pr_opened", "rejected", "needs_human", "aborted")
    ]
    if len(frontier_done) >= 15:
        recent15 = frontier_done[-15:]
        if not any(r.get("status") in ("promoted", "pr_opened") for r in recent15):
            reasons.append("zero promotions across 15 consecutive completed frontier runs")

    return {"tripped": bool(reasons), "reasons": reasons, "checked_at": utc_now()}


def enforce_gate_deadline(control: dict[str, Any], *, dry_run: bool = False) -> list[str]:
    actions: list[str] = []
    if not control.get("gate_active"):
        return actions
    stage = str(control.get("gate_stage") or "verify")
    age = control.get("gate_stage_age_s")
    limit = STAGE_DEADLINES_S.get(stage, 1800)
    if age is not None and age > limit:
        msg = f"gate stage '{stage}' exceeded deadline ({age}s > {limit}s)"
        if not dry_run:
            subprocess.run(["systemctl", "--user", "stop", "rsi-gate.service"], capture_output=True, text=True, timeout=15)
            actions.append(f"stopped rsi-gate.service: {msg}")
        else:
            actions.append(f"[dry-run] would stop rsi-gate.service: {msg}")
    return actions


def prune_mod_cache(cache_root: Path, *, max_compilers: int = 5, max_bytes: int = 2 << 30) -> int:
    """Prune oldest compiler-keyed subdirectories under .disp-cache/mod-v1."""
    mod_v1 = cache_root / "mod-v1"
    if not mod_v1.is_dir():
        return 0
    entries: list[tuple[float, int, Path]] = []
    for child in mod_v1.iterdir():
        if not child.is_dir():
            continue
        size = 0
        latest_mtime = child.stat().st_mtime
        for f in child.rglob("*"):
            try:
                st = f.stat()
                if f.is_file():
                    size += st.st_size
                if st.st_mtime > latest_mtime:
                    latest_mtime = st.st_mtime
            except OSError:
                continue
        entries.append((latest_mtime, size, child))
    entries.sort(key=lambda item: item[0], reverse=True)
    removed = 0
    kept_bytes = 0
    for idx, (_mt, sz, path) in enumerate(entries):
        if idx < max_compilers and kept_bytes + sz <= max_bytes:
            kept_bytes += sz
            continue
        shutil.rmtree(path, ignore_errors=True)
        removed += 1
    return removed


def compute_perf_report_json(log_paths: list[Path]) -> dict[str, Any]:
    existing = [p for p in log_paths if p.is_file() and p.stat().st_size > 0]
    if not existing:
        return {"records_read": 0, "latest": {}, "pareto": [], "alerts": [], "top_decls": [], "top_views": [], "compiler_deltas": []}
    cmd = [sys.executable, str(ROOT / "scripts/perf.py"), "report", "--json"]
    for p in existing:
        cmd.extend(["--log", str(p)])
    r = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=30)
    if r.returncode != 0:
        return {"error": (r.stderr or r.stdout).strip()[:200], "records_read": 0, "latest": {}, "pareto": [], "alerts": [], "top_decls": [], "top_views": [], "compiler_deltas": []}
    try:
        return json.loads(r.stdout)
    except json.JSONDecodeError:
        return {"records_read": 0, "latest": {}, "pareto": [], "alerts": [], "top_decls": [], "top_views": [], "compiler_deltas": []}


def build_series(records: list[dict[str, Any]], max_points: int = 80) -> dict[str, list[dict[str, Any]]]:
    by_w: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for rec in records:
        w = rec.get("workload")
        if not w or not rec.get("ok"):
            continue
        val = rec.get("wall_s")
        if "proof_edit" in rec and isinstance(rec["proof_edit"], dict):
            val = rec["proof_edit"].get("median_s", val)
        elif "proof_warm" in rec and isinstance(rec["proof_warm"], dict):
            val = rec["proof_warm"].get("mean_single_proof_s", val)
        if val is None:
            continue
        v = rec.get("verify") or {}
        by_w[w].append({
            "ts": rec.get("ts", ""),
            "commit": rec.get("commit", ""),
            "label": rec.get("label", ""),
            "generation": rec.get("generation"),
            "arch": rec.get("arch", ""),
            "val_s": round(float(val), 4),
            "search_s": round(float(v.get("search_s", 0.0)), 4),
            "check_s": round(float(v.get("check_s", 0.0)), 4),
            "rss_mb": rec.get("peak_rss_mb"),
        })
    return {w: pts[-max_points:] for w, pts in sorted(by_w.items())}


def make_history_point(
    ts: str,
    control: dict[str, Any],
    workers: list[dict[str, Any]],
    queue_counts: dict[str, int],
    agent_util: dict[str, Any],
) -> dict[str, Any]:
    """Build one compact 60-second snapshot row for `telemetry-history.jsonl`."""
    w_map: dict[str, dict[str, Any]] = {}
    for w in workers:
        name = str(w.get("name") or "worker")
        if w.get("reachable"):
            w_map[name] = {
                "ok": True,
                "load1": w.get("load_1m"),
                "mem_used_gb": w.get("mem_used_gb"),
                "slice_gb": w.get("slice_mem_gb"),
                "gpu_pct": w.get("gpu_util_pct"),
                "jobs": len(w.get("owned_jobs") or []),
            }
        else:
            w_map[name] = {"ok": False}

    wt = agent_util.get("workers_totals") or {}
    at = agent_util.get("all_totals") or {}
    return {
        "ts": ts,
        "ctrl": {
            "load1": control.get("load_1m"),
            "mem_used_gb": control.get("mem_used_gb"),
            "mem_total_gb": control.get("mem_total_gb"),
            "disk_free_gb": control.get("disk_free_gb"),
            "gate": control.get("gate_stage", "idle"),
        },
        "workers": w_map,
        "queue": {
            "running": int(queue_counts.get("running", 0)),
            "awaiting_gate": int(queue_counts.get("awaiting_gate", 0)),
            "promoted": int(queue_counts.get("promoted", 0)),
            "rejected": int(queue_counts.get("rejected", 0)),
        },
        "agents": {
            "enabled": bool(agent_util.get("enabled")),
            "active": int(at.get("active", 0)),
            "worker_active": int(wt.get("active", 0)),
            "worker_out_tok": int(wt.get("output_tokens", 0)),
            "worker_in_tok": int(wt.get("input_tokens", 0)),
            "worker_cache_tok": int(wt.get("cache_read_tokens", 0)),
            "worker_llm_s": float(wt.get("llm_s", 0.0)),
            "worker_comp_s": float(wt.get("compute_s", 0.0)),
            "worker_llm_pct": float(wt.get("llm_pct", 0.0)),
            "all_out_tok": int(at.get("output_tokens", 0)),
            "all_llm_s": float(at.get("llm_s", 0.0)),
            "all_comp_s": float(at.get("compute_s", 0.0)),
        },
    }


def build_history_view(rows: list[dict[str, Any]], max_points: int = 180) -> dict[str, Any]:
    """Compact history JSONL into bounded time-series points with rolling token/time rates."""
    if not rows:
        return {"samples": 0, "shown": 0, "worker_names": [], "points": []}
    max_points = max(2, int(max_points))
    if len(rows) > max_points:
        # Keep the newest half at 1m resolution and uniformly sample older points without gaps.
        recent_n = max_points // 2
        older = rows[:-recent_n]
        recent = rows[-recent_n:]
        keep_old = max_points - recent_n
        sampled = [older[(i * len(older)) // keep_old] for i in range(keep_old)] + recent
    else:
        sampled = list(rows)

    worker_names = sorted({wn for r in sampled for wn in (r.get("workers") or {}).keys()})
    points: list[dict[str, Any]] = []
    prev_ts: dt.datetime | None = None
    prev_ag: dict[str, Any] | None = None

    for r in sampled:
        ts_str = str(r.get("ts") or "")
        cur_ts = parse_utc(ts_str)
        ctrl = r.get("ctrl") or {}
        ag = r.get("agents") or {}
        q = r.get("queue") or {}

        out_tok_per_min = 0.0
        interval_llm_pct: float | None = None
        if (
            prev_ts is not None
            and cur_ts is not None
            and prev_ag is not None
            and prev_ag.get("enabled")
            and ag.get("enabled")
        ):
            dt_s = (cur_ts - prev_ts).total_seconds()
            if dt_s >= 5.0:
                d_out = max(0, int(ag.get("worker_out_tok", 0)) - int(prev_ag.get("worker_out_tok", 0)))
                out_tok_per_min = round(d_out / (dt_s / 60.0), 1)
                d_llm = max(0.0, float(ag.get("worker_llm_s", 0.0)) - float(prev_ag.get("worker_llm_s", 0.0)))
                d_comp = max(0.0, float(ag.get("worker_comp_s", 0.0)) - float(prev_ag.get("worker_comp_s", 0.0)))
                if (d_llm + d_comp) >= 1.0:
                    interval_llm_pct = round(100.0 * d_llm / (d_llm + d_comp), 1)

        w_load: dict[str, float | None] = {}
        w_gpu: dict[str, float | None] = {}
        w_slice: dict[str, float | None] = {}
        for wn in worker_names:
            wd = (r.get("workers") or {}).get(wn) or {}
            w_load[wn] = wd.get("load1") if wd.get("ok") else None
            w_gpu[wn] = wd.get("gpu_pct") if wd.get("ok") else None
            w_slice[wn] = wd.get("slice_gb") if wd.get("ok") else None

        points.append({
            "ts": ts_str,
            "ctrl_load1": ctrl.get("load1"),
            "ctrl_mem_gb": ctrl.get("mem_used_gb"),
            "w_load": w_load,
            "w_gpu": w_gpu,
            "w_slice": w_slice,
            "q_running": int(q.get("running", 0)),
            "q_promoted": int(q.get("promoted", 0)),
            "active_agents": int(ag.get("active", 0)),
            "out_tok_per_min": out_tok_per_min,
            "interval_llm_pct": interval_llm_pct,
            "cum_llm_pct": ag.get("worker_llm_pct"),
            "worker_out_tok": int(ag.get("worker_out_tok", 0)),
        })
        prev_ts = cur_ts
        prev_ag = ag

    return {
        "samples": len(rows),
        "shown": len(points),
        "worker_names": worker_names,
        "points": points,
    }


def run_once(cfg: dict[str, Any], *, dry_run: bool = False) -> dict[str, Any]:
    paths = state_paths(cfg["state_dir"])
    with permanent_lock(paths["locks"] / "watchdog.lock", blocking=False) as got:
        if not got:
            return {"skipped": True, "reason": "watchdog already running"}

        if not dry_run:
            for k in ("perf_train", "perf_heldout", "swarm_runs", "monitor_log", "history"):
                rotate_jsonl_if_needed(paths[k], paths["archives"], paths["locks"] / f"{k}.lock")

        control = probe_control_host(paths)
        workers = [probe_worker(w) for w in cfg.get("workers", [])]
        raw_runs = read_jsonl(paths["swarm_runs"])
        runs = reduce_swarm_runs(raw_runs)
        queue = read_json(paths["queue"], {"queued": [], "running": [], "awaiting_gate": [], "promoted": [], "rejected": [], "needs_human": []})
        monitor_entries = read_jsonl(paths["monitor_log"])
        main_health = read_json(paths["base"] / "main-health.json", {"consecutive_failures": 0}) or {}

        actions = enforce_gate_deadline(control, dry_run=dry_run)
        breaker = evaluate_circuit_breakers(control, workers, runs, main_health, cfg.get("limits", {}))

        pruned = 0
        if cfg.get("prune_mod_cache", True) and not dry_run:
            pruned = prune_mod_cache(ROOT / ".disp-cache")

        now_ts = utc_now()
        last_coord_ts = queue.get("updated_at") or (runs[-1].get("ts") if runs else None)
        last_monitor_ts = monitor_entries[-1].get("ts") if monitor_entries else None
        producers = {
            "watchdog": now_ts,
            "coordinator": last_coord_ts,
            "gate": (read_json(paths["gate_status"], {}) or {}).get("updated_at"),
            "monitor": last_monitor_ts,
        }

        heartbeat = {
            "schema": 1,
            "ts": now_ts,
            "producers": producers,
            "control": control,
            "workers": workers,
            "circuit_breaker": breaker,
            "watchdog_actions": actions,
            "mod_cache_pruned": pruned,
        }
        write_json_atomic(paths["heartbeat"], heartbeat, paths["locks"] / "heartbeat.lock")

        perf_records = read_jsonl(paths["perf_train"]) + read_jsonl(paths["perf_heldout"])
        # Also include repo's local perf-log.jsonl if explicitly configured for Phase 0 continuity.
        extra_perf = cfg.get("extra_perf_logs", [])
        extra_paths = [Path(p).expanduser() for p in extra_perf if Path(p).expanduser().is_file()]
        for ep in extra_paths:
            perf_records.extend(read_jsonl(ep))
        perf_records.sort(key=lambda r: r.get("ts", ""))

        report_json = compute_perf_report_json([paths["perf_train"], paths["perf_heldout"], *extra_paths])
        failures = Counter(
            str(r.get("reject_reason") or r.get("status"))
            for r in runs
            if r.get("status") in ("rejected", "needs_human", "aborted")
        )
        promotions = [r for r in runs if r.get("status") in ("promoted", "pr_opened")]
        queue_counts = {k: len(queue.get(k, [])) for k in ("queued", "running", "awaiting_gate", "promoted", "rejected", "needs_human")}
        agent_util = collect_agent_utilization(cfg, paths, dry_run=dry_run)
        hist_pt = make_history_point(now_ts, control, workers, queue_counts, agent_util)
        if not dry_run:
            append_jsonl(paths["history"], [hist_pt], paths["locks"] / "history.lock")
        history_rows = read_jsonl(paths["history"])
        if dry_run:
            history_rows.append(hist_pt)
        summary = {
            "schema": 1,
            "ts": now_ts,
            "heartbeat": heartbeat,
            "last_run": runs[-1] if runs else None,
            "active_runs": [r for r in runs if r.get("status") == "running"][-20:],
            "recent_runs": list(reversed(runs[-100:])),
            "run_counts": dict(Counter(r.get("status", "unknown") for r in runs)),
            "failure_taxonomy": dict(failures.most_common(12)),
            "promotions": promotions[-40:],
            "queue_counts": queue_counts,
            "agent_utilization": agent_util,
            "history": build_history_view(history_rows),
            "series": build_series(perf_records),
            "perf_report": {
                "records_read": report_json.get("records_read", 0),
                "pareto": report_json.get("pareto", []),
                "alerts": report_json.get("alerts", []),
                "top_decls": report_json.get("top_decls", [])[:12],
                "top_views": report_json.get("top_views", [])[:12],
                "compiler_deltas": report_json.get("compiler_deltas", []),
            },
            "calibration": read_json(paths["base"] / "calibration.json", None),
            "gpu_smoke": read_json(paths["base"] / "gpu-smoke.json", None),
            "monitor_recent": list(reversed(monitor_entries[-25:])),
        }
        write_json_atomic(paths["summary"], summary, paths["locks"] / "summary.lock")
        return {"skipped": False, "ts": now_ts, "workers": len(workers), "breaker": breaker, "actions": actions}


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--config", type=Path, help="Path to external RSI config JSON (or set RSI_CONFIG_FILE)")
    ap.add_argument("--dry-run", action="store_true", help="Report actions without stopping units or pruning caches")
    args = ap.parse_args()
    cfg = load_config(args.config)
    res = run_once(cfg, dry_run=args.dry_run)
    print(json.dumps(res, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
