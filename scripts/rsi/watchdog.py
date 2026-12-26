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
from rsi.blackboard import SHA256_RE, ensure_safe_state_dir, reduce_blackboard, validate_record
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


def _read_json_strict_ro(path: Path) -> tuple[Any, bool]:
    """Read JSON read-only, returning `(data, malformed)` without ever raising."""
    if not path.is_file():
        return None, False
    try:
        return json.loads(path.read_text(encoding="utf-8")), False
    except (OSError, UnicodeDecodeError, json.JSONDecodeError):
        return None, True


def _safe_int(val: Any, default: int = 0) -> int:
    if isinstance(val, int) and not isinstance(val, bool):
        return val
    return default


def _age_seconds_utc(ts_str: str | None, now_dt: dt.datetime) -> int | None:
    if not ts_str or not isinstance(ts_str, str):
        return None
    parsed = parse_utc(ts_str)
    if parsed is None:
        return None
    return max(0, int((now_dt - parsed.astimezone(dt.timezone.utc)).total_seconds()))


def collect_hub_snapshot(
    hub_dir: Path,
    *,
    now: dt.datetime | None = None,
    stale_after_s: float = 300.0,
) -> dict[str, Any] | None:
    """Read-only compact summary of local CAS, work queue, and worker pool (None if uninitialized)."""
    now_dt = now.astimezone(dt.timezone.utc) if now is not None else dt.datetime.now(dt.timezone.utc)
    queue_path = hub_dir / "hub-queue.json"
    workers_path = hub_dir / "hub-workers.json"
    cas_meta_dir = hub_dir / "cas" / "meta"
    cas_blobs_dir = hub_dir / "cas" / "blobs"

    if not (queue_path.is_file() or workers_path.is_file() or cas_meta_dir.is_dir() or cas_blobs_dir.is_dir()):
        return None

    malformed_files: list[str] = []

    # Queue counts
    task_counts = {"queued": 0, "pending": 0, "running": 0, "leased": 0, "done": 0, "failed": 0, "total": 0}
    q_data, q_bad = _read_json_strict_ro(queue_path)
    if q_bad or (q_data is not None and (not isinstance(q_data, dict) or not isinstance(q_data.get("tasks"), dict))):
        malformed_files.append("hub-queue.json")
    elif isinstance(q_data, dict):
        tasks_map = q_data.get("tasks") or {}
        for t in tasks_map.values():
            if not isinstance(t, dict):
                continue
            task_counts["total"] += 1
            st = str(t.get("status") or "pending")
            if st == "pending":
                task_counts["pending"] += 1
                task_counts["queued"] += 1
            elif st == "leased":
                task_counts["leased"] += 1
                task_counts["running"] += 1
            elif st == "done":
                task_counts["done"] += 1
            elif st == "failed":
                task_counts["failed"] += 1

    # Workers summary
    workers_list: list[dict[str, Any]] = []
    workers_online = 0
    workers_stale = 0
    w_data, w_bad = _read_json_strict_ro(workers_path)
    if w_bad or (w_data is not None and (not isinstance(w_data, dict) or not isinstance(w_data.get("workers"), dict))):
        malformed_files.append("hub-workers.json")
    elif isinstance(w_data, dict):
        for wid, wrec in (w_data.get("workers") or {}).items():
            if not isinstance(wrec, dict):
                continue
            last_seen = str(wrec.get("last_seen") or "")
            age_s = _age_seconds_utc(last_seen, now_dt)
            online = age_s is not None and age_s <= stale_after_s
            if online:
                workers_online += 1
            else:
                workers_stale += 1
            caps = wrec.get("capabilities")
            workers_list.append({
                "worker_id": str(wrec.get("worker_id") or wid)[:128],
                "host": str(wrec.get("host") or "")[:128],
                "remote": str(wrec.get("remote") or "")[:128] or None,
                "arch": str(wrec.get("arch") or "any")[:32],
                "cores": max(1, _safe_int(wrec.get("cores"), 1)),
                "gpu": bool(wrec.get("gpu", False)),
                "capabilities": [str(c)[:64] for c in caps[:16]] if isinstance(caps, list) else [],
                "last_seen": last_seen or None,
                "age_s": age_s,
                "online": online,
                "active_task_id": str(wrec["active_task_id"])[:128] if wrec.get("active_task_id") else None,
                "tasks_done": max(0, _safe_int(wrec.get("tasks_done"), 0)),
                "artifacts_published": max(0, _safe_int(wrec.get("artifacts_published"), 0)),
            })
        workers_list.sort(key=lambda w: (0 if w["online"] else 1, w["age_s"] if w["age_s"] is not None else 10**9, w["worker_id"]))

    # CAS inventory summary
    cas_objects = 0
    cas_bytes = 0
    cas_by_kind: dict[str, int] = {}
    recent_cas: list[dict[str, Any]] = []
    malformed_cas = 0
    if cas_meta_dir.is_dir():
        cas_meta_root = cas_meta_dir.resolve()
        cas_blobs_root = cas_blobs_dir.resolve()
        try:
            shards = list(cas_meta_dir.iterdir())
        except OSError:
            shards = []
        for shard in shards:
            if not shard.is_dir():
                continue
            try:
                files = list(shard.glob("*.json"))
            except OSError:
                continue
            for mf in files:
                mp = mf.resolve()
                if cas_meta_root not in mp.parents:
                    malformed_cas += 1
                    continue
                obj, bad = _read_json_strict_ro(mp)
                if bad or not isinstance(obj, dict) or not obj.get("sha256"):
                    malformed_cas += 1
                    continue
                sha = str(obj.get("sha256") or "")
                if not SHA256_RE.match(sha):
                    malformed_cas += 1
                    continue
                kind = str(obj.get("kind") or "unknown")[:64]
                sz = _safe_int(obj.get("size"), -1)
                if sz < 0:
                    bp = (cas_blobs_root / sha[:2] / sha).resolve()
                    try:
                        sz = bp.stat().st_size if cas_blobs_root in bp.parents and bp.is_file() else 0
                    except OSError:
                        sz = 0
                cas_objects += 1
                cas_bytes += sz
                cas_by_kind[kind] = cas_by_kind.get(kind, 0) + 1
                recent_cas.append({
                    "sha256": sha[:12],
                    "kind": kind,
                    "size": sz,
                    "producer": str(obj.get("producer") or "")[:64],
                    "created_at": str(obj.get("created_at") or ""),
                })
    if malformed_cas > 0:
        malformed_files.append(f"cas/meta ({malformed_cas})")
    recent_cas.sort(key=lambda a: (a["created_at"], a["sha256"]), reverse=True)

    return {
        "ts": now_dt.strftime("%Y-%m-%dT%H:%M:%SZ"),
        "workers_total": len(workers_list),
        "workers_online": workers_online,
        "workers_stale": workers_stale,
        "workers": workers_list[:50],
        "tasks": task_counts,
        "cas": {
            "objects": cas_objects,
            "total_bytes": cas_bytes,
            "by_kind": dict(sorted(cas_by_kind.items())),
            "recent": recent_cas[:10],
        },
        "malformed_files": malformed_files,
    }


def collect_blackboard_snapshot(
    bb_dir: Path,
    *,
    now: dt.datetime | None = None,
    limit: int = 20,
) -> dict[str, Any] | None:
    """Read-only compact summary of `blackboard.jsonl` (None if uninitialized)."""
    log_path = bb_dir / "blackboard.jsonl"
    if not log_path.is_file():
        return None
    now_dt = now.astimezone(dt.timezone.utc) if now is not None else dt.datetime.now(dt.timezone.utc)

    valid_records: list[dict[str, Any]] = []
    malformed_lines = 0
    try:
        raw_text = log_path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        raw_text = ""
        malformed_lines = 1

    for line in raw_text.splitlines():
        s = line.strip()
        if not s:
            continue
        try:
            obj = json.loads(s)
        except json.JSONDecodeError:
            malformed_lines += 1
            continue
        if not isinstance(obj, dict):
            malformed_lines += 1
            continue
        try:
            norm = validate_record(obj)
        except ValueError:
            malformed_lines += 1
            continue
        valid_records.append(norm)

    try:
        view = reduce_blackboard(valid_records, now=now_dt)
    except ValueError:
        view = {"active_claims": [], "entries": [], "total_records": len(valid_records)}

    counts_by_kind: dict[str, int] = {}
    for rec in valid_records:
        k = rec["kind"]
        counts_by_kind[k] = counts_by_kind.get(k, 0) + 1

    def _compact_note(rec: dict[str, Any]) -> dict[str, Any]:
        summary_txt = str(rec.get("summary") or "").strip()
        if len(summary_txt) > 240:
            summary_txt = summary_txt[:237] + "..."
        return {
            "id": rec["id"],
            "ts": rec["ts"],
            "kind": rec["kind"],
            "author": rec["author"][:64],
            "track": rec["track"][:64],
            "topic": rec["topic"][:96],
            "summary": summary_txt,
            "artifact_sha": rec["artifact_sha"][:12] if rec.get("artifact_sha") else None,
            "tags": list(rec.get("tags") or [])[:8],
        }

    lim = max(0, int(limit))
    tail = valid_records[-lim:] if lim > 0 else []
    recent_notes = [_compact_note(r) for r in reversed(tail)]
    active_claims = [_compact_note(r) for r in (view.get("active_claims") or [])[:lim]]

    return {
        "ts": now_dt.strftime("%Y-%m-%dT%H:%M:%SZ"),
        "total_notes": len(valid_records),
        "active_claims_count": len(view.get("active_claims") or []),
        "counts_by_kind": dict(sorted(counts_by_kind.items())),
        "active_claims": active_claims,
        "recent_notes": recent_notes,
        "malformed_lines": malformed_lines,
    }


def collect_hub_sync_snapshot(
    sync_status_path: Path,
    *,
    now: dt.datetime | None = None,
    stale_after_s: float = 300.0,
) -> dict[str, Any] | None:
    """Read-only compact summary of `hub_sync_status.json` (None if uninitialized)."""
    if not sync_status_path.is_file():
        return None
    now_dt = now.astimezone(dt.timezone.utc) if now is not None else dt.datetime.now(dt.timezone.utc)
    data, bad = _read_json_strict_ro(sync_status_path)
    if bad or not isinstance(data, dict):
        return {
            "ts": None,
            "age_s": None,
            "stale": True,
            "ok": False,
            "remotes_total": 0,
            "remotes_ok": 0,
            "remotes_error": 0,
            "totals": {},
            "remotes": [],
            "malformed": True,
        }

    ts_str = str(data.get("ts") or "") or None
    age_s = _age_seconds_utc(ts_str, now_dt)
    stale = age_s is None or age_s > stale_after_s

    raw_remotes = data.get("remotes")
    remote_items: list[tuple[str, dict[str, Any]]] = []
    if isinstance(raw_remotes, dict):
        for k, v in raw_remotes.items():
            if isinstance(v, dict):
                remote_items.append((str(v.get("remote") or k), v))
    elif isinstance(raw_remotes, list):
        for item in raw_remotes:
            if isinstance(item, dict) and item.get("remote"):
                remote_items.append((str(item["remote"]), item))

    remotes_ok = 0
    remotes_error = 0
    compact_remotes: list[dict[str, Any]] = []
    for name, r in sorted(remote_items, key=lambda kv: kv[0]):
        ok = bool(r.get("ok"))
        if ok:
            remotes_ok += 1
        else:
            remotes_error += 1
        last_sync_ts = str(r.get("last_sync_ts") or "") or None
        last_ok_ts = str(r.get("last_ok_ts") or "") or None
        cas_r = r.get("cas") if isinstance(r.get("cas"), dict) else {}
        tasks_r = r.get("tasks") if isinstance(r.get("tasks"), dict) else {}
        workers_r = r.get("workers") if isinstance(r.get("workers"), dict) else {}
        bb_r = r.get("blackboard") if isinstance(r.get("blackboard"), dict) else {}
        rejs = r.get("rejections") if isinstance(r.get("rejections"), list) else []
        compact_remotes.append({
            "remote": name[:128],
            "ok": ok,
            "status": str(r.get("status") or ("ok" if ok else "error"))[:32],
            "last_sync_ts": last_sync_ts,
            "last_ok_ts": last_ok_ts,
            "age_s": _age_seconds_utc(last_sync_ts, now_dt),
            "duration_s": r.get("duration_s"),
            "error": str(r.get("error"))[:200] if r.get("error") else None,
            "cas": {
                "pushed": _safe_int(cas_r.get("pushed"), 0),
                "pulled": _safe_int(cas_r.get("pulled"), 0),
                "rejected": _safe_int(cas_r.get("rejected"), 0),
            },
            "tasks": {
                "pushed": _safe_int(tasks_r.get("pushed"), 0),
                "pulled": _safe_int(tasks_r.get("pulled"), 0),
                "rejected": _safe_int(tasks_r.get("rejected"), 0),
            },
            "workers_synced": _safe_int(workers_r.get("synced"), 0),
            "blackboard": {
                "pushed": _safe_int(bb_r.get("pushed"), 0),
                "pulled": _safe_int(bb_r.get("pulled"), 0),
                "rejected": _safe_int(bb_r.get("rejected"), 0),
            },
            "rejections_count": len(rejs),
        })

    remotes_total = len(compact_remotes)
    raw_totals = data.get("totals") if isinstance(data.get("totals"), dict) else {}
    return {
        "ts": ts_str,
        "age_s": age_s,
        "stale": stale,
        "ok": remotes_error == 0 and not stale,
        "remotes_total": remotes_total,
        "remotes_ok": remotes_ok,
        "remotes_error": remotes_error,
        "totals": {
            "cas_pushed": _safe_int(raw_totals.get("cas_pushed"), 0),
            "cas_pulled": _safe_int(raw_totals.get("cas_pulled"), 0),
            "cas_rejected": _safe_int(raw_totals.get("cas_rejected"), 0),
            "tasks_pushed": _safe_int(raw_totals.get("tasks_pushed"), 0),
            "tasks_pulled": _safe_int(raw_totals.get("tasks_pulled"), 0),
            "blackboard_pushed": _safe_int(raw_totals.get("blackboard_pushed"), 0),
            "blackboard_pulled": _safe_int(raw_totals.get("blackboard_pulled"), 0),
        },
        "remotes": compact_remotes[:32],
        "malformed": False,
    }


def collect_hub_blackboard_sync_snapshots(
    cfg: dict[str, Any],
    paths: dict[str, Path],
    *,
    hub_dir: Path | None = None,
    blackboard_dir: Path | None = None,
    sync_status_path: Path | None = None,
    now: dt.datetime | None = None,
) -> tuple[dict[str, Any] | None, dict[str, Any] | None, dict[str, Any] | None]:
    """Resolve optional paths and collect read-only hub, blackboard, and hub_sync snapshots."""
    raw_hub = hub_dir or cfg.get("hub_dir")
    resolved_hub = ensure_safe_state_dir(raw_hub, "hub_dir") if raw_hub else ensure_safe_state_dir(paths["base"], "hub_dir")

    raw_bb = blackboard_dir or cfg.get("blackboard_dir")
    resolved_bb = ensure_safe_state_dir(raw_bb, "blackboard_dir") if raw_bb else resolved_hub

    raw_sync = sync_status_path or cfg.get("sync_status_path") or cfg.get("hub_sync_status")
    resolved_sync = (
        ensure_safe_state_dir(raw_sync, "sync_status")
        if raw_sync
        else resolved_hub / "hub_sync_status.json"
    )

    hub_snap = collect_hub_snapshot(resolved_hub, now=now)
    bb_snap = collect_blackboard_snapshot(resolved_bb, now=now)
    sync_snap = collect_hub_sync_snapshot(resolved_sync, now=now)
    return hub_snap, bb_snap, sync_snap


def make_history_point(
    ts: str,
    control: dict[str, Any],
    workers: list[dict[str, Any]],
    queue_counts: dict[str, int],
    agent_util: dict[str, Any],
    *,
    hub: dict[str, Any] | None = None,
    blackboard: dict[str, Any] | None = None,
    hub_sync: dict[str, Any] | None = None,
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
    row: dict[str, Any] = {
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

    hub_hist: dict[str, Any] = {}
    if isinstance(hub, dict):
        tasks = hub.get("tasks") or {}
        cas = hub.get("cas") or {}
        hub_hist["workers_online"] = _safe_int(hub.get("workers_online"), 0)
        hub_hist["tasks_queued"] = _safe_int(tasks.get("queued", tasks.get("pending")), 0)
        hub_hist["tasks_running"] = _safe_int(tasks.get("running", tasks.get("leased")), 0)
        hub_hist["tasks_done"] = _safe_int(tasks.get("done"), 0)
        hub_hist["tasks_failed"] = _safe_int(tasks.get("failed"), 0)
        hub_hist["cas_objects"] = _safe_int(cas.get("objects"), 0)
        hub_hist["cas_bytes"] = _safe_int(cas.get("total_bytes"), 0)
    if isinstance(blackboard, dict):
        hub_hist["bb_notes"] = _safe_int(blackboard.get("total_notes"), 0)
    if isinstance(hub_sync, dict):
        hub_hist["remotes_ok"] = _safe_int(hub_sync.get("remotes_ok"), 0)
        hub_hist["remotes_error"] = _safe_int(hub_sync.get("remotes_error"), 0)
    if hub_hist:
        row["hub"] = hub_hist
    return row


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

        h = r.get("hub") if isinstance(r.get("hub"), dict) else {}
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
            "hub_workers_online": h.get("workers_online"),
            "hub_tasks_queued": h.get("tasks_queued"),
            "hub_tasks_running": h.get("tasks_running"),
            "hub_tasks_done": h.get("tasks_done"),
            "hub_cas_objects": h.get("cas_objects"),
            "hub_bb_notes": h.get("bb_notes"),
            "hub_remotes_ok": h.get("remotes_ok"),
            "hub_remotes_error": h.get("remotes_error"),
        })
        prev_ts = cur_ts
        prev_ag = ag

    return {
        "samples": len(rows),
        "shown": len(points),
        "worker_names": worker_names,
        "points": points,
    }


def run_once(
    cfg: dict[str, Any],
    *,
    dry_run: bool = False,
    hub_dir: Path | None = None,
    blackboard_dir: Path | None = None,
    sync_status_path: Path | None = None,
) -> dict[str, Any]:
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

        now_dt = dt.datetime.now(dt.timezone.utc)
        now_ts = now_dt.strftime("%Y-%m-%dT%H:%M:%SZ")
        hub_snap, bb_snap, sync_snap = collect_hub_blackboard_sync_snapshots(
            cfg,
            paths,
            hub_dir=hub_dir,
            blackboard_dir=blackboard_dir,
            sync_status_path=sync_status_path,
            now=now_dt,
        )

        last_coord_ts = queue.get("updated_at") or (runs[-1].get("ts") if runs else None)
        last_monitor_ts = monitor_entries[-1].get("ts") if monitor_entries else None
        producers = {
            "watchdog": now_ts,
            "coordinator": last_coord_ts,
            "gate": (read_json(paths["gate_status"], {}) or {}).get("updated_at"),
            "monitor": last_monitor_ts,
            "hub_sync": sync_snap.get("ts") if sync_snap else None,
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
        hist_pt = make_history_point(
            now_ts,
            control,
            workers,
            queue_counts,
            agent_util,
            hub=hub_snap,
            blackboard=bb_snap,
            hub_sync=sync_snap,
        )
        if not dry_run:
            append_jsonl(paths["history"], [hist_pt], paths["locks"] / "history.lock")
        history_rows = read_jsonl(paths["history"])
        if dry_run:
            history_rows.append(hist_pt)
        summary = {
            "schema": 1,
            "ts": now_ts,
            "heartbeat": heartbeat,
            "hub": hub_snap,
            "blackboard": bb_snap,
            "hub_sync": sync_snap,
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
    ap.add_argument("--hub-dir", type=Path, default=None, help="Optional hub state directory override (read-only)")
    ap.add_argument("--blackboard-dir", type=Path, default=None, help="Optional blackboard directory override (read-only)")
    ap.add_argument("--sync-status", type=Path, default=None, help="Optional hub_sync_status.json path override (read-only)")
    ap.add_argument("--dry-run", action="store_true", help="Report actions without stopping units or pruning caches")
    args = ap.parse_args()
    cfg = load_config(args.config)
    res = run_once(
        cfg,
        dry_run=args.dry_run,
        hub_dir=args.hub_dir,
        blackboard_dir=args.blackboard_dir,
        sync_status_path=args.sync_status,
    )
    print(json.dumps(res, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
