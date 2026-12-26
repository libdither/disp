"""Shared atomic storage, permanent locks, trust-tier classification, and privacy checks."""

from __future__ import annotations

from contextlib import contextmanager
import datetime as dt
import fcntl
import json
import os
from pathlib import Path
import posixpath
import re
import tempfile
from typing import Any, Iterator

ROOT = Path(__file__).resolve().parents[2]

TIER1A_EXACT = frozenset({
    "core/kernel.disp",
    "core/primitives.disp",
    "core/eff.disp",
    "core/store_buckets.disp",
    "core/store_flat.disp",
    "core/power_kernels.disp",
    "core/sym_machine.disp",
    "core/kernel.lock.json",
    "core/power_kernels.lock.json",
    "core/export.py",
    "core/lift.py",
    "core/tiers.json",
    "core/flat.sh",
    "core/verify.sh",
    "core/verify_ext.sh",
    "bin/disp",
    "scripts/perf.py",
    "scripts/native-check.py",
    "scripts/ci_affected.py",
    "scripts/test-native-cli.py",
    "scripts/repo-hygiene.py",
    "scripts/web-compiler.py",
    "scripts/sync-examples.py",
    "scripts/bootstrap.sh",
    "scripts/capped.sh",
    "scripts/compiler-key.sh",
    "scripts/rsi-pair-bench.py",
})

TIER1A_PREFIXES = (
    "core/lean/",
    "core/rocq/",
    "boot/",
    "test/",
    ".github/workflows/",
    "scripts/rsi/",
)

TIER1B_EXACT = frozenset({
    "lib/frontend/loader.disp",
    "lib/frontend/mod_cache.disp",
    "lib/frontend/module.disp",
    "lib/frontend/state.disp",
    "lib/frontend/cli.disp",
    "lib/frontend/rows.disp",
    "lib/guards.disp",
    "lib/cert.disp",
})

TIER1B_PREFIXES = (
    "lib/tools/",
)

PRIVACY_PATTERNS = (
    re.compile(r"/home/[A-Za-z0-9._-]+/"),
    re.compile(r"/Users/[A-Za-z0-9._-]+/"),
    re.compile(r"\b100\.(?:6[4-9]|[7-9]\d|1[01]\d|12[0-7])\.\d{1,3}\.\d{1,3}\b"),
    re.compile(r"\b(?:sk-[A-Za-z0-9_-]{20,}|ghp_[A-Za-z0-9]{20,}|AIza[0-9A-Za-z_-]{20,})\b"),
    re.compile(r"BEGIN [A-Z0-9 ]*PRIVATE KEY"),
)


def utc_now() -> str:
    return dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def parse_utc(ts: str) -> dt.datetime | None:
    if not ts:
        return None
    try:
        parsed = dt.datetime.fromisoformat(ts.replace("Z", "+00:00"))
    except ValueError:
        return None
    if parsed.tzinfo is None:
        return parsed.replace(tzinfo=dt.timezone.utc)
    return parsed.astimezone(dt.timezone.utc)


def ensure_external_path(path: Path, label: str, repo_root: Path = ROOT) -> Path:
    """Reject relative paths or paths inside the git repo / .disp-cache."""
    if not path.is_absolute():
        raise ValueError(f"{label} must be an absolute path: {path}")
    resolved = path.resolve()
    root_res = repo_root.resolve()
    if resolved == root_res or root_res in resolved.parents:
        raise ValueError(f"{label} must live outside the repository checkout: {resolved}")
    return resolved


def load_config(config_path: str | Path | None = None, repo_root: Path = ROOT) -> dict[str, Any]:
    raw = config_path or os.environ.get("RSI_CONFIG_FILE")
    if not raw:
        raise ValueError("RSI_CONFIG_FILE is not set")
    p = ensure_external_path(Path(raw).expanduser(), "RSI_CONFIG_FILE", repo_root=repo_root)
    data = json.loads(p.read_text(encoding="utf-8"))
    state_dir = ensure_external_path(Path(data["state_dir"]).expanduser(), "state_dir", repo_root=repo_root)
    data["state_dir"] = str(state_dir)
    return data


def state_paths(state_dir: str | Path) -> dict[str, Path]:
    base = Path(state_dir)
    locks = base / "locks"
    logs = base / "logs"
    archives = base / "archives"
    for d in (base, locks, logs, archives):
        d.mkdir(parents=True, exist_ok=True)
    return {
        "base": base,
        "locks": locks,
        "logs": logs,
        "archives": archives,
        "perf_train": base / "perf-train.jsonl",
        "perf_heldout": base / "perf-heldout.jsonl",
        "swarm_runs": base / "swarm-runs.jsonl",
        "queue": base / "queue.json",
        "heartbeat": base / "heartbeat.json",
        "summary": base / "dashboard-summary.json",
        "monitor_log": base / "monitor-log.jsonl",
        "monitor_actions": base / "monitor-actions.jsonl",
        "gate_status": base / "gate-status.json",
        "scheduler_config": base / "scheduler-config.json",
        "history": base / "telemetry-history.jsonl",
        "agent_cache": base / "agent-telemetry-cache.json",
    }


@contextmanager
def permanent_lock(lock_path: Path, *, blocking: bool = True) -> Iterator[bool]:
    """Acquire an advisory flock on a permanent lockfile that is NEVER unlinked."""
    lock_path.parent.mkdir(parents=True, exist_ok=True)
    fd = os.open(lock_path, os.O_CREAT | os.O_RDWR, 0o644)
    flags = fcntl.LOCK_EX | (0 if blocking else fcntl.LOCK_NB)
    acquired = False
    try:
        try:
            fcntl.flock(fd, flags)
            acquired = True
        except BlockingIOError:
            acquired = False
        yield acquired
    finally:
        if acquired:
            try:
                fcntl.flock(fd, fcntl.LOCK_UN)
            except OSError:
                pass
        os.close(fd)


def write_json_atomic(target: Path, payload: Any, lock_path: Path) -> None:
    """Write JSON atomically via same-dir temp file + fsync + os.replace under a separate lockfile."""
    target.parent.mkdir(parents=True, exist_ok=True)
    raw = json.dumps(payload, indent=2, sort_keys=False) + "\n"
    with permanent_lock(lock_path, blocking=True):
        fd, tmp_name = tempfile.mkstemp(prefix=f".{target.name}.", dir=target.parent)
        try:
            with os.fdopen(fd, "w", encoding="utf-8") as f:
                f.write(raw)
                f.flush()
                os.fsync(f.fileno())
            os.replace(tmp_name, target)
        except Exception:
            try:
                os.unlink(tmp_name)
            except OSError:
                pass
            raise


def read_json(path: Path, default: Any = None) -> Any:
    if not path.is_file():
        return default
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError):
        return default


def append_jsonl(target: Path, records: list[dict[str, Any]], lock_path: Path) -> None:
    """Append JSONL records under a separate permanent lockfile."""
    if not records:
        return
    target.parent.mkdir(parents=True, exist_ok=True)
    lines = "".join(json.dumps(r, sort_keys=False) + "\n" for r in records)
    with permanent_lock(lock_path, blocking=True):
        with target.open("a", encoding="utf-8") as f:
            f.write(lines)
            f.flush()
            os.fsync(f.fileno())


def read_jsonl(path: Path) -> list[dict[str, Any]]:
    """Read JSONL tolerating blank or partially written trailing lines."""
    if not path.is_file():
        return []
    out: list[dict[str, Any]] = []
    try:
        raw = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return []
    for line in raw.splitlines():
        s = line.strip()
        if not s:
            continue
        try:
            obj = json.loads(s)
        except json.JSONDecodeError:
            continue
        if isinstance(obj, dict):
            out.append(obj)
    return out


def rotate_jsonl_if_needed(target: Path, archive_dir: Path, lock_path: Path, *, max_bytes: int = 16 << 20) -> Path | None:
    """Rotate an oversized JSONL log cleanly under its permanent lockfile."""
    if not target.is_file():
        return None
    with permanent_lock(lock_path, blocking=True):
        try:
            size = target.stat().st_size
        except OSError:
            return None
        if size < max_bytes:
            return None
        archive_dir.mkdir(parents=True, exist_ok=True)
        stamp = dt.datetime.now(dt.timezone.utc).strftime("%Y%m%d-%H%M%S")
        dest = archive_dir / f"{target.stem}-{stamp}{target.suffix}"
        os.replace(target, dest)
        target.touch()
        return dest


def reduce_swarm_runs(events: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Reduce event-sourced swarm-runs.jsonl strictly to the latest merged state per run_id."""
    by_id: dict[str, dict[str, Any]] = {}
    order: list[str] = []
    for ev in events:
        rid = str(ev.get("run_id") or "").strip()
        if not rid:
            continue
        if rid not in by_id:
            by_id[rid] = dict(ev)
            order.append(rid)
        else:
            merged = dict(by_id[rid])
            for k, v in ev.items():
                if v is not None and v != "":
                    merged[k] = v
            by_id[rid] = merged
    return [by_id[rid] for rid in order]


def classify_diff_paths(paths: list[str], *, from_worker: bool = False) -> dict[str, Any]:
    """Classify changed repo-relative paths into Tier 1a, Tier 1b, and Tier 2/3 + worker scope."""
    tier1a: list[str] = []
    tier1b: list[str] = []
    other: list[str] = []
    worker_disallowed: list[str] = []
    for raw in paths:
        p = raw.strip().replace("\\", "/")
        while True:
            p = p.lstrip("/")
            if p.startswith("./"):
                p = p[2:]
            else:
                break
        if not p:
            continue
        p = posixpath.normpath(p)
        if p == ".":
            continue
        if p in TIER1A_EXACT or p.startswith(TIER1A_PREFIXES) or p == ".." or p.startswith("../"):
            tier1a.append(p)
        elif p in TIER1B_EXACT or p.startswith(TIER1B_PREFIXES):
            tier1b.append(p)
        else:
            other.append(p)
        if from_worker and not (p.startswith("lib/") and p.endswith(".disp")):
            worker_disallowed.append(p)
    return {
        "tier1a": sorted(set(tier1a)),
        "tier1b": sorted(set(tier1b)),
        "tier2_3": sorted(set(other)),
        "worker_disallowed": sorted(set(worker_disallowed)),
        "blocked": bool(tier1a or worker_disallowed),
        "human_merge_required": bool(tier1a or tier1b),
    }


def scan_privacy(text: str, extra_forbidden: list[str] | None = None) -> list[str]:
    """Return list of privacy/secret pattern matches found in text."""
    hits: list[str] = []
    for pat in PRIVACY_PATTERNS:
        for m in pat.finditer(text):
            hits.append(m.group(0))
    for literal in extra_forbidden or []:
        if literal and literal in text:
            hits.append(literal)
    return hits[:25]
