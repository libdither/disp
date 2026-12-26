#!/usr/bin/env python
"""Control-initiated SSH Sync Bridge for Cross-Machine RSI Hub, CAS, and Blackboard.

Worker nodes only accept outbound SSH from the control node (via
`spark-run <remote> --no-sync -- ...`); they cannot initiate inbound HTTP to
the control node and SSH port forwarding (`-R`/`-L`) is disabled.

This module implements both a reusable library and a CLI that periodically
(or once via `--once`) synchronizes:
  1. Verified CAS objects (bidirectional SHA-256 delta sync with strict
     digest, size, magic-byte, and secret checks before atomic admission).
  2. Work queue & worker heartbeats (capability-aware push of pending tasks
     and idempotent pull of leased/done/failed results and worker metadata).
  3. Shared agent blackboard JSONL notes (bidirectional merge deduplicated by
     record `id`, preserving chronological timestamps and append order under
     permanent file locks).
"""

from __future__ import annotations

import argparse
import base64
from dataclasses import dataclass
import datetime as dt
import hashlib
import json
import math
import os
from pathlib import Path
import re
import shlex
import signal
import subprocess
import sys
import threading
import time
from typing import Any, Callable
import zlib

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

from rsi.blackboard import (
    MAX_RECORD_BYTES,
    _parse_utc_strict,
    atomic_write_bytes,
    blackboard_paths,
    ensure_safe_state_dir,
    format_utc,
    validate_record,
)
from rsi.common import (
    load_config,
    parse_utc,
    permanent_lock,
    read_json,
    read_jsonl,
    state_paths,
    write_json_atomic,
)
from rsi.hub import (
    ARTIFACT_KINDS,
    MAX_ARTIFACT_BYTES_DEFAULT,
    MAX_LEASE_S,
    MAX_META_JSON_BYTES,
    SAFE_ID_RE,
    SAFE_KIND_RE,
    SHA256_RE,
    VALID_ARCHES,
    HubError,
    HubState,
)

RESPONSE_MARKER = "HUB_SYNC_V1:"
BRIDGE_OWNER_PREFIX = "sync:"
SAFE_REMOTE_RE = re.compile(r"\A[A-Za-z0-9][A-Za-z0-9._-]{0,122}\Z")
SAFE_BB_ID_RE = re.compile(r"\A(?!.*\.\.)[A-Za-z0-9._:-]{1,128}\Z")
REMOTE_PATH_FORBIDDEN_RE = re.compile(r"[\x00-\x1f\x7f;|&$`'\"()<>*?\\]")
DEFAULT_REMOTE_STATE_DIR = "~/.local/state/disp-rsi"
DEFAULT_SYNC_CMD = "spark-run"
DEFAULT_INTERVAL_S = 30.0
DEFAULT_TIMEOUT_S = 60.0
MAX_REJECTIONS_RECORDED = 50
MAX_TASK_PAYLOAD_BYTES = 512 * 1024
MAX_TASK_ERROR_BYTES = 16 * 1024

TEXT_ARTIFACT_KINDS = frozenset({"wire_rule", "bit_cert", "proof_policy", "receipt"})
BINARY_MAGICS = (
    b"\x7fELF",
    b"#!",
    b"\x00asm",
    b"\xfe\xed\xfa\xce",
    b"\xfe\xed\xfa\xcf",
    b"\xce\xfa\xed\xfe",
    b"\xcf\xfa\xed\xfe",
    b"\xca\xfe\xba\xbe",
)
BUNDLE_MAGICS = (
    b"\x1f\x8b",
    b"\x28\xb5\x2f\xfd",
    b"PK\x03\x04",
    b"DISP",
    b"DMC1",
)

SECRET_PATTERNS = (
    re.compile(r"BEGIN [A-Z0-9 ]*PRIVATE KEY"),
    re.compile(r"\b(?:sk-[A-Za-z0-9_-]{20,}|ghp_[A-Za-z0-9]{20,}|github_pat_[A-Za-z0-9_]{20,}|AIza[0-9A-Za-z_-]{20,})\b"),
    re.compile(r"(?i)\b(?:bearer|authorization)\s*[:=]\s*[A-Za-z0-9._-]{20,}"),
)

SAFE_ENV_PASSTHROUGH = frozenset({
    "PATH",
    "HOME",
    "USER",
    "LOGNAME",
    "LANG",
    "LC_ALL",
    "LC_CTYPE",
    "TERM",
    "TMPDIR",
    "XDG_RUNTIME_DIR",
    "XDG_CONFIG_HOME",
    "XDG_STATE_HOME",
    "XDG_CACHE_HOME",
    "SSH_AUTH_SOCK",
    "TAILSCALE_SOCKET",
})
FORBIDDEN_SSH_SHORT_FLAGS = frozenset({"R", "L", "D", "W"})
SSH_ARG_SHORT_FLAGS = frozenset({"B", "b", "c", "E", "e", "F", "I", "i", "J", "l", "m", "O", "p", "Q", "S", "w"})
FORBIDDEN_SSH_OPTION_SUBSTRINGS = (
    "forward",
    "gatewayports",
    "permitlocalcommand",
    "localcommand",
    "proxycommand",
)

CommandRunner = Callable[[list[str], bytes, float], tuple[int, bytes, bytes]]


class SyncError(RuntimeError):
    """Base error raised when a remote sync RPC or transport step fails."""


class SyncTransportError(SyncError):
    """Raised on transport failure (timeout, disconnect, OSError, non-zero unframed exit)."""


class SyncRpcError(SyncError):
    """Raised when the remote agent returns a framed JSON error response for an RPC."""


class SyncVerificationError(ValueError):
    """Raised when a pulled or pushed object fails integrity, magic, size, or safety checks."""


@dataclass(frozen=True)
class RemoteSpec:
    """Configuration for one remote worker hub synced outbound from the control host."""

    name: str
    remote_state_dir: str = DEFAULT_REMOTE_STATE_DIR
    arch: str | None = None
    gpu: bool | None = None
    capabilities: tuple[str, ...] | None = None


def validate_remote_name(remote: str) -> str:
    """Validate remote host identifier, rejecting option injection and path traversal."""
    if not isinstance(remote, str):
        raise ValueError(f"remote name must be a string: {remote!r}")
    cleaned = remote.strip()
    if not cleaned or ".." in cleaned or not SAFE_REMOTE_RE.match(cleaned):
        raise ValueError(f"invalid remote name: {remote!r}")
    return cleaned


def validate_remote_state_dir(raw: str) -> str:
    """Validate remote state path without permitting traversal or shell metacharacters."""
    if not isinstance(raw, str):
        raise ValueError(f"remote_state_dir must be a string: {raw!r}")
    cleaned = raw.strip()
    if not cleaned or REMOTE_PATH_FORBIDDEN_RE.search(cleaned):
        raise ValueError(f"invalid remote_state_dir: {raw!r}")
    if not (cleaned.startswith("/") or cleaned == "~" or cleaned.startswith("~/")):
        raise ValueError(f"remote_state_dir must be absolute or '~/' relative: {raw!r}")
    parts = [p for p in cleaned.split("/") if p]
    if ".." in parts:
        raise ValueError(f"remote_state_dir must not contain '..': {raw!r}")
    if ".t3" in parts and "userdata" in parts:
        raise ValueError(f"remote_state_dir must not target T3 userdata: {raw!r}")
    return cleaned


def validate_sha256(digest: Any, label: str = "sha256") -> str:
    if not isinstance(digest, str) or not SHA256_RE.match(digest):
        raise SyncVerificationError(f"invalid {label}: must be 64 lowercase hex chars")
    return digest


def validate_task_id(task_id: Any) -> str:
    if not isinstance(task_id, str) or not SAFE_ID_RE.match(task_id):
        raise SyncVerificationError(f"invalid task_id: {task_id!r}")
    return task_id


def validate_worker_id(worker_id: Any) -> str:
    if not isinstance(worker_id, str) or not SAFE_ID_RE.match(worker_id):
        raise SyncVerificationError(f"invalid worker_id: {worker_id!r}")
    return worker_id


def validate_bb_id(rec_id: Any) -> str:
    if not isinstance(rec_id, str) or not SAFE_BB_ID_RE.match(rec_id):
        raise SyncVerificationError(f"invalid blackboard record id: {rec_id!r}")
    return rec_id


def contains_secret(text: str) -> bool:
    for pat in SECRET_PATTERNS:
        if pat.search(text):
            return True
    return False


def _is_int(value: Any) -> bool:
    return isinstance(value, int) and not isinstance(value, bool)


def _is_valid_json_obj_bytes(data: bytes) -> bool:
    try:
        parsed = json.loads(data.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError):
        return False
    return isinstance(parsed, dict)


def _sanitize_short_str(val: Any, *, max_len: int = 128) -> str:
    if val is None:
        return ""
    s = str(val).strip()
    if any(ord(ch) < 32 or ord(ch) == 127 for ch in s):
        raise SyncVerificationError("control characters are not allowed in metadata strings")
    return s[:max_len]


def verify_artifact_object(
    sha256: str,
    data: bytes,
    meta: dict[str, Any],
    *,
    max_bytes: int,
) -> dict[str, Any]:
    """Strictly verify SHA-256 digest, size bounds, magic bytes, and secret hygiene before CAS admission."""
    sha = validate_sha256(sha256)
    if not isinstance(data, (bytes, bytearray)):
        raise SyncVerificationError("artifact payload must be bytes")
    raw = bytes(data)
    if not isinstance(meta, dict):
        raise SyncVerificationError("artifact metadata must be a JSON object")

    meta_sha = meta.get("sha256")
    if meta_sha != sha:
        raise SyncVerificationError(f"metadata sha256 mismatch: expected {sha}, got {meta_sha!r}")

    kind = meta.get("kind")
    if not isinstance(kind, str) or kind not in ARTIFACT_KINDS:
        raise SyncVerificationError(f"invalid artifact kind: {kind!r}")

    if len(raw) > int(max_bytes):
        raise SyncVerificationError(f"artifact size {len(raw)} exceeds max_bytes {max_bytes}")

    declared_size = meta.get("size")
    if declared_size is not None:
        if not _is_int(declared_size) or declared_size < 0:
            raise SyncVerificationError(f"invalid declared artifact size: {declared_size!r}")
        if int(declared_size) != len(raw):
            raise SyncVerificationError(f"artifact size mismatch: meta={declared_size}, actual={len(raw)}")

    actual_sha = hashlib.sha256(raw).hexdigest()
    if actual_sha != sha:
        raise SyncVerificationError(f"sha256 mismatch: expected {sha}, actual {actual_sha}")

    extra_meta = meta.get("meta")
    if extra_meta is None:
        extra_meta = {}
    elif not isinstance(extra_meta, dict):
        raise SyncVerificationError("artifact extra meta must be a JSON object")
    extra_json = json.dumps(extra_meta, sort_keys=False)
    if len(extra_json.encode("utf-8")) > MAX_META_JSON_BYTES:
        raise SyncVerificationError("artifact extra meta exceeds 16 KiB limit")
    if contains_secret(extra_json):
        raise SyncVerificationError("artifact metadata matched forbidden secret pattern")

    if kind == "view_elf":
        if len(raw) < 4 or raw[:4] != b"\x7fELF":
            raise SyncVerificationError("view_elf artifact failed ELF magic verification")
    elif kind == "binary":
        if len(raw) < 2 or not any(raw.startswith(m) for m in BINARY_MAGICS):
            raise SyncVerificationError("binary artifact failed executable magic verification")
    elif kind == "mod_cache_bundle":
        is_tar = len(raw) >= 265 and raw[257:262] == b"ustar"
        is_magic = any(raw.startswith(m) for m in BUNDLE_MAGICS)
        if len(raw) < 2 or not (is_magic or is_tar or _is_valid_json_obj_bytes(raw)):
            raise SyncVerificationError("mod_cache_bundle artifact failed bundle magic verification")
    elif kind in TEXT_ARTIFACT_KINDS:
        if b"\x00" in raw:
            raise SyncVerificationError(f"{kind} artifact contains NUL bytes")
        try:
            text = raw.decode("utf-8")
        except UnicodeDecodeError as exc:
            raise SyncVerificationError(f"{kind} artifact is not valid UTF-8") from exc
        if contains_secret(text):
            raise SyncVerificationError(f"{kind} artifact matched forbidden secret pattern")

    producer = _sanitize_short_str(meta.get("producer", ""))
    task_id = _sanitize_short_str(meta.get("task_id", ""))
    if task_id:
        validate_task_id(task_id)
    verified_by = _sanitize_short_str(meta.get("verified_by", ""))

    return {
        "sha256": sha,
        "kind": kind,
        "size": len(raw),
        "producer": producer,
        "task_id": task_id,
        "verified_by": verified_by,
        "meta": dict(extra_meta),
    }


def _record_rejection(rejections: list[str] | None, msg: str) -> None:
    if rejections is not None and len(rejections) < MAX_REJECTIONS_RECORDED:
        rejections.append(msg)


def _bridge_lease_owner(remote_name: str) -> str:
    return f"{BRIDGE_OWNER_PREFIX}{remote_name}"


def _canonical_utc_str(raw: Any) -> str:
    if isinstance(raw, str):
        parsed = parse_utc(raw.strip())
        if parsed is not None:
            return format_utc(parsed)
    return str(raw or "")


def scrubbed_subprocess_env() -> dict[str, str]:
    """Return a minimal allowlisted subprocess environment stripped of tokens, API keys, and secrets."""
    out = {k: v for k, v in os.environ.items() if k in SAFE_ENV_PASSTHROUGH}
    out.setdefault("PATH", os.environ.get("PATH", "/usr/bin:/bin"))
    out.setdefault("LANG", "C.UTF-8")
    return out


# Self-contained pure-stdlib remote agent executed via `spark-run <remote> --no-sync -- python -c ...`.
# Strictly accesses only allowlisted CAS, queue, worker, and blackboard files under `state_dir`.
REMOTE_AGENT_PY = r"""
import base64, datetime as dt, fcntl, hashlib, json, os, platform, re, sys, tempfile
from contextlib import contextmanager
from pathlib import Path

MARKER = "HUB_SYNC_V1:"
SHA256_RE = re.compile(r"\A[0-9a-f]{64}\Z")
SAFE_ID_RE = re.compile(r"\A(?!.*\.\.)[A-Za-z0-9._:-]{1,128}\Z")
SAFE_KIND_RE = re.compile(r"\A[A-Za-z0-9._-]{1,64}\Z")
ARTIFACT_KINDS = frozenset({"wire_rule", "bit_cert", "proof_policy", "view_elf", "mod_cache_bundle", "binary", "receipt"})
VALID_ARCHES = frozenset({"any", "aarch64", "x86_64"})
VALID_BB_KINDS = frozenset({"finding", "claim", "release", "tool", "alert"})
MAX_BB_BYTES = 16 * 1024

def emit(obj):
    sys.stdout.write(MARKER + json.dumps(obj, separators=(",", ":"), sort_keys=False) + "\n")
    sys.stdout.flush()

def now_dt():
    return dt.datetime.now(dt.timezone.utc)

def fmt_utc(d):
    return d.astimezone(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%S.%fZ")

def parse_utc(ts):
    if not isinstance(ts, str) or not ts.strip():
        return None
    s = ts.strip()
    if s.endswith(("Z", "z")):
        s = s[:-1] + "+00:00"
    try:
        d = dt.datetime.fromisoformat(s)
    except ValueError:
        return None
    if d.tzinfo is None:
        return None
    return d.astimezone(dt.timezone.utc)

def canon_ts(ts):
    d = parse_utc(ts)
    return fmt_utc(d) if d is not None else str(ts or "")

def detect_arch():
    m = platform.machine().lower()
    if m in ("aarch64", "arm64"):
        return "aarch64"
    if m in ("x86_64", "amd64"):
        return "x86_64"
    return "any"

def resolve_state_dir(raw):
    if not isinstance(raw, str) or not raw.strip():
        raise ValueError("missing state_dir")
    cleaned = raw.strip()
    parts = [p for p in cleaned.split("/") if p]
    if ".." in parts:
        raise ValueError("path traversal in state_dir")
    p = Path(cleaned).expanduser().resolve()
    t3 = (Path.home() / ".t3" / "userdata").resolve()
    if p == t3 or t3 in p.parents:
        raise ValueError("state_dir cannot be inside T3 userdata")
    return p

@contextmanager
def perm_lock(lock_path):
    lock_path.parent.mkdir(parents=True, exist_ok=True)
    fd = os.open(lock_path, os.O_CREAT | os.O_RDWR, 0o644)
    try:
        fcntl.flock(fd, fcntl.LOCK_EX)
        yield
    finally:
        try:
            fcntl.flock(fd, fcntl.LOCK_UN)
        except OSError:
            pass
        os.close(fd)

def atomic_write(target, data):
    target.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(prefix=f".{target.name}.", dir=target.parent)
    try:
        with os.fdopen(fd, "wb") as f:
            f.write(data)
            f.flush()
            os.fsync(f.fileno())
        os.chmod(tmp, 0o644)
        os.replace(tmp, target)
    except Exception:
        try:
            os.unlink(tmp)
        except OSError:
            pass
        raise

def write_json_atomic(target, payload, io_lock):
    raw = (json.dumps(payload, indent=2, sort_keys=False) + "\n").encode("utf-8")
    with perm_lock(io_lock):
        atomic_write(target, raw)

def read_json(path):
    if not path.is_file():
        return None
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError):
        return None

def read_jsonl(path):
    if not path.is_file():
        return []
    out = []
    try:
        raw = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return []
    for ln in raw.splitlines():
        s = ln.strip()
        if not s:
            continue
        try:
            obj = json.loads(s)
        except json.JSONDecodeError:
            continue
        if isinstance(obj, dict):
            out.append(obj)
    return out

def sha256_file(path):
    h = hashlib.sha256()
    with path.open("rb") as f:
        while True:
            chunk = f.read(65536)
            if not chunk:
                break
            h.update(chunk)
    return h.hexdigest()

def handle(req):
    op = str(req.get("op") or "")
    base = resolve_state_dir(req.get("state_dir"))
    max_bytes = int(req.get("max_bytes", 64 * 1024 * 1024))
    if max_bytes <= 0:
        raise ValueError("max_bytes must be positive")
    locks = base / "locks"
    blobs_dir = (base / "cas" / "blobs").resolve()
    meta_dir = (base / "cas" / "meta").resolve()
    queue_path = base / "hub-queue.json"
    workers_path = base / "hub-workers.json"
    bb_path = base / "blackboard.jsonl"

    if op == "snapshot":
        cas_inv = {}
        if meta_dir.is_dir():
            for shard in sorted(meta_dir.iterdir()):
                if not shard.is_dir() or len(shard.name) != 2:
                    continue
                for mf in sorted(shard.glob("*.json")):
                    sha = mf.stem
                    if not SHA256_RE.match(sha) or sha[:2] != shard.name:
                        continue
                    mp = mf.resolve()
                    bp = (blobs_dir / sha[:2] / sha).resolve()
                    if meta_dir not in mp.parents or blobs_dir not in bp.parents or not mp.is_file() or not bp.is_file():
                        continue
                    m = read_json(mp)
                    if not isinstance(m, dict) or m.get("sha256") != sha:
                        continue
                    if m.get("kind") not in ARTIFACT_KINDS:
                        continue
                    try:
                        st_size = bp.stat().st_size
                    except OSError:
                        continue
                    cas_inv[sha] = {
                        "sha256": sha,
                        "kind": m.get("kind"),
                        "size": st_size,
                        "producer": str(m.get("producer") or ""),
                        "task_id": str(m.get("task_id") or ""),
                        "created_at": str(m.get("created_at") or ""),
                        "verified_by": str(m.get("verified_by") or ""),
                        "meta": m.get("meta") if isinstance(m.get("meta"), dict) else {},
                    }

        tasks = {}
        if queue_path.is_file():
            with perm_lock(locks / "hub_queue.lock"):
                q = read_json(queue_path)
                if isinstance(q, dict) and isinstance(q.get("tasks"), dict):
                    tasks = q["tasks"]

        workers = {}
        if workers_path.is_file():
            with perm_lock(locks / "hub_workers.lock"):
                w = read_json(workers_path)
                if isinstance(w, dict) and isinstance(w.get("workers"), dict):
                    workers = w["workers"]

        bb_ids = []
        seen_bb = set()
        if bb_path.is_file():
            with perm_lock(locks / "blackboard.lock"):
                for rec in read_jsonl(bb_path):
                    rid = str(rec.get("id") or "").strip()
                    if rid and SAFE_ID_RE.match(rid) and rid not in seen_bb:
                        seen_bb.add(rid)
                        bb_ids.append(rid)

        return {
            "ok": True,
            "ts": fmt_utc(now_dt()),
            "host_arch": detect_arch(),
            "cas": cas_inv,
            "tasks": tasks,
            "workers": workers,
            "blackboard_ids": bb_ids,
        }

    if op == "get_blob":
        sha = str(req.get("sha256") or "")
        if not SHA256_RE.match(sha):
            raise ValueError("invalid sha256")
        bp = (blobs_dir / sha[:2] / sha).resolve()
        mp = (meta_dir / sha[:2] / f"{sha}.json").resolve()
        if blobs_dir not in bp.parents or meta_dir not in mp.parents:
            raise ValueError("path escapes CAS root")
        if not bp.is_file() or not mp.is_file():
            return {"ok": False, "error": "not_found"}
        st_size = bp.stat().st_size
        if st_size > max_bytes:
            return {"ok": False, "error": "blob_too_large", "size": st_size}
        data = bp.read_bytes()
        if hashlib.sha256(data).hexdigest() != sha:
            return {"ok": False, "error": "remote_cas_corruption"}
        meta = read_json(mp)
        if not isinstance(meta, dict):
            return {"ok": False, "error": "corrupt_meta"}
        return {
            "ok": True,
            "sha256": sha,
            "meta": meta,
            "data_b64": base64.b64encode(data).decode("ascii"),
        }

    if op == "put_blob":
        sha = str(req.get("sha256") or "")
        if not SHA256_RE.match(sha):
            raise ValueError("invalid sha256")
        meta = req.get("meta")
        if not isinstance(meta, dict) or meta.get("kind") not in ARTIFACT_KINDS:
            raise ValueError("invalid meta")
        data = base64.b64decode(str(req.get("data_b64") or "").encode("ascii"), validate=True)
        if len(data) > max_bytes:
            raise ValueError("blob exceeds max_bytes")
        if hashlib.sha256(data).hexdigest() != sha:
            raise ValueError("sha256 mismatch on put_blob")
        bp = (blobs_dir / sha[:2] / sha).resolve()
        mp = (meta_dir / sha[:2] / f"{sha}.json").resolve()
        if blobs_dir not in bp.parents or meta_dir not in mp.parents:
            raise ValueError("path escapes CAS root")
        bp.parent.mkdir(parents=True, exist_ok=True)
        mp.parent.mkdir(parents=True, exist_ok=True)
        existed = False
        with perm_lock(locks / "hub_cas.lock"):
            if bp.is_file():
                if sha256_file(bp) != sha:
                    raise ValueError("existing remote CAS blob corrupted")
                existed = True
            else:
                atomic_write(bp, data)
            if not mp.is_file() or not existed:
                meta_obj = {
                    "sha256": sha,
                    "kind": str(meta["kind"]),
                    "size": len(data),
                    "producer": str(meta.get("producer") or ""),
                    "task_id": str(meta.get("task_id") or ""),
                    "created_at": str(meta.get("created_at") or fmt_utc(now_dt())),
                    "verified_by": str(meta.get("verified_by") or ""),
                    "meta": meta.get("meta") if isinstance(meta.get("meta"), dict) else {},
                }
                write_json_atomic(mp, meta_obj, locks / "hub_cas_io.lock")
        return {"ok": True, "sha256": sha, "existed": existed}

    if op == "pull_blackboard":
        want = req.get("want_ids")
        want_set = set(want) if isinstance(want, list) else None
        records = []
        if bb_path.is_file():
            with perm_lock(locks / "blackboard.lock"):
                for rec in read_jsonl(bb_path):
                    rid = str(rec.get("id") or "").strip()
                    if not rid or not SAFE_ID_RE.match(rid):
                        continue
                    if want_set is not None and rid not in want_set:
                        continue
                    raw = json.dumps(rec, sort_keys=False).encode("utf-8")
                    if len(raw) <= MAX_BB_BYTES:
                        records.append(rec)
        return {"ok": True, "records": records}

    if op == "push_state":
        incoming_tasks = req.get("tasks") or []
        incoming_bb = req.get("blackboard_records") or []
        tasks_added = 0
        tasks_skipped = 0
        accepted_task_ids = []
        if incoming_tasks:
            with perm_lock(locks / "hub_queue.lock"):
                q = read_json(queue_path)
                if not isinstance(q, dict) or not isinstance(q.get("tasks"), dict):
                    q = {"version": 1, "updated_at": fmt_utc(now_dt()), "tasks": {}}
                changed = False
                for t in incoming_tasks:
                    if not isinstance(t, dict):
                        continue
                    tid = str(t.get("task_id") or "")
                    kind = str(t.get("kind") or "")
                    arch = str(t.get("arch") or "any")
                    if not SAFE_ID_RE.match(tid) or not SAFE_KIND_RE.match(kind) or arch not in VALID_ARCHES:
                        continue
                    if tid in q["tasks"]:
                        tasks_skipped += 1
                        accepted_task_ids.append(tid)
                        continue
                    in_arts = []
                    bad_in = False
                    for sha in (t.get("input_artifacts") or []):
                        if not isinstance(sha, str) or not SHA256_RE.match(sha):
                            bad_in = True
                            break
                        in_arts.append(sha)
                    if bad_in:
                        continue
                    cur_iso = fmt_utc(now_dt())
                    q["tasks"][tid] = {
                        "task_id": tid,
                        "kind": kind,
                        "arch": arch,
                        "requires_gpu": bool(t.get("requires_gpu", False)),
                        "priority": int(t.get("priority", 0)),
                        "payload": t.get("payload") if isinstance(t.get("payload"), dict) else {},
                        "input_artifacts": in_arts,
                        "max_attempts": max(1, int(t.get("max_attempts", 3))),
                        "lease_s": float(t.get("lease_s", 300)),
                        "status": "pending",
                        "attempts": max(0, int(t.get("attempts", 0))),
                        "created_at": str(t.get("created_at") or cur_iso),
                        "updated_at": cur_iso,
                        "leased_by": None,
                        "lease_expires_at": None,
                        "result": None,
                        "output_artifacts": [],
                        "elapsed_s": None,
                        "error": None,
                    }
                    tasks_added += 1
                    accepted_task_ids.append(tid)
                    changed = True
                if changed:
                    q["updated_at"] = fmt_utc(now_dt())
                    write_json_atomic(queue_path, q, locks / "hub_queue_io.lock")

        bb_added = 0
        bb_skipped = 0
        if incoming_bb:
            with perm_lock(locks / "blackboard.lock"):
                existing = []
                seen = set()
                for rec in read_jsonl(bb_path):
                    rid = str(rec.get("id") or "").strip()
                    if not rid or rid in seen:
                        continue
                    seen.add(rid)
                    norm_ex = dict(rec)
                    d_ex = parse_utc(norm_ex.get("ts"))
                    if d_ex is not None:
                        norm_ex["ts"] = fmt_utc(d_ex)
                    d_exp = parse_utc(norm_ex.get("expires_at"))
                    if d_exp is not None:
                        norm_ex["expires_at"] = fmt_utc(d_exp)
                    existing.append(norm_ex)
                merged = list(existing)
                changed = False
                for rec in incoming_bb:
                    if not isinstance(rec, dict):
                        continue
                    rid = str(rec.get("id") or "").strip()
                    if not rid or not SAFE_ID_RE.match(rid):
                        continue
                    if rec.get("kind") not in VALID_BB_KINDS:
                        continue
                    if not str(rec.get("author") or "").strip() or not str(rec.get("topic") or "").strip():
                        continue
                    if rid in seen:
                        bb_skipped += 1
                        continue
                    norm_in = dict(rec)
                    raw_ts = norm_in.get("ts")
                    if raw_ts is None or raw_ts == "":
                        norm_in["ts"] = fmt_utc(now_dt())
                    else:
                        d_in = parse_utc(raw_ts)
                        if d_in is None:
                            continue
                        norm_in["ts"] = fmt_utc(d_in)
                    raw_exp = norm_in.get("expires_at")
                    if raw_exp is not None and raw_exp != "":
                        d_exp = parse_utc(raw_exp)
                        if d_exp is None:
                            continue
                        norm_in["expires_at"] = fmt_utc(d_exp)
                    raw = json.dumps(norm_in, sort_keys=False).encode("utf-8")
                    if len(raw) > MAX_BB_BYTES:
                        continue
                    seen.add(rid)
                    merged.append(norm_in)
                    bb_added += 1
                    changed = True
                if changed:
                    merged.sort(key=lambda r: (canon_ts(r.get("ts")), str(r.get("id") or "")))
                    body = "".join(json.dumps(r, sort_keys=False) + "\n" for r in merged).encode("utf-8")
                    atomic_write(bb_path, body)

        return {
            "ok": True,
            "tasks_added": tasks_added,
            "tasks_skipped": tasks_skipped,
            "accepted_task_ids": accepted_task_ids,
            "bb_added": bb_added,
            "bb_skipped": bb_skipped,
        }

    raise ValueError(f"unknown op: {op!r}")

try:
    req = json.loads(sys.stdin.read())
    emit(handle(req))
except Exception as exc:
    emit({"ok": False, "error": str(exc)[:300]})
    sys.exit(1)
""".strip()


def build_remote_python_command() -> str:
    compressed = zlib.compress(REMOTE_AGENT_PY.encode("utf-8"), level=9)
    b64 = base64.b64encode(compressed).decode("ascii")
    return f'python -c \'import base64,zlib; exec(zlib.decompress(base64.b64decode("{b64}")).decode("utf-8"))\''


def _validate_ssh_option_value(opt_val: str) -> None:
    lowered = opt_val.strip().lower()
    if any(bad in lowered for bad in FORBIDDEN_SSH_OPTION_SUBSTRINGS):
        raise ValueError(f"forbidden SSH option in sync_cmd: {opt_val!r}")


def _validate_sync_cmd_args(args: list[str]) -> None:
    i = 0
    n = len(args)
    while i < n:
        tok = args[i]
        if tok == "--":
            raise ValueError("option terminator '--' is forbidden in sync_cmd")
        if tok == "--option":
            if i + 1 >= n:
                raise ValueError("missing value for '--option' in sync_cmd")
            _validate_ssh_option_value(args[i + 1])
            i += 2
            continue
        if tok.startswith("--option="):
            _validate_ssh_option_value(tok[len("--option="):])
            i += 1
            continue
        if tok.startswith("-") and not tok.startswith("--") and len(tok) > 1:
            flags = tok[1:]
            consumed_next = False
            for idx, ch in enumerate(flags):
                if ch in FORBIDDEN_SSH_SHORT_FLAGS:
                    raise ValueError(f"SSH forwarding flag is forbidden in sync_cmd: {tok!r}")
                if ch == "o":
                    rest = flags[idx + 1:]
                    if rest:
                        _validate_ssh_option_value(rest)
                    else:
                        if i + 1 >= n:
                            raise ValueError("missing value for '-o' in sync_cmd")
                        _validate_ssh_option_value(args[i + 1])
                        consumed_next = True
                    break
                if ch in SSH_ARG_SHORT_FLAGS:
                    if idx + 1 >= len(flags):
                        consumed_next = True
                    break
            i += 2 if consumed_next else 1
            continue
        i += 1


def build_transport_cmd(sync_cmd: str | list[str], remote: str, remote_py_cmd: str) -> list[str]:
    """Construct outbound-only transport argv (no `-R`/`-L`/`-D`/`-W` or forwarding options ever allowed)."""
    host = validate_remote_name(remote)
    if isinstance(sync_cmd, str):
        parts = shlex.split(sync_cmd)
    else:
        parts = [str(p) for p in sync_cmd if str(p)]
    if not parts:
        raise ValueError("sync_cmd must not be empty")
    _validate_sync_cmd_args(parts[1:])

    exe_name = Path(parts[0]).name
    if exe_name == "ssh":
        return [
            *parts,
            "-T",
            "-o",
            "ClearAllForwardings=yes",
            "-o",
            "BatchMode=yes",
            "-o",
            "ConnectTimeout=10",
            "-o",
            "StrictHostKeyChecking=accept-new",
            "--",
            host,
            remote_py_cmd,
        ]
    return [*parts, host, "--no-sync", "--", remote_py_cmd]


def default_command_runner(argv: list[str], stdin_bytes: bytes, timeout_s: float) -> tuple[int, bytes, bytes]:
    proc = subprocess.run(
        argv,
        input=stdin_bytes,
        capture_output=True,
        timeout=timeout_s,
        env=scrubbed_subprocess_env(),
    )
    return proc.returncode, proc.stdout, proc.stderr


def _reject_nonfinite(constant: str) -> Any:
    raise ValueError(f"non-finite JSON constant is not allowed: {constant}")


def parse_remote_response(stdout_bytes: bytes) -> dict[str, Any]:
    text = stdout_bytes.decode("utf-8", errors="replace")
    for line in reversed(text.splitlines()):
        s = line.strip()
        if s.startswith(RESPONSE_MARKER):
            payload_str = s[len(RESPONSE_MARKER):]
            try:
                obj = json.loads(payload_str, parse_constant=_reject_nonfinite)
            except (json.JSONDecodeError, ValueError) as exc:
                raise SyncTransportError(f"malformed JSON in remote sync response: {exc}") from exc
            if not isinstance(obj, dict):
                raise SyncTransportError("remote sync response must be a JSON object")
            return obj
    raise SyncTransportError("remote sync command produced no framed HUB_SYNC_V1 response")


def invoke_remote_rpc(
    target: RemoteSpec,
    payload: dict[str, Any],
    *,
    sync_cmd: str | list[str] = DEFAULT_SYNC_CMD,
    timeout_s: float = DEFAULT_TIMEOUT_S,
    max_bytes: int = MAX_ARTIFACT_BYTES_DEFAULT,
    runner: CommandRunner = default_command_runner,
) -> dict[str, Any]:
    host = validate_remote_name(target.name)
    remote_dir = validate_remote_state_dir(target.remote_state_dir)
    req = dict(payload)
    req["state_dir"] = remote_dir
    req["max_bytes"] = int(max_bytes)

    argv = build_transport_cmd(sync_cmd, host, build_remote_python_command())
    stdin_bytes = json.dumps(req, separators=(",", ":"), sort_keys=False).encode("utf-8")
    try:
        rc, out_b, err_b = runner(argv, stdin_bytes, float(timeout_s))
    except subprocess.TimeoutExpired as exc:
        raise SyncTransportError(f"remote '{host}' timed out after {timeout_s}s") from exc
    except OSError as exc:
        raise SyncTransportError(f"remote '{host}' transport failed: {exc}") from exc

    try:
        parsed = parse_remote_response(out_b)
    except SyncTransportError:
        if rc != 0:
            err_msg = (err_b or out_b).decode("utf-8", errors="replace").strip()[:240]
            raise SyncTransportError(f"remote '{host}' exited {rc}: {err_msg}")
        raise

    if not parsed.get("ok"):
        err_detail = str(parsed.get("error") or f"exit code {rc}")[:240]
        raise SyncRpcError(f"remote '{host}' RPC {req.get('op')!r} failed: {err_detail}")
    if rc != 0:
        err_msg = (err_b or out_b).decode("utf-8", errors="replace").strip()[:240]
        raise SyncTransportError(f"remote '{host}' transport exited {rc}: {err_msg}")
    return parsed


def _list_local_cas_inventory(hub: HubState) -> dict[str, dict[str, Any]]:
    inv: dict[str, dict[str, Any]] = {}
    if not hub.cas_meta_dir.is_dir():
        return inv
    meta_root = hub.cas_meta_dir.resolve()
    blobs_root = hub.cas_blobs_dir.resolve()
    for shard in sorted(hub.cas_meta_dir.iterdir()):
        if not shard.is_dir() or len(shard.name) != 2:
            continue
        for mf in sorted(shard.glob("*.json")):
            sha = mf.stem
            if not SHA256_RE.match(sha) or sha[:2] != shard.name:
                continue
            mp = mf.resolve()
            bp = (blobs_root / sha[:2] / sha).resolve()
            if meta_root not in mp.parents or blobs_root not in bp.parents or not bp.is_file():
                continue
            m = read_json(mp)
            if not isinstance(m, dict) or m.get("sha256") != sha or m.get("kind") not in ARTIFACT_KINDS:
                continue
            inv[sha] = m
    return inv


def _task_matches_remote(
    task: dict[str, Any],
    target: RemoteSpec,
    remote_workers: dict[str, Any],
    remote_host_arch: str,
) -> bool:
    payload = task.get("payload")
    if isinstance(payload, dict):
        pinned_remote = payload.get("target_remote")
        if isinstance(pinned_remote, str) and pinned_remote.strip() and pinned_remote.strip() != target.name:
            return False

    task_arch = str(task.get("arch") or "any")
    task_kind = str(task.get("kind") or "")
    req_gpu = bool(task.get("requires_gpu", False))

    if target.arch is not None and task_arch != "any" and task_arch != target.arch:
        return False
    if target.gpu is not None and req_gpu and not target.gpu:
        return False
    if target.capabilities is not None and task_kind not in target.capabilities:
        return False

    valid_workers = [w for w in remote_workers.values() if isinstance(w, dict)]
    if valid_workers:
        for w in valid_workers:
            w_arch = str(w.get("arch") or "any")
            if task_arch != "any" and w_arch != "any" and task_arch != w_arch:
                continue
            if req_gpu and not bool(w.get("gpu", False)):
                continue
            w_caps = w.get("capabilities")
            if isinstance(w_caps, list) and len(w_caps) > 0:
                if task_kind not in w_caps:
                    continue
            return True
        return False

    # No workers registered yet on remote: check host architecture if known.
    if task_arch != "any" and remote_host_arch in ("aarch64", "x86_64") and task_arch != remote_host_arch:
        return False
    return True


def _sanitize_remote_worker(worker_id: str, raw: dict[str, Any], remote_name: str, fallback_iso: str) -> dict[str, Any]:
    wid = validate_worker_id(worker_id)
    arch = str(raw.get("arch") or "any").strip()
    if arch not in VALID_ARCHES:
        arch = "any"
    raw_cores = raw.get("cores", 1)
    cores = max(1, int(raw_cores)) if _is_int(raw_cores) else 1
    raw_caps = raw.get("capabilities")
    caps: list[str] = []
    if isinstance(raw_caps, list):
        for c in raw_caps:
            if isinstance(c, str) and SAFE_KIND_RE.match(c.strip()):
                caps.append(c.strip())
    active_tid = raw.get("active_task_id")
    if active_tid is not None:
        active_tid = str(active_tid).strip()
        if not active_tid or not SAFE_ID_RE.match(active_tid):
            active_tid = None
    last_seen_raw = str(raw.get("last_seen") or "")
    last_seen_dt = parse_utc(last_seen_raw)
    last_seen = format_utc(last_seen_dt) if last_seen_dt else fallback_iso
    tasks_done = int(raw.get("tasks_done", 0)) if _is_int(raw.get("tasks_done", 0)) else 0
    arts_pub = int(raw.get("artifacts_published", 0)) if _is_int(raw.get("artifacts_published", 0)) else 0
    return {
        "worker_id": wid,
        "host": _sanitize_short_str(raw.get("host") or remote_name),
        "remote": remote_name,
        "arch": arch,
        "cores": cores,
        "gpu": bool(raw.get("gpu", False)),
        "capabilities": caps,
        "last_seen": last_seen,
        "active_task_id": active_tid,
        "tasks_done": max(0, tasks_done),
        "artifacts_published": max(0, arts_pub),
    }


def _merge_remote_workers_into_hub(
    hub: HubState,
    remote_workers: dict[str, Any],
    remote_name: str,
    rejections: list[str],
) -> int:
    if not isinstance(remote_workers, dict) or not remote_workers:
        return 0
    fallback_iso = hub.now_iso()
    synced = 0
    with hub._mu_workers, permanent_lock(hub.workers_tx_lock, blocking=True):
        data = hub._load_workers_unlocked()
        workers = data["workers"]
        changed = False
        for raw_wid, raw_rec in remote_workers.items():
            if not isinstance(raw_rec, dict):
                continue
            try:
                clean = _sanitize_remote_worker(str(raw_wid), raw_rec, remote_name, fallback_iso)
            except SyncVerificationError as exc:
                _record_rejection(rejections, f"worker {raw_wid!r}: {exc}")
                continue
            wid = clean["worker_id"]
            existing = workers.get(wid)
            if existing is None:
                workers[wid] = clean
                changed = True
                synced += 1
            else:
                merged = dict(existing)
                ex_dt = parse_utc(str(existing.get("last_seen") or ""))
                new_dt = parse_utc(clean["last_seen"])
                if ex_dt is None or (new_dt is not None and new_dt >= ex_dt):
                    merged["host"] = clean["host"]
                    merged["remote"] = remote_name
                    merged["arch"] = clean["arch"]
                    merged["cores"] = clean["cores"]
                    merged["gpu"] = clean["gpu"]
                    merged["capabilities"] = clean["capabilities"]
                    merged["last_seen"] = clean["last_seen"]
                    merged["active_task_id"] = clean["active_task_id"]
                merged["tasks_done"] = max(int(existing.get("tasks_done", 0)), clean["tasks_done"])
                merged["artifacts_published"] = max(
                    int(existing.get("artifacts_published", 0)),
                    clean["artifacts_published"],
                )
                if merged != existing:
                    workers[wid] = merged
                    changed = True
                synced += 1
        if changed:
            hub._save_workers_unlocked(data)
    return synced


def _parse_optional_utc(raw: Any, label: str) -> tuple[dt.datetime | None, str | None]:
    if raw is None or raw == "":
        return None, None
    if not isinstance(raw, str):
        raise SyncVerificationError(f"invalid {label}: must be an ISO-8601 UTC string")
    try:
        parsed = _parse_utc_strict(raw, label)
    except ValueError as exc:
        raise SyncVerificationError(str(exc)) from exc
    return parsed, format_utc(parsed)


def _parse_optional_worker_id(raw: Any, label: str) -> str | None:
    if raw is None or raw == "":
        return None
    if not isinstance(raw, str):
        raise SyncVerificationError(f"invalid {label}: must be a string")
    cleaned = _sanitize_short_str(raw)
    if not cleaned or not SAFE_ID_RE.match(cleaned):
        raise SyncVerificationError(f"invalid {label}: {raw!r}")
    return cleaned


def _parse_sha_list(raw: Any, field: str, item_label: str) -> list[str]:
    if raw is None:
        return []
    if not isinstance(raw, list):
        raise SyncVerificationError(f"{field} must be a list")
    return [validate_sha256(s, item_label) for s in raw]


def _validate_json_field(val: Any, label: str, max_bytes: int = MAX_TASK_PAYLOAD_BYTES) -> None:
    encoded = json.dumps(val, sort_keys=False, allow_nan=False)
    if len(encoded.encode("utf-8")) > max_bytes:
        raise SyncVerificationError(f"{label} exceeds size limit")
    if contains_secret(encoded):
        raise SyncVerificationError(f"{label} matched forbidden secret pattern")


def _parse_remote_task(raw_tid: Any, rt: dict[str, Any]) -> dict[str, Any]:
    """Validate and normalize all untrusted remote task fields before queue admission."""
    tid = validate_task_id(raw_tid)
    if rt.get("task_id") is not None and str(rt.get("task_id")) != tid:
        raise SyncVerificationError("task_id key mismatch")

    kind = rt.get("kind")
    if not isinstance(kind, str) or not SAFE_KIND_RE.match(kind):
        raise SyncVerificationError(f"invalid task kind: {kind!r}")

    status = rt.get("status")
    if not isinstance(status, str) or status not in ("pending", "leased", "done", "failed"):
        raise SyncVerificationError(f"invalid task status: {status!r}")

    out_arts = _parse_sha_list(rt.get("output_artifacts"), "output_artifacts", "output_artifact")
    in_arts = _parse_sha_list(rt.get("input_artifacts"), "input_artifacts", "input_artifact")
    _validate_json_field(rt.get("result"), "task result")

    raw_err = rt.get("error")
    if raw_err is None:
        err_text: str | None = None
    elif not isinstance(raw_err, str):
        raise SyncVerificationError("task error must be a string")
    elif len(raw_err.encode("utf-8")) > MAX_TASK_ERROR_BYTES:
        raise SyncVerificationError(f"task error exceeds {MAX_TASK_ERROR_BYTES} bytes")
    elif contains_secret(raw_err):
        raise SyncVerificationError("task error matched forbidden secret pattern")
    else:
        err_text = raw_err

    completed_by = _parse_optional_worker_id(rt.get("completed_by"), "completed_by")
    leased_by = _parse_optional_worker_id(rt.get("leased_by"), "leased_by")

    raw_attempts = rt.get("attempts")
    if raw_attempts is None:
        attempts: int | None = None
    elif _is_int(raw_attempts) and raw_attempts >= 0:
        attempts = int(raw_attempts)
    else:
        raise SyncVerificationError(f"invalid attempts: {raw_attempts!r}")

    raw_elapsed = rt.get("elapsed_s")
    if raw_elapsed is None:
        elapsed_val: float | None = None
    elif isinstance(raw_elapsed, (int, float)) and not isinstance(raw_elapsed, bool) and math.isfinite(float(raw_elapsed)) and float(raw_elapsed) >= 0.0:
        elapsed_val = float(raw_elapsed)
    else:
        raise SyncVerificationError(f"invalid elapsed_s: {raw_elapsed!r}")

    lease_exp_dt, lease_exp_iso = _parse_optional_utc(rt.get("lease_expires_at"), "lease_expires_at")
    updated_dt, updated_iso = _parse_optional_utc(rt.get("updated_at"), "updated_at")
    _, completed_iso = _parse_optional_utc(rt.get("completed_at"), "completed_at")
    _, created_iso = _parse_optional_utc(rt.get("created_at"), "created_at")
    if status == "leased" and lease_exp_dt is None:
        raise SyncVerificationError("leased task requires valid lease_expires_at")

    raw_payload = rt.get("payload")
    if raw_payload is None:
        payload: dict[str, Any] = {}
    elif isinstance(raw_payload, dict):
        _validate_json_field(raw_payload, "task payload")
        payload = raw_payload
    else:
        raise SyncVerificationError("task payload must be a JSON object")

    arch = str(rt.get("arch") or "any")
    arch = arch if arch in VALID_ARCHES else "any"
    raw_prio = rt.get("priority", 0)
    raw_max_att = rt.get("max_attempts", 3)
    raw_lease = rt.get("lease_s", 300)
    lease_val = (
        min(MAX_LEASE_S, float(raw_lease))
        if isinstance(raw_lease, (int, float)) and not isinstance(raw_lease, bool) and math.isfinite(float(raw_lease)) and float(raw_lease) > 0
        else 300.0
    )

    return {
        "task_id": tid,
        "kind": kind,
        "status": status,
        "arch": arch,
        "requires_gpu": bool(rt.get("requires_gpu", False)),
        "priority": int(raw_prio) if _is_int(raw_prio) else 0,
        "payload": payload,
        "input_artifacts": in_arts,
        "output_artifacts": out_arts,
        "max_attempts": max(1, int(raw_max_att)) if _is_int(raw_max_att) else 3,
        "lease_s": lease_val,
        "attempts": attempts,
        "result": rt.get("result"),
        "elapsed_s": elapsed_val,
        "error": err_text,
        "leased_by": leased_by,
        "lease_expires_dt": lease_exp_dt,
        "lease_expires_at": lease_exp_iso,
        "completed_by": completed_by,
        "completed_at": completed_iso,
        "created_at": created_iso,
        "updated_dt": updated_dt,
        "updated_at": updated_iso,
    }


def _apply_terminal_task_state(
    existing: dict[str, Any],
    status: str,
    parsed: dict[str, Any],
    cur_attempts: int,
    now_iso: str,
) -> None:
    existing["status"] = status
    existing["result"] = parsed["result"]
    existing["output_artifacts"] = parsed["output_artifacts"]
    existing["elapsed_s"] = parsed["elapsed_s"]
    existing["error"] = parsed["error"]
    existing["leased_by"] = None
    existing["lease_expires_at"] = None
    existing["completed_by"] = parsed["completed_by"]
    existing["completed_at"] = parsed["completed_at"] or now_iso
    existing["attempts"] = max(cur_attempts, parsed["attempts"] or 0)
    existing["updated_at"] = parsed["updated_at"] or now_iso


def _bridge_lease_duration(task: dict[str, Any], bridge_lease_s: float | None) -> float:
    if bridge_lease_s is not None:
        return min(MAX_LEASE_S, max(0.001, float(bridge_lease_s)))
    raw = task.get("lease_s", 300)
    if isinstance(raw, (int, float)) and not isinstance(raw, bool) and math.isfinite(float(raw)) and float(raw) > 0:
        return min(MAX_LEASE_S, max(0.001, float(raw)))
    return 300.0


def _merge_remote_tasks_into_hub(
    hub: HubState,
    remote_tasks: dict[str, Any],
    remote_workers: dict[str, Any],
    remote_name: str,
    rejected_shas: set[str],
    rejections: list[str],
    *,
    bridge_lease_s: float | None = None,
) -> tuple[int, int]:
    """Pull remote task progress, lease heartbeats, and terminal results into control hub idempotently."""
    if not isinstance(remote_tasks, dict) or not remote_tasks:
        return 0, 0
    pulled = 0
    rejected = 0
    now_dt = hub.now()
    now_iso = format_utc(now_dt)
    bridge_owner = _bridge_lease_owner(remote_name)

    with hub._mu_workers, permanent_lock(hub.workers_tx_lock, blocking=True):
        hub_workers = dict(hub._load_workers_unlocked()["workers"])
    remote_worker_ids = {
        wid for wid, w in hub_workers.items()
        if isinstance(w, dict) and w.get("remote") == remote_name
    }
    for raw_wid in (remote_workers or {}):
        if isinstance(raw_wid, str) and SAFE_ID_RE.match(raw_wid):
            remote_worker_ids.add(raw_wid)
    other_worker_ids = {
        wid for wid, w in hub_workers.items()
        if isinstance(w, dict) and w.get("remote") != remote_name
    }

    def _is_owned_by_remote(cur_leased_by: Any, rt_leased_by: str | None, rt_completed_by: str | None) -> bool:
        if not isinstance(cur_leased_by, str) or not cur_leased_by:
            return False
        if cur_leased_by == bridge_owner:
            return True
        if cur_leased_by.startswith(BRIDGE_OWNER_PREFIX):
            return False
        if cur_leased_by in remote_worker_ids:
            return True
        if cur_leased_by in other_worker_ids:
            return False
        return cur_leased_by in (rt_leased_by, rt_completed_by)

    with hub._mu_queue, permanent_lock(hub.queue_tx_lock, blocking=True):
        q = hub._load_queue_unlocked()
        tasks = q["tasks"]
        changed = False

        for raw_tid, rt in remote_tasks.items():
            if not isinstance(rt, dict):
                rejected += 1
                _record_rejection(rejections, f"task {raw_tid!r}: record must be a JSON object")
                continue
            try:
                parsed = _parse_remote_task(raw_tid, rt)
            except (SyncVerificationError, ValueError, TypeError) as exc:
                rejected += 1
                _record_rejection(rejections, f"task {raw_tid!r}: {exc}")
                continue

            tid = parsed["task_id"]
            status = parsed["status"]
            out_arts = parsed["output_artifacts"]

            if status == "done":
                bad_outputs = [s for s in out_arts if s in rejected_shas or not hub.artifact_exists(s)]
                if bad_outputs:
                    rejected += 1
                    _record_rejection(
                        rejections,
                        f"task {tid}: refused done state due to missing/unverified output_artifacts {bad_outputs[:3]}",
                    )
                    continue

            existing = tasks.get(tid)
            if existing is not None:
                cur_status = str(existing.get("status") or "pending")
                cur_attempts = int(existing.get("attempts", 0)) if _is_int(existing.get("attempts", 0)) else 0
                cur_leased_by = existing.get("leased_by")
                rt_attempts = parsed["attempts"] or 0
                owned = (cur_status == "leased") and _is_owned_by_remote(
                    cur_leased_by, parsed["leased_by"], parsed["completed_by"]
                )

                if status == "done":
                    if cur_status == "done":
                        continue
                    can_accept_done = (
                        cur_status == "pending"
                        or owned
                        or (cur_status == "failed" and existing.get("error") == "lease_expired_max_attempts")
                    )
                    if not can_accept_done:
                        continue
                    _apply_terminal_task_state(existing, "done", parsed, cur_attempts, now_iso)
                    changed = True
                    pulled += 1
                elif status == "failed":
                    if cur_status in ("done", "failed") or (cur_status == "leased" and not owned):
                        continue
                    _apply_terminal_task_state(existing, "failed", parsed, cur_attempts, now_iso)
                    changed = True
                    pulled += 1
                elif status == "leased":
                    if cur_status in ("done", "failed"):
                        continue
                    rt_exp_dt = parsed["lease_expires_dt"]
                    rt_exp_iso = parsed["lease_expires_at"]
                    rt_upd_dt = parsed["updated_dt"]
                    rt_upd_iso = parsed["updated_at"] or now_iso
                    if cur_status == "pending":
                        if rt_exp_dt is not None and rt_exp_dt > now_dt:
                            existing["status"] = "leased"
                            existing["leased_by"] = parsed["leased_by"] or bridge_owner
                            existing["lease_expires_at"] = rt_exp_iso
                            existing["attempts"] = max(cur_attempts, rt_attempts)
                            existing["updated_at"] = rt_upd_iso
                            changed = True
                            pulled += 1
                    elif owned:
                        cur_exp_dt = parse_utc(str(existing.get("lease_expires_at") or ""))
                        cur_upd_dt = parse_utc(str(existing.get("updated_at") or ""))
                        new_leased_by = parsed["leased_by"] or cur_leased_by
                        new_attempts = max(cur_attempts, rt_attempts)
                        if rt_exp_dt is not None and (cur_exp_dt is None or rt_exp_dt > cur_exp_dt):
                            new_exp_iso = rt_exp_iso
                        else:
                            new_exp_iso = existing.get("lease_expires_at")
                        if rt_upd_dt is not None and (cur_upd_dt is None or rt_upd_dt > cur_upd_dt):
                            new_upd_iso = rt_upd_iso
                        else:
                            new_upd_iso = existing.get("updated_at") or now_iso
                        if (
                            new_leased_by != cur_leased_by
                            or new_exp_iso != existing.get("lease_expires_at")
                            or new_attempts != cur_attempts
                            or new_upd_iso != existing.get("updated_at")
                        ):
                            existing["leased_by"] = new_leased_by
                            existing["lease_expires_at"] = new_exp_iso
                            existing["attempts"] = new_attempts
                            existing["updated_at"] = new_upd_iso
                            changed = True
                            pulled += 1
                elif status == "pending" and owned:
                    # Remote still owns the task as pending; renew the bridge lease expiry monotonically.
                    cur_exp_dt = parse_utc(str(existing.get("lease_expires_at") or ""))
                    dur = _bridge_lease_duration(existing, bridge_lease_s)
                    renewed_exp_dt = now_dt + dt.timedelta(seconds=dur)
                    new_attempts = max(cur_attempts, rt_attempts)
                    if (
                        cur_leased_by != bridge_owner
                        or new_attempts != cur_attempts
                        or cur_exp_dt is None
                        or renewed_exp_dt > cur_exp_dt
                    ):
                        existing["leased_by"] = bridge_owner
                        if cur_exp_dt is None or renewed_exp_dt > cur_exp_dt:
                            existing["lease_expires_at"] = format_utc(renewed_exp_dt)
                        existing["attempts"] = new_attempts
                        existing["updated_at"] = now_iso
                        changed = True
            elif status in ("done", "failed"):
                tasks[tid] = {
                    "task_id": tid,
                    "kind": parsed["kind"],
                    "arch": parsed["arch"],
                    "requires_gpu": parsed["requires_gpu"],
                    "priority": parsed["priority"],
                    "payload": parsed["payload"],
                    "input_artifacts": parsed["input_artifacts"],
                    "max_attempts": parsed["max_attempts"],
                    "lease_s": parsed["lease_s"],
                    "status": status,
                    "attempts": parsed["attempts"] if parsed["attempts"] is not None else 1,
                    "created_at": parsed["created_at"] or now_iso,
                    "updated_at": parsed["updated_at"] or now_iso,
                    "leased_by": None,
                    "lease_expires_at": None,
                    "result": parsed["result"],
                    "output_artifacts": out_arts,
                    "elapsed_s": parsed["elapsed_s"],
                    "error": parsed["error"],
                    "completed_by": parsed["completed_by"],
                    "completed_at": parsed["completed_at"] or now_iso,
                    "source_remote": remote_name,
                }
                changed = True
                pulled += 1

        if changed:
            hub._save_queue_unlocked(q)
    return pulled, rejected


def _select_tasks_to_push(
    hub: HubState,
    target: RemoteSpec,
    remote_tasks: dict[str, Any],
    remote_workers: dict[str, Any],
    remote_host_arch: str,
    remote_cas_shas: set[str],
    rejections: list[str],
) -> tuple[list[dict[str, Any]], int, int]:
    """Select pending control tasks eligible for push to `target` without duplicating IDs."""
    to_push: list[dict[str, Any]] = []
    skipped_incompat = 0
    rejected = 0

    with hub._mu_queue, permanent_lock(hub.queue_tx_lock, blocking=True):
        q = hub._load_queue_unlocked()
        if hub._reclaim_expired_unlocked(q["tasks"], hub.now()):
            hub._save_queue_unlocked(q)
        tasks_snapshot = [dict(t) for t in q["tasks"].values()]

    tasks_snapshot.sort(key=lambda t: (-int(t.get("priority", 0)), str(t.get("created_at", "")), str(t.get("task_id", ""))))
    for task in tasks_snapshot:
        if task.get("status") != "pending":
            continue
        tid = str(task.get("task_id") or "")
        if not SAFE_ID_RE.match(tid) or tid in remote_tasks:
            continue
        if not _task_matches_remote(task, target, remote_workers, remote_host_arch):
            skipped_incompat += 1
            continue
        in_arts = list(task.get("input_artifacts") or [])
        if any(sha not in remote_cas_shas for sha in in_arts):
            skipped_incompat += 1
            continue
        payload = task.get("payload") if isinstance(task.get("payload"), dict) else {}
        payload_json = json.dumps(payload, sort_keys=False)
        if len(payload_json.encode("utf-8")) > MAX_TASK_PAYLOAD_BYTES or contains_secret(payload_json):
            rejected += 1
            _record_rejection(rejections, f"outbound task {tid}: blocked by payload size/secret guard")
            continue
        to_push.append({
            "task_id": tid,
            "kind": str(task["kind"]),
            "arch": str(task.get("arch") or "any"),
            "requires_gpu": bool(task.get("requires_gpu", False)),
            "priority": int(task.get("priority", 0)),
            "payload": payload,
            "input_artifacts": in_arts,
            "max_attempts": int(task.get("max_attempts", 3)),
            "attempts": int(task.get("attempts", 0)),
            "lease_s": task.get("lease_s", 300),
            "created_at": str(task.get("created_at") or hub.now_iso()),
        })
    return to_push, skipped_incompat, rejected


def _acquire_bridge_leases(
    hub: HubState,
    task_ids: list[str],
    remote_name: str,
    *,
    bridge_lease_s: float | None = None,
) -> None:
    """Transition accepted pushed pending tasks to hub-compatible bridge leases (`sync:<host>`)."""
    if not task_ids:
        return
    now_dt = hub.now()
    now_iso = format_utc(now_dt)
    owner = _bridge_lease_owner(remote_name)
    with hub._mu_queue, permanent_lock(hub.queue_tx_lock, blocking=True):
        q = hub._load_queue_unlocked()
        changed = False
        for tid in task_ids:
            t = q["tasks"].get(tid)
            if t is not None and t.get("status") == "pending":
                dur = _bridge_lease_duration(t, bridge_lease_s)
                t["status"] = "leased"
                t["leased_by"] = owner
                t["lease_expires_at"] = format_utc(now_dt + dt.timedelta(seconds=dur))
                t["updated_at"] = now_iso
                changed = True
        if changed:
            hub._save_queue_unlocked(q)


def merge_blackboard_records_local(
    bb_dir: Path,
    incoming: list[dict[str, Any]],
    *,
    repo_root: Path = ROOT,
    rejections: list[str] | None = None,
) -> tuple[int, int]:
    """Validate and atomically merge incoming blackboard records, deduplicating by `id`."""
    if not incoming:
        return 0, 0
    paths = blackboard_paths(bb_dir, repo_root=repo_root)
    valid_incoming: list[dict[str, Any]] = []
    rejected = 0

    for raw in incoming:
        if not isinstance(raw, dict):
            rejected += 1
            continue
        try:
            rid = validate_bb_id(raw.get("id"))
            norm = validate_record(raw)
            norm["id"] = rid
            serialized = json.dumps(norm, sort_keys=False)
            if len(serialized.encode("utf-8")) > MAX_RECORD_BYTES:
                raise SyncVerificationError("blackboard record exceeds 16 KiB")
            if contains_secret(serialized):
                raise SyncVerificationError("blackboard record matched forbidden secret pattern")
        except (ValueError, SyncVerificationError) as exc:
            rejected += 1
            _record_rejection(rejections, f"blackboard {raw.get('id')!r}: {exc}")
            continue
        valid_incoming.append(norm)

    if not valid_incoming:
        return 0, rejected

    added = 0
    with permanent_lock(paths["lock"], blocking=True):
        existing_raw = read_jsonl(paths["log"])
        existing: list[dict[str, Any]] = []
        seen_ids: set[str] = set()
        for rec in existing_raw:
            rid = str(rec.get("id") or "").strip()
            if not rid or rid in seen_ids:
                continue
            seen_ids.add(rid)
            norm_ex = dict(rec)
            ts_dt = parse_utc(str(norm_ex.get("ts") or "").strip())
            if ts_dt is not None:
                norm_ex["ts"] = format_utc(ts_dt)
            exp_dt = parse_utc(str(norm_ex.get("expires_at") or "").strip())
            if exp_dt is not None:
                norm_ex["expires_at"] = format_utc(exp_dt)
            existing.append(norm_ex)

        merged = list(existing)
        for rec in valid_incoming:
            if rec["id"] in seen_ids:
                continue
            seen_ids.add(rec["id"])
            merged.append(rec)
            added += 1

        if added > 0:
            merged.sort(key=lambda r: (_canonical_utc_str(r.get("ts")), str(r.get("id") or "")))
            body = "".join(json.dumps(r, sort_keys=False) + "\n" for r in merged).encode("utf-8")
            atomic_write_bytes(paths["log"], body, mode=0o644)

    return added, rejected


def _read_local_blackboard_clean(bb_dir: Path, *, repo_root: Path = ROOT) -> list[dict[str, Any]]:
    paths = blackboard_paths(bb_dir, repo_root=repo_root)
    if not paths["log"].is_file():
        return []
    with permanent_lock(paths["lock"], blocking=True):
        raw = read_jsonl(paths["log"])
    out: list[dict[str, Any]] = []
    seen: set[str] = set()
    for rec in raw:
        try:
            rid = validate_bb_id(rec.get("id"))
            norm = validate_record(rec)
            norm["id"] = rid
        except (ValueError, SyncVerificationError):
            continue
        if rid in seen:
            continue
        seen.add(rid)
        out.append(norm)
    return out


def sync_remote(
    hub: HubState,
    bb_dir: Path,
    target: RemoteSpec,
    *,
    sync_cmd: str | list[str] = DEFAULT_SYNC_CMD,
    max_bytes: int = MAX_ARTIFACT_BYTES_DEFAULT,
    timeout_s: float = DEFAULT_TIMEOUT_S,
    bridge_lease_s: float | None = None,
    runner: CommandRunner = default_command_runner,
    prev_status: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Run one complete bidirectional CAS, queue, worker, and blackboard sync against `target`."""
    t0 = time.monotonic()
    now_iso = hub.now_iso()
    prev_ok_ts = (prev_status or {}).get("last_ok_ts")
    rejections: list[str] = []

    cas_stats = {
        "pushed": 0,
        "pulled": 0,
        "rejected": 0,
        "skipped_too_large": 0,
        "bytes_pushed": 0,
        "bytes_pulled": 0,
    }
    task_stats = {
        "pushed": 0,
        "pulled": 0,
        "skipped_incompatible": 0,
        "rejected": 0,
    }
    worker_stats = {"synced": 0}
    bb_stats = {"pushed": 0, "pulled": 0, "rejected": 0}

    def _rpc(payload: dict[str, Any]) -> dict[str, Any]:
        return invoke_remote_rpc(
            target,
            payload,
            sync_cmd=sync_cmd,
            timeout_s=timeout_s,
            max_bytes=max_bytes,
            runner=runner,
        )

    def _result(ok: bool, remote_label: str, error: str | None) -> dict[str, Any]:
        ts = hub.now_iso()
        return {
            "remote": remote_label,
            "ok": ok,
            "status": "ok" if ok else "error",
            "last_sync_ts": ts,
            "last_ok_ts": ts if ok else prev_ok_ts,
            "duration_s": round(time.monotonic() - t0, 3),
            "error": error,
            "cas": cas_stats,
            "tasks": task_stats,
            "workers": worker_stats,
            "blackboard": bb_stats,
            "rejections": rejections[:MAX_REJECTIONS_RECORDED],
        }

    try:
        host = validate_remote_name(target.name)
        validate_remote_state_dir(target.remote_state_dir)

        snap = _rpc({"op": "snapshot"})

        raw_remote_cas = snap.get("cas") if isinstance(snap.get("cas"), dict) else {}
        remote_tasks = snap.get("tasks") if isinstance(snap.get("tasks"), dict) else {}
        remote_workers = snap.get("workers") if isinstance(snap.get("workers"), dict) else {}
        remote_bb_ids_raw = snap.get("blackboard_ids") if isinstance(snap.get("blackboard_ids"), list) else []
        remote_host_arch = str(snap.get("host_arch") or "any")

        # Validate remote CAS inventory digests strictly before doing anything with them.
        remote_cas: dict[str, dict[str, Any]] = {}
        for raw_sha, meta_val in raw_remote_cas.items():
            try:
                sha = validate_sha256(raw_sha)
            except SyncVerificationError as exc:
                cas_stats["rejected"] += 1
                _record_rejection(rejections, f"remote cas inventory key {raw_sha!r}: {exc}")
                continue
            if not isinstance(meta_val, dict):
                cas_stats["rejected"] += 1
                continue
            remote_cas[sha] = meta_val

        local_cas = _list_local_cas_inventory(hub)
        remote_cas_shas = set(remote_cas.keys())

        # 1a. Push missing verified control CAS objects to remote.
        for sha in sorted(local_cas.keys()):
            if sha in remote_cas_shas:
                continue
            meta = local_cas[sha]
            try:
                blob_path, blob_size = hub.get_verified_blob_path(sha)
            except HubError as exc:
                cas_stats["rejected"] += 1
                _record_rejection(rejections, f"local cas {sha[:12]}: {exc.message}")
                continue
            if blob_size > max_bytes:
                cas_stats["skipped_too_large"] += 1
                continue
            data = blob_path.read_bytes()
            try:
                clean_meta = verify_artifact_object(sha, data, meta, max_bytes=max_bytes)
            except SyncVerificationError as exc:
                cas_stats["rejected"] += 1
                _record_rejection(rejections, f"outbound cas {sha[:12]}: {exc}")
                continue
            clean_meta["created_at"] = str(meta.get("created_at") or now_iso)
            try:
                res = _rpc({
                    "op": "put_blob",
                    "sha256": sha,
                    "meta": clean_meta,
                    "data_b64": base64.b64encode(data).decode("ascii"),
                })
            except SyncRpcError as exc:
                cas_stats["rejected"] += 1
                _record_rejection(rejections, f"push cas {sha[:12]}: {exc}")
                continue
            remote_cas_shas.add(sha)
            if not res.get("existed"):
                cas_stats["pushed"] += 1
                cas_stats["bytes_pushed"] += len(data)

        # 1b. Pull newly verified remote CAS objects into control CAS (strict SHA-256 + magic + size gate).
        rejected_shas: set[str] = set()
        for sha in sorted(remote_cas.keys()):
            if sha in local_cas or hub.artifact_exists(sha):
                continue
            inv_meta = remote_cas[sha]
            declared_size = inv_meta.get("size")
            if _is_int(declared_size) and int(declared_size) > max_bytes:
                cas_stats["skipped_too_large"] += 1
                continue
            try:
                resp = _rpc({"op": "get_blob", "sha256": sha})
            except SyncRpcError as exc:
                rejected_shas.add(sha)
                cas_stats["rejected"] += 1
                _record_rejection(rejections, f"pull cas {sha[:12]}: {exc}")
                continue

            raw_b64 = resp.get("data_b64")
            raw_meta = resp.get("meta")
            try:
                if not isinstance(raw_b64, str):
                    raise SyncVerificationError("missing data_b64 in get_blob response")
                if resp.get("sha256") != sha:
                    raise SyncVerificationError(f"response sha256 mismatch for {sha[:12]}")
                try:
                    data = base64.b64decode(raw_b64.encode("ascii"), validate=True)
                except (ValueError, UnicodeEncodeError) as exc:
                    raise SyncVerificationError(f"invalid base64 payload: {exc}") from exc
                clean_meta = verify_artifact_object(sha, data, raw_meta, max_bytes=max_bytes)
                _, existed = hub.put_artifact(
                    sha,
                    data,
                    kind=clean_meta["kind"],
                    producer=clean_meta["producer"],
                    task_id=clean_meta["task_id"],
                    verified_by=clean_meta["verified_by"],
                    meta=clean_meta["meta"],
                )
                if not existed:
                    cas_stats["pulled"] += 1
                    cas_stats["bytes_pulled"] += len(data)
            except (SyncVerificationError, HubError) as exc:
                rejected_shas.add(sha)
                cas_stats["rejected"] += 1
                _record_rejection(rejections, f"verify cas {sha[:12]}: {exc}")

        # 2. Pull remote workers and task completions/lease renewals idempotently.
        worker_stats["synced"] = _merge_remote_workers_into_hub(hub, remote_workers, host, rejections)
        t_pulled, t_rej = _merge_remote_tasks_into_hub(
            hub,
            remote_tasks,
            remote_workers,
            host,
            rejected_shas,
            rejections,
            bridge_lease_s=bridge_lease_s,
        )
        task_stats["pulled"] = t_pulled
        task_stats["rejected"] += t_rej

        # 3. Prepare eligible pending tasks to push to remote.
        tasks_to_push, skipped_incompat, push_rej = _select_tasks_to_push(
            hub,
            target,
            remote_tasks,
            remote_workers,
            remote_host_arch,
            remote_cas_shas,
            rejections,
        )
        task_stats["skipped_incompatible"] = skipped_incompat
        task_stats["rejected"] += push_rej

        # 4. Bidirectional blackboard merge (deduplicated by `id`).
        remote_bb_ids: list[str] = []
        remote_bb_id_set: set[str] = set()
        for raw_id in remote_bb_ids_raw:
            try:
                rid = validate_bb_id(raw_id)
            except SyncVerificationError as exc:
                bb_stats["rejected"] += 1
                _record_rejection(rejections, f"remote bb id {raw_id!r}: {exc}")
                continue
            if rid not in remote_bb_id_set:
                remote_bb_id_set.add(rid)
                remote_bb_ids.append(rid)

        local_bb_records = _read_local_blackboard_clean(bb_dir, repo_root=hub.repo_root)
        local_bb_id_set = {r["id"] for r in local_bb_records}

        want_from_remote = [rid for rid in remote_bb_ids if rid not in local_bb_id_set]
        if want_from_remote:
            bb_resp = _rpc({"op": "pull_blackboard", "want_ids": want_from_remote})
            incoming_bb = bb_resp.get("records") if isinstance(bb_resp.get("records"), list) else []
            bb_pulled, bb_rej = merge_blackboard_records_local(
                bb_dir,
                incoming_bb,
                repo_root=hub.repo_root,
                rejections=rejections,
            )
            bb_stats["pulled"] = bb_pulled
            bb_stats["rejected"] += bb_rej

        bb_to_push: list[dict[str, Any]] = []
        for rec in local_bb_records:
            if rec["id"] in remote_bb_id_set:
                continue
            if contains_secret(json.dumps(rec, sort_keys=False)):
                bb_stats["rejected"] += 1
                _record_rejection(rejections, f"outbound bb {rec['id']}: blocked by secret guard")
                continue
            bb_to_push.append(rec)

        if tasks_to_push or bb_to_push:
            push_resp = _rpc({
                "op": "push_state",
                "tasks": tasks_to_push,
                "blackboard_records": bb_to_push,
            })
            task_stats["pushed"] = int(push_resp.get("tasks_added", 0))
            bb_stats["pushed"] = int(push_resp.get("bb_added", 0))
            pushed_id_set = {t["task_id"] for t in tasks_to_push}
            accepted_ids = push_resp.get("accepted_task_ids")
            if isinstance(accepted_ids, list):
                confirmed_ids = [tid for tid in accepted_ids if isinstance(tid, str) and tid in pushed_id_set]
            else:
                confirmed_ids = [t["task_id"] for t in tasks_to_push]
            _acquire_bridge_leases(hub, confirmed_ids, host, bridge_lease_s=bridge_lease_s)

        return _result(True, host, None)
    except Exception as exc:
        return _result(False, str(target.name), str(exc)[:300])


def sync_all_remotes(
    hub_dir: str | Path,
    remotes: list[RemoteSpec],
    *,
    blackboard_dir: str | Path | None = None,
    status_path: str | Path | None = None,
    sync_cmd: str | list[str] = DEFAULT_SYNC_CMD,
    max_bytes: int = MAX_ARTIFACT_BYTES_DEFAULT,
    timeout_s: float = DEFAULT_TIMEOUT_S,
    bridge_lease_s: float | None = None,
    runner: CommandRunner = default_command_runner,
    clock: Callable[[], dt.datetime] | None = None,
    repo_root: Path = ROOT,
) -> dict[str, Any]:
    """Sync all configured remotes with per-remote fault isolation and atomic status reporting."""
    seen_names: set[str] = set()
    for target in remotes:
        key = str(target.name).strip()
        if key in seen_names:
            raise ValueError(f"duplicate remote name: {key!r}")
        seen_names.add(key)

    safe_hub = ensure_safe_state_dir(hub_dir, "hub_dir", repo_root=repo_root)
    safe_bb = ensure_safe_state_dir(blackboard_dir, "blackboard_dir", repo_root=repo_root) if blackboard_dir else safe_hub
    paths = state_paths(safe_hub)
    status_file = (
        ensure_safe_state_dir(status_path, "status_path", repo_root=repo_root)
        if status_path is not None
        else safe_hub / "hub_sync_status.json"
    )

    hub = HubState(safe_hub, max_artifact_bytes=max_bytes, clock=clock, repo_root=repo_root)

    with permanent_lock(paths["locks"] / "hub_sync.lock", blocking=False) as got:
        if not got:
            return {"skipped": True, "reason": "hub_sync already running", "ts": hub.now_iso()}

        prev = read_json(status_file, {})
        prev_remotes = prev.get("remotes") if isinstance(prev, dict) and isinstance(prev.get("remotes"), dict) else {}

        results: dict[str, dict[str, Any]] = {}
        totals = {
            "remotes_total": len(remotes),
            "remotes_ok": 0,
            "remotes_error": 0,
            "cas_pushed": 0,
            "cas_pulled": 0,
            "cas_rejected": 0,
            "tasks_pushed": 0,
            "tasks_pulled": 0,
            "workers_synced": 0,
            "blackboard_pushed": 0,
            "blackboard_pulled": 0,
        }

        for target in remotes:
            res = sync_remote(
                hub,
                safe_bb,
                target,
                sync_cmd=sync_cmd,
                max_bytes=max_bytes,
                timeout_s=timeout_s,
                bridge_lease_s=bridge_lease_s,
                runner=runner,
                prev_status=prev_remotes.get(target.name) if isinstance(prev_remotes.get(target.name), dict) else None,
            )
            results[res["remote"]] = res
            if res["ok"]:
                totals["remotes_ok"] += 1
            else:
                totals["remotes_error"] += 1
            totals["cas_pushed"] += int(res["cas"]["pushed"])
            totals["cas_pulled"] += int(res["cas"]["pulled"])
            totals["cas_rejected"] += int(res["cas"]["rejected"])
            totals["tasks_pushed"] += int(res["tasks"]["pushed"])
            totals["tasks_pulled"] += int(res["tasks"]["pulled"])
            totals["workers_synced"] += int(res["workers"]["synced"])
            totals["blackboard_pushed"] += int(res["blackboard"]["pushed"])
            totals["blackboard_pulled"] += int(res["blackboard"]["pulled"])

        report: dict[str, Any] = {
            "schema": 1,
            "ts": hub.now_iso(),
            "totals": totals,
            "remotes": results,
        }
        write_json_atomic(status_file, report, paths["locks"] / "hub_sync_status.lock")
        return report


def _resolve_hub_and_remotes(args: argparse.Namespace) -> tuple[Path, Path, list[RemoteSpec], str | list[str]]:
    cfg: dict[str, Any] = {}
    if args.config or (not args.hub_dir and os.environ.get("RSI_CONFIG_FILE")):
        cfg = load_config(args.config)

    raw_hub = args.hub_dir or cfg.get("hub_dir") or cfg.get("state_dir")
    if not raw_hub:
        raise ValueError("specify --hub-dir or --config / $RSI_CONFIG_FILE")
    hub_dir = ensure_safe_state_dir(raw_hub, "hub_dir")

    raw_bb = args.blackboard_dir or cfg.get("blackboard_dir") or hub_dir
    bb_dir = ensure_safe_state_dir(raw_bb, "blackboard_dir")

    raw_remote_dir = (
        args.remote_state_dir
        if args.remote_state_dir is not None
        else (cfg.get("remote_state_dir") if cfg.get("remote_state_dir") is not None else DEFAULT_REMOTE_STATE_DIR)
    )
    remote_state_dir = validate_remote_state_dir(raw_remote_dir)

    raw_sync_cmd = (
        args.sync_cmd
        if args.sync_cmd is not None
        else (cfg.get("sync_cmd") if cfg.get("sync_cmd") is not None else DEFAULT_SYNC_CMD)
    )
    sync_cmd: str | list[str]
    if isinstance(raw_sync_cmd, list):
        sync_cmd = [str(p) for p in raw_sync_cmd if str(p)]
    else:
        sync_cmd = str(raw_sync_cmd)

    remotes: list[RemoteSpec] = []
    seen_names: set[str] = set()

    def _add_remote(spec: RemoteSpec) -> None:
        if spec.name in seen_names:
            raise ValueError(f"duplicate remote name: {spec.name!r}")
        seen_names.add(spec.name)
        remotes.append(spec)

    if args.remote:
        for r in args.remote:
            _add_remote(RemoteSpec(name=validate_remote_name(r), remote_state_dir=remote_state_dir))
    elif isinstance(cfg.get("hub_sync_remotes"), list):
        for item in cfg["hub_sync_remotes"]:
            if isinstance(item, str):
                _add_remote(RemoteSpec(name=validate_remote_name(item), remote_state_dir=remote_state_dir))
            elif isinstance(item, dict) and item.get("name"):
                caps_raw = item.get("capabilities")
                caps = tuple(str(c) for c in caps_raw) if isinstance(caps_raw, list) else None
                _add_remote(RemoteSpec(
                    name=validate_remote_name(str(item["name"])),
                    remote_state_dir=validate_remote_state_dir(str(item.get("remote_state_dir") or remote_state_dir)),
                    arch=str(item["arch"]) if item.get("arch") else None,
                    gpu=bool(item["gpu"]) if "gpu" in item and item["gpu"] is not None else None,
                    capabilities=caps,
                ))
    elif isinstance(cfg.get("workers"), list):
        for w in cfg["workers"]:
            if isinstance(w, dict) and (w.get("ssh_target") or w.get("name")):
                _add_remote(RemoteSpec(
                    name=validate_remote_name(str(w.get("ssh_target") or w.get("name"))),
                    remote_state_dir=remote_state_dir,
                ))

    return hub_dir, bb_dir, remotes, sync_cmd


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--hub-dir", type=Path, default=None, help="Control hub state directory (external path)")
    ap.add_argument("--blackboard-dir", type=Path, default=None, help="Control blackboard directory (default: --hub-dir)")
    ap.add_argument("--config", type=Path, default=None, help="External RSI config JSON (fallback: $RSI_CONFIG_FILE)")
    ap.add_argument("--remote", action="append", default=[], help="Remote host target (repeatable)")
    ap.add_argument("--remote-state-dir", default=None, help=f"Remote local hub state directory (default: {DEFAULT_REMOTE_STATE_DIR})")
    ap.add_argument("--sync-cmd", default=None, help=f"Outbound command wrapper (default: {DEFAULT_SYNC_CMD})")
    ap.add_argument("--interval", type=float, default=DEFAULT_INTERVAL_S, help="Sync loop interval in seconds")
    ap.add_argument("--once", action="store_true", help="Run a single sync pass and exit")
    ap.add_argument("--max-bytes", type=int, default=MAX_ARTIFACT_BYTES_DEFAULT, help="Max CAS object bytes to transfer")
    ap.add_argument("--timeout", type=float, default=DEFAULT_TIMEOUT_S, help="Per-RPC command timeout in seconds")
    ap.add_argument("--status-file", type=Path, default=None, help="Override path for hub_sync_status.json")
    ap.add_argument("--strict", action="store_true", help="Exit non-zero if any remote failed in --once mode")
    args = ap.parse_args(argv)

    if args.max_bytes <= 0:
        ap.error("--max-bytes must be positive")
    if args.timeout <= 0:
        ap.error("--timeout must be positive")
    if args.interval <= 0:
        ap.error("--interval must be positive")

    hub_dir, bb_dir, remotes, sync_cmd = _resolve_hub_and_remotes(args)

    stop_event = threading.Event()

    def _on_signal(_signum: int, _frame: Any) -> None:
        stop_event.set()

    prev_term = signal.getsignal(signal.SIGTERM)
    prev_int = signal.getsignal(signal.SIGINT)
    signal.signal(signal.SIGTERM, _on_signal)
    signal.signal(signal.SIGINT, _on_signal)

    try:
        while True:
            report = sync_all_remotes(
                hub_dir,
                remotes,
                blackboard_dir=bb_dir,
                status_path=args.status_file,
                sync_cmd=sync_cmd,
                max_bytes=args.max_bytes,
                timeout_s=args.timeout,
            )
            print(json.dumps(report, indent=2), flush=True)
            if args.once:
                if args.strict and not report.get("skipped") and int((report.get("totals") or {}).get("remotes_error", 0)) > 0:
                    return 1
                return 0
            if stop_event.wait(args.interval):
                return 0
    finally:
        signal.signal(signal.SIGTERM, prev_term)
        signal.signal(signal.SIGINT, prev_int)


if __name__ == "__main__":
    raise SystemExit(main())
