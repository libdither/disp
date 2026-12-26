#!/usr/bin/env python
"""Tailscale/loopback-only Verified Artifact Store (CAS) + Work Queue Hub.

Storage layout under `--state-dir` (strictly external to repo & T3 userdata):
  <state_dir>/cas/blobs/<sha256[:2]>/<sha256>
  <state_dir>/cas/meta/<sha256[:2]>/<sha256>.json
  <state_dir>/hub-queue.json
  <state_dir>/hub-workers.json
  <state_dir>/blackboard.jsonl

Strictly refuses wildcard binds (`0.0.0.0`, `::`, `""`, `*`) and non-loopback /
non-Tailscale interfaces. Supports optional constant-time bearer authentication
on all write (`POST`/`PUT`) endpoints via `DISP_RSI_HUB_TOKEN` or `--token-file`.
"""

from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import hmac
from http import HTTPStatus
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import ipaddress
import json
import math
import os
from pathlib import Path
import re
import signal
import socket
import sys
import tempfile
import threading
from typing import Any, Callable
from urllib.parse import parse_qs, unquote, urlsplit
import uuid

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

from rsi.blackboard import (
    PayloadTooLargeError,
    _parse_utc_strict,
    atomic_write_bytes,
    ensure_safe_state_dir,
    format_utc,
    post_record,
    read_blackboard_view,
    sha256_file,
)
from rsi.common import (
    load_config,
    parse_utc,
    permanent_lock,
    read_json,
    state_paths,
    write_json_atomic,
)

SHA256_RE = re.compile(r"\A[0-9a-f]{64}\Z")
SAFE_ID_RE = re.compile(r"\A(?!.*\.\.)[A-Za-z0-9._:-]{1,128}\Z")
SAFE_KIND_RE = re.compile(r"\A[A-Za-z0-9._-]{1,64}\Z")

ARTIFACT_KINDS = frozenset({
    "wire_rule",
    "bit_cert",
    "proof_policy",
    "view_elf",
    "mod_cache_bundle",
    "binary",
    "receipt",
})
VALID_ARCHES = frozenset({"any", "aarch64", "x86_64"})
MAX_ARTIFACT_BYTES_DEFAULT = 64 * 1024 * 1024
MAX_JSON_BODY_BYTES = 1 * 1024 * 1024
MAX_META_JSON_BYTES = 16 * 1024
MAX_LEASE_S = 86400.0
REQUEST_TIMEOUT_S = 30.0
STREAM_CHUNK_BYTES = 64 * 1024


def _reject_nonfinite(constant: str) -> Any:
    raise ValueError(f"non-finite JSON constant is not allowed: {constant}")


def _parse_json_strict(text: str) -> Any:
    return json.loads(text, parse_constant=_reject_nonfinite)


def _validate_positive_finite(value: Any, label: str, max_val: float) -> float:
    if not _is_number(value):
        raise HubError(HTTPStatus.BAD_REQUEST, f"invalid_{label}", f"{label} must be a finite positive number")
    val = float(value)
    if not math.isfinite(val) or val <= 0.0 or val > max_val:
        raise HubError(
            HTTPStatus.BAD_REQUEST,
            f"invalid_{label}",
            f"{label} must be finite and in (0, {int(max_val)}]",
        )
    return val

# RFC 6598 CGNAT (/10) and Tailscale IPv6 ULA (/48) constructed without IP literals.
_TAILSCALE_V4 = ipaddress.IPv4Network((0x64400000, 10))
_TAILSCALE_V6 = ipaddress.IPv6Network((0xFD7A115CA1E0 << 80, 48))


def validate_bind_host(host: str) -> str:
    """Allow only explicit loopback or Tailscale IPs; strictly refuse wildcards."""
    raw = (host or "").strip()
    if raw in ("", "*", "0.0.0.0", "::", "[::]"):
        raise ValueError(f"wildcard bind host is forbidden: {host!r}")
    if raw == "localhost":
        return "127.0.0.1"
    try:
        addr = ipaddress.ip_address(raw)
    except ValueError as exc:
        raise ValueError(f"bind host must be an explicit loopback or Tailscale IP: {host!r}") from exc
    if addr.is_unspecified:
        raise ValueError(f"wildcard bind host is forbidden: {host!r}")
    if addr.is_loopback:
        return str(addr)
    if isinstance(addr, ipaddress.IPv4Address) and addr in _TAILSCALE_V4:
        return str(addr)
    if isinstance(addr, ipaddress.IPv6Address) and addr in _TAILSCALE_V6:
        return str(addr)
    raise ValueError(f"bind host must be loopback or Tailscale IP (got {addr})")


def load_hub_token(
    *,
    token: str | None = None,
    token_file: str | Path | None = None,
    env_var: str = "DISP_RSI_HUB_TOKEN",
    repo_root: Path = ROOT,
) -> str | None:
    """Load optional bearer token from explicit arg, external file, or env var."""
    if token is not None:
        cleaned = token.strip()
        return cleaned or None
    if token_file is not None:
        p = ensure_safe_state_dir(token_file, "token_file", repo_root=repo_root)
        cleaned = p.read_text(encoding="utf-8").strip()
        if not cleaned:
            raise ValueError(f"token_file is empty: {p}")
        return cleaned
    env_val = os.environ.get(env_var, "").strip()
    return env_val or None


def _is_int(value: Any) -> bool:
    return isinstance(value, int) and not isinstance(value, bool)


def _is_number(value: Any) -> bool:
    return isinstance(value, (int, float)) and not isinstance(value, bool)


def _validate_sha256(value: str, label: str = "sha256") -> str:
    if not isinstance(value, str) or not SHA256_RE.match(value):
        raise ValueError(f"invalid {label}: must be 64 lowercase hex chars")
    return value


class HubError(Exception):
    """Structured HTTP error raised by HubState operations."""

    def __init__(self, status: int, code: str, message: str, extra: dict[str, Any] | None = None) -> None:
        super().__init__(message)
        self.status = int(status)
        self.code = code
        self.message = message
        self.extra = extra or {}

    def to_payload(self) -> dict[str, Any]:
        out: dict[str, Any] = {"error": self.code, "message": self.message}
        out.update(self.extra)
        return out


class HubState:
    """Thread-safe and process-safe backing store for CAS, work queue, workers, and blackboard."""

    def __init__(
        self,
        state_dir: str | Path,
        *,
        max_artifact_bytes: int = MAX_ARTIFACT_BYTES_DEFAULT,
        clock: Callable[[], dt.datetime] | None = None,
        repo_root: Path = ROOT,
    ) -> None:
        if max_artifact_bytes <= 0:
            raise ValueError("max_artifact_bytes must be positive")
        self.repo_root = repo_root
        self.base = ensure_safe_state_dir(state_dir, "state_dir", repo_root=repo_root)
        self.paths = state_paths(self.base)
        self.max_artifact_bytes = int(max_artifact_bytes)
        self._clock = clock or (lambda: dt.datetime.now(dt.timezone.utc))

        self.cas_blobs_dir = (self.base / "cas" / "blobs").resolve()
        self.cas_meta_dir = (self.base / "cas" / "meta").resolve()
        self.cas_blobs_dir.mkdir(parents=True, exist_ok=True)
        self.cas_meta_dir.mkdir(parents=True, exist_ok=True)

        self.queue_path = self.base / "hub-queue.json"
        self.workers_path = self.base / "hub-workers.json"

        locks = self.paths["locks"]
        # Keep `*_tx_lock` separate from `*_io_lock` (acquired by `write_json_atomic`) to avoid self-deadlock.
        self.queue_tx_lock = locks / "hub_queue.lock"
        self.queue_io_lock = locks / "hub_queue_io.lock"
        self.workers_tx_lock = locks / "hub_workers.lock"
        self.workers_io_lock = locks / "hub_workers_io.lock"
        self.cas_lock = locks / "hub_cas.lock"
        self.cas_io_lock = locks / "hub_cas_io.lock"

        self._mu_queue = threading.Lock()
        self._mu_workers = threading.Lock()
        self._mu_cas = threading.Lock()

    def now(self) -> dt.datetime:
        ts = self._clock()
        if ts.tzinfo is None:
            return ts.replace(tzinfo=dt.timezone.utc)
        return ts.astimezone(dt.timezone.utc)

    def now_iso(self, *, precise: bool = False) -> str:
        return format_utc(self.now(), precise=precise)

    def _blob_path(self, sha256: str) -> Path:
        sha = _validate_sha256(sha256)
        p = (self.cas_blobs_dir / sha[:2] / sha).resolve()
        if self.cas_blobs_dir not in p.parents:
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_sha256", "path escapes CAS blobs root")
        return p

    def _meta_path(self, sha256: str) -> Path:
        sha = _validate_sha256(sha256)
        p = (self.cas_meta_dir / sha[:2] / f"{sha}.json").resolve()
        if self.cas_meta_dir not in p.parents:
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_sha256", "path escapes CAS meta root")
        return p

    def artifact_exists(self, sha256: str) -> bool:
        try:
            bp = self._blob_path(sha256)
            mp = self._meta_path(sha256)
        except (ValueError, HubError):
            return False
        return bp.is_file() and mp.is_file()

    def validate_artifact_metadata(
        self,
        sha256: str,
        *,
        kind: str,
        meta: dict[str, Any] | None = None,
    ) -> tuple[str, dict[str, Any]]:
        try:
            sha = _validate_sha256(sha256)
        except ValueError as exc:
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_sha256", str(exc)) from exc

        if kind not in ARTIFACT_KINDS:
            raise HubError(
                HTTPStatus.BAD_REQUEST,
                "invalid_kind",
                f"invalid artifact kind {kind!r}; expected one of {sorted(ARTIFACT_KINDS)}",
            )

        if meta is not None and not isinstance(meta, dict):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_meta", "meta must be a JSON object")
        extra_meta = dict(meta or {})
        if len(json.dumps(extra_meta).encode("utf-8")) > MAX_META_JSON_BYTES:
            raise HubError(HTTPStatus.BAD_REQUEST, "meta_too_large", "meta exceeds 16 KiB limit")
        return sha, extra_meta

    def commit_verified_temp_artifact(
        self,
        sha256: str,
        tmp_path: Path,
        size: int,
        *,
        kind: str,
        producer: str = "",
        task_id: str = "",
        verified_by: str = "",
        extra_meta: dict[str, Any],
    ) -> tuple[dict[str, Any], bool]:
        """Atomically commit a pre-verified temp blob inside `cas_blobs_dir/<sha[:2]>/`."""
        blob_path = self._blob_path(sha256)
        meta_path = self._meta_path(sha256)
        blob_path.parent.mkdir(parents=True, exist_ok=True)
        meta_path.parent.mkdir(parents=True, exist_ok=True)

        existed = False
        try:
            with self._mu_cas, permanent_lock(self.cas_lock, blocking=True):
                if blob_path.is_file():
                    existing_sha = sha256_file(blob_path)
                    if existing_sha != sha256:
                        raise HubError(
                            HTTPStatus.INTERNAL_SERVER_ERROR,
                            "cas_corruption",
                            f"existing CAS blob for {sha256} failed integrity check",
                        )
                    try:
                        tmp_path.unlink()
                    except OSError:
                        pass
                    existing_meta = read_json(meta_path)
                    if isinstance(existing_meta, dict):
                        return existing_meta, True
                    existed = True
                else:
                    os.chmod(tmp_path, 0o644)
                    os.replace(tmp_path, blob_path)

                meta_obj: dict[str, Any] = {
                    "sha256": sha256,
                    "kind": kind,
                    "size": int(size),
                    "producer": str(producer or "").strip(),
                    "task_id": str(task_id or "").strip(),
                    "created_at": self.now_iso(),
                    "verified_by": str(verified_by or "").strip(),
                    "meta": extra_meta,
                }
                write_json_atomic(meta_path, meta_obj, self.cas_io_lock)
        except Exception:
            try:
                tmp_path.unlink()
            except OSError:
                pass
            raise

        if not existed and meta_obj["producer"]:
            self._increment_worker_artifacts(meta_obj["producer"])
        return meta_obj, existed

    def put_artifact(
        self,
        sha256: str,
        body: bytes,
        *,
        kind: str,
        producer: str = "",
        task_id: str = "",
        verified_by: str = "",
        meta: dict[str, Any] | None = None,
    ) -> tuple[dict[str, Any], bool]:
        """Store verified immutable artifact bytes; returns `(metadata, existed)`."""
        sha, extra_meta = self.validate_artifact_metadata(sha256, kind=kind, meta=meta)

        if len(body) > self.max_artifact_bytes:
            raise HubError(
                HTTPStatus.REQUEST_ENTITY_TOO_LARGE,
                "artifact_too_large",
                f"artifact exceeds limit of {self.max_artifact_bytes} bytes",
            )

        actual = hashlib.sha256(body).hexdigest()
        if actual != sha:
            raise HubError(
                HTTPStatus.BAD_REQUEST,
                "sha256_mismatch",
                "uploaded content SHA-256 does not match URL digest",
                {"expected": sha, "actual": actual},
            )

        blob_path = self._blob_path(sha)
        blob_path.parent.mkdir(parents=True, exist_ok=True)
        fd, tmp_name = tempfile.mkstemp(prefix=f".{sha}.", dir=blob_path.parent)
        tmp_path = Path(tmp_name)
        try:
            with os.fdopen(fd, "wb") as f:
                f.write(body)
                f.flush()
                os.fsync(f.fileno())
        except Exception:
            try:
                tmp_path.unlink()
            except OSError:
                pass
            raise

        return self.commit_verified_temp_artifact(
            sha,
            tmp_path,
            len(body),
            kind=kind,
            producer=producer,
            task_id=task_id,
            verified_by=verified_by,
            extra_meta=extra_meta,
        )

    def get_artifact_meta(self, sha256: str) -> dict[str, Any]:
        try:
            meta_path = self._meta_path(sha256)
        except ValueError as exc:
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_sha256", str(exc)) from exc
        data = read_json(meta_path)
        if not isinstance(data, dict):
            raise HubError(HTTPStatus.NOT_FOUND, "not_found", f"artifact metadata not found: {sha256}")
        return data

    def get_verified_blob_path(self, sha256: str) -> tuple[Path, int]:
        try:
            sha = _validate_sha256(sha256)
            blob_path = self._blob_path(sha)
        except ValueError as exc:
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_sha256", str(exc)) from exc
        if not blob_path.is_file():
            raise HubError(HTTPStatus.NOT_FOUND, "not_found", f"artifact blob not found: {sha}")
        actual = sha256_file(blob_path)
        if actual != sha:
            raise HubError(
                HTTPStatus.INTERNAL_SERVER_ERROR,
                "cas_corruption",
                f"stored blob {sha} failed integrity check",
            )
        return blob_path, blob_path.stat().st_size

    def list_artifacts(
        self,
        *,
        kind: str | None = None,
        since: str | None = None,
        limit: int = 100,
    ) -> list[dict[str, Any]]:
        since_dt: dt.datetime | None = None
        if since:
            try:
                since_dt = _parse_utc_strict(since, "since")
            except ValueError as exc:
                raise HubError(HTTPStatus.BAD_REQUEST, "invalid_since", str(exc)) from exc
        limit_clamped = max(0, min(int(limit), 1000))

        items: list[dict[str, Any]] = []
        if self.cas_meta_dir.is_dir():
            for shard in self.cas_meta_dir.iterdir():
                if not shard.is_dir():
                    continue
                for mf in shard.glob("*.json"):
                    obj = read_json(mf)
                    if not isinstance(obj, dict) or not obj.get("sha256"):
                        continue
                    if kind and obj.get("kind") != kind:
                        continue
                    if since_dt is not None:
                        c_dt = parse_utc(str(obj.get("created_at") or ""))
                        if c_dt is None or c_dt.astimezone(dt.timezone.utc) < since_dt:
                            continue
                    items.append(obj)
        items.sort(key=lambda m: (str(m.get("created_at") or ""), str(m.get("sha256") or "")), reverse=True)
        return items[:limit_clamped]

    # --- Queue & Workers ---

    def _load_queue_unlocked(self) -> dict[str, Any]:
        data = read_json(self.queue_path)
        if isinstance(data, dict) and isinstance(data.get("tasks"), dict):
            return data
        return {"version": 1, "updated_at": self.now_iso(), "tasks": {}}

    def _save_queue_unlocked(self, data: dict[str, Any]) -> None:
        data["updated_at"] = self.now_iso()
        write_json_atomic(self.queue_path, data, self.queue_io_lock)

    def _load_workers_unlocked(self) -> dict[str, Any]:
        data = read_json(self.workers_path)
        if isinstance(data, dict) and isinstance(data.get("workers"), dict):
            return data
        return {"version": 1, "updated_at": self.now_iso(), "workers": {}}

    def _save_workers_unlocked(self, data: dict[str, Any]) -> None:
        data["updated_at"] = self.now_iso()
        write_json_atomic(self.workers_path, data, self.workers_io_lock)

    def _reclaim_expired_unlocked(self, tasks: dict[str, dict[str, Any]], now_dt: dt.datetime) -> bool:
        changed = False
        now_str = format_utc(now_dt)
        for task in tasks.values():
            if task.get("status") != "leased":
                continue
            exp = parse_utc(str(task.get("lease_expires_at") or ""))
            if exp is None:
                continue
            if exp.astimezone(dt.timezone.utc) <= now_dt:
                changed = True
                if int(task.get("attempts", 0)) < int(task.get("max_attempts", 1)):
                    task["status"] = "pending"
                    task["leased_by"] = None
                    task["lease_expires_at"] = None
                    task["updated_at"] = now_str
                else:
                    task["status"] = "failed"
                    task["leased_by"] = None
                    task["lease_expires_at"] = None
                    task["error"] = task.get("error") or "lease_expired_max_attempts"
                    task["updated_at"] = now_str
        return changed

    def _upsert_worker(
        self,
        worker_id: str,
        *,
        host: str | None = None,
        arch: str | None = None,
        cores: int | None = None,
        gpu: bool | None = None,
        capabilities: list[str] | None = None,
        active_task_id: Any = ...,
        inc_done: int = 0,
    ) -> dict[str, Any]:
        with self._mu_workers, permanent_lock(self.workers_tx_lock, blocking=True):
            data = self._load_workers_unlocked()
            workers = data["workers"]
            rec = dict(workers.get(worker_id) or {
                "worker_id": worker_id,
                "host": "",
                "arch": "any",
                "cores": 1,
                "gpu": False,
                "capabilities": [],
                "last_seen": self.now_iso(),
                "active_task_id": None,
                "tasks_done": 0,
                "artifacts_published": 0,
            })
            if host is not None:
                rec["host"] = str(host)
            if arch is not None:
                rec["arch"] = str(arch)
            if cores is not None:
                rec["cores"] = max(1, int(cores))
            if gpu is not None:
                rec["gpu"] = bool(gpu)
            if capabilities is not None:
                rec["capabilities"] = list(capabilities)
            if active_task_id is not ...:
                rec["active_task_id"] = active_task_id
            if inc_done:
                rec["tasks_done"] = int(rec.get("tasks_done", 0)) + inc_done
            rec["last_seen"] = self.now_iso()
            workers[worker_id] = rec
            self._save_workers_unlocked(data)
            return rec

    def _increment_worker_artifacts(self, worker_id: str) -> None:
        with self._mu_workers, permanent_lock(self.workers_tx_lock, blocking=True):
            data = self._load_workers_unlocked()
            workers = data["workers"]
            if worker_id in workers:
                workers[worker_id]["artifacts_published"] = int(workers[worker_id].get("artifacts_published", 0)) + 1
                self._save_workers_unlocked(data)

    def enqueue_task(self, body: dict[str, Any]) -> dict[str, Any]:
        if not isinstance(body, dict):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_body", "request body must be a JSON object")

        raw_tid = body.get("task_id")
        if raw_tid is None or raw_tid == "":
            task_id = f"task-{uuid.uuid4().hex[:12]}"
        elif isinstance(raw_tid, str) and SAFE_ID_RE.match(raw_tid):
            task_id = raw_tid
        else:
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_task_id", f"invalid task_id: {raw_tid!r}")

        kind = body.get("kind")
        if not isinstance(kind, str) or not SAFE_KIND_RE.match(kind):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_kind", f"invalid task kind: {kind!r}")

        arch = str(body.get("arch") or "any").strip()
        if arch not in VALID_ARCHES:
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_arch", f"arch must be one of {sorted(VALID_ARCHES)}")

        requires_gpu = bool(body.get("requires_gpu", False))

        priority = body.get("priority", 0)
        if not _is_int(priority):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_priority", "priority must be an integer")

        payload = body.get("payload")
        if payload is None:
            payload = {}
        elif not isinstance(payload, dict):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_payload", "payload must be a JSON object")

        raw_inputs = body.get("input_artifacts", [])
        if not isinstance(raw_inputs, list):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_input_artifacts", "input_artifacts must be a list")
        input_artifacts: list[str] = []
        for sha in raw_inputs:
            try:
                input_artifacts.append(_validate_sha256(sha, "input_artifact"))
            except ValueError as exc:
                raise HubError(HTTPStatus.BAD_REQUEST, "invalid_input_artifacts", str(exc)) from exc

        max_attempts = body.get("max_attempts", 3)
        if not _is_int(max_attempts) or max_attempts < 1:
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_max_attempts", "max_attempts must be >= 1")

        lease_s = _validate_positive_finite(body.get("lease_s", 300), "lease_s", MAX_LEASE_S)

        now_str = self.now_iso()
        task: dict[str, Any] = {
            "task_id": task_id,
            "kind": kind,
            "arch": arch,
            "requires_gpu": requires_gpu,
            "priority": int(priority),
            "payload": payload,
            "input_artifacts": input_artifacts,
            "max_attempts": int(max_attempts),
            "lease_s": float(lease_s) if not float(lease_s).is_integer() else int(lease_s),
            "status": "pending",
            "attempts": 0,
            "created_at": now_str,
            "updated_at": now_str,
            "leased_by": None,
            "lease_expires_at": None,
            "result": None,
            "output_artifacts": [],
            "elapsed_s": None,
            "error": None,
        }

        with self._mu_queue, permanent_lock(self.queue_tx_lock, blocking=True):
            q = self._load_queue_unlocked()
            if task_id in q["tasks"]:
                raise HubError(HTTPStatus.CONFLICT, "duplicate_task_id", f"task_id already exists: {task_id}")
            q["tasks"][task_id] = task
            self._save_queue_unlocked(q)
        return task

    def lease_task(self, body: dict[str, Any]) -> dict[str, Any] | None:
        if not isinstance(body, dict):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_body", "request body must be a JSON object")

        worker_id = str(body.get("worker_id") or "").strip()
        if not worker_id or not SAFE_ID_RE.match(worker_id):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_worker_id", "valid worker_id is required")

        host = str(body.get("host") or "").strip()
        arch = str(body.get("arch") or "any").strip()
        if arch not in VALID_ARCHES:
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_arch", f"arch must be one of {sorted(VALID_ARCHES)}")

        cores = body.get("cores", 1)
        if not _is_int(cores) or cores < 1:
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_cores", "cores must be a positive integer")

        gpu = bool(body.get("gpu", False))
        if "capabilities" not in body or body["capabilities"] is None:
            capabilities: list[str] = []
            cap_set: set[str] | None = None
        else:
            raw_caps = body["capabilities"]
            if not isinstance(raw_caps, list) or not all(isinstance(c, str) and c.strip() for c in raw_caps):
                raise HubError(HTTPStatus.BAD_REQUEST, "invalid_capabilities", "capabilities must be a list of strings")
            capabilities = [c.strip() for c in raw_caps]
            cap_set = set(capabilities)

        self._upsert_worker(
            worker_id,
            host=host,
            arch=arch,
            cores=cores,
            gpu=gpu,
            capabilities=capabilities,
        )

        leased: dict[str, Any] | None = None
        with self._mu_queue, permanent_lock(self.queue_tx_lock, blocking=True):
            q = self._load_queue_unlocked()
            tasks = q["tasks"]
            now_dt = self.now()
            changed = self._reclaim_expired_unlocked(tasks, now_dt)

            eligible: list[dict[str, Any]] = []
            for t in tasks.values():
                if t.get("status") != "pending":
                    continue
                if t["arch"] != "any" and t["arch"] != arch:
                    continue
                if t.get("requires_gpu") and not gpu:
                    continue
                if cap_set is not None and t["kind"] not in cap_set:
                    continue
                eligible.append(t)

            if eligible:
                eligible.sort(key=lambda t: (-int(t.get("priority", 0)), str(t.get("created_at", "")), t["task_id"]))
                chosen = eligible[0]
                lease_s = min(MAX_LEASE_S, max(0.001, float(chosen.get("lease_s", 300))))
                exp_dt = now_dt + dt.timedelta(seconds=lease_s)
                chosen["status"] = "leased"
                chosen["leased_by"] = worker_id
                chosen["attempts"] = int(chosen.get("attempts", 0)) + 1
                chosen["lease_expires_at"] = format_utc(exp_dt)
                chosen["updated_at"] = format_utc(now_dt)
                leased = dict(chosen)
                changed = True

            if changed:
                self._save_queue_unlocked(q)

        self._upsert_worker(worker_id, active_task_id=leased["task_id"] if leased else None)
        return leased

    def heartbeat_task(self, body: dict[str, Any]) -> dict[str, Any]:
        if not isinstance(body, dict):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_body", "request body must be a JSON object")
        worker_id = str(body.get("worker_id") or "").strip()
        task_id = str(body.get("task_id") or "").strip()
        if not worker_id or not task_id:
            raise HubError(HTTPStatus.BAD_REQUEST, "missing_fields", "worker_id and task_id are required")

        extend_s = body.get("extend_s")
        if extend_s is not None:
            extend_s = _validate_positive_finite(extend_s, "extend_s", MAX_LEASE_S)

        with self._mu_queue, permanent_lock(self.queue_tx_lock, blocking=True):
            q = self._load_queue_unlocked()
            tasks = q["tasks"]
            now_dt = self.now()
            changed = self._reclaim_expired_unlocked(tasks, now_dt)
            task = tasks.get(task_id)
            if task is None:
                if changed:
                    self._save_queue_unlocked(q)
                raise HubError(HTTPStatus.NOT_FOUND, "task_not_found", f"task not found: {task_id}")
            if task.get("status") != "leased" or task.get("leased_by") != worker_id:
                if changed:
                    self._save_queue_unlocked(q)
                raise HubError(
                    HTTPStatus.CONFLICT,
                    "lease_lost",
                    f"worker {worker_id!r} does not hold active lease for {task_id!r}",
                    {"status": task.get("status"), "leased_by": task.get("leased_by")},
                )
            dur = min(MAX_LEASE_S, max(0.001, float(extend_s if extend_s is not None else task.get("lease_s", 300))))
            task["lease_expires_at"] = format_utc(now_dt + dt.timedelta(seconds=dur))
            task["updated_at"] = format_utc(now_dt)
            self._save_queue_unlocked(q)
            out = dict(task)

        self._upsert_worker(worker_id, active_task_id=task_id)
        return out

    def complete_task(self, body: dict[str, Any]) -> dict[str, Any]:
        if not isinstance(body, dict):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_body", "request body must be a JSON object")
        worker_id = str(body.get("worker_id") or "").strip()
        task_id = str(body.get("task_id") or "").strip()
        status = str(body.get("status") or "").strip()
        if not worker_id or not task_id:
            raise HubError(HTTPStatus.BAD_REQUEST, "missing_fields", "worker_id and task_id are required")
        if status not in ("done", "failed"):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_status", "status must be 'done' or 'failed'")

        raw_outputs = body.get("output_artifacts", [])
        if not isinstance(raw_outputs, list):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_output_artifacts", "output_artifacts must be a list")
        output_artifacts: list[str] = []
        for sha in raw_outputs:
            try:
                output_artifacts.append(_validate_sha256(sha, "output_artifact"))
            except ValueError as exc:
                raise HubError(HTTPStatus.BAD_REQUEST, "invalid_output_artifacts", str(exc)) from exc

        elapsed_s = body.get("elapsed_s")
        if elapsed_s is not None:
            if not _is_number(elapsed_s) or not math.isfinite(float(elapsed_s)) or float(elapsed_s) < 0.0:
                raise HubError(HTTPStatus.BAD_REQUEST, "invalid_elapsed_s", "elapsed_s must be finite and non-negative")

        error_msg = body.get("error")
        if error_msg is not None and not isinstance(error_msg, str):
            error_msg = str(error_msg)

        with self._mu_queue, permanent_lock(self.queue_tx_lock, blocking=True):
            q = self._load_queue_unlocked()
            tasks = q["tasks"]
            now_dt = self.now()
            changed = self._reclaim_expired_unlocked(tasks, now_dt)
            task = tasks.get(task_id)
            if task is None:
                if changed:
                    self._save_queue_unlocked(q)
                raise HubError(HTTPStatus.NOT_FOUND, "task_not_found", f"task not found: {task_id}")
            if task.get("status") != "leased" or task.get("leased_by") != worker_id:
                if changed:
                    self._save_queue_unlocked(q)
                raise HubError(
                    HTTPStatus.CONFLICT,
                    "lease_lost",
                    f"worker {worker_id!r} does not hold active lease for {task_id!r}",
                    {"status": task.get("status"), "leased_by": task.get("leased_by")},
                )

            if status == "done":
                missing = [sha for sha in output_artifacts if not self.artifact_exists(sha)]
                if missing:
                    if changed:
                        self._save_queue_unlocked(q)
                    raise HubError(
                        HTTPStatus.BAD_REQUEST,
                        "missing_output_artifacts",
                        "all declared output_artifacts must exist in CAS before completing as done",
                        {"missing": missing},
                    )

            now_str = format_utc(now_dt)
            task["status"] = status
            task["result"] = body.get("result")
            task["output_artifacts"] = output_artifacts
            task["elapsed_s"] = float(elapsed_s) if elapsed_s is not None else None
            task["error"] = error_msg
            task["leased_by"] = None
            task["lease_expires_at"] = None
            task["completed_by"] = worker_id
            task["completed_at"] = now_str
            task["updated_at"] = now_str
            self._save_queue_unlocked(q)
            out = dict(task)

        self._upsert_worker(
            worker_id,
            active_task_id=None,
            inc_done=1 if status == "done" else 0,
        )
        return out

    def get_task(self, task_id: str) -> dict[str, Any]:
        if not SAFE_ID_RE.match(task_id):
            raise HubError(HTTPStatus.BAD_REQUEST, "invalid_task_id", f"invalid task_id: {task_id!r}")
        with self._mu_queue, permanent_lock(self.queue_tx_lock, blocking=True):
            q = self._load_queue_unlocked()
            tasks = q["tasks"]
            now_dt = self.now()
            if self._reclaim_expired_unlocked(tasks, now_dt):
                self._save_queue_unlocked(q)
            task = tasks.get(task_id)
            if task is None:
                raise HubError(HTTPStatus.NOT_FOUND, "task_not_found", f"task not found: {task_id}")
            return dict(task)

    def status_summary(self) -> dict[str, Any]:
        now_dt = self.now()
        with self._mu_queue, permanent_lock(self.queue_tx_lock, blocking=True):
            q = self._load_queue_unlocked()
            tasks = {tid: dict(t) for tid, t in q["tasks"].items()}
        self._reclaim_expired_unlocked(tasks, now_dt)

        queue_counts = {"pending": 0, "leased": 0, "done": 0, "failed": 0, "total": len(tasks)}
        for t in tasks.values():
            st = t.get("status", "pending")
            if st in queue_counts:
                queue_counts[st] += 1

        with self._mu_workers, permanent_lock(self.workers_tx_lock, blocking=True):
            wdata = self._load_workers_unlocked()
            workers = sorted(
                wdata["workers"].values(),
                key=lambda w: str(w.get("last_seen") or ""),
                reverse=True,
            )

        all_artifacts = self.list_artifacts(limit=1000)
        cas_counts: dict[str, int] = {}
        for a in all_artifacts:
            k = str(a.get("kind") or "unknown")
            cas_counts[k] = cas_counts.get(k, 0) + 1

        bb = read_blackboard_view(self.base, now=now_dt, limit=25, repo_root=self.repo_root)
        return {
            "ok": True,
            "ts": format_utc(now_dt),
            "workers": workers,
            "queue_counts": queue_counts,
            "cas_counts_by_kind": cas_counts,
            "recent_artifacts": all_artifacts[:20],
            "blackboard_active_claims": bb["active_claims"],
            "recent_findings": bb["findings"][:20],
        }


def make_hub_handler(state: HubState, *, token: str | None = None):
    expected_token_bytes = token.encode("utf-8") if token else None

    class HubRequestHandler(BaseHTTPRequestHandler):
        protocol_version = "HTTP/1.1"
        timeout = REQUEST_TIMEOUT_S

        def _send_json(
            self,
            status: int,
            payload: Any,
            *,
            extra_headers: dict[str, str] | None = None,
        ) -> None:
            raw = (json.dumps(payload, sort_keys=False) + "\n").encode("utf-8")
            if int(status) >= 400:
                self.close_connection = True
            self.send_response(int(status))
            self.send_header("Content-Type", "application/json; charset=utf-8")
            self.send_header("Content-Length", str(len(raw)))
            self.send_header("Cache-Control", "no-store")
            self.send_header("X-Content-Type-Options", "nosniff")
            if self.close_connection:
                self.send_header("Connection", "close")
            for k, v in (extra_headers or {}).items():
                self.send_header(k, v)
            self.end_headers()
            self.wfile.write(raw)

        def _check_write_auth(self) -> bool:
            if expected_token_bytes is None:
                return True
            hdr = self.headers.get("Authorization", "")
            parts = hdr.split(" ", 1)
            if len(parts) != 2 or parts[0].lower() != "bearer":
                self._send_json(
                    HTTPStatus.UNAUTHORIZED,
                    {"error": "unauthorized", "message": "bearer token required"},
                    extra_headers={"WWW-Authenticate": "Bearer"},
                )
                return False
            provided = parts[1].strip().encode("utf-8")
            if not hmac.compare_digest(provided, expected_token_bytes):
                self._send_json(
                    HTTPStatus.UNAUTHORIZED,
                    {"error": "unauthorized", "message": "invalid bearer token"},
                    extra_headers={"WWW-Authenticate": "Bearer"},
                )
                return False
            return True

        def _parse_content_length(self, max_bytes: int) -> int:
            if self.headers.get("Transfer-Encoding") is not None:
                self.close_connection = True
                raise HubError(
                    HTTPStatus.BAD_REQUEST,
                    "transfer_encoding_unsupported",
                    "Transfer-Encoding is not supported; provide exact Content-Length",
                )
            lengths = self.headers.get_all("Content-Length") or []
            if not lengths:
                raise HubError(HTTPStatus.LENGTH_REQUIRED, "length_required", "Content-Length header is required")
            if len(lengths) > 1:
                self.close_connection = True
                raise HubError(
                    HTTPStatus.BAD_REQUEST,
                    "duplicate_content_length",
                    "duplicate Content-Length headers are forbidden",
                )
            try:
                length = int(lengths[0].strip())
            except ValueError as exc:
                raise HubError(HTTPStatus.BAD_REQUEST, "invalid_content_length", "invalid Content-Length") from exc
            if length < 0:
                raise HubError(HTTPStatus.BAD_REQUEST, "invalid_content_length", "negative Content-Length")
            if length > max_bytes:
                self.close_connection = True
                raise HubError(
                    HTTPStatus.REQUEST_ENTITY_TOO_LARGE,
                    "payload_too_large",
                    f"body exceeds limit of {max_bytes} bytes",
                )
            return length

        def _read_body_exact(self, max_bytes: int) -> bytes:
            length = self._parse_content_length(max_bytes)
            remaining = length
            chunks: list[bytes] = []
            while remaining > 0:
                chunk = self.rfile.read(min(remaining, STREAM_CHUNK_BYTES))
                if not chunk:
                    raise HubError(HTTPStatus.BAD_REQUEST, "truncated_body", "unexpected EOF while reading body")
                chunks.append(chunk)
                remaining -= len(chunk)
            return b"".join(chunks)

        def _stream_body_to_temp_and_hash(self, dest_dir: Path, prefix: str, max_bytes: int) -> tuple[Path, int, str]:
            length = self._parse_content_length(max_bytes)
            dest_dir.mkdir(parents=True, exist_ok=True)
            fd, tmp_name = tempfile.mkstemp(prefix=prefix, dir=dest_dir)
            tmp_path = Path(tmp_name)
            h = hashlib.sha256()
            remaining = length
            try:
                with os.fdopen(fd, "wb") as f:
                    while remaining > 0:
                        chunk = self.rfile.read(min(remaining, STREAM_CHUNK_BYTES))
                        if not chunk:
                            raise HubError(HTTPStatus.BAD_REQUEST, "truncated_body", "unexpected EOF while reading body")
                        h.update(chunk)
                        f.write(chunk)
                        remaining -= len(chunk)
                    f.flush()
                    os.fsync(f.fileno())
            except Exception:
                try:
                    tmp_path.unlink()
                except OSError:
                    pass
                raise
            return tmp_path, length, h.hexdigest()

        def _read_json_body(self, max_bytes: int = MAX_JSON_BODY_BYTES) -> dict[str, Any]:
            raw = self._read_body_exact(max_bytes)
            try:
                obj = _parse_json_strict(raw.decode("utf-8"))
            except (UnicodeDecodeError, json.JSONDecodeError, ValueError) as exc:
                raise HubError(HTTPStatus.BAD_REQUEST, "invalid_json", f"malformed JSON: {exc}") from exc
            if not isinstance(obj, dict):
                raise HubError(HTTPStatus.BAD_REQUEST, "invalid_json", "JSON body must be an object")
            return obj

        def _parse_url(self) -> tuple[str, str, dict[str, list[str]]]:
            parsed = urlsplit(self.path)
            raw_path = parsed.path
            decoded_path = unquote(raw_path)
            query = parse_qs(parsed.query, keep_blank_values=False)
            return raw_path, decoded_path, query

        def _check_safe_path(self, raw_path: str, decoded_path: str) -> None:
            lowered = raw_path.lower()
            if (
                ".." in raw_path
                or ".." in decoded_path
                or "%2f" in lowered
                or "%5c" in lowered
                or "\\" in decoded_path
            ):
                if raw_path.startswith("/api/artifacts/"):
                    raise HubError(HTTPStatus.BAD_REQUEST, "invalid_sha256", "path traversal rejected")
                raise HubError(HTTPStatus.BAD_REQUEST, "invalid_path", "path traversal rejected")

        def _q1(self, query: dict[str, list[str]], key: str) -> str | None:
            vals = query.get(key)
            return vals[0] if vals else None

        def do_GET(self) -> None:
            try:
                raw_path, path, query = self._parse_url()
                self._check_safe_path(raw_path, path)

                if path == "/api/health":
                    self._send_json(HTTPStatus.OK, {"ok": True, "ts": state.now_iso()})
                    return

                if path == "/api/status":
                    self._send_json(HTTPStatus.OK, state.status_summary())
                    return

                if path == "/api/artifacts":
                    kind = self._q1(query, "kind")
                    since = self._q1(query, "since")
                    raw_limit = self._q1(query, "limit")
                    try:
                        limit = int(raw_limit) if raw_limit is not None else 100
                    except ValueError as exc:
                        raise HubError(HTTPStatus.BAD_REQUEST, "invalid_limit", "limit must be an integer") from exc
                    items = state.list_artifacts(kind=kind, since=since, limit=limit)
                    self._send_json(HTTPStatus.OK, {"artifacts": items, "count": len(items)})
                    return

                if path.startswith("/api/artifacts/"):
                    rest = path[len("/api/artifacts/"):]
                    parts = rest.split("/")
                    if len(parts) == 2 and parts[1] == "meta":
                        meta = state.get_artifact_meta(parts[0])
                        self._send_json(HTTPStatus.OK, meta)
                        return
                    if len(parts) == 1:
                        sha = parts[0]
                        blob_path, size = state.get_verified_blob_path(sha)
                        self.send_response(HTTPStatus.OK)
                        self.send_header("Content-Type", "application/octet-stream")
                        self.send_header("Content-Length", str(size))
                        self.send_header("X-Artifact-SHA256", sha)
                        self.send_header("Cache-Control", "no-store")
                        self.send_header("X-Content-Type-Options", "nosniff")
                        self.end_headers()
                        with blob_path.open("rb") as f:
                            while True:
                                chunk = f.read(STREAM_CHUNK_BYTES)
                                if not chunk:
                                    break
                                self.wfile.write(chunk)
                        return
                    raise HubError(HTTPStatus.BAD_REQUEST, "invalid_sha256", "invalid artifact route")

                if path.startswith("/api/tasks/"):
                    tid = path[len("/api/tasks/"):]
                    if "/" in tid or not tid:
                        raise HubError(HTTPStatus.NOT_FOUND, "not_found", "unknown route")
                    self._send_json(HTTPStatus.OK, {"task": state.get_task(tid)})
                    return

                if path == "/api/blackboard":
                    raw_limit = self._q1(query, "limit")
                    try:
                        limit = int(raw_limit) if raw_limit is not None else None
                    except ValueError as exc:
                        raise HubError(HTTPStatus.BAD_REQUEST, "invalid_limit", "limit must be an integer") from exc
                    try:
                        view = read_blackboard_view(
                            state.base,
                            now=state.now(),
                            topic=self._q1(query, "topic"),
                            tag=self._q1(query, "tag"),
                            track=self._q1(query, "track"),
                            since=self._q1(query, "since"),
                            kind=self._q1(query, "kind"),
                            limit=limit,
                            repo_root=state.repo_root,
                        )
                    except ValueError as exc:
                        raise HubError(HTTPStatus.BAD_REQUEST, "invalid_query", str(exc)) from exc
                    self._send_json(HTTPStatus.OK, view)
                    return

                raise HubError(HTTPStatus.NOT_FOUND, "not_found", f"unknown route: {path}")
            except HubError as err:
                self._send_json(err.status, err.to_payload())
            except Exception as exc:
                self._send_json(HTTPStatus.INTERNAL_SERVER_ERROR, {"error": "internal_error", "message": str(exc)})

        def do_PUT(self) -> None:
            try:
                if not self._check_write_auth():
                    return
                raw_path, path, query = self._parse_url()
                self._check_safe_path(raw_path, path)

                if not path.startswith("/api/artifacts/"):
                    raise HubError(HTTPStatus.NOT_FOUND, "not_found", f"unknown PUT route: {path}")

                rest = path[len("/api/artifacts/"):]
                if "/" in rest or not SHA256_RE.match(rest):
                    raise HubError(HTTPStatus.BAD_REQUEST, "invalid_sha256", "artifact digest must be 64 lowercase hex chars")

                # Validate headers and metadata before streaming up to `max_artifact_bytes` from the socket.
                kind = (self.headers.get("X-Artifact-Kind") or self._q1(query, "kind") or "").strip()
                producer = (self.headers.get("X-Artifact-Producer") or self._q1(query, "producer") or "").strip()
                task_id = (self.headers.get("X-Artifact-Task-Id") or self._q1(query, "task_id") or "").strip()
                verified_by = (self.headers.get("X-Artifact-Verified-By") or self._q1(query, "verified_by") or "").strip()
                raw_meta = self.headers.get("X-Artifact-Meta") or self._q1(query, "meta")
                meta_obj: dict[str, Any] = {}
                if raw_meta:
                    try:
                        parsed_meta = _parse_json_strict(raw_meta)
                    except (json.JSONDecodeError, ValueError) as exc:
                        raise HubError(HTTPStatus.BAD_REQUEST, "invalid_meta", f"malformed meta JSON: {exc}") from exc
                    if not isinstance(parsed_meta, dict):
                        raise HubError(HTTPStatus.BAD_REQUEST, "invalid_meta", "meta must be a JSON object")
                    meta_obj = parsed_meta
                sha, extra_meta = state.validate_artifact_metadata(rest, kind=kind, meta=meta_obj)

                blob_dir = state._blob_path(sha).parent
                tmp_path, size, actual = self._stream_body_to_temp_and_hash(
                    blob_dir, f".{sha}.", state.max_artifact_bytes
                )
                if actual != sha:
                    try:
                        tmp_path.unlink()
                    except OSError:
                        pass
                    raise HubError(
                        HTTPStatus.BAD_REQUEST,
                        "sha256_mismatch",
                        "uploaded content SHA-256 does not match URL digest",
                        {"expected": sha, "actual": actual},
                    )

                stored, existed = state.commit_verified_temp_artifact(
                    sha,
                    tmp_path,
                    size,
                    kind=kind,
                    producer=producer,
                    task_id=task_id,
                    verified_by=verified_by,
                    extra_meta=extra_meta,
                )
                status = HTTPStatus.OK if existed else HTTPStatus.CREATED
                hdrs = {"X-Artifact-SHA256": stored["sha256"]}
                if existed:
                    hdrs["X-Artifact-Existed"] = "1"
                self._send_json(status, stored, extra_headers=hdrs)
            except HubError as err:
                self._send_json(err.status, err.to_payload())
            except Exception as exc:
                self._send_json(HTTPStatus.INTERNAL_SERVER_ERROR, {"error": "internal_error", "message": str(exc)})

        def do_POST(self) -> None:
            try:
                if not self._check_write_auth():
                    return
                raw_path, path, _ = self._parse_url()
                self._check_safe_path(raw_path, path)

                if path == "/api/tasks/enqueue":
                    body = self._read_json_body()
                    task = state.enqueue_task(body)
                    self._send_json(HTTPStatus.CREATED, {"task": task})
                    return

                if path == "/api/tasks/lease":
                    body = self._read_json_body()
                    task = state.lease_task(body)
                    self._send_json(HTTPStatus.OK, {"task": task})
                    return

                if path == "/api/tasks/heartbeat":
                    body = self._read_json_body()
                    task = state.heartbeat_task(body)
                    self._send_json(HTTPStatus.OK, {"task": task})
                    return

                if path == "/api/tasks/complete":
                    body = self._read_json_body()
                    task = state.complete_task(body)
                    self._send_json(HTTPStatus.OK, {"task": task})
                    return

                if path == "/api/blackboard":
                    body = self._read_json_body()
                    try:
                        rec = post_record(
                            state.base,
                            kind=body.get("kind", ""),
                            author=body.get("author", ""),
                            track=body.get("track", ""),
                            topic=body.get("topic", ""),
                            summary=body.get("summary", ""),
                            artifact_sha=body.get("artifact_sha"),
                            expires_at=body.get("expires_at"),
                            ttl_s=body.get("ttl_s"),
                            tags=body.get("tags"),
                            meta=body.get("meta"),
                            record_id=body.get("id"),
                            ts=body.get("ts") or state.now(),
                            repo_root=state.repo_root,
                        )
                    except PayloadTooLargeError as exc:
                        raise HubError(HTTPStatus.REQUEST_ENTITY_TOO_LARGE, "payload_too_large", str(exc)) from exc
                    except ValueError as exc:
                        raise HubError(HTTPStatus.BAD_REQUEST, "invalid_blackboard_record", str(exc)) from exc
                    self._send_json(HTTPStatus.CREATED, {"record": rec})
                    return

                raise HubError(HTTPStatus.NOT_FOUND, "not_found", f"unknown POST route: {path}")
            except HubError as err:
                self._send_json(err.status, err.to_payload())
            except Exception as exc:
                self._send_json(HTTPStatus.INTERNAL_SERVER_ERROR, {"error": "internal_error", "message": str(exc)})

        def _method_not_allowed(self) -> None:
            self._send_json(HTTPStatus.METHOD_NOT_ALLOWED, {"error": "method_not_allowed", "message": "method not allowed"})

        do_DELETE = _method_not_allowed
        do_PATCH = _method_not_allowed

        def log_message(self, fmt: str, *args: Any) -> None:
            return

    return HubRequestHandler


class HubHTTPServer(ThreadingHTTPServer):
    allow_reuse_address = True
    daemon_threads = True


def create_hub_server(
    state_dir: str | Path,
    *,
    host: str = "127.0.0.1",
    port: int = 0,
    token: str | None = None,
    token_file: str | Path | None = None,
    max_artifact_bytes: int = MAX_ARTIFACT_BYTES_DEFAULT,
    clock: Callable[[], dt.datetime] | None = None,
    repo_root: Path = ROOT,
    use_env_token: bool = False,
) -> tuple[HubHTTPServer, HubState]:
    """Validate bind host and construct a ready-to-serve HubHTTPServer."""
    bind_host = validate_bind_host(host)
    addr = ipaddress.ip_address(bind_host)

    resolved_token: str | None
    if token is not None or token_file is not None or use_env_token:
        resolved_token = load_hub_token(token=token, token_file=token_file, repo_root=repo_root)
    else:
        resolved_token = None

    state = HubState(
        state_dir,
        max_artifact_bytes=max_artifact_bytes,
        clock=clock,
        repo_root=repo_root,
    )

    server_cls = type(
        "BoundHubHTTPServer",
        (HubHTTPServer,),
        {"address_family": socket.AF_INET6 if addr.version == 6 else socket.AF_INET},
    )
    server = server_cls((bind_host, int(port)), make_hub_handler(state, token=resolved_token))
    return server, state


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--host", default="127.0.0.1", help="Loopback or Tailscale IP (wildcards forbidden)")
    ap.add_argument("--port", type=int, default=5190, help="TCP port (0 for ephemeral)")
    ap.add_argument("--state-dir", type=Path, help="External RSI state directory")
    ap.add_argument("--config", type=Path, help="External RSI config JSON (fallback: $RSI_CONFIG_FILE)")
    ap.add_argument("--token-file", type=Path, default=None, help="External file containing bearer token")
    ap.add_argument("--max-artifact-bytes", type=int, default=MAX_ARTIFACT_BYTES_DEFAULT)
    ap.add_argument("--port-file", type=Path, default=None, help="Write bound port number atomically (external path)")
    args = ap.parse_args(argv)

    if args.state_dir:
        state_dir = ensure_safe_state_dir(args.state_dir, "state_dir")
    else:
        cfg = load_config(args.config)
        state_dir = ensure_safe_state_dir(cfg["state_dir"], "state_dir")

    token = load_hub_token(token_file=args.token_file)
    server, _ = create_hub_server(
        state_dir,
        host=args.host,
        port=args.port,
        token=token,
        max_artifact_bytes=args.max_artifact_bytes,
    )
    bind_host, actual_port = server.server_address[:2]

    if args.port_file:
        pf = ensure_safe_state_dir(args.port_file, "port_file")
        atomic_write_bytes(pf, f"{actual_port}\n".encode("utf-8"), mode=0o644)

    def _handle_stop(signum: int, _frame: Any) -> None:
        threading.Thread(target=server.shutdown, daemon=True).start()

    signal.signal(signal.SIGTERM, _handle_stop)
    signal.signal(signal.SIGINT, _handle_stop)

    host_fmt = f"[{bind_host}]" if ":" in bind_host else bind_host
    auth_mode = "bearer" if token else "none"
    print(f"rsi-hub listening on http://{host_fmt}:{actual_port} (state={state_dir}, auth={auth_mode})", flush=True)
    try:
        server.serve_forever(poll_interval=0.1)
    finally:
        server.server_close()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
