#!/usr/bin/env python
"""Lightweight zero-token multi-core worker daemon for Cross-Machine RSI.

Connects to `scripts/rsi/hub.py`, mirrors CAS artifacts locally with mandatory
SHA-256 verification on every read/download, supports verified `binary`
auto-sync (`chmod 0755`), executes only explicitly allowlisted structured task
runners (no arbitrary shell execution), keeps long leases alive via a background
heartbeat thread, and supports `--slots N` multi-core supervision with optional
`taskset -c <core>` pinning.
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass, field
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shutil
import signal
import socket
import subprocess
import sys
import tempfile
import threading
import time
from typing import Any, Callable
from urllib.error import HTTPError, URLError
from urllib.parse import urlencode
from urllib.request import Request, urlopen

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

from rsi.blackboard import ensure_safe_state_dir, sha256_file
from rsi.common import utc_now
from rsi.hub import SAFE_ID_RE, SHA256_RE, STREAM_CHUNK_BYTES, load_hub_token

SAFE_DISP_NAME_RE = re.compile(r"\A(?!.*\.\.)[A-Za-z0-9._-]{1,128}\.disp\Z")
MAX_TAIL_CHARS = 4096


def detect_arch() -> str:
    m = platform.machine().lower()
    if m in ("aarch64", "arm64"):
        return "aarch64"
    if m in ("x86_64", "amd64"):
        return "x86_64"
    return "any"


def sanitize_worker_id(raw: str) -> str:
    cleaned = re.sub(r"[^A-Za-z0-9._:-]+", "-", raw).strip("-")[:120]
    if not cleaned or not SAFE_ID_RE.match(cleaned):
        return f"worker-{os.getpid()}"
    return cleaned


class HubClient:
    """Pure-stdlib HTTP client for `scripts/rsi/hub.py`."""

    def __init__(
        self,
        hub_url: str,
        *,
        token: str | None = None,
        timeout_s: float = 30.0,
    ) -> None:
        self.base_url = hub_url.rstrip("/")
        self._token = token.strip() if token else None
        self.timeout_s = float(timeout_s)

    def _headers(self, extra: dict[str, str] | None = None, *, auth: bool = True) -> dict[str, str]:
        hdrs: dict[str, str] = {}
        if auth and self._token:
            hdrs["Authorization"] = f"Bearer {self._token}"
        if extra:
            hdrs.update(extra)
        return hdrs

    def _request_json(
        self,
        method: str,
        path: str,
        *,
        body: Any = None,
        query: dict[str, Any] | None = None,
        auth: bool = True,
    ) -> Any:
        url = f"{self.base_url}{path}"
        if query:
            filtered = {k: str(v) for k, v in query.items() if v is not None and v != ""}
            if filtered:
                url = f"{url}?{urlencode(filtered)}"
        data: bytes | None = None
        extra_hdrs: dict[str, str] = {}
        if body is not None:
            data = json.dumps(body, sort_keys=False).encode("utf-8")
            extra_hdrs["Content-Type"] = "application/json; charset=utf-8"
        req = Request(url, data=data, headers=self._headers(extra_hdrs, auth=auth), method=method)
        with urlopen(req, timeout=self.timeout_s) as resp:
            return json.loads(resp.read().decode("utf-8"))

    def health(self) -> dict[str, Any]:
        return self._request_json("GET", "/api/health", auth=False)

    def status(self) -> dict[str, Any]:
        return self._request_json("GET", "/api/status", auth=False)

    def upload_artifact(
        self,
        data: bytes,
        *,
        kind: str,
        producer: str = "",
        task_id: str = "",
        verified_by: str = "",
        meta: dict[str, Any] | None = None,
    ) -> dict[str, Any]:
        sha = hashlib.sha256(data).hexdigest()
        hdrs = {
            "Content-Type": "application/octet-stream",
            "X-Artifact-Kind": kind,
            "X-Artifact-Producer": producer,
            "X-Artifact-Task-Id": task_id,
            "X-Artifact-Verified-By": verified_by,
        }
        if meta:
            hdrs["X-Artifact-Meta"] = json.dumps(meta, sort_keys=False)
        req = Request(
            f"{self.base_url}/api/artifacts/{sha}",
            data=data,
            headers=self._headers(hdrs, auth=True),
            method="PUT",
        )
        with urlopen(req, timeout=self.timeout_s) as resp:
            return json.loads(resp.read().decode("utf-8"))

    def get_artifact_meta(self, sha256: str) -> dict[str, Any]:
        if not SHA256_RE.match(sha256):
            raise ValueError(f"invalid sha256: {sha256!r}")
        return self._request_json("GET", f"/api/artifacts/{sha256}/meta", auth=False)

    def list_artifacts(
        self,
        *,
        kind: str | None = None,
        since: str | None = None,
        limit: int | None = None,
    ) -> list[dict[str, Any]]:
        res = self._request_json(
            "GET",
            "/api/artifacts",
            query={"kind": kind, "since": since, "limit": limit},
            auth=False,
        )
        return list(res.get("artifacts") or [])

    def download_artifact_to_file(self, sha256: str, dest: Path) -> str:
        """Stream artifact from hub into `dest` while verifying SHA-256."""
        if not SHA256_RE.match(sha256):
            raise ValueError(f"invalid sha256: {sha256!r}")
        req = Request(f"{self.base_url}/api/artifacts/{sha256}", headers=self._headers(auth=False), method="GET")
        h = hashlib.sha256()
        with urlopen(req, timeout=self.timeout_s) as resp:
            hdr_sha = (resp.headers.get("X-Artifact-SHA256") or "").strip()
            if hdr_sha and hdr_sha != sha256:
                raise ValueError(f"hub header SHA-256 mismatch: expected {sha256}, got {hdr_sha}")
            with dest.open("wb") as f:
                while True:
                    chunk = resp.read(STREAM_CHUNK_BYTES)
                    if not chunk:
                        break
                    h.update(chunk)
                    f.write(chunk)
                f.flush()
                os.fsync(f.fileno())
        actual = h.hexdigest()
        if actual != sha256:
            try:
                dest.unlink()
            except OSError:
                pass
            raise ValueError(f"downloaded artifact SHA-256 mismatch: expected {sha256}, got {actual}")
        return actual

    def enqueue_task(self, spec: dict[str, Any]) -> dict[str, Any]:
        return self._request_json("POST", "/api/tasks/enqueue", body=spec, auth=True)["task"]

    def lease_task(self, worker_info: dict[str, Any]) -> dict[str, Any] | None:
        return self._request_json("POST", "/api/tasks/lease", body=worker_info, auth=True).get("task")

    def heartbeat(self, worker_id: str, task_id: str, *, extend_s: float | None = None) -> dict[str, Any]:
        payload: dict[str, Any] = {"worker_id": worker_id, "task_id": task_id}
        if extend_s is not None:
            payload["extend_s"] = extend_s
        return self._request_json("POST", "/api/tasks/heartbeat", body=payload, auth=True)["task"]

    def complete_task(
        self,
        worker_id: str,
        task_id: str,
        *,
        status: str,
        result: Any = None,
        output_artifacts: list[str] | None = None,
        elapsed_s: float | None = None,
        error: str | None = None,
    ) -> dict[str, Any]:
        payload: dict[str, Any] = {
            "worker_id": worker_id,
            "task_id": task_id,
            "status": status,
            "result": result,
            "output_artifacts": list(output_artifacts or []),
            "elapsed_s": elapsed_s,
            "error": error,
        }
        return self._request_json("POST", "/api/tasks/complete", body=payload, auth=True)["task"]

    def post_blackboard(self, record: dict[str, Any]) -> dict[str, Any]:
        return self._request_json("POST", "/api/blackboard", body=record, auth=True)["record"]

    def get_blackboard(
        self,
        *,
        topic: str | None = None,
        tag: str | None = None,
        track: str | None = None,
        since: str | None = None,
        kind: str | None = None,
        limit: int | None = None,
    ) -> dict[str, Any]:
        return self._request_json(
            "GET",
            "/api/blackboard",
            query={"topic": topic, "tag": tag, "track": track, "since": since, "kind": kind, "limit": limit},
            auth=False,
        )


class LocalCASCache:
    """Verified local CAS mirror and executable binary sync cache."""

    def __init__(self, cache_dir: str | Path, *, repo_root: Path = ROOT) -> None:
        self.base = ensure_safe_state_dir(cache_dir, "cache_dir", repo_root=repo_root)
        self.blobs_dir = (self.base / "blobs").resolve()
        self.bins_dir = (self.base / "bins").resolve()
        self.work_dir = (self.base / "work").resolve()
        for d in (self.blobs_dir, self.bins_dir, self.work_dir):
            d.mkdir(parents=True, exist_ok=True)

    def blob_path(self, sha256: str) -> Path:
        if not SHA256_RE.match(sha256):
            raise ValueError(f"invalid sha256: {sha256!r}")
        p = (self.blobs_dir / sha256[:2] / sha256).resolve()
        if self.blobs_dir not in p.parents:
            raise ValueError("blob path escapes cache_dir")
        return p

    def bin_path(self, sha256: str) -> Path:
        if not SHA256_RE.match(sha256):
            raise ValueError(f"invalid sha256: {sha256!r}")
        p = (self.bins_dir / sha256).resolve()
        if p.parent != self.bins_dir:
            raise ValueError("binary path escapes cache_dir")
        return p

    def _download_verified(self, client: HubClient, sha256: str, dst: Path, *, mode: int, prefix: str) -> Path:
        dst.parent.mkdir(parents=True, exist_ok=True)
        fd, tmp_name = tempfile.mkstemp(prefix=prefix, dir=dst.parent)
        os.close(fd)
        tmp_path = Path(tmp_name)
        try:
            client.download_artifact_to_file(sha256, tmp_path)
            os.chmod(tmp_path, mode)
            os.replace(tmp_path, dst)
        except Exception:
            try:
                tmp_path.unlink()
            except OSError:
                pass
            raise
        return dst

    def fetch_blob(self, client: HubClient, sha256: str) -> Path:
        """Return path to locally mirrored artifact after verifying SHA-256 on disk."""
        dst = self.blob_path(sha256)
        if dst.is_file():
            if sha256_file(dst) == sha256:
                return dst
            try:
                dst.unlink()
            except OSError:
                pass
        return self._download_verified(client, sha256, dst, mode=0o644, prefix=f".{sha256}.")

    def fetch_bytes(self, client: HubClient, sha256: str) -> bytes:
        p = self.fetch_blob(client, sha256)
        data = p.read_bytes()
        if hashlib.sha256(data).hexdigest() != sha256:
            raise ValueError(f"local CAS bytes failed SHA-256 verification: {sha256}")
        return data

    def sync_binary(self, client: HubClient, sha256: str) -> Path:
        """Download and verify a `binary` artifact from hub CAS and make it executable (0755)."""
        dst = self.bin_path(sha256)
        if dst.is_file() and os.access(dst, os.X_OK):
            if sha256_file(dst) == sha256:
                return dst
            try:
                dst.unlink()
            except OSError:
                pass

        meta = client.get_artifact_meta(sha256)
        if meta.get("kind") != "binary":
            raise ValueError(f"refusing to sync non-binary artifact {sha256} (kind={meta.get('kind')!r})")

        return self._download_verified(client, sha256, dst, mode=0o755, prefix=f".bin-{sha256}.")


def run_verified_subprocess(
    cmd: list[str],
    *,
    cwd: Path,
    env: dict[str, str],
    timeout_s: float,
    pin_core: int | None = None,
    stop_event: threading.Event | None = None,
    stop_fn: Callable[[], bool] | None = None,
) -> dict[str, Any]:
    """Run an argv-only command with exact child `ru_maxrss` via `os.wait4` and full process-group kill."""
    full_cmd = list(cmd)
    if pin_core is not None and shutil.which("taskset"):
        full_cmd = ["taskset", "-c", str(pin_core), *full_cmd]

    def _should_stop() -> bool:
        return bool((stop_event is not None and stop_event.is_set()) or (stop_fn is not None and stop_fn()))

    t0 = time.monotonic()
    with tempfile.TemporaryDirectory(prefix="rsi-exec-") as td:
        out_path = Path(td) / "stdout.txt"
        err_path = Path(td) / "stderr.txt"
        with out_path.open("wb") as out_f, err_path.open("wb") as err_f:
            proc = subprocess.Popen(
                full_cmd,
                cwd=str(cwd),
                env=env,
                stdin=subprocess.DEVNULL,
                stdout=out_f,
                stderr=err_f,
                start_new_session=True,
            )
            timed_out = False
            cancelled = False
            status_code: int | None = None
            max_rss_kb = 0
            reaped = False

            try:
                poll_s = 0.005
                while True:
                    pid, raw_status, rusage = os.wait4(proc.pid, os.WNOHANG)
                    if pid == proc.pid:
                        status_code = os.waitstatus_to_exitcode(raw_status)
                        max_rss_kb = int(rusage.ru_maxrss)
                        reaped = True
                        break
                    if _should_stop():
                        cancelled = True
                        break
                    if (time.monotonic() - t0) >= timeout_s:
                        timed_out = True
                        break
                    time.sleep(poll_s)
                    if poll_s < 0.02:
                        poll_s = min(0.02, poll_s * 2)

                if not reaped:
                    try:
                        os.killpg(proc.pid, signal.SIGTERM)
                    except ProcessLookupError:
                        pass
                    deadline = time.monotonic() + 1.0
                    # Wait for the session leader with WNOWAIT so its PGID stays reserved while
                    # we send a guaranteed follow-up SIGKILL to any SIGTERM-ignoring grandchildren.
                    while time.monotonic() < deadline:
                        if hasattr(os, "waitid") and hasattr(os, "WNOWAIT"):
                            res_id = os.waitid(os.P_PID, proc.pid, os.WEXITED | os.WNOHANG | os.WNOWAIT)
                            if res_id is not None:
                                break
                        time.sleep(0.02)
                    try:
                        os.killpg(proc.pid, signal.SIGKILL)
                    except ProcessLookupError:
                        pass
                    _, raw_status, rusage = os.wait4(proc.pid, 0)
                    status_code = os.waitstatus_to_exitcode(raw_status)
                    max_rss_kb = int(rusage.ru_maxrss)
                    reaped = True
            finally:
                if not reaped:
                    try:
                        os.killpg(proc.pid, signal.SIGKILL)
                    except ProcessLookupError:
                        pass
                    try:
                        _, raw_status, rusage = os.wait4(proc.pid, 0)
                        status_code = os.waitstatus_to_exitcode(raw_status)
                        max_rss_kb = int(rusage.ru_maxrss)
                    except ChildProcessError:
                        pass

            proc.returncode = status_code

        elapsed_s = time.monotonic() - t0
        stdout_text = out_path.read_text(encoding="utf-8", errors="replace")
        stderr_text = err_path.read_text(encoding="utf-8", errors="replace")

    return {
        "returncode": status_code,
        "elapsed_s": round(elapsed_s, 4),
        "max_rss_kb": max_rss_kb,
        "stdout": stdout_text,
        "stderr": stderr_text,
        "timed_out": timed_out,
        "cancelled": cancelled,
    }


@dataclass
class TaskOutcome:
    status: str
    result: dict[str, Any] = field(default_factory=dict)
    output_artifacts: list[str] = field(default_factory=list)
    error: str | None = None


@dataclass
class TaskContext:
    worker_id: str
    host: str
    arch: str
    client: HubClient
    cache: LocalCASCache
    disp_bin: Path | None
    wire_bin: Path | None
    repo_dir: Path
    pin_core: int | None
    allow_synced_bins: bool
    stop_event: threading.Event
    stop_fn: Callable[[], bool] | None = None

    def fetch_blob(self, sha256: str) -> Path:
        return self.cache.fetch_blob(self.client, sha256)

    def fetch_bytes(self, sha256: str) -> bytes:
        return self.cache.fetch_bytes(self.client, sha256)

    def sync_binary(self, sha256: str) -> Path:
        if not self.allow_synced_bins:
            raise ValueError("binary auto-sync is disabled on this worker")
        return self.cache.sync_binary(self.client, sha256)

    def upload_json_artifact(
        self,
        obj: Any,
        *,
        kind: str,
        task_id: str,
        verified_by: str,
        meta: dict[str, Any] | None = None,
    ) -> str:
        raw = (json.dumps(obj, indent=2, sort_keys=False) + "\n").encode("utf-8")
        stored = self.client.upload_artifact(
            raw,
            kind=kind,
            producer=self.worker_id,
            task_id=task_id,
            verified_by=verified_by,
            meta=meta,
        )
        return str(stored["sha256"])

    def maybe_post_blackboard(
        self,
        payload: dict[str, Any],
        *,
        kind: str,
        default_track: str,
        summary: str,
        artifact_sha: str,
        default_tags: list[str],
        meta: dict[str, Any],
    ) -> None:
        bb_topic = str(payload.get("blackboard_topic") or "").strip()
        if not bb_topic:
            return
        self.client.post_blackboard({
            "kind": kind,
            "author": self.worker_id,
            "track": str(payload.get("blackboard_track") or default_track),
            "topic": bb_topic,
            "summary": str(payload.get("blackboard_summary") or summary),
            "artifact_sha": artifact_sha,
            "tags": list(payload.get("blackboard_tags") or default_tags),
            "meta": meta,
        })


RunnerFn = Callable[[dict[str, Any], TaskContext], TaskOutcome]
TASK_RUNNERS: dict[str, RunnerFn] = {}


def register_runner(kind: str, fn: RunnerFn) -> None:
    TASK_RUNNERS[kind] = fn


def _tail(text: str, limit: int = MAX_TAIL_CHARS) -> str:
    if len(text) <= limit:
        return text
    return "... [truncated] ...\n" + text[-limit:]


def _clean_subproc_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    safe_keys = ("PATH", "LANG", "LC_ALL", "TERM", "TZ", "TMPDIR", "LD_LIBRARY_PATH", "HOME")
    env = {k: os.environ[k] for k in safe_keys if k in os.environ}
    env["DISP_NO_CAP"] = "1"
    env["PYTHONUNBUFFERED"] = "1"
    if extra:
        env.update(extra)
    return env


def _runner_noop_echo(task: dict[str, Any], ctx: TaskContext) -> TaskOutcome:
    """Fast self-test runner verifying input CAS downloads and uploading a receipt."""
    task_id = str(task["task_id"])
    payload = task.get("payload") or {}
    inputs_summary: list[dict[str, Any]] = []
    for sha in task.get("input_artifacts") or []:
        data = ctx.fetch_bytes(sha)
        preview = data[:256].decode("utf-8", errors="replace")
        inputs_summary.append({
            "sha256": sha,
            "size": len(data),
            "preview": preview,
        })

    receipt = {
        "runner": "noop_echo",
        "task_id": task_id,
        "worker_id": ctx.worker_id,
        "host": ctx.host,
        "arch": ctx.arch,
        "message": str(payload.get("message", "")),
        "echo": payload.get("echo"),
        "inputs": inputs_summary,
        "ts": utc_now(),
    }
    receipt_sha = ctx.upload_json_artifact(
        receipt,
        kind="receipt",
        task_id=task_id,
        verified_by="noop_echo",
        meta={"input_count": len(inputs_summary)},
    )

    ctx.maybe_post_blackboard(
        payload,
        kind="finding",
        default_track="",
        summary=f"noop_echo completed {task_id}",
        artifact_sha=receipt_sha,
        default_tags=["noop_echo"],
        meta={"task_id": task_id, "input_artifacts": list(task.get("input_artifacts") or [])},
    )

    return TaskOutcome(
        status="done",
        result={"receipt_sha": receipt_sha, "input_count": len(inputs_summary), "message": receipt["message"]},
        output_artifacts=[receipt_sha],
    )


def _resolve_pinned_binary(payload: dict[str, Any], configured_bin: Path | None, ctx: TaskContext, label: str) -> Path:
    bin_sha = payload.get("binary_sha")
    if bin_sha is not None and bin_sha != "":
        if not isinstance(bin_sha, str) or not SHA256_RE.match(bin_sha):
            raise ValueError(f"{label}: invalid binary_sha")
        return ctx.sync_binary(bin_sha)
    if configured_bin is None:
        raise ValueError(f"{label}: no configured binary and no binary_sha provided")
    resolved = configured_bin.expanduser().resolve()
    if not resolved.is_file() or not os.access(resolved, os.X_OK):
        raise ValueError(f"{label}: configured binary is not executable: {resolved}")
    return resolved


def _runner_disp_verify(task: dict[str, Any], ctx: TaskContext) -> TaskOutcome:
    """Run a pinned or CAS-synced `disp` binary on a repo-relative or CAS-verified `.disp` target."""
    task_id = str(task["task_id"])
    payload = task.get("payload") or {}
    if "bin" in payload or "command" in payload or "shell" in payload:
        raise ValueError("disp_verify rejects arbitrary executable/shell overrides in payload")

    disp_bin = _resolve_pinned_binary(payload, ctx.disp_bin, ctx, "disp_verify")
    mode = str(payload.get("mode") or "test").strip()
    if mode not in ("test", "verify", "lint", "eval"):
        raise ValueError(f"disp_verify: invalid mode {mode!r}; expected one of test, verify, lint, eval")

    cold = bool(payload.get("cold", False))
    expect_fail = bool(payload.get("expect_fail", False))
    timeout_s = max(1.0, min(float(payload.get("timeout_s", 300)), 1800.0))

    with tempfile.TemporaryDirectory(prefix="rsi-disp-", dir=ctx.cache.work_dir) as td:
        tmp_dir = Path(td)
        source_sha = payload.get("source_artifact_sha")
        rel_target = payload.get("target")
        if source_sha and rel_target:
            raise ValueError("disp_verify: specify either source_artifact_sha or target, not both")

        if source_sha:
            if not isinstance(source_sha, str) or not SHA256_RE.match(source_sha):
                raise ValueError("disp_verify: invalid source_artifact_sha")
            raw_src = ctx.fetch_bytes(source_sha)
            fname = str(payload.get("source_filename") or "module.test.disp").strip()
            if not SAFE_DISP_NAME_RE.match(fname):
                raise ValueError(f"disp_verify: invalid source_filename {fname!r}")
            target_path = tmp_dir / fname
            target_path.write_bytes(raw_src)
            target_label = f"cas:{source_sha[:12]}/{fname}"
        elif rel_target:
            if not isinstance(rel_target, str) or not rel_target.endswith(".disp"):
                raise ValueError("disp_verify: target must be a relative .disp path")
            t_path = Path(rel_target)
            if t_path.is_absolute() or ".." in t_path.parts:
                raise ValueError("disp_verify: target must be relative without '..'")
            repo_res = ctx.repo_dir.resolve()
            resolved = (repo_res / t_path).resolve()
            if repo_res not in resolved.parents or not resolved.is_file():
                raise ValueError(f"disp_verify: target not found inside repo_dir: {rel_target}")
            target_path = resolved
            target_label = rel_target
        else:
            raise ValueError("disp_verify: either target or source_artifact_sha is required")

        if mode == "test":
            cmd = [str(disp_bin), "test", "--verify", "--profile", str(target_path)]
        elif mode == "verify":
            cmd = [str(disp_bin), "--verify", str(target_path)]
        elif mode == "lint":
            cmd = [str(disp_bin), "lint", "--strict", str(target_path)]
        else:
            cmd = [str(disp_bin), str(target_path)]

        mod_cache_dir = tmp_dir / "mod-cache"
        mod_cache_dir.mkdir(parents=True, exist_ok=True)
        extra_env = {
            "DISP_ROOT": str(ctx.repo_dir.resolve()),
            "DISP_MOD_CACHE_DIR": str(mod_cache_dir),
        }
        if cold:
            extra_env["DISP_MOD_CACHE"] = "0"
            extra_env["DISP_MEMO_CACHE"] = "0"

        cwd = ctx.repo_dir.resolve() if ctx.repo_dir.is_dir() else tmp_dir
        res = run_verified_subprocess(
            cmd,
            cwd=cwd,
            env=_clean_subproc_env(extra_env),
            timeout_s=timeout_s,
            pin_core=ctx.pin_core,
            stop_event=ctx.stop_event,
            stop_fn=ctx.stop_fn,
        )

    if res["cancelled"]:
        return TaskOutcome(
            status="cancelled",
            result={"elapsed_s": res["elapsed_s"], "max_rss_kb": res["max_rss_kb"]},
            error="disp_verify cancelled",
        )

    checked_decls = sum(1 for ln in res["stderr"].splitlines() if ln.startswith("verify_ns "))
    test_passes = sum(1 for ln in (res["stdout"] + "\n" + res["stderr"]).splitlines() if ln.startswith("PASS "))
    ok = (res["returncode"] != 0) if expect_fail else (res["returncode"] == 0)
    ok = ok and not res["timed_out"]

    receipt = {
        "runner": "disp_verify",
        "task_id": task_id,
        "worker_id": ctx.worker_id,
        "host": ctx.host,
        "arch": ctx.arch,
        "binary_sha": payload.get("binary_sha") or sha256_file(disp_bin),
        "mode": mode,
        "target": target_label,
        "cold": cold,
        "ok": ok,
        "returncode": res["returncode"],
        "timed_out": res["timed_out"],
        "cancelled": res["cancelled"],
        "elapsed_s": res["elapsed_s"],
        "max_rss_kb": res["max_rss_kb"],
        "checked_decls": checked_decls,
        "test_passes": test_passes,
        "stdout_tail": _tail(res["stdout"]),
        "stderr_tail": _tail(res["stderr"]),
        "ts": utc_now(),
    }
    receipt_sha = ctx.upload_json_artifact(
        receipt,
        kind="receipt",
        task_id=task_id,
        verified_by="disp_verify",
        meta={"mode": mode, "target": target_label, "ok": ok, "returncode": res["returncode"]},
    )

    ctx.maybe_post_blackboard(
        payload,
        kind="finding" if ok else "alert",
        default_track="",
        summary=f"disp_verify {mode} {target_label}: {'ok' if ok else 'failed'} ({res['elapsed_s']}s, rss={res['max_rss_kb']}KiB)",
        artifact_sha=receipt_sha,
        default_tags=["disp_verify", ctx.arch],
        meta={"task_id": task_id, "returncode": res["returncode"], "checked_decls": checked_decls},
    )

    summary = {
        "receipt_sha": receipt_sha,
        "ok": ok,
        "returncode": res["returncode"],
        "elapsed_s": res["elapsed_s"],
        "max_rss_kb": res["max_rss_kb"],
        "checked_decls": checked_decls,
        "test_passes": test_passes,
    }
    if ok:
        return TaskOutcome(status="done", result=summary, output_artifacts=[receipt_sha])
    err_reason = "timeout" if res["timed_out"] else ("cancelled" if res["cancelled"] else f"exit code {res['returncode']}")
    return TaskOutcome(status="failed", result=summary, output_artifacts=[receipt_sha], error=f"disp_verify failed: {err_reason}")


def _bounded_int(payload: dict[str, Any], key: str, lo: int, hi: int) -> int | None:
    if key not in payload or payload[key] is None:
        return None
    val = payload[key]
    if isinstance(val, bool) or not isinstance(val, int) or not (lo <= val <= hi):
        raise ValueError(f"wire_discover: {key} must be an integer in {lo}..{hi}")
    return val


def _runner_wire_discover(task: dict[str, Any], ctx: TaskContext) -> TaskOutcome:
    """Run pinned/synced `disp-wire wire-discover` and upload discovered verified rules JSON to CAS."""
    task_id = str(task["task_id"])
    payload = task.get("payload") or {}
    if "bin" in payload or "command" in payload or "shell" in payload:
        raise ValueError("wire_discover rejects arbitrary executable/shell overrides in payload")

    wire_bin = _resolve_pinned_binary(payload, ctx.wire_bin, ctx, "wire_discover")
    default_threads = 1 if ctx.pin_core is not None else min(4, max(1, os.cpu_count() or 1))
    threads = _bounded_int(payload, "threads", 1, 64) or default_threads
    timeout_s = max(1.0, min(float(payload.get("timeout_s", 600)), 3600.0))

    cmd = [str(wire_bin), "wire-discover", f"--threads={threads}"]
    int_flags = (
        ("max_k", "--max-k", 3, 129),
        ("unary_size", "--unary-size", 1, 11),
        ("binary_size", "--binary-size", 1, 10),
        ("rule_size", "--rule-size", 2, 7),
        ("candidate_cap", "--candidate-cap", 1, 10_000_000_000),
        ("bucket_cap", "--bucket-cap", 1, 100_000_000),
    )
    for key, flag, lo, hi in int_flags:
        val = _bounded_int(payload, key, lo, hi)
        if val is not None:
            cmd.append(f"{flag}={val}")
    if payload.get("include_certs", True):
        cmd.append("--include-certs")

    with tempfile.TemporaryDirectory(prefix="rsi-wire-", dir=ctx.cache.work_dir) as td:
        res = run_verified_subprocess(
            cmd,
            cwd=Path(td),
            env=_clean_subproc_env(),
            timeout_s=timeout_s,
            pin_core=ctx.pin_core,
            stop_event=ctx.stop_event,
            stop_fn=ctx.stop_fn,
        )

    if res["cancelled"]:
        return TaskOutcome(
            status="cancelled",
            result={"elapsed_s": res["elapsed_s"], "max_rss_kb": res["max_rss_kb"]},
            error="wire_discover cancelled",
        )

    if res["timed_out"] or res["returncode"] != 0:
        err = "timeout" if res["timed_out"] else f"exit code {res['returncode']}"
        return TaskOutcome(
            status="failed",
            result={"returncode": res["returncode"], "elapsed_s": res["elapsed_s"], "stderr_tail": _tail(res["stderr"])},
            error=f"wire_discover failed: {err}",
        )

    try:
        discovered = json.loads(res["stdout"])
    except json.JSONDecodeError as exc:
        return TaskOutcome(
            status="failed",
            result={"elapsed_s": res["elapsed_s"], "stdout_tail": _tail(res["stdout"])},
            error=f"wire_discover produced invalid JSON: {exc}",
        )

    rules_bytes = res["stdout"].encode("utf-8")
    summary_meta: dict[str, Any] = {
        "threads": threads,
        "elapsed_s": res["elapsed_s"],
        "max_rss_kb": res["max_rss_kb"],
    }
    if isinstance(discovered, dict):
        for k in ("rules_discovered", "rules_certifiable", "solved", "total_targets"):
            if k in discovered:
                summary_meta[k] = discovered[k]
        for sub in ("unary", "binary"):
            if isinstance(discovered.get(sub), dict):
                summary_meta[f"{sub}_rules"] = discovered[sub].get("rules_discovered")
                summary_meta[f"{sub}_solved"] = discovered[sub].get("solved")

    stored = ctx.client.upload_artifact(
        rules_bytes,
        kind="wire_rule",
        producer=ctx.worker_id,
        task_id=task_id,
        verified_by="wire_discover",
        meta=summary_meta,
    )
    rule_sha = str(stored["sha256"])

    ctx.maybe_post_blackboard(
        payload,
        kind="finding",
        default_track="wire",
        summary=f"wire_discover published verified rule bundle ({len(rules_bytes)}B in {res['elapsed_s']}s)",
        artifact_sha=rule_sha,
        default_tags=["wire_rule", ctx.arch],
        meta=summary_meta,
    )

    return TaskOutcome(
        status="done",
        result={"wire_rule_sha": rule_sha, **summary_meta},
        output_artifacts=[rule_sha],
    )


register_runner("noop_echo", _runner_noop_echo)
register_runner("disp_verify", _runner_disp_verify)
register_runner("wire_discover", _runner_wire_discover)


class Worker:
    """Single-slot zero-token worker loop with background lease heartbeats."""

    def __init__(
        self,
        *,
        hub_url: str,
        cache_dir: str | Path,
        worker_id: str | None = None,
        host: str | None = None,
        arch: str | None = None,
        cores: int = 1,
        gpu: bool = False,
        capabilities: list[str] | None = None,
        token: str | None = None,
        disp_bin: str | Path | None = None,
        wire_bin: str | Path | None = None,
        repo_dir: str | Path | None = None,
        pin_core: int | None = None,
        allow_synced_bins: bool = True,
        poll_interval_s: float = 2.0,
        http_timeout_s: float = 30.0,
        repo_root: Path = ROOT,
    ) -> None:
        self.host = host or socket.gethostname()
        self.arch = arch or detect_arch()
        self.worker_id = sanitize_worker_id(worker_id or f"{self.host}-{self.arch}-{os.getpid()}")
        self.cores = max(1, int(cores))
        self.gpu = bool(gpu)
        self.disp_bin = Path(disp_bin).expanduser().resolve() if disp_bin else None
        self.wire_bin = Path(wire_bin).expanduser().resolve() if wire_bin else None
        self.repo_dir = Path(repo_dir).expanduser().resolve() if repo_dir else repo_root
        if pin_core is not None and pin_core < 0:
            raise ValueError(f"pin_core must be non-negative (got {pin_core})")
        self.pin_core = pin_core
        self.allow_synced_bins = bool(allow_synced_bins)
        self.poll_interval_s = max(0.05, float(poll_interval_s))
        self._stop_requested = False
        self.stop_event = threading.Event()
        self._active_task_stop: threading.Event | None = None
        self._state_lock = threading.Lock()

        if capabilities is not None:
            cleaned_caps = [c.strip() for c in capabilities if isinstance(c, str) and c.strip()]
            unknown = sorted({c for c in cleaned_caps if c not in TASK_RUNNERS})
            if unknown:
                raise ValueError(f"unknown capabilities {unknown!r}; expected subset of {sorted(TASK_RUNNERS)}")
            self.capabilities = cleaned_caps
        else:
            caps = ["noop_echo"]
            if self.disp_bin is not None or self.allow_synced_bins:
                caps.append("disp_verify")
            if self.wire_bin is not None or self.allow_synced_bins:
                caps.append("wire_discover")
            self.capabilities = caps

        self.client = HubClient(hub_url, token=token, timeout_s=http_timeout_s)
        self.cache = LocalCASCache(cache_dir, repo_root=repo_root)

    def worker_info(self) -> dict[str, Any]:
        return {
            "worker_id": self.worker_id,
            "host": self.host,
            "arch": self.arch,
            "cores": self.cores,
            "gpu": self.gpu,
            "capabilities": list(self.capabilities),
        }

    def signal_stop(self) -> None:
        """Async-signal-safe stop trigger (lock-free, safe to invoke from a signal handler)."""
        self._stop_requested = True

    def should_stop(self) -> bool:
        return self._stop_requested or self.stop_event.is_set()

    def request_stop(self) -> None:
        self._stop_requested = True
        self.stop_event.set()
        with self._state_lock:
            if self._active_task_stop is not None:
                self._active_task_stop.set()

    def apply_core_affinity(self) -> None:
        if self.pin_core is None:
            return
        if hasattr(os, "sched_setaffinity"):
            try:
                os.sched_setaffinity(0, {int(self.pin_core)})
            except OSError:
                pass

    def run_once(self) -> dict[str, Any] | None:
        """Lease and execute at most one task; returns completed task dict or None if idle."""
        task = self.client.lease_task(self.worker_info())
        if task is None:
            return None

        task_id = str(task["task_id"])
        kind = str(task.get("kind") or "")
        lease_s = float(task.get("lease_s", 300))
        hb_interval = max(0.2, min(lease_s / 3.0, 30.0))

        task_stop = threading.Event()
        if self.should_stop():
            task_stop.set()
        with self._state_lock:
            self._active_task_stop = task_stop
        hb_done = threading.Event()
        lease_lost = threading.Event()

        def _heartbeat_loop() -> None:
            while not hb_done.wait(hb_interval):
                if self.should_stop():
                    task_stop.set()
                    return
                try:
                    self.client.heartbeat(self.worker_id, task_id)
                except HTTPError as err:
                    code = err.code
                    err.close()
                    if code == 409:
                        lease_lost.set()
                        task_stop.set()
                        return
                except (URLError, OSError):
                    continue

        hb_thread = threading.Thread(target=_heartbeat_loop, daemon=True)
        hb_thread.start()

        t0 = time.monotonic()
        try:
            runner = TASK_RUNNERS.get(kind)
            if runner is None:
                outcome = TaskOutcome(status="failed", error=f"disallowed or unknown task kind: {kind!r}")
            else:
                ctx = TaskContext(
                    worker_id=self.worker_id,
                    host=self.host,
                    arch=self.arch,
                    client=self.client,
                    cache=self.cache,
                    disp_bin=self.disp_bin,
                    wire_bin=self.wire_bin,
                    repo_dir=self.repo_dir,
                    pin_core=self.pin_core,
                    allow_synced_bins=self.allow_synced_bins,
                    stop_event=task_stop,
                    stop_fn=lambda: task_stop.is_set() or self.should_stop(),
                )
                try:
                    outcome = runner(task, ctx)
                except Exception as exc:
                    outcome = TaskOutcome(status="failed", error=f"{type(exc).__name__}: {exc}")
        finally:
            hb_done.set()
            hb_thread.join(timeout=2.0)
            with self._state_lock:
                self._active_task_stop = None

        elapsed_s = round(time.monotonic() - t0, 4)
        if lease_lost.is_set():
            return {"task_id": task_id, "status": "lease_lost", "elapsed_s": elapsed_s}
        if outcome.status == "cancelled" or (self.should_stop() and outcome.status != "done"):
            return {"task_id": task_id, "status": "cancelled", "elapsed_s": elapsed_s}

        return self.client.complete_task(
            self.worker_id,
            task_id,
            status=outcome.status,
            result=outcome.result,
            output_artifacts=outcome.output_artifacts,
            elapsed_s=elapsed_s,
            error=outcome.error,
        )

    def _sleep_interruptible(self, seconds: float) -> None:
        deadline = time.monotonic() + seconds
        while not self.should_stop():
            rem = deadline - time.monotonic()
            if rem <= 0:
                return
            self.stop_event.wait(min(rem, 0.2))

    def run_loop(self, *, once: bool = False, max_tasks: int | None = None) -> int:
        self.apply_core_affinity()
        done = 0
        while not self.should_stop():
            try:
                res = self.run_once()
            except (URLError, HTTPError, OSError) as exc:
                if once:
                    print(f"rsi-worker[{self.worker_id}] error: {exc}", file=sys.stderr, flush=True)
                    return 1
                self._sleep_interruptible(self.poll_interval_s)
                continue

            if res is None:
                if once:
                    return 0
                self._sleep_interruptible(self.poll_interval_s)
                continue

            done += 1
            if once or (max_tasks is not None and done >= max_tasks):
                return 0
        return 0


def _run_supervisor(args: argparse.Namespace) -> int:
    """Spawn `args.slots` child worker processes and forward shutdown signals cleanly."""
    base_id = sanitize_worker_id(args.worker_id or f"{args.host or socket.gethostname()}-{args.arch or detect_arch()}")
    children: list[subprocess.Popen[bytes]] = []
    stop_sig = [0]

    def _on_signal(signum: int, _frame: Any) -> None:
        stop_sig[0] = signum
        for p in list(children):
            if p.poll() is None:
                try:
                    p.send_signal(signum)
                except OSError:
                    pass

    signal.signal(signal.SIGTERM, _on_signal)
    signal.signal(signal.SIGINT, _on_signal)

    script_path = str(Path(__file__).resolve())
    for i in range(args.slots):
        if stop_sig[0]:
            break
        cmd = [
            sys.executable,
            "-B",
            script_path,
            "--hub-url",
            args.hub_url,
            "--cache-dir",
            str(args.cache_dir),
            "--worker-id",
            f"{base_id}-s{i + 1}",
            "--slots",
            "1",
            "--cores",
            "1",
            "--poll-interval",
            str(args.poll_interval),
            "--http-timeout",
            str(args.http_timeout),
        ]
        if args.host:
            cmd += ["--host", args.host]
        if args.arch:
            cmd += ["--arch", args.arch]
        if args.gpu:
            cmd.append("--gpu")
        if args.capabilities is not None:
            cmd += ["--capabilities", args.capabilities]
        if args.token_file:
            cmd += ["--token-file", str(args.token_file)]
        if args.disp_bin:
            cmd += ["--disp-bin", str(args.disp_bin)]
        if args.wire_bin:
            cmd += ["--wire-bin", str(args.wire_bin)]
        if args.repo_dir:
            cmd += ["--repo-dir", str(args.repo_dir)]
        if args.no_synced_bins:
            cmd.append("--no-synced-bins")
        if args.once:
            cmd.append("--once")
        if args.max_tasks is not None:
            cmd += ["--max-tasks", str(args.max_tasks)]
        if args.pin_cores:
            cmd += ["--pin-core", str(args.core_offset + i)]

        proc = subprocess.Popen(cmd)
        children.append(proc)
        if stop_sig[0] and proc.poll() is None:
            try:
                proc.send_signal(stop_sig[0])
            except OSError:
                pass

    exit_code = 0
    for p in children:
        rc = p.wait()
        if rc != 0 and not stop_sig[0]:
            exit_code = rc
    return exit_code


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--hub-url", required=True, help="Hub base URL (e.g. http://127.0.0.1:5190)")
    ap.add_argument("--cache-dir", type=Path, required=True, help="External local CAS mirror directory")
    ap.add_argument("--worker-id", default=None)
    ap.add_argument("--host", default=None)
    ap.add_argument("--arch", choices=("aarch64", "x86_64", "any"), default=None)
    ap.add_argument("--cores", type=int, default=1)
    ap.add_argument("--gpu", action="store_true")
    ap.add_argument("--capabilities", default=None, help="Comma-separated allowlisted task kinds")
    ap.add_argument("--token-file", type=Path, default=None, help="External file containing bearer token")
    ap.add_argument("--disp-bin", type=Path, default=None, help="Pinned local disp binary path")
    ap.add_argument("--wire-bin", type=Path, default=None, help="Pinned local disp-wire binary path")
    ap.add_argument("--repo-dir", type=Path, default=ROOT, help="Disp repo checkout path for relative .disp targets")
    ap.add_argument("--no-synced-bins", action="store_true", help="Disable binary auto-sync from hub CAS")
    ap.add_argument("--pin-core", type=int, default=None, help="Pin this worker slot to CPU core N")
    ap.add_argument("--slots", type=int, default=1, help="Number of worker slots to supervise")
    ap.add_argument("--pin-cores", action="store_true", help="With --slots > 1, pin slot i to core-offset + i")
    ap.add_argument("--core-offset", type=int, default=0, help="Starting CPU core for --slots + --pin-cores")
    ap.add_argument("--once", action="store_true", help="Process at most 1 task or exit when idle")
    ap.add_argument("--max-tasks", type=int, default=None, help="Stop after completing N tasks")
    ap.add_argument("--poll-interval", type=float, default=2.0)
    ap.add_argument("--http-timeout", type=float, default=30.0)
    args = ap.parse_args(argv)

    if args.slots < 1:
        raise SystemExit("--slots must be >= 1")
    if args.pin_core is not None and args.pin_core < 0:
        raise SystemExit("--pin-core must be >= 0")
    if args.core_offset < 0:
        raise SystemExit("--core-offset must be >= 0")
    ensure_safe_state_dir(args.cache_dir, "cache_dir")

    if args.slots > 1:
        return _run_supervisor(args)

    token = load_hub_token(token_file=args.token_file)
    caps = [c.strip() for c in args.capabilities.split(",") if c.strip()] if args.capabilities is not None else None

    worker = Worker(
        hub_url=args.hub_url,
        cache_dir=args.cache_dir,
        worker_id=args.worker_id,
        host=args.host,
        arch=args.arch,
        cores=args.cores,
        gpu=args.gpu,
        capabilities=caps,
        token=token,
        disp_bin=args.disp_bin,
        wire_bin=args.wire_bin,
        repo_dir=args.repo_dir,
        pin_core=args.pin_core,
        allow_synced_bins=not args.no_synced_bins,
        poll_interval_s=args.poll_interval,
        http_timeout_s=args.http_timeout,
    )

    def _handle_stop(_signum: int, _frame: Any) -> None:
        worker.signal_stop()

    signal.signal(signal.SIGTERM, _handle_stop)
    signal.signal(signal.SIGINT, _handle_stop)

    return worker.run_loop(once=args.once, max_tasks=args.max_tasks)


if __name__ == "__main__":
    raise SystemExit(main())
