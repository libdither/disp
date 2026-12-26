#!/usr/bin/env python
"""Append-only locked JSONL Shared Agent Blackboard for Cross-Machine RSI.

Stores records in `<state_dir>/blackboard.jsonl` (strictly external to the
repository checkout and never inside `~/.t3/userdata`), provides an active-view
reducer (`reduce_blackboard`), and exposes a zero-dependency CLI (`post`,
`list`, `claim`, `release`, `prune`).
"""

from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import json
import math
import os
from pathlib import Path
import re
import shutil
import sys
import tempfile
from typing import Any
import uuid

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

from rsi.common import (
    append_jsonl,
    ensure_external_path,
    load_config,
    parse_utc,
    permanent_lock,
    read_jsonl,
    state_paths,
)

VALID_KINDS = frozenset({"finding", "claim", "release", "tool", "alert"})
MAX_RECORD_BYTES = 16 * 1024
MAX_TTL_S = 30.0 * 86400.0
SHA256_RE = re.compile(r"\A[0-9a-f]{64}\Z")
DEFAULT_CLAIM_TTL_S = 1800
HASH_CHUNK_BYTES = 64 * 1024


def sha256_file(path: Path, *, chunk_bytes: int = HASH_CHUNK_BYTES) -> str:
    """Compute SHA-256 hex digest of a file using bounded streaming reads."""
    h = hashlib.sha256()
    with path.open("rb") as f:
        while True:
            chunk = f.read(chunk_bytes)
            if not chunk:
                break
            h.update(chunk)
    return h.hexdigest()


def atomic_write_bytes(target: Path, data: bytes, *, mode: int = 0o644) -> None:
    """Atomically write bytes to `target` via sibling temp file, fsync, and os.replace."""
    target.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp_name = tempfile.mkstemp(prefix=f".{target.name}.", dir=target.parent)
    try:
        with os.fdopen(fd, "wb") as f:
            f.write(data)
            f.flush()
            os.fsync(f.fileno())
        os.chmod(tmp_name, mode)
        os.replace(tmp_name, target)
    except Exception:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise


class PayloadTooLargeError(ValueError):
    """Raised when a serialized blackboard record exceeds MAX_RECORD_BYTES."""


def ensure_safe_state_dir(path: str | Path, label: str = "state_dir", *, repo_root: Path = ROOT) -> Path:
    """Validate that `path` is an absolute path outside the repo and outside `~/.t3/userdata`."""
    resolved = ensure_external_path(Path(path).expanduser(), label, repo_root=repo_root)
    t3_userdata = (Path.home() / ".t3" / "userdata").resolve()
    if resolved == t3_userdata or t3_userdata in resolved.parents:
        raise ValueError(f"{label} must not live inside T3 userdata: {resolved}")
    return resolved


def blackboard_paths(state_dir: str | Path, *, repo_root: Path = ROOT) -> dict[str, Path]:
    base = ensure_safe_state_dir(state_dir, "state_dir", repo_root=repo_root)
    paths = state_paths(base)
    return {
        "base": base,
        "log": base / "blackboard.jsonl",
        "lock": paths["locks"] / "blackboard.lock",
        "archives": paths["archives"],
    }


def _parse_utc_strict(value: str | dt.datetime, label: str) -> dt.datetime:
    if isinstance(value, dt.datetime):
        if value.tzinfo is None:
            raise ValueError(f"{label} datetime must be timezone-aware UTC")
        return value.astimezone(dt.timezone.utc)
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{label} must be an ISO-8601 UTC timestamp")
    text = value.strip()
    if text.endswith(("Z", "z")):
        text = text[:-1] + "+00:00"
    try:
        parsed = dt.datetime.fromisoformat(text)
    except ValueError as exc:
        raise ValueError(f"invalid ISO-8601 UTC timestamp for {label}: {value!r}") from exc
    if parsed.tzinfo is None:
        raise ValueError(f"{label} timestamp must include timezone offset or 'Z': {value!r}")
    return parsed.astimezone(dt.timezone.utc)


def format_utc(ts: dt.datetime, *, precise: bool = True) -> str:
    """Format a datetime as fixed-width canonical UTC ISO-8601 (`YYYY-MM-DDTHH:MM:SS.ffffffZ`)."""
    del precise  # Fixed-width microseconds preserve exact chronological order under lexical sort.
    utc_dt = ts.astimezone(dt.timezone.utc)
    return utc_dt.strftime("%Y-%m-%dT%H:%M:%S.%fZ")


def _clean_tags(tags: Any) -> list[str]:
    if tags is None:
        return []
    if not isinstance(tags, (list, tuple)):
        raise ValueError("tags must be a list of strings")
    out: list[str] = []
    seen: set[str] = set()
    for raw in tags:
        if not isinstance(raw, str):
            raise ValueError("each tag must be a string")
        t = raw.strip()
        if t and t not in seen:
            seen.add(t)
            out.append(t)
    return out


def validate_record(record: dict[str, Any]) -> dict[str, Any]:
    """Validate and normalize a blackboard record, rejecting payloads > 16 KiB."""
    if not isinstance(record, dict):
        raise ValueError("record must be a JSON object")

    kind = str(record.get("kind") or "").strip()
    if kind not in VALID_KINDS:
        raise ValueError(f"invalid kind {kind!r}; expected one of {sorted(VALID_KINDS)}")

    author = str(record.get("author") or "").strip()
    if not author:
        raise ValueError("author is required")

    topic = str(record.get("topic") or "").strip()
    if not topic:
        raise ValueError("topic is required")

    track = str(record.get("track") or "").strip()
    summary = str(record.get("summary") or "")

    rec_id = str(record.get("id") or "").strip() or f"bb-{uuid.uuid4().hex[:12]}"
    raw_ts = record.get("ts")
    if raw_ts is None or raw_ts == "":
        ts_str = format_utc(dt.datetime.now(dt.timezone.utc))
    else:
        ts_dt = _parse_utc_strict(raw_ts, "ts")
        ts_str = format_utc(ts_dt)

    artifact_sha = record.get("artifact_sha")
    if artifact_sha is None or artifact_sha == "":
        artifact_sha_norm: str | None = None
    else:
        if not isinstance(artifact_sha, str) or not SHA256_RE.match(artifact_sha):
            raise ValueError(f"artifact_sha must be 64 lowercase hex chars: {artifact_sha!r}")
        artifact_sha_norm = artifact_sha

    expires_at = record.get("expires_at")
    if expires_at is None or expires_at == "":
        expires_at_norm: str | None = None
    else:
        exp_dt = _parse_utc_strict(expires_at, "expires_at")
        expires_at_norm = format_utc(exp_dt)

    tags = _clean_tags(record.get("tags"))

    meta = record.get("meta")
    if meta is None:
        meta_norm: dict[str, Any] = {}
    elif isinstance(meta, dict):
        meta_norm = dict(meta)
    else:
        raise ValueError("meta must be a JSON object")

    normalized: dict[str, Any] = {
        "id": rec_id,
        "ts": ts_str,
        "kind": kind,
        "author": author,
        "track": track,
        "topic": topic,
        "summary": summary,
        "artifact_sha": artifact_sha_norm,
        "expires_at": expires_at_norm,
        "tags": tags,
        "meta": meta_norm,
    }

    encoded = json.dumps(normalized, sort_keys=False).encode("utf-8")
    if len(encoded) > MAX_RECORD_BYTES:
        raise PayloadTooLargeError(
            f"blackboard record exceeds {MAX_RECORD_BYTES} bytes ({len(encoded)} bytes)"
        )
    return normalized


def build_record(
    *,
    kind: str,
    author: str,
    topic: str,
    summary: str = "",
    track: str = "",
    artifact_sha: str | None = None,
    expires_at: str | dt.datetime | None = None,
    ttl_s: float | None = None,
    tags: list[str] | None = None,
    meta: dict[str, Any] | None = None,
    record_id: str | None = None,
    ts: str | dt.datetime | None = None,
) -> dict[str, Any]:
    if expires_at is not None and ttl_s is not None:
        raise ValueError("specify at most one of expires_at and ttl_s")

    now_dt = _parse_utc_strict(ts, "ts") if ts is not None else dt.datetime.now(dt.timezone.utc)
    ts_str = format_utc(now_dt)

    exp_val: str | None = None
    if ttl_s is not None:
        if isinstance(ttl_s, bool) or not isinstance(ttl_s, (int, float)):
            raise ValueError("ttl_s must be a finite positive number")
        ttl_f = float(ttl_s)
        if not math.isfinite(ttl_f) or ttl_f <= 0 or ttl_f > MAX_TTL_S:
            raise ValueError(f"ttl_s must be finite and in (0, {int(MAX_TTL_S)}]")
        exp_dt = now_dt + dt.timedelta(seconds=ttl_f)
        exp_val = format_utc(exp_dt)
    elif expires_at is not None:
        exp_dt = _parse_utc_strict(expires_at, "expires_at")
        exp_val = format_utc(exp_dt)

    return validate_record({
        "id": record_id,
        "ts": ts_str,
        "kind": kind,
        "author": author,
        "track": track,
        "topic": topic,
        "summary": summary,
        "artifact_sha": artifact_sha,
        "expires_at": exp_val,
        "tags": tags or [],
        "meta": meta or {},
    })


def post_record(
    state_dir: str | Path,
    *,
    kind: str,
    author: str,
    topic: str,
    summary: str = "",
    track: str = "",
    artifact_sha: str | None = None,
    expires_at: str | dt.datetime | None = None,
    ttl_s: float | None = None,
    tags: list[str] | None = None,
    meta: dict[str, Any] | None = None,
    record_id: str | None = None,
    ts: str | dt.datetime | None = None,
    repo_root: Path = ROOT,
) -> dict[str, Any]:
    paths = blackboard_paths(state_dir, repo_root=repo_root)
    rec = build_record(
        kind=kind,
        author=author,
        topic=topic,
        summary=summary,
        track=track,
        artifact_sha=artifact_sha,
        expires_at=expires_at,
        ttl_s=ttl_s,
        tags=tags,
        meta=meta,
        record_id=record_id,
        ts=ts,
    )
    append_jsonl(paths["log"], [rec], paths["lock"])
    return rec


def claim_topic(
    state_dir: str | Path,
    *,
    author: str,
    topic: str,
    summary: str = "",
    track: str = "",
    ttl_s: float | None = DEFAULT_CLAIM_TTL_S,
    expires_at: str | dt.datetime | None = None,
    artifact_sha: str | None = None,
    tags: list[str] | None = None,
    meta: dict[str, Any] | None = None,
    repo_root: Path = ROOT,
) -> dict[str, Any]:
    effective_ttl = None if expires_at is not None else ttl_s
    return post_record(
        state_dir,
        kind="claim",
        author=author,
        topic=topic,
        summary=summary,
        track=track,
        artifact_sha=artifact_sha,
        expires_at=expires_at,
        ttl_s=effective_ttl,
        tags=tags,
        meta=meta,
        repo_root=repo_root,
    )


def release_claim(
    state_dir: str | Path,
    *,
    author: str,
    topic: str,
    summary: str = "",
    track: str = "",
    claim_id: str | None = None,
    force: bool = False,
    tags: list[str] | None = None,
    meta: dict[str, Any] | None = None,
    repo_root: Path = ROOT,
) -> dict[str, Any]:
    merged_meta = dict(meta or {})
    if claim_id:
        merged_meta["claim_id"] = claim_id
    if force:
        merged_meta["force"] = True
    return post_record(
        state_dir,
        kind="release",
        author=author,
        topic=topic,
        summary=summary,
        track=track,
        tags=tags,
        meta=merged_meta,
        repo_root=repo_root,
    )


def reduce_blackboard(
    records: list[dict[str, Any]],
    *,
    now: str | dt.datetime | None = None,
    topic: str | None = None,
    tag: str | None = None,
    track: str | None = None,
    since: str | dt.datetime | None = None,
    kind: str | None = None,
    limit: int | None = None,
) -> dict[str, Any]:
    """Reduce append-only blackboard records into active claims and filtered recent views."""
    now_dt = _parse_utc_strict(now, "now") if now is not None else dt.datetime.now(dt.timezone.utc)
    since_dt = _parse_utc_strict(since, "since") if since is not None else None
    if kind is not None and kind not in VALID_KINDS:
        raise ValueError(f"invalid kind filter: {kind!r}")
    if limit is not None and limit < 0:
        raise ValueError("limit must be non-negative")

    valid_records: list[dict[str, Any]] = []
    claims: dict[tuple[str, str], dict[str, Any]] = {}
    claim_by_id: dict[str, tuple[str, str]] = {}

    for raw in records:
        if not isinstance(raw, dict):
            continue
        try:
            rec = validate_record(raw)
        except ValueError:
            continue
        valid_records.append(rec)

        rkind = rec["kind"]
        if rkind == "claim":
            key = (rec["topic"], rec["author"])
            prev = claims.get(key)
            if prev is not None:
                claim_by_id.pop(prev["id"], None)
            claims[key] = rec
            claim_by_id[rec["id"]] = key
        elif rkind == "release":
            meta = rec.get("meta") or {}
            cid = meta.get("claim_id")
            force = bool(meta.get("force"))
            if force:
                for k in [k for k in claims if k[0] == rec["topic"]]:
                    removed = claims.pop(k)
                    claim_by_id.pop(removed["id"], None)
            elif isinstance(cid, str) and cid:
                target_key = claim_by_id.get(cid)
                if target_key is not None:
                    active = claims.get(target_key)
                    if active is not None and active["id"] == cid and target_key[1] == rec["author"]:
                        claims.pop(target_key, None)
                        claim_by_id.pop(cid, None)
            else:
                own_key = (rec["topic"], rec["author"])
                if own_key in claims:
                    removed = claims.pop(own_key)
                    claim_by_id.pop(removed["id"], None)

    def _matches_meta(rec: dict[str, Any]) -> bool:
        if topic is not None and rec["topic"] != topic:
            return False
        if track is not None and rec["track"] != track:
            return False
        if tag is not None and tag not in rec["tags"]:
            return False
        return True

    def _matches_since(rec: dict[str, Any]) -> bool:
        if since_dt is None:
            return True
        rec_dt = parse_utc(rec["ts"])
        return rec_dt is not None and rec_dt.astimezone(dt.timezone.utc) >= since_dt

    active_claims: list[dict[str, Any]] = []
    for rec in claims.values():
        exp = rec.get("expires_at")
        if exp is not None:
            exp_dt = parse_utc(exp)
            if exp_dt is not None and exp_dt.astimezone(dt.timezone.utc) <= now_dt:
                continue
        if _matches_meta(rec):
            active_claims.append(rec)
    active_claims.sort(key=lambda r: (r["ts"], r["id"]), reverse=True)

    findings: list[dict[str, Any]] = []
    tools: list[dict[str, Any]] = []
    alerts: list[dict[str, Any]] = []
    entries: list[dict[str, Any]] = []

    for rec in reversed(valid_records):
        if not _matches_meta(rec) or not _matches_since(rec):
            continue
        rkind = rec["kind"]
        if kind is not None:
            if rkind == kind:
                entries.append(rec)
        elif rkind in ("finding", "tool", "alert"):
            entries.append(rec)

        if rkind == "finding":
            findings.append(rec)
        elif rkind == "tool":
            tools.append(rec)
        elif rkind == "alert":
            alerts.append(rec)

    if limit is not None:
        active_claims = active_claims[:limit]
        findings = findings[:limit]
        tools = tools[:limit]
        alerts = alerts[:limit]
        entries = entries[:limit]

    return {
        "now": format_utc(now_dt),
        "active_claims": active_claims,
        "findings": findings,
        "tools": tools,
        "alerts": alerts,
        "entries": entries,
        "total_records": len(valid_records),
    }


def read_blackboard_view(
    state_dir: str | Path,
    *,
    now: str | dt.datetime | None = None,
    topic: str | None = None,
    tag: str | None = None,
    track: str | None = None,
    since: str | dt.datetime | None = None,
    kind: str | None = None,
    limit: int | None = None,
    repo_root: Path = ROOT,
) -> dict[str, Any]:
    paths = blackboard_paths(state_dir, repo_root=repo_root)
    records = read_jsonl(paths["log"])
    return reduce_blackboard(
        records,
        now=now,
        topic=topic,
        tag=tag,
        track=track,
        since=since,
        kind=kind,
        limit=limit,
    )


def prune_blackboard(
    state_dir: str | Path,
    *,
    now: str | dt.datetime | None = None,
    keep_days: float = 14.0,
    max_entries: int = 5000,
    rotate_bytes: int = 16 << 20,
    repo_root: Path = ROOT,
) -> dict[str, Any]:
    """Compact `blackboard.jsonl` to active claims plus recent non-claim records."""
    paths = blackboard_paths(state_dir, repo_root=repo_root)
    now_dt = _parse_utc_strict(now, "now") if now is not None else dt.datetime.now(dt.timezone.utc)
    cutoff = now_dt - dt.timedelta(days=float(keep_days))

    rotated: Path | None = None
    with permanent_lock(paths["lock"], blocking=True):
        if paths["log"].is_file():
            try:
                if paths["log"].stat().st_size >= rotate_bytes:
                    paths["archives"].mkdir(parents=True, exist_ok=True)
                    stamp = now_dt.strftime("%Y%m%d-%H%M%S")
                    rotated = paths["archives"] / f"blackboard-{stamp}.jsonl"
                    shutil.copy2(paths["log"], rotated)
            except OSError:
                rotated = None
        records = read_jsonl(paths["log"])
        before = len(records)
        view = reduce_blackboard(records, now=now_dt)
        active_claims = list(reversed(view["active_claims"]))
        recent_non_claims: list[dict[str, Any]] = []
        for rec in reversed(view["entries"]):
            rec_dt = parse_utc(rec["ts"])
            if rec_dt is None or rec_dt.astimezone(dt.timezone.utc) >= cutoff:
                recent_non_claims.append(rec)
        if max_entries >= 0:
            recent_non_claims = recent_non_claims[-max_entries:] if max_entries > 0 else []

        kept = sorted(recent_non_claims + active_claims, key=lambda r: (r["ts"], r["id"]))
        lines = "".join(json.dumps(r, sort_keys=False) + "\n" for r in kept)
        atomic_write_bytes(paths["log"], lines.encode("utf-8"), mode=0o644)

    return {
        "before": before,
        "after": len(kept),
        "removed": max(0, before - len(kept)),
        "active_claims": len(active_claims),
        "rotated_archive": str(rotated) if rotated else None,
    }


def _resolve_state_dir(args: argparse.Namespace) -> Path:
    if args.state_dir:
        return ensure_safe_state_dir(args.state_dir, "state_dir")
    cfg = load_config(args.config)
    return ensure_safe_state_dir(cfg["state_dir"], "state_dir")


def _parse_json_obj(raw: str | None) -> dict[str, Any]:
    if not raw:
        return {}
    obj = json.loads(raw)
    if not isinstance(obj, dict):
        raise ValueError("--meta must be a JSON object")
    return obj


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--state-dir", type=Path, help="External RSI state directory")
    ap.add_argument("--config", type=Path, help="External RSI config JSON (fallback: $RSI_CONFIG_FILE)")
    sub = ap.add_subparsers(dest="cmd", required=True)

    p_post = sub.add_parser("post", help="Append a blackboard record")
    p_post.add_argument("--kind", required=True, choices=sorted(VALID_KINDS))
    p_post.add_argument("--author", required=True)
    p_post.add_argument("--track", default="")
    p_post.add_argument("--topic", required=True)
    p_post.add_argument("--summary", default="")
    p_post.add_argument("--artifact-sha", default=None)
    p_post.add_argument("--expires-at", default=None)
    p_post.add_argument("--ttl-s", type=float, default=None)
    p_post.add_argument("--tag", action="append", default=[])
    p_post.add_argument("--meta", default=None, help="JSON object")

    p_claim = sub.add_parser("claim", help="Claim a topic with a TTL")
    p_claim.add_argument("--author", required=True)
    p_claim.add_argument("--track", default="")
    p_claim.add_argument("--topic", required=True)
    p_claim.add_argument("--summary", default="")
    p_claim.add_argument("--ttl-s", type=float, default=DEFAULT_CLAIM_TTL_S)
    p_claim.add_argument("--expires-at", default=None)
    p_claim.add_argument("--artifact-sha", default=None)
    p_claim.add_argument("--tag", action="append", default=[])
    p_claim.add_argument("--meta", default=None, help="JSON object")

    p_rel = sub.add_parser("release", help="Release an active claim")
    p_rel.add_argument("--author", required=True)
    p_rel.add_argument("--track", default="")
    p_rel.add_argument("--topic", required=True)
    p_rel.add_argument("--summary", default="")
    p_rel.add_argument("--claim-id", default=None)
    p_rel.add_argument("--force", action="store_true")
    p_rel.add_argument("--tag", action="append", default=[])
    p_rel.add_argument("--meta", default=None, help="JSON object")

    p_list = sub.add_parser("list", help="Read reduced active view")
    p_list.add_argument("--topic", default=None)
    p_list.add_argument("--tag", default=None)
    p_list.add_argument("--track", default=None)
    p_list.add_argument("--since", default=None)
    p_list.add_argument("--kind", choices=sorted(VALID_KINDS), default=None)
    p_list.add_argument("--limit", type=int, default=50)

    p_prune = sub.add_parser("prune", help="Prune expired/released claims and old entries")
    p_prune.add_argument("--keep-days", type=float, default=14.0)
    p_prune.add_argument("--max-entries", type=int, default=5000)

    args = ap.parse_args(argv)
    state_dir = _resolve_state_dir(args)

    if args.cmd == "post":
        rec = post_record(
            state_dir,
            kind=args.kind,
            author=args.author,
            track=args.track,
            topic=args.topic,
            summary=args.summary,
            artifact_sha=args.artifact_sha,
            expires_at=args.expires_at,
            ttl_s=args.ttl_s,
            tags=args.tag,
            meta=_parse_json_obj(args.meta),
        )
        print(json.dumps(rec, indent=2))
        return 0

    if args.cmd == "claim":
        rec = claim_topic(
            state_dir,
            author=args.author,
            track=args.track,
            topic=args.topic,
            summary=args.summary,
            ttl_s=args.ttl_s,
            expires_at=args.expires_at,
            artifact_sha=args.artifact_sha,
            tags=args.tag,
            meta=_parse_json_obj(args.meta),
        )
        print(json.dumps(rec, indent=2))
        return 0

    if args.cmd == "release":
        rec = release_claim(
            state_dir,
            author=args.author,
            track=args.track,
            topic=args.topic,
            summary=args.summary,
            claim_id=args.claim_id,
            force=args.force,
            tags=args.tag,
            meta=_parse_json_obj(args.meta),
        )
        print(json.dumps(rec, indent=2))
        return 0

    if args.cmd == "list":
        view = read_blackboard_view(
            state_dir,
            topic=args.topic,
            tag=args.tag,
            track=args.track,
            since=args.since,
            kind=args.kind,
            limit=args.limit,
        )
        print(json.dumps(view, indent=2))
        return 0

    if args.cmd == "prune":
        res = prune_blackboard(state_dir, keep_days=args.keep_days, max_entries=args.max_entries)
        print(json.dumps(res, indent=2))
        return 0

    return 2


if __name__ == "__main__":
    raise SystemExit(main())
