"""Read-only agent token-spend vs. tool-compute telemetry collector.

Parses agent transcript JSONL files configured via external RSI config (strictly read-only,
never writing to transcript directories, never exposing raw prompts or paths). Decomposes
each agent's wall time into:
  - LLM token-generation time (`PLANNER_RESPONSE.created_at` -> first tool call start)
  - Synchronous tool execution time (`GENERIC` `Created At` -> `Completed At`)
  - Background compute / lock-wait time (tool completion -> `SYSTEM_MESSAGE` / task wakeup)
alongside exact input, output, and cache-read token counters and 10-minute session buckets.
"""

from __future__ import annotations

from collections import defaultdict
import datetime as dt
import hashlib
import json
from pathlib import Path
import re
from typing import Any

from rsi.common import ensure_external_path, parse_utc, read_json, write_json_atomic

_ISO_TS = r"\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(?:\.\d+)?(?:Z|[+-]\d{2}:\d{2})"
RE_CREATED = re.compile(rf"Created At:\s*({_ISO_TS})")
RE_COMPLETED = re.compile(rf"Completed At:\s*({_ISO_TS})")
RE_BRANCH = re.compile(r"(?<![./\\A-Za-z0-9_-])(t3/[A-Za-z0-9._-]+|feat/[A-Za-z0-9._-]+|wave[0-9]+/[A-Za-z0-9._-]+)\b")
LOCK_HINTS = ("flock", "worker-heavy.lock", "build.lock", "bench.lock", "acceptance.lock")
CACHE_SCHEMA = 2


def _bucket_iso(ts: dt.datetime, bucket_s: int = 600) -> str:
    epoch = int(ts.timestamp())
    floored = epoch - (epoch % bucket_s)
    return dt.datetime.fromtimestamp(floored, tz=dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def _extract_first_prompt(full_path: Path | None, compact_steps: list[dict[str, Any]]) -> str:
    if full_path is not None and full_path.is_file():
        try:
            with full_path.open("r", encoding="utf-8", errors="replace") as f:
                for idx, raw in enumerate(f):
                    if idx > 8:
                        break
                    try:
                        obj = json.loads(raw)
                    except json.JSONDecodeError:
                        continue
                    if isinstance(obj, dict) and obj.get("type") == "USER_INPUT":
                        return str(obj.get("content", ""))
        except OSError:
            pass
    for st in compact_steps[:10]:
        if st.get("type") == "USER_INPUT":
            return str(st.get("content", ""))
    return ""


def _classify_agent(
    conv_id: str,
    prompt_text: str,
    *,
    coordinator_conv_id: str,
    coordinator_thread_id: str,
    track_rules: list[dict[str, str]],
) -> tuple[str, str] | None:
    """Return `(label, role)` or `None` if unrelated to the configured coordinator swarm."""
    if coordinator_conv_id and conv_id.startswith(coordinator_conv_id):
        return "Coordinator", "coordinator"
    if coordinator_thread_id and coordinator_thread_id not in prompt_text:
        return None
    match_haystack = f"{conv_id}\n{prompt_text}"
    for rule in track_rules:
        pat = rule.get("pattern")
        lbl = rule.get("label")
        if pat and lbl:
            try:
                if re.search(pat, match_haystack, re.I):
                    role = str(rule.get("role") or ("review" if "review" in lbl.lower() else "worker"))
                    return lbl, role
            except re.error:
                continue
    if re.search(r"rubric review|rubric re-check|sign-off|read-only audit", prompt_text, re.I):
        m_pr = re.search(r"PR\s*#(\d+)", prompt_text)
        suffix = f" PR #{m_pr.group(1)}" if m_pr else ""
        return f"Review{suffix} ({conv_id[:6]})", "review"
    m_br = RE_BRANCH.search(prompt_text)
    if m_br:
        return f"Worker {m_br.group(1)}", "worker"
    return f"Worker ({conv_id[:8]})", "worker"


def parse_transcript_file(
    transcript_path: Path,
    *,
    full_path: Path | None = None,
    coordinator_conv_id: str = "",
    coordinator_thread_id: str = "",
    track_rules: list[dict[str, str]] | None = None,
    bucket_s: int = 600,
) -> dict[str, Any] | None:
    """Parse one `transcript.jsonl` read-only into token/time metrics and time-bucketed deltas."""
    conv_id = transcript_path.parent.parent.parent.name
    steps: list[dict[str, Any]] = []
    try:
        with transcript_path.open("r", encoding="utf-8", errors="replace") as f:
            for raw in f:
                s = raw.strip()
                if not s:
                    continue
                try:
                    obj = json.loads(s)
                except json.JSONDecodeError:
                    continue
                if isinstance(obj, dict):
                    steps.append(obj)
    except OSError:
        return None
    if not steps:
        return None

    prompt_text = _extract_first_prompt(full_path, steps)
    classified = _classify_agent(
        conv_id,
        prompt_text,
        coordinator_conv_id=coordinator_conv_id,
        coordinator_thread_id=coordinator_thread_id,
        track_rules=track_rules or [],
    )
    if classified is None:
        return None
    label, role = classified

    in_tok = out_tok = cache_tok = 0
    llm_s = sync_cmd_s = sync_io_s = bg_compute_s = lock_wait_s = 0.0
    turns = cmd_calls = tool_calls = 0
    first_ts: dt.datetime | None = None
    last_ts: dt.datetime | None = None
    buckets: dict[str, list[float]] = {}  # iso -> [llm_s, comp_s, out_tok, in_tok, cache_tok]

    def add_bucket(ts_val: dt.datetime | None, dl: float = 0.0, dc: float = 0.0, ot: int = 0, it: int = 0, ct: int = 0) -> None:
        if ts_val is None:
            return
        bk = _bucket_iso(ts_val, bucket_s)
        arr = buckets.get(bk)
        if arr is None:
            arr = [0.0, 0.0, 0.0, 0.0, 0.0]
            buckets[bk] = arr
        arr[0] += dl
        arr[1] += dc
        arr[2] += ot
        arr[3] += it
        arr[4] += ct

    bucket_s = max(1, int(bucket_s))
    i = 0
    n = len(steps)
    while i < n:
        st = steps[i]
        stype = st.get("type")
        ts = parse_utc(str(st.get("created_at") or ""))
        if ts is not None:
            if first_ts is None or ts < first_ts:
                first_ts = ts
            if last_ts is None or ts > last_ts:
                last_ts = ts

        if stype == "PLANNER_RESPONSE":
            turns += 1
            t_in = int(st.get("input_tokens") or 0)
            t_out = int(st.get("output_tokens") or 0)
            t_cch = int(st.get("cache_read_tokens") or 0)
            in_tok += t_in
            out_tok += t_out
            cache_tok += t_cch
            add_bucket(ts, ot=t_out, it=t_in, ct=t_cch)

            tcs = st.get("tool_calls") or []
            tool_names: list[str] = []
            turn_has_lock = False
            for tc in tcs:
                if isinstance(tc, dict):
                    tname = str(tc.get("name") or "")
                    tool_names.append(tname)
                    if tname == "run_command":
                        cmd_calls += 1
                        args_s = json.dumps(tc.get("arguments") or tc.get("args") or "")
                        if any(h in args_s for h in LOCK_HINTS):
                            turn_has_lock = True
            tool_calls += len(tool_names)
            is_cmd_batch = any(name in ("run_command", "call_mcp_tool") for name in tool_names)

            j = i + 1
            first_tool_ts: dt.datetime | None = None
            last_tool_end: dt.datetime | None = None
            has_bg_task = False
            while j < n and steps[j].get("type") == "GENERIC":
                g = steps[j]
                gc = str(g.get("content") or "")
                if "Tool is running as a background task" in gc:
                    has_bg_task = True
                mc = RE_CREATED.search(gc)
                md = RE_COMPLETED.search(gc)
                gts = (parse_utc(mc.group(1)) if mc else None) or parse_utc(str(g.get("created_at") or ""))
                gend = (parse_utc(md.group(1)) if md else None) or gts
                if gts is not None:
                    if first_tool_ts is None or gts < first_tool_ts:
                        first_tool_ts = gts
                    if last_ts is None or gts > last_ts:
                        last_ts = gts
                if gend is not None:
                    if last_tool_end is None or gend > last_tool_end:
                        last_tool_end = gend
                    if last_ts is None or gend > last_ts:
                        last_ts = gend
                j += 1

            if ts is not None and first_tool_ts is not None:
                d_llm = (first_tool_ts - ts).total_seconds()
                if 0.0 <= d_llm <= 600.0:
                    llm_s += d_llm
                    add_bucket(ts, dl=d_llm)
                if last_tool_end is not None:
                    d_tool = (last_tool_end - first_tool_ts).total_seconds()
                    if 0.0 <= d_tool <= 3600.0:
                        if is_cmd_batch:
                            sync_cmd_s += d_tool
                            if turn_has_lock:
                                lock_wait_s += d_tool
                        else:
                            sync_io_s += d_tool
                        add_bucket(first_tool_ts, dc=d_tool)

            if j < n:
                nxt = steps[j]
                nts = parse_utc(str(nxt.get("created_at") or ""))
                ref_ts = last_tool_end or first_tool_ts or ts
                if ref_ts is not None and nts is not None:
                    gap = (nts - ref_ts).total_seconds()
                    if 0.0 <= gap <= 7200.0:
                        ntype = nxt.get("type")
                        if ntype == "SYSTEM_MESSAGE":
                            bg_compute_s += gap
                            if turn_has_lock:
                                lock_wait_s += gap
                            add_bucket(ref_ts, dc=gap)
                        elif ntype == "PLANNER_RESPONSE" and first_tool_ts is not None and last_tool_end == first_tool_ts and tool_names:
                            if is_cmd_batch:
                                sync_cmd_s += gap
                                if turn_has_lock:
                                    lock_wait_s += gap
                            else:
                                sync_io_s += gap
                            add_bucket(ref_ts, dc=gap)
                        elif ntype == "USER_INPUT" and has_bg_task:
                            bg_compute_s += gap
                            if turn_has_lock:
                                lock_wait_s += gap
                            add_bucket(ref_ts, dc=gap)
            i = j
            continue
        i += 1

    sync_tool_s = sync_cmd_s + sync_io_s
    comp_s = sync_tool_s + bg_compute_s
    active_s = llm_s + comp_s
    llm_pct = round(100.0 * llm_s / active_s, 1) if active_s > 0 else 0.0
    comp_pct = round(100.0 * comp_s / active_s, 1) if active_s > 0 else 0.0

    return {
        "id": conv_id[:8],
        "conv_id": conv_id,
        "label": label,
        "role": role,
        "turns": turns,
        "cmd_calls": cmd_calls,
        "tool_calls": tool_calls,
        "input_tokens": in_tok,
        "output_tokens": out_tok,
        "cache_read_tokens": cache_tok,
        "llm_s": round(llm_s, 1),
        "sync_tool_s": round(sync_tool_s, 1),
        "sync_cmd_s": round(sync_cmd_s, 1),
        "sync_io_s": round(sync_io_s, 1),
        "bg_compute_s": round(bg_compute_s, 1),
        "lock_wait_s": round(lock_wait_s, 1),
        "llm_pct": llm_pct,
        "compute_pct": comp_pct,
        "first_ts": first_ts.strftime("%Y-%m-%dT%H:%M:%SZ") if first_ts else "",
        "last_ts": last_ts.strftime("%Y-%m-%dT%H:%M:%SZ") if last_ts else "",
        "buckets": {k: [round(v[0], 1), round(v[1], 1), int(v[2]), int(v[3]), int(v[4])] for k, v in sorted(buckets.items())[-72:]},
    }


def _aggregate_totals(agents: list[dict[str, Any]]) -> dict[str, Any]:
    in_tok = sum(int(a.get("input_tokens", 0)) for a in agents)
    out_tok = sum(int(a.get("output_tokens", 0)) for a in agents)
    cache_tok = sum(int(a.get("cache_read_tokens", 0)) for a in agents)
    turns = sum(int(a.get("turns", 0)) for a in agents)
    cmd_calls = sum(int(a.get("cmd_calls", 0)) for a in agents)
    llm_s = sum(float(a.get("llm_s", 0.0)) for a in agents)
    sync_s = sum(float(a.get("sync_tool_s", 0.0)) for a in agents)
    bg_s = sum(float(a.get("bg_compute_s", 0.0)) for a in agents)
    lock_s = sum(float(a.get("lock_wait_s", 0.0)) for a in agents)
    comp_s = sync_s + bg_s
    tot_s = llm_s + comp_s
    return {
        "agents": len(agents),
        "active": sum(1 for a in agents if a.get("active")),
        "turns": turns,
        "cmd_calls": cmd_calls,
        "input_tokens": in_tok,
        "output_tokens": out_tok,
        "cache_read_tokens": cache_tok,
        "llm_s": round(llm_s, 1),
        "sync_tool_s": round(sync_s, 1),
        "bg_compute_s": round(bg_s, 1),
        "compute_s": round(comp_s, 1),
        "lock_wait_s": round(lock_s, 1),
        "llm_pct": round(100.0 * llm_s / tot_s, 1) if tot_s > 0 else 0.0,
        "compute_pct": round(100.0 * comp_s / tot_s, 1) if tot_s > 0 else 0.0,
    }


def collect_agent_utilization(
    cfg: dict[str, Any],
    paths: dict[str, Path],
    *,
    now: dt.datetime | None = None,
    dry_run: bool = False,
) -> dict[str, Any]:
    """Scan configured transcript roots read-only with an mtime+size cache."""
    acfg = cfg.get("agent_telemetry")
    if not isinstance(acfg, dict) or not acfg.get("transcript_roots"):
        return {"enabled": False, "agents": [], "workers_totals": _aggregate_totals([]), "all_totals": _aggregate_totals([]), "timeline": []}

    now_dt = now or dt.datetime.now(dt.timezone.utc)
    now_epoch = now_dt.timestamp()
    lookback_s = float(acfg.get("lookback_hours", 24.0)) * 3600.0
    active_window_s = float(acfg.get("active_window_s", 300.0))
    max_agents = int(acfg.get("max_agents", 32))
    bucket_s = max(1, int(acfg.get("bucket_seconds", 600)))
    coord_conv = str(acfg.get("coordinator_conv_id") or "")
    coord_thread = str(acfg.get("coordinator_thread_id") or "")
    track_rules = acfg.get("track_rules") or []

    cfg_fingerprint = hashlib.sha256(
        json.dumps([coord_conv, coord_thread, track_rules, bucket_s], sort_keys=True).encode("utf-8")
    ).hexdigest()[:16]

    cache_path = paths["agent_cache"]
    cache_doc = read_json(cache_path, {"schema": CACHE_SCHEMA, "config_hash": cfg_fingerprint, "entries": {}}) or {}
    if (
        cache_doc.get("schema") != CACHE_SCHEMA
        or cache_doc.get("config_hash") != cfg_fingerprint
        or not isinstance(cache_doc.get("entries"), dict)
    ):
        cache_entries: dict[str, Any] = {}
        cache_dirty = True
    else:
        cache_entries = dict(cache_doc["entries"])
        cache_dirty = False

    parsed_agents: list[dict[str, Any]] = []
    seen_convs: set[str] = set()

    for raw_root in acfg.get("transcript_roots", []):
        root_path = ensure_external_path(Path(str(raw_root)).expanduser(), "agent_telemetry.transcript_roots")
        if not root_path.is_dir():
            continue
        for tpath in root_path.glob("*/.system_generated/logs/transcript.jsonl"):
            try:
                st = tpath.stat()
            except OSError:
                continue
            if (now_epoch - st.st_mtime) > lookback_s:
                continue
            conv_id = tpath.parent.parent.parent.name
            if conv_id in seen_convs:
                continue
            seen_convs.add(conv_id)

            cached = cache_entries.get(conv_id)
            if (
                isinstance(cached, dict)
                and cached.get("mtime_ns") == st.st_mtime_ns
                and cached.get("size") == st.st_size
            ):
                rec = cached.get("record")
            else:
                full_p = tpath.with_name("transcript_full.jsonl")
                try:
                    rec = parse_transcript_file(
                        tpath,
                        full_path=full_p if full_p.is_file() else None,
                        coordinator_conv_id=coord_conv,
                        coordinator_thread_id=coord_thread,
                        track_rules=track_rules,
                        bucket_s=bucket_s,
                    )
                except Exception:
                    rec = None
                cache_entries[conv_id] = {
                    "mtime_ns": st.st_mtime_ns,
                    "size": st.st_size,
                    "record": rec,
                }
                cache_dirty = True

            if rec is not None:
                parsed_agents.append(dict(rec))

    # Prune expired cache entries so cache file stays small.
    stale_keys = [k for k in cache_entries if k not in seen_convs]
    if stale_keys:
        for k in stale_keys:
            cache_entries.pop(k, None)
        cache_dirty = True

    if cache_dirty and not dry_run:
        write_json_atomic(
            cache_path,
            {"schema": CACHE_SCHEMA, "config_hash": cfg_fingerprint, "entries": cache_entries},
            paths["locks"] / "agent_cache.lock",
        )

    # Aggregate 10-minute session timeline across workers (excluding coordinator so worker compute/spend stands out)
    # and also track total active agents per bucket.
    timeline_acc: dict[str, list[float]] = defaultdict(lambda: [0.0, 0.0, 0.0, 0.0, 0.0, 0.0])
    public_agents: list[dict[str, Any]] = []

    for a in parsed_agents:
        last_dt = parse_utc(a.get("last_ts", ""))
        is_active = bool(last_dt is not None and (now_dt - last_dt).total_seconds() <= active_window_s)
        a["active"] = is_active
        is_worker = a.get("role") != "coordinator"
        for bk, vals in (a.get("buckets") or {}).items():
            # Include all swarm workers & reviews in timeline buckets; keep coordinator separate in totals.
            if is_worker:
                slot = timeline_acc[bk]
                slot[0] += float(vals[0])  # llm_s
                slot[1] += float(vals[1])  # comp_s
                slot[2] += float(vals[2])  # out_tok
                slot[3] += float(vals[3])  # in_tok
                slot[4] += float(vals[4])  # cache_tok
                slot[5] += 1.0             # active_convs in bucket
        # Strip raw per-agent buckets before serializing into dashboard-summary.json.
        pub = {k: v for k, v in a.items() if k not in ("buckets", "conv_id")}
        public_agents.append(pub)

    public_agents.sort(key=lambda x: (1 if x.get("active") else 0, x.get("last_ts", ""), x.get("output_tokens", 0)), reverse=True)
    workers_only = [a for a in public_agents if a.get("role") != "coordinator"]

    bucket_min = bucket_s / 60.0
    timeline: list[dict[str, Any]] = []
    for bk in sorted(timeline_acc.keys())[-72:]:
        ls, cs, ot, it, ct, cnt = timeline_acc[bk]
        tot = ls + cs
        timeline.append({
            "ts": bk,
            "llm_s": round(ls, 1),
            "comp_s": round(cs, 1),
            "llm_pct": round(100.0 * ls / tot, 1) if tot > 0 else 0.0,
            "out_tok": int(ot),
            "out_tok_per_min": round(ot / bucket_min, 1),
            "in_tok": int(it),
            "cache_tok": int(ct),
            "agents": int(cnt),
        })

    return {
        "enabled": True,
        "bucket_seconds": bucket_s,
        "active_window_s": int(active_window_s),
        "workers_totals": _aggregate_totals(workers_only),
        "all_totals": _aggregate_totals(public_agents),
        "agents": public_agents[:max_agents],
        "timeline": timeline,
    }
