#!/usr/bin/env python
"""Deterministic unit tests for Continuous RSI Phase 0 infrastructure."""

from __future__ import annotations

from http.server import ThreadingHTTPServer
import json
from pathlib import Path
import sys
import tempfile
import threading
import unittest
from urllib.error import HTTPError
from urllib.request import Request, urlopen

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import perf
from rsi.agent_telemetry import collect_agent_utilization, parse_transcript_file
from rsi.common import (
    append_jsonl,
    classify_diff_paths,
    ensure_external_path,
    parse_utc,
    permanent_lock,
    read_json,
    read_jsonl,
    reduce_swarm_runs,
    scan_privacy,
    state_paths,
    write_json_atomic,
)
from rsi.dashboard_server import make_handler
from rsi.watchdog import build_history_view, evaluate_circuit_breakers, make_history_point


class RsiPhase0Tests(unittest.TestCase):
    def test_manifest_strictly_disjoint(self) -> None:
        manifest = json.loads((ROOT / "bench/rsi-manifest.json").read_text(encoding="utf-8"))
        splits = manifest["splits"]
        seen_mods: dict[str, str] = {}
        seen_workloads: dict[str, str] = {}
        for split_name, spec in splits.items():
            for m in spec.get("modules", []):
                self.assertNotIn(m, seen_mods, f"module {m} overlaps {seen_mods.get(m)} and {split_name}")
                self.assertTrue((ROOT / m).is_file(), f"manifest module missing: {m}")
                seen_mods[m] = split_name
            for w in spec.get("workloads", []):
                self.assertNotIn(w, seen_workloads, f"workload {w} overlaps {seen_workloads.get(w)} and {split_name}")
                seen_workloads[w] = split_name

    def test_perf_comparable_rejects_cross_arch_dirty_and_noisy(self) -> None:
        a = {"arch": "x86_64", "mod_cache": True, "proof_policy": "", "dirty": False, "host_load1": 1.2}
        b = {"arch": "aarch64", "mod_cache": True, "proof_policy": "", "dirty": False, "host_load1": 1.2}
        c = {"arch": "x86_64", "mod_cache": True, "proof_policy": "", "dirty": True, "host_load1": 1.2}
        d = {"arch": "x86_64", "mod_cache": True, "proof_policy": "", "dirty": False, "host_load1": 9.5}
        e = {"arch": "x86_64", "mod_cache": True, "proof_policy": "closure:0:512,full|auto|stage_first", "dirty": False, "host_load1": 1.0}
        self.assertFalse(perf.comparable(a, b))
        self.assertFalse(perf.comparable(a, e))
        self.assertTrue(perf.comparable(a, c))
        self.assertFalse(perf.comparable(a, c, strict=True))
        self.assertFalse(perf.comparable(a, d, strict=True))
        self.assertTrue(perf.comparable(a, a, strict=True, max_load=2.0))

    def test_tier_classification_and_worker_scope(self) -> None:
        r1 = classify_diff_paths(["core/primitives.disp", "lib/list.opt.disp"])
        self.assertTrue(r1["blocked"])
        self.assertEqual(r1["tier1a"], ["core/primitives.disp"])

        r2 = classify_diff_paths(["lib/frontend/loader.disp"], from_worker=True)
        self.assertFalse(r2["blocked"])
        self.assertTrue(r2["human_merge_required"])
        self.assertEqual(r2["tier1b"], ["lib/frontend/loader.disp"])

        r3 = classify_diff_paths(["scripts/evil.py"], from_worker=True)
        self.assertTrue(r3["blocked"])
        self.assertEqual(r3["worker_disallowed"], ["scripts/evil.py"])

        r4 = classify_diff_paths(["lib/frontend/assoc_plan.disp"], from_worker=True)
        self.assertFalse(r4["blocked"])
        self.assertFalse(r4["human_merge_required"])

    def test_external_path_rejects_repo_paths(self) -> None:
        with self.assertRaises(ValueError):
            ensure_external_path(Path("relative/path.json"), "cfg")
        with self.assertRaises(ValueError):
            ensure_external_path(ROOT / ".disp-cache/rsi", "state_dir")
        with tempfile.TemporaryDirectory(prefix="disp-rsi-ext-") as td:
            p = Path(td) / "state"
            self.assertEqual(ensure_external_path(p, "state_dir"), p.resolve())

    def test_jsonl_truncation_and_run_reduction_and_permanent_lock(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-rsi-io-") as td:
            base = Path(td)
            lock = base / "runs.lock"
            log = base / "swarm-runs.jsonl"
            append_jsonl(log, [
                {"run_id": "r1", "status": "running", "stage": "rebase"},
                {"run_id": "r1", "status": "promoted", "stage": "complete", "paired_delta_pct": -12.4},
                {"run_id": "r2", "status": "rejected", "reject_reason": "no_gain"},
            ], lock)
            with log.open("a", encoding="utf-8") as f:
                f.write('{"run_id": "r3", "status": "running"')  # truncated trailing line
            rows = read_jsonl(log)
            self.assertEqual(len(rows), 3)
            reduced = reduce_swarm_runs(rows)
            self.assertEqual(len(reduced), 2)
            self.assertEqual(reduced[0]["status"], "promoted")
            self.assertEqual(reduced[0]["paired_delta_pct"], -12.4)
            # Lockfile persists and is never unlinked.
            with permanent_lock(lock, blocking=False) as got:
                self.assertTrue(got)
            self.assertTrue(lock.exists())

    def test_circuit_breaker_ignores_normal_candidate_rejections(self) -> None:
        ctrl = {"disk_free_gb": 100.0}
        workers = [{"name": "w1", "reachable": True, "disk_free_gb": 400.0}]
        runs = [{"run_id": f"r{i}", "quota_bucket": "frontier", "status": "rejected"} for i in range(5)]
        b1 = evaluate_circuit_breakers(ctrl, workers, runs, {"consecutive_failures": 0}, {})
        self.assertFalse(b1["tripped"])
        # Trips on main baseline failure:
        b2 = evaluate_circuit_breakers(ctrl, workers, runs, {"consecutive_failures": 1, "last_error": "lint"}, {})
        self.assertTrue(b2["tripped"])
        # Trips on 0 promotions across 15 deduplicated frontier runs:
        runs15 = [{"run_id": f"f{i}", "quota_bucket": "frontier", "status": "rejected"} for i in range(15)]
        b3 = evaluate_circuit_breakers(ctrl, workers, runs15, {"consecutive_failures": 0}, {})
        self.assertTrue(b3["tripped"])
        # Trips on low control disk:
        b4 = evaluate_circuit_breakers({"disk_free_gb": 8.0}, workers, [], {"consecutive_failures": 0}, {})
        self.assertTrue(b4["tripped"])

    def test_privacy_scanner(self) -> None:
        self.assertEqual(scan_privacy("clean public diff"), [])
        self.assertTrue(scan_privacy("path " + "/ho" + "me/example/secret"))
        self.assertTrue(scan_privacy("host " + "100." + "64.250.99"))
        self.assertTrue(scan_privacy("custom-host", extra_forbidden=["custom-host"]))

    def test_readonly_dashboard_server_blocks_writes_and_traversal(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-rsi-web-") as td:
            state = Path(td) / "state"
            (state / "logs").mkdir(parents=True)
            (state / "locks").mkdir(parents=True)
            write_json_atomic(state / "dashboard-summary.json", {"ok": True}, state / "locks/summary.lock")
            (state / "logs" / "r1.log").write_text("hello log\n", encoding="utf-8")

            srv = ThreadingHTTPServer(("127.0.0.1", 0), make_handler(state))
            port = srv.server_address[1]
            th = threading.Thread(target=srv.serve_forever, daemon=True)
            th.start()
            try:
                base = f"http://127.0.0.1:{port}"
                with urlopen(f"{base}/") as resp:
                    self.assertEqual(resp.status, 200)
                    self.assertEqual(resp.headers.get("Cache-Control"), "no-store")
                with urlopen(f"{base}/api/summary.json") as resp:
                    self.assertEqual(json.loads(resp.read().decode()), {"ok": True})
                with urlopen(f"{base}/api/logs/r1.log") as resp:
                    self.assertEqual(resp.read().decode(), "hello log\n")
                for method in ("PUT", "POST", "DELETE"):
                    with self.assertRaises(HTTPError) as ctx:
                        urlopen(Request(f"{base}/api/summary.json", data=b"{}", method=method))
                    self.assertEqual(ctx.exception.code, 405)
                    ctx.exception.close()
                with self.assertRaises(HTTPError) as ctx:
                    urlopen(f"{base}/api/logs/..%2Fdashboard-summary.json")
                self.assertEqual(ctx.exception.code, 403)
                ctx.exception.close()
            finally:
                srv.shutdown()
                srv.server_close()

    def test_agent_telemetry_parsing_cache_and_external_guard(self) -> None:
        import datetime as dt

        with tempfile.TemporaryDirectory(prefix="disp-rsi-ag-") as td:
            base = Path(td)
            brain = base / "brain"
            state = base / "state"
            paths = state_paths(state)

            # Synthetic worker conversation with LLM turn, sync tool, flock background wait, and corrupt trailing line.
            conv_dir = brain / "11111111-aaaa-bbbb-cccc-222222222222" / ".system_generated" / "logs"
            conv_dir.mkdir(parents=True)
            tpath = conv_dir / "transcript.jsonl"
            steps = [
                {"type": "USER_INPUT", "created_at": "2026-12-26T01:00:00Z", "content": 'thread "coord-123" branch t3/sample-worker'},
                {
                    "type": "PLANNER_RESPONSE",
                    "created_at": "2026-12-26T01:00:00Z",
                    "input_tokens": 1000,
                    "output_tokens": 500,
                    "cache_read_tokens": 20000,
                    "tool_calls": [{"name": "run_command", "arguments": {"CommandLine": "flock worker-heavy.lock true"}}],
                },
                {
                    "type": "GENERIC",
                    "created_at": "2026-12-26T01:00:10Z",
                    "content": "Created At: 2026-12-26T01:00:10Z Completed At: 2026-12-26T01:00:15Z Tool is running as a background task",
                },
                {
                    "type": "SYSTEM_MESSAGE",
                    "created_at": "2026-12-26T01:01:00Z",
                    "content": "Task finished",
                },
                {
                    "type": "PLANNER_RESPONSE",
                    "created_at": "2026-12-26T01:01:00Z",
                    "input_tokens": 400,
                    "output_tokens": 300,
                    "cache_read_tokens": 10000,
                    "tool_calls": [{"name": "read_file"}],
                },
                {
                    "type": "GENERIC",
                    "created_at": "2026-12-26T01:01:20Z",
                    "content": "Created At: 2026-12-26T01:01:20Z Completed At: 2026-12-26T01:01:25Z",
                },
            ]
            tpath.write_text("\n".join(json.dumps(s) for s in steps) + "\n{corrupt_trailing", encoding="utf-8")

            # Unrelated conversation (should be filtered out by coordinator_thread_id).
            other_dir = brain / "99999999-aaaa-bbbb-cccc-888888888888" / ".system_generated" / "logs"
            other_dir.mkdir(parents=True)
            (other_dir / "transcript.jsonl").write_text(
                json.dumps({"type": "USER_INPUT", "created_at": "2026-12-26T01:00:00Z", "content": "unrelated chat"}) + "\n",
                encoding="utf-8",
            )

            now_dt = dt.datetime(2026, 12, 26, 1, 2, 0, tzinfo=dt.timezone.utc)
            # Touch file mtime inside lookback window.
            import os
            os.utime(tpath, (now_dt.timestamp(), now_dt.timestamp()))
            os.utime(other_dir / "transcript.jsonl", (now_dt.timestamp(), now_dt.timestamp()))

            cfg = {
                "agent_telemetry": {
                    "transcript_roots": [str(brain)],
                    "coordinator_thread_id": "coord-123",
                    "lookback_hours": 12,
                    "active_window_s": 300,
                    "track_rules": [{"pattern": "sample-worker", "label": "Sample Worker"}],
                }
            }
            res = collect_agent_utilization(cfg, paths, now=now_dt)
            self.assertTrue(res["enabled"])
            self.assertEqual(len(res["agents"]), 1)
            ag = res["agents"][0]
            self.assertEqual(ag["label"], "Sample Worker")
            self.assertTrue(ag["active"])
            self.assertEqual(ag["output_tokens"], 800)
            self.assertEqual(ag["cache_read_tokens"], 30000)
            self.assertAlmostEqual(ag["llm_s"], 30.0)        # 10s + 20s
            self.assertAlmostEqual(ag["sync_tool_s"], 10.0)  # 5s + 5s
            self.assertAlmostEqual(ag["bg_compute_s"], 45.0) # 01:00:15 -> 01:01:00
            self.assertAlmostEqual(ag["lock_wait_s"], 50.0)  # 5s sync + 45s bg on flock turn
            self.assertEqual(len(res["timeline"]), 1)
            self.assertEqual(res["timeline"][0]["out_tok"], 800)
            # Cache file created and reused on second call; stale check flips active=False after window.
            self.assertTrue(paths["agent_cache"].is_file())
            later = dt.datetime(2026, 12, 26, 1, 20, 0, tzinfo=dt.timezone.utc)
            res2 = collect_agent_utilization(cfg, paths, now=later)
            self.assertFalse(res2["agents"][0]["active"])

            # External path guard rejects repo-internal transcript_roots.
            with self.assertRaises(ValueError):
                collect_agent_utilization({"agent_telemetry": {"transcript_roots": [str(ROOT / "scripts")]}}, paths, now=now_dt)

            # Branch fallback must ignore `.t3/worktrees/...` path fragments.
            path_dir = base / "branch_only" / "22222222-aaaa-bbbb-cccc-333333333333" / ".system_generated" / "logs"
            path_dir.mkdir(parents=True)
            pt = path_dir / "transcript.jsonl"
            pt.write_text(
                json.dumps({"type": "USER_INPUT", "created_at": "2026-12-26T01:00:00Z", "content": 'thread "coord-123" in .t3/worktrees/disp/foo on t3/real-branch'}) + "\n",
                encoding="utf-8",
            )
            parsed_pt = parse_transcript_file(pt, coordinator_thread_id="coord-123")
            self.assertIsNotNone(parsed_pt)
            self.assertEqual(parsed_pt["label"], "Worker t3/real-branch")

            # Config-hash change must invalidate cached labels/filters; dry_run must not mutate cache.
            dry_state = state_paths(base / "state_dry")
            res_dry = collect_agent_utilization(cfg, dry_state, now=now_dt, dry_run=True)
            self.assertEqual(len(res_dry["agents"]), 1)
            self.assertFalse(dry_state["agent_cache"].exists())

            cfg_relabel = {
                "agent_telemetry": {
                    "transcript_roots": [str(brain)],
                    "coordinator_thread_id": "coord-123",
                    "lookback_hours": 12,
                    "active_window_s": 300,
                    "track_rules": [{"pattern": "sample-worker", "label": "Renamed Worker"}],
                }
            }
            res_relabel = collect_agent_utilization(cfg_relabel, paths, now=now_dt)
            self.assertEqual(res_relabel["agents"][0]["label"], "Renamed Worker")

            # Stale cache pruning removes deleted/expired conversations.
            tpath.unlink()
            res_pruned = collect_agent_utilization(cfg_relabel, paths, now=now_dt)
            self.assertEqual(len(res_pruned["agents"]), 0)
            cache_after = read_json(paths["agent_cache"], {})
            self.assertNotIn("11111111-aaaa-bbbb-cccc-222222222222", cache_after.get("entries", {}))

    def test_agent_telemetry_edge_cases_naive_ts_parallel_and_missing_generic(self) -> None:
        # parse_utc always returns UTC-aware datetimes even on naive date strings.
        self.assertIsNotNone(parse_utc("2026-12-26").tzinfo)

        with tempfile.TemporaryDirectory(prefix="disp-rsi-edge-") as td:
            conv_dir = Path(td) / "33333333-aaaa-bbbb-cccc-444444444444" / ".system_generated" / "logs"
            conv_dir.mkdir(parents=True)
            tpath = conv_dir / "transcript.jsonl"
            steps = [
                {"type": "USER_INPUT", "created_at": "2026-12-26T01:00:00Z", "content": 'thread "coord-123"'},
                # Turn 1: free-form naive/non-date "Created At:" in stdout + parallel tool finishing earlier.
                {
                    "type": "PLANNER_RESPONSE",
                    "created_at": "2026-12-26T01:00:00Z",
                    "output_tokens": 100,
                    "tool_calls": [{"name": "run_command"}, {"name": "read_file"}],
                },
                {
                    "type": "GENERIC",
                    "created_at": "2026-12-26T01:00:10Z",
                    "content": "Created At: 2026-12-26\nCompleted At: N/A\nCreated At: 2026-12-26T01:00:10Z Completed At: 2026-12-26T01:05:00Z",
                },
                {
                    "type": "GENERIC",
                    "created_at": "2026-12-26T01:00:11Z",
                    "content": "Created At: 2026-12-26T01:00:11Z Completed At: 2026-12-26T01:00:12Z",
                },
                # Turn 2: tool_calls with NO following GENERIC (must not credit 40s gap to sync tools!).
                {
                    "type": "PLANNER_RESPONSE",
                    "created_at": "2026-12-26T01:05:00Z",
                    "output_tokens": 50,
                    "tool_calls": [{"name": "run_command"}],
                },
                {
                    "type": "PLANNER_RESPONSE",
                    "created_at": "2026-12-26T01:05:40Z",
                    "output_tokens": 50,
                    "tool_calls": [],
                },
            ]
            tpath.write_text("\n".join(json.dumps(s) for s in steps) + "\n", encoding="utf-8")
            parsed = parse_transcript_file(tpath, coordinator_thread_id="coord-123", bucket_s=0)
            self.assertIsNotNone(parsed)
            # Monotonic max last_ts preserved (01:05:40Z, never regressed to 01:00:11Z).
            self.assertEqual(parsed["last_ts"], "2026-12-26T01:05:40Z")
            # Turn 1 sync_tool_s = 01:00:10 -> 01:05:00 = 290s; Turn 2 missing GENERIC adds 0s!
            self.assertAlmostEqual(parsed["sync_tool_s"], 290.0)
            self.assertAlmostEqual(parsed["llm_s"], 10.0)

    def test_history_point_rates_and_downsampling(self) -> None:
        self.assertEqual(build_history_view([]), {"samples": 0, "shown": 0, "worker_names": [], "points": []})

        ctrl = {"load_1m": 4.2, "mem_used_gb": 18.5, "mem_total_gb": 46.0, "disk_free_gb": 90.0, "gate_stage": "idle"}
        workers = [{"name": "w1", "reachable": True, "load_1m": 1.5, "mem_used_gb": 8.0, "slice_mem_gb": 2.1, "gpu_util_pct": 65, "owned_jobs": [{"unit": "rsi-1.scope"}]}]
        q = {"running": 3, "awaiting_gate": 1, "promoted": 2, "rejected": 0}
        au_off = {"enabled": False, "workers_totals": {}, "all_totals": {}}
        au1 = {
            "enabled": True,
            "workers_totals": {"active": 2, "output_tokens": 10000, "input_tokens": 50000, "cache_read_tokens": 200000, "llm_s": 100.0, "compute_s": 300.0, "llm_pct": 25.0},
            "all_totals": {"active": 3, "output_tokens": 20000, "llm_s": 200.0, "compute_s": 500.0},
        }
        au2 = {
            "enabled": True,
            "workers_totals": {"active": 2, "output_tokens": 16000, "input_tokens": 60000, "cache_read_tokens": 250000, "llm_s": 130.0, "compute_s": 330.0, "llm_pct": 28.3},
            "all_totals": {"active": 3, "output_tokens": 26000, "llm_s": 230.0, "compute_s": 530.0},
        }
        au_reset = {
            "enabled": True,
            "workers_totals": {"active": 1, "output_tokens": 500, "input_tokens": 1000, "cache_read_tokens": 5000, "llm_s": 10.0, "compute_s": 20.0, "llm_pct": 33.3},
            "all_totals": {"active": 1, "output_tokens": 500, "llm_s": 10.0, "compute_s": 20.0},
        }
        p0 = make_history_point("2026-12-26T03:59:00Z", ctrl, workers, q, au_off)
        p1 = make_history_point("2026-12-26T04:00:00Z", ctrl, workers, q, au1)
        p2 = make_history_point("2026-12-26T04:01:00Z", ctrl, workers, q, au2)
        p3 = make_history_point("2026-12-26T04:02:00Z", ctrl, workers, q, au_reset)
        view = build_history_view([p0, p1, p2, p3], max_points=10)
        self.assertEqual(view["samples"], 4)
        self.assertEqual(view["worker_names"], ["w1"])
        # Disabled -> enabled transition must NOT spike out_tok_per_min.
        self.assertEqual(view["points"][1]["out_tok_per_min"], 0.0)
        self.assertIsNone(view["points"][1]["interval_llm_pct"])
        # Enabled -> enabled computes exact rolling rates.
        self.assertAlmostEqual(view["points"][2]["out_tok_per_min"], 6000.0)
        self.assertAlmostEqual(view["points"][2]["interval_llm_pct"], 50.0)
        self.assertEqual(view["points"][2]["w_gpu"]["w1"], 65)
        # Counter reset / negative delta clamps cleanly to 0 / None.
        self.assertEqual(view["points"][3]["out_tok_per_min"], 0.0)
        self.assertIsNone(view["points"][3]["interval_llm_pct"])

        # Uniform downsampling on 269 rows / max_points=180 must have NO large contiguous hole.
        many = [
            make_history_point(f"2026-12-26T{i // 60:02d}:{i % 60:02d}:00Z", ctrl, workers, q, au1)
            for i in range(269)
        ]
        capped = build_history_view(many, max_points=180)
        self.assertEqual(len(capped["points"]), 180)
        self.assertEqual(capped["samples"], 269)
        ts_list = [parse_utc(pt["ts"]) for pt in capped["points"]]
        max_gap_s = max((b - a).total_seconds() for a, b in zip(ts_list, ts_list[1:]))
        self.assertLessEqual(max_gap_s, 180.0)  # <= 3 min max stride, never a 90m gap!


if __name__ == "__main__":
    unittest.main()
